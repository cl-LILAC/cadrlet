(in-package #:cadrlet)

;;; ============================================================================
;;; WebSocket Client & C-Shim Transport Bridge (backed by cl-side2/core RFC 6455)
;;;
;;; Keeps CADRLET's portable C non-blocking socket/poll helpers (c/cadrlet_tty.c)
;;; for 32-bit musl Alpine x86 + 128 MB heap compatibility while delegating
;;; SHA-1, Base64, HTTP Upgrade construction/verification, RFC 6455 framing,
;;; UTF-8 validation, and bounded fragment reassembly to cl-side2/core.
;;; ============================================================================

(defun sha1-octets (octets)
  "Compute 20-byte SHA-1 digest of byte vector OCTETS via cl-side2."
  (cl-side2:sha1-octets octets))

(defun base64-encode (octets)
  "Encode OCTETS to standard Base64 via cl-side2."
  (cl-side2:base64-encode octets))

(defun ws-expected-accept (key-b64)
  "Compute RFC 6455 Sec-WebSocket-Accept for client key KEY-B64 via cl-side2."
  (cl-side2:ws-expected-accept key-b64))

(defun ws-encode-frame (opcode payload-octets &key (mask t))
  "Encode an RFC 6455 WebSocket frame (FIN=1) via cl-side2."
  (cl-side2:ws-encode-frame opcode payload-octets :mask mask :fin t))

(defun ws-decode-frame (buf)
  "Compatibility wrapper around cl-side2:ws-decoder for single-frame unit tests.
Returns (values fin opcode payload-octets consumed) or (values nil nil nil 0) if incomplete."
  (let* ((dec (cl-side2:make-ws-decoder :allow-masked t))
         (events (cl-side2:ws-decoder-feed dec buf)))
    (if (null events)
        (values nil nil nil 0)
        (let* ((ev (first events))
               (consumed (- (length buf) (length (cl-side2::ws-decoder-buf dec)))))
          (ecase (first ev)
            (:text   (values t cl-side2:+ws-opcode-text+
                             (cl-side2:string-to-utf8-octets (second ev)) consumed))
            (:binary (values t cl-side2:+ws-opcode-binary+ (second ev) consumed))
            (:ping   (values t cl-side2:+ws-opcode-ping+ (second ev) consumed))
            (:pong   (values t cl-side2:+ws-opcode-pong+ (second ev) consumed))
            (:close  (let* ((code (second ev))
                            (reason (or (third ev) ""))
                            (rbytes (cl-side2:string-to-utf8-octets reason))
                            (out (make-array (+ 2 (length rbytes)) :element-type '(unsigned-byte 8))))
                       (setf (aref out 0) (ldb (byte 8 8) code)
                             (aref out 1) (ldb (byte 8 0) code))
                       (replace out rbytes :start1 2)
                       (values t cl-side2:+ws-opcode-close+ out consumed))))))))

;;; ============================================================================
;;; URL Parser & Client Socket Object
;;; ============================================================================

(defparameter *side2-default-protocol* :v1
  "Default WebSocket subprotocol for CADRLET (:v1 = side2.phone.v1, :v2 = side2.v2).")

(defun protocol-subprotocol-string (proto)
  (if (eq proto :v2)
      cl-side2:+ws-subprotocol-v2+
      cl-side2:+ws-subprotocol-v1+))

(defstruct ws-client
  (host "" :type string)
  (port 8782 :type fixnum)
  (path "/v1" :type string)
  (token "" :type string)
  (protocol :v1)
  (negotiated-protocol nil)
  (generation 0 :type integer)
  (fd -1 :type fixnum)
  (connected nil)
  (decoder (cl-side2:make-ws-decoder))
  (pending-events nil))

(defun parse-ws-url (url)
  "Parse ws://host[:port][/path] into (values host port path)."
  (let* ((s (string-trim '(#\Space #\Tab #\Newline #\Return) url))
         (rest (cond
                 ((and (>= (length s) 5) (string-equal s "ws://" :end1 5)) (subseq s 5))
                 ((and (>= (length s) 6) (string-equal s "wss://" :end1 6))
                  (error "wss:// requires a Tailscale/SSH tunnel; use ws:// over Tailscale or ssh -L"))
                 (t s)))
         (slash (position #\/ rest))
         (hostport (if slash (subseq rest 0 slash) rest))
         (path (if slash (subseq rest slash) "/v1"))
         (colon (position #\: hostport :from-end t)))
    (if (and colon (not (position #\] hostport :start colon)))
        (values (string-trim "[]" (subseq hostport 0 colon))
                (or (ignore-errors (parse-integer hostport :start (1+ colon))) 8782)
                path)
        (values (string-trim "[]" hostport) 8782 path))))

(defun octets-concat (a b)
  (let ((out (make-array (+ (length a) (length b)) :element-type '(unsigned-byte 8))))
    (replace out a)
    (replace out b :start1 (length a))
    out))

(declaim (ftype (function (t) t) ws-close))

(defun %ws-dispatch-decoded-events (client events)
  "Handle RFC 6455 control frames (Ping/Pong/Close) and return data events ((:text str) | (:binary octs))."
  (let ((out nil))
    (dolist (ev events)
      (case (first ev)
        (:ping
         (when (>= (ws-client-fd client) 0)
           (fd-write-octets (ws-client-fd client)
                            (cl-side2:ws-encode-frame cl-side2:+ws-opcode-pong+ (second ev) :mask t))))
        (:pong nil)
        (:close
         (let ((code (second ev))
               (reason (or (third ev) "")))
           (ws-close client)
           (error 'side2-disconnected
                  :host (ws-client-host client)
                  :reason (if (> (length reason) 0)
                              (format nil "server closed WebSocket (~D ~A)" code reason)
                              (format nil "server closed WebSocket (~D)" code)))))
        ((:text :binary)
         (push ev out))))
    (nreverse out)))

(defun ws-connect (client &key (timeout-ms 4000))
  "Connect WS-CLIENT TCP socket and perform RFC 6455 HTTP/1.1 Upgrade handshake via cl-side2."
  (ws-close client)
  (incf (ws-client-generation client))
  (let* ((proto (or (ws-client-protocol client) *side2-default-protocol* :v1))
         (subproto (protocol-subprotocol-string proto))
         (require-subproto (eq proto :v2))
         (fd (%cadrlet-tcp-connect (ws-client-host client)
                                   (ws-client-port client)
                                   timeout-ms)))
    (when (< fd 0)
      (error 'side2-disconnected
             :host (ws-client-host client)
             :reason (format nil "TCP connect failed (~A:~D)"
                             (ws-client-host client) (ws-client-port client))))
    (multiple-value-bind (req-bytes key expected)
        (cl-side2:ws-build-handshake-request :path (ws-client-path client)
                                             :host (ws-client-host client)
                                             :port (ws-client-port client)
                                             :subprotocol subproto
                                             :token (when (> (length (ws-client-token client)) 0)
                                                      (ws-client-token client)))
      (declare (ignore key))
      (when (< (fd-write-octets fd req-bytes) 0)
        (%cadrlet-close-fd fd)
        (error 'side2-disconnected :host (ws-client-host client) :reason "handshake write failed"))
      ;; Read HTTP upgrade response headers within timeout and verify via cl-side2
      (let ((buf (make-array 0 :element-type '(unsigned-byte 8)))
            (deadline (+ (monotonic-ms) timeout-ms))
            (body-off nil)
            (negotiated nil))
        (handler-case
            (loop while (and (null body-off) (< (monotonic-ms) deadline)) do
              (let ((revs (poll-fds (list fd) 200)))
                (when (and (> (length revs) 0)
                           (logtest (aref revs 0) (logior +poll-in+ +poll-hup+ +poll-err+)))
                  (multiple-value-bind (chunk status) (fd-read-octets fd 8192)
                    (cond
                      ((eq status :ok)
                       (setf buf (octets-concat buf chunk))
                       (multiple-value-bind (off neg-proto)
                           (cl-side2:ws-parse-handshake-response
                            buf expected
                            :expected-subprotocol subproto
                            :require-subprotocol require-subproto)
                         (when off
                           (setf body-off off
                                 negotiated neg-proto))))
                      ((member status '(:eof :error))
                       (%cadrlet-close-fd fd)
                       (error 'side2-disconnected :host (ws-client-host client) :reason "EOF during handshake")))))))
          (side2-auth-error (e)
            (%cadrlet-close-fd fd)
            (error 'side2-auth-error
                   :host (ws-client-host client)
                   :reason (cl-side2:side2-error-reason e)))
          (side2-error (e)
            (%cadrlet-close-fd fd)
            (if (typep e 'side2-disconnected)
                (error e)
                (error 'side2-disconnected
                       :host (ws-client-host client)
                       :reason (cl-side2:side2-error-reason e)))))
        (unless body-off
          (%cadrlet-close-fd fd)
          (error 'side2-disconnected :host (ws-client-host client) :reason "handshake timeout"))
        (cl-side2:ws-decoder-reset (ws-client-decoder client))
        (setf (ws-client-fd client) fd
              (ws-client-connected client) t
              (ws-client-negotiated-protocol client) (or negotiated subproto)
              (ws-client-pending-events client) nil)
        ;; Feed any bytes received immediately after HTTP headers into RFC 6455 decoder
        (when (> (length buf) body-off)
          (let ((evs (handler-case
                         (cl-side2:ws-decoder-feed (ws-client-decoder client) buf
                                                   :start body-off :end (length buf))
                       (side2-error (e)
                         (ws-close client)
                         (error 'side2-disconnected
                                :host (ws-client-host client)
                                :reason (cl-side2:side2-error-reason e))))))
            (setf (ws-client-pending-events client)
                  (%ws-dispatch-decoded-events client evs))))
        client))))

(defun ws-close (client)
  (when (>= (ws-client-fd client) 0)
    (ignore-errors
      (fd-write-octets (ws-client-fd client)
                       (cl-side2:ws-encode-close-frame :code 1000 :reason "" :mask t)))
    (%cadrlet-close-fd (ws-client-fd client)))
  (cl-side2:ws-decoder-reset (ws-client-decoder client))
  (setf (ws-client-fd client) -1
        (ws-client-connected client) nil
        (ws-client-negotiated-protocol client) nil
        (ws-client-pending-events client) nil))

(defun ws-send-text (client text)
  (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
    (let* ((bytes (cl-side2:string-to-utf8-octets text))
           (frame (cl-side2:ws-encode-frame cl-side2:+ws-opcode-text+ bytes :mask t :fin t)))
      (when (< (fd-write-octets (ws-client-fd client) frame) 0)
        (ws-close client)
        (error 'side2-disconnected :host (ws-client-host client) :reason "write failed")))))

(defun ws-send-binary (client octets)
  (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
    (let ((frame (cl-side2:ws-encode-frame cl-side2:+ws-opcode-binary+ octets :mask t :fin t)))
      (when (< (fd-write-octets (ws-client-fd client) frame) 0)
        (ws-close client)
        (error 'side2-disconnected :host (ws-client-host client) :reason "write failed")))))

(defun ws-send-ping (client)
  (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
    (fd-write-octets (ws-client-fd client)
                     (cl-side2:ws-encode-frame cl-side2:+ws-opcode-ping+ #() :mask t :fin t))))

(defun ws-poll-events (client)
  "Non-blockingly read from socket and return list of (:text STRING) and (:binary OCTETS) events.
Signals SIDE2-DISCONNECTED on EOF/close/protocol-error."
  (let ((events (ws-client-pending-events client)))
    (setf (ws-client-pending-events client) nil)
    (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
      (loop
        (multiple-value-bind (chunk status) (fd-read-octets (ws-client-fd client) 32768)
          (cond
            ((eq status :ok)
             (let ((decoded (handler-case
                                (cl-side2:ws-decoder-feed (ws-client-decoder client) chunk)
                              (side2-error (e)
                                (ws-close client)
                                (error 'side2-disconnected
                                       :host (ws-client-host client)
                                       :reason (cl-side2:side2-error-reason e))))))
               (setf events (nconc events (%ws-dispatch-decoded-events client decoded)))))
            ((eq status :again) (return))
            (t
             (ws-close client)
             (error 'side2-disconnected :host (ws-client-host client) :reason "connection closed"))))))
    events))

(defun ws-poll-messages (client)
  "Non-blockingly read from socket and return list of complete UTF-8 text messages.
Signals SIDE2-DISCONNECTED on EOF/close/error."
  (loop for ev in (ws-poll-events client)
        when (eq (first ev) :text)
          collect (second ev)))

;;; ============================================================================
;;; cl-side2 Transport Adapter over CADRLET's C-Shim ws-client
;;;
;;; Implements cl-side2's generic transport contract without requiring
;;; sb-bsd-sockets, keeping the 32-bit Alpine 128 MB heap lean and preserving
;;; CADRLET's C poll/power/S3-wake loop.
;;; ============================================================================

(defclass cadrlet-ws-transport ()
  ((ws :initarg :ws :initform nil :accessor cadrlet-transport-ws)))

(defmethod cl-side2:transport-state ((tr cadrlet-ws-transport))
  (let ((ws (cadrlet-transport-ws tr)))
    (if (and ws (ws-client-connected ws)) :open :disconnected)))

(defmethod cl-side2:transport-generation ((tr cadrlet-ws-transport))
  (let ((ws (cadrlet-transport-ws tr)))
    (if ws (ws-client-generation ws) 0)))

(defmethod cl-side2:transport-subprotocol ((tr cadrlet-ws-transport))
  (let ((ws (cadrlet-transport-ws tr)))
    (when ws
      (or (ws-client-negotiated-protocol ws)
          (protocol-subprotocol-string (ws-client-protocol ws))))))

(defmethod cl-side2:transport-fd ((tr cadrlet-ws-transport))
  (let ((ws (cadrlet-transport-ws tr)))
    (when (and ws (ws-client-connected ws) (>= (ws-client-fd ws) 0))
      (ws-client-fd ws))))

(defmethod cl-side2:transport-next-deadline-ms ((tr cadrlet-ws-transport) now-ms)
  (declare (ignore tr now-ms))
  nil)

(defmethod cl-side2:transport-connect ((tr cadrlet-ws-transport))
  (let ((ws (cadrlet-transport-ws tr)))
    (unless ws
      (error 'side2-disconnected :reason "no ws-client attached"))
    (ws-connect ws)
    tr))

(defmethod cl-side2:transport-close ((tr cadrlet-ws-transport) &key (code 1000) (reason "client close"))
  (declare (ignore code reason))
  (let ((ws (cadrlet-transport-ws tr)))
    (when ws (ws-close ws)))
  tr)

(defmethod cl-side2:transport-send-text ((tr cadrlet-ws-transport) text)
  (let ((ws (cadrlet-transport-ws tr)))
    (unless (and ws (ws-client-connected ws))
      (error 'side2-disconnected :reason "transport is not connected"))
    (ws-send-text ws text)
    t))

(defmethod cl-side2:transport-send-binary ((tr cadrlet-ws-transport) octets)
  (let ((ws (cadrlet-transport-ws tr)))
    (unless (and ws (ws-client-connected ws))
      (error 'side2-disconnected :reason "transport is not connected"))
    (ws-send-binary ws octets)
    t))

(defmethod cl-side2:transport-poll ((tr cadrlet-ws-transport) now-ms)
  (declare (ignore now-ms))
  (let ((ws (cadrlet-transport-ws tr)))
    (when (and ws (ws-client-connected ws))
      (ws-poll-events ws))))
