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
  (endpoints nil) ; list of (host port path) fallback candidates (e.g. LAN + Tailscale)
  (active-endpoint-idx 0 :type fixnum)
  (token "" :type string)
  (protocol :v1)
  (negotiated-protocol nil)
  (generation 0 :type integer)
  (fd -1 :type fixnum)
  (connected nil)
  (stream nil)
  (pending-events nil))

(defun parse-ws-url-list (spec)
  "Use the shared URL parser and retain Cadrlet's (host port path) configuration format."
  (cond
    ((stringp spec)
     (loop for endpoint in (cl-side2:parse-ws-urls spec)
           do (when (cl-side2:ws-endpoint-tls-p endpoint)
                (error "wss:// requires a Tailscale/SSH tunnel. Use ws:// over Tailscale or ssh -L"))
           collect (list (cl-side2:ws-endpoint-host endpoint)
                         (cl-side2:ws-endpoint-port endpoint)
                         (cl-side2:ws-endpoint-path endpoint))))
    ((and (consp spec) (stringp (first spec)) (integerp (second spec)) (stringp (third spec)))
     (list spec))
    ((listp spec) (loop for item in spec nconc (parse-ws-url-list item)))))

(defun make-ws-client-from-urls (urls &key (token "") (protocol :v1))
  "Create a WS-CLIENT with one or more fallback endpoints (e.g. LAN + Tailscale)."
  (let ((eps (parse-ws-url-list urls)))
    (when (null eps)
      (error 'side2-disconnected :reason "no WebSocket endpoint URLs configured"))
    (destructuring-bind (h p path) (first eps)
      (make-ws-client :host h :port p :path path
                      :endpoints eps
                      :active-endpoint-idx 0
                      :token (or token "")
                      :protocol protocol))))

(defun ws-client-url-summary (client)
  "Human-readable endpoint label (shows active endpoint + fallback count)."
  (let* ((eps (ws-client-endpoints client))
         (extra (max 0 (1- (length eps)))))
    (if (> extra 0)
        (format nil "~A:~D (+~D)" (ws-client-host client) (ws-client-port client) extra)
        (format nil "~A:~D" (ws-client-host client) (ws-client-port client)))))

(defun ws-close (client)
  (let ((tr (shiftf (ws-client-stream client) nil)))
    (when tr (cl-side2:transport-close tr)))
  (setf (ws-client-fd client) -1
        (ws-client-connected client) nil
        (ws-client-negotiated-protocol client) nil
        (ws-client-pending-events client) nil))

(defun %ws-write (fd octets start end)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (sb-sys:with-pinned-objects (octets)
    (let ((n (%cadrlet-socket-send fd (sb-sys:sap+ (sb-sys:vector-sap octets) start)
                                   (- end start))))
      (cond ((plusp n) n)
            ((= n -2) :again)
            (t (error 'side2-disconnected :reason "socket write failed"))))))

(defun %ws-connect-one-endpoint (client host port path subproto require-subproto timeout-ms)
  "Use the native dialer, then let cl-side2 own the socket and WebSocket protocol."
  (let ((fd (%cadrlet-tcp-connect host port timeout-ms)))
    (when (minusp fd)
      (error 'side2-disconnected :host host :reason (format nil "TCP connect failed (~A:~D)" host port)))
    (let ((tr (cl-side2:open-ws-stream
               fd (lambda (buf)
                    (multiple-value-bind (n status) (fd-read-into fd buf)
                      (when (eq status :error)
                        (error 'side2-disconnected :host host :reason "socket read failed"))
                      (values n status)))
               (lambda (buf start end) (%ws-write fd buf start end))
               (lambda () (%cadrlet-close-fd fd))
               :host host :port port :path path :subprotocol subproto
               :require-subprotocol require-subproto :handshake-timeout-ms timeout-ms
               :ping-interval-ms 25000
               :token (when (plusp (length (ws-client-token client))) (ws-client-token client)))))
      (unwind-protect
           (loop for now = (cl-side2:monotonic-ms)
                 for events = (cl-side2:transport-poll tr now)
                 do (case (caar events)
                      (:open
                       (setf (ws-client-host client) host (ws-client-port client) port
                             (ws-client-path client) path (ws-client-fd client) fd
                             (ws-client-connected client) t (ws-client-stream client) tr
                             (ws-client-negotiated-protocol client) (cl-side2:transport-subprotocol tr)
                             (ws-client-pending-events client) (cdr events))
                       (return client))
                      (:error (error (second (first events))))
                      (:close (error 'side2-disconnected :host host :reason "EOF during handshake")))
                    (poll-fds (list fd) (max 0 (- (cl-side2:transport-next-deadline-ms tr now) now))
                              (if (cl-side2:transport-wants-write-p tr) fd -1)))
        (unless (eq tr (ws-client-stream client)) (cl-side2:transport-close tr))))))

(defun ws-connect (client &key (timeout-ms 4000))
  "Connect WS-CLIENT TCP socket and perform RFC 6455 HTTP/1.1 Upgrade handshake via cl-side2.
Iterates configured fallback endpoints (e.g. LAN + Tailscale) until one succeeds."
  (ws-close client)
  (incf (ws-client-generation client))
  (let* ((proto (or (ws-client-protocol client) *side2-default-protocol* :v1))
         (subproto (protocol-subprotocol-string proto))
         (require-subproto (eq proto :v2))
         (eps (or (ws-client-endpoints client)
                  (list (list (ws-client-host client)
                              (ws-client-port client)
                              (ws-client-path client)))))
         (n-eps (length eps))
         (last-err nil))
    (loop for ep in eps
          for idx from 0
          for ep-timeout = (if (< idx (1- n-eps)) (min timeout-ms 1800) timeout-ms) do
            (destructuring-bind (h p path) ep
              (handler-case
                  (progn
                    (%ws-connect-one-endpoint client h p path subproto require-subproto ep-timeout)
                    (setf (ws-client-active-endpoint-idx client) idx)
                    (return-from ws-connect client))
                (side2-auth-error (e)
                  ;; Never mask 401/403 auth errors by falling through silently
                  (error e))
                (side2-error (e)
                  (setf last-err e)))))
    (if last-err
        (error last-err)
        (error 'side2-disconnected
               :host (ws-client-host client)
               :reason "all WebSocket endpoints failed"))))

(defun ws-send-text (client text)
  (when (ws-client-stream client)
    (cl-side2:transport-send-text (ws-client-stream client) text)))

(defun ws-send-binary (client octets)
  (when (ws-client-stream client)
    (cl-side2:transport-send-binary (ws-client-stream client) octets)))

(defun ws-wait-ms (client timeout-ms)
  "Bound the UI sleep by pending frames and the shared keepalive deadline."
  (let ((tr (and client (ws-client-stream client))))
    (cond ((null tr) timeout-ms)
          ((ws-client-pending-events client) 0)
          (t (let* ((now (cl-side2:monotonic-ms))
                    (due (cl-side2:transport-next-deadline-ms tr now)))
               (if due (min timeout-ms (max 0 (- due now))) timeout-ms))))))

(defun ws-poll-events (client)
  "Deliver frames in order, including frames coalesced with the HTTP upgrade."
  (let* ((tr (ws-client-stream client))
         (events (or (shiftf (ws-client-pending-events client) nil)
                     (and tr (cl-side2:transport-poll tr (cl-side2:monotonic-ms))))))
    (loop for tail on events
          for (kind payload reason) = (first tail)
          when (member kind '(:close :error)) do
            ;; Return data preceding EOF before reporting the disconnect.
            (when (eq tail events)
              (ws-close client)
              (if (eq kind :error)
                  (error payload)
                  (error 'side2-disconnected :host (ws-client-host client)
                         :reason (format nil "server closed WebSocket (~D ~A)" payload reason))))
            (setf (ws-client-pending-events client) tail)
            (return (ldiff events tail))
          finally (return events))))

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
  (let* ((ws (cadrlet-transport-ws tr)) (stream (and ws (ws-client-stream ws))))
    (when stream (if (ws-client-pending-events ws) now-ms
                     (cl-side2:transport-next-deadline-ms stream now-ms)))))

(defmethod cl-side2:transport-wants-write-p ((tr cadrlet-ws-transport))
  (let* ((ws (cadrlet-transport-ws tr)) (stream (and ws (ws-client-stream ws))))
    (and stream (cl-side2:transport-wants-write-p stream))))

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
