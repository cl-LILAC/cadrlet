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
  (endpoints nil) ; (host port path &optional tls-p)
  (tls-p nil)
  (tls-ca-file nil)
  (active-endpoint-idx 0 :type fixnum)
  (token "" :type string)
  (protocol :v1)
  (negotiated-protocol nil)
  (generation 0 :type integer)
  (fd -1 :type fixnum)
  (connected nil)
  (stream nil)
  (pending-events nil))

(defmethod print-object ((client ws-client) stream)
  ;; Never print a token, queued handshake, URL, nested notifications or keys.
  (print-unreadable-object (client stream :type t)
    (format stream "~A ~A ~A" (ws-client-protocol client)
            (if (ws-client-tls-p client) "WSS" "WS")
            (if (ws-client-connected client) "connected" "offline"))))

(defun %parsed-endpoints (spec)
  (cond
    ((stringp spec) (cl-side2:parse-ws-urls spec))
    ((and (consp spec) (stringp (first spec)) (integerp (second spec))
          (stringp (third spec)) (<= 3 (length spec) 4)
          (member (fourth spec) '(nil t)))
     (list (cl-side2:make-ws-endpoint :host (first spec) :port (second spec)
                                    :path (third spec) :tls-p (fourth spec))))
    ((listp spec) (loop for item in spec nconc (%parsed-endpoints item)))
    (t (error 'cl-side2:side2-protocol-error :reason "invalid WebSocket route"))))

(defun parse-ws-url-list (spec)
  "Return (host port path) for WS and (host port path t) for verified WSS."
  (loop for ep in (cl-side2:validate-ws-endpoints (%parsed-endpoints spec))
        collect (list* (cl-side2:ws-endpoint-host ep) (cl-side2:ws-endpoint-port ep)
                       (cl-side2:ws-endpoint-path ep) (when (cl-side2:ws-endpoint-tls-p ep)
                                                      (list t)))))

(defun make-ws-client-from-urls (urls &key (token "") (protocol :v1) tls-ca-file)
  "Create a WS-CLIENT with one or more alternative routes and a shared trust policy."
  (let ((eps (parse-ws-url-list urls)))
    (when (null eps)
      (error 'side2-disconnected :reason "no WebSocket endpoint URLs configured"))
    (destructuring-bind (h p path &optional tls) (first eps)
      (when (and tls-ca-file (not tls))
        (error 'side2-disconnected :reason "a TLS trust file requires WSS"))
      (make-ws-client :host h :port p :path path :tls-p tls
                      :endpoints eps :tls-ca-file tls-ca-file
                      :token (or token "") :protocol protocol))))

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

(defun %check-connect-cancel (fd)
  (when (and (>= fd 0) (plusp (aref (poll-fds (list fd) 0) 0)))
    (error 'side2-disconnected :reason "Connection cancelled")))

(defun %ws-connect-one-endpoint (client host port path tls subproto require-subproto timeout-ms cancel-fd)
  "Connect the native socket and hand I/O, verification and framing to cl-side2."
  (let* ((deadline (+ (cl-side2:monotonic-ms) timeout-ms))
         (target (if (string-equal host "localhost") "127.0.0.1" host))
         (fd (if (minusp cancel-fd) (%cadrlet-tcp-connect target port timeout-ms)
                 (%cadrlet-tcp-connect-cancel target port timeout-ms cancel-fd)))
         (tr nil) (free-tls nil) (owned t))
    (when (minusp fd)
      (error 'side2-disconnected :host host :reason "TCP connection failed"))
    (labels ((release ()
               (when owned
                 (setf owned nil)
                 (unwind-protect (when free-tls (funcall free-tls))
                   (%cadrlet-close-fd fd))))
             (plain-read (buf)
               (multiple-value-bind (n status) (fd-read-into fd buf)
                 (when (eq status :error)
                   (error 'side2-disconnected :host host :reason "socket read failed"))
                 (values n status))))
      (unwind-protect
           (multiple-value-bind (read write cleanup interest)
               (if tls
                   (cl-side2:open-verified-tls-io fd host :ca-file (ws-client-tls-ca-file client))
                   (values #'plain-read (lambda (buf start end) (%ws-write fd buf start end))))
             (setf free-tls cleanup)
             (%check-connect-cancel cancel-fd)
             (let ((left (- deadline (cl-side2:monotonic-ms))))
               (unless (plusp left)
                 (error 'side2-disconnected :host host :reason "connection timed out"))
               (setf tr (cl-side2:open-ws-stream
                         fd read write #'release :interest-fn interest
                         :host host :port port :path path :subprotocol subproto
                         :require-subprotocol require-subproto :handshake-timeout-ms left
                         :ping-interval-ms 25000
                         :token (when (plusp (length (ws-client-token client)))
                                  (ws-client-token client)))))
             (loop for now = (cl-side2:monotonic-ms)
                   for events = (progn (%check-connect-cancel cancel-fd)
                                       (cl-side2:transport-poll tr now))
                   do (case (caar events)
                        (:open
                         (setf (ws-client-host client) host (ws-client-port client) port
                               (ws-client-path client) path (ws-client-fd client) fd
                               (ws-client-tls-p client) tls
                               (ws-client-connected client) t (ws-client-stream client) tr
                               (ws-client-negotiated-protocol client) (cl-side2:transport-subprotocol tr)
                               (ws-client-pending-events client) (cdr events))
                         (return client))
                        (:error (error (second (first events))))
                        (:close (error 'side2-disconnected :host host :reason "EOF during handshake")))
                      (poll-fds (list fd cancel-fd) (max 0 (- deadline (cl-side2:monotonic-ms)))
                                (if (cl-side2:transport-wants-write-p tr) fd -1))))
        (unless (and tr (eq tr (ws-client-stream client)))
          (if tr (cl-side2:transport-close tr) (release)))))))

(defun ws-connect (client &key (timeout-ms 4000) (cancel-fd -1))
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
                              (ws-client-path client)
                              (ws-client-tls-p client)))))
         (n-eps (length eps))
         (deadline (+ (cl-side2:monotonic-ms) timeout-ms))
         (last-err nil))
    (cl-side2:validate-ws-endpoints (%parsed-endpoints eps)
                                  :authenticated (plusp (length (ws-client-token client))))
    (when (and (ws-client-tls-ca-file client) (not (fourth (first eps))))
      (error 'side2-disconnected :reason "a TLS trust file requires WSS"))
    (loop for ep in eps
          for idx from 0
          for left = (- deadline (cl-side2:monotonic-ms))
          for ep-timeout = (if (< idx (1- n-eps)) (min 1800 (ceiling left (- n-eps idx))) left)
          while (plusp ep-timeout) do
            (%check-connect-cancel cancel-fd)
            (destructuring-bind (h p path &optional tls) ep
              (handler-case
                  (progn
                    (%ws-connect-one-endpoint client h p path tls subproto require-subproto ep-timeout cancel-fd)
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
