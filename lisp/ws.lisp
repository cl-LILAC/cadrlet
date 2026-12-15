(in-package #:cadrlet)

;;; ============================================================================
;;; Conditions (surface cleanly in the inline Lisp Restart strip)
;;; ============================================================================

(define-condition side2-error (error)
  ((host :initarg :host :initform "unknown" :reader side2-error-host)
   (reason :initarg :reason :initform "" :reader side2-error-reason))
  (:report (lambda (c s)
             (format s "side2 error (~A): ~A" (side2-error-host c) (side2-error-reason c)))))

(define-condition side2-disconnected (side2-error) ())
(define-condition side2-auth-error (side2-error) ())

;;; ============================================================================
;;; Pure Common Lisp SHA-1 & Base64 (RFC 6455 Sec-WebSocket-Accept verification)
;;; ============================================================================

(defun u32 (x) (logand x #xffffffff))

(defun rol32 (x n)
  (logior (logand (ash x n) #xffffffff)
          (ash (logand x #xffffffff) (- n 32))))

(defun sha1-octets (octets)
  "Compute 20-byte SHA-1 digest of byte vector OCTETS."
  (let* ((len (length octets))
         (bit-len (* len 8))
         (rem (mod (+ len 9) 64))
         (pad-zeros (if (zerop rem) 0 (- 64 rem)))
         (total (+ len 1 pad-zeros 8))
         (msg (make-array total :element-type '(unsigned-byte 8) :initial-element 0)))
    (replace msg octets)
    (setf (aref msg len) #x80)
    (loop for i below 8
          do (setf (aref msg (+ len 1 pad-zeros i))
                   (ldb (byte 8 (* 8 (- 7 i))) bit-len)))
    (let ((h0 #x67452301)
          (h1 #xefcdab89)
          (h2 #x98badcfe)
          (h3 #x10325476)
          (h4 #xc3d2e1f0)
          (w (make-array 80 :element-type '(unsigned-byte 32) :initial-element 0)))
      (loop for off from 0 below total by 64 do
        (dotimes (i 16)
          (let ((b (+ off (* i 4))))
            (setf (aref w i)
                  (logior (ash (aref msg b) 24)
                          (ash (aref msg (+ b 1)) 16)
                          (ash (aref msg (+ b 2)) 8)
                          (aref msg (+ b 3))))))
        (loop for i from 16 below 80 do
          (setf (aref w i)
                (rol32 (logxor (aref w (- i 3))
                               (aref w (- i 8))
                               (aref w (- i 14))
                               (aref w (- i 16)))
                       1)))
        (let ((a h0) (b h1) (c h2) (d h3) (e h4))
          (dotimes (i 80)
            (multiple-value-bind (f k)
                (cond
                  ((< i 20) (values (logior (logand b c) (logand (u32 (lognot b)) d)) #x5a827999))
                  ((< i 40) (values (logxor b c d) #x6ed9eba1))
                  ((< i 60) (values (logior (logand b c) (logand b d) (logand c d)) #x8f1bbcdc))
                  (t        (values (logxor b c d) #xca62c1d6)))
              (let ((temp (u32 (+ (rol32 a 5) f e k (aref w i)))))
                (setf e d d c c (rol32 b 30) b a a temp))))
          (setf h0 (u32 (+ h0 a))
                h1 (u32 (+ h1 b))
                h2 (u32 (+ h2 c))
                h3 (u32 (+ h3 d))
                h4 (u32 (+ h4 e)))))
      (let ((out (make-array 20 :element-type '(unsigned-byte 8))))
        (loop for h in (list h0 h1 h2 h3 h4)
              for idx from 0 by 4 do
                (setf (aref out idx)       (ldb (byte 8 24) h)
                      (aref out (+ idx 1)) (ldb (byte 8 16) h)
                      (aref out (+ idx 2)) (ldb (byte 8 8) h)
                      (aref out (+ idx 3)) (ldb (byte 8 0) h)))
        out))))

(defparameter *b64-alpha*
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

(defun base64-encode (octets)
  (let ((len (length octets)))
    (with-output-to-string (out)
      (loop for i from 0 below len by 3 do
        (let* ((b0 (aref octets i))
               (has1 (< (+ i 1) len))
               (has2 (< (+ i 2) len))
               (b1 (if has1 (aref octets (+ i 1)) 0))
               (b2 (if has2 (aref octets (+ i 2)) 0))
               (n (logior (ash b0 16) (ash b1 8) b2)))
          (write-char (char *b64-alpha* (ldb (byte 6 18) n)) out)
          (write-char (char *b64-alpha* (ldb (byte 6 12) n)) out)
          (write-char (if has1 (char *b64-alpha* (ldb (byte 6 6) n)) #\=) out)
          (write-char (if has2 (char *b64-alpha* (ldb (byte 6 0) n)) #\=) out))))))

(defun ws-expected-accept (key-b64)
  (base64-encode
   (sha1-octets
    (sb-ext:string-to-octets
     (concatenate 'string key-b64 "258EAFA5-E914-47DA-95CA-C5AB0DC85B11")
     :external-format :utf-8))))

;;; ============================================================================
;;; RFC 6455 Frame Encoder / Decoder
;;; ============================================================================

(defun random-bytes (n)
  (let ((buf (make-array n :element-type '(unsigned-byte 8))))
    (dotimes (i n)
      (setf (aref buf i) (random 256)))
    buf))

(defun ws-encode-frame (opcode payload-octets &key (mask t))
  "Encode an RFC 6455 WebSocket frame (FIN=1)."
  (let* ((plen (length payload-octets))
         (hdr-len (+ 2
                     (cond ((< plen 126) 0)
                           ((< plen 65536) 2)
                           (t 8))
                     (if mask 4 0)))
         (out (make-array (+ hdr-len plen) :element-type '(unsigned-byte 8)))
         (pos 0))
    (setf (aref out 0) (logior #x80 (logand opcode #x0f)))
    (incf pos)
    (let ((mask-bit (if mask #x80 0)))
      (cond
        ((< plen 126)
         (setf (aref out pos) (logior mask-bit plen))
         (incf pos))
        ((< plen 65536)
         (setf (aref out pos) (logior mask-bit 126)
               (aref out (+ pos 1)) (ldb (byte 8 8) plen)
               (aref out (+ pos 2)) (ldb (byte 8 0) plen))
         (incf pos 3))
        (t
         (setf (aref out pos) (logior mask-bit 127))
         (incf pos)
         (dotimes (i 8)
           (setf (aref out (+ pos i)) (ldb (byte 8 (* 8 (- 7 i))) plen)))
         (incf pos 8))))
    (if mask
        (let ((mkey (random-bytes 4)))
          (dotimes (i 4) (setf (aref out (+ pos i)) (aref mkey i)))
          (incf pos 4)
          (dotimes (i plen)
            (setf (aref out (+ pos i))
                  (logxor (aref payload-octets i) (aref mkey (logand i 3))))))
        (replace out payload-octets :start1 pos))
    out))

(defun ws-decode-frame (buf)
  "Try to decode one RFC 6455 frame from BUF.
Returns (values fin opcode payload-octets consumed) or (values nil nil nil 0) if incomplete."
  (let ((len (length buf)))
    (when (< len 2)
      (return-from ws-decode-frame (values nil nil nil 0)))
    (let* ((b0 (aref buf 0))
           (b1 (aref buf 1))
           (fin (logtest b0 #x80))
           (opcode (logand b0 #x0f))
           (masked (logtest b1 #x80))
           (plen (logand b1 #x7f))
           (pos 2))
      (cond
        ((= plen 126)
         (when (< len 4) (return-from ws-decode-frame (values nil nil nil 0)))
         (setf plen (logior (ash (aref buf 2) 8) (aref buf 3))
               pos 4))
        ((= plen 127)
         (when (< len 10) (return-from ws-decode-frame (values nil nil nil 0)))
         (setf plen 0)
         (dotimes (i 8)
           (setf plen (logior (ash plen 8) (aref buf (+ 2 i)))))
         (setf pos 10)))
      (let ((need (+ pos (if masked 4 0) plen)))
        (when (< len need)
          (return-from ws-decode-frame (values nil nil nil 0)))
        (let ((payload (make-array plen :element-type '(unsigned-byte 8))))
          (if masked
              (let ((m0 (aref buf pos))
                    (m1 (aref buf (+ pos 1)))
                    (m2 (aref buf (+ pos 2)))
                    (m3 (aref buf (+ pos 3)))
                    (pstart (+ pos 4)))
                (dotimes (i plen)
                  (let ((m (case (logand i 3) (0 m0) (1 m1) (2 m2) (3 m3))))
                    (setf (aref payload i) (logxor (aref buf (+ pstart i)) m)))))
              (replace payload buf :start2 pos :end2 (+ pos plen)))
          (values fin opcode payload need))))))

;;; ============================================================================
;;; URL Parser & Client Socket Object
;;; ============================================================================

(defstruct ws-client
  (host "" :type string)
  (port 8782 :type fixnum)
  (path "/v1" :type string)
  (token "" :type string)
  (fd -1 :type fixnum)
  (connected nil)
  (rx-buf (make-array 0 :element-type '(unsigned-byte 8)))
  (frag-opcode nil)
  (frag-chunks nil))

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

(defun find-crlf-crlf (buf)
  (let ((len (length buf)))
    (loop for i from 0 below (- len 3)
          when (and (= (aref buf i) 13)
                    (= (aref buf (+ i 1)) 10)
                    (= (aref buf (+ i 2)) 13)
                    (= (aref buf (+ i 3)) 10))
            return (+ i 4))))

(declaim (ftype (function (t) t) ws-close))

(defun ws-connect (client &key (timeout-ms 4000))
  "Connect WS-CLIENT TCP socket and perform RFC 6455 HTTP/1.1 Upgrade handshake."
  (ws-close client)
  (let ((fd (%cadrlet-tcp-connect (ws-client-host client)
                                  (ws-client-port client)
                                  timeout-ms)))
    (when (< fd 0)
      (error 'side2-disconnected
             :host (ws-client-host client)
             :reason (format nil "TCP connect failed (~A:~D)"
                             (ws-client-host client) (ws-client-port client))))
    (let* ((key (base64-encode (random-bytes 16)))
           (expected (ws-expected-accept key))
           (req (format nil
                        "GET ~A HTTP/1.1~C~CHost: ~A:~D~C~CUpgrade: websocket~C~CConnection: Upgrade~C~CSec-WebSocket-Key: ~A~C~CSec-WebSocket-Version: 13~C~CSec-WebSocket-Protocol: side2.phone.v1~C~C~A~C~C"
                        (ws-client-path client) #\Return #\Newline
                        (ws-client-host client) (ws-client-port client) #\Return #\Newline
                        #\Return #\Newline
                        #\Return #\Newline
                        key #\Return #\Newline
                        #\Return #\Newline
                        #\Return #\Newline
                        (if (> (length (ws-client-token client)) 0)
                            (format nil "Authorization: Bearer ~A~C~C"
                                    (ws-client-token client) #\Return #\Newline)
                            "")
                        #\Return #\Newline)))
      (when (< (fd-write-string fd req) 0)
        (%cadrlet-close-fd fd)
        (error 'side2-disconnected :host (ws-client-host client) :reason "handshake write failed"))
      ;; Read HTTP upgrade response headers within timeout
      (let ((buf (make-array 0 :element-type '(unsigned-byte 8)))
            (deadline (+ (monotonic-ms) timeout-ms))
            (hdr-end nil))
        (loop while (and (null hdr-end) (< (monotonic-ms) deadline)) do
          (let ((revs (poll-fds (list fd) 200)))
            (when (and (> (length revs) 0) (logtest (aref revs 0) (logior +poll-in+ +poll-hup+ +poll-err+)))
              (multiple-value-bind (chunk status) (fd-read-octets fd 8192)
                (cond
                  ((eq status :ok)
                   (setf buf (octets-concat buf chunk)
                         hdr-end (find-crlf-crlf buf)))
                  ((member status '(:eof :error))
                   (%cadrlet-close-fd fd)
                   (error 'side2-disconnected :host (ws-client-host client) :reason "EOF during handshake")))))))
        (unless hdr-end
          (%cadrlet-close-fd fd)
          (error 'side2-disconnected :host (ws-client-host client) :reason "handshake timeout"))
        (let* ((hdr-str (sb-ext:octets-to-string (subseq buf 0 hdr-end) :external-format :latin-1))
               (first-crlf (position #\Return hdr-str))
               (status-line (subseq hdr-str 0 (or first-crlf (length hdr-str)))))
          (cond
            ((search " 401 " status-line)
             (%cadrlet-close-fd fd)
             (error 'side2-auth-error :host (ws-client-host client) :reason "401 Unauthorized (bad phone_token)"))
            ((not (search " 101 " status-line))
             (%cadrlet-close-fd fd)
             (error 'side2-disconnected :host (ws-client-host client)
                    :reason (format nil "upgrade rejected: ~A" status-line)))
            ((not (search expected hdr-str :test #'char-equal))
             (%cadrlet-close-fd fd)
             (error 'side2-disconnected :host (ws-client-host client) :reason "bad Sec-WebSocket-Accept"))
            (t
             (setf (ws-client-fd client) fd
                   (ws-client-connected client) t
                   (ws-client-rx-buf client) (subseq buf hdr-end)
                   (ws-client-frag-opcode client) nil
                   (ws-client-frag-chunks client) nil)
             client)))))))

(defun ws-close (client)
  (when (>= (ws-client-fd client) 0)
    (ignore-errors
      (fd-write-octets (ws-client-fd client) (ws-encode-frame #x8 #() :mask t)))
    (%cadrlet-close-fd (ws-client-fd client)))
  (setf (ws-client-fd client) -1
        (ws-client-connected client) nil
        (ws-client-rx-buf client) (make-array 0 :element-type '(unsigned-byte 8))
        (ws-client-frag-opcode client) nil
        (ws-client-frag-chunks client) nil))

(defun ws-send-text (client text)
  (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
    (let* ((bytes (sb-ext:string-to-octets text :external-format :utf-8))
           (frame (ws-encode-frame #x1 bytes :mask t)))
      (when (< (fd-write-octets (ws-client-fd client) frame) 0)
        (ws-close client)
        (error 'side2-disconnected :host (ws-client-host client) :reason "write failed")))))

(defun ws-send-ping (client)
  (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
    (fd-write-octets (ws-client-fd client) (ws-encode-frame #x9 #() :mask t))))

(defun ws-poll-messages (client)
  "Non-blockingly read from socket and return list of complete UTF-8 text messages.
Signals SIDE2-DISCONNECTED on EOF/close/error."
  (when (and (ws-client-connected client) (>= (ws-client-fd client) 0))
    (loop
      (multiple-value-bind (chunk status) (fd-read-octets (ws-client-fd client) 32768)
        (cond
          ((eq status :ok)
           (setf (ws-client-rx-buf client)
                 (octets-concat (ws-client-rx-buf client) chunk)))
          ((eq status :again) (return))
          (t
           (ws-close client)
           (error 'side2-disconnected :host (ws-client-host client) :reason "connection closed"))))))
  (let ((messages nil))
    (loop
      (multiple-value-bind (fin opcode payload consumed)
          (ws-decode-frame (ws-client-rx-buf client))
        (when (zerop consumed) (return))
        (setf (ws-client-rx-buf client) (subseq (ws-client-rx-buf client) consumed))
        (cond
          ;; Ping -> respond with Pong
          ((= opcode #x9)
           (when (>= (ws-client-fd client) 0)
             (fd-write-octets (ws-client-fd client) (ws-encode-frame #xa payload :mask t))))
          ;; Pong -> ignore
          ((= opcode #xa) nil)
          ;; Close
          ((= opcode #x8)
           (ws-close client)
           (error 'side2-disconnected :host (ws-client-host client) :reason "server closed WebSocket"))
          ;; Text or continuation
          ((or (= opcode #x1) (= opcode #x0))
           (if (= opcode #x1)
               (if fin
                   (push (sb-ext:octets-to-string payload :external-format :utf-8) messages)
                   (setf (ws-client-frag-opcode client) #x1
                         (ws-client-frag-chunks client) (list payload)))
               (when (ws-client-frag-opcode client)
                 (push payload (ws-client-frag-chunks client))
                 (when fin
                   (let* ((chunks (nreverse (ws-client-frag-chunks client)))
                          (total (reduce #'+ chunks :key #'length))
                          (full (make-array total :element-type '(unsigned-byte 8)))
                          (off 0))
                     (dolist (c chunks)
                       (replace full c :start1 off)
                       (incf off (length c)))
                     (setf (ws-client-frag-opcode client) nil
                           (ws-client-frag-chunks client) nil)
                     (push (sb-ext:octets-to-string full :external-format :utf-8) messages)))))))))
    (nreverse messages)))
