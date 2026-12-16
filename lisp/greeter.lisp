(in-package #:cadrlet)

(defvar *cadrlet-version* "0.1.0")

;;; ============================================================================
;;; PAM-Backed Greeter Mode (`cadrlet --greeter`) over greetd IPC ($GREETD_SOCK)
;;; ============================================================================

(defun greetd-encode-frame (json-str)
  "Encode JSON-STR as greetd IPC frame: 4-byte native (little-endian) uint32 len + UTF-8 bytes."
  (let* ((payload (sb-ext:string-to-octets json-str :external-format :utf-8))
         (len (length payload))
         (buf (make-array (+ 4 len) :element-type '(unsigned-byte 8))))
    (setf (aref buf 0) (ldb (byte 8 0) len)
          (aref buf 1) (ldb (byte 8 8) len)
          (aref buf 2) (ldb (byte 8 16) len)
          (aref buf 3) (ldb (byte 8 24) len))
    (replace buf payload :start1 4)
    buf))

(defun greetd-decode-length (hdr4)
  "Decode 4-byte little-endian uint32 greetd IPC length header."
  (logior (aref hdr4 0)
          (ash (aref hdr4 1) 8)
          (ash (aref hdr4 2) 16)
          (ash (aref hdr4 3) 24)))

(defun greetd-exchange (fd req-ht)
  "Send one JSON request object over greetd Unix socket FD and read the JSON response."
  (let* ((frame (greetd-encode-frame (json-stringify req-ht)))
         (written (fd-write-octets fd frame)))
    (when (< written (length frame))
      (return-from greetd-exchange (values nil "greetd IPC write failed")))
    (let ((hdr (fd-read-exact fd 4)))
      (unless hdr
        (return-from greetd-exchange (values nil "greetd IPC closed while reading length")))
      (let ((len (greetd-decode-length hdr)))
        (when (or (zerop len) (> len (* 1024 1024)))
          (return-from greetd-exchange (values nil (format nil "invalid greetd IPC length ~D" len))))
        (let ((body (fd-read-exact fd len)))
          (unless body
            (return-from greetd-exchange (values nil "greetd IPC closed while reading payload")))
          (handler-case
              (values (json-parse (sb-ext:octets-to-string body :external-format :utf-8)) nil)
            (error (e)
              (values nil (format nil "greetd JSON error: ~A" e)))))))))

(defun greetd-authenticate-and-start (sock-path username password session-cmd)
  "Perform full greetd PAM handshake on SOCK-PATH and start SESSION-CMD.
Returns (values ok-p message)."
  (let ((fd (%cadrlet-unix-connect sock-path)))
    (when (< fd 0)
      (return-from greetd-authenticate-and-start
        (values nil (format nil "Cannot connect to GREETD_SOCK (~A)" sock-path))))
    (unwind-protect
         (labels ((fail (msg)
                    (ignore-errors (greetd-exchange fd (jhash "type" "cancel_session")))
                    (return-from greetd-authenticate-and-start (values nil msg))))
           ;; 1. create_session
           (multiple-value-bind (resp err)
               (greetd-exchange fd (jhash "type" "create_session" "username" username))
             (when err (fail err))
             ;; 2. PAM auth loop
             (let ((sent-pw nil))
               (loop repeat 8 do
                 (let ((rtype (or (jget resp "type") "")))
                   (cond
                     ((string= rtype "success")
                      (return))
                     ((string= rtype "error")
                      (fail (or (jget resp "description") "Authentication failed")))
                     ((string= rtype "auth_message")
                      (let* ((mtype (or (jget resp "auth_message_type") "secret"))
                             (req (make-hash-table :test #'equal)))
                        (setf (gethash "type" req) "post_auth_message_response")
                        (cond
                          ((or (string= mtype "secret") (string= mtype "visible"))
                           (when sent-pw
                             (fail (or (jget resp "auth_message") "Additional PAM prompt rejected")))
                           (setf (gethash "response" req) password
                                 sent-pw t))
                          (t nil))
                        (multiple-value-bind (r2 e2) (greetd-exchange fd req)
                          (when e2 (fail e2))
                          (setf resp r2))))
                     (t (fail (format nil "Unexpected greetd response: ~A" rtype)))))))
             ;; 3. start_session
             (let ((sreq (make-hash-table :test #'equal)))
               (setf (gethash "type" sreq) "start_session"
                     (gethash "cmd" sreq) (coerce session-cmd 'vector)
                     (gethash "env" sreq) #())
               (multiple-value-bind (sresp serr) (greetd-exchange fd sreq)
                 (when serr (fail serr))
                 (if (string= (or (jget sresp "type") "") "success")
                     (values t "Authenticated — launching CADRLET...")
                     (fail (or (jget sresp "description") "Failed to start session")))))))
      (%cadrlet-close-fd fd))))

;;; ---- Greeter State & Renderer ----------------------------------------------

(defclass greeter-state ()
  ((username    :initarg :username    :initform "swatson" :accessor gr-username)
   (password    :initarg :password    :initform ""        :accessor gr-password)
   (focus       :initarg :focus       :initform :password :accessor gr-focus)
   (theme       :initarg :theme       :initform :amber    :accessor gr-theme)
   (status      :initarg :status      :initform "READY · PAM AUTHENTICATION" :accessor gr-status)
   (status-kind :initarg :status-kind :initform :ok       :accessor gr-status-kind)
   (sock-path   :initarg :sock-path   :initform nil       :accessor gr-sock-path)
   (session-cmd :initarg :session-cmd :initform '("/usr/local/bin/cadrlet-session") :accessor gr-session-cmd)
   (demo        :initarg :demo        :initform nil       :accessor gr-demo)
   (hw          :initarg :hw          :initform (make-hw-snapshot) :accessor gr-hw)
   (tick        :initarg :tick        :initform 0         :accessor gr-tick)
   (authenticated :initform nil       :accessor gr-authenticated)
   (running     :initform t           :accessor gr-running)))

(defparameter *cadrlet-banner*
  '(" ██████╗ █████╗ ██████╗ ██████╗ ██╗     ███████╗████████╗"
    "██╔════╝██╔══██╗██╔══██╗██╔══██╗██║     ██╔════╝╚══██╔══╝"
    "██║     ███████║██║  ██║██████╔╝██║     █████╗     ██║   "
    "██║     ██╔══██║██║  ██║██╔══██╗██║     ██╔══╝     ██║   "
    "╚██████╗██║  ██║██████╔╝██║  ██║███████╗███████╗   ██║   "
    " ╚═════╝╚═╝  ╚═╝╚═════╝ ╚═╝  ╚═╝╚══════╝╚══════╝   ╚═╝   "))

(defun render-greeter (g gr)
  (let* ((cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (gr-theme gr))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (bar-bg (theme-color th :bar))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (amber (theme-color th :amber))
         (cyan (theme-color th :cyan))
         (green (theme-color th :green))
         (red (theme-color th :red))
         (hw (gr-hw gr))
         (tick (gr-tick gr)))
    (grid-clear g fg bg)
    (setf (cell-grid-cursor-visible g) nil)

    ;; Top telemetry bar
    (grid-fill g 0 0 cols bar-bg fg)
    (grid-put g 0 2 (format nil "~A CADRLET ~A · CONSOLE LISP CYBERDECK"
                            (quad-spinner-char tick) *cadrlet-version*)
              amber bar-bg +attr-bold+)
    (let* ((bat (if (hw-snapshot-bat-pct hw)
                    (format nil "BAT ~D% (~A)" (hw-snapshot-bat-pct hw) (hw-snapshot-bat-status hw))
                    (format nil "MEM ~DM" (hw-snapshot-mem-used-mb hw))))
           (wifi (if (hw-snapshot-wifi-up hw)
                     (if (hw-snapshot-wifi-dbm hw)
                         (format nil "~A ~DdBm" (hw-snapshot-wifi-iface hw) (hw-snapshot-wifi-dbm hw))
                         (format nil "~A UP" (hw-snapshot-wifi-iface hw)))
                     "NET IDLE"))
           (rhs (format nil "~A  ·  ~A  ·  ~A" wifi bat (current-hhmm))))
      (grid-put g 0 (max 2 (- cols (length rhs) 2)) rhs dim bar-bg))

    ;; Centered ASCII/Block CADRLET banner + PAM login card
    (let* ((card-w (min 64 (- cols 6)))
           (card-h 11)
           (banner-h (if (>= rows 24) 7 0))
           (total-h (+ banner-h card-h))
           (y0 (max 2 (floor (- rows total-h) 2)))
           (cx (floor (- cols card-w) 2)))
      ;; Banner
      (when (> banner-h 0)
        (let ((bx (max 1 (floor (- cols 57) 2))))
          (loop for ln in *cadrlet-banner* for i from 0 do
            (grid-put g (+ y0 i) bx ln (if (< i 3) amber fg) bg +attr-bold+ (- cols bx 1)))))

      ;; Login card (double-line cyberdeck frame + shadow)
      (let ((cy (+ y0 banner-h)))
        (grid-fill-rect g cy cx card-h card-w bg2 fg)
        (grid-draw-box g cy cx card-h card-w amber bg2 :double t :shadow-bg bg)
        (grid-put g (+ cy 1) (+ cx 3)
                  (if (gr-demo gr)
                      "OPERATOR LOGIN  [DEMO MODE · ANY PASSWORD]"
                      "OPERATOR LOGIN  [GREETD · PAM]")
                  cyan bg2 +attr-bold+ (- card-w 6))
        (grid-hline g (+ cy 2) (+ cx 2) (- card-w 4) rule bg2)

        ;; Username field
        (let* ((u-foc (eq (gr-focus gr) :username))
               (ubg (if u-foc sel-bg bg))
               (uy (+ cy 4)))
          (grid-put g uy (+ cx 3) "USER" (if u-foc cyan dim) bg2 +attr-bold+)
          (grid-fill g uy (+ cx 11) (- card-w 14) ubg fg-s)
          (grid-put g uy (+ cx 12) (gr-username gr) fg-s ubg (if u-foc +attr-bold+ 0) (- card-w 16))
          (when u-foc
            (setf (cell-grid-cursor-x g) (min (+ cx card-w -4) (+ cx 12 (length (gr-username gr))))
                  (cell-grid-cursor-y g) uy
                  (cell-grid-cursor-visible g) t)))

        ;; Password field (masked with amber dots)
        (let* ((p-foc (eq (gr-focus gr) :password))
               (pbg (if p-foc sel-bg bg))
               (py (+ cy 6))
               (mask (make-string (length (gr-password gr)) :initial-element #\•)))
          (grid-put g py (+ cx 3) "PASS" (if p-foc amber dim) bg2 +attr-bold+)
          (grid-fill g py (+ cx 11) (- card-w 14) pbg fg-s)
          (grid-put g py (+ cx 12) mask amber pbg +attr-bold+ (- card-w 16))
          (when p-foc
            (setf (cell-grid-cursor-x g) (min (+ cx card-w -4) (+ cx 12 (length mask)))
                  (cell-grid-cursor-y g) py
                  (cell-grid-cursor-visible g) t)))

        ;; Status line inside card
        (let* ((sy (+ cy 8))
               (scol (case (gr-status-kind gr)
                       (:err red)
                       (:ok green)
                       (t amber))))
          (grid-put g sy (+ cx 3) (gr-status gr) scol bg2 +attr-bold+ (- card-w 6)))))

    ;; Bottom bar
    (let ((by (1- rows)))
      (grid-fill g by 0 cols bar-bg dim)
      (grid-put g by 2 "Enter authenticate   Tab switch user/pass   Ctrl+U clear   F9 theme" dim bar-bg 0 (- cols 4)))))

(defun run-greeter (&key (username "swatson") (session-cmd '("/usr/local/bin/cadrlet-session"))
                         (theme :amber) (demo nil) (no-intro nil))
  "Run the PAM-backed greetd login screen inside cadrlet-term."
  (ensure-tty-shim)
  (%cadrlet-signals-init)
  (let* ((sig-fd (%cadrlet-signal-fd))
         (sock (sb-ext:posix-getenv "GREETD_SOCK"))
         (raw-ok (zerop (%cadrlet-tty-enter-raw 0))))
    (unwind-protect
         (multiple-value-bind (rows cols) (tty-size 1)
           (let* ((grid (make-grid cols rows))
                  (hw (read-hw-snapshot))
                  (gr (make-instance 'greeter-state
                                     :username (or username "swatson")
                                     :theme (or theme :amber)
                                     :sock-path sock
                                     :session-cmd session-cmd
                                     :demo (or demo (null sock))
                                     :hw hw))
                  (last-tick (monotonic-ms))
                  (last-hw (monotonic-ms))
                  (dirty t))
             (fd-write-string 1 (format nil "~C[?1049h~C[2J" #\Escape #\Escape))
             (unless no-intro
               (play-crt-boot-intro
                grid (gr-theme gr)
                :subtitle "PAM AUTHENTICATION GATE"
                :checks (list (cons "HARDWARE" (format nil "~A · ~Dx~D" (machine-type) cols rows))
                              (cons "POWER"    (if (hw-snapshot-bat-pct hw)
                                                   (format nil "BAT0 ~D% (~A)" (hw-snapshot-bat-pct hw) (hw-snapshot-bat-status hw))
                                                   (format nil "AC · ~D MiB RAM" (hw-snapshot-mem-total-mb hw))))
                              (cons "NETWORK"  (if (hw-snapshot-wifi-up hw)
                                                   (format nil "~A online" (hw-snapshot-wifi-iface hw))
                                                   "bringing up interfaces"))
                              (cons "AUTH"     (if sock "greetd PAM socket ready" "demo auth mode")))))
             (setf (cell-grid-force-full grid) t)
             (loop while (gr-running gr) do
               (when dirty
                 (render-greeter grid gr)
                 (let ((ansi (grid-diff-ansi grid)))
                   (when (> (length ansi) 0) (fd-write-string 1 ansi)))
                 (setf dirty nil))
               (let ((revs (poll-fds (list 0 sig-fd) 220)))
                 (when (logtest (aref revs 0) +poll-in+)
                   (multiple-value-bind (bytes st) (fd-read-octets 0 128)
                     (when (eq st :ok)
                       (dolist (k (decode-key-bytes bytes))
                         (setf dirty t)
                         (cond
                           ((eq k :f9)
                            (let* ((order '(:amber :matrix :paper :slate))
                                   (from (gr-theme gr))
                                   (to (nth (mod (1+ (or (position from order) 0)) (length order)) order)))
                              (dolist (a '(0.33 0.66))
                                (setf (gr-theme gr) (lerp-theme-alist from to a)
                                      (cell-grid-force-full grid) t)
                                (render-greeter grid gr)
                                (fd-write-string 1 (grid-diff-ansi grid))
                                (poll-fds '() 25))
                              (setf (gr-theme gr) to
                                    (cell-grid-force-full grid) t)))
                           ((eq k :tab)
                            (setf (gr-focus gr) (if (eq (gr-focus gr) :password) :username :password)))
                           ((or (eq k :up) (eq k :down))
                            (setf (gr-focus gr) (if (eq (gr-focus gr) :password) :username :password)))
                           ((equal k '(:ctrl #\u))
                            (if (eq (gr-focus gr) :password)
                                (setf (gr-password gr) "")
                                (setf (gr-username gr) "")))
                           ((and (gr-demo gr) (or (eq k :esc) (equal k '(:ctrl #\c))))
                            (setf (gr-running gr) nil))
                           ((eq k :backspace)
                            (if (eq (gr-focus gr) :password)
                                (let ((s (gr-password gr)))
                                  (when (> (length s) 0) (setf (gr-password gr) (subseq s 0 (1- (length s))))))
                                (let ((s (gr-username gr)))
                                  (when (> (length s) 0) (setf (gr-username gr) (subseq s 0 (1- (length s))))))))
                           ((eq k :enter)
                            (if (eq (gr-focus gr) :username)
                                (setf (gr-focus gr) :password)
                                (progn
                                  (setf (gr-status gr) "VERIFYING PAM CREDENTIALS..."
                                        (gr-status-kind gr) :busy)
                                  (render-greeter grid gr)
                                  (fd-write-string 1 (grid-diff-ansi grid))
                                  (if (gr-demo gr)
                                      (setf (gr-status gr) (format nil "DEMO OK -> ~A" (gr-username gr))
                                            (gr-status-kind gr) :ok
                                            (gr-authenticated gr) t
                                            (gr-running gr) nil)
                                      (multiple-value-bind (ok msg)
                                          (greetd-authenticate-and-start
                                           (gr-sock-path gr) (gr-username gr) (gr-password gr) (gr-session-cmd gr))
                                        (setf (gr-password gr) "")
                                        (if ok
                                            (setf (gr-status gr) msg
                                                  (gr-status-kind gr) :ok
                                                  (gr-authenticated gr) t
                                                  (gr-running gr) nil)
                                            (setf (gr-status gr) msg
                                                  (gr-status-kind gr) :err)))))))
                           ((characterp k)
                            (if (eq (gr-focus gr) :password)
                                (setf (gr-password gr) (concatenate 'string (gr-password gr) (string k)))
                                (setf (gr-username gr) (concatenate 'string (gr-username gr) (string k))))))))))
                 (when (logtest (aref revs 1) +poll-in+)
                   (dolist (s (drain-signals))
                     (cond
                       ((= s +sig-winch+)
                        (multiple-value-bind (r c) (tty-size 1)
                          (setf grid (make-grid c r) dirty t)))
                       ((or (= s +sig-term+) (= s +sig-int+))
                        (setf (gr-running gr) nil)))))
                 (let ((now (monotonic-ms)))
                   (when (> (- now last-tick) 260)
                     (incf (gr-tick gr))
                     (setf last-tick now dirty t))
                   (when (> (- now last-hw) 5000)
                     (setf (gr-hw gr) (read-hw-snapshot) last-hw now dirty t)))))
             (if (gr-authenticated gr) 0 1)))
      (fd-write-string 1 (format nil "~C[0m~C[?25h~C[?1049l" #\Escape #\Escape #\Escape))
      (when raw-ok (%cadrlet-tty-leave-raw 0)))))
