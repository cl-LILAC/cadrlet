(in-package #:cadrlet)

(defparameter *cadrlet-version* "0.1.0")

(defun default-config-path ()
  (let ((home (or (sb-ext:posix-getenv "HOME") "/tmp")))
    (merge-pathnames ".config/cadrlet/config.lisp" (pathname (concatenate 'string home "/")))))

(defun read-token-file (path)
  (when (and path (probe-file path))
    (let ((ln (read-file-line path)))
      (when ln (string-trim '(#\Space #\Tab #\Return #\Newline) ln)))))

(defun load-config-plist (path)
  (when (and path (probe-file path))
    (ignore-errors
      (with-open-file (in path :direction :input)
        (let ((*read-eval* nil))
          (read in nil nil))))))

(defun print-help ()
  (format t "cadrlet ~A — Console-only Common Lisp cyberdeck & side2d agent cockpit~%~%" *cadrlet-version*)
  (format t "Usage: cadrlet [OPTIONS]~%~%")
  (format t "Options:~%")
  (format t "  --url URL          side2ctl ws-serve URL (e.g. ws://100.96.43.31:8782/v1)~%")
  (format t "  --protocol VER     WebSocket subprotocol: v1 (default) | v2 (side2.v2)~%")
  (format t "  --token TOKEN      Bearer token (prefer --token-file or config.lisp)~%")
  (format t "  --token-file PATH  Path to phone_token file (default: ~~/.config/side2/phone_token)~%")
  (format t "  --theme NAME       Initial theme: amber | matrix | paper | slate (default: amber)~%")
  (format t "  --config PATH      Config plist file (default: ~~/.config/cadrlet/config.lisp)~%")
  (format t "  --sy-url URL       Switchyard HTTPS URL (e.g. https://cachyos-chungus2.tail1bffd0.ts.net:8712)~%")
  (format t "  --sy-token PATH    Switchyard bearer token file~%")
  (format t "  --sy-ca PATH       Switchyard local CA cert PEM file~%")
  (format t "  --greeter          Run PAM-backed greetd login screen ($GREETD_SOCK)~%")
  (format t "  --greeter-user U   Default username for --greeter (default: swatson)~%")
  (format t "  --greeter-cmd CMD  Session command for --greeter (default: /usr/local/bin/cadrlet-session)~%")
  (format t "  --idle-secs N      Screensaver idle timeout in seconds (default: 300, 0=off)~%")
  (format t "  --no-intro         Skip CRT phosphor warm-up boot animation~%")
  (format t "  --demo             Launch with built-in offline demo data~%")
  (format t "  --version          Print version and exit~%")
  (format t "  --help             Show this help~%~%")
  (format t "Keys: F1-F7/F10 or Alt+1..7/Alt+0 rooms   F8 Sizing   F9 Theme   F12 Escape~%")
  (format t "      Alt+A Blocked   Alt+; Return   Alt+P Fuzzy   PgUp/PgDn Scroll   S Saver~%"))

(defun parse-theme-arg (s)
  (cond
    ((string-equal s "matrix") :matrix)
    ((string-equal s "paper") :paper)
    ((string-equal s "slate") :slate)
    (t :amber)))

(defun parse-protocol-arg (s)
  (cond
    ((eq s :v2) :v2)
    ((eq s :v1) :v1)
    ((and (stringp s) (or (string-equal s "v2") (string-equal s "side2.v2") (string= s "2"))) :v2)
    (t :v1)))

(defun resolve-default-token-file (&optional (home (or (sb-ext:posix-getenv "HOME") "/tmp")))
  "Return namestring of default ~/.config/side2/phone_token if present, else NIL."
  (let ((cand (merge-pathnames ".config/side2/phone_token"
                               (pathname (concatenate 'string (string-right-trim "/" home) "/")))))
    (when (probe-file cand)
      (namestring cand))))

(defun main (&optional (argv (rest sb-ext:*posix-argv*)))
  (let* ((cfg-path (default-config-path))
         (url nil)
         (protocol nil)
         (token nil)
         (token-file nil)
         (sy-url nil)
         (sy-token nil)
         (sy-token-file nil)
         (sy-ca nil)
         (gx-cmd nil)
         (gx-label nil)
         (greeter nil)
         (greeter-user "swatson")
         (greeter-cmd '("/usr/local/bin/cadrlet-session"))
         (idle-secs nil)
         (no-intro nil)
         (bell nil)
         (theme nil)
         (demo nil))
    ;; Parse CLI args
    (loop for rest on argv by #'cdr do
      (let ((arg (first rest)))
        (cond
          ((or (string= arg "--help") (string= arg "-h"))
           (print-help) (return-from main 0))
          ((string= arg "--version")
           (format t "cadrlet ~A (~A ~A ~A)~%"
                   *cadrlet-version* (lisp-implementation-type)
                   (lisp-implementation-version) (machine-type))
           (return-from main 0))
          ((string= arg "--demo") (setf demo t))
          ((string= arg "--url")
           (setf rest (cdr rest) url (first rest)))
          ((string= arg "--protocol")
           (setf rest (cdr rest) protocol (parse-protocol-arg (first rest))))
          ((string= arg "--token")
           (setf rest (cdr rest) token (first rest)))
          ((string= arg "--token-file")
           (setf rest (cdr rest) token-file (first rest)))
          ((string= arg "--theme")
           (setf rest (cdr rest) theme (parse-theme-arg (or (first rest) "amber"))))
          ((string= arg "--config")
           (setf rest (cdr rest) cfg-path (when (first rest) (pathname (first rest)))))
          ((string= arg "--sy-url")
           (setf rest (cdr rest) sy-url (first rest)))
          ((string= arg "--sy-token")
           (setf rest (cdr rest) sy-token-file (first rest)))
          ((string= arg "--sy-ca")
           (setf rest (cdr rest) sy-ca (first rest)))
          ((string= arg "--greeter") (setf greeter t))
          ((string= arg "--greeter-user")
           (setf rest (cdr rest) greeter-user (or (first rest) "swatson")))
          ((string= arg "--greeter-cmd")
           (setf rest (cdr rest) greeter-cmd (list (or (first rest) "/usr/local/bin/cadrlet-session"))))
          ((string= arg "--idle-secs")
           (setf rest (cdr rest) idle-secs (ignore-errors (parse-integer (or (first rest) "300")))))
          ((string= arg "--no-intro") (setf no-intro t)))))
    ;; Merge ~/.config/cadrlet/config.lisp defaults
    ;; PAM greeter isolation: NEVER load credentials, URLs, or tokens before login!
    (let ((cfg (load-config-plist cfg-path)))
      (when (listp cfg)
        (unless no-intro      (setf no-intro (getf cfg :no-intro)))
        (unless theme         (setf theme (getf cfg :theme)))
        (unless greeter
          (unless url           (setf url (getf cfg :url)))
          (unless protocol      (when (getf cfg :protocol)
                                  (setf protocol (parse-protocol-arg (getf cfg :protocol)))))
          (unless token         (setf token (getf cfg :token)))
          (unless token-file    (setf token-file (getf cfg :token-file)))
          (unless sy-url        (setf sy-url (getf cfg :switchyard-url)))
          (unless sy-token      (setf sy-token (getf cfg :switchyard-token)))
          (unless sy-token-file (setf sy-token-file (getf cfg :switchyard-token-file)))
          (unless sy-ca         (setf sy-ca (getf cfg :switchyard-ca)))
          (unless gx-cmd        (setf gx-cmd (getf cfg :generix-cmd)))
          (unless gx-label      (setf gx-label (getf cfg :generix-label)))
          (unless idle-secs     (setf idle-secs (getf cfg :idle-secs)))
          (unless bell          (setf bell (getf cfg :bell))))))
    ;; Greeter mode exits directly after greetd PAM handoff (zero tokens/sockets loaded!)
    (when greeter
      (return-from main
        (run-greeter :username greeter-user
                     :session-cmd greeter-cmd
                     :theme (or theme :amber)
                     :demo demo
                     :no-intro no-intro)))
    ;; Default token file if not provided
    (unless (or token token-file)
      (setf token-file (resolve-default-token-file)))
    (when (and (null token) token-file)
      (setf token (read-token-file token-file)))
    (when (and (null sy-token) sy-token-file)
      (setf sy-token (read-token-file sy-token-file)))
    (ensure-tty-shim)
    (multiple-value-bind (rows cols) (tty-size 1)
      (let* ((eff-proto (or protocol
                            (if (and (stringp url)
                                     (multiple-value-bind (h p path) (ignore-errors (parse-ws-url url))
                                       (declare (ignore h p))
                                       (and (stringp path)
                                            (>= (length path) 3)
                                            (string= path "/v2" :end1 3))))
                                :v2
                                *side2-default-protocol*)))
             (store (make-instance 'side2-store :protocol eff-proto))
             (sy (make-instance 'sy-store :url sy-url :token sy-token :ca-cert sy-ca))
             (gx (make-instance 'gx-client
                                :command gx-cmd
                                :label (or gx-label (if gx-cmd "generix" "unconfigured"))))
             (app (make-instance 'cadrlet-app
                                 :store store
                                 :sy sy
                                 :gx gx
                                 :grid (make-grid cols rows)
                                 :theme (or theme :amber)
                                 :idle-secs (or idle-secs 300)
                                 :no-intro no-intro
                                 :bell-enabled bell)))
        (setf (app-repl-log app)
              (list (cons :out "Try: (blocked-agents)  (sy-table)  (sy-notes)  (gx-status)  (gx-eval '(+ 40 2))")))
        (cond
          (demo
           (seed-demo-store store))
          (url
           (multiple-value-bind (h p path) (parse-ws-url url)
             (setf (store-ws store)
                   (make-ws-client :host h :port p :path path :token (or token "")
                                   :protocol eff-proto))))
          (t
           (seed-demo-store store)))
        (run-event-loop app)
        0))))

(defun toplevel-entry ()
  (sb-ext:exit :code (or (main) 0)))
