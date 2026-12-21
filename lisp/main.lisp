(in-package #:cadrlet)

(defparameter *cadrlet-version* "0.1.0")

(defun default-config-path (&optional (home (or (sb-ext:posix-getenv "HOME") "/tmp")))
  (merge-pathnames ".config/cadrlet/config.lisp"
                   (pathname (concatenate 'string (string-right-trim "/" home) "/"))))

(defun default-side2-conf-path (&optional (home (or (sb-ext:posix-getenv "HOME") "/tmp")))
  (merge-pathnames ".config/cadrlet/side2.conf"
                   (pathname (concatenate 'string (string-right-trim "/" home) "/"))))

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

(defun load-side2-conf (path)
  "Load optional key=value ~/.config/cadrlet/side2.conf into a plist
(:url ... :urls ... :protocol ... :token-file ...). Ignores comments (#) and blank lines."
  (when (and path (probe-file path))
    (let ((plist nil))
      (ignore-errors
        (with-open-file (in path :direction :input)
          (loop for line = (read-line in nil nil)
                while line do
                  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line))
                         (eq-pos (and (> (length trimmed) 0)
                                      (not (char= (char trimmed 0) #\#))
                                      (position #\= trimmed))))
                    (when eq-pos
                      (let* ((k (string-downcase (string-trim '(#\Space #\Tab) (subseq trimmed 0 eq-pos))))
                             (v (string-trim '(#\Space #\Tab #\" #\') (subseq trimmed (1+ eq-pos)))))
                        (when (> (length v) 0)
                          (cond
                            ((string= k "url")        (setf (getf plist :url) v))
                            ((string= k "urls")       (setf (getf plist :urls) v))
                            ((member k '("tls_ca_file" "tls-ca-file") :test #'string=)
                             (setf (getf plist :tls-ca-file) v))
                            ((string= k "protocol")   (setf (getf plist :protocol) v))
                            ((or (string= k "token_file")
                                 (string= k "token-file"))
                             (setf (getf plist :token-file) v))))))))))
      plist)))

(defun print-help ()
  (format t "cadrlet ~A — Console-only Common Lisp cyberdeck & side2d agent cockpit~%~%" *cadrlet-version*)
  (format t "Usage: cadrlet [OPTIONS]~%~%")
  (format t "Options:~%")
  (format t "  --url URL          side2 WSS URL or loopback WS tunnel~%")
  (format t "  --tls-ca-file PATH Public PEM CA for WSS (env SIDE2_TLS_CA_FILE)~%")
  (format t "  --urls URLS        Comma-separated fallback WS URLs (e.g. LAN,Tailscale)~%")
  (format t "  --protocol VER     WebSocket subprotocol: v1 (default) | v2 (side2.v2)~%")
  (format t "  --token-file PATH  Path to scoped token file (env: SIDE2_TOKEN_FILE;~%")
  (format t "                     default: ~~/.config/cadrlet/token or ~~/.config/side2/phone_token)~%")
  (format t "  --token TOKEN      Bearer token (discouraged; prefer --token-file or SIDE2_TOKEN_FILE)~%")
  (format t "  --theme NAME       Initial theme: amber | matrix | paper | slate (default: amber)~%")
  (format t "  --config PATH      Config plist file (default: ~~/.config/cadrlet/config.lisp;~%")
  (format t "                     also reads optional ~~/.config/cadrlet/side2.conf)~%")
  (format t "  --sy-url URL       Switchyard HTTPS URL (e.g. https://scheduler.example.org:8712)~%")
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
  (format t "      Alt+A Blocked   Alt+[ / Alt+] Tab Shell   Alt+; Return   Alt+P Fuzzy~%"))

(defun parse-theme-arg (s)
  (cond
    ((eq s :matrix) :matrix)
    ((eq s :paper)  :paper)
    ((eq s :slate)  :slate)
    ((eq s :amber)  :amber)
    ((and (stringp s) (string-equal s "matrix")) :matrix)
    ((and (stringp s) (string-equal s "paper")) :paper)
    ((and (stringp s) (string-equal s "slate")) :slate)
    (t :amber)))

(defun parse-protocol-arg (s)
  (cond
    ((eq s :v2) :v2)
    ((eq s :v1) :v1)
    ((and (stringp s) (or (string-equal s "v2") (string-equal s "side2.v2") (string= s "2"))) :v2)
    (t :v1)))

(defun resolve-default-token-file (&optional (home (or (sb-ext:posix-getenv "HOME") "/tmp")))
  "Return namestring of default ~/.config/cadrlet/token (preferred) or ~/.config/side2/phone_token if present, else NIL."
  (let ((base (pathname (concatenate 'string (string-right-trim "/" home) "/"))))
    (dolist (rel '(".config/cadrlet/token" ".config/side2/phone_token"))
      (let ((cand (merge-pathnames rel base)))
        (when (probe-file cand)
          (return-from resolve-default-token-file (namestring cand)))))
    nil))

(defun infer-protocol-from-endpoints (endpoints &optional (default *side2-default-protocol*))
  "Infer :v2 if any parsed (host port path) endpoint targets /v2, else DEFAULT."
  (if (some (lambda (ep)
              (let ((path (third ep)))
                (and (stringp path)
                     (>= (length path) 3)
                     (string= path "/v2" :end1 3))))
            endpoints)
      :v2
      default))

(defun resolve-launch-config (argv &key (home (or (sb-ext:posix-getenv "HOME") "/tmp"))
                                        (env-fn #'sb-ext:posix-getenv)
                                        side2-conf-path)
  "Parse CLI ARGV, config.lisp, optional side2.conf, and SIDE2_* env vars into a normalized plist.
Strictly enforces PAM --greeter isolation (never touches credentials, URLs, env tokens, or token files)."
  (let* ((cfg-path (default-config-path home))
         (s2-conf (or side2-conf-path (default-side2-conf-path home)))
         (url nil)
         (urls nil)
         (protocol nil)
         (token nil)
         (token-file nil)
         (tls-ca-file nil)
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
         (demo nil)
         (action nil))
    (flet ((getenv-nonempty (name)
             (let ((v (and env-fn (funcall env-fn name))))
               (when (and (stringp v) (> (length (string-trim '(#\Space #\Tab #\Return #\Newline) v)) 0))
                 (string-trim '(#\Space #\Tab #\Return #\Newline) v)))))
      ;; Parse CLI args
      (loop for rest on argv by #'cdr do
        (let ((arg (first rest)))
          (cond
            ((or (string= arg "--help") (string= arg "-h"))
             (setf action :help) (return))
            ((string= arg "--version")
             (setf action :version) (return))
            ((string= arg "--demo") (setf demo t))
            ((string= arg "--url")
             (setf rest (cdr rest) url (first rest)))
            ((string= arg "--urls")
             (setf rest (cdr rest))
             (when (first rest)
               (setf urls (append urls (list (first rest))))))
            ((string= arg "--protocol")
             (setf rest (cdr rest) protocol (parse-protocol-arg (first rest))))
            ((string= arg "--token")
             (setf rest (cdr rest) token (first rest)))
            ((string= arg "--tls-ca-file")
             (setf rest (cdr rest) tls-ca-file (first rest))
             (unless tls-ca-file (error "--tls-ca-file requires a path")))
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
      (when action
        (return-from resolve-launch-config (list :action action)))
      ;; Environment overrides (ONLY when NOT in --greeter mode!)
      (unless greeter
        (unless (or urls url)
          (let ((eu (or (getenv-nonempty "SIDE2_URLS") (getenv-nonempty "SIDE2_URL"))))
            (when eu (setf urls (list eu)))))
        (unless tls-ca-file (setf tls-ca-file (getenv-nonempty "SIDE2_TLS_CA_FILE")))
        (unless protocol
          (let ((ep (getenv-nonempty "SIDE2_PROTOCOL")))
            (when ep (setf protocol (parse-protocol-arg ep)))))
        (unless (or token token-file)
          (let ((etf (getenv-nonempty "SIDE2_TOKEN_FILE")))
            (when etf (setf token-file etf)))))
      ;; Merge ~/.config/cadrlet/config.lisp defaults
      ;; PAM greeter isolation: NEVER load credentials, URLs, or tokens before login!
      (let ((cfg (load-config-plist cfg-path)))
        (when (listp cfg)
          (unless no-intro      (setf no-intro (getf cfg :no-intro)))
          (unless theme         (when (getf cfg :theme) (setf theme (parse-theme-arg (getf cfg :theme)))))
          (unless greeter
            (unless (or urls url)
              (cond
                ((getf cfg :urls) (setf urls (getf cfg :urls)))
                ((getf cfg :url)  (setf url  (getf cfg :url)))))
            (unless protocol      (when (getf cfg :protocol)
                                    (setf protocol (parse-protocol-arg (getf cfg :protocol)))))
            (unless token         (setf token (getf cfg :token)))
            (unless token-file    (setf token-file (getf cfg :token-file)))
            (unless tls-ca-file   (setf tls-ca-file (getf cfg :tls-ca-file)))
            (unless sy-url        (setf sy-url (getf cfg :switchyard-url)))
            (unless sy-token      (setf sy-token (getf cfg :switchyard-token)))
            (unless sy-token-file (setf sy-token-file (getf cfg :switchyard-token-file)))
            (unless sy-ca         (setf sy-ca (getf cfg :switchyard-ca)))
            (unless gx-cmd        (setf gx-cmd (or (getf cfg :generix-cmd)
                                                   (detect-local-generix-cmd))))
            (unless gx-label      (setf gx-label (getf cfg :generix-label)))
            (unless idle-secs     (setf idle-secs (getf cfg :idle-secs)))
            (unless bell          (setf bell (getf cfg :bell))))))
      ;; Merge optional ~/.config/cadrlet/side2.conf (NEVER in --greeter mode!)
      (unless greeter
        (let ((s2 (load-side2-conf s2-conf)))
          (when (listp s2)
            (unless (or urls url)
              (cond
                ((getf s2 :urls) (setf urls (getf s2 :urls)))
                ((getf s2 :url)  (setf url  (getf s2 :url)))))
            (unless tls-ca-file (setf tls-ca-file (getf s2 :tls-ca-file)))
            (unless protocol
              (when (getf s2 :protocol)
                (setf protocol (parse-protocol-arg (getf s2 :protocol)))))
            (unless (or token token-file)
              (when (getf s2 :token-file)
                (setf token-file (getf s2 :token-file)))))))
      ;; In greeter mode, return immediately with ZERO token/endpoint resolution!
      (when greeter
        (return-from resolve-launch-config
          (list :greeter t
                :greeter-user greeter-user
                :greeter-cmd greeter-cmd
                :theme (or theme :amber)
                :demo demo
                :no-intro no-intro)))
      ;; Default token file if not provided (prefers ~/.config/cadrlet/token, falls back to phone_token)
      (unless (or token token-file)
        (setf token-file (resolve-default-token-file home)))
      (when (and (null token) token-file)
        (setf token (read-token-file token-file)))
      (when (and (null sy-token) sy-token-file)
        (setf sy-token (read-token-file sy-token-file)))
      (let* ((url-spec (or urls url))
             (endpoints (when url-spec (parse-ws-url-list url-spec)))
             (eff-proto (or protocol (infer-protocol-from-endpoints endpoints *side2-default-protocol*)))
             (managed-ca (format nil "~A/.config/side2/wss/ca.pem" home)))
          (when (and (fourth (first endpoints)) (not tls-ca-file) (probe-file managed-ca))
            (setf tls-ca-file managed-ca))
        (list :greeter nil
              :demo demo
              :endpoints endpoints
              :protocol eff-proto
              :token token
              :token-file token-file
              :tls-ca-file tls-ca-file
              :sy-url sy-url
              :sy-token sy-token
              :sy-ca sy-ca
              :gx-cmd gx-cmd
              :gx-label gx-label
              :theme (or theme :amber)
              :idle-secs (or idle-secs 300)
              :no-intro no-intro
              :bell bell)))))

(defun main (&optional (argv (rest sb-ext:*posix-argv*)))
  (let ((cfg (resolve-launch-config argv)))
    (case (getf cfg :action)
      (:help    (print-help) (return-from main 0))
      (:version
       (format t "cadrlet ~A (~A ~A ~A)~%"
               *cadrlet-version* (lisp-implementation-type)
               (lisp-implementation-version) (machine-type))
       (return-from main 0)))
    ;; Greeter mode exits directly after greetd PAM handoff (zero tokens/sockets loaded!)
    (when (getf cfg :greeter)
      (return-from main
        (run-greeter :username (getf cfg :greeter-user)
                     :session-cmd (getf cfg :greeter-cmd)
                     :theme (getf cfg :theme)
                     :demo (getf cfg :demo)
                     :no-intro (getf cfg :no-intro))))
    (ensure-tty-shim)
    (multiple-value-bind (rows cols) (tty-size 1)
      (let* ((eff-proto (getf cfg :protocol))
             (endpoints (getf cfg :endpoints))
             (token (getf cfg :token))
             (store (make-instance 'side2-store :protocol eff-proto))
             (sy (make-instance 'sy-store
                                :url (getf cfg :sy-url)
                                :token (getf cfg :sy-token)
                                :ca-cert (getf cfg :sy-ca)))
             (gx-cmd (getf cfg :gx-cmd))
             (gx-label (getf cfg :gx-label))
             (gx (make-instance 'gx-client
                                :command gx-cmd
                                :label (or gx-label (if gx-cmd "generix" "unconfigured"))))
             (app (make-instance 'cadrlet-app
                                 :store store
                                 :sy sy
                                 :gx gx
                                 :grid (make-grid cols rows)
                                 :theme (getf cfg :theme)
                                 :idle-secs (getf cfg :idle-secs)
                                 :no-intro (getf cfg :no-intro)
                                 :bell-enabled (getf cfg :bell))))
        (setf (app-repl-log app)
              (list (cons :out "Try: (blocked-agents)  (sy-table)  (sy-notes)  (gx-status)  (gx-eval '(+ 40 2))")))
        (cond
          ((getf cfg :demo)
           (setf (app-wifi-backend app) (make-mock-wifi))
           (seed-demo-store store))
          (endpoints
           (setf (store-ws store)
                 (make-ws-client-from-urls endpoints
                                           :tls-ca-file (getf cfg :tls-ca-file)
                                           :token (or token "")
                                           :protocol eff-proto)))
          (t
           (seed-demo-store store)))
        (run-event-loop app)
        0))))

(defun toplevel-entry ()
  (sb-ext:exit :code (or (main) 0)))
