(in-package #:cadrlet)

;;; ============================================================================
;;; Embedded Glish Bridge (In-Process POSIX + Common Lisp Shell for F4 GLISH)
;;; ============================================================================

(defvar *glish-state* nil
  "Persistent glish shell state (cwd, env, vars, functions) shared across F4 commands.")

(defvar *glish-symbols-wired* nil)

(defun glish-available-p ()
  "True when the glish Common Lisp shell system is loaded into this SBCL image."
  (not (null (find-package "GLISH.EVAL"))))

(defun %glish-sym (pkg-name sym-name)
  (let ((pkg (find-package pkg-name)))
    (when pkg (find-symbol sym-name pkg))))

(defun wire-cadrlet-symbols-into-glish! ()
  "Import cadrlet's exported cockpit symbols into GLISH-USER without clobbering existing bindings."
  (unless *glish-symbols-wired*
    (let ((guser (find-package "GLISH-USER"))
          (cpkg (find-package :cadrlet)))
      (when (and guser cpkg)
        (do-external-symbols (sym cpkg)
          (unless (nth-value 1 (find-symbol (symbol-name sym) guser))
            (ignore-errors (import sym guser))))
        (setf *glish-symbols-wired* t)))))

(defun ensure-glish-shell ()
  "Idempotently load libglish_spawn.so and initialize persistent *GLISH-STATE*."
  (when (glish-available-p)
    (let ((load-fn (%glish-sym "GLISH.POSIX" "LOAD-POSIX-SHIM"))
          (make-fn (%glish-sym "GLISH.ENV" "MAKE-SHELL-STATE")))
      (when load-fn
        (let ((loaded-sym (%glish-sym "GLISH.POSIX" "*SHIM-LOADED-P*")))
          (unless (and loaded-sym (boundp loaded-sym) (symbol-value loaded-sym))
            (let ((fallback (probe-file "../glish/build/libglish_spawn.so")))
              (handler-case
                  (funcall load-fn)
                (error ()
                  (when fallback
                    (funcall load-fn (namestring fallback)))))))))
      (wire-cadrlet-symbols-into-glish!)
      (unless *glish-state*
        (when make-fn
          (setf *glish-state* (funcall make-fn)))))
    *glish-state*))

(defun glish-sync-cwd! ()
  "Refresh *GLISH-STATE* cwd from OS getcwd (e.g. after returning from Ctrl+O full TTY shell)."
  (when *glish-state*
    (let ((getcwd-fn (%glish-sym "GLISH.POSIX" "SHELL-GETCWD"))
          (cwd-sym (%glish-sym "GLISH.ENV" "SHELL-CWD")))
      (when (and getcwd-fn cwd-sym)
        (ignore-errors
          (let ((dir (funcall getcwd-fn)))
            (when (and (stringp dir) (> (length dir) 0))
              (funcall (fdefinition (list 'setf cwd-sym)) dir *glish-state*))))))))

(defun glish-cwd-short (&optional (max-len 20))
  "Return compact current working directory for the F4 GLISH prompt (~ for $HOME)."
  (let* ((raw (or (when *glish-state*
                    (let ((cwd-fn (%glish-sym "GLISH.ENV" "SHELL-CWD")))
                      (when cwd-fn (ignore-errors (funcall cwd-fn *glish-state*)))))
                  (ignore-errors (namestring (truename ".")))
                  "~"))
         (clean (if (> (length raw) 1) (string-right-trim "/" raw) raw))
         (home (let ((h (or (sb-ext:posix-getenv "HOME") "")))
                 (if (> (length h) 1) (string-right-trim "/" h) h)))
         (disp (cond
                 ((and (> (length home) 0) (string= clean home)) "~")
                 ((and (> (length home) 0)
                       (> (length clean) (length home))
                       (string= clean home :end1 (length home))
                       (char= (char clean (length home)) #\/))
                  (concatenate 'string "~" (subseq clean (length home))))
                 (t clean))))
    (if (> (length disp) max-len)
        (concatenate 'string "…" (subseq disp (max 0 (- (length disp) (1- max-len)))))
        disp)))

(defun pure-lisp-form-p (trimmed)
  "True when TRIMMED should be evaluated directly as a Common Lisp form in :CADRLET
rather than parsed as a glish POSIX shell command."
  (when (> (length trimmed) 0)
    (let ((ch0 (char trimmed 0)))
      (cond
        ((char= ch0 #\()
         (handler-case
             (let ((*package* (find-package :cadrlet))
                   (*read-eval* nil))
               (multiple-value-bind (form pos) (read-from-string trimmed)
                 (and (= pos (length (string-right-trim '(#\Space #\Tab #\Return #\Newline) trimmed)))
                      (consp form)
                      (symbolp (first form))
                      (or (fboundp (first form))
                          (macro-function (first form))
                          (special-operator-p (first form))))))
           (error () nil)))
        ((and (char= ch0 #\*) (> (length trimmed) 2)
              (char= (char trimmed (1- (length trimmed))) #\*)
              (not (position #\Space trimmed)))
         (let ((sym (find-symbol (string-upcase trimmed) :cadrlet)))
           (and sym (boundp sym))))
        (t nil)))))

(defun run-glish-command (line)
  "Execute shell/hybrid LINE via in-process glish (or /bin/sh fallback).
Returns (values exit-code stdout-string stderr-string)."
  (if (glish-available-p)
      (let* ((st (ensure-glish-shell))
             (eval-fn (%glish-sym "GLISH.EVAL" "EVAL-STRING"))
             (shell-var (%glish-sym "GLISH.ENV" "*SHELL*"))
             (pout-var (%glish-sym "GLISH.EVAL" "*PIPE-OUTPUT-STREAM*"))
             (perr-var (%glish-sym "GLISH.EVAL" "*PIPE-ERROR-STREAM*"))
             (restarts-var (%glish-sym "GLISH.RESTARTS" "*INTERACTIVE-RESTARTS-P*"))
             (exit-cond (%glish-sym "GLISH.EVAL" "SHELL-EXIT-SIGNAL"))
             (parse-cond (%glish-sym "GLISH.AST" "GLISH-PARSE-ERROR"))
             (parse-msg (%glish-sym "GLISH.AST" "PARSE-ERROR-MESSAGE"))
             (out-s (make-string-output-stream))
             (err-s (make-string-output-stream))
             (rc 0))
        (handler-case
            (progv (list shell-var pout-var perr-var restarts-var)
                   (list st out-s err-s nil)
              (let ((*standard-output* out-s)
                    (*error-output* err-s))
                (setf rc (or (funcall eval-fn line st) 0))))
          (condition (c)
            (cond
              ((and exit-cond (typep c exit-cond))
               (format err-s "glish: use Ctrl+O for a full tty shell, or 'q' in F1 to quit cadrlet~%")
               (setf rc 0))
              ((and parse-cond (typep c parse-cond))
               (format err-s "parse error: ~A~%" (if parse-msg (funcall parse-msg c) c))
               (setf rc 2))
              ((typep c 'error)
               (format err-s "error: ~A~%" c)
               (setf rc 1)))))
        (values rc
                (get-output-stream-string out-s)
                (get-output-stream-string err-s)))
      ;; Fallback when built standalone without sibling glish
      (let ((out-s (make-string-output-stream))
            (err-s (make-string-output-stream)))
        (handler-case
            (let ((proc (sb-ext:run-program "/bin/sh" (list "-c" line)
                                            :input nil :output out-s :error err-s :wait t)))
              (values (sb-ext:process-exit-code proc)
                      (get-output-stream-string out-s)
                      (get-output-stream-string err-s)))
          (error (e)
            (values 1 "" (format nil "shell error: ~A" e)))))))

(defun find-interactive-shell-bin ()
  "Locate best interactive shell for Ctrl+O full-TTY escape (prefers /usr/local/bin/glish)."
  (dolist (p '("/usr/local/bin/glish"
               "/home/swatson/Repos/lilac/glish/build/glish"
               "/bin/bash"
               "/usr/bin/bash"
               "/bin/sh"))
    (when (probe-file p)
      (return p))))
