(in-package #:cadrlet)

;;; ============================================================================
;;; Remote Generix Lisp-to-Lisp Bridge (MCP JSON-RPC 2.0 over stdio / SSH)
;;; ============================================================================

(defvar *gx* nil)
(defvar *gx-rpc-override* nil
  "Optional test hook (lambda (method params)) returning (values payload err) without spawning a subprocess.")

(defclass gx-client ()
  ((command    :initarg :command    :initform nil :accessor gx-client-command)
   (label      :initarg :label      :initform "generix" :accessor gx-client-label)
   (next-id    :initarg :next-id    :initform 1   :accessor gx-client-next-id)
   (last-error :initarg :last-error :initform nil :accessor gx-client-last-error)))

(defun detect-local-generix-cmd ()
  "Return a local generix-mcp argv list when running inside a Generix desktop session, else NIL."
  (when (or (string-equal (or (sb-ext:posix-getenv "XDG_CURRENT_DESKTOP") "") "generix")
            (sb-ext:posix-getenv "LILAC_DESKTOP_GENERATION")
            (sb-ext:posix-getenv "GENERIX_MCP_BIN"))
    (let ((env-bin (sb-ext:posix-getenv "GENERIX_MCP_BIN")))
      (dolist (cand (remove nil (list env-bin
                                      "/opt/generix/scripts/generix-mcp"
                                      "/usr/local/bin/generix-mcp")))
        (when (and (stringp cand) (plusp (length cand)) (probe-file cand))
          (return (list cand)))))))

(defmethod print-object ((g gx-client) stream)
  (print-unreadable-object (g stream :type t)
    (format stream "~A (~A)"
            (gx-client-label g)
            (if (gx-client-command g) (first (gx-client-command g)) "unconfigured"))))

(defun gx-configured-p (gx)
  (or (not (null *gx-rpc-override*))
      (and gx (consp (gx-client-command gx)) (stringp (first (gx-client-command gx))))))

(defun gx-args-to-hash (args)
  "Normalize hash-table, plist, or alist ARGS into a JSON-ready hash-table."
  (cond
    ((hash-table-p args) args)
    ((null args) (make-hash-table :test #'equal))
    ((and (consp args) (consp (first args)))
     (let ((ht (make-hash-table :test #'equal)))
       (dolist (pair args ht)
         (setf (gethash (string-downcase (princ-to-string (car pair))) ht) (cdr pair)))))
    ((consp args)
     (let ((ht (make-hash-table :test #'equal)))
       (loop for (k v) on args by #'cddr do
         (setf (gethash (string-downcase (princ-to-string k)) ht) v))
       ht))
    (t (make-hash-table :test #'equal))))

(defun gx-build-rpc-line (id method &optional params)
  (let ((req (make-hash-table :test #'equal)))
    (setf (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) method)
    (when params
      (setf (gethash "params" req) params))
    (concatenate 'string (json-stringify req) (string #\Newline))))

(defun gx-parse-rpc-response (line)
  "Parse one newline-delimited JSON-RPC 2.0 MCP response. Returns (values payload error-string)."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) (or line ""))))
    (when (zerop (length trimmed))
      (return-from gx-parse-rpc-response (values nil "Empty response from Generix MCP")))
    (let ((obj (handler-case (json-parse trimmed)
                 (error (e)
                   (return-from gx-parse-rpc-response
                     (values nil (format nil "JSON parse error: ~A" e)))))))
      (unless (hash-table-p obj)
        (return-from gx-parse-rpc-response (values nil "Non-object JSON-RPC response")))
      (let ((err (jget obj "error")))
        (when (hash-table-p err)
          (return-from gx-parse-rpc-response
            (values nil (or (jget err "message") (format nil "RPC error ~A" (jget err "code")))))))
      (let ((res (jget obj "result")))
        (unless (hash-table-p res)
          (return-from gx-parse-rpc-response (values res nil)))
        (let* ((sc (jget res "structuredContent"))
               (content (jget res "content"))
               (first-txt (when (and (vectorp content) (> (length content) 0)
                                     (hash-table-p (aref content 0)))
                            (jget (aref content 0) "text")))
               (is-err (truthy-json (jget res "isError"))))
          (if is-err
              (values nil (or (and (hash-table-p sc) (jget sc "error"))
                              first-txt
                              "Generix MCP tool returned isError=true"))
              (values (or sc first-txt res) nil)))))))

(defun gx-rpc (gx method &optional params)
  "Send one JSON-RPC 2.0 call to GX's configured stdio/SSH command. Returns (values result err)."
  (when *gx-rpc-override*
    (multiple-value-bind (res err) (funcall *gx-rpc-override* method params)
      (when gx (setf (gx-client-last-error gx) err))
      (return-from gx-rpc (values res err))))
  (unless (gx-configured-p gx)
    (let ((msg "Generix bridge not configured (set :generix-cmd in ~/.config/cadrlet/config.lisp)"))
      (setf (gx-client-last-error gx) msg)
      (return-from gx-rpc (values nil msg))))
  (let* ((id (prog1 (gx-client-next-id gx) (incf (gx-client-next-id gx))))
         (req-line (gx-build-rpc-line id method params))
         (cmd (gx-client-command gx))
         (stdout-str "")
         (stderr-str "")
         (exit-code -1))
    (handler-case
        (with-input-from-string (in req-line)
          (let ((out-s (make-string-output-stream))
                (err-s (make-string-output-stream)))
            (let ((proc (sb-ext:run-program (first cmd) (rest cmd)
                                            :search t
                                            :input in
                                            :output out-s
                                            :error err-s
                                            :wait t)))
              (setf exit-code (sb-ext:process-exit-code proc)
                    stdout-str (get-output-stream-string out-s)
                    stderr-str (string-trim '(#\Space #\Tab #\Newline #\Return)
                                            (get-output-stream-string err-s))))))
      (error (e)
        (let ((msg (format nil "Generix exec error: ~A" e)))
          (setf (gx-client-last-error gx) msg)
          (return-from gx-rpc (values nil msg)))))
    (let* ((nl (position #\Newline stdout-str))
           (first-line (if nl (subseq stdout-str 0 nl) stdout-str)))
      (cond
        ((> (length (string-trim '(#\Space #\Tab #\Return) first-line)) 0)
         (multiple-value-bind (res err) (gx-parse-rpc-response first-line)
           (setf (gx-client-last-error gx) err)
           (values res err)))
        ((not (zerop exit-code))
         (let ((msg (if (> (length stderr-str) 0)
                        stderr-str
                        (format nil "Generix bridge exited ~D" exit-code))))
           (setf (gx-client-last-error gx) msg)
           (values nil msg)))
        (t
         (let ((msg "No response from Generix bridge"))
           (setf (gx-client-last-error gx) msg)
           (values nil msg)))))))

(defun gx-call (tool-name &optional args (gx *gx*))
  "Invoke any Generix MCP tool by name. Returns (values structured-content error-string)."
  (unless gx
    (return-from gx-call (values nil "No active Generix client (*gx*)")))
  (let ((params (make-hash-table :test #'equal)))
    (setf (gethash "name" params) (string tool-name)
          (gethash "arguments" params) (gx-args-to-hash args))
    (gx-rpc gx "tools/call" params)))

(defun gx-eval (form-or-code &key (target "live") package (gx *gx*))
  "Evaluate a Common Lisp form or code string directly inside remote Generix via wb_eval_lisp."
  (let* ((code (if (stringp form-or-code)
                   form-or-code
                   (let ((*package* (find-package :cl-user))
                         (*print-readably* nil))
                     (prin1-to-string form-or-code))))
         (args (make-hash-table :test #'equal)))
    (setf (gethash "code" args) code
          (gethash "target" args) (string-downcase (princ-to-string target)))
    (when package
      (setf (gethash "package" args) (string-upcase (princ-to-string package))))
    (multiple-value-bind (res err) (gx-call "wb_eval_lisp" args gx)
      (cond
        (err (format nil "GENERIX ERROR: ~A" err))
        ((hash-table-p res)
         (let ((ok (truthy-json (jget res "ok")))
               (val (or (jget res "value") ""))
               (out (or (jget res "output") ""))
               (rerr (jget res "error")))
           (cond
             ((not ok) (format nil "GENERIX EVAL ERROR: ~A" (or rerr "unknown")))
             ((> (length out) 0) (format nil "~A~%=> ~A" (string-right-trim '(#\Newline) out) val))
             (t val))))
        (t (princ-to-string res))))))

(defun gx-status (&optional (gx *gx*))
  "Query remote Generix desktop status (sys_status)."
  (multiple-value-bind (res err) (gx-call "sys_status" nil gx)
    (when err (return-from gx-status (format nil "GENERIX ERROR: ~A" err)))
    (if (hash-table-p res)
        (let* ((outs (jget res "outputs"))
               (o0 (and (vectorp outs) (> (length outs) 0) (aref outs 0)))
               (mt (jget res "merge_train")))
          (format nil "Generix (~A) · activity:~A · workspace:~A · windows:~D · agents:~D · merge:~D~@[ · display:~Dx~D@~,1Fx~]"
                  (if gx (gx-client-label gx) "?")
                  (or (jget res "activity") "-")
                  (or (jget res "workspace") "-")
                  (or (jget res "window_count") 0)
                  (or (jget res "agent_count") 0)
                  (or (and (hash-table-p mt) (jget mt "total")) 0)
                  (and (hash-table-p o0) (jget o0 "width"))
                  (and (hash-table-p o0) (jget o0 "height"))
                  (and (hash-table-p o0) (jget o0 "scale"))))
        (princ-to-string res))))

(defun gx-list-windows-data (&optional (gx *gx*))
  "Return a list of window plists (:id :title :app-id :activity :focused) from Generix sys_list_windows."
  (multiple-value-bind (res err) (gx-call "sys_list_windows" nil gx)
    (when err (return-from gx-list-windows-data (values nil err)))
    (let ((wins (and (hash-table-p res) (jget res "windows")))
          (out nil))
      (when (vectorp wins)
        (loop for w across wins do
          (when (hash-table-p w)
            (push (list :id (jget w "id")
                        :title (or (jget w "title") (jget w "app_id") "window")
                        :app-id (or (jget w "app_id") "")
                        :activity (or (jget w "activity") (jget w "workspace") "-")
                        :focused (truthy-json (jget w "focused")))
                  out))))
      (values (nreverse out) nil))))

(defun gx-focus-window (id &optional (gx *gx*))
  "Focus window ID on the connected Generix compositor via sys_focus_window."
  (let ((args (make-hash-table :test #'equal)))
    (setf (gethash "id" args) id)
    (multiple-value-bind (res err) (gx-call "sys_focus_window" args gx)
      (declare (ignore res))
      (if err
          (values nil err)
          (values t nil)))))

(defun gx-switch-activity (activity &optional (gx *gx*))
  "Switch Generix active Activity (number 1..4 or keyword name) via sys_run_command."
  (let ((args (make-hash-table :test #'equal)))
    (setf (gethash "command" args) "switch-activity"
          (gethash "argument" args) (if (integerp activity)
                                        activity
                                        (string-downcase (princ-to-string activity))))
    (multiple-value-bind (res err) (gx-call "sys_run_command" args gx)
      (declare (ignore res))
      (if err
          (values nil err)
          (values t nil)))))

(defun gx-launch-app (app-name &optional (gx *gx*))
  "Launch a native or foreign app on Generix via sys_launch_app / sys_meta_run."
  (let ((args (make-hash-table :test #'equal))
        (name (string-trim '(#\Space #\Tab) (princ-to-string app-name))))
    (cond
      ((and (plusp (length name)) (char= (char name 0) #\!))
       (setf (gethash "input" args) name)
       (multiple-value-bind (res err) (gx-call "sys_meta_run" args gx)
         (declare (ignore res))
         (if err (values nil err) (values t nil))))
      (t
       (setf (gethash "app" args) name)
       (multiple-value-bind (res err) (gx-call "sys_launch_app" args gx)
         (declare (ignore res))
         (if err (values nil err) (values t nil)))))))

(defun gx-windows (&optional (gx *gx*))
  "List open windows on remote Generix desktop (sys_list_windows)."
  (multiple-value-bind (res err) (gx-call "sys_list_windows" nil gx)
    (when err (return-from gx-windows (format nil "GENERIX ERROR: ~A" err)))
    (let ((wins (and (hash-table-p res) (jget res "windows"))))
      (if (and (vectorp wins) (> (length wins) 0))
          (with-output-to-string (out)
            (loop for w across wins do
              (when (hash-table-p w)
                (format out "#~A [~A] ~A~%"
                        (or (jget w "id") "?")
                        (or (jget w "workspace") "-")
                        (or (jget w "title") (jget w "app_id") "")))))
          "No windows reported by Generix."))))

(defun gx-bus (&optional (gx *gx*))
  "Inspect Generix Agent Bus (registered agents + recent events)."
  (multiple-value-bind (ag-res ag-err) (gx-call "bus_list_agents" nil gx)
    (when ag-err (return-from gx-bus (format nil "GENERIX ERROR: ~A" ag-err)))
    (multiple-value-bind (ev-res ev-err) (gx-call "bus_list_events" '((limit . 8)) gx)
      (with-output-to-string (out)
        (let ((ags (and (hash-table-p ag-res) (jget ag-res "agents"))))
          (format out "BUS AGENTS (~D):~%" (if (vectorp ags) (length ags) 0))
          (when (vectorp ags)
            (loop for a across ags do
              (when (hash-table-p a)
                (format out "  ~A (~A) ~A~%"
                        (or (jget a "name") (jget a "id") "?")
                        (or (jget a "role") "-")
                        (or (jget a "status") ""))))))
        (unless ev-err
          (let ((evs (and (hash-table-p ev-res) (jget ev-res "events"))))
            (format out "RECENT EVENTS (~D):~%" (if (vectorp evs) (length evs) 0))
            (when (vectorp evs)
              (loop for e across evs do
                (when (hash-table-p e)
                  (format out "  [~A] ~A: ~A~%"
                          (or (jget e "kind") "-")
                          (or (jget e "sender") "?")
                          (or (jget e "message") (jget e "summary") "")))))))))))

(defun gx-merge (&optional repo (gx *gx*))
  "Inspect Generix Merge Master queue status."
  (let ((args (when repo (list (cons "repo" repo)))))
    (multiple-value-bind (res err) (gx-call "merge_queue_status" args gx)
      (when err (return-from gx-merge (format nil "GENERIX ERROR: ~A" err)))
      (if (hash-table-p res)
          (json-stringify res)
          (princ-to-string res)))))

(defun gx-notify (summary &optional body (gx *gx*))
  "Send a live desktop toast notification on remote Generix via sys_notify."
  (let ((args (make-hash-table :test #'equal)))
    (setf (gethash "summary" args) (princ-to-string summary))
    (when body (setf (gethash "body" args) (princ-to-string body)))
    (multiple-value-bind (res err) (gx-call "sys_notify" args gx)
      (declare (ignore res))
      (if err
          (format nil "GENERIX ERROR: ~A" err)
          (format nil "Notified Generix: ~A" summary)))))

(defun gx-tools (&optional (gx *gx*))
  "List available MCP tool names exposed by remote Generix."
  (multiple-value-bind (res err) (gx-rpc gx "tools/list" (make-hash-table :test #'equal))
    (when err (return-from gx-tools (format nil "GENERIX ERROR: ~A" err)))
    (let ((tools (and (hash-table-p res) (jget res "tools"))))
      (if (vectorp tools)
          (loop for tool across tools
                when (hash-table-p tool)
                  collect (jget tool "name"))
          nil))))
