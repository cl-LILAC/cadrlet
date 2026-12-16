(eval-when (:compile-toplevel :load-toplevel :execute)
  (require :sb-posix))

(in-package #:cadrlet)

;;; ============================================================================
;;; Switchyard Provider (HTTPS JSON via curl --config - with local CA pinning)
;;; ============================================================================

(defclass sy-host ()
  ((id          :initarg :id          :initform ""  :accessor sy-host-id)
   (name        :initarg :name        :initform ""  :accessor sy-host-name)
   (hostname    :initarg :hostname    :initform ""  :accessor sy-host-hostname)
   (platform    :initarg :platform    :initform ""  :accessor sy-host-platform)
   (arch        :initarg :arch        :initform ""  :accessor sy-host-arch)
   (freshness   :initarg :freshness   :initform "unknown" :accessor sy-host-freshness)
   (cpu-pct     :initarg :cpu-pct     :initform nil :accessor sy-host-cpu-pct)
   (load-1m     :initarg :load-1m     :initform nil :accessor sy-host-load-1m)
   (mem-used-gb :initarg :mem-used-gb :initform nil :accessor sy-host-mem-used-gb)
   (mem-tot-gb  :initarg :mem-tot-gb  :initform nil :accessor sy-host-mem-tot-gb)
   (gpu-name    :initarg :gpu-name    :initform nil :accessor sy-host-gpu-name)
   (gpu-busy    :initarg :gpu-busy    :initform nil :accessor sy-host-gpu-busy)
   (vram-used   :initarg :vram-used   :initform nil :accessor sy-host-vram-used)
   (vram-tot    :initarg :vram-tot    :initform nil :accessor sy-host-vram-tot)))

(defmethod print-object ((h sy-host) stream)
  (print-unreadable-object (h stream :type t)
    (format stream "~A (~A ~A · ~A)"
            (sy-host-id h) (sy-host-platform h) (sy-host-arch h) (sy-host-freshness h))))

(defclass sy-workload ()
  ((id        :initarg :id        :initform "" :accessor sy-wl-id)
   (name      :initarg :name      :initform "" :accessor sy-wl-name)
   (host-id   :initarg :host-id   :initform "" :accessor sy-wl-host-id)
   (lifecycle :initarg :lifecycle :initform "unknown" :accessor sy-wl-lifecycle)
   (health    :initarg :health    :initform "unknown" :accessor sy-wl-health)
   (backend   :initarg :backend   :initform "" :accessor sy-wl-backend)
   (purpose   :initarg :purpose   :initform "" :accessor sy-wl-purpose)))

(defmethod print-object ((w sy-workload) stream)
  (print-unreadable-object (w stream :type t)
    (format stream "~A@~A :~A"
            (sy-wl-id w) (sy-wl-host-id w) (string-upcase (sy-wl-lifecycle w)))))

(defclass sy-lock ()
  ((device :initarg :device :initform "" :accessor sy-lock-device)
   (state  :initarg :state  :initform "free" :accessor sy-lock-state)
   (owner  :initarg :owner  :initform "" :accessor sy-lock-owner)
   (scope  :initarg :scope  :initform "" :accessor sy-lock-scope)))

(defmethod print-object ((l sy-lock) stream)
  (print-unreadable-object (l stream :type t)
    (format stream "~A :~A~@[ ~A~]"
            (sy-lock-device l) (string-upcase (sy-lock-state l))
            (when (> (length (sy-lock-owner l)) 0) (sy-lock-owner l)))))

(defclass sy-note ()
  ((id         :initarg :id         :initform "" :accessor sy-note-id)
   (filename   :initarg :filename   :initform "" :accessor sy-note-filename)
   (title      :initarg :title      :initform "" :accessor sy-note-title)
   (snippet    :initarg :snippet    :initform "" :accessor sy-note-snippet)
   (size-bytes :initarg :size-bytes :initform 0  :accessor sy-note-size-bytes)
   (updated-at :initarg :updated-at :initform "" :accessor sy-note-updated-at)
   (revision   :initarg :revision   :initform "" :accessor sy-note-revision)
   (content    :initarg :content    :initform nil :accessor sy-note-content)))

(defmethod print-object ((n sy-note) stream)
  (print-unreadable-object (n stream :type t)
    (format stream "~A (~S rev:~A)"
            (sy-note-id n) (sy-note-title n) (sy-note-revision n))))

(defclass sy-quota-provider ()
  ((id          :initarg :id          :initform ""  :accessor sy-q-id)
   (name        :initarg :name        :initform ""  :accessor sy-q-name)
   (short       :initarg :short       :initform ""  :accessor sy-q-short)
   (bar-pct     :initarg :bar-pct     :initform nil :accessor sy-q-bar-pct)
   (bar-text    :initarg :bar-text    :initform "—" :accessor sy-q-bar-text)
   (last-seen   :initarg :last-seen   :initform ""  :accessor sy-q-last-seen)
   (stale       :initarg :stale       :initform nil :accessor sy-q-stale)
   (credits     :initarg :credits     :initform nil :accessor sy-q-credits)
   (reset-text  :initarg :reset-text  :initform ""  :accessor sy-q-reset-text)
   (sub-summary :initarg :sub-summary :initform ""  :accessor sy-q-sub-summary)))

(defmethod print-object ((q sy-quota-provider) stream)
  (print-unreadable-object (q stream :type t)
    (format stream "~A ~A~@[ (~A)~]" (sy-q-name q) (sy-q-bar-text q)
            (when (> (length (sy-q-reset-text q)) 0) (sy-q-reset-text q)))))

(defclass sy-store ()
  ((url        :initarg :url        :initform nil :accessor sy-store-url)
   (token      :initarg :token      :initform nil :accessor sy-store-token)
   (ca-cert    :initarg :ca-cert    :initform nil :accessor sy-store-ca-cert)
   (hosts      :initarg :hosts      :initform nil :accessor sy-store-hosts)
   (workloads  :initarg :workloads  :initform nil :accessor sy-store-workloads)
   (locks      :initarg :locks      :initform nil :accessor sy-store-locks)
   (notes      :initarg :notes      :initform nil :accessor sy-store-notes)
   (notes-dir  :initarg :notes-dir  :initform nil :accessor sy-store-notes-dir)
   (quotas     :initarg :quotas     :initform nil :accessor sy-store-quotas)
   (quota-lowest-pct :initarg :quota-lowest-pct :initform nil :accessor sy-store-quota-lowest-pct)
   (quota-sync :initarg :quota-sync :initform nil :accessor sy-store-quota-sync)
   (quota-error :initarg :quota-error :initform nil :accessor sy-store-quota-error)
   (last-sync  :initarg :last-sync  :initform nil :accessor sy-store-last-sync)
   (last-error :initarg :last-error :initform nil :accessor sy-store-last-error)))

(defun sy-configured-p (sy)
  (and sy (stringp (sy-store-url sy)) (> (length (sy-store-url sy)) 0)))

(defun sy-parse-error-body (stdout-str stderr-str exit-code)
  (let* ((parsed (ignore-errors (json-parse stdout-str)))
         (jerr (and (hash-table-p parsed) (jget parsed "error"))))
    (cond
      ((and (stringp jerr) (> (length jerr) 0)) jerr)
      ((> (length stderr-str) 0) stderr-str)
      (t (format nil "HTTP error (curl exit ~D)" exit-code)))))

(defun sy-http-get (sy path)
  "Fetch JSON from Switchyard HTTPS endpoint via curl --config - (token never on argv)."
  (unless (sy-configured-p sy)
    (return-from sy-http-get (values nil "Switchyard URL not configured")))
  (let* ((base (string-right-trim "/" (sy-store-url sy)))
         (full-url (concatenate 'string base path))
         (cfg-str
           (with-output-to-string (cfg)
             (format cfg "silent~%show-error~%fail-with-body~%connect-timeout = 3~%max-time = 5~%")
             (when (and (sy-store-ca-cert sy) (probe-file (sy-store-ca-cert sy)))
               (format cfg "cacert = \"~A\"~%" (namestring (sy-store-ca-cert sy))))
             (when (and (sy-store-token sy) (> (length (sy-store-token sy)) 0))
               (format cfg "header = \"Authorization: Bearer ~A\"~%" (sy-store-token sy)))
             (format cfg "url = \"~A\"~%" full-url)))
         (stdout-str "")
         (stderr-str "")
         (exit-code -1))
    (handler-case
        (with-input-from-string (in cfg-str)
          (let ((out-s (make-string-output-stream))
                (err-s (make-string-output-stream)))
            (let ((proc (sb-ext:run-program "curl" '("--config" "-")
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
        (return-from sy-http-get (values nil (format nil "curl exec error: ~A" e)))))
    (if (zerop exit-code)
        (handler-case
            (values (json-parse stdout-str) nil)
          (error (e)
            (values nil (format nil "JSON parse error: ~A" e))))
        (values nil (sy-parse-error-body stdout-str stderr-str exit-code)))))

(defun sy-http-post (sy path payload-obj)
  "POST JSON to Switchyard HTTPS endpoint. Config (with bearer token) uses a 0600 temp file; JSON body streams over stdin."
  (unless (sy-configured-p sy)
    (return-from sy-http-post (values nil "Switchyard URL not configured")))
  (let* ((base (string-right-trim "/" (sy-store-url sy)))
         (full-url (concatenate 'string base path))
         (body-str (json-stringify (or payload-obj (make-hash-table :test #'equal))))
         (cfg-path (format nil "/tmp/cadrlet-sy-~D-~D.cfg" (sb-posix:getpid) (get-internal-real-time)))
         (stdout-str "")
         (stderr-str "")
         (exit-code -1))
    (unwind-protect
         (progn
           (handler-case
               (let ((fd (sb-posix:open cfg-path
                                        (logior sb-posix:o-wronly sb-posix:o-creat sb-posix:o-excl)
                                        #o600)))
                 (unwind-protect
                      (let ((stream (sb-sys:make-fd-stream fd :output t :external-format :utf-8)))
                        (format stream "silent~%show-error~%fail-with-body~%connect-timeout = 3~%max-time = 8~%")
                        (when (and (sy-store-ca-cert sy) (probe-file (sy-store-ca-cert sy)))
                          (format stream "cacert = \"~A\"~%" (namestring (sy-store-ca-cert sy))))
                        (when (and (sy-store-token sy) (> (length (sy-store-token sy)) 0))
                          (format stream "header = \"Authorization: Bearer ~A\"~%" (sy-store-token sy)))
                        (format stream "header = \"Content-Type: application/json\"~%")
                        (format stream "request = \"POST\"~%")
                        (format stream "data-binary = \"@-\"~%")
                        (format stream "url = \"~A\"~%" full-url)
                        (finish-output stream))
                   (sb-posix:close fd)))
             (error (e)
               (return-from sy-http-post (values nil (format nil "curl cfg error: ~A" e)))))
           (handler-case
               (with-input-from-string (in body-str)
                 (let ((out-s (make-string-output-stream))
                       (err-s (make-string-output-stream)))
                   (let ((proc (sb-ext:run-program "curl" (list "--config" cfg-path)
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
               (return-from sy-http-post (values nil (format nil "curl exec error: ~A" e)))))
           (if (zerop exit-code)
               (handler-case
                   (values (json-parse stdout-str) nil)
                 (error (e)
                   (values nil (format nil "JSON parse error: ~A" e))))
               (values nil (sy-parse-error-body stdout-str stderr-str exit-code))))
      (ignore-errors (when (probe-file cfg-path) (delete-file cfg-path))))))

(defun bytes-to-gb (b)
  (when (numberp b) (/ (float b) 1073741824.0)))

(defun parse-sy-fleet! (sy obj)
  (let ((hosts-vec (jget obj "hosts"))
        (wls-vec (jget obj "workloads")))
    (when (vectorp hosts-vec)
      (setf (sy-store-hosts sy)
            (loop for h across hosts-vec
                  when (hash-table-p h)
                    collect
                    (let* ((obs (jget h "observation"))
                           (snap (and (hash-table-p obs) (jget obs "snapshot")))
                           (cpu (and (hash-table-p snap) (jget snap "cpu")))
                           (mem (and (hash-table-p snap) (jget snap "memory")))
                           (gpus (and (hash-table-p snap) (jget snap "gpus")))
                           (gpu0 (and (vectorp gpus) (> (length gpus) 0) (aref gpus 0)))
                           (mtot (and (hash-table-p mem) (jget mem "total_bytes")))
                           (mavail (and (hash-table-p mem) (jget mem "available_bytes"))))
                      (make-instance 'sy-host
                                     :id (or (jget h "id") "")
                                     :name (or (jget h "name") "")
                                     :hostname (or (jget h "hostname") (jget h "id") "")
                                     :platform (or (jget h "platform") "")
                                     :arch (or (jget h "architecture") "")
                                     :freshness (or (and (hash-table-p obs) (jget obs "freshness")) "none")
                                     :cpu-pct (and (hash-table-p cpu) (jget cpu "utilization_percent"))
                                     :load-1m (and (hash-table-p cpu) (jget cpu "load_1m"))
                                     :mem-tot-gb (bytes-to-gb mtot)
                                     :mem-used-gb (when (and (numberp mtot) (numberp mavail))
                                                    (bytes-to-gb (max 0 (- mtot mavail))))
                                     :gpu-name (and (hash-table-p gpu0) (jget gpu0 "driver"))
                                     :gpu-busy (and (hash-table-p gpu0) (jget gpu0 "busy_percent"))
                                     :vram-used (and (hash-table-p gpu0) (bytes-to-gb (jget gpu0 "vram_used_bytes")))
                                     :vram-tot (and (hash-table-p gpu0) (bytes-to-gb (jget gpu0 "vram_total_bytes"))))))))
    (when (vectorp wls-vec)
      (setf (sy-store-workloads sy)
            (stable-sort
             (loop for w across wls-vec
                   when (hash-table-p w)
                     collect (make-instance 'sy-workload
                                            :id (or (jget w "id") "")
                                            :name (or (jget w "name") (jget w "id") "")
                                            :host-id (or (jget w "device_id") (jget w "declared_device_id") "")
                                            :lifecycle (or (jget w "lifecycle") "unknown")
                                            :health (or (jget w "health") "unknown")
                                            :backend (or (jget w "backend") "")
                                            :purpose (or (jget w "purpose") "")))
             (lambda (a b)
               (flet ((rank (x)
                        (cond ((string= (sy-wl-lifecycle x) "running") 0)
                              ((string= (sy-wl-lifecycle x) "degraded") 1)
                              ((string= (sy-wl-lifecycle x) "stopped") 2)
                              (t 3))))
                 (< (rank a) (rank b)))))))))

(defun parse-sy-locks! (sy obj)
  (let ((ledgers (jget obj "ledgers")))
    (when (vectorp ledgers)
      (setf (sy-store-locks sy)
            (loop for l across ledgers
                  when (hash-table-p l)
                    collect (let* ((cur (jget l "current"))
                                   (st (or (jget l "state") (jget l "status") "free")))
                              (make-instance 'sy-lock
                                             :device (or (jget l "device") "")
                                             :state st
                                             :owner (or (and (hash-table-p cur) (jget cur "owner")) "")
                                             :scope (or (and (hash-table-p cur) (jget cur "scope")) ""))))))))

(declaim (ftype (function () string) current-hhmm))

(defun parse-sy-note (obj)
  (when (hash-table-p obj)
    (make-instance 'sy-note
                   :id (or (jget obj "id") "")
                   :filename (or (jget obj "filename") "")
                   :title (or (jget obj "title") (jget obj "id") "")
                   :snippet (or (jget obj "snippet") "")
                   :size-bytes (or (jget obj "size_bytes") 0)
                   :updated-at (or (jget obj "updated_at") "")
                   :revision (or (jget obj "revision") "")
                   :content (jget obj "content"))))

(defun parse-sy-notes! (sy obj)
  (when (hash-table-p obj)
    (when (jget obj "notes_dir")
      (setf (sy-store-notes-dir sy) (jget obj "notes_dir")))
    (let ((vec (jget obj "notes")))
      (when (vectorp vec)
        (setf (sy-store-notes sy)
              (loop for item across vec
                    for note = (parse-sy-note item)
                    when note collect note))))))

(defun sy-notes-refresh-store (sy)
  "Fetch plain-Markdown notes index directly from Switchyard GET /api/notes."
  (multiple-value-bind (obj err) (sy-http-get sy "/api/notes")
    (if err
        (values nil err)
        (progn
          (parse-sy-notes! sy obj)
          (values (sy-store-notes sy) nil)))))

(defun compact-reset-text (s)
  (if (and (stringp s) (> (length s) 0))
      (let* ((trimmed (string-trim '(#\Space #\Tab) s))
             (low (string-downcase trimmed)))
        (if (and (>= (length low) 10) (string= low "resets in " :end1 10))
            (subseq trimmed 10)
            trimmed))
      ""))

(defun compact-bucket-label (label provider-name)
  (let* ((s (string-trim '(#\Space #\Tab) (or label "")))
         (low (string-downcase s))
         (plow (string-downcase (or provider-name ""))))
    (cond
      ((and (> (length plow) 0) (>= (length low) (1+ (length plow)))
            (string= low plow :end1 (length plow))
            (char= (char low (length plow)) #\Space))
       (string-trim '(#\Space) (subseq s (1+ (length plow)))))
      ((and (>= (length low) 4) (string= low "agy " :end1 4))
       (subseq s 4))
      (t s))))

(defun parse-sy-quota! (sy obj)
  "Parse Switchyard GET /api/ai-quota payload into SY-QUOTA-PROVIDER objects."
  (let ((provs nil)
        (pvec (and (hash-table-p obj) (jget obj "providers")))
        (low (and (hash-table-p obj) (jget obj "lowest_pct"))))
    (when (vectorp pvec)
      (loop for p across pvec when (hash-table-p p) do
        (let* ((pname (or (jget p "name") (jget p "id") "?"))
               (bpct (jget p "bar_pct"))
               (btxt (or (jget p "bar_text")
                         (if (numberp bpct) (format nil "~D%" (round bpct)) "—")))
               (items (jget p "items"))
               (best-reset "")
               (best-pct nil)
               (sub-parts nil))
          (when (vectorp items)
            (loop for it across items when (and (hash-table-p it) (truthy-json (jget it "available"))) do
              (let ((kind (or (jget it "kind") ""))
                    (rpct (jget it "remaining_pct"))
                    (rtxt (compact-reset-text (jget it "resets_in_text")))
                    (lbl (compact-bucket-label (jget it "label") pname))
                    (dval (or (jget it "display_value") "")))
                (when (string= kind "percent")
                  (when (and (> (length rtxt) 0)
                             (or (zerop (length best-reset))
                                 (and (numberp rpct) (or (null best-pct) (< rpct best-pct)))))
                    (setf best-reset rtxt
                          best-pct rpct))
                  (when (> (length dval) 0)
                    (push (format nil "~A:~A" lbl dval) sub-parts))))))
          (setf sub-parts (nreverse sub-parts))
          (push (make-instance 'sy-quota-provider
                               :id (or (jget p "id") "")
                               :name pname
                               :short (or (jget p "short") "")
                               :bar-pct (when (numberp bpct) (float bpct))
                               :bar-text btxt
                               :last-seen (or (jget p "last_seen_text") "")
                               :stale (truthy-json (jget p "is_stale"))
                               :credits (let ((c (jget p "credits_compact")))
                                          (when (and (stringp c) (> (length c) 0)) c))
                               :reset-text best-reset
                               :sub-summary (if (> (length sub-parts) 1)
                                                (format nil "~{~A~^ · ~}" sub-parts)
                                                ""))
                provs))))
    (setf (sy-store-quotas sy) (nreverse provs)
          (sy-store-quota-lowest-pct sy) (when (numberp low) (float low))
          (sy-store-quota-error sy) nil
          (sy-store-quota-sync sy) (current-hhmm))
    (sy-store-quotas sy)))

(defun sy-quota-refresh-store (sy)
  "Fetch live AI provider quota data from Switchyard GET /api/ai-quota."
  (unless (sy-configured-p sy)
    (setf (sy-store-quota-error sy) "Switchyard not configured")
    (return-from sy-quota-refresh-store (values nil "Switchyard not configured")))
  (multiple-value-bind (obj err) (sy-http-get sy "/api/ai-quota")
    (if err
        (progn
          (setf (sy-store-quota-error sy) err)
          (values nil err))
        (values (parse-sy-quota! sy obj) nil))))

(defun sy-note-fetch (sy id)
  "Fetch a single Switchyard note (with full content and CAS revision) directly via GET /api/notes/{id}."
  (multiple-value-bind (obj err) (sy-http-get sy (format nil "/api/notes/~A" id))
    (if err
        (values nil err)
        (values (parse-sy-note obj) nil))))

(defun sy-note-update-remote (sy id content &key expected-revision)
  "Save a note directly to Switchyard POST /api/notes/{id} (using content-hash CAS when expected-revision is given)."
  (let ((payload (make-hash-table :test #'equal)))
    (setf (gethash "content" payload) content)
    (when (and expected-revision (> (length expected-revision) 0))
      (setf (gethash "expected_revision" payload) expected-revision))
    (multiple-value-bind (obj err) (sy-http-post sy (format nil "/api/notes/~A" id) payload)
      (if err
          (values nil err)
          (let ((note (parse-sy-note obj)))
            (sy-notes-refresh-store sy)
            (values note nil))))))

(defun sy-note-create-remote (sy &key title slug (content ""))
  "Create a new note directly in Switchyard POST /api/notes."
  (let ((payload (make-hash-table :test #'equal)))
    (when (and title (> (length title) 0)) (setf (gethash "title" payload) title))
    (when (and slug (> (length slug) 0))   (setf (gethash "slug" payload) slug))
    (setf (gethash "content" payload) (or content ""))
    (multiple-value-bind (obj err) (sy-http-post sy "/api/notes" payload)
      (if err
          (values nil err)
          (let ((note (parse-sy-note obj)))
            (sy-notes-refresh-store sy)
            (values note nil))))))

(defun sy-note-delete-remote (sy id &key expected-revision)
  "Delete a note directly in Switchyard POST /api/notes/{id}/delete."
  (let ((payload (make-hash-table :test #'equal)))
    (when (and expected-revision (> (length expected-revision) 0))
      (setf (gethash "expected_revision" payload) expected-revision))
    (multiple-value-bind (obj err) (sy-http-post sy (format nil "/api/notes/~A/delete" id) payload)
      (if err
          (values nil err)
          (progn
            (sy-notes-refresh-store sy)
            (values obj nil))))))

(defun sy-refresh-store (sy)
  "Refresh cached Switchyard fleet + locks + notes index into SY. Returns T on success, NIL on error."
  (unless (sy-configured-p sy)
    (setf (sy-store-last-error sy) "Not configured (set :switchyard-url in ~/.config/cadrlet/config.lisp)")
    (return-from sy-refresh-store nil))
  (multiple-value-bind (fleet err) (sy-http-get sy "/api/fleet")
    (when err
      (setf (sy-store-last-error sy) err)
      (return-from sy-refresh-store nil))
    (parse-sy-fleet! sy fleet))
  (multiple-value-bind (locks err) (sy-http-get sy "/api/locks")
    (when (and locks (null err))
      (parse-sy-locks! sy locks)))
  (sy-notes-refresh-store sy)
  (sy-quota-refresh-store sy)
  (setf (sy-store-last-error sy) nil
        (sy-store-last-sync sy) (current-hhmm))
  t)
