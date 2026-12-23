(in-package #:cadrlet)

;;; ============================================================================
;;; Global Live State (directly inspectable & scriptable from F4 Listener)
;;; ============================================================================

(defvar *app* nil)
(defvar *hosts* nil)
(defvar *agents* nil)
(defvar *inbox* nil)
(defvar *current* nil)
(defvar *sy* nil)

(defclass cadrlet-app ()
  ((store            :initarg :store :accessor app-store)
   (sy               :initarg :sy    :initform (make-instance 'sy-store) :accessor app-sy)
   (gx               :initarg :gx    :initform (make-instance 'gx-client) :accessor app-gx)
   (grid             :initarg :grid  :accessor app-grid)
   (room             :initform :desk :accessor app-room)
   (prev-room        :initform nil   :accessor app-prev-room)
   (theme            :initarg :theme :initform :amber :accessor app-theme)
   (running          :initform t     :accessor app-running)
   (selected-idx     :initform 0     :accessor app-selected-idx)
   (selected-key     :initform nil   :accessor app-selected-key)
   (desk-view        :initform :tree :accessor app-desk-view)
   (desk-show-exited :initform nil   :accessor app-desk-show-exited)
   (desk-recent-only :initform nil   :accessor app-desk-recent-only)
   (desk-recent-secs :initform 1200  :accessor app-desk-recent-secs)
   (desk-collapsed   :initform (make-hash-table :test #'equal) :accessor app-desk-collapsed)
   (desk-cursor-key  :initform nil   :accessor app-desk-cursor-key)
   (desk-scroll      :initform 0     :accessor app-desk-scroll)
   ;; F1 Desk Create / Delete (with confirm) modal state
   (dialog-mode      :initform nil   :accessor app-dialog-mode)      ; nil | :create | :delete | :rename
   ;; Global Prompt V2 (side2_ask_user) modal state + minimized-draft cache
   (prompt-modal     :initform nil   :accessor app-prompt-modal)
   (prompt-drafts    :initform (make-hash-table :test #'equal) :accessor app-prompt-drafts)
   (dlg-kind         :initform :tab  :accessor app-dlg-kind)         ; :space | :tab | :shell
   (dlg-field        :initform 0     :accessor app-dlg-field)
   (dlg-host         :initform ""    :accessor app-dlg-host)
   (dlg-space-id     :initform nil   :accessor app-dlg-space-id)
   (dlg-tab-id       :initform nil   :accessor app-dlg-tab-id)
   (dlg-session-id   :initform nil   :accessor app-dlg-session-id)
   (dlg-template     :initform "shell" :accessor app-dlg-template)
   (dlg-name         :initform ""    :accessor app-dlg-name)
   (dlg-cwd          :initform ""    :accessor app-dlg-cwd)
   (dlg-target-label :initform ""    :accessor app-dlg-target-label)
   (dlg-target-count :initform 0     :accessor app-dlg-target-count)
   (dlg-target-agent :initform nil   :accessor app-dlg-target-agent)
   (jump-mode        :initform nil   :accessor app-jump-mode)
   (fuzzy-open       :initform nil   :accessor app-fuzzy-open)
   (fuzzy-query      :initform ""    :accessor app-fuzzy-query)
   (fuzzy-sel        :initform 0     :accessor app-fuzzy-sel)
   (gx-windows       :initform nil   :accessor app-gx-windows)
   (interactor-open  :initform nil   :accessor app-interactor-open)
   (interactor-buf   :initform ""    :accessor app-interactor-buf)
   (last-echo        :initform "(cadrlet:ready)" :accessor app-last-echo)
   (restart-cond     :initform nil   :accessor app-restart-cond)
   (f12-open         :initform nil   :accessor app-f12-open)
   (pan-x            :initform 0     :accessor app-pan-x)
   (pan-y            :initform 0     :accessor app-pan-y)
   (quote-next-key :initform nil :accessor app-quote-next-key)
   (unsent-key :initform nil :accessor app-unsent-key)
   (input-notice :initform nil :accessor app-input-notice)
   (tx-scroll        :initform 0     :accessor app-tx-scroll)
   (tx-anchor        :initform nil   :accessor app-tx-anchor)
   (tx-selected      :initform 0     :accessor app-tx-selected)
   (tx-follow        :initform t     :accessor app-tx-follow)
   ;; F4 Glish / Listener state
   (repl-input       :initform ""    :accessor app-repl-input)
   (repl-log         :initform nil   :accessor app-repl-log)
   (repl-history     :initform nil   :accessor app-repl-history)
   (repl-hist-idx    :initform -1    :accessor app-repl-hist-idx)
   (repl-scroll      :initform 0     :accessor app-repl-scroll)
   (want-tty-shell   :initform nil   :accessor app-want-tty-shell)
   (inspector-open   :initform t     :accessor app-inspector-open)
   ;; F5 Notebook state (direct Switchyard Notes + offline local fallback)
   (note-path        :initform nil   :accessor app-note-path)
   (note-source      :initform :local :accessor app-note-source)
   (note-id          :initform nil   :accessor app-note-id)
   (note-rev         :initform nil   :accessor app-note-rev)
   (note-title       :initform "cadrlet.md (local)" :accessor app-note-title)
   (note-sidebar     :initform t     :accessor app-note-sidebar)
   (note-sidebar-mode :initform :notes :accessor app-note-sidebar-mode) ; :notes | :files
   (note-focus       :initform :editor :accessor app-note-focus)
   (note-list-idx    :initform 0     :accessor app-note-list-idx)
   (files-dir        :initform nil   :accessor app-files-dir)
   (files-entries    :initform nil   :accessor app-files-entries)
   (files-idx        :initform 0     :accessor app-files-idx)
   (files-show-hidden :initform nil  :accessor app-files-show-hidden)
   (note-status      :initform nil   :accessor app-note-status)
   (note-lines       :initform (list "# cadrlet field notes" "" "") :accessor app-note-lines)
   (note-row         :initform 2     :accessor app-note-row)
   (note-col         :initform 0     :accessor app-note-col)
   (note-dirty       :initform nil   :accessor app-note-dirty)
   ;; F5 Notebook Vim modal editing state
   (note-vim-mode      :initform :normal :accessor app-note-vim-mode)      ; :normal | :insert | :visual | :vline | :ex
   (note-pending-key   :initform nil     :accessor app-note-pending-key)   ; nil | #\g | #\d | #\y
   (note-vis-start-row :initform 0       :accessor app-note-vis-start-row)
   (note-vis-start-col :initform 0       :accessor app-note-vis-start-col)
   (note-yank-buf      :initform ""      :accessor app-note-yank-buf)
   (note-yank-linewise :initform nil     :accessor app-note-yank-linewise)
   (note-ex-buf        :initform ""      :accessor app-note-ex-buf)
   (pending-note-action :initform nil :accessor pending-note-action)
   (offline-p :initform nil :accessor app-offline-p)
   (note-undo-stack    :initform nil     :accessor app-note-undo-stack)
   ;; F6 Field hardware + serial
   (wifi-backend :initarg :wifi-backend :initform nil :accessor app-wifi-backend)
   (wifi :initform nil :accessor app-wifi)
   (hw               :initform (make-hw-snapshot) :accessor app-hw)
   (lilac            :initform (make-lilac-snapshot) :accessor app-lilac)
   (field-right-mode :initform :auto :accessor app-field-right-mode) ; :auto | :lilac | :serial
   (last-hw-ms       :initform 0     :accessor app-last-hw-ms)
   (last-wall-sec    :initform (get-universal-time) :accessor app-last-wall-sec)
   (view-revision :initform 0 :accessor app-view-revision)
   (workers :initform nil :accessor app-workers)
   (queued-read :initform nil :accessor app-queued-read)
   (connect-attempt :initform nil :accessor app-connect-attempt)
   (connect-worker :initform nil :accessor app-connect-worker)
   (next-reconnect-ms :initform 0    :accessor app-next-reconnect-ms)
   (reattach-on-welcome :initform nil :accessor app-reattach-on-welcome)
   (pending-remote-key-until-ms :initform 0 :accessor app-pending-remote-key-until-ms)
   (serial-fd        :initform -1    :accessor app-serial-fd)
   (serial-dev       :initform nil   :accessor app-serial-dev)
   (serial-lines     :initform (list "USB-serial idle. Press [c] to connect /dev/ttyUSB0 (115200 8N1).") :accessor app-serial-lines)
   (serial-scroll    :initform 0     :accessor app-serial-scroll)
   (serial-input     :initform ""    :accessor app-serial-input)
   ;; F7 Docs (Document Examiner)
   (docs-topic       :initform 0     :accessor app-docs-topic)
   (docs-scroll      :initform 0     :accessor app-docs-scroll)
   ;; F10 Yard (Switchyard Model Board)
   (sy-pane          :initform :hosts :accessor app-sy-pane)
   (sy-host-idx      :initform 0     :accessor app-sy-host-idx)
   (sy-wl-idx        :initform 0     :accessor app-sy-wl-idx)
   (sy-running-only  :initform t     :accessor app-sy-running-only)
   (sy-filter-host   :initform nil   :accessor app-sy-filter-host)
   (sy-cpu-hist      :initform (make-hash-table :test #'equal) :accessor app-sy-cpu-hist)
   ;; Cyberdeck Juice: animation tick, sparkline rings, bell, screensaver
   (anim-tick        :initform 0     :accessor app-anim-tick)
   (last-anim-ms     :initform 0     :accessor app-last-anim-ms)
   (last-input-ms    :initform 0     :accessor app-last-input-ms)
   (idle-secs        :initarg :idle-secs    :initform 300 :accessor app-idle-secs)
   (no-intro         :initarg :no-intro     :initform nil :accessor app-no-intro)
   (bell-enabled     :initarg :bell-enabled :initform nil :accessor app-bell-enabled)
   (prev-blocked     :initform 0     :accessor app-prev-blocked)
   (screensaver-on   :initform nil   :accessor app-screensaver-on)
   (saver-mode       :initform :matrix :accessor app-saver-mode)
   (rx-flash-ms      :initform 0     :accessor app-rx-flash-ms)
   (tx-flash-ms      :initform 0     :accessor app-tx-flash-ms)
   (action-flash-ms  :initform 0     :accessor app-action-flash-ms)
   (transition-style :initarg :transition-style :initform :wipe :accessor app-transition-style)
   (mouse-enabled    :initarg :mouse-enabled    :initform t     :accessor app-mouse-enabled)
   (ui-hitboxes      :initform nil   :accessor app-ui-hitboxes)
   (last-click-ms    :initform 0     :accessor app-last-click-ms)
   (last-click-key   :initform nil   :accessor app-last-click-key)
   (tty-active       :initform nil   :accessor app-tty-active)
   (hw-watts-hist    :initform nil   :accessor app-hw-watts-hist)
   (hw-load-hist     :initform nil   :accessor app-hw-load-hist)
   (hw-wifi-hist     :initform nil   :accessor app-hw-wifi-hist)
   (dirty            :initform t     :accessor app-dirty)
   (bg-dirty         :initform nil   :accessor app-bg-dirty)
   (last-render-ms   :initform 0     :accessor app-last-render-ms)))

(defun sync-globals (app)
  (let* ((st (app-store app))
         (ags (store-agents st))
         (key (app-selected-key app))
         (key-pos (when (and key ags)
                    (position key ags :key #'agent-key :test #'equal)))
         (pending-until (app-pending-remote-key-until-ms app))
         (awaiting-remote (and key (null key-pos)
                               (> pending-until 0)
                               (< (safe-now-ms) pending-until)))
         (idx (cond
                (key-pos key-pos)
                (ags (max 0 (min (1- (length ags)) (app-selected-idx app))))
                (t 0)))
         (cur (cond
                (key-pos (nth key-pos ags))
                (awaiting-remote nil)
                (ags (nth idx ags))
                (t nil))))
    (when (or key-pos (and (> pending-until 0) (not awaiting-remote)))
      (setf (app-pending-remote-key-until-ms app) 0))
    (setf (app-selected-idx app) idx
          (app-selected-key app) (if awaiting-remote key (when cur (agent-key cur)))
          *app* app
          *hosts* (store-hosts st)
          *agents* ags
          *inbox* (store-questions st)
          *current* cur
          *sy* (app-sy app)
          *gx* (app-gx app))))

(defun desk-host-key (host-id) (list :host host-id))
(defun desk-space-key (host-id sp-id) (list :space host-id (or sp-id :none)))
(defun desk-tab-key (host-id sp-id tab-id) (list :tab host-id (or sp-id :none) (or tab-id :none)))
(defun desk-agent-key (agent) (list :agent (agent-host agent) (agent-session-id agent)))

(defun uncollapse-agent-ancestors! (app agent)
  (when agent
    (let ((ht (app-desk-collapsed app))
          (h (agent-host agent))
          (sp (agent-space-id agent))
          (tb (agent-tab-id agent)))
      (remhash (desk-host-key h) ht)
      (remhash (desk-space-key h sp) ht)
      (remhash (desk-tab-key h sp tb) ht))))

(defun select-agent (app agent)
  (when agent
    (let ((pos (position (agent-key agent) (store-agents (app-store app))
                         :key #'agent-key :test #'equal)))
      (uncollapse-agent-ancestors! app agent)
      (setf (app-pending-remote-key-until-ms app) 0
            (app-selected-key app) (agent-key agent)
            (app-selected-idx app) (or pos 0)
            (app-desk-cursor-key app) (desk-agent-key agent)
            (app-dirty app) t))))

(defun select-agent-at (app idx)
  (let* ((ags (store-agents (app-store app)))
         (n (length ags)))
    (when (> n 0)
      (let* ((i (mod idx n))
             (a (nth i ags)))
        (uncollapse-agent-ancestors! app a)
        (setf (app-pending-remote-key-until-ms app) 0
              (app-selected-idx app) i
              (app-selected-key app) (agent-key a)
              (app-desk-cursor-key app) (desk-agent-key a)
              (app-dirty app) t)))))

(defun current-agent (app)
  (sync-globals app)
  *current*)

;;; ============================================================================
;;; Interactive Lisp API (for F4 Listener & bottom Interactor)
;;; ============================================================================

(declaim (ftype (function (t) t) attempt-connect toggle-sizing write-notebook render-screensaver
                                 render-app-to-grid snapshot-grid-cells sync-prompt-modal!
                                 render-prompt-modal)
         (ftype (function (t &optional t) t) open-prompt-modal)
         (ftype (function (t t) t) handle-prompt-modal-key)
         (ftype (function (t t t t) t) handle-prompt-modal-mouse)
         (ftype (function (t) *) open-wifi close-wifi render-wifi)
         (ftype (function (t t) *) handle-wifi-key)
         (ftype (function (t &optional t) *) save-notebook)
         (ftype (function (t t &key (:remember-return t)) t) switch-room)
         (ftype (function (t) string) braille-spinner-char)
         (ftype (function (t t) t) whisper-pulse-color handle-mouse handle-key)
         (ftype (function (t t &optional t) t) play-room-sweep)
         (ftype (function (t t t t t &optional t) t) play-fullscreen-transition)
         (ftype (function (t &optional t) string) sparkline-string)
         (ftype (function (t t &optional t) list) push-ring)
         (ftype (function (t t t) list) lerp-theme-alist)
         (ftype (function (t t &key (:subtitle t) (:checks t)) t) play-crt-boot-intro))

(defun count-blocked-agents (st)
  "Zero-alloc count of blocked / pending-question agents."
  (let ((n 0))
    (declare (type fixnum n))
    (dolist (a (store-agents st) n)
      (when (or (agent-question st a)
                (string= (agent-state a) "blocked"))
        (incf n)))))

(defun any-working-agent-p (st)
  "Zero-alloc check whether any agent is currently working."
  (dolist (a (store-agents st) nil)
    (when (string= (agent-state a) "working")
      (return t))))

(defun trigger-action-flash (app &optional (dur-ms 360))
  "Briefly highlight the bottom cyberdeck echo bar on user actions."
  (when app
    (setf (app-action-flash-ms app) (+ (safe-now-ms) dur-ms)
          (app-dirty app) t)))

(defun pulse-tx-led (app &optional (dur-ms 240))
  (when app
    (setf (app-tx-flash-ms app) (+ (safe-now-ms) dur-ms))))

(defun pulse-rx-led (app &optional (dur-ms 240))
  (when app
    (setf (app-rx-flash-ms app) (+ (safe-now-ms) dur-ms))))

(defconstant +bg-render-interval-ms+ 120)
(defconstant +screensaver-tick-ms+ 500)

(defun compute-poll-timeout-ms (app &optional (now-ms (safe-now-ms)))
  "Check an active dial promptly, and sleep longer when the screen is quiet."
  (when (app-connect-attempt app) (return-from compute-poll-timeout-ms 30))
  (when (app-workers app) (return-from compute-poll-timeout-ms 60))
  (when (app-bg-dirty app)
    (return-from compute-poll-timeout-ms
      (max 0 (- (+ (app-last-render-ms app) +bg-render-interval-ms+) now-ms))))
  (when (app-screensaver-on app)
    (return-from compute-poll-timeout-ms +screensaver-tick-ms+))
  (let ((st (app-store app)))
    (if (or (> (app-prev-blocked app) 0)
            (and (eq (app-room app) :desk) (any-working-agent-p st))
            (> (app-next-reconnect-ms app) 0)
            (< now-ms (app-rx-flash-ms app))
            (< now-ms (app-tx-flash-ms app))
            (< now-ms (app-action-flash-ms app)))
        220
        2000)))

(defun screensaver (&optional (on t))
  "Activate (or dismiss) the ambient phosphor Fleet Constellation screensaver."
  (when *app*
    (setf (app-screensaver-on *app*) (not (null on))
          (cell-grid-force-full (app-grid *app*)) t
          (app-dirty *app*) t))
  on)

(defun blocked-agents ()
  (when *app*
    (let ((st (app-store *app*)))
      (remove-if-not (lambda (a)
                       (or (agent-question st a)
                           (string= (agent-state a) "blocked")))
                     (store-agents st)))))

(defun attention-agents ()
  (when *app*
    (let ((st (app-store *app*)))
      (remove-if-not (lambda (a)
                       (or (agent-question st a)
                           (string= (agent-state a) "blocked")
                           (agent-attention a)))
                     (store-agents st)))))

(defun unread-agents ()
  "Return live agents that finished working and have unread output (done-unread)."
  (when *app*
    (let ((st (app-store *app*)))
      (remove-if-not (lambda (a) (and (agent-alive a) (agent-done-unread-p st a)))
                     (store-agents st)))))

(defun inbox () (when *app* (store-questions (app-store *app*))))
(defun hosts () (when *app* (store-hosts (app-store *app*))))
(defun agents () (when *app* (store-agents (app-store *app*))))

(defun set-theme (theme)
  (when (and *app* (member theme '(:amber :matrix :paper :slate)))
    (setf (app-theme *app*) theme
          (cell-grid-force-full (app-grid *app*)) t
          (app-dirty *app*) t))
  theme)

(defun goto-room (r)
  (when (and *app* (member r '(:desk :terminal :transcript :listener :notebook :field :docs :yard)))
    (switch-room *app* r))
  r)

(defun sy-refresh ()
  (when *app*
    (let ((ok (sy-refresh-store (app-sy *app*))))
      (setf (app-dirty *app*) t)
      (if ok
          (list :ok (length (sy-store-hosts (app-sy *app*)))
                (length (sy-store-workloads (app-sy *app*))))
          (list :error (sy-store-last-error (app-sy *app*)))))))

(defun sy-hosts () (when *app* (sy-store-hosts (app-sy *app*))))
(defun sy-workloads () (when *app* (sy-store-workloads (app-sy *app*))))
(defun sy-locks () (when *app* (sy-store-locks (app-sy *app*))))

(defun sy-quota (&optional (refresh t))
  "Return Switchyard AI quota providers (refreshing from GET /api/ai-quota when REFRESH is T)."
  (when *app*
    (let ((sy (app-sy *app*)))
      (when (and refresh (sy-configured-p sy))
        (sy-quota-refresh-store sy)
        (setf (app-dirty *app*) t))
      (sy-store-quotas sy))))

(defun split-lines-lf (text)
  (let ((lines nil)
        (start 0)
        (len (length (or text ""))))
    (if (zerop len)
        (list "")
        (progn
          (loop for i below len do
            (when (char= (char text i) #\Newline)
              (push (string-right-trim '(#\Return) (subseq text start i)) lines)
              (setf start (1+ i))))
          (when (<= start len)
            (push (string-right-trim '(#\Return) (subseq text start len)) lines))
          (nreverse lines)))))

(defun join-lines-lf (lines)
  (with-output-to-string (out)
    (loop for ln in lines for i from 0 do
      (when (> i 0) (write-char #\Newline out))
      (write-string ln out))
    (write-char #\Newline out)))

(defun sy-notes ()
  "Refresh and return the list of Switchyard plain-Markdown notes directly from Switchyard."
  (when *app*
    (multiple-value-bind (notes err) (sy-notes-refresh-store (app-sy *app*))
      (setf (app-dirty *app*) t)
      (if err (list :error err) notes))))

(defvar *discard-note* nil)

(defun protect-note (app action)
  "Defer an operation that could replace the current unsaved buffer."
  (when (and (app-note-dirty app) (not *discard-note*))
    (setf (pending-note-action app) action (app-dirty app) t)))

(defun request-app-exit (app)
  (unless (protect-note app (lambda () (request-app-exit app)))
    (when *discard-note* (setf (app-note-dirty app) nil))
    (setf (app-running app) nil)))

(defun resolve-note-action (app key)
  (let ((action (pending-note-action app)))
    (when (member key '(#\s #\d #\c :esc))
      (setf (pending-note-action app) nil (app-dirty app) t)
      (cond ((eql key #\s) (save-notebook app action))
            ((eql key #\d) (let ((*discard-note* t)) (funcall action)))))))

(require :sb-posix)

(defun preserve-note-draft (app)
  "Save a private recovery file on signal or unwinding the main loop."
  (when (app-note-dirty app)
    (handler-case
        (let* ((base (or (sb-ext:posix-getenv "XDG_STATE_HOME")
                         (namestring (merge-pathnames ".local/state" (user-homedir-pathname)))))
               (path (format nil "~A/cadrlet/draft-~D-~36R.md" base
                             (get-universal-time) (random (ash 1 64)))))
          (ensure-directories-exist path)
          (let* ((fd (sb-posix:open path (logior sb-posix:o-wronly sb-posix:o-creat
                                                sb-posix:o-excl) #o600))
                 (out (sb-sys:make-fd-stream fd :output t :external-format :utf-8)))
            (unwind-protect
                 (progn (write-string (join-lines-lf (app-note-lines app)) out)
                        (finish-output out)
                        (sb-posix:fsync fd))
              (close out)))
          (format *error-output* "~&Recovered unsaved note at ~A~%" path)
          path)
      (error (err) (format *error-output* "~&Draft recovery failed: ~A~%" err)))))

;; At most one shell command, read and write. Only the UI thread
;; publishes results. A newer request can replace a queued read.
(defstruct view-worker kind thread complete)

(defun %worker-busy-p (app kind)
  (find kind (app-workers app) :key #'view-worker-kind))

(defun %start-view-worker (app kind work complete)
  (let ((thread (sb-thread:make-thread
                 (lambda ()
                   (handler-case (multiple-value-list (funcall work))
                     (error () nil)))
                 :name (if (eq kind :shell) "Cadrlet shell" "Cadrlet refresh"))))
    (push (make-view-worker :kind kind :thread thread :complete complete)
          (app-workers app))
    (setf (app-dirty app) t)
    :pending))

(defun %snapshot-sy (sy)
  (make-instance 'sy-store :url (sy-store-url sy)
                 :token (sy-store-token sy) :ca-cert (sy-store-ca-cert sy)
                 :locks (sy-store-locks sy) :notes (sy-store-notes sy)
                 :notes-dir (sy-store-notes-dir sy)
                 :quotas (sy-store-quotas sy)
                 :quota-lowest-pct (sy-store-quota-lowest-pct sy)
                 :quota-sync (sy-store-quota-sync sy)))

(defun %request-view-read (app work complete)
  (let ((revision (incf (app-view-revision app)))
        (sy (app-sy app)))
    (flet ((start ()
             (when (and (= revision (app-view-revision app)) (eq sy (app-sy app)))
               (%start-view-worker
                app :read work
                (lambda (results)
                  (when (and (= revision (app-view-revision app)) (eq sy (app-sy app)))
                    (funcall complete (first results)
                             (if results (second results) "Read failed"))
                    (setf (app-dirty app) t)))))))
      (if (%worker-busy-p app :read)
          (setf (app-queued-read app) #'start)
          (start)))
    :pending))

(defun poll-view-workers (app)
  (dolist (w (app-workers app))
    (unless (sb-thread:thread-alive-p (view-worker-thread w))
      (setf (app-workers app) (remove w (app-workers app)))
      (handler-case
          (funcall (view-worker-complete w)
                   (sb-thread:join-thread (view-worker-thread w) :default nil))
        (error ()
          (setf (app-last-echo app) "Could not apply background result"
                (app-dirty app) t)))))
  (when (and (app-queued-read app) (not (%worker-busy-p app :read)))
    (funcall (shiftf (app-queued-read app) nil))))

(declaim (ftype (function (t t t) *) %install-sy-note))

(defun open-sy-note-into-app (app id &optional after)
  (when (protect-note app (lambda () (open-sy-note-into-app app id after)))
    (return-from open-sy-note-into-app (values nil "Unsaved note")))
  (let ((sy (app-sy app)) (buffer (app-note-lines app))
        (saved (join-lines-lf (app-note-lines app))))
    (if (and (app-tty-active app) (eq (app-room app) :notebook))
        (%request-view-read
         app (lambda () (sy-note-fetch sy id))
         (lambda (note err)
           (when (and (eq buffer (app-note-lines app))
                      (string= saved (join-lines-lf (app-note-lines app))))
             (%install-sy-note app note err)
             (when (and after note (null err)) (funcall after)))))
        (multiple-value-bind (note err) (sy-note-fetch sy id)
          (multiple-value-prog1 (%install-sy-note app note err)
            (when (and after note (null err)) (funcall after)))))))

(defun %install-sy-note (app note err)
  (let ((err (or err (and (null note) "Note unavailable"))))
    (if err
        (progn
          (setf (app-note-status app) (format nil "ERR: ~A" err)
                (app-last-echo app) (format nil "; note error: ~A" err)
                (app-dirty app) t)
          (values nil err))
        (let ((lines (split-lines-lf (or (sy-note-content note) ""))))
          (setf (app-note-source app) :switchyard
                (app-note-id app) (sy-note-id note)
                (app-note-rev app) (sy-note-revision note)
                (app-note-title app) (sy-note-title note)
                (app-note-lines app) (or lines (list ""))
                (app-note-row app) 0
                (app-note-col app) 0
                (app-note-dirty app) nil
                (app-note-focus app) :editor
                (app-note-vim-mode app) :normal
                (app-note-pending-key app) nil
                (app-note-ex-buf app) ""
                (app-note-undo-stack app) nil
                (app-note-status app) (format nil "loaded rev:~A" (sy-note-revision note))
                (app-last-echo app) (format nil "(sy-note-open ~S)" (sy-note-id note))
                (app-dirty app) t)
          (values note nil)))))

(defun sy-note-open (id)
  "Open a Switchyard note by ID directly into F5 NOTE."
  (when *app*
    (multiple-value-bind (note err) (open-sy-note-into-app *app* id)
      (if err
          (list :error err)
          (progn
            (switch-room *app* :notebook)
            note)))))

(defun sy-note-save ()
  "Save the current F5 NOTE buffer directly to Switchyard (or local disk if editing local scratchpad)."
  (when *app*
    (save-notebook *app*)))

(defun %submit-note-write (app title content &optional after)
  "Finish a create or a revision-checked save without overwriting newer edits."
  (when (%worker-busy-p app :write)
    (setf (app-note-status app) "A note write is already pending" (app-dirty app) t)
    (return-from %submit-note-write :busy))
  (let* ((sy (app-sy app)) (snapshot (%snapshot-sy sy))
         (id (app-note-id app)) (old-rev (app-note-rev app))
         (initial (join-lines-lf (app-note-lines app)))
         (view (incf (app-view-revision app))))
    (setf (app-note-status app) (if title "Creating note…" "Saving…"))
    (%start-view-worker
     app :write
     (lambda ()
       (if title
           (sy-note-create-remote snapshot :title title :content content)
           (sy-note-update-remote snapshot id content :expected-revision old-rev)))
     (lambda (result)
       (let* ((note (first result))
              (err (or (second result) (and (null note) "Outcome uncertain. Refresh before retrying.")))
              (active (and (= view (app-view-revision app)) (eq sy (app-sy app))))
              (same (and (eq sy (app-sy app)) (equal (app-note-id app) id)
                         (equal old-rev (app-note-rev app))))
              (unchanged (and same (string= initial (join-lines-lf (app-note-lines app))))))
         (when (and active (null err))
           (setf (sy-store-notes sy) (sy-store-notes snapshot)
                 (sy-store-notes-dir sy) (sy-store-notes-dir snapshot)))
         (cond
           (err
            (when (and same (or active (not title)))
              (setf (app-note-status app) (format nil "Save failed. ~A" err))))
           (title
            (when (and active unchanged)
              (unless (sy-note-content note) (setf (sy-note-content note) content))
              (%install-sy-note app note nil)
              (setf (app-note-row app) (max 0 (1- (length (app-note-lines app)))))))
           ((and same (eq (app-note-source app) :switchyard))
            ;; The acknowledged revision is the base of any newer local edit.
            (setf (app-note-rev app) (sy-note-revision note)
                  (app-note-title app) (sy-note-title note)
                  (app-note-dirty app) (not unchanged)
                  (app-note-status app) (if unchanged "Saved" "Older version saved. New edits remain."))
            (when (and active unchanged after) (funcall after))))
         (setf (app-dirty app) t))))))

(defun sy-note-new (title &optional content)
  "Create a new note directly in Switchyard and open it in F5 NOTE."
  (when *app*
    (when (protect-note *app* (lambda () (sy-note-new title content)))
      (return-from sy-note-new (list :error "Unsaved note")))
    (let* ((body (or content (format nil "# ~A~%~%" title))))
      (when (and (app-tty-active *app*) (eq (app-room *app*) :notebook))
        (return-from sy-note-new (%submit-note-write *app* title body)))
      (multiple-value-bind (note err)
          (sy-note-create-remote (app-sy *app*) :title title :content body)
        (if err
            (progn
              (setf (app-note-status *app*) (format nil "CREATE ERR: ~A" err)
                    (app-dirty *app*) t)
              (list :error err))
            (progn
              (open-sy-note-into-app *app* (sy-note-id note))
              (setf (app-note-row *app*) (max 0 (1- (length (app-note-lines *app*)))))
              (switch-room *app* :notebook)
              note))))))

(defun sy-table (&optional (kind :hosts))
  (when *app*
    (let ((sy (app-sy *app*)))
      (with-output-to-string (out)
        (case kind
          (:workloads
           (dolist (w (sy-store-workloads sy))
             (format out "~-24A ~-14A ~-10A ~A~%"
                     (sy-wl-id w) (sy-wl-host-id w) (sy-wl-lifecycle w) (sy-wl-health w))))
          (:locks
           (dolist (l (sy-store-locks sy))
             (format out "~-14A ~-8A ~A~%" (sy-lock-device l) (sy-lock-state l) (sy-lock-owner l))))
          (t
           (dolist (h (sy-store-hosts sy))
             (format out "~-18A ~-7A CPU:~5A RAM:~10A~%"
                     (sy-host-hostname h)
                     (sy-host-freshness h)
                     (if (sy-host-cpu-pct h) (format nil "~,0F%" (sy-host-cpu-pct h)) "-")
                     (if (sy-host-mem-tot-gb h)
                         (format nil "~,1F/~,0FG" (or (sy-host-mem-used-gb h) 0.0) (sy-host-mem-tot-gb h))
                         "-")))))))))

(defun brightness (pct)
  (let ((res (set-hardware-brightness pct)))
    (when *app*
      (setf (app-hw *app*) (read-hw-snapshot)
            (app-dirty *app*) t))
    (or res :not-writable)))

(defun next-power-profile (cur)
  (case cur
    (:cool :balanced)
    (:balanced :turbo)
    (t :cool)))

(defun power-profile (&optional mode)
  "Query or set Eee PC power profile (:COOL, :BALANCED, or :TURBO)."
  (if (null mode)
      (when *app* (hw-snapshot-power-profile (app-hw *app*)))
      (let ((res (set-hardware-power-profile mode)))
        (when *app*
          (setf (app-hw *app*) (read-hw-snapshot)
                (app-last-echo *app*)
                (if res
                    (format nil "(power-profile ~S)" res)
                    "; power-tune unavailable on this host")
                (app-dirty *app*) t)
          (when res (trigger-action-flash *app*)))
        res)))

(defun set-terminal-mouse-mode (enabled)
  "Enable or disable SGR-1006 click+wheel mouse reporting on stdout (zero motion tracking)."
  (fd-write-string 1
                   (if enabled
                       (format nil "~C[?1000h~C[?1006h" #\Escape #\Escape)
                       (format nil "~C[?1006l~C[?1000l" #\Escape #\Escape))))

(defun pointer-speed (&optional val)
  "Query or set live touchpad/mouse sensitivity multiplier (0.30 .. 3.00) in pointer.conf."
  (multiple-value-bind (cur-spd cur-tap) (read-pointer-config)
    (if (null val)
        cur-spd
        (multiple-value-bind (new-spd new-tap) (write-pointer-config val cur-tap)
          (when (and *app* new-spd)
            (setf (hw-snapshot-pointer-speed (app-hw *app*)) new-spd
                  (hw-snapshot-pointer-tap (app-hw *app*)) new-tap
                  (app-last-echo *app*) (format nil "(pointer-speed ~,2F)" new-spd)
                  (app-dirty *app*) t)
            (trigger-action-flash *app*))
          new-spd))))

(defun pointer-tap (&optional (enabled :toggle))
  "Query, toggle, or set live touchpad tap-to-click in pointer.conf."
  (multiple-value-bind (cur-spd cur-tap) (read-pointer-config)
    (let ((target (if (eq enabled :toggle) (not cur-tap) (not (null enabled)))))
      (multiple-value-bind (new-spd new-tap) (write-pointer-config cur-spd target)
        (when (and *app* new-spd)
          (setf (hw-snapshot-pointer-speed (app-hw *app*)) new-spd
                (hw-snapshot-pointer-tap (app-hw *app*)) new-tap
                (app-last-echo *app*) (format nil "(pointer-tap ~A)" (if new-tap "on" "off"))
                (app-dirty *app*) t)
          (trigger-action-flash *app*))
        new-tap))))

(defun next-transition-style (cur)
  (let* ((order '(:wipe :decode :curtain :sweep :off))
         (pos (or (position cur order) 0)))
    (nth (mod (1+ pos) (length order)) order)))

(defun set-transition (style)
  "Set room transition effect (:WIPE, :DECODE, :CURTAIN, :SWEEP, or :OFF)."
  (when (and *app* (member style '(:wipe :decode :curtain :sweep :off)))
    (setf (app-transition-style *app*) style
          (app-last-echo *app*) (format nil "(set-transition ~S)" style)
          (app-dirty *app*) t)
    (trigger-action-flash *app*))
  style)

(defun mouse-mode (&optional (enabled :toggle))
  "Enable, disable, or toggle SGR-1006 clickable/scrollable mouse mode (Shift+drag always selects natively)."
  (when *app*
    (let ((next (if (eq enabled :toggle) (not (app-mouse-enabled *app*)) (not (null enabled)))))
      (setf (app-mouse-enabled *app*) next
            (app-last-echo *app*) (format nil "(mouse-mode ~A)" (if next "on" "off"))
            (app-dirty *app*) t)
      (when (app-tty-active *app*)
        (set-terminal-mouse-mode next))
      (trigger-action-flash *app*)
      next)))

(defun add-hitbox! (app y x0 x1 action)
  "Register a clickable horizontal span [X0, X1) on row Y for the current rendered frame."
  (push (list y x0 x1 action) (app-ui-hitboxes app)))

(defun find-hitbox (app x y)
  "Find the topmost clickable hitbox covering cell (X, Y)."
  (dolist (hb (app-ui-hitboxes app) nil)
    (when (and (= y (first hb))
               (>= x (second hb))
               (< x (third hb)))
      (return (fourth hb)))))

(defun tty-shell ()
  "Suspend cadrlet alt-screen temporarily and launch interactive glish/bash on the real TTY."
  (when *app*
    (setf (app-want-tty-shell *app*) t
          (app-dirty *app*) t))
  :tty-shell)

(defstruct prompt-draft
  (selected nil)
  (custom-text "")
  (use-custom nil))

(defstruct prompt-modal
  question
  (step 0)
  (cursor 0)
  (scroll 0)
  (editing-custom nil)
  (drafts #()))

(defun answer (option-index &optional question)
  "Queue a single-select answer for the selected session's current question."
  (when *app*
    (let* ((st (app-store *app*))
           (agent (current-agent *app*))
           (q (and agent (agent-question st agent))))
      (cond
        ((not (and q (or (null question) (eq q question))
                   (<= 0 option-index) (< option-index (length (question-options q)))))
         :no-matching-question)
        ((handler-case (send-question-answer st q option-index)
           (error (err)
             (setf (app-last-echo *app*) (format nil "Answer failed: ~A" err))
             nil))
         (remhash (question-key q) (app-prompt-drafts *app*))
         (when (and (app-prompt-modal *app*)
                    (equal (question-key (prompt-modal-question (app-prompt-modal *app*)))
                           (question-key q)))
           (setf (app-prompt-modal *app*) nil))
         (setf (app-dirty *app*) t)
         (list :queued (question-prompt-id q) option-index))
        (t (setf (app-dirty *app*) t) :not-sent)))))

(defun open-prompt (&optional question)
  "Open the interactive Prompt V2 modal for QUESTION, current agent's prompt, or first pending prompt."
  (when *app*
    (open-prompt-modal *app* question)))

(defun cancel-prompt (&optional question)
  "Cancel QUESTION (or the selected agent's pending prompt) cleanly."
  (when *app*
    (let* ((st (app-store *app*))
           (a (current-agent *app*))
           (q (or question
                  (and (app-prompt-modal *app*) (prompt-modal-question (app-prompt-modal *app*)))
                  (and a (agent-question st a))
                  (first (store-questions st)))))
      (cond
        ((null q) :no-matching-question)
        ((handler-case (send-question-answer st q nil :cancel t)
           (error (err)
             (setf (app-last-echo *app*) (format nil "Cancel failed: ~A" err))
             nil))
         (remhash (question-key q) (app-prompt-drafts *app*))
         (when (and (app-prompt-modal *app*)
                    (equal (question-key (prompt-modal-question (app-prompt-modal *app*)))
                           (question-key q)))
           (setf (app-prompt-modal *app*) nil))
         (setf (app-dirty *app*) t)
         (list :queued (question-prompt-id q) :cancel))
        (t (setf (app-dirty *app*) t) :not-sent)))))

(defun attach (&optional agent)
  (when *app*
    (let ((a (or agent (current-agent *app*))))
      (when a
        (select-agent *app* a)
        (switch-room *app* :terminal)
        a))))

(defun reconnect ()
  (when *app*
    (attempt-connect *app*)))

(defun create-space (name &key host cwd (template "shell"))
  "Create a new side2 Space on HOST (or current host) via space.create."
  (when *app*
    (let* ((st (app-store *app*))
           (h (or host (and (current-agent *app*) (agent-host (current-agent *app*)))
                  (and (store-hosts st) (host-id (first (store-hosts st))))
                  (store-server-host st))))
      (send-space-create st h name :cwd cwd :template template)
      (setf (app-last-echo *app*) (format nil "(create-space ~S :host ~S)" name h)
            (app-dirty *app*) t)
      (list :space.create h name template))))

(defun create-tab (space-id &key (template "shell") host cwd title)
  "Create a new side2 Tab/Shell/Agent inside SPACE-ID via tab.create."
  (when *app*
    (let* ((st (app-store *app*))
           (h (or host (and (current-agent *app*) (agent-host (current-agent *app*)))
                  (store-server-host st))))
      (send-tab-create st space-id template :host h :cwd cwd :title title)
      (setf (app-last-echo *app*) (format nil "(create-tab ~D ~S)" space-id template)
            (app-dirty *app*) t)
      (list :tab.create h space-id template))))

(defun add-shell (tab-id &key name cwd command cols rows host)
  "Add a new shell inside existing TAB-ID via tab.add_shell."
  (when *app*
    (let* ((st (app-store *app*))
           (a (current-agent *app*))
           (tid (or tab-id (and a (agent-tab-id a))))
           (h (or host (and a (agent-host a)) (store-server-host st))))
      (when (integerp tid)
        (send-tab-add-shell st tid :host h :name name :cwd cwd :command command :cols cols :rows rows)
        (setf (app-last-echo *app*) (format nil "(add-shell #~D~@[ ~S~])" tid name)
              (app-dirty *app*) t)
        (list :tab.add_shell h tid name)))))

(defun select-shell (tab-id &key session-id index host)
  "Switch active shell inside TAB-ID via tab.select_shell."
  (when *app*
    (let* ((st (app-store *app*))
           (a (current-agent *app*))
           (tid (or tab-id (and a (agent-tab-id a))))
           (h (or host (and a (agent-host a)) (store-server-host st))))
      (when (integerp tid)
        (send-tab-select-shell st tid :host h :session-id session-id :index index)
        (when (integerp session-id)
          (let ((target (find-agent st h session-id)))
            (when target
              (select-agent *app* target)
              (when (eq (app-room *app*) :terminal)
                (let ((g (app-grid *app*)))
                  (send-terminal-attach st target (cell-grid-cols g) (max 10 (- (cell-grid-rows g) 3))))))))
        (setf (app-last-echo *app*) (format nil "(select-shell #~D~@[ :sid ~D~]~@[ :idx ~D~])" tid session-id index)
              (app-dirty *app*) t)
        (list :tab.select_shell h tid session-id index)))))

(defun close-terminal (&optional agent)
  "Close AGENT (or *current*) via terminal.close."
  (when *app*
    (let ((a (or agent (current-agent *app*))))
      (when a
        (send-terminal-close (app-store *app*) a)
        (setf (app-last-echo *app*) (format nil "(close-terminal #~D)" (agent-session-id a))
              (app-dirty *app*) t)
        a))))

(defun close-tab (tab-id &optional host)
  "Close TAB-ID via tab.close."
  (when *app*
    (let ((h (or host (and (current-agent *app*) (agent-host (current-agent *app*)))
                 (store-server-host (app-store *app*)))))
      (send-tab-close (app-store *app*) h tab-id)
      (setf (app-last-echo *app*) (format nil "(close-tab #~D)" tab-id)
            (app-dirty *app*) t)
      (list :tab.close h tab-id))))

(defun delete-space (space-id &optional host)
  "Delete SPACE-ID via space.delete."
  (when *app*
    (let ((h (or host (and (current-agent *app*) (agent-host (current-agent *app*)))
                 (store-server-host (app-store *app*)))))
      (send-space-delete (app-store *app*) h space-id)
      (setf (app-last-echo *app*) (format nil "(delete-space #~D)" space-id)
            (app-dirty *app*) t)
      (list :space.delete h space-id))))

(defun clear-bell (&optional agent)
  "Clear latched attention/unread bell flags on AGENT (or *current*) via terminal.clear_flags."
  (when *app*
    (let ((a (or agent (current-agent *app*))))
      (when a
        (send-terminal-clear-flags (app-store *app*) a)
        (setf (app-last-echo *app*) (format nil "(clear-bell #~D)" (agent-session-id a))
              (app-dirty *app*) t)
        a))))

(defun rename-terminal (name &optional agent)
  "Rename AGENT (or currently selected agent) via side2.phone.v1 terminal.rename.
Pass \"\", NIL, or :clear to clear the custom pane name."
  (when *app*
    (let* ((st (app-store *app*))
           (a (cond
                ((typep agent 'side2-agent) agent)
                ((integerp agent) (find-agent st nil agent))
                (t (current-agent *app*))))
           (clean (cond
                    ((or (null name) (eq name :clear)) "")
                    ((stringp name) (string-trim '(#\Space #\Tab #\Return #\Newline) name))
                    (t (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string name))))))
      (if (null a)
          :no-agent
          (progn
            (side2-rename-terminal st a clean)
            (setf (app-last-echo *app*)
                  (if (> (length clean) 0)
                      (format nil "(rename-terminal ~S #~D)" clean (agent-session-id a))
                      (format nil "(rename-terminal :clear #~D)" (agent-session-id a)))
                  (app-dirty *app*) t)
            (if (> (length clean) 0)
                (list :renamed (agent-session-id a) clean)
                (list :cleared (agent-session-id a))))))))

(defun rename-tab (tab-id new-title &key host)
  "Rename side2 Tab TAB-ID to NEW-TITLE via tab.rename."
  (when *app*
    (let* ((st (app-store *app*))
           (h (or host (and (current-agent *app*) (agent-host (current-agent *app*))) (store-server-host st))))
      (side2-rename-tab st h tab-id new-title)
      (setf (app-last-echo *app*) (format nil "(rename-tab #~D ~S)" tab-id new-title)
            (app-dirty *app*) t)
      (list :tab.rename h tab-id new-title))))

(defun rename-space (space-id new-name &key host)
  "Rename side2 Space SPACE-ID to NEW-NAME via space.rename."
  (when *app*
    (let* ((st (app-store *app*))
           (h (or host (and (current-agent *app*) (agent-host (current-agent *app*))) (store-server-host st))))
      (side2-rename-space st h space-id new-name)
      (setf (app-last-echo *app*) (format nil "(rename-space #~D ~S)" space-id new-name)
            (app-dirty *app*) t)
      (list :space.rename h space-id new-name))))

(defun format-table (items &optional (cols '(:id :host :space :state)))
  (let ((rows (loop for a in items
                    collect (loop for c in cols
                                  collect (case c
                                            (:id (format nil "#~D" (agent-session-id a)))
                                            (:host (agent-host a))
                                            (:space (if (> (length (agent-space-name a)) 0)
                                                        (agent-space-name a)
                                                        (agent-title a)))
                                            ((:title :name) (agent-title a))
                                            (:harness (agent-harness a))
                                            (:state (string-upcase (agent-state a)))
                                            (t ""))))))
    (let ((widths (loop for c in cols for i from 0
                        collect (max (length (symbol-name c))
                                     (loop for r in rows maximize (length (nth i r)) into m finally (return (or m 0)))))))
      (with-output-to-string (out)
        (flet ((sep (l m r)
                 (write-char l out)
                 (loop for w in widths for i from 0 do
                   (when (> i 0) (write-char m out))
                   (write-string (make-string (+ w 2) :initial-element #\─) out))
                 (write-char r out) (terpri out)))
          (sep #\┌ #\┬ #\┐)
          (write-char #\│ out)
          (loop for c in cols for w in widths do
            (format out " ~vA │" w (symbol-name c)))
          (terpri out)
          (sep #\├ #\┼ #\┤)
          (dolist (r rows)
            (write-char #\│ out)
            (loop for cell in r for w in widths do
              (format out " ~vA │" w cell))
            (terpri out))
          (sep #\└ #\┴ #\┘))))))

;;; ============================================================================
;;; Notebook Persistence
;;; ============================================================================

(defun default-note-path ()
  (let ((home (or (sb-ext:posix-getenv "HOME") "/tmp")))
    (merge-pathnames "notes/cadrlet.md" (pathname (concatenate 'string home "/")))))

(defun load-notebook (app)
  (when (protect-note app (lambda () (load-notebook app)))
    (return-from load-notebook nil))
  (let* ((path (or (app-note-path app) (default-note-path)))
         ;; Read first so a failed load cannot change buffer identity or undo.
         (lines (handler-case
                    (if (probe-file path)
                        (with-open-file (in path :external-format :utf-8)
                          (or (loop for ln = (read-line in nil nil) while ln collect ln)
                              (list "")))
                        (list "# cadrlet field notes" "" ""))
                  (error (err)
                    (setf (app-note-status app) (princ-to-string err))
                    (return-from load-notebook nil)))))
    (setf (app-note-path app) path
          (app-note-source app) :local
          (app-note-id app) nil
          (app-note-rev app) nil
          (app-note-title app) "cadrlet.md (local)"
          (app-note-vim-mode app) :normal
          (app-note-pending-key app) nil
          (app-note-ex-buf app) ""
          (app-note-undo-stack app) nil
          (app-note-status app) "local")
    (setf (app-note-lines app) lines
          (app-note-row app) (min (1- (length lines)) (app-note-row app))
          (app-note-col app) 0
          (app-note-dirty app) nil)
    t))

(defun save-notebook (app &optional after)
  (handler-case
      (if (and (app-tty-active app) (eq (app-note-source app) :switchyard) (app-note-id app))
          (%submit-note-write app nil (join-lines-lf (app-note-lines app)) after)
          (prog1 (write-notebook app)
            (when (and after (not (app-note-dirty app))) (funcall after))))
    (error (err)
      (setf (app-note-status app) (format nil "Save failed: ~A" err)
            (app-dirty app) t)
      (list :error err))))

(defun write-notebook (app)
  (if (and (eq (app-note-source app) :switchyard) (app-note-id app))
      (let ((content (join-lines-lf (app-note-lines app))))
        (multiple-value-bind (note err)
            (sy-note-update-remote (app-sy app) (app-note-id app) content
                                   :expected-revision (app-note-rev app))
          (if err
              (progn
                (setf (app-note-status app) (format nil "SAVE ERR: ~A" err)
                      (app-last-echo app) (format nil "; save failed: ~A" err)
                      (app-dirty app) t)
                (list :error err))
              (progn
                (setf (app-note-rev app) (sy-note-revision note)
                      (app-note-title app) (sy-note-title note)
                      (app-note-dirty app) nil
                      (app-note-status app) (format nil "saved -> Switchyard rev:~A" (sy-note-revision note))
                      (app-last-echo app) (format nil "(sy-note-save ~S)" (sy-note-id note))
                      (app-dirty app) t)
                (trigger-action-flash app)
                note))))
      (let ((path (or (app-note-path app) (default-note-path))))
        (ensure-directories-exist path)
        (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
          (dolist (ln (app-note-lines app))
            (write-line ln out)))
        (setf (app-note-dirty app) nil
              (app-note-status app) "saved locally"
              (app-last-echo app) (format nil "(save-notebook ~S)" (namestring path))
              (app-dirty app) t)
        (trigger-action-flash app)
        path)))

(defun default-files-dir ()
  (let ((home (sb-ext:posix-getenv "HOME")))
    (string-right-trim "/" (or (and home (plusp (length home)) home)
                               (namestring *default-pathname-defaults*)
                               "/tmp"))))

(defun parent-directory-path (dir)
  (let* ((trimmed (string-right-trim "/" (or dir "/")))
         (slash (position #\/ trimmed :from-end t)))
    (cond
      ((or (null slash) (zerop slash)) "/")
      (t (subseq trimmed 0 slash)))))

(defun %entry-basename (path-str)
  (let* ((trimmed (string-right-trim "/" path-str))
         (slash (position #\/ trimmed :from-end t)))
    (if slash (subseq trimmed (1+ slash)) trimmed)))

(defun refresh-local-files! (app &optional dir)
  "Scan local directory DIR (defaulting to current app-files-dir or $HOME) for F5 FILES browser."
  (let* ((target (string-right-trim "/" (or dir (app-files-dir app) (default-files-dir))))
         (norm (if (zerop (length target)) "/" target))
         (show-hidden (app-files-show-hidden app))
         (dirs nil)
         (files nil))
    (ignore-errors
      (let* ((dir-pn (sb-ext:parse-native-namestring
                      (if (string= norm "/") "/" (concatenate 'string norm "/"))
                      nil *default-pathname-defaults* :as-directory t))
             (pat (make-pathname :name :wild :type :wild :defaults dir-pn))
             (raw (directory pat :resolve-symlinks nil)))
        (dolist (p raw)
          (let* ((ns (sb-ext:native-namestring p))
                 (dir-p (and (plusp (length ns)) (char= (char ns (1- (length ns))) #\/)))
                 (full (string-right-trim "/" ns))
                 (name (%entry-basename full)))
            (when (and (plusp (length name))
                       (or show-hidden (char/= (char name 0) #\.)))
              (let ((item (list :name name :path full :dir-p dir-p)))
                (if dir-p (push item dirs) (push item files))))))))
    (setf dirs (sort dirs #'string-lessp :key (lambda (e) (getf e :name)))
          files (sort files #'string-lessp :key (lambda (e) (getf e :name))))
    (let ((entries (append (unless (string= norm "/")
                             (list (list :name ".." :path (parent-directory-path norm) :dir-p t)))
                           dirs
                           files)))
      (setf (app-files-dir app) norm
            (app-files-entries app) entries
            (app-files-idx app) (if entries (max 0 (min (1- (length entries)) (app-files-idx app))) 0)
            (app-dirty app) t)
      entries)))

(defun open-local-file-into-app (app path)
  "Open local file PATH into the F5 Vim modal editor (creating an empty buffer if PATH does not exist yet)."
  (let* ((full (if (and (stringp path) (plusp (length path)) (char= (char path 0) #\/))
                   path
                   (let ((base (or (app-files-dir app) (default-files-dir))))
                     (if (string= base "/")
                         (concatenate 'string "/" (or path ""))
                         (concatenate 'string (string-right-trim "/" base) "/" (or path ""))))))
         (pn (pathname full))
         (name (%entry-basename full))
         (existed (probe-file pn))
         (lines (handler-case
                    (if existed
                        (with-open-file (in pn :external-format :utf-8)
                          (or (loop for ln = (read-line in nil nil) while ln collect ln)
                              (list "")))
                        (list ""))
                  (error (err)
                    (setf (app-note-status app) (format nil "Open failed: ~A" err)
                          (app-last-echo app) (format nil "; open failed: ~A" err)
                          (app-dirty app) t)
                    (return-from open-local-file-into-app nil)))))
    (setf (app-note-path app) pn
          (app-note-source app) :local
          (app-note-id app) nil
          (app-note-rev app) nil
          (app-note-title app) name
          (app-note-lines app) lines
          (app-note-row app) 0
          (app-note-col app) 0
          (app-note-dirty app) nil
          (app-note-focus app) :editor
          (app-note-vim-mode app) :normal
          (app-note-pending-key app) nil
          (app-note-ex-buf app) ""
          (app-note-undo-stack app) nil
          (app-note-status app) (if existed "local file" "new local file")
          (app-last-echo app) (format nil "(open-local-file ~S)" full)
          (app-dirty app) t)
    t))

(defun field-volume-set (app pct)
  (let ((applied (set-hardware-volume pct)))
    (when applied
      (setf (hw-snapshot-audio-pct (app-hw app)) applied
            (app-last-echo app) (format nil "(volume ~D%)" applied)
            (app-dirty app) t)
      (trigger-action-flash app))
    applied))

(defun field-mute-toggle (app)
  (when (toggle-hardware-mute)
    (setf (hw-snapshot-audio-muted (app-hw app)) (not (hw-snapshot-audio-muted (app-hw app)))
          (app-last-echo app) (format nil "(mute ~A)" (if (hw-snapshot-audio-muted (app-hw app)) "on" "off"))
          (app-dirty app) t)
    (trigger-action-flash app)
    t))

(defun field-showing-lilac-p (app)
  (case (app-field-right-mode app)
    (:lilac t)
    (:serial nil)
    (otherwise (or (hw-snapshot-lilac-os-p (app-hw app))
                   (lilac-snapshot-available-p (app-lilac app))))))

;;; ============================================================================
;;; Room Switching, Connection & Helpers
;;; ============================================================================

(defstruct connection-attempt
  target candidate deadline cancel-writer
  (lock (sb-thread:make-mutex :name "SIDE2 connection handoff"))
  cancelled done failure)

(defun %dial-worker (job reader)
  ;; Only the UI thread may change the store. The worker owns the new
  ;; socket until it publishes a completed result under the handoff lock.
  (let ((ws (connection-attempt-candidate job)) (failure nil))
    (unwind-protect
         (handler-case
             (ws-connect ws :timeout-ms (max 1 (- (connection-attempt-deadline job) (monotonic-ms)))
                            :cancel-fd reader)
           (side2-error (c) (setf failure c))
           (error () (setf failure (make-condition 'side2-disconnected
                                                    :reason "Connection setup failed"))))
      (%cadrlet-close-fd reader)
      (let ((discard
              (sb-thread:with-mutex ((connection-attempt-lock job))
                (setf (connection-attempt-failure job) failure
                      (connection-attempt-done job) t)
                (connection-attempt-cancelled job))))
        (when discard (ws-close ws))))))

(defun %close-cancel-pipe (job)
  (let ((fd (shiftf (connection-attempt-cancel-writer job) nil)))
    (when fd (%cadrlet-close-fd fd))))

(defun cancel-connect (app)
  (let ((job (shiftf (app-connect-attempt app) nil)))
    (when job
      (%close-cancel-pipe job)
      (when (sb-thread:with-mutex ((connection-attempt-lock job))
              (setf (connection-attempt-cancelled job) t)
              (connection-attempt-done job))
        (ws-close (connection-attempt-candidate job))))
    (setf (app-next-reconnect-ms app) 0 (app-dirty app) t)
    :cancelled))

(defun %connection-failed (app condition)
  (let* ((st (app-store app)) (now (monotonic-ms))
         (backoff (cl-side2:client-backoff (store-client st))))
    (store-handle-disconnect st :reason (princ-to-string condition) :now-ms now)
    (setf (app-restart-cond app) condition
          (app-next-reconnect-ms app) (if (app-offline-p app) 0
                                          (+ now (cl-side2:backoff-next-delay-ms backoff)))
          (app-last-echo app) (princ-to-string condition)
          (app-dirty app) t)
    :error))

(defun poll-connect (app)
  (let* ((job (app-connect-attempt app)) (store (app-store app)))
    (cond
      ((null job) nil)
      ((or (app-offline-p app)
           (not (eq (store-ws store) (connection-attempt-target job))))
       (cancel-connect app))
      ((>= (monotonic-ms) (connection-attempt-deadline job))
       (cancel-connect app)
       (%connection-failed app (make-condition 'side2-disconnected :reason "Connection timed out")))
      ((sb-thread:with-mutex ((connection-attempt-lock job)) (connection-attempt-done job))
       (%close-cancel-pipe job)
       (setf (app-connect-attempt app) nil)
       (let ((ws (connection-attempt-candidate job)))
         (when (connection-attempt-failure job)
           (ws-close ws)
           (return-from poll-connect (%connection-failed app (connection-attempt-failure job))))
         (setf (store-ws store) ws)
         (store-note-connected store (monotonic-ms))
         (setf (app-restart-cond app) nil (app-next-reconnect-ms app) 0
               (app-last-echo app) (format nil "(connected ~A ~A)"
                                           (ws-client-url-summary ws)
                                           (or (ws-client-negotiated-protocol ws)
                                               (protocol-subprotocol-string (ws-client-protocol ws))))
               (app-dirty app) t)
         :connected))
      (t :connecting))))

(defun attempt-connect (app)
  "Start one cancellable connection attempt without blocking input or painting."
  (let* ((store (app-store app)) (ws (store-ws store)))
    (unless ws (return-from attempt-connect :demo))
    (when (app-connect-attempt app) (return-from attempt-connect :connecting))
    (setf (app-offline-p app) nil)
    ;; A libc resolver may still be returning after cancellation. Bound
    ;; workers to one, even if reconnect is pressed repeatedly.
    (when (and (app-connect-worker app) (sb-thread:thread-alive-p (app-connect-worker app)))
      (setf (app-next-reconnect-ms app) (+ (monotonic-ms) 200))
      (return-from attempt-connect :connecting))
    (when (ws-client-connected ws)
      (ws-close ws)
      (store-handle-disconnect store :reason "Reconnecting" :now-ms (monotonic-ms)))
    (setf (app-next-reconnect-ms app) 0
          (app-reattach-on-welcome app) (eq (app-room app) :terminal)
          (app-dirty app) t (app-last-echo app) "Connecting to SIDE2")
    (handler-case
        (multiple-value-bind (status reader writer) (%cadrlet-cancel-pipe)
          (unless (zerop status) (error "Could not create cancellation pipe"))
          (let ((started nil))
            (unwind-protect
                 (let ((job (make-connection-attempt :target ws :candidate (copy-ws-client ws)
                                                      :deadline (+ (monotonic-ms) 4000)
                                                      :cancel-writer writer)))
                   (setf (app-connect-worker app)
                         (sb-thread:make-thread (lambda () (%dial-worker job reader))
                                                :name "Cadrlet SIDE2 connection")
                         started t
                         (app-connect-attempt app) job)
                   :connecting)
              (unless started
                (%cadrlet-close-fd reader)
                (%cadrlet-close-fd writer)))))
      (error () (%connection-failed app (make-condition 'side2-disconnected
                                                        :reason "Could not start connection worker"))))))

(defun record-hw-sample! (app)
  (let ((hw (app-hw app)))
    (when (hw-snapshot-bat-watts hw)
      (setf (app-hw-watts-hist app) (push-ring (app-hw-watts-hist app) (hw-snapshot-bat-watts hw) 24)))
    (let ((ld (ignore-errors (read-from-string (hw-snapshot-load-1m hw)))))
      (when (numberp ld)
        (setf (app-hw-load-hist app) (push-ring (app-hw-load-hist app) (float ld) 24))))
    (when (hw-snapshot-wifi-dbm hw)
      (setf (app-hw-wifi-hist app) (push-ring (app-hw-wifi-hist app) (hw-snapshot-wifi-dbm hw) 24)))))

(defun record-sy-samples! (app)
  (let ((ht (app-sy-cpu-hist app)))
    (dolist (h (sy-store-hosts (app-sy app)))
      (when (numberp (sy-host-cpu-pct h))
        (setf (gethash (sy-host-id h) ht)
              (push-ring (gethash (sy-host-id h) ht) (sy-host-cpu-pct h) 24))))))

(defun %refresh-view (app kind)
  (let* ((sy (app-sy app))
         ;; Existing parsers update their store. Keep them off the live model.
         (snapshot (%snapshot-sy sy)))
    (%request-view-read
     app
     (lambda ()
       (ecase kind
         (:notes (sy-notes-refresh-store snapshot))
         (:quota (sy-quota-refresh-store snapshot))
         (:fleet (values (sy-refresh-store snapshot) (sy-store-last-error snapshot)))))
     (lambda (result error)
       (when (and (not error) (member kind '(:notes :fleet)))
         (setf (sy-store-notes-dir sy) (sy-store-notes-dir snapshot)))
       (case kind
         (:notes
          (unless error (setf (sy-store-notes sy) result))
          (setf (app-note-status app) (if error "Could not load notes" "Switchyard notes synced")))
         (:quota
          (setf (app-last-echo app) (if error "Quota refresh failed"
                                       (format nil "Quota updated for ~D providers" (length result)))))
         (:fleet
          (setf (sy-store-last-error sy) error)
          (unless error
            (setf (sy-store-hosts sy) (sy-store-hosts snapshot)
                  (sy-store-workloads sy) (sy-store-workloads snapshot)
                  (sy-store-locks sy) (sy-store-locks snapshot)
                  (sy-store-notes sy) (sy-store-notes snapshot)
                  (sy-store-last-sync sy) (sy-store-last-sync snapshot))
            (record-sy-samples! app))))
       (when (member kind '(:quota :fleet))
         (setf (sy-store-quota-error sy) (or error (sy-store-quota-error snapshot)))
         (unless error
           (setf (sy-store-quotas sy) (sy-store-quotas snapshot)
                 (sy-store-quota-lowest-pct sy) (sy-store-quota-lowest-pct snapshot)
                 (sy-store-quota-sync sy) (sy-store-quota-sync snapshot))))))))

(defun sync-transcript-view (app &optional refresh)
  "Track the foreground session across room changes, selection and reconnect."
  (let* ((st (app-store app))
         (key (store-transcript-key st)))
    (when (and (cl-side2:client-connected-p (store-client st))
               (not (store-awaiting-welcome st)))
      (let ((a (when (eq (app-room app) :transcript) (current-agent app))))
        (cond ((null a) (when key (release-transcript st)))
              ((or refresh (not (equal (agent-key a) key)))
               (unless refresh
                 (setf (app-tx-follow app) t (app-tx-anchor app) nil))
               (if (and (eq (store-protocol st) :v1) (agent-tx-path a))
                   (send-transcript-tail st a)
                   (send-transcript-find st a))))))))

(defun switch-room (app target &key remember-return)
  (let* ((changed (not (eq (app-room app) target)))
         (style (app-transition-style app))
         (want-fs-fx (and changed (app-tty-active app)
                          (member style '(:wipe :decode :curtain))))
         (old-snap (when want-fs-fx (snapshot-grid-cells (app-grid app)))))
    (when changed
      (incf (app-view-revision app))
      (setf (app-queued-read app) nil
            (app-ui-hitboxes app) nil (app-quote-next-key app) nil (app-input-notice app) nil)
      (when (eq (app-room app) :transcript)
        (release-transcript (app-store app))
        (setf (app-tx-anchor app) nil))
      (when (eq (app-room app) :terminal)
        (let* ((store (app-store app)) (key (store-attached-key store)))
          (when key
            (setf (store-attached-key store) nil)
            (%request store nil #'cl-side2:detach-terminal (cdr key)
                      :peer-id (when (store-is-fleet store) (car key)))))))
    (when (and remember-return changed)
      (setf (app-prev-room app) (app-room app)))
    (when (eq target (app-prev-room app))
      (setf (app-prev-room app) nil))
    (setf (app-room app) target
          (app-jump-mode app) nil
          (app-f12-open app) nil
          (app-screensaver-on app) nil
          (app-dirty app) t)
    (unless (eq target :terminal)
      (setf (app-reattach-on-welcome app) nil))
    (when (and changed (app-tty-active app) (eq style :sweep))
      (play-room-sweep (app-grid app) (app-theme app) (symbol-name target)))
    (let* ((st (app-store app))
           (a (current-agent app))
           (g (app-grid app)))
      (case target
        (:terminal
         (when a
           (setf (app-pan-x app) 0
                 (app-pan-y app) 0)
           (send-terminal-attach st a (cell-grid-cols g) (max 10 (- (cell-grid-rows g) 3)))))
        (:transcript
         (setf (app-tx-follow app) t)
         (when a
           (when (agent-unread a)
             (send-terminal-clear-flags st a))
           (sync-transcript-view app)))
        (:notebook
         (setf (app-note-vim-mode app) :normal
               (app-note-pending-key app) nil
               (app-note-ex-buf app) "")
         (let ((sy (app-sy app)))
           (when (and (sy-configured-p sy) (null (sy-store-notes sy)))
             (%refresh-view app :notes))))
        (:field
         (setf (app-hw app) (read-hw-snapshot))
         (record-hw-sample! app)
         (let ((sy (app-sy app)))
           (when (and (sy-configured-p sy) (null (sy-store-quota-sync sy)))
             (%refresh-view app :quota))))
        (:yard
         (let ((sy (app-sy app)))
           (when (and (sy-configured-p sy) (null (sy-store-last-sync sy)))
             (%refresh-view app :fleet))))))
    (when (and want-fs-fx old-snap)
      (render-app-to-grid app)
      (let ((new-snap (snapshot-grid-cells (app-grid app))))
        (play-fullscreen-transition (app-grid app) (app-theme app) style old-snap new-snap (symbol-name target))
        (setf (app-dirty app) nil)))))

(defun jump-next-blocked (app)
  (sync-globals app)
  (let ((bl (or (blocked-agents) (attention-agents))))
    (if (null bl)
        (setf (app-last-echo app) "; all agents clear"
              (app-dirty app) t)
        (let* ((cur (current-agent app))
               (pos (position cur bl))
               (next (nth (if pos (mod (1+ pos) (length bl)) 0) bl)))
          (select-agent app next)
          (setf (app-last-echo app) (format nil "(focus-agent #~D)" (agent-session-id next)))
          (switch-room app :desk :remember-return (not (eq (app-room app) :desk)))))))

(defun jump-next-unread (app)
  "Jump to the next done-unread agent in F1 Desk (saving return room for Alt+;)."
  (sync-globals app)
  (let ((unr (unread-agents)))
    (if (null unr)
        (setf (app-last-echo app) "; no unread agents"
              (app-dirty app) t)
        (let* ((cur (current-agent app))
               (pos (position cur unr))
               (next (nth (if pos (mod (1+ pos) (length unr)) 0) unr)))
          (select-agent app next)
          (setf (app-last-echo app) (format nil "(unread-agent #~D)" (agent-session-id next)))
          (switch-room app :desk :remember-return (not (eq (app-room app) :desk)))))))

(defun return-from-interrupt (app)
  (when (app-prev-room app)
    (let ((target (app-prev-room app)))
      (setf (app-prev-room app) nil
            (app-last-echo app) (format nil "(return-to ~S)" target))
      (switch-room app target))))

(defun wrap-text (text width)
  "Simple word-wrap of TEXT to WIDTH columns."
  (let ((w (max 12 width))
        (result nil))
    (with-input-from-string (in (or text ""))
      (loop for para = (read-line in nil nil) while para do
        (if (zerop (length para))
            (push "" result)
            (let ((pos 0) (plen (length para)))
              (loop while (< pos plen) do
                (let ((end (min plen (+ pos w))))
                  (when (< end plen)
                    (let ((sp (position #\Space para :start pos :end end :from-end t)))
                      (when (and sp (> sp pos)) (setf end sp))))
                  (push (string-right-trim '(#\Space) (subseq para pos end)) result)
                  (setf pos (if (and (< end plen) (char= (char para end) #\Space))
                                (1+ end) end))))))))
    (or (nreverse result) (list ""))))

(defun ascii-bar (pct width)
  (let* ((p (max 0 (min 100 (or pct 0))))
         (fill (round (* width (/ p 100.0)))))
    (concatenate 'string
                 (make-string fill :initial-element #\█)
                 (make-string (max 0 (- width fill)) :initial-element #\░))))

(defun current-hhmm ()
  (multiple-value-bind (sec min hr) (get-decoded-time)
    (declare (ignore sec))
    (format nil "~2,'0D:~2,'0D" hr min)))

;;; ============================================================================
;;; Rendering: Chrome (Row 0 Whisper Bar & Last Row Interactor / Restart Strip)
;;; ============================================================================

(defparameter *room-tabs*
  '((:desk       "F1"  "DESK")
    (:terminal   "F2"  "TERM")
    (:transcript "F3"  "LOG")
    (:listener   "F4"  "GLISH")
    (:notebook   "F5"  "NOTE")
    (:field      "F6"  "HW")
    (:docs       "F7"  "DOCS")
    (:yard       "F10" "YARD")))

(defun render-top-bar (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (th (app-theme app))
         (bar-bg (theme-color th :bar))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (cyan (theme-color th :cyan))
         (green (theme-color th :green))
         (hw (app-hw app)))
    (grid-fill g 0 0 cols bar-bg fg)
    (let ((x 1))
      (dolist (tab *room-tabs*)
        (destructuring-bind (rid fkey label) tab
          (let ((active (eq rid (app-room app)))
                (w (+ (length fkey) (length label) 3)))
            (when (< (+ x w) (- cols 26))
              (if active
                  (progn
                    (grid-fill g 0 x w sel-bg fg-s)
                    (grid-put g 0 (1+ x) fkey cyan sel-bg +attr-bold+)
                    (grid-put g 0 (+ x 2 (length fkey)) label fg-s sel-bg +attr-bold+))
                  (progn
                    (grid-put g 0 (1+ x) fkey dim bar-bg)
                    (grid-put g 0 (+ x 2 (length fkey)) label dim bar-bg)))
              (add-hitbox! app 0 x (+ x w) (list :room rid))
              (incf x (1+ w))))))
      ;; Right side: optional TX/RX bus LED + Q:% pill + clock + battery + whisper pill (never overlaps tabs)
      (let* ((bat-str (if (hw-snapshot-bat-pct hw)
                          (format nil "BAT ~D%" (hw-snapshot-bat-pct hw))
                          (format nil "MEM ~DM" (hw-snapshot-mem-used-mb hw))))
             (qlow (sy-store-quota-lowest-pct (app-sy app)))
             (qstr (when (numberp qlow) (format nil "Q:~D%" (round qlow))))
             (sys-str (format nil "~A  ~A" bat-str (current-hhmm)))
             (sx (max 0 (- cols (length sys-str) 1))))
        (grid-put g 0 sx sys-str dim bar-bg)
        (when (and qstr (> (- sx (length qstr) 3) (+ x 2)))
          (let ((qx (- sx (length qstr) 2))
                (qcol (cond ((< qlow 20.0) (theme-color th :red))
                            ((< qlow 50.0) (theme-color th :amber))
                            (t dim))))
            (grid-put g 0 qx qstr qcol bar-bg (if (< qlow 50.0) +attr-bold+ 0))
            (setf sx qx)))
        ;; Live side2d WS TX/RX cyberdeck bus LED (▸ TX amber, ◂ RX green)
        (let ((ws (store-ws (app-store app))))
          (when (and ws (ws-client-connected ws) (> (- sx 4) (+ x 2)))
            (let* ((now-s (safe-now-ms))
                   (tx-on (< now-s (app-tx-flash-ms app)))
                   (rx-on (< now-s (app-rx-flash-ms app)))
                   (rule-c (theme-color th :rule))
                   (amber-c (theme-color th :amber))
                   (lx (- sx 4)))
              (grid-put g 0 lx "▸" (if tx-on amber-c rule-c) bar-bg (if tx-on +attr-bold+ 0) 1)
              (grid-put g 0 (1+ lx) "◂" (if rx-on green rule-c) bar-bg (if rx-on +attr-bold+ 0) 1)
              (setf sx lx))))
        (let ((st (app-store app))
              (q-n 0) (q-first nil)
              (bl-n 0) (bl-first nil)
              (att-n 0) (att-first nil)
              (unr-n 0) (unr-first nil))
          (declare (type fixnum q-n bl-n att-n unr-n))
          (dolist (a (store-agents st))
            (let ((has-q (not (null (agent-question st a))))
                  (is-blk (string= (agent-state a) "blocked")))
              (when has-q
                (unless q-first (setf q-first a))
                (incf q-n))
              (when (or has-q is-blk)
                (unless bl-first (setf bl-first a))
                (incf bl-n))
              (when (or has-q is-blk (agent-attention a))
                (unless att-first (setf att-first a))
                (incf att-n))
              (when (and (agent-alive a) (agent-done-unread-p st a))
                (unless unr-first (setf unr-first a))
                (incf unr-n))))
          (when (and (zerop q-n) (store-questions st))
            (setf q-n (length (store-questions st))))
          (multiple-value-bind (wstr wcol)
              (cond
                ((and (app-prev-room app) (member (app-room app) '(:desk :docs)))
                 (values (format nil "↩ ~A [Alt+;]" (symbol-name (app-prev-room app))) cyan))
                ((> q-n 0)
                 (values (if q-first
                             (format nil "▲ ~D ASK: ~A@~A [Alt+Q]"
                                     q-n (agent-harness q-first) (agent-host q-first))
                             (format nil "▲ ~D ASK [Alt+Q]" q-n))
                         (whisper-pulse-color th (app-anim-tick app))))
                ((> bl-n 0)
                 (values (format nil "▲ ~D BLOCKED: ~A@~A [Alt+A]"
                                 bl-n (agent-harness bl-first) (agent-host bl-first))
                         (whisper-pulse-color th (app-anim-tick app))))
                ((> att-n 0)
                 (values (format nil "◆ ~D BELL: ~A@~A [Alt+A]"
                                 att-n (agent-harness att-first) (agent-host att-first))
                         cyan))
                ((> unr-n 0)
                 (values (format nil "λ ~D UNREAD: ~A@~A [Alt+U]"
                                 unr-n (agent-harness unr-first) (agent-host unr-first))
                         green))
                (t (values "● CLEAR" green)))
            (let* ((avail (- sx x 3)))
              (when (> avail 8)
                (let* ((shown (if (> (length wstr) avail)
                                  (subseq wstr 0 avail)
                                  wstr))
                       (wx (- sx (length shown) 2)))
                  (grid-put g 0 wx shown wcol bar-bg +attr-bold+)
                  (add-hitbox! app 0 wx (+ wx (length shown)) :whisper))))))))))

(defun render-bottom-bar (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (y (1- (cell-grid-rows g)))
         (th (app-theme app))
         (bar-bg (theme-color th :bar))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber))
         (red (theme-color th :red))
         (err-bg (theme-color th :err-bg)))
    (cond
      ((pending-note-action app)
       (grid-fill g y 0 cols err-bg fg-s)
       (grid-put g y 1 "Unsaved note   [s] Save   [d] Discard   [Esc] Cancel"
                 amber err-bg +attr-bold+ (max 0 (- cols 2))))
      ((and (app-connect-attempt app) (not (member (app-room app) '(:notebook :listener :terminal)))
            (not (app-interactor-open app)))
       (grid-fill g y 0 cols bar-bg fg)
       (grid-put g y 1 "Connecting to SIDE2   [o] Work offline" amber bar-bg 0 (max 1 (- cols 2))))
      ((and (app-restart-cond app) (not (member (app-room app) '(:notebook :listener :terminal))))
       (grid-fill g y 0 cols err-bg fg-s)
       (let ((msg (format nil "! ~A" (app-restart-cond app)))
             (opts "[r] Retry  [o] Work offline  [i] Inspect"))
         (grid-put g y 1 msg red err-bg +attr-bold+ (max 10 (- cols (length opts) 4)))
         (grid-put g y (max 1 (- cols (length opts) 1)) opts amber err-bg +attr-bold+)))
      ((app-interactor-open app)
       (grid-fill g y 0 cols bar-bg fg-s)
       (grid-put g y 1 "λ>" cyan bar-bg +attr-bold+)
       (let ((buf (app-interactor-buf app)))
         (grid-put g y 4 buf fg-s bar-bg 0 (- cols 24))
         (setf (cell-grid-cursor-x g) (min (1- cols) (+ 4 (length buf)))
               (cell-grid-cursor-y g) y
               (cell-grid-cursor-visible g) t))
       (grid-put g y (max 4 (- cols 20)) "[Enter]eval [Esc]x" dim bar-bg))
      ((eq (app-room app) :terminal)
       (grid-fill g y 0 cols bar-bg fg)
       (grid-put g y 1 "F2" cyan bar-bg +attr-bold+)
       (grid-put g y 4 (cond ((app-input-notice app))
                             ((app-unsent-key app) "Unsent input. F12 r retry on original session, F12 d discard")
                             ((app-quote-next-key app) "Next key goes to the terminal, including shortcuts")
                             (t "PASSTHROUGH   F1-F7 rooms   F8 sizing   F11 quote next   F12 cockpit"))
                 (if (or (app-unsent-key app) (app-input-notice app)) amber dim) bar-bg 0 (- cols 4)))
      (t
       (grid-fill g y 0 cols bar-bg fg)
       (let* ((flashing (< (safe-now-ms) (app-action-flash-ms app)))
              (hints "/ fuzzy  : interactor  g jump  a blocked  ? docs  F9 theme  q quit")
              (echo (if flashing
                        (format nil "◈ ~A" (app-last-echo app))
                        (app-last-echo app)))
              (ex (- cols (length echo) 1)))
         (grid-put g y 1 "λ>" (if flashing amber cyan) bar-bg +attr-bold+)
         (grid-put g y 4 hints dim bar-bg 0 (max 10 (- ex 5)))
         (when (> ex (+ 6 (length hints)))
           (grid-put g y ex echo (if flashing (theme-color th :green) dim)
                     bar-bg (if flashing +attr-bold+ 0))))))))

;;; ============================================================================
;;; Room F1: Desk (Fleet & Attention Inbox + Question Answering)
;;; ============================================================================

(defparameter *jump-chars* "asdfhklmnpqwyz")

(defun agent-status-style (store a th)
  (cond
    ((or (agent-question store a) (string= (agent-state a) "blocked"))
     (values "▲" "ASK" (theme-color th :amber) +attr-bold+))
    ((agent-attention a)
     (values "◆" "BELL" (theme-color th :cyan) +attr-bold+))
    ((agent-done-unread-p store a)
     (values "λ" "UNREAD" (theme-color th :green) +attr-bold+))
    ((string= (agent-state a) "working")
     (values (braille-spinner-char (if *app* (app-anim-tick *app*) 0))
             "RUN" (theme-color th :green) +attr-bold+))
    ((string= (agent-state a) "exited")
     (values "✓" "EXIT" (theme-color th :dim) 0))
    (t
     (values "○" "IDLE" (theme-color th :dim) 0))))

(defstruct desk-node
  (kind :agent :type keyword)     ; :host | :space | :tab | :agent
  (key nil)
  (parent-key nil)
  (depth 0 :type fixnum)
  (label "" :type string)
  (agent nil)
  (agents nil)
  (host-obj nil)
  (collapsed nil))

(defun desk-agent-leaf-label (a)
  "Compact label for an agent leaf inside a Tab node (pane_name when renamed, else #sid or title)."
  (cond
    ((> (length (agent-pane-name a)) 0)
     (format nil "~A #~D" (agent-pane-name a) (agent-session-id a)))
    ((and (> (length (agent-title a)) 0)
          (not (string= (agent-title a) (agent-tab-title a)))
          (not (string-equal (agent-title a) (agent-harness a))))
     (format nil "~A #~D" (agent-title a) (agent-session-id a)))
    (t (format nil "#~D" (agent-session-id a)))))

(defun desk-group-badge (store agents th)
  "Roll up highest-urgency status across descendant AGENTS for Host/Space/Tab tree nodes."
  (let ((n-bl 0) (n-att 0) (n-unr 0) (n-run 0))
    (dolist (a agents)
      (cond
        ((or (agent-question store a) (string= (agent-state a) "blocked")) (incf n-bl))
        ((agent-attention a) (incf n-att))
        ((agent-done-unread-p store a) (incf n-unr))
        ((string= (agent-state a) "working") (incf n-run))))
    (cond
      ((> n-bl 0)  (values (format nil "▲~D" n-bl) (theme-color th :amber) +attr-bold+))
      ((> n-att 0) (values (format nil "◆~D" n-att) (theme-color th :cyan) +attr-bold+))
      ((> n-unr 0) (values (format nil "λ~D" n-unr) (theme-color th :green) +attr-bold+))
      ((> n-run 0) (values (format nil "~A~D" (braille-spinner-char (if *app* (app-anim-tick *app*) 0)) n-run)
                           (theme-color th :green) +attr-bold+))
      (t           (values (format nil "~D" (length agents)) (theme-color th :dim) 0)))))

(defun visible-desk-agents (app &key include-quiet)
  "Return agents visible in Desk (respecting desk-show-exited and desk-recent-only unless INCLUDE-QUIET)."
  (let* ((st (app-store app))
         (ags (if (app-desk-show-exited app)
                  (store-agents st)
                  (remove-if-not #'agent-alive (store-agents st)))))
    (if (and (app-desk-recent-only app) (not include-quiet))
        (let* ((now (safe-now-ms))
               (win (app-desk-recent-secs app))
               (rec (remove-if-not (lambda (a) (agent-recent-active-p st a now win)) ags)))
          (stable-sort (copy-list rec)
                       (lambda (a b)
                         (let ((ra (agent-sort-rank st a))
                               (rb (agent-sort-rank st b)))
                           (if (/= ra rb)
                               (< ra rb)
                               (> (agent-last-active-ms a) (agent-last-active-ms b)))))))
        ags)))

(defun build-desk-tree (app)
  "Build visible [Unread] + Host -> Space -> Tab -> Agent/Shell tree nodes respecting collapsed & show-exited state."
  (let* ((st (app-store app))
         (ags (visible-desk-agents app))
         (collapsed (app-desk-collapsed app))
         (unr-ags (remove-if-not (lambda (a) (agent-done-unread-p st a)) ags))
         (host-order nil)
         (host-map (make-hash-table :test #'equal))
         (nodes nil))
    ;; Keep the unread count, group preview and jump target. Each session
    ;; has just one selectable leaf, with a stable key under its own tab.
    (when unr-ags
      (push (make-desk-node :kind :unread :key '(:unread) :label "UNREAD" :agents unr-ags)
            nodes))
    ;; Seed known hosts in stable declared order
    (dolist (h (store-hosts st))
      (setf (gethash (host-id h) host-map) h)
      (pushnew (host-id h) host-order :test #'string=))
    ;; Include any host present only on an agent
    (dolist (a ags)
      (pushnew (agent-host a) host-order :test #'string=))
    (setf host-order (nreverse host-order))

    (dolist (hid host-order)
      (let* ((h-ags (remove-if-not (lambda (a) (string= (agent-host a) hid)) ags))
             (h-key (desk-host-key hid))
             (h-col (not (null (gethash h-key collapsed)))))
        (when (or (not (app-desk-recent-only app)) h-ags)
          (push (make-desk-node :kind :host :key h-key :parent-key nil :depth 0
                                :label hid :agents h-ags :host-obj (gethash hid host-map)
                                :collapsed h-col)
                nodes)
          (unless h-col
            ;; Group by space-id (preserving numeric order, unassigned last)
            (let ((sp-ids nil))
              (dolist (a h-ags)
                (pushnew (or (agent-space-id a) :none) sp-ids :test #'equal))
              (setf sp-ids
                    (sort sp-ids
                          (lambda (x y)
                            (cond ((eq x :none) nil)
                                  ((eq y :none) t)
                                  ((and (numberp x) (numberp y)) (< x y))
                                  (t (string< (princ-to-string x) (princ-to-string y)))))))
              (dolist (spid sp-ids)
                (let* ((sp-ags (remove-if-not (lambda (a) (equal (or (agent-space-id a) :none) spid)) h-ags))
                       (sp-key (desk-space-key hid spid))
                       (sp-col (not (null (gethash sp-key collapsed))))
                       (sp-lbl (let ((sn (and sp-ags (agent-space-name (first sp-ags)))))
                                 (cond ((and (stringp sn) (> (length sn) 0)) sn)
                                       ((numberp spid) (format nil "space-~D" spid))
                                       (t "(unassigned)")))))
                  (push (make-desk-node :kind :space :key sp-key :parent-key h-key :depth 1
                                        :label sp-lbl :agents sp-ags :collapsed sp-col)
                        nodes)
                  (unless sp-col
                    ;; Group by tab-id inside space
                    (let ((tb-ids nil))
                      (dolist (a sp-ags)
                        (pushnew (or (agent-tab-id a) :none) tb-ids :test #'equal))
                      (setf tb-ids
                            (sort tb-ids
                                  (lambda (x y)
                                    (cond ((eq x :none) nil)
                                          ((eq y :none) t)
                                          ((and (numberp x) (numberp y)) (< x y))
                                          (t (string< (princ-to-string x) (princ-to-string y)))))))
                      (dolist (tbid tb-ids)
                        (let* ((tb-ags (sort (loop for a in sp-ags
                                                   when (equal (or (agent-tab-id a) :none) tbid)
                                                     collect a)
                                             #'< :key #'agent-session-id))
                               (tb-key (desk-tab-key hid spid tbid))
                               (tb-col (not (null (gethash tb-key collapsed))))
                               (tb-lbl (let ((tt (loop for a in tb-ags
                                                       when (> (length (agent-tab-title a)) 0)
                                                         return (agent-tab-title a))))
                                         (cond ((and tt (> (length tt) 0)) tt)
                                               ((numberp tbid) (format nil "tab-~D" tbid))
                                               (t "(standalone)")))))
                          (push (make-desk-node :kind :tab :key tb-key :parent-key sp-key :depth 2
                                                :label tb-lbl :agents tb-ags :collapsed tb-col)
                                nodes)
                          (unless tb-col
                            (dolist (a tb-ags)
                              (push (make-desk-node :kind :agent :key (desk-agent-key a)
                                                    :parent-key tb-key :depth 3
                                                    :label (desk-agent-leaf-label a)
                                                    :agent a :agents (list a))
                                    nodes))))))))))))))
    (coerce (nreverse nodes) 'vector)))

(defun desk-cursor-index (app nodes)
  "Resolve current cursor index into NODES vector, syncing to selected agent if needed."
  (let ((n (length nodes)))
    (when (zerop n) (return-from desk-cursor-index 0))
    (let* ((ck (app-desk-cursor-key app))
           (pos (and ck (position ck nodes :key #'desk-node-key :test #'equal))))
      (unless pos
        (let ((sel (current-agent app)))
          (when sel
            (setf pos (position (desk-agent-key sel) nodes :key #'desk-node-key :test #'equal)))))
      (let ((idx (or pos 0)))
        (setf (app-desk-cursor-key app) (desk-node-key (aref nodes idx)))
        idx))))

(defun desk-set-cursor-node! (app node)
  (when node
    (setf (app-desk-cursor-key app) (desk-node-key node)
          (app-dirty app) t)
    (when (and (eq (desk-node-kind node) :agent) (desk-node-agent node))
      (let* ((a (desk-node-agent node))
             (pos (position (agent-key a) (store-agents (app-store app))
                            :key #'agent-key :test #'equal)))
        (setf (app-pending-remote-key-until-ms app) 0
              (app-selected-key app) (agent-key a)
              (app-selected-idx app) (or pos 0))))))

(defun desk-move-tree-cursor (app delta)
  (let* ((nodes (build-desk-tree app))
         (n (length nodes)))
    (when (> n 0)
      (let* ((cur (desk-cursor-index app nodes))
             (next (cond
                     ((= delta 1) (mod (1+ cur) n))
                     ((= delta -1) (mod (+ cur n -1) n))
                     (t (max 0 (min (1- n) (+ cur delta)))))))
        (desk-set-cursor-node! app (aref nodes next))))))

(defun desk-toggle-all-collapse (app)
  "Toggle between collapsing all tabs and expanding the full tree."
  (let ((ht (app-desk-collapsed app)))
    (if (> (hash-table-count ht) 0)
        (progn
          (clrhash ht)
          (setf (app-last-echo app) "(desk-expand-all)" (app-dirty app) t))
        (progn
          (dolist (a (store-agents (app-store app)))
            (setf (gethash (desk-tab-key (agent-host a) (agent-space-id a) (agent-tab-id a)) ht) t))
          (setf (app-last-echo app) "(desk-collapse-tabs)" (app-dirty app) t)))))

(defun render-desk-group-pane (app node rx rw)
  (let* ((g (app-grid app))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (amber (theme-color th :amber))
         (cyan (theme-color th :cyan))
         (st (app-store app))
         (ags (desk-node-agents node))
         (n-bl (count-if (lambda (a) (or (agent-question st a) (string= (agent-state a) "blocked"))) ags))
         (n-unr (count-if (lambda (a) (agent-done-unread-p st a)) ags))
         (n-run (count-if (lambda (a) (string= (agent-state a) "working")) ags))
         (n-att (count-if #'agent-attention ags))
         (kind-lbl (symbol-name (desk-node-kind node)))
         (hdr (format nil "~A · ~A (~D)" kind-lbl (desk-node-label node) (length ags))))
    (grid-put g 1 rx hdr (cond ((> n-bl 0) amber) ((> n-unr 0) (theme-color th :green)) (t cyan)) bg +attr-bold+ rw)
    (grid-hline g 2 (1- rx) (1+ rw) rule bg)
    (grid-put g 4 rx
              (format nil "Sessions: ~D   Unread: ~D   Blocked: ~D   Running: ~D   Bell: ~D"
                      (length ags) n-unr n-bl n-run n-att)
              dim bg 0 rw)
    (grid-hline g 6 (1- rx) (1+ rw) rule bg)
    (if (null ags)
        (grid-put g 8 rx "No terminals inside this group." dim bg 0 rw)
        (let ((ry 8))
          (dolist (a ags)
            (when (< ry (- rows 3))
              (multiple-value-bind (glyph badge scol sattr) (agent-status-style st a th)
                (let* ((loc (format nil "~A / ~A"
                                    (if (> (length (agent-space-name a)) 0) (agent-space-name a) "-")
                                    (if (> (length (agent-tab-title a)) 0) (agent-tab-title a) "-")))
                       (meta (if (eq (desk-node-kind node) :unread)
                                 (format nil "@~A #~D" (agent-host a) (agent-session-id a))
                                 (format nil "#~D ~Dx~D ~A" (agent-session-id a) (agent-cols a) (agent-rows a) badge))))
                  (grid-put g ry rx glyph scol bg +attr-bold+)
                  (grid-put g ry (+ rx 2) (agent-harness a) fg-s bg +attr-bold+ 8)
                  (grid-put g ry (+ rx 11) (agent-display-name a) cyan bg 0 (max 8 (- rw (length meta) 14)))
                  (grid-put g ry (max (+ rx 12) (- (+ rx rw) (length meta))) meta
                            (if (or (string= badge "ASK") (string= badge "RUN")) scol dim) bg sattr)
                  (when (and (< (1+ ry) (- rows 3)) (eq (desk-node-kind node) :host))
                    (grid-put g (1+ ry) (+ rx 2) loc dim bg 0 (- rw 3))
                    (incf ry))))
              (incf ry)))))
    (grid-put g (- rows 2) rx
              "[n] new  [s] +shell  [[]/[]] shell  [R] rename  [d] del  [Tab] flat"
              dim bg 0 rw)))

(defun render-desk (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (amber (theme-color th :amber))
         (green (theme-color th :green))
         (cyan (theme-color th :cyan))
         (tag-bg (theme-color th :tag-bg))
         (tag-fg (theme-color th :tag-fg))
         (st (app-store app))
         (all-ags (store-agents st))
         (ags (visible-desk-agents app))
         (hidden-exited (- (length all-ags) (length ags)))
         (sel (current-agent app))
         (tree-mode (eq (app-desk-view app) :tree))
         (split (max 38 (min 54 (floor (* cols 43) 100))))
         (focused-node nil))
    ;; Vertical divider
    (grid-vline g split 1 (1- rows) rule bg)

    ;; Left pane: Tree view (Host -> Space -> Tab -> Agent/Shell) or Flat urgency list
    (if tree-mode
        (let* ((nodes (build-desk-tree app))
               (total (length nodes))
               (avail (max 1 (- rows 4)))
               (cidx (desk-cursor-index app nodes))
               (scr (app-desk-scroll app)))
          (when (< cidx scr) (setf scr cidx))
          (when (>= cidx (+ scr avail)) (setf scr (- cidx avail -1)))
          (setf scr (max 0 (min (max 0 (- total avail)) scr))
                (app-desk-scroll app) scr)
          (when (> total 0)
            (setf focused-node (aref nodes cidx)))
          (grid-put g 1 2
                    (cond
                      ((app-desk-recent-only app)
                       (format nil "RECENT ACTIVE (~D/~D) [f all]" (length ags) (length (visible-desk-agents app :include-quiet t))))
                      ((app-desk-show-exited app)
                       "FLEET TREE [e hide exit]")
                      ((> hidden-exited 0)
                       (format nil "FLEET TREE [+~D exit:e · f rec]" hidden-exited))
                      (t "FLEET TREE [f rec · Tab flat]"))
                    (if (app-desk-recent-only app) amber dim) bg +attr-bold+ (- split 10))
          (let ((cnt (if (> total 0)
                         (format nil "~D/~D" (1+ cidx) total)
                         "0/0")))
            (grid-put g 1 (max 20 (- split (length cnt) 1)) cnt dim bg))
          (grid-hline g 2 1 (1- split) rule bg)
          (if (zerop total)
              (grid-put g 4 2
                        (if (app-desk-recent-only app)
                            "No recently active threads — press [f] for all."
                            "No active side2 terminals yet.")
                        dim bg 0 (- split 4))
              (let ((jump-idx 0))
                (loop for vy below avail
                      for ni = (+ scr vy)
                      for y = (+ 3 vy)
                      while (< ni total) do
                        (let* ((nd (aref nodes ni))
                               (is-cur (= ni cidx))
                               (rbg (if is-cur sel-bg bg))
                               (indent (+ 2 (* 2 (desk-node-depth nd)))))
                          (grid-fill g y 1 (1- split) rbg fg)
                          (add-hitbox! app y 1 split (list :desk-node ni indent))
                          (case (desk-node-kind nd)
                            (:unread
                             (let ((badge (format nil "λ~D" (length (desk-node-agents nd)))))
                               (grid-put g y 2 "λ" green rbg +attr-bold+)
                               (grid-put g y 4 "UNREAD (DONE)  [u] jump" (if is-cur cyan green) rbg +attr-bold+
                                         (max 8 (- split 8 (length badge))))
                               (grid-put g y (max 14 (- split (length badge) 1)) badge green rbg +attr-bold+)))
                            (:host
                             (let* ((h (desk-node-host-obj nd))
                                    (online (or (null h) (string-equal (host-status h) "online")))
                                    (caret (if (desk-node-collapsed nd) "▸" "▾")))
                               (multiple-value-bind (badge bcol battr) (desk-group-badge st (desk-node-agents nd) th)
                                 (grid-put g y 2 caret (if is-cur cyan dim) rbg +attr-bold+)
                                 (grid-put g y 4 "●" (if online green (theme-color th :red)) rbg)
                                 (grid-put g y 6 (desk-node-label nd)
                                           (if is-cur cyan fg-s) rbg +attr-bold+
                                           (max 6 (- split 8 (length badge))))
                                 (grid-put g y (max 10 (- split (length badge) 1)) badge bcol rbg battr))))
                            (:space
                             (let ((caret (if (desk-node-collapsed nd) "▸" "▾")))
                               (multiple-value-bind (badge bcol battr) (desk-group-badge st (desk-node-agents nd) th)
                                 (grid-put g y indent caret (if is-cur cyan dim) rbg +attr-bold+)
                                 (grid-put g y (+ indent 2) (desk-node-label nd)
                                           (if is-cur cyan fg) rbg +attr-bold+
                                           (max 6 (- split indent 4 (length badge))))
                                 (grid-put g y (max 12 (- split (length badge) 1)) badge bcol rbg battr))))
                            (:tab
                             (let ((caret (if (desk-node-collapsed nd) "▸" "▾")))
                               (multiple-value-bind (badge bcol battr) (desk-group-badge st (desk-node-agents nd) th)
                                 (grid-put g y indent caret (if is-cur cyan dim) rbg)
                                 (grid-put g y (+ indent 2) (desk-node-label nd)
                                           (if is-cur fg-s dim) rbg (if is-cur +attr-bold+ 0)
                                           (max 6 (- split indent 4 (length badge))))
                                 (grid-put g y (max 14 (- split (length badge) 1)) badge bcol rbg battr))))
                            (:agent
                             (let ((a (desk-node-agent nd))
                                   (cx indent))
                               (multiple-value-bind (glyph badge scol sattr) (agent-status-style st a th)
                                 (when (and (app-jump-mode app) (< jump-idx (length *jump-chars*)))
                                   (grid-put g y cx (format nil "~C" (char *jump-chars* jump-idx))
                                             tag-fg tag-bg +attr-bold+)
                                   (incf cx 2))
                                 (incf jump-idx)
                                 (grid-put g y cx glyph scol rbg +attr-bold+)
                                 (grid-put g y (+ cx 2) (agent-harness a)
                                           (if is-cur fg-s fg) rbg (if is-cur +attr-bold+ 0) 7)
                                 (grid-put g y (+ cx 10) (desk-node-label nd)
                                           (if is-cur cyan fg-s) rbg (if is-cur +attr-bold+ 0)
                                           (max 4 (- split cx 12 (length badge))))
                                 (grid-put g y (max 14 (- split (length badge) 1)) badge scol rbg sattr))))))))))
        ;; Flat urgency list mode (Tab toggles back to Tree)
        (let* ((hosts-h (min 6 (+ 2 (max 1 (length (store-hosts st))))))
               (hosts-y (- rows 1 hosts-h)))
          (grid-put g 1 2
                    (if (app-desk-recent-only app)
                        (format nil "RECENT ACTIVE (~D) [f all]" (length ags))
                        "ATTENTION & FLEET [f rec · Tab tree]")
                    (if (app-desk-recent-only app) amber dim) bg +attr-bold+ (- split 12))
          (let ((cnt (format nil "~Dh·~Da" (length (store-hosts st)) (length ags))))
            (grid-put g 1 (max 20 (- split (length cnt) 1)) cnt dim bg))
          (grid-hline g 2 1 (1- split) rule bg)
          (let* ((y 3)
                 (max-y (1- hosts-y))
                 (slots (max 1 (floor (1+ (- max-y y)) 3)))
                 (start (max 0 (- (app-selected-idx app) (max 0 (1- slots))))))
            (if (null ags)
                (grid-put g 4 2 "No active side2 terminals yet." dim bg)
                (loop for a in (nthcdr start ags) for i from 0
                      while (<= (+ y 1) max-y) do
                        (let* ((is-sel (eq a sel))
                               (rbg (if is-sel sel-bg bg))
                               (sp (agent-display-name a))
                               (show-sp-meta (and (> (length (agent-pane-name a)) 0)
                                                  (> (length (agent-space-name a)) 0)
                                                  (not (string= (agent-pane-name a) (agent-space-name a))))))
                          (multiple-value-bind (glyph badge scol sattr) (agent-status-style st a th)
                            (grid-fill g y 1 (1- split) rbg fg)
                            (grid-fill g (1+ y) 1 (1- split) rbg dim)
                            (add-hitbox! app y 1 split (list :desk-agent a))
                            (add-hitbox! app (1+ y) 1 split (list :desk-agent a))
                            (let ((cx 2))
                              (when (and (app-jump-mode app) (< i (length *jump-chars*)))
                                (grid-put g y cx (format nil " ~C " (char *jump-chars* i)) tag-fg tag-bg +attr-bold+)
                                (incf cx 4))
                              (grid-put g y cx glyph scol rbg +attr-bold+)
                              (grid-put g y (+ cx 2) (agent-harness a) (if is-sel fg-s fg) rbg (if is-sel +attr-bold+ 0) 9)
                              (grid-put g y (+ cx 11) sp (if is-sel cyan fg-s) rbg +attr-bold+ (max 6 (- split cx 18)))
                              (grid-put g y (max 2 (- split (length badge) 2)) badge scol rbg sattr))
                            (grid-put g (1+ y) 4 (if show-sp-meta
                                                     (format nil "~A · @~A #~D ~Dx~D"
                                                             (agent-space-name a) (agent-host a)
                                                             (agent-session-id a) (agent-cols a) (agent-rows a))
                                                     (format nil "@~A  #~D  ~Dx~D"
                                                             (agent-host a) (agent-session-id a)
                                                             (agent-cols a) (agent-rows a)))
                                      dim rbg 0 (- split 5))))
                        (incf y 3))))
          (grid-hline g hosts-y 1 (1- split) rule bg)
          (grid-put g (1+ hosts-y) 2 "HOSTS (side2.phone.v1)" dim bg +attr-bold+)
          (loop for h in (store-hosts st) for i from 0
                for hy = (+ hosts-y 2 i)
                while (< hy (1- rows)) do
                  (let ((online (string-equal (host-status h) "online")))
                    (grid-put g hy 2 "●" (if online green (theme-color th :red)) bg)
                    (grid-put g hy 4 (host-id h) fg bg 0 (- split 16))
                    (grid-put g hy (max 16 (- split 10)) (host-status h) dim bg 0 9)))))

    ;; Right pane: Group overview (when a Host/Space/Tab node is focused) or Selected Agent detail
    (let* ((rx (+ split 2))
           (rw (- cols rx 1)))
      (cond
        ((and tree-mode focused-node (not (eq (desk-node-kind focused-node) :agent)))
         (render-desk-group-pane app focused-node rx rw))
        ((null sel)
         (grid-put g 1 rx "CADRLET DESK" cyan bg +attr-bold+)
         (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
         (grid-put g 4 rx "Connect to a side2ctl ws-serve daemon with:" dim bg)
         (grid-put g 6 rx "  cadrlet --url wss://HOST:8782/v1 --token-file ~/.config/side2/phone_token" fg-s bg 0 rw))
        (t
         (let* ((q (agent-question st sel))
                (tui-blocked (and (null q) (string= (agent-state sel) "blocked")))
                (hdr (format nil "~A~A @ ~A :: ~A"
                             (cond (q "PENDING PROMPT · ")
                                   (tui-blocked "WAITING FOR INPUT · ")
                                   (t "SELECTED · "))
                             (agent-harness sel) (agent-host sel)
                             (agent-header-label sel))))
           (grid-put g 1 rx hdr (if (or q tui-blocked) amber cyan) bg +attr-bold+ rw)
           (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
           (let ((ry 4))
             (when q
               (let* ((items (question-effective-items q))
                      (n-items (length items))
                      (it0 (first items))
                      (opts0 (cl-side2:prompt-question-options it0))
                      (multi0 (cl-side2:prompt-question-multi-select-p it0))
                      (custom0 (cl-side2:prompt-question-allow-custom-p it0))
                      (simple-quick (and (= n-items 1) (not multi0) (plusp (length (question-options q)))))
                      (qtext (if (> (length (cl-side2:prompt-question-text it0)) 0)
                                 (cl-side2:prompt-question-text it0)
                                 (question-text q)))
                      (qlines (wrap-text qtext (- rw 4))))
                 (grid-fill-rect g ry rx (+ 2 (min 5 (length qlines))) rw bg2 fg-s)
                 (let ((phdr (format nil "side2_ask_user (#~D~A~A) [Alt+Q]"
                                     (question-prompt-id q)
                                     (if (> n-items 1) (format nil " · ~D Qs" n-items) "")
                                     (cond (multi0 " · MULTI")
                                           ((null opts0) " · FREE-FORM")
                                           (t "")))))
                   (grid-put g ry (+ rx 2) phdr amber bg2 +attr-bold+ (- rw 3))
                   (add-hitbox! app ry rx (+ rx rw) (list :open-prompt q)))
                 (incf ry)
                 (loop for ln in qlines for li below 5 do
                   (grid-put g ry (+ rx 2) ln fg-s bg2 0 (- rw 3))
                   (incf ry))
                 (incf ry 2)
                 (if simple-quick
                     (loop for opt in (question-options q) for oi from 0
                           for popt = (nth oi opts0)
                           for rec = (and popt (cl-side2:prompt-option-recommended-p popt))
                           while (< ry (- rows 8)) do
                             (let ((obg (if (zerop oi) sel-bg bg))
                                   (olbl (if rec (format nil "~A (Recommended)" opt) opt)))
                               (grid-fill g ry rx rw obg fg)
                               (grid-put g ry (+ rx 1) (format nil "[~D]" (1+ oi))
                                         (if (zerop oi) cyan amber) obg +attr-bold+)
                               (grid-put g ry (+ rx 5) olbl (if (zerop oi) fg-s fg) obg 0 (- rw 6))
                               (add-hitbox! app ry rx (+ rx rw) (list :answer oi q (question-key q) (copy-seq opt))))
                             (incf ry 2))
                     (loop for popt in opts0 for oi from 0
                           while (< ry (- rows 9)) do
                             (let ((obg (if (zerop oi) sel-bg bg))
                                   (olbl (format nil "~A ~A~A"
                                                 (if multi0 "[ ]" "( )")
                                                 (cl-side2:prompt-option-label popt)
                                                 (if (cl-side2:prompt-option-recommended-p popt)
                                                     " ★" ""))))
                               (grid-fill g ry rx rw obg fg)
                               (grid-put g ry (+ rx 2) olbl (if (zerop oi) fg-s fg) obg 0 (- rw 3))
                               (add-hitbox! app ry rx (+ rx rw) (list :open-prompt q)))
                             (incf ry 1)))
                 (when (and (or custom0 (not simple-quick)) (< ry (- rows 6)))
                   (grid-fill g ry rx rw sel-bg cyan)
                   (grid-put g ry (+ rx 2)
                             (if (null opts0)
                                 "✎ [Alt+Q / o] Type custom answer or cancel"
                                 "✎ [Alt+Q / o] Open Prompt V2 sheet (Other / Multi / Batch / Cancel)")
                             cyan sel-bg +attr-bold+ (- rw 3))
                   (add-hitbox! app ry rx (+ rx rw) (list :open-prompt q))
                   (incf ry 2))))
             (when tui-blocked
               (let* ((dtxt (if (> (length (agent-detail sel)) 0)
                                (agent-detail sel)
                                "Agent is waiting for interactive input in the terminal."))
                      (dlines (wrap-text dtxt (- rw 4)))
                      (card-h (+ 3 (min 4 (max 1 (length dlines))))))
                 (grid-fill-rect g ry rx card-h rw bg2 fg-s)
                 (grid-put g ry (+ rx 2) "▲ WAITING ON TERMINAL QUESTION / APPROVAL"
                           amber bg2 +attr-bold+ (- rw 3))
                 (incf ry)
                 (loop for ln in dlines for li below 4 do
                   (grid-put g ry (+ rx 2) ln fg-s bg2 0 (- rw 3))
                   (incf ry))
                 (incf ry)
                 (grid-put g ry (+ rx 2) "[Enter] Open F2 Terminal to answer"
                           cyan bg2 +attr-bold+ (- rw 3))
                 (incf ry 2)))
             (unless (or q tui-blocked)
               (grid-put g ry rx
                         (format nil "Status: ~A · PTY ~Dx~D · ~A"
                                 (string-upcase (agent-state sel))
                                 (agent-cols sel) (agent-rows sel)
                                 (if (> (length (agent-detail sel)) 0) (agent-detail sel) "no pending prompt"))
                         dim bg 0 rw)
               (incf ry 2))

             ;; Recent transcript preview
             (when (< ry (- rows 4))
               (grid-hline g ry (1+ split) (- cols split 1) rule bg)
               (incf ry)
               (grid-put g ry rx "RECENT TRANSCRIPT (transcript.tail)" dim bg +attr-bold+)
               (incf ry 2)
               (let ((turns (last (agent-tx-turns sel) 4)))
                 (if (null turns)
                     (grid-put g ry rx "Press [v] or F3 to load transcript.tail, or [Enter] to attach F2." dim bg 0 rw)
                     (dolist (tr turns)
                       (when (< ry (- rows 3))
                         (let ((rc (cond ((string= (transcript-turn-role tr) "USER") green)
                                         ((string= (transcript-turn-role tr) "ASST") cyan)
                                         (t dim))))
                           (grid-put g ry rx (transcript-turn-role tr) rc bg +attr-bold+ 5)
                           (grid-put g ry (+ rx 6) (transcript-turn-summary tr)
                                     (if (string= (transcript-turn-role tr) "TOOL") dim fg) bg 0 (- rw 7)))
                         (incf ry 2))))))

             ;; Action strip
             (let ((ay (- rows 2)))
               (grid-put g ay rx
                         (if q
                             "[1-9] answer  [Enter] F2  [n] new  [d] del  [R] rename"
                             "[Enter] F2  [v] log  [n] new  [d] del  [R] rename  [x] bell")
                         dim bg 0 rw)))))))))

;;; ============================================================================
;;; Room F2: Attached Live side2 Terminal (Ghostty runs -> cell-grid)
;;; ============================================================================

(declaim (ftype (function (t &optional t) t) tab-sibling-agents))

(defun agent-live-row-count (a)
  "Return live terminal row count for AGENT (preferring side2.v2 direct grid)."
  (cond
    ((null a) 0)
    ((and (agent-v2-grid a) (> (cl-side2:grid-rows (agent-v2-grid a)) 0))
     (cl-side2:grid-rows (agent-v2-grid a)))
    ((agent-screen-rows a) (length (agent-screen-rows a)))
    (t (agent-rows a))))

(defun paint-v2-grid-row (g gy sgrid sy pan cols fg bg)
  "Paint row SY of cl-side2:side2-grid SGRID directly onto cell-grid G at row GY.
Zero intermediate run hash-tables, hex strings, or adjustable char buffers."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum gy sy pan cols)
           (type (unsigned-byte 32) fg bg))
  (let ((grows (cell-grid-rows g))
        (gcols (cell-grid-cols g))
        (scols (the fixnum (cl-side2:grid-cols sgrid)))
        (srows (the fixnum (cl-side2:grid-rows sgrid))))
    (declare (type fixnum grows gcols scols srows))
    (when (and (>= gy 0) (< gy grows) (>= sy 0) (< sy srows) (> scols 0))
      (let* ((max-dx (min cols gcols (max 0 (- scols pan))))
             (sbase (the fixnum (* sy scols)))
             (dbase (the fixnum (* gy gcols)))
             (cps (the (simple-array (unsigned-byte 32) (*)) (cl-side2:grid-codepoints sgrid)))
             (sfg (the (simple-array (unsigned-byte 32) (*)) (cl-side2:grid-fg sgrid)))
             (sbg (the (simple-array (unsigned-byte 32) (*)) (cl-side2:grid-bg sgrid)))
             (sst (the (simple-array (unsigned-byte 32) (*)) (cl-side2:grid-style sgrid)))
             (dchars (the (simple-array character (*)) (cell-grid-chars g)))
             (dfgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
             (dbgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
             (dattrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g)))
             (last-pfg 0)
             (last-rfg fg)
             (last-pbg 0)
             (last-rbg bg))
        (declare (type fixnum max-dx sbase dbase)
                 (type (unsigned-byte 32) last-pfg last-rfg last-pbg last-rbg))
        (loop for dx fixnum from 0 below max-dx do
          (let* ((sidx (the fixnum (+ sbase pan dx)))
                 (didx (the fixnum (+ dbase dx)))
                 (cp (aref cps sidx))
                 (pfg (aref sfg sidx))
                 (pbg (aref sbg sidx))
                 (st (aref sst sidx)))
            (declare (type fixnum sidx didx)
                     (type (unsigned-byte 32) cp pfg pbg st))
            (unless (= pfg last-pfg)
              (setf last-pfg pfg
                    last-rfg (decode-packed-v2-color pfg fg)))
            (unless (= pbg last-pbg)
              (setf last-pbg pbg
                    last-rbg (decode-packed-v2-color pbg bg)))
            (let* ((ra (logand st #xFF))
                   (ru (ldb (byte 8 8) st))
                   (attr (the (unsigned-byte 8)
                              (logior (logand ra 31)
                                      (if (> ru 0) +attr-underline+ 0))))
                   (ch (cond ((and (= cp 0) (> dx 0)) #\Null)
                             ((or (< cp 32) (= cp 127)) #\Space)
                             (t (or (code-char cp) #\Space)))))
              (setf (aref dchars didx) ch
                    (aref dfgs didx)   last-rfg
                    (aref dbgs didx)   last-rbg
                    (aref dattrs didx) attr))))))))

(defun paint-terminal-runs (g gy runs pan cols fg bg)
  "Paint side2d Ghostty runs onto row GY directly into cell-grid G with zero per-char allocations."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum gy pan cols)
           (type (unsigned-byte 32) fg bg))
  (let ((col-pos 0))
    (declare (type fixnum col-pos))
    (dolist (run runs)
      (let* ((txt (or (jget run "t") ""))
             (tlen (length (the string txt)))
             (dx (- col-pos pan)))
        (declare (type fixnum tlen dx))
        (when (and (> tlen 0) (< dx cols) (> (+ dx tlen) 0))
          (let* ((rfg (parse-side2-color (jget run "fg") fg))
                 (rbg (parse-side2-color (jget run "bg") bg))
                 (ra (or (jget run "a") 0))
                 (ru (or (jget run "u") 0))
                 (attr (logior (logand (the fixnum ra) 31)
                               (if (> (the fixnum ru) 0) +attr-underline+ 0))))
            (grid-put g gy dx txt rfg rbg attr)))
        (incf col-pos tlen)))))

(defun render-terminal (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber))
         (st (app-store app))
         (a (current-agent app))
         (view-rows (max 1 (- rows 3))))
    (grid-fill g 1 0 cols bg2 fg)
    (if (null a)
        (let ((pkey (app-selected-key app)))
          (if (and pkey (> (app-pending-remote-key-until-ms app) 0))
              (grid-put g 3 2
                        (format nil "Reattaching to ~A #~D..." (car pkey) (cdr pkey))
                        amber bg)
              (grid-put g 3 2 "No terminal selected. Press F1 Desk to choose an agent." dim bg)))
        (let* ((follow (string= (store-sizing-policy st) "follow-active"))
               (alt-scr (= (agent-active-screen a) 1))
               (sb-off (agent-sb-offset a))
               (sb-tot (agent-sb-total a))
               (sb-start (agent-sb-start a))
               (sb-rows (agent-sb-rows a))
               (sb-len (if sb-rows (length sb-rows) 0))
               (scrolling (> sb-off 0))
               (sibs (tab-sibling-agents app a))
               (sib-pos (and (> (length sibs) 1) (position a sibs :test #'eq)))
               (sib-tag (if sib-pos (format nil " [~D/~D]" (1+ sib-pos) (length sibs)) ""))
               (left (format nil "~A @ ~A :: ~A~A"
                             (agent-harness a) (agent-host a)
                             (agent-header-label a) sib-tag))
               (pq (agent-question st a))
               (pbadge (when pq
                         (let ((nq (length (question-effective-items pq))))
                           (if (> nq 1)
                               (format nil " ▲ ASK (~D Qs) [Alt+Q] " nq)
                               " ▲ ASK [Alt+Q] "))))
               (right (cond
                        (scrolling
                         (if (agent-sb-pending a)
                             (format nil "SCROLL -~D (loading...) · End/Esc=live" sb-off)
                             (format nil "SCROLL -~D/~D · PgUp/Dn · Shift+↑/↓ · End/Esc=live"
                                     sb-off sb-tot)))
                        (follow
                         (format nil "PTY ~Dx~D~A · follow-active [F8]"
                                 cols view-rows (if alt-scr " · ALT wheel" " · PgUp/Shift+↑=scroll")))
                        (t
                         (format nil "VIEW ~Dx~D of ~Dx~D~A · pan:~D,~D · desktop-primary [F8]"
                                 cols view-rows (agent-cols a) (agent-rows a)
                                 (if alt-scr " · ALT wheel" "")
                                 (app-pan-x app) (app-pan-y app))))))
          (let* ((rx (max 1 (- cols (length right) 1)))
                 (pb-w (if pbadge (length pbadge) 0))
                 (pb-x (when (and pbadge (> (- rx pb-w 2) 14)) (- rx pb-w 1)))
                 (left-max (max 10 (- (or pb-x rx) 3))))
            (grid-put g 1 1 left fg-s bg2 +attr-bold+ left-max)
            (when pb-x
              (grid-put g 1 pb-x pbadge bg amber +attr-bold+ pb-w)
              (add-hitbox! app 1 pb-x (+ pb-x pb-w) (list :open-prompt pq)))
            (grid-put g 1 rx right (if scrolling amber cyan) bg2 +attr-bold+))
          ;; Paint live rows directly from cl-side2:side2-grid in v2 mode (zero GC churn),
          ;; falling back cleanly to agent-screen-rows for v1 and primary-screen scrollback.
          (let* ((v2g (agent-v2-grid a))
                 (use-v2 (and v2g (> (cl-side2:grid-rows v2g) 0) (> (cl-side2:grid-cols v2g) 0)))
                 (srows (agent-screen-rows a))
                 (live-len (cond (use-v2 (cl-side2:grid-rows v2g))
                                 (srows (length srows))
                                 (t 0)))
                 (pan (if follow 0 (app-pan-x app))))
            (if (zerop live-len)
                (grid-put g 3 2 "Attaching to side2d terminal stream..." dim bg)
                (let* ((max-py (if follow 0 (max 0 (- live-len view-rows))))
                       (py (max 0 (min max-py (app-pan-y app)))))
                  (setf (app-pan-y app) py)
                  (if (and scrolling (> sb-tot 0))
                      ;; Combined [scrollback 0..sb-tot-1] + [live 0..live-len-1] viewport
                      (let* ((virt-len (+ sb-tot live-len))
                             (top (max 0 (- virt-len view-rows py sb-off))))
                        (loop for vy below view-rows
                              for virt = (+ top vy)
                              for gy = (+ 2 vy)
                              while (< virt virt-len) do
                                (cond
                                  ((< virt sb-tot)
                                   (let ((idx (- virt sb-start)))
                                     (if (and sb-rows (>= idx 0) (< idx sb-len))
                                         (paint-terminal-runs g gy (aref sb-rows idx) pan cols fg bg)
                                         (when (= vy 0)
                                           (grid-put g gy 2 "… loading scrollback …" dim bg 0 (- cols 4))))))
                                  (t
                                   (let ((sy (- virt sb-tot)))
                                     (when (< sy live-len)
                                       (if use-v2
                                           (paint-v2-grid-row g gy v2g sy pan cols fg bg)
                                           (let ((runs (aref srows sy)))
                                             (when runs
                                               (paint-terminal-runs g gy runs pan cols fg bg))))))))))
                      ;; Standard live screen render
                      (let ((scroll-y (max 0 (- live-len view-rows py))))
                        (loop for vy below view-rows
                              for sy = (+ scroll-y vy)
                              for gy = (+ 2 vy)
                              when (< sy live-len) do
                                (if use-v2
                                    (paint-v2-grid-row g gy v2g sy pan cols fg bg)
                                    (paint-terminal-runs g gy (aref srows sy) pan cols fg bg)))))))
            ;; Position cursor when visible, at live tail, and not obscured by overlays
            (when (and (not scrolling) (agent-cursor-vis a) (> live-len 0)
                       (not (app-f12-open app)) (not (app-interactor-open app))
                       (not (app-prompt-modal app)))
              (let* ((max-py (if follow 0 (max 0 (- live-len view-rows))))
                     (py (max 0 (min max-py (app-pan-y app))))
                     (scroll-y (max 0 (- live-len view-rows py)))
                     (cy (+ 2 (- (agent-cursor-y a) scroll-y)))
                     (cx (- (agent-cursor-x a) pan)))
                (when (and (>= cy 2) (< cy (1- rows)) (>= cx 0) (< cx cols))
                  (setf (cell-grid-cursor-x g) cx
                        (cell-grid-cursor-y g) cy
                        (cell-grid-cursor-visible g) t)))))
          ;; F12 Cockpit escape overlay
          (when (app-f12-open app)
            (let ((oy (- rows 3)))
              (grid-fill g oy 2 (- cols 4) (theme-color th :bar) fg-s)
              (grid-put g oy 4 "F12 COCKPIT ESCAPE" cyan (theme-color th :bar) +attr-bold+)
              (grid-put g oy 25
                        (if (agent-question st a)
                            "[q] Prompt  [F1] Desk  [+] +Shell  [[/]] Shell  [F8] Sizing  [F9] Theme  [Esc] Resume"
                            "[F1] Desk  [+] +Shell  [[/]] Shell  [F8] Sizing  [F9] Theme  [Esc] Resume")
                        amber (theme-color th :bar) 0 (- cols 27))))))))

;;; ============================================================================
;;; Room F3: Reflowed Transcript Reader (128-col smooth-scrolling reading view)
;;; ============================================================================

(defun build-transcript-display-lines (turns body-w)
  "Flatten TURNS into display rows: (turn-idx kind role-label text)."
  (let ((rows nil))
    (loop for tr in turns for ti from 0 do
      (let ((role (transcript-turn-role tr)))
        (if (string= role "TOOL")
            (progn
              (push (list ti :tool-hdr "TOOL"
                          (format nil "[~A] ~A"
                                  (if (transcript-turn-open tr) "-" "+")
                                  (transcript-turn-summary tr)))
                    rows)
              (when (transcript-turn-open tr)
                (dolist (dln (wrap-text (transcript-turn-detail tr) (max 16 (- body-w 2))))
                  (push (list ti :tool-body "" dln) rows))))
            (loop for ln in (wrap-text (transcript-turn-summary tr) body-w) for li from 0 do
              (push (list ti :msg (if (zerop li) role "") ln) rows))))
      (push (list ti :blank "" "") rows))
    (coerce (nreverse rows) 'vector)))

(defun tx-jump-turn (app delta)
  (let* ((a (current-agent app))
         (turns (when a (agent-tx-turns a)))
         (g (app-grid app))
         (body-w (max 20 (- (cell-grid-cols g) 12))))
    (when turns
      (let* ((dlines (build-transcript-display-lines turns body-w))
             (n (length turns))
             (next-ti (max 0 (min (1- n) (+ (app-tx-selected app) delta))))
             (line-pos (position next-ti dlines :key #'first)))
        (setf (app-tx-selected app) next-ti
              (app-tx-follow app) nil
              (app-tx-scroll app) (or line-pos 0)
              (app-dirty app) t)))))

(defun %anchored-transcript-scroll (app a turns lines)
  (let ((anchor (app-tx-anchor app)))
    (if (and anchor (eq a (first anchor))
             (/= (agent-tx-version a) (second anchor)))
        (let* ((ti (position (third anchor) turns))
               (start (and ti (position ti lines :key #'first)))
               (selected (position (fifth anchor) turns)))
          (setf (app-tx-selected app) (or selected ti 0))
          (if start (+ start (fourth anchor)) 0))
        (app-tx-scroll app))))

(defun render-transcript (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (green (theme-color th :green))
         (a (current-agent app))
         (turns (when a (agent-tx-turns a)))
         (body-w (max 20 (- cols 12)))
         (avail (max 1 (- rows 4))))
    (grid-hline g 2 0 cols rule bg)
    (cond
      ((null a)
       (grid-put g 1 2 "TRANSCRIPT READER" cyan bg +attr-bold+)
       (grid-put g 4 2 "No agent selected. Press F1 Desk or / Fuzzy Picker." dim bg))
      ((null turns)
       (grid-put g 1 2
                 (format nil "TRANSCRIPT · ~A @ ~A :: ~A"
                         (agent-harness a) (agent-host a)
                         (agent-header-label a))
                 cyan bg +attr-bold+ (- cols 36))
       (grid-put g 1 (max 30 (- cols 34)) "r retry tail  F2 attach terminal" dim bg)
       (grid-put g 4 2 "No transcript turns found for this session yet." dim bg)
       (grid-put g 6 2 "(Plain shells have no agent transcript; for claude/codex/agy press [r] to refresh.)" dim bg 0 (- cols 4)))
      (t
       (let* ((dlines (build-transcript-display-lines turns body-w))
              (total (length dlines))
              (max-scr (max 0 (- total avail)))
              (scr (if (app-tx-follow app)
                       max-scr
                       (max 0 (min max-scr (%anchored-transcript-scroll app a turns dlines)))))
              (pct (if (zerop max-scr) 100 (round (* 100.0 (/ scr max-scr))))))
         (setf (app-tx-scroll app) scr)
         ;; Keep tx-selected in sync with visible viewport when scrolling
         (when (< scr total)
           (let ((top-ti (first (aref dlines scr)))
                 (bot-ti (first (aref dlines (min (1- total) (+ scr avail -1))))))
             (when (or (< (app-tx-selected app) top-ti) (> (app-tx-selected app) bot-ti))
               (setf (app-tx-selected app) (if (app-tx-follow app) bot-ti top-ti)))))
         (setf (app-tx-anchor app)
               (when (and (not (app-tx-follow app)) (< scr total))
                 (let ((ti (first (aref dlines scr))))
                   (list a (agent-tx-version a) (nth ti turns)
                         (- scr (position ti dlines :key #'first))
                         (nth (app-tx-selected app) turns)))))
         (let ((hdr (format nil "LOG · ~A@~A :: ~A (~D turns~A · ~D%~A)"
                            (agent-harness a) (agent-host a)
                            (agent-header-label a)
                            (length turns) (if (agent-tx-partial a) " recent" "") pct (if (app-tx-follow app) " FOLLOW" "")))
               (hint "j/k scroll  n/p turn  Space fold  G end  r tail"))
           (grid-put g 1 2 hdr cyan bg +attr-bold+ (max 12 (- cols (length hint) 4)))
           (grid-put g 1 (max 2 (- cols (length hint) 1)) hint dim bg))
         (let ((sel-i (app-tx-selected app)))
           (loop for vy below avail
                 for li = (+ scr vy)
                 for y = (+ 3 vy)
                 while (< li total) do
                   (destructuring-bind (ti kind rlbl text) (aref dlines li)
                     (let* ((is-sel (= ti sel-i))
                            (rbg (cond ((eq kind :tool-body) bg2)
                                       ((and is-sel (not (eq kind :blank))) sel-bg)
                                       (t bg)))
                            (rc (cond ((string= rlbl "USER") green)
                                      ((string= rlbl "ASST") cyan)
                                      (t dim))))
                       (unless (eq kind :blank)
                         (when (or is-sel (eq kind :tool-body))
                           (grid-fill g y 0 cols rbg fg))
                         (when (> (length rlbl) 0)
                           (grid-put g y 2 rlbl rc rbg +attr-bold+))
                         (grid-put g y 8 "│" rule rbg)
                         (grid-put g y (if (eq kind :tool-body) 11 10)
                                   text
                                   (cond ((eq kind :tool-body) dim)
                                         ((eq kind :tool-hdr) (if is-sel fg-s dim))
                                         (is-sel fg-s)
                                         (t fg))
                                   rbg 0 (if (eq kind :tool-body) (- body-w 2) body-w))))))))))))

;;; ============================================================================
;;; Room F4: Embedded Glish Shell + Live SBCL Listener + CLOS Object Inspector
;;; ============================================================================

(defun %finish-shell-command (app result)
  (destructuring-bind (rc stdout stderr) (or result '(1 "" "Shell command failed"))
    (let ((out-clean (string-right-trim '(#\Newline #\Return) (or stdout "")))
          (err-clean (string-right-trim '(#\Newline #\Return) (or stderr ""))))
      (when (plusp (length out-clean)) (push (cons :sh out-clean) (app-repl-log app)))
      (when (plusp (length err-clean)) (push (cons :err err-clean) (app-repl-log app)))
      (when (and (/= rc 0) (zerop (length err-clean)))
        (push (cons :err (format nil "[exit ~D]" rc)) (app-repl-log app)))
      (when (> (length (app-repl-log app)) 160)
        (setf (app-repl-log app) (subseq (app-repl-log app) 0 160)))
      (when (eq (app-room app) :listener)
        (setf (app-last-echo app) (if (zerop rc)
                                      (format nil "; ok (~A)" (glish-cwd-short 18))
                                      (format nil "; exit ~D" rc))
              (app-dirty app) t)))))

(defun eval-lisp-string (app expr-str)
  "Evaluate EXPR-STR in F4 GLISH: pure Common Lisp forms run in :CADRLET, while
shell / hybrid glish commands (ls, cd, pipes, ,(agents), etc.) run in-process via glish."
  (sync-globals app)
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) expr-str)))
    (when (zerop (length trimmed)) (return-from eval-lisp-string nil))
    ;; Record history (deduped against most recent entry)
    (unless (and (app-repl-history app) (string= (first (app-repl-history app)) trimmed))
      (push trimmed (app-repl-history app))
      (when (> (length (app-repl-history app)) 100)
        (setf (app-repl-history app) (subseq (app-repl-history app) 0 100))))
    (setf (app-repl-hist-idx app) -1)
    (cond
      ((string-equal trimmed "clear")
       (setf (app-repl-log app) nil
             (app-repl-scroll app) 0
             (app-last-echo app) "; cleared"
             (app-dirty app) t)
       (return-from eval-lisp-string nil))
      ((or (string-equal trimmed "tty-shell") (string-equal trimmed "sh!"))
       (setf (app-want-tty-shell app) t
             (app-dirty app) t)
       (return-from eval-lisp-string :tty-shell)))
    (push (cons :in (format nil "~A λ> ~A" (glish-cwd-short 16) trimmed)) (app-repl-log app))
    (if (pure-lisp-form-p trimmed)
        (handler-case
            (let* ((*package* (find-package :cadrlet))
                   (form (read-from-string trimmed))
                   (vals (multiple-value-list (eval form)))
                   (out (if (and (= (length vals) 1) (stringp (first vals)))
                            (first vals)
                            (format nil "~{~S~^, ~}" vals))))
              (push (cons :out out) (app-repl-log app))
              (setf (app-last-echo app) (format nil "=> ~A" (subseq out 0 (min 40 (length out))))))
          (error (e)
            (push (cons :err (format nil "ERROR: ~A" e)) (app-repl-log app))))
        ;; Live Lisp and hybrid forms can mutate the UI and must run here.
        ;; Ordinary submitted shell commands can block on child processes.
        (if (and (app-tty-active app) (not (search ",(" trimmed)))
            (progn
              (ensure-glish-shell)
              (%start-view-worker app :shell (lambda () (run-glish-command trimmed))
                                  (lambda (result) (%finish-shell-command app result))))
            (%finish-shell-command app (multiple-value-list (run-glish-command trimmed)))))
    (when (> (length (app-repl-log app)) 160)
      (setf (app-repl-log app) (subseq (app-repl-log app) 0 160)))
    (setf (app-repl-scroll app) 0
          (app-dirty app) t)))

(defun render-listener (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (green (theme-color th :green))
         (red (theme-color th :red))
         (insp (and (app-inspector-open app) (>= cols 90)))
         (main-w (if insp (- cols 38) cols)))
    ;; Expand log into display lines from newest (index 0) to oldest
    (let ((disp nil))
      (dolist (entry (reverse (app-repl-log app)))
        (destructuring-bind (kind . txt) entry
          (let ((col (case kind (:in fg-s) (:err red) (:sh fg) (t green)))
                (pfx (if (eq kind :in) "" "  ")))
            (loop for raw-ln in (split-lines-lf txt) do
              (loop for ln in (if (zerop (length raw-ln)) (list "") (wrap-text raw-ln (max 10 (- main-w 5)))) do
                (push (list pfx col ln (eq kind :in)) disp))))))
      (let* ((avail (max 1 (- rows 6)))
             (max-scr (max 0 (- (length disp) avail)))
             (scr (max 0 (min max-scr (app-repl-scroll app))))
             (lines (reverse (subseq disp scr (min (+ scr avail) (length disp)))))
             (y 3))
        (setf (app-repl-scroll app) scr)
        (grid-put g 1 2
                  (format nil "~A · Ctrl+O:tty · Up/Dn:hist~A"
                          (if (glish-available-p) "F4 GLISH (Shell + SBCL)" "F4 LISTENER (SBCL)")
                          (if (> scr 0) (format nil " [+~D]" scr) ""))
                  cyan bg +attr-bold+ (- main-w 4))
        (grid-hline g 2 0 main-w rule bg)
        (dolist (item lines)
          (destructuring-bind (pfx col ln is-in) item
            (if is-in
                (grid-put g y 2 ln cyan bg +attr-bold+ (- main-w 3))
                (progn
                  (grid-put g y 2 pfx dim bg)
                  (grid-put g y 4 ln col bg 0 (- main-w 5))))
            (incf y)))))
    ;; Input line with persistent glish cwd prompt
    (let* ((iy (- rows 2))
           (prompt (format nil "~A λ> " (glish-cwd-short 18)))
           (plen (length prompt)))
      (grid-hline g (1- iy) 0 main-w rule bg)
      (grid-put g iy 2 prompt cyan bg +attr-bold+)
      (grid-put g iy (+ 2 plen) (app-repl-input app) fg-s bg 0 (max 4 (- main-w plen 3)))
      (unless (app-interactor-open app)
        (setf (cell-grid-cursor-x g) (min (1- main-w) (+ 2 plen (length (app-repl-input app))))
              (cell-grid-cursor-y g) iy
              (cell-grid-cursor-visible g) t)))
    ;; Right CLOS Inspector
    (when insp
      (let ((ix main-w)
            (iw (- cols main-w)))
        (grid-vline g ix 1 (1- rows) rule bg)
        (grid-fill-rect g 1 (1+ ix) (- rows 2) (1- iw) bg2 fg)
        (grid-put g 1 (+ ix 2) "INSPECT *CURRENT*  [Tab]" dim bg2 +attr-bold+ (- iw 3))
        (grid-hline g 2 (1+ ix) (1- iw) rule bg2)
        (let* ((a (current-agent app))
               (gx (app-gx app))
               (gx-lbl (if (gx-configured-p gx) (gx-client-label gx) "unconfigured"))
               (slots
                 (if a
                     (list (cons "CLASS" "SIDE2-AGENT")
                           (cons "SESSION-ID" (format nil "#~D" (agent-session-id a)))
                           (cons "HARNESS" (agent-harness a))
                           (cons "HOST" (agent-host a))
                           (cons "SPACE" (agent-space-name a))
                           (cons "TITLE" (agent-title a))
                           (cons "PANE-NAME" (if (> (length (agent-pane-name a)) 0) (agent-pane-name a) "-"))
                           (cons "STATE" (string-upcase (agent-state a)))
                           (cons "PTY" (format nil "~Dx~D" (agent-cols a) (agent-rows a)))
                           (cons "GENERIX" gx-lbl)
                           (cons "TX-TURNS" (format nil "~D" (length (agent-tx-turns a))))
                           (cons "HEAP-MB" (format nil "~,1F MiB" (/ (sb-kernel:dynamic-usage) 1048576.0))))
                     (list (cons "CLASS" "CADRLET-APP")
                           (cons "GENERIX" gx-lbl)
                           (cons "THEME" (symbol-name (app-theme app)))
                           (cons "HEAP-MB" (format nil "~,1F MiB" (/ (sb-kernel:dynamic-usage) 1048576.0)))))))
          (loop for (k . v) in slots for i from 0
                for sy = (+ 4 (* i 2))
                while (< sy (1- rows)) do
                  (grid-put g sy (+ ix 2) k cyan bg2 +attr-bold+ 12)
                  (grid-put g sy (+ ix 15) v fg bg2 0 (- iw 16))))))))

;;; ============================================================================
;;; Room F5: Direct Switchyard Notes + Offline Local Scratchpad
;;; ============================================================================

(defun notebook-entries-count (app)
  (1+ (length (sy-store-notes (app-sy app)))))

;;; ============================================================================
;;; F5 Notebook Minimal Vim Modal Helpers
;;; ============================================================================

(defun note-ensure-nonempty! (app)
  "Guarantee note-lines has at least one string and note-row is in bounds."
  (when (null (app-note-lines app))
    (setf (app-note-lines app) (list "")))
  (let ((n (length (app-note-lines app))))
    (setf (app-note-row app) (max 0 (min (1- n) (app-note-row app))))))

(defun note-clamp-col! (app &optional insert-p)
  "Clamp note-col to valid range for current line (allowing len in INSERT, max(0, len-1) in NORMAL/VISUAL)."
  (note-ensure-nonempty! app)
  (let* ((cur (nth (app-note-row app) (app-note-lines app)))
         (len (length cur))
         (max-c (if insert-p len (max 0 (1- len)))))
    (setf (app-note-col app) (max 0 (min max-c (app-note-col app))))))

(defun note-push-undo! (app)
  "Snapshot current note buffer + cursor onto undo stack (capped at 64 snapshots)."
  (note-ensure-nonempty! app)
  (let* ((snap (list (mapcar #'copy-seq (app-note-lines app))
                     (app-note-row app)
                     (app-note-col app)))
         (stk (cons snap (app-note-undo-stack app))))
    (setf (app-note-undo-stack app)
          (if (> (length stk) 64) (subseq stk 0 64) stk))))

(defun note-pop-undo! (app)
  "Restore most recent undo snapshot, if any."
  (let ((stk (app-note-undo-stack app)))
    (if (null stk)
        (setf (app-note-status app) "already at oldest change"
              (app-dirty app) t)
        (destructuring-bind (lines r c) (car stk)
          (setf (app-note-undo-stack app) (cdr stk)
                (app-note-lines app) (or (mapcar #'copy-seq lines) (list ""))
                (app-note-row app) r
                (app-note-col app) c
                (app-note-dirty app) t
                (app-note-status app) "undo"
                (app-dirty app) t)
          (note-clamp-col! app nil)))))

(defun note-first-nonblank-col (line)
  (let ((pos (position-if-not (lambda (ch) (or (char= ch #\Space) (char= ch #\Tab))) line)))
    (or pos 0)))

(defun %note-word-char-p (ch)
  (or (alphanumericp ch) (char= ch #\_)))

(defun %note-space-p (ch)
  (or (char= ch #\Space) (char= ch #\Tab)))

(defun note-move-word-forward! (app)
  "Vim 'w' motion: advance to start of next word."
  (note-ensure-nonempty! app)
  (let* ((lines (app-note-lines app))
         (nlines (length lines))
         (r (app-note-row app))
         (c (app-note-col app))
         (cur (nth r lines))
         (len (length cur)))
    (cond
      ((< c len)
       (let ((ch (char cur c)))
         (cond
           ((%note-word-char-p ch)
            (loop while (and (< c len) (%note-word-char-p (char cur c))) do (incf c)))
           ((not (%note-space-p ch))
            (loop while (and (< c len)
                             (not (%note-word-char-p (char cur c)))
                             (not (%note-space-p (char cur c))))
                  do (incf c))))
         (loop while (and (< c len) (%note-space-p (char cur c))) do (incf c))
         (if (< c len)
             (setf (app-note-col app) c)
             (if (< (1+ r) nlines)
                 (let ((nxt (nth (1+ r) lines)))
                   (setf (app-note-row app) (1+ r)
                         (app-note-col app) (note-first-nonblank-col nxt)))
                 (setf (app-note-col app) (max 0 (1- len)))))))
      ((< (1+ r) nlines)
       (let ((nxt (nth (1+ r) lines)))
         (setf (app-note-row app) (1+ r)
               (app-note-col app) (note-first-nonblank-col nxt)))))
    (note-clamp-col! app nil)
    (setf (app-dirty app) t)))

(defun note-move-word-backward! (app)
  "Vim 'b' motion: move backward to start of previous word."
  (note-ensure-nonempty! app)
  (let* ((lines (app-note-lines app))
         (r (app-note-row app))
         (c (app-note-col app)))
    ;; Step left one position (wrapping to end of previous line if at col 0)
    (cond
      ((> c 0) (decf c))
      ((> r 0)
       (decf r)
       (let ((plen (length (nth r lines))))
         (setf c (max 0 (1- plen)))))
      (t
       (setf (app-note-row app) 0 (app-note-col app) 0 (app-dirty app) t)
       (return-from note-move-word-backward!)))
    ;; Skip whitespace backward across lines
    (loop
      (let* ((ln (nth r lines))
             (len (length ln)))
        (when (zerop len)
          (if (> r 0)
              (progn (decf r) (setf c (max 0 (1- (length (nth r lines))))))
              (progn (setf c 0) (return))))
        (setf c (min c (max 0 (1- len))))
        (if (%note-space-p (char ln c))
            (cond
              ((> c 0) (decf c))
              ((> r 0) (decf r) (setf c (max 0 (1- (length (nth r lines))))))
              (t (return)))
            (return))))
    ;; Walk back to start of word or punct run
    (let* ((ln (nth r lines))
           (len (length ln)))
      (when (> len 0)
        (let ((word-p (%note-word-char-p (char ln c))))
          (if word-p
              (loop while (and (> c 0) (%note-word-char-p (char ln (1- c)))) do (decf c))
              (loop while (and (> c 0)
                               (not (%note-word-char-p (char ln (1- c))))
                               (not (%note-space-p (char ln (1- c)))))
                    do (decf c))))))
    (setf (app-note-row app) r
          (app-note-col app) c
          (app-dirty app) t)
    (note-clamp-col! app nil)))

(defun note-visual-bounds (app)
  "Return normalized (values r0 c0 r1 c1) for active :visual or :vline selection."
  (note-ensure-nonempty! app)
  (let* ((lines (app-note-lines app))
         (n (length lines))
         (sr (max 0 (min (1- n) (app-note-vis-start-row app))))
         (sc (app-note-vis-start-col app))
         (cr (app-note-row app))
         (cc (app-note-col app)))
    (if (eq (app-note-vim-mode app) :vline)
        (let ((r0 (min sr cr))
              (r1 (max sr cr)))
          (values r0 0 r1 (length (nth r1 lines))))
        (if (or (< sr cr) (and (= sr cr) (<= sc cc)))
            (values sr sc cr cc)
            (values cr cc sr sc)))))

(defun note-apply-motion! (app key page)
  "Apply a Vim motion key in :normal, :visual, or :vline mode. Returns T if handled."
  (note-ensure-nonempty! app)
  (let* ((lines (app-note-lines app))
         (n (length lines))
         (r (app-note-row app))
         (c (app-note-col app))
         (cur (nth r lines)))
    (cond
      ((or (eql key #\h) (eq key :left))
       (when (> c 0) (setf (app-note-col app) (1- c) (app-dirty app) t))
       t)
      ((or (eql key #\l) (eq key :right))
       (when (< (1+ c) (length cur)) (setf (app-note-col app) (1+ c) (app-dirty app) t))
       t)
      ((or (eql key #\j) (eq key :down))
       (when (< (1+ r) n)
         (setf (app-note-row app) (1+ r) (app-dirty app) t)
         (note-clamp-col! app nil))
       t)
      ((or (eql key #\k) (eq key :up))
       (when (> r 0)
         (setf (app-note-row app) (1- r) (app-dirty app) t)
         (note-clamp-col! app nil))
       t)
      ((or (eql key #\0) (eq key :home))
       (setf (app-note-col app) 0 (app-dirty app) t)
       t)
      ((eql key #\^)
       (setf (app-note-col app) (note-first-nonblank-col cur) (app-dirty app) t)
       t)
      ((or (eql key #\$) (eq key :end))
       (setf (app-note-col app) (max 0 (1- (length cur))) (app-dirty app) t)
       t)
      ((eql key #\w)
       (note-move-word-forward! app)
       t)
      ((eql key #\b)
       (note-move-word-backward! app)
       t)
      ((eql key #\G)
       (setf (app-note-row app) (max 0 (1- n)) (app-note-col app) 0 (app-dirty app) t)
       (note-clamp-col! app nil)
       t)
      ((eq key :pgup)
       (setf (app-note-row app) (max 0 (- r page)) (app-dirty app) t)
       (note-clamp-col! app nil)
       t)
      ((eq key :pgdn)
       (setf (app-note-row app) (min (1- n) (+ r page)) (app-dirty app) t)
       (note-clamp-col! app nil)
       t)
      (t nil))))

(defun note-paste! (app &key before)
  "Paste note-yank-buf linewise (below/above) or characterwise (after/before)."
  (note-ensure-nonempty! app)
  (let ((ybuf (app-note-yank-buf app))
        (linewise (app-note-yank-linewise app))
        (lines (app-note-lines app))
        (r (app-note-row app))
        (c (app-note-col app)))
    (cond
      ((and linewise (listp ybuf) ybuf)
       (note-push-undo! app)
       (let* ((copies (mapcar #'copy-seq ybuf))
              (ins-at (if before r (1+ r))))
         (setf (app-note-lines app)
               (append (subseq lines 0 ins-at) copies (nthcdr ins-at lines))
               (app-note-row app) ins-at
               (app-note-col app) 0
               (app-note-dirty app) t
               (app-dirty app) t)
         (note-clamp-col! app nil)))
      ((and (not linewise) (stringp ybuf) (> (length ybuf) 0))
       (note-push-undo! app)
       (let* ((cur (nth r lines))
              (len (length cur))
              (ins-c (if before
                         (min len c)
                         (if (zerop len) 0 (min len (1+ c)))))
              (head (subseq cur 0 ins-c))
              (tail (subseq cur ins-c))
              (parts (split-lines-lf ybuf)))
         (if (= (length parts) 1)
             (let ((p0 (first parts)))
               (setf (nth r lines) (concatenate 'string head p0 tail)
                     (app-note-col app) (max 0 (+ ins-c (length p0) -1))
                     (app-note-dirty app) t
                     (app-dirty app) t))
             (let* ((first-ln (concatenate 'string head (first parts)))
                    (mid-lns (butlast (rest parts)))
                    (last-part (car (last parts)))
                    (last-ln (concatenate 'string last-part tail))
                    (inserted (append (list first-ln) mid-lns (list last-ln))))
               (setf (app-note-lines app)
                     (append (subseq lines 0 r) inserted (nthcdr (1+ r) lines))
                     (app-note-row app) (+ r (1- (length inserted)))
                     (app-note-col app) (max 0 (1- (length last-part)))
                     (app-note-dirty app) t
                     (app-dirty app) t)))
         (note-clamp-col! app nil))))))

(defun note-leave-editor! (app)
  "Leave F5 NOTE editor cleanly: switch to notes sidebar if visible, else return to Desk."
  (setf (app-note-vim-mode app) :normal
        (app-note-pending-key app) nil
        (app-note-ex-buf app) "")
  (if (app-note-sidebar app)
      (setf (app-note-focus app) :list (app-dirty app) t)
      (switch-room app :desk)))

(defun note-exec-ex-command! (app raw-cmd)
  "Execute minimal Vim Ex command (:w, :q, :q!, :wq, :x)."
  (let ((cmd (string-trim '(#\Space #\Tab) raw-cmd)))
    (setf (app-note-vim-mode app) :normal
          (app-note-pending-key app) nil
          (app-note-ex-buf app) ""
          (app-dirty app) t)
    (cond
      ((zerop (length cmd)) nil)
      ((string= cmd "w")
       (save-notebook app))
      ((string= cmd "q")
       (if (app-note-dirty app)
           (setf (app-note-status app) "; unsaved changes (use :w or :q!)"
                 (app-last-echo app) "; unsaved changes (use :w or :q!)")
           (note-leave-editor! app)))
      ((string= cmd "q!")
       (let ((*discard-note* t))
         (if (eq (app-note-source app) :switchyard)
             (open-sy-note-into-app app (app-note-id app) (lambda () (note-leave-editor! app)))
             (progn
               (load-notebook app)
               (unless (app-note-dirty app) (note-leave-editor! app))))))
      ((or (string= cmd "wq") (string= cmd "x"))
       (save-notebook app (lambda () (note-leave-editor! app))))
      ((or (and (>= (length cmd) 2) (string= cmd "e " :end1 2))
           (and (>= (length cmd) 5) (string= cmd "edit " :end1 5)))
       (let ((target (string-trim '(#\Space #\Tab)
                                  (subseq cmd (if (string= cmd "e " :end1 2) 2 5)))))
         (if (plusp (length target))
             (open-local-file-into-app app target)
             (setf (app-note-status app) "Usage: :e <path>"))))
      (t
       (setf (app-note-status app) (format nil "E492: Not an editor command: :~A" cmd)
             (app-last-echo app) (format nil "; unknown :~A" cmd))))))

(defun note-yank-or-delete-visual! (app &key delete-p)
  "Yank (and optionally delete) active :visual or :vline selection and return to :normal."
  (note-ensure-nonempty! app)
  (multiple-value-bind (r0 c0 r1 c1) (note-visual-bounds app)
    (let* ((lines (app-note-lines app))
           (mode (app-note-vim-mode app)))
      (if (eq mode :vline)
          (let ((selected (loop for line in (nthcdr r0 lines)
                                repeat (1+ (- r1 r0)) collect (copy-seq line))))
            (setf (app-note-yank-buf app) selected
                  (app-note-yank-linewise app) t)
            (when delete-p
              (note-push-undo! app)
              (let ((remaining (append (subseq lines 0 r0) (nthcdr (1+ r1) lines))))
                (setf (app-note-lines app) (or remaining (list ""))
                      (app-note-dirty app) t)))
            (setf (app-note-row app) (min r0 (1- (length (app-note-lines app))))
                  (app-note-col app) 0
                  (app-note-vim-mode app) :normal
                  (app-note-pending-key app) nil
                  (app-note-status app) (format nil "~D line~P ~A"
                                                (length selected) (length selected)
                                                (if delete-p "deleted" "yanked"))
                  (app-dirty app) t)
            (note-clamp-col! app nil))
          ;; Characterwise :visual
          (let* ((l0 (nth r0 lines))
                 (l1 (nth r1 lines))
                 (sc0 (max 0 (min (length l0) c0)))
                 (ec1 (max 0 (min (length l1) (1+ c1))))
                 (yanked
                   (if (= r0 r1)
                       (subseq l0 sc0 (max sc0 ec1))
                       (with-output-to-string (out)
                         (write-string l0 out :start sc0)
                         (loop for line in (nthcdr (1+ r0) lines)
                               repeat (- r1 r0 1) do
                                 (write-char #\Newline out)
                                 (write-string line out))
                         (write-char #\Newline out)
                         (write-string l1 out :end ec1)))))
            (setf (app-note-yank-buf app) yanked
                  (app-note-yank-linewise app) nil)
            (when delete-p
              (note-push-undo! app)
              (let* ((merged (concatenate 'string (subseq l0 0 sc0) (subseq l1 ec1)))
                     (new-lines (append (subseq lines 0 r0)
                                        (list merged)
                                        (nthcdr (1+ r1) lines))))
                (setf (app-note-lines app) (or new-lines (list ""))
                      (app-note-dirty app) t)))
            (setf (app-note-row app) (min r0 (1- (length (app-note-lines app))))
                  (app-note-col app) sc0
                  (app-note-vim-mode app) :normal
                  (app-note-pending-key app) nil
                  (app-note-status app) (if delete-p "deleted selection" "yanked selection")
                  (app-dirty app) t)
            (note-clamp-col! app nil))))))

(defun handle-notebook-editor-key (app key page)
  "Handle Vim modal keys (:normal, :insert, :visual, :vline, :ex) in F5 NOTE editor."
  (note-ensure-nonempty! app)
  (let* ((mode (or (app-note-vim-mode app) :normal))
         (lines (app-note-lines app))
         (r (app-note-row app))
         (c (app-note-col app))
         (cur (nth r lines)))
    (case mode
      ;; --- Ex command prompt (:w, :q, :q!, :wq, :x) ---
      (:ex
       (cond
         ((eq key :esc)
          (setf (app-note-vim-mode app) :normal
                (app-note-ex-buf app) ""
                (app-dirty app) t))
         ((eq key :enter)
          (note-exec-ex-command! app (app-note-ex-buf app)))
         ((eq key :backspace)
          (let ((buf (app-note-ex-buf app)))
            (if (> (length buf) 0)
                (setf (app-note-ex-buf app) (subseq buf 0 (1- (length buf)))
                      (app-dirty app) t)
                (setf (app-note-vim-mode app) :normal
                      (app-dirty app) t))))
         ((characterp key)
          (setf (app-note-ex-buf app)
                (concatenate 'string (app-note-ex-buf app) (string key))
                (app-dirty app) t))))

      ;; --- INSERT mode ---
      (:insert
       (cond
         ((eq key :esc)
          (setf (app-note-vim-mode app) :normal
                (app-note-pending-key app) nil
                (app-note-col app) (max 0 (min (max 0 (1- (length cur)))
                                               (if (> c 0) (1- c) 0)))
                (app-dirty app) t))
         ((eq key :up)
          (when (> r 0)
            (setf (app-note-row app) (1- r)
                  (app-note-col app) (min c (length (nth (1- r) lines)))
                  (app-dirty app) t)))
         ((eq key :down)
          (when (< (1+ r) (length lines))
            (setf (app-note-row app) (1+ r)
                  (app-note-col app) (min c (length (nth (1+ r) lines)))
                  (app-dirty app) t)))
         ((eq key :pgup)
          (let ((nr (max 0 (- r page))))
            (setf (app-note-row app) nr
                  (app-note-col app) (min c (length (nth nr lines)))
                  (app-dirty app) t)))
         ((eq key :pgdn)
          (let ((nr (min (1- (length lines)) (+ r page))))
            (setf (app-note-row app) nr
                  (app-note-col app) (min c (length (nth nr lines)))
                  (app-dirty app) t)))
         ((eq key :home)  (setf (app-note-col app) 0 (app-dirty app) t))
         ((eq key :end)   (setf (app-note-col app) (length cur) (app-dirty app) t))
         ((eq key :left)  (when (> c 0) (setf (app-note-col app) (1- c) (app-dirty app) t)))
         ((eq key :right) (when (< c (length cur)) (setf (app-note-col app) (1+ c) (app-dirty app) t)))
         ((eq key :tab)
          (setf (nth r lines) (concatenate 'string (subseq cur 0 c) "  " (subseq cur c))
                (app-note-col app) (+ c 2)
                (app-note-dirty app) t
                (app-dirty app) t))
         ((eq key :enter)
          (let ((head (subseq cur 0 c))
                (tail (subseq cur c)))
            (setf (nth r lines) head
                  (app-note-lines app) (append (subseq lines 0 (1+ r)) (list tail) (nthcdr (1+ r) lines))
                  (app-note-row app) (1+ r)
                  (app-note-col app) 0
                  (app-note-dirty app) t
                  (app-dirty app) t)))
         ((eq key :backspace)
          (cond
            ((> c 0)
             (setf (nth r lines) (concatenate 'string (subseq cur 0 (1- c)) (subseq cur c))
                   (app-note-col app) (1- c)
                   (app-note-dirty app) t (app-dirty app) t))
            ((> r 0)
             (let* ((prev (nth (1- r) lines))
                    (new-c (length prev)))
               (setf (nth (1- r) lines) (concatenate 'string prev cur)
                     (app-note-lines app) (append (subseq lines 0 r) (nthcdr (1+ r) lines))
                     (app-note-row app) (1- r)
                     (app-note-col app) new-c
                     (app-note-dirty app) t (app-dirty app) t)))))
         ((eq key :delete)
          (cond
            ((< c (length cur))
             (setf (nth r lines) (concatenate 'string (subseq cur 0 c) (subseq cur (1+ c)))
                   (app-note-dirty app) t (app-dirty app) t))
            ((< (1+ r) (length lines))
             (let ((nxt (nth (1+ r) lines)))
               (setf (nth r lines) (concatenate 'string cur nxt)
                     (app-note-lines app) (append (subseq lines 0 (1+ r)) (nthcdr (+ r 2) lines))
                     (app-note-dirty app) t (app-dirty app) t)))))
         ((characterp key)
          (setf (nth r lines) (concatenate 'string (subseq cur 0 c) (string key) (subseq cur c))
                (app-note-col app) (1+ c)
                (app-note-dirty app) t (app-dirty app) t))))

      ;; --- VISUAL & V-LINE modes ---
      ((:visual :vline)
       (let ((pend (app-note-pending-key app)))
         (when pend
           (setf (app-note-pending-key app) nil (app-dirty app) t)
           (when (and (eql pend #\g) (eql key #\g))
             (setf (app-note-row app) 0 (app-note-col app) 0 (app-dirty app) t)
             (note-clamp-col! app nil))
           (return-from handle-notebook-editor-key)))
       (cond
         ((eq key :esc)
          (setf (app-note-vim-mode app) :normal (app-note-pending-key app) nil (app-dirty app) t))
         ((eql key #\v)
          (setf (app-note-vim-mode app) (if (eq mode :visual) :normal :visual)
                (app-dirty app) t))
         ((eql key #\V)
          (setf (app-note-vim-mode app) (if (eq mode :vline) :normal :vline)
                (app-dirty app) t))
         ((eql key #\g)
          (setf (app-note-pending-key app) #\g (app-dirty app) t))
         ((or (eql key #\d) (eql key #\x) (eq key :delete))
          (note-yank-or-delete-visual! app :delete-p t))
         ((eql key #\y)
          (note-yank-or-delete-visual! app :delete-p nil))
         (t
          (note-apply-motion! app key page))))

      ;; --- NORMAL mode ---
      (otherwise
       (let ((pend (app-note-pending-key app)))
         (when pend
           (setf (app-note-pending-key app) nil (app-dirty app) t)
           (cond
             ((and (eql pend #\g) (eql key #\g))
              (setf (app-note-row app) 0 (app-note-col app) 0 (app-dirty app) t)
              (note-clamp-col! app nil))
             ((and (eql pend #\d) (eql key #\d))
              (note-push-undo! app)
              (setf (app-note-yank-buf app) (list (copy-seq cur))
                    (app-note-yank-linewise app) t)
              (let ((rem (append (subseq lines 0 r) (nthcdr (1+ r) lines))))
                (setf (app-note-lines app) (or rem (list ""))
                      (app-note-row app) (min r (1- (length (or rem (list "")))))
                      (app-note-col app) 0
                      (app-note-dirty app) t
                      (app-note-status app) "1 line deleted"
                      (app-dirty app) t)
                (note-clamp-col! app nil)))
             ((and (eql pend #\y) (eql key #\y))
              (setf (app-note-yank-buf app) (list (copy-seq cur))
                    (app-note-yank-linewise app) t
                    (app-note-status app) "1 line yanked"
                    (app-dirty app) t)))
           (return-from handle-notebook-editor-key)))
       (cond
         ((note-apply-motion! app key page) nil)
         ((member key '(#\g #\d #\y))
          (setf (app-note-pending-key app) key (app-dirty app) t))
         ((eql key #\i)
          (note-push-undo! app)
          (setf (app-note-vim-mode app) :insert (app-dirty app) t))
         ((eql key #\a)
          (note-push-undo! app)
          (setf (app-note-col app) (if (zerop (length cur)) 0 (min (length cur) (1+ c)))
                (app-note-vim-mode app) :insert
                (app-dirty app) t))
         ((eql key #\I)
          (note-push-undo! app)
          (setf (app-note-col app) (note-first-nonblank-col cur)
                (app-note-vim-mode app) :insert
                (app-dirty app) t))
         ((eql key #\A)
          (note-push-undo! app)
          (setf (app-note-col app) (length cur)
                (app-note-vim-mode app) :insert
                (app-dirty app) t))
         ((eql key #\o)
          (note-push-undo! app)
          (setf (app-note-lines app) (append (subseq lines 0 (1+ r)) (list "") (nthcdr (1+ r) lines))
                (app-note-row app) (1+ r)
                (app-note-col app) 0
                (app-note-dirty app) t
                (app-note-vim-mode app) :insert
                (app-dirty app) t))
         ((eql key #\O)
          (note-push-undo! app)
          (setf (app-note-lines app) (append (subseq lines 0 r) (list "") (nthcdr r lines))
                (app-note-row app) r
                (app-note-col app) 0
                (app-note-dirty app) t
                (app-note-vim-mode app) :insert
                (app-dirty app) t))
         ((or (eql key #\x) (eq key :delete))
          (when (and (> (length cur) 0) (< c (length cur)))
            (note-push-undo! app)
            (setf (app-note-yank-buf app) (subseq cur c (1+ c))
                  (app-note-yank-linewise app) nil
                  (nth r lines) (concatenate 'string (subseq cur 0 c) (subseq cur (1+ c)))
                  (app-note-dirty app) t
                  (app-dirty app) t)
            (note-clamp-col! app nil)))
         ((eql key #\p)
          (note-paste! app :before nil))
         ((eql key #\P)
          (note-paste! app :before t))
         ((eql key #\u)
          (note-pop-undo! app))
         ((eql key #\v)
          (setf (app-note-vim-mode app) :visual
                (app-note-vis-start-row app) r
                (app-note-vis-start-col app) c
                (app-dirty app) t))
         ((eql key #\V)
          (setf (app-note-vim-mode app) :vline
                (app-note-vis-start-row app) r
                (app-note-vis-start-col app) c
                (app-dirty app) t))
         ((eql key #\:)
          (setf (app-note-vim-mode app) :ex
                (app-note-ex-buf app) ""
                (app-dirty app) t))
         ((eq key :esc)
          (setf (app-note-pending-key app) nil (app-dirty app) t)))))))

(defun render-notebook (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (bar-bg (theme-color th :bar))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber))
         (green (theme-color th :green))
         (tag-fg (theme-color th :tag-fg))
         (sy (app-sy app))
         (notes (sy-store-notes sy))
         (show-side (and (app-note-sidebar app) (>= cols 76)))
         (split (if show-side (max 26 (min 34 (floor (* cols 28) 100))) 0))
         (focus-list (and show-side (eq (app-note-focus app) :list)))
         (vmode (or (app-note-vim-mode app) :normal)))
    ;; Left sidebar: Switchyard Notes OR Local File Browser ([f] toggle)
    (when show-side
      (let ((files-mode (eq (app-note-sidebar-mode app) :files)))
        (grid-vline g split 1 (1- rows) rule bg)
        (if files-mode
            (progn
              (unless (app-files-dir app) (refresh-local-files! app))
              (grid-put g 1 2
                        (format nil "FILES · ~A" (%entry-basename (or (app-files-dir app) "/")))
                        (if focus-list cyan dim) bg +attr-bold+ (max 4 (- split 12)))
              (grid-put g 1 (- split 9) "[f]Note" amber bg +attr-bold+)
              (add-hitbox! app 1 (- split 9) (1- split) :note-sidebar-toggle))
            (progn
              (grid-put g 1 2
                        (format nil "NOTES (~D)" (length notes))
                        (if focus-list cyan dim) bg +attr-bold+ (max 4 (- split 12)))
              (grid-put g 1 (- split 9) "[f]File" amber bg +attr-bold+)
              (add-hitbox! app 1 (- split 9) (1- split) :note-sidebar-toggle)))
        (grid-hline g 2 1 (1- split) rule bg)
        (if files-mode
            (let* ((entries (app-files-entries app))
                   (total (length entries))
                   (avail (max 1 (- rows 5)))
                   (fidx (if (plusp total) (max 0 (min (1- total) (app-files-idx app))) 0))
                   (start (max 0 (- fidx (max 0 (1- avail)))))
                   (cur-path (when (and (eq (app-note-source app) :local) (app-note-path app))
                               (string-right-trim "/" (namestring (app-note-path app))))))
              (setf (app-files-idx app) fidx)
              (if (zerop total)
                  (grid-put g 3 2 "(empty directory)" dim bg 0 (- split 3))
                  (loop for i below avail
                        for abs-i = (+ start i)
                        for y = (+ 3 i)
                        while (< abs-i total) do
                          (let* ((ent (nth abs-i entries))
                                 (dir-p (getf ent :dir-p))
                                 (epath (getf ent :path))
                                 (is-sel (= abs-i fidx))
                                 (is-open (and (not dir-p) cur-path (string= cur-path epath)))
                                 (rbg (if is-sel (if focus-list sel-bg bg2) bg))
                                 (lbl (if dir-p
                                          (concatenate 'string (getf ent :name) "/")
                                          (getf ent :name))))
                            (grid-fill g y 1 (1- split) rbg fg)
                            (add-hitbox! app y 1 split (list :file-idx abs-i))
                            (grid-put g y 2 (if is-open "●" (if dir-p "▸" " "))
                                      (if is-open green (if dir-p amber (if is-sel cyan dim))) rbg +attr-bold+)
                            (grid-put g y 4 lbl
                                      (cond
                                        ((and is-sel focus-list) cyan)
                                        (dir-p amber)
                                        (is-open fg-s)
                                        (t fg))
                                      rbg (if (or is-sel is-open dir-p) +attr-bold+ 0) (- split 5)))))
              (grid-put g (- rows 2) 2
                        (if focus-list "Enter open  h up  . dot  f notes" "Tab list  Ctrl+B hide")
                        dim bg 0 (- split 3)))
            (let* ((total (1+ (length notes)))
                   (avail (max 1 (- rows 5)))
                   (lidx (max 0 (min (1- total) (app-note-list-idx app))))
                   (start (max 0 (- lidx (max 0 (1- avail))))))
              (setf (app-note-list-idx app) lidx)
              (loop for i below avail
                    for abs-i = (+ start i)
                    for y = (+ 3 i)
                    while (< abs-i total) do
                      (let* ((is-sel (= abs-i lidx))
                             (is-open (if (zerop abs-i)
                                          (eq (app-note-source app) :local)
                                          (and (eq (app-note-source app) :switchyard)
                                               (string= (or (app-note-id app) "")
                                                        (sy-note-id (nth (1- abs-i) notes))))))
                             (rbg (if is-sel (if focus-list sel-bg bg2) bg))
                             (lbl (if (zerop abs-i)
                                      "[local] cadrlet.md"
                                      (sy-note-title (nth (1- abs-i) notes)))))
                        (grid-fill g y 1 (1- split) rbg fg)
                        (add-hitbox! app y 1 split (list :note-idx abs-i))
                        (grid-put g y 2 (if is-open "●" (if is-sel "▸" " "))
                                  (if is-open green (if is-sel cyan dim)) rbg +attr-bold+)
                        (grid-put g y 4 lbl
                                  (if is-sel (if focus-list cyan fg-s) (if is-open fg-s fg))
                                  rbg (if (or is-sel is-open) +attr-bold+ 0) (- split 5))))
              (grid-put g (- rows 2) 2
                        (if focus-list "Enter open  n new  f files  r sync" "Tab list  Ctrl+B hide")
                        dim bg 0 (- split 3))))))

    ;; Right (or full-width) Vim Modal Markdown Editor pane
    (multiple-value-bind (badge-lbl badge-bg)
        (case vmode
          (:insert (values " INSERT " green))
          (:visual (values " VISUAL " amber))
          (:vline  (values " V-LINE " amber))
          (:ex     (values " :CMD "   fg-s))
          (otherwise (values " NORMAL " cyan)))
      (let* ((ex (if show-side (+ split 2) 2))
             (ew (max 8 (- cols ex 1)))
             (src-tag (if (eq (app-note-source app) :switchyard)
                          (format nil "SY:~A" (app-note-id app))
                          "LOCAL"))
             (hdr (format nil "~A · ~A~A~@[ · ~A~]"
                          src-tag
                          (or (app-note-title app) "untitled")
                          (if (app-note-dirty app) " [mod]" "")
                          (app-note-status app)))
             (badge-w (length badge-lbl)))
        ;; Header row: color-coded Vim mode badge + document header
        (grid-put g 1 ex badge-lbl tag-fg badge-bg +attr-bold+)
        (grid-put g 1 (+ ex badge-w 1) hdr (if (app-note-dirty app) amber cyan) bg +attr-bold+
                  (max 4 (- ew badge-w 1)))
        (grid-hline g 2 (if show-side (1+ split) 0) (if show-side (- cols split 1) cols) rule bg)
        ;; Text body with visual selection highlighting
        (note-ensure-nonempty! app)
        (let* ((lines (app-note-lines app))
               (avail (max 1 (- rows 5)))
               (start (max 0 (- (app-note-row app) (max 0 (- avail 4)))))
               (in-vis (and (not focus-list) (member vmode '(:visual :vline)))))
          (multiple-value-bind (vr0 vc0 vr1 vc1)
              (if in-vis (note-visual-bounds app) (values -1 0 -1 0))
            (loop for ln in (nthcdr start lines)
                  for li from start
                  for y from 3
                  repeat avail do
                    (cond
                      ((and in-vis (>= li vr0) (<= li vr1) (eq vmode :vline))
                       (grid-fill g y ex ew sel-bg fg-s)
                       (grid-put g y ex ln fg-s sel-bg 0 ew))
                      ((and in-vis (>= li vr0) (<= li vr1) (eq vmode :visual))
                       (let* ((llen (length ln))
                              (s0 (if (= li vr0) (min llen vc0) 0))
                              (s1 (if (= li vr1) (min llen (1+ vc1)) llen)))
                         (when (> s0 0)
                           (grid-put g y ex (subseq ln 0 s0) fg-s bg 0 (min ew s0)))
                         (if (> s1 s0)
                             (when (< s0 ew)
                               (grid-put g y (+ ex s0) (subseq ln s0 s1)
                                         fg-s sel-bg +attr-bold+ (min (- ew s0) (- s1 s0))))
                             (when (< s0 ew)
                               (grid-fill g y (+ ex s0) 1 sel-bg fg-s)))
                         (when (and (< s1 llen) (< s1 ew))
                           (grid-put g y (+ ex s1) (subseq ln s1) fg-s bg 0 (- ew s1)))))
                      (t
                       (grid-put g y ex ln fg-s bg 0 ew)))))
          ;; Footer row (rows - 2): Ex command prompt OR Vim mode status & hints
          (let ((fy (- rows 2)))
            (grid-fill g fy (if show-side (1+ split) 0) (if show-side (- cols split 1) cols) bar-bg fg)
            (if (and (not focus-list) (eq vmode :ex))
                (let ((ex-str (format nil ":~A" (app-note-ex-buf app))))
                  (grid-put g fy ex ex-str fg-s bar-bg +attr-bold+ ew)
                  (when (and (not (app-interactor-open app)) (not (app-fuzzy-open app)))
                    (setf (cell-grid-cursor-x g) (min (- cols 2) (+ ex (length ex-str)))
                          (cell-grid-cursor-y g) fy
                          (cell-grid-cursor-visible g) t)))
                (let* ((pend (app-note-pending-key app))
                       (pos-str (format nil "Ln ~D,Col ~D~@[ [~C]~]"
                                        (1+ (app-note-row app)) (1+ (app-note-col app)) pend))
                       (hints (case vmode
                                (:insert "Esc normal  Ctrl+S save")
                                ((:visual :vline) "d del  y yank  Esc cancel")
                                (otherwise "i/a/o ins  v/V vis  dd/yy/p  u undo  :w/:q  Tab list"))))
                  (grid-put g fy ex badge-lbl tag-fg badge-bg +attr-bold+)
                  (grid-put g fy (+ ex badge-w 1) pos-str fg-s bar-bg 0 (max 4 (- ew badge-w 2)))
                  (let ((hx (- (+ ex ew) (length hints))))
                    (when (> hx (+ ex badge-w (length pos-str) 3))
                      (grid-put g fy hx hints dim bar-bg)))
                  (when (and (not focus-list) (not (app-interactor-open app)) (not (app-fuzzy-open app)))
                    (setf (cell-grid-cursor-x g) (min (- cols 2) (+ ex (app-note-col app)))
                          (cell-grid-cursor-y g) (+ 3 (- (app-note-row app) start))
                          (cell-grid-cursor-visible g) t))))))))))

;;; ============================================================================
;;; Room F6: Hardware Sensors & USB-Serial Field Console
;;; ============================================================================

(defun render-field (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (green (theme-color th :green))
         (amber (theme-color th :amber))
         (hw (app-hw app))
         (split (min 50 (floor cols 2))))
    (grid-vline g split 1 (1- rows) rule bg)
    (grid-put g 1 2 "HARDWARE & SYSTEM" cyan bg +attr-bold+ (- split 13))
    (grid-put g 1 (- split 11) "[w] Wi-Fi" amber bg +attr-bold+)
    (add-hitbox! app 1 (- split 11) (1- split) :wifi)
    (grid-hline g 2 1 (1- split) rule bg)
    (let ((y 4))
      (grid-put g y 2 (format nil "Load:      ~A   Temp: ~A~A~A"
                              (hw-snapshot-load-1m hw)
                              (if (hw-snapshot-cpu-temp-c hw)
                                  (format nil "~DC" (hw-snapshot-cpu-temp-c hw))
                                  "n/a")
                              (if (hw-snapshot-cpu-mhz hw)
                                  (format nil " · ~DMHz" (hw-snapshot-cpu-mhz hw))
                                  "")
                              (if (hw-snapshot-she-mode hw)
                                  (format nil " (~A)" (hw-snapshot-she-mode hw))
                                  ""))
                fg bg 0 (- split 3))
      (incf y)
      (when (app-hw-load-hist app)
        (grid-put g y 13 (sparkline-string (app-hw-load-hist app) 24) cyan bg 0 (- split 14)))
      (incf y)
      ;; Power profile selector ([p] cycle, [1/2/3] direct, clickable)
      (let* ((pp (hw-snapshot-power-profile hw))
             (sel-bg (theme-color th :sel)))
        (grid-put g y 2 "Profile:   " dim bg)
        (let ((px 13))
          (dolist (spec (list (list :cool     "1:COOL"  green)
                              (list :balanced "2:BAL"   cyan)
                              (list :turbo    "3:TURBO" amber)))
            (destructuring-bind (k lbl col) spec
              (let ((act (eq pp k))
                    (pw (+ (length lbl) 2)))
                (when (< (+ px pw) split)
                  (if act
                      (grid-put g y px (format nil "[~A]" lbl) col sel-bg +attr-bold+)
                      (grid-put g y px (format nil " ~A " lbl) dim bg))
                  (add-hitbox! app y px (+ px pw) (list :power k))
                  (incf px (1+ pw))))))
          (when (< (+ px 4) split)
            (grid-put g y px "[p]" dim bg)
            (add-hitbox! app y px (+ px 3) (list :power :cycle)))))
      (incf y 2)
      (let ((bp (hw-snapshot-bat-pct hw)))
        (grid-put g y 2 (format nil "Battery:   ~A (~A~A)"
                                (if bp (format nil "~D%" bp) "AC")
                                (hw-snapshot-bat-status hw)
                                (if (hw-snapshot-bat-watts hw)
                                    (format nil " · ~,1FW" (hw-snapshot-bat-watts hw))
                                    ""))
                  green bg 0 (- split 3))
        (incf y)
        (when bp (grid-put g y 2 (ascii-bar bp 20) cyan bg))
        (when (app-hw-watts-hist app)
          (grid-put g y 24 (sparkline-string (app-hw-watts-hist app) 18) amber bg 0 (- split 25)))
        (incf y 2))
      (let ((bl (hw-snapshot-backlight-pct hw)))
        (grid-put g y 2 (format nil "Backlight: ~4A" (if bl (format nil "~D%" bl) "n/a"))
                  fg bg 0 (- split 3))
        (grid-put g y 18 "[-]" amber bg +attr-bold+)
        (add-hitbox! app y 18 21 (list :bright -10))
        (grid-put g y 22 "[+]" green bg +attr-bold+)
        (add-hitbox! app y 22 25 (list :bright 10))
        (incf y)
        (when bl
          (grid-put g y 2 (ascii-bar bl 28) amber bg)
          (add-hitbox! app y 2 30 (list :bright-bar 2 28)))
        (incf y 2))
      ;; PipeWire Volume (LILAC OS via lilac-ctl audio)
      (let ((vol (hw-snapshot-audio-pct hw))
            (muted (hw-snapshot-audio-muted hw)))
        (when vol
          (grid-put g y 2 (format nil "Audio:     ~3D%~A" vol (if muted " [MUTE]" ""))
                    (if muted amber fg) bg 0 (- split 3))
          (grid-put g y 24 "[-]" amber bg +attr-bold+)
          (add-hitbox! app y 24 27 (list :vol -5))
          (grid-put g y 28 "[+]" green bg +attr-bold+)
          (add-hitbox! app y 28 31 (list :vol 5))
          (grid-put g y 32 "[m]" (if muted amber dim) bg +attr-bold+)
          (add-hitbox! app y 32 35 :vol-mute)
          (incf y 2)))
      ;; Live Touchpad / Mouse Sensitivity & Tap-to-Click (libcadrlet_input.so)
      (let* ((pspd (or (hw-snapshot-pointer-speed hw) 1.0))
             (ptap (hw-snapshot-pointer-tap hw))
             (ppct (round (* 100.0 (/ (- pspd 0.30) 7.70)))))
        (grid-put g y 2 (format nil "Pointer:   ~,2Fx" pspd) fg bg 0 (- split 3))
        (grid-put g y 18 "[<]" amber bg +attr-bold+)
        (add-hitbox! app y 18 21 (list :ptr-speed -0.40))
        (grid-put g y 22 "[>]" green bg +attr-bold+)
        (add-hitbox! app y 22 25 (list :ptr-speed 0.40))
        (let ((tlbl (format nil "Tap[T]:~A" (if ptap "ON" "OFF"))))
          (when (< (+ 27 (length tlbl)) split)
            (grid-put g y 27 tlbl (if ptap green dim) bg (if ptap +attr-bold+ 0))
            (add-hitbox! app y 27 (+ 27 (length tlbl)) :ptr-tap)))
        (incf y)
        (grid-put g y 2 (ascii-bar ppct 28) cyan bg)
        (add-hitbox! app y 2 30 (list :ptr-bar 2 28))
        (incf y 2))
      (let* ((mu (hw-snapshot-mem-used-mb hw))
             (mt (max 1 (hw-snapshot-mem-total-mb hw)))
             (mp (round (* 100.0 (/ mu mt)))))
        (grid-put g y 2 (format nil "RAM:       ~D / ~D MiB (~D%)" mu mt mp) fg bg 0 (- split 3))
        (incf y)
        (grid-put g y 2 (ascii-bar mp 28) cyan bg)
        (incf y 2))
      (grid-put g y 2 (format nil "zram: ~D/~DM · Heap: ~,1FM · ~A ~A"
                              (hw-snapshot-swap-used-mb hw) (hw-snapshot-swap-total-mb hw)
                              (/ (sb-kernel:dynamic-usage) 1048576.0)
                              (hw-snapshot-wifi-iface hw)
                              (if (hw-snapshot-wifi-dbm hw)
                                  (format nil "~DdBm" (hw-snapshot-wifi-dbm hw))
                                  (if (hw-snapshot-wifi-up hw) "UP" "n/a")))
                dim bg 0 (- split 3))
      (incf y)
      (when (app-hw-wifi-hist app)
        (grid-put g y 2 "Wi-Fi:     " dim bg)
        (grid-put g y 13 (sparkline-string (app-hw-wifi-hist app) 24) green bg 0 (- split 14))
        (incf y))
      (when (< y (1- rows))
        (let* ((m-str (format nil "Mouse[M]:~A" (if (app-mouse-enabled app) "ON" "OFF")))
               (f-str (format nil "FX[t]:~A" (symbol-name (app-transition-style app))))
               (b-str (format nil "Bell[b]:~A" (if (app-bell-enabled app) "ON" "OFF")))
               (mx 2)
               (fx (+ mx (length m-str) 2))
               (bx (+ fx (length f-str) 2)))
          (grid-put g y mx m-str (if (app-mouse-enabled app) green dim) bg (if (app-mouse-enabled app) +attr-bold+ 0))
          (add-hitbox! app y mx (+ mx (length m-str)) :toggle-mouse)
          (when (< (+ fx (length f-str)) split)
            (grid-put g y fx f-str cyan bg +attr-bold+)
            (add-hitbox! app y fx (+ fx (length f-str)) :cycle-fx))
          (when (< (+ bx (length b-str)) split)
            (grid-put g y bx b-str (if (app-bell-enabled app) amber dim) bg)
            (add-hitbox! app y bx (+ bx (length b-str)) :toggle-bell)))
        (incf y 2))
      ;; Switchyard AI Quotas (GET /api/ai-quota)
      (let* ((sy (app-sy app))
             (qs (sy-store-quotas sy))
             (qerr (sy-store-quota-error sy))
             (qsync (sy-store-quota-sync sy))
             (red (theme-color th :red)))
        (when (< (+ y 2) (1- rows))
          (grid-hline g y 1 (1- split) rule bg)
          (incf y)
          (grid-put g y 2
                    (format nil "AI QUOTAS (Switchyard)~A [r]"
                            (if qsync (format nil " · ~A" qsync) ""))
                    cyan bg +attr-bold+ (- split 3))
          (add-hitbox! app y 2 split :refresh-hw)
          (incf y)
          (cond
            ((not (sy-configured-p sy))
             (when (< y (1- rows))
               (grid-put g y 2 "Switchyard not configured." dim bg 0 (- split 3))))
            ((and qerr (null qs))
             (when (< y (1- rows))
               (grid-put g y 2 (format nil "Error: ~A" qerr) red bg 0 (- split 3))))
            ((null qs)
             (when (< y (1- rows))
               (grid-put g y 2 "Press [r] to fetch /api/ai-quota." dim bg 0 (- split 3))))
            (t
             (dolist (q qs)
               (when (< y (1- rows))
                 (let* ((pct (sy-q-bar-pct q))
                        (col (cond ((sy-q-stale q) dim)
                                   ((null pct) dim)
                                   ((< pct 20.0) red)
                                   ((< pct 50.0) amber)
                                   (t green)))
                        (bar-w 12)
                        (bar (if (numberp pct) (ascii-bar (round pct) bar-w) (make-string (+ bar-w 2) :initial-element #\.)))
                        (tail (cond
                                ((and (> (length (sy-q-reset-text q)) 0) (sy-q-credits q))
                                 (format nil "~A · ~A" (sy-q-reset-text q) (sy-q-credits q)))
                                ((> (length (sy-q-reset-text q)) 0) (sy-q-reset-text q))
                                ((sy-q-credits q) (sy-q-credits q))
                                (t (sy-q-last-seen q))))
                        (line (format nil "~11A ~4A ~A ~A"
                                      (subseq (sy-q-name q) 0 (min 11 (length (sy-q-name q))))
                                      (sy-q-bar-text q) bar tail)))
                   (grid-put g y 2 line col bg (if (and (numberp pct) (< pct 50.0)) +attr-bold+ 0) (- split 3))
                   (incf y)
                   (when (and (> (length (sy-q-sub-summary q)) 0) (< y (1- rows)))
                     (grid-put g y 4 (sy-q-sub-summary q) dim bg 0 (- split 5))
                     (incf y))))))))))

    ;; Right pane: LILAC OS System & Herbarium OR USB-Serial Console ([s] toggle)
    (let* ((rx (+ split 2))
           (rw (- cols rx 1))
           (show-lilac (field-showing-lilac-p app)))
      (if show-lilac
          (let ((ls (app-lilac app))
                (red (theme-color th :red)))
            (grid-put g 1 rx "LILAC OS & HERBARIUM" cyan bg +attr-bold+ (max 4 (- rw 12)))
            (grid-put g 1 (- cols 11) "[s] Serial" amber bg +attr-bold+)
            (add-hitbox! app 1 (- cols 11) (1- cols) :field-right-toggle)
            (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
            (let ((ry 4))
              (grid-put g ry rx (format nil "Session:    ~A" (or (lilac-snapshot-session-profile ls) "standard"))
                        fg-s bg +attr-bold+ rw)
              (incf ry)
              (grid-put g ry rx (format nil "Desktop:    ~A~@[  (known-good: ~A)~]"
                                        (or (lilac-snapshot-desktop-gen ls) "n/a")
                                        (lilac-snapshot-known-good-gen ls))
                        cyan bg 0 rw)
              (incf ry)
              (when (lilac-snapshot-trial-gen ls)
                (grid-put g ry rx (format nil "Trial:      ~A (unconfirmed)" (lilac-snapshot-trial-gen ls))
                          amber bg +attr-bold+ rw)
                (incf ry))
              (incf ry)
              (grid-put g ry rx (format nil "SERVICES    ~D running · ~D failed   [r] refresh"
                                        (lilac-snapshot-running-count ls)
                                        (lilac-snapshot-failed-count ls))
                        (if (plusp (lilac-snapshot-failed-count ls)) red green) bg +attr-bold+ rw)
              (incf ry)
              (grid-hline g ry (1+ split) (- cols split 1) rule bg)
              (incf ry)
              (if (null (lilac-snapshot-services ls))
                  (grid-put g ry rx "Press [r] to query lilac-ctl status." dim bg 0 rw)
                  (dolist (svc (lilac-snapshot-services ls))
                    (when (< ry (- rows 2))
                      (let* ((sname (car svc))
                             (sstate (cdr svc))
                             (scol (cond
                                     ((string-equal sstate "running") green)
                                     ((member sstate '("failed" "crashed" "faulted") :test #'string-equal) red)
                                     (t dim))))
                        (grid-put g ry rx (format nil "● ~22A ~A" sname sstate) scol bg 0 rw)
                        (incf ry)))))))
          (progn
            (grid-put g 1 rx
                      (if (>= (app-serial-fd app) 0)
                          (format nil "USB-SERIAL · ~A (115200 8N1) [d] disc" (app-serial-dev app))
                          (format nil "USB-SERIAL · ~A [c] connect"
                                  (or (find-serial-device) "no /dev/ttyUSB* detected")))
                      amber bg +attr-bold+ (max 4 (- rw 11)))
            (when (or (hw-snapshot-lilac-os-p hw) (lilac-snapshot-available-p (app-lilac app)))
              (grid-put g 1 (- cols 10) "[s] LILAC" cyan bg +attr-bold+)
              (add-hitbox! app 1 (- cols 10) (1- cols) :field-right-toggle))
            (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
            (let* ((avail (max 1 (- rows 6)))
                   (all (app-serial-lines app))
                   (total (length all))
                   (max-scr (max 0 (- total avail)))
                   (scr (max 0 (min max-scr (app-serial-scroll app))))
                   (start (max 0 (- total avail scr)))
                   (slines (subseq all start (min total (+ start avail))))
                   (y 3))
              (setf (app-serial-scroll app) scr)
              (dolist (ln slines)
                (grid-put g y rx ln fg bg 0 rw)
                (incf y)))
            (let ((iy (- rows 2)))
              (grid-hline g (1- iy) (1+ split) (- cols split 1) rule bg)
              (grid-put g iy rx "ser>" amber bg +attr-bold+)
              (grid-put g iy (+ rx 5) (app-serial-input app) fg-s bg 0 (- rw 6))))))))

;;; ============================================================================
;;; Room F7: Document Examiner (Built-in Interactive Manual)
;;; ============================================================================

(defparameter *docs-topics*
  (list
   (cons "1. Quick Start & Mental Model"
         (list
          "cadrlet is a single persistent Common Lisp (SBCL) console cockpit talking"
          "directly to side2d over side2.phone.v1 (WebSocket JSON via side2ctl ws-serve)."
          ""
          "TWO KEYBOARD MODES (+ SGR-1006 CLICKABLE & SCROLLABLE MOUSE):"
          "  1) Cockpit Navigation (F1 Desk, F3 Log, F6 HW, F7 Docs, F10 Yard):"
          "     Single-key ergonomics (j/k, Enter, g jump, : interactor, ? docs, q quit)."
          "  2) Live Input Rooms (F2 Term, F4 Glish, F5 Note):"
          "     Normal keys go straight to the remote agent, Glish/Lisp REPL, or editor."
          "     Function keys F1-F10, F12, Alt+A/U/P/;, and mouse clicks ALWAYS work!"
          ""
          "MOUSE & COPY/PASTE:"
          "  Click Row-0 room tabs/whisper pill, Desk rows (double-click attaches F2),"
          "  F6 HW sliders/toggles, F7 doc topics, or scroll wheel in EVERY room."
          "  Hold Shift+drag in foot to select/copy natively (or toggle [M] in F6 HW)."
          ""
          "INTERRUPT-AND-RETURN WORKFLOW:"
          "  When you are reading or writing in F3/F4/F5, the top Whisper Bar flags any"
          "  blocked agent (e.g. '▲ 1 ASK: claude@workstation-01 [Alt+Q]')."
          "  1. Press Alt+Q       -> opens the full Prompt V2 sheet from ANY room (incl. F2 Term)"
          "  2. Press Alt+A       -> jumps straight to the pending prompt in F1 Desk"
          "  3. Press 1..9 / Enter -> answers options, Space toggles multi-select, o types Other…"
          "  4. Press Esc         -> minimizes the sheet without cancelling (Ctrl+X cancels)"
          "  5. Press Alt+;       -> bounces right back to your previous room"
          ""
          "CAPSLOCK = LEFT CTRL:"
          "  Inside cadrlet-term, CapsLock is mapped to Left Control (XKB ctrl:nocaps)"
          "  for comfortable Ctrl+C / Ctrl+O / Ctrl+S on the Eee PC 900A keyboard."))
   (cons "2. Global Keys & Shortcuts"
         (list
          "HARDWARE FUNCTION KEYS (work in every room, even inside F2 Terminal):"
          "  F1         Desk (Fleet list, Attention Inbox, pending side2_ask_user prompts)"
          "  F2         Terminal (live Ghostty runs stream from attached side2d session)"
          "  F3         Log / Transcript (128-col reflowed transcript.tail reader)"
          "  F4         Glish & Lisp Listener (embedded POSIX+Lisp shell, REPL & Inspector)"
          "  F5         Notebook (direct Switchyard SilverBullet Notes + local scratchpad)"
          "  F6         HW / Field (Wi-Fi, power, backlight, pointer, AI quotas, serial)"
          "  F7         Docs (this built-in manual; press ? anywhere for context help)"
          "  F8         Toggle terminal sizing: desktop-primary <-> follow-active"
          "  F9         Cycle themes: Amber -> Matrix -> Paper -> Slate (RGB crossfade)"
          "  F10 / y    Yard (Switchyard fleet hosts, workloads, GPU VRAM, and device locks)"
          "  F12        In F2: toggle Cockpit Escape overlay; elsewhere: toggle Interactor"
          ""
          "GLOBAL CHORDS & NAVIGATION:"
          "  Alt+Q      Open full Prompt V2 sheet for pending side2_ask_user (works everywhere!)"
          "  Alt+A      Jump to next agent needing attention (saves return room)"
          "  Alt+U      Jump to next done-unread agent (saves return room)"
          "  Alt+;      Return to previous room (after Alt+A, Alt+U, or ? Docs)"
          "  Alt+P / /  Fuzzy search all spaces, tabs, agents, and hosts (works everywhere!)"
          "  :          Open 1-line bottom Interactor (commands or Lisp forms)"
          "  g          Light up 1-letter jump labels on visible agents"
          "  ?          Jump straight to the F7 Docs chapter for the current room"
          "  Alt+1..7/0 Universal room shortcuts (for 60% / desktop keyboards without F-keys)"
          "  S          Matrix Digital Rain + Fleet Constellation saver ([m] starfield, [F9] theme)"
          "  PgUp/PgDn  Scroll smoothly in EVERY room (F1/F3/F4/F5/F6/F7/F10 + F2 wheel)"
          "  q          Quit cadrlet cleanly (restores terminal)"))
   (cons "3. F1 Desk & Attention Inbox"
         (list
          "F1 DESK is the model-board overview of all connected side2d terminals."
          "Agents are auto-sorted by urgency: pending prompts -> blocked -> working -> idle."
          ""
          "STATUS SYMBOLS:"
          "  ▲ ASK      Blocked or waiting on a side2_ask_user question (amber)"
          "  ◆ BELL     Terminal bell / notification flag latched (cyan)"
          "  λ UNREAD   Finished working with unread output (green; clears on view)"
          "  ● RUN      Actively working (green)"
          "  ○ IDLE     Standing by / waiting for your next prompt (dim)"
          "  ✓ EXIT     Process exited (dim)"
          ""
          "KEYS IN F1 DESK (Host -> Space -> Tab -> Agent/Shell Tree):"
          "  j / k      Move through Hosts, Spaces, Tabs, and Agents (or Up/Down)"
          "  PgUp/PgDn  Scroll page-by-page through the Fleet Tree"
          "  Space/h/l  Collapse / expand Host, Space, or Tab (h jumps up to parent)"
          "  c          Toggle collapse all tabs / expand full tree"
          "  f          Toggle Recently Active filter (urgent/working/unread or active <20m)"
          "  e          Toggle showing exited / dead sessions (hidden by default)"
          "  Tab        Switch between Tree View and Flat Urgency List"
          "  g <key>    Jump directly to any visible agent by its highlighted tag"
          "  Alt+Q / o  Open full Prompt V2 sheet (multi-select, Other…, batched Qs, Cancel)"
          "  1..9       Answer the selected agent's pending side2_ask_user option"
          "  Enter      Attach F2 Term on an agent, expand or collapse a group"
          "  u          Jump to the next unread agent, also available on the UNREAD count"
          "  n / +      Open Add Space / Add Tab / Add Shell dialog"
          "  d / Del    Open Delete Shell / Delete Tab / Delete Space dialog (confirm)"
          "  R          Rename focused Shell, Tab, or Space (pre-filled modal; blank clears shell)"
          "  x          Clear latched bell/attention flag (terminal.clear_flags)"
          "  v          Open the selected agent's reflowed transcript in F3 Log"
          "  i          Inspect the selected agent CLOS object in F4 Lisp"
          "  r          Refresh inbox.list from side2d"
          "  a          Jump to next blocked agent"))
   (cons "4. F2 Terminal & F8 Sizing"
         (list
          "F2 TERM attaches directly to the selected side2d session via terminal.attach."
          "side2d runs Ghostty VT on the big host and streams styled text runs here —"
          "every keystroke is encoded server-side via terminal.key (full Kitty protocol)."
          ""
          "TWO SIZING POLICIES (toggle anytime with F8):"
          "  desktop-primary (default):"
          "    Preserves your desktop window's exact PTY dimensions (e.g. 160x48)."
          "    Shift+Up/Down pan vertically and scroll history; Shift+Left/Right"
          "    pass straight through to the remote agent (e.g. Codex)."
          ""
          "  follow-active:"
          "    Resizes the remote PTY to match the Eee PC's exact grid (e.g. 128x35)"
          "    so lines wrap cleanly edge-to-edge when working solo from the couch."
          ""
          "SCROLLING AGY / CLAUDE / CODEX / SHELLS WITHOUT A MOUSE:"
          "  In primary-screen sessions (agy, claude, codex, bash), PgUp / PgDn and"
          "  Shift+PgUp / Shift+PgDn scroll a page through side2d's terminal scrollback,"
          "  and Shift+Up / Shift+Down scroll 5 lines at a time. While scrolled back:"
          "    Home       Jump to top of scrollback"
          "    End / Esc  Return cleanly to live tail (without sending Esc to agy)"
          "    Any key    Snap back to live tail and type normally"
          "  In alternate-screen TUIs (active_screen=1, e.g. vim/htop), PgUp/PgDn and"
          "  Shift+Up/Down synthesize SGR mouse-wheel events (ESC[<64 / ESC[<65)."
          "  For reflowed 128-col reading of agent turns, press F3 Log."
          ""
          "ESCAPING PASSTHROUGH:"
          "  Every normal key (Ctrl+C, Ctrl+O, Esc, Tab, arrows) goes to the agent."
          "  Press F1-F10 to switch rooms directly, or F12 to pop the escape overlay."))
   (cons "5. F3 Transcript Reader (LOG)"
         (list
          "F3 LOG is your clean reading view of an agent's conversation (claude/codex/agy)."
          "While F2 TERM shows the raw live PTY, F3 LOG parses the agent's JSONL transcript"
          "and reflows every reply cleanly to 128 columns — opening pinned to the latest reply."
          ""
          "KEYS IN F3 LOG:"
          "  j / k      Scroll smoothly down / up line by line (or Down / Up arrows)"
          "  PgDn/PgUp  Scroll a full page at a time"
          "  n / p      Jump to the next / previous conversation turn"
          "  t / Home   Jump to the top of the loaded transcript"
          "  G / End    Jump to the bottom (latest reply) and re-enable FOLLOW mode"
          "  Space      Expand [+] or collapse [-] a TOOL turn's details"
          "  r          Fetch new lines via transcript.tail"
          "  F2         Jump back to F2 Term to type your reply"))
   (cons "6. F4 Glish Shell, Lisp REPL & Interactor"
         (list
          "F4 GLISH runs an embedded Glish POSIX+Lisp shell AND live SBCL REPL inside"
          "cadrlet. Pure Lisp forms '(...)' eval in SBCL; shell pipelines ('ls | grep x')"
          "and inline Lisp ('echo ,(+ 40 2)') execute through embedded Glish."
          "Press Ctrl+O anytime to drop to a full-TTY 'glish -l' shell (for vim/htop/ssh)."
          ""
          "LIVE VARIABLES:"
          "  *app*      The running cadrlet-app instance"
          "  *hosts*    List of side2-host objects"
          "  *agents*   List of side2-agent objects"
          "  *inbox*    List of pending side2-question objects"
          "  *current*  Currently selected side2-agent (shown in right Inspector)"
          ""
          "USEFUL FUNCTIONS:"
          "  (blocked-agents) / (unread-agents)  List blocked or done-unread agents"
          "  (format-table *agents*)             Pretty Unicode table of all agents"
          "  (answer 0)                          Answer option 0 of current/first prompt"
          "  (set-theme :amber|:matrix|:paper|:slate)  Switch color theme immediately"
          "  (set-transition :wipe|:decode|:curtain|:sweep|:off)  Room switch FX"
          "  (power-profile :cool|:balanced|:turbo)    Switch Eee PC CPU/SHE profile"
          "  (brightness 60)                     Set Eee PC backlight percentage"
          "  (pointer-speed 2.4) / (pointer-tap) Live touchpad speed (0.3-8.0x) & tap"
          "  (mouse-mode)                        Toggle clickable SGR-1006 mouse UI"
          "  (tty-shell)                         Drop to full-TTY glish -l (Ctrl+O)"
          "  (attach) / (reconnect)              Attach current agent / reconnect WS"
          "  (rename-terminal \"name\")            Rename current terminal (:clear resets)"
          "  (rename-tab id \"title\") / (rename-space id \"name\")  Rename Tab or Space"
          "  (sy-refresh) / (sy-table) / (sy-quota)  Switchyard fleet & AI quotas (*sy*)"
          "  (sy-notes) / (sy-note-open id) / (sy-note-new \"Title\")  Direct Notes"
          "  (gx-status) / (gx-windows) / (gx-eval '(+ 40 2))  Remote Generix (*gx*)"
          "  (gx-bus) / (gx-merge) / (gx-notify \"Done\" \"body\")"
          "  (goto-room :yard)                   Switch room programmatically"
          ""
          "KEYS: Enter run | Up/Dn history | PgUp/PgDn scroll | Tab Inspector | Ctrl+O TTY | Ctrl+L clear"
          "INTERACTOR (:): Lisp '(...)' OR shorthand: 'theme matrix', 'transition decode', 'pointer 3.0', 'mouse', 'rename <name>', 'sizing', 'quit'."))
   (cons "7. F5 Switchyard Notes, F6 HW & F10 Yard"
         (list
          "F5 NOTE (Direct Switchyard Notes + Offline Local Scratchpad):"
          "  Talks directly to Switchyard /api/notes (backed by SilverBullet — zero"
          "  Generix hop!) with content-hash CAS conflict protection, plus local"
          "  ~/notes/cadrlet.md fallback when offline."
          "  Tab        Switch focus between Switchyard Notes sidebar and Markdown editor"
          "  Ctrl+B     Hide / show the Notes sidebar"
          "  Ctrl+S     Save directly to Switchyard (or local disk for [local])"
          "  Ctrl+R     Reload current note from Switchyard / disk"
          "  PgUp/PgDn  Scroll page-by-page in the Notes sidebar or editor"
          "  In sidebar: j/k move, Enter open, n create new Switchyard note, r sync"
          ""
          "F6 HW (Hardware Sensors, Controls, AI Quotas & USB-Serial Console):"
          "  All controls on the left pane are both keyboard-driven AND clickable:"
          "  w              Wi-Fi · Tab adapter · r rescan · j/k or arrows select"
          "                 Enter connect · d disconnect · x/Del forget with confirmation"
          "                 Ctrl+U clear passphrase · Esc cancel or close"
          "  1 / 2 / 3 / p  Power profile: 1:COOL (800MHz+SHE), 2:BAL, 3:TURBO, [p] cycle"
          "  - / +  (or [ / ])  Dim / brighten Eee PC backlight 10% (or click bar)"
          "  < / >  (or , / .)  Touchpad/mouse speed 0.30x-8.00x (live via cage shim)"
          "  T              Toggle touchpad tap-to-click live"
          "  M              Toggle clickable SGR-1006 Mouse UI (Shift+drag always copies)"
          "  t              Cycle room transition FX: WIPE / DECODE / CURTAIN / SWEEP / OFF"
          "  b              Toggle alert bell on newly blocked agents"
          "  r              Refresh hardware sensors & Switchyard AI Quotas (/api/ai-quota)"
          "  Right pane: USB-serial console (/dev/ttyUSB0 @ 115200 8N1) for Sun Ultra 25"
          "  OpenBoot or embedded boards. Press [c] to connect, [d] to disconnect."
          ""
          "F10 YARD (Switchyard Fleet Model Board):"
          "  Live hosts (CPU/RAM/GPU VRAM), workloads, and SQLite device locks."
          "  Tab switch pane | f running/all | h host filter | PgUp/PgDn page | r sync"
          ""
          "INLINE LISP RESTART STRIP:"
          "  If Wi-Fi drops or side2ctl ws-serve disconnects, the bottom bar turns red"
          "  with recoverable restarts: [r] Retry now  [o] Work offline  [i] Inspect."))))

(defun room-to-docs-topic (r)
  (case r
    (:desk       2)
    (:terminal   3)
    (:transcript 4)
    (:listener   5)
    (:notebook   6)
    (:field      6)
    (t           0)))

(defun open-context-docs (app)
  (let ((cur (app-room app)))
    (unless (eq cur :docs)
      (setf (app-docs-topic app) (room-to-docs-topic cur)
            (app-docs-scroll app) 0
            (app-last-echo app) (format nil "(docs ~S)" cur))
      (switch-room app :docs :remember-return t))))

(defun render-docs (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber))
         (split (max 30 (min 36 (floor (* cols 30) 100))))
         (tidx (max 0 (min (1- (length *docs-topics*)) (app-docs-topic app))))
         (topic (nth tidx *docs-topics*))
         (title (car topic))
         (lines (cdr topic)))
    (setf (app-docs-topic app) tidx)
    (grid-vline g split 1 (1- rows) rule bg)
    ;; Left chapter index
    (grid-put g 1 2 "CADRLET MANUAL (F7)" cyan bg +attr-bold+)
    (grid-hline g 2 1 (1- split) rule bg)
    (loop for item in *docs-topics* for i from 0
          for y = (+ 4 (* i 2))
          while (< y (- rows 3)) do
            (let* ((is-sel (= i tidx))
                   (rbg (if is-sel sel-bg bg)))
              (grid-fill g y 1 (1- split) rbg fg)
              (add-hitbox! app y 1 split (list :docs-topic i))
              (grid-put g y 2 (if is-sel "▸" " ") cyan rbg +attr-bold+)
              (grid-put g y 4 (car item) (if is-sel fg-s fg) rbg (if is-sel +attr-bold+ 0) (- split 5))))
    (grid-put g (- rows 2) 2 "j/k or 1-7 · Esc/Alt+; back" dim bg 0 (- split 3))

    ;; Right reading pane
    (let* ((rx (+ split 2))
           (rw (- cols rx 2))
           (wrapped nil))
      (grid-put g 1 rx title amber bg +attr-bold+ (- rw 18))
      (grid-put g 1 (max rx (- cols 18)) "PgUp/PgDn scroll" dim bg)
      (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
      (dolist (ln lines)
        (if (zerop (length ln))
            (push (cons :blank "") wrapped)
            (let ((is-hdr (and (> (length ln) 3)
                               (char= (char ln (1- (length ln))) #\:)
                               (every (lambda (ch) (or (not (alpha-char-p ch)) (upper-case-p ch))) ln))))
              (dolist (wln (wrap-text ln rw))
                (push (cons (if is-hdr :hdr :body) wln) wrapped)))))
      (let* ((all (nreverse wrapped))
             (avail (max 1 (- rows 5)))
             (max-scr (max 0 (- (length all) avail)))
             (scr (max 0 (min max-scr (app-docs-scroll app)))))
        (setf (app-docs-scroll app) scr)
        (loop for item in (nthcdr scr all)
              for y from 3 below (- rows 2) do
                (destructuring-bind (kind . text) item
                  (cond
                    ((eq kind :hdr)
                     (grid-put g y rx text cyan bg +attr-bold+ rw))
                    ((eq kind :body)
                     (let ((col (if (and (>= (length text) 2) (string= text "  " :end1 2))
                                    fg-s fg)))
                       (grid-put g y rx text col bg 0 rw))))))))))

;;; ============================================================================
;;; Fuzzy / fzf-style Picker Overlay (/ or Alt+P)
;;; ============================================================================

(defun fuzzy-score (query haystack)
  "Case-insensitive fzf-style subsequence match. Returns integer score or NIL."
  (let ((qlen (length query))
        (hlen (length haystack)))
    (when (zerop qlen) (return-from fuzzy-score 1))
    (when (> qlen hlen) (return-from fuzzy-score nil))
    (let ((qi 0)
          (score 0)
          (consec 0)
          (prev-match -2))
      (dotimes (hi hlen)
        (when (< qi qlen)
          (let ((qc (char-downcase (char query qi)))
                (hc (char-downcase (char haystack hi))))
            (when (char= qc hc)
              (incf score 10)
              (if (= hi (1+ prev-match))
                  (progn (incf consec) (incf score (* 8 consec)))
                  (setf consec 0))
              (when (or (zerop hi)
                        (member (char haystack (1- hi)) '(#\Space #\- #\_ #\/ #\: #\@ #\#)))
                (incf score 12))
              (setf prev-match hi)
              (incf qi)))))
      (when (= qi qlen)
        (- score (floor hlen 8))))))

(defun agent-search-text (a)
  (format nil "~A ~A ~A ~A ~A @~A #~D ~A"
          (agent-space-name a) (agent-pane-name a) (agent-tab-title a)
          (agent-title a) (agent-harness a)
          (agent-host a) (agent-session-id a) (agent-state a)))

(defun gx-fuzzy-items (app)
  "Build Generix WM window-switcher and app-launcher items for the / fuzzy picker when *gx* is configured."
  (when (gx-configured-p (app-gx app))
    (let ((items nil)
          (q (string-trim '(#\Space #\Tab) (app-fuzzy-query app))))
      ;; Live Generix Wayland windows
      (dolist (w (app-gx-windows app))
        (let* ((id (getf w :id))
               (title (or (getf w :title) "window"))
               (aid (or (getf w :app-id) ""))
               (act (or (getf w :activity) "-")))
          (push (list :fuzzy-kind :wm-window
                      :id id
                      :label (if (and (plusp (length aid)) (not (string-equal aid title)))
                                 (format nil "~A · ~A" title aid)
                                 title)
                      :meta (format nil "[~A] #~A" act id)
                      :search (format nil "win window ~A ~A ~A #~A" title aid act id))
                items)))
      ;; Quick WM launchers & Activity jumpers
      (dolist (spec '(("Launch foot terminal" :launch "!foot" "run launch foot terminal shell")
                      ("Launch Firefox" :launch "!firefox" "run launch firefox browser web")
                      ("Activity 1 (:dev)" :activity 1 "activity 1 dev workspace")
                      ("Activity 2 (:web)" :activity 2 "activity 2 web browser workspace")
                      ("Activity 3 (:comms)" :activity 3 "activity 3 comms chat workspace")))
        (push (list :fuzzy-kind :wm-launch
                    :label (first spec)
                    :action (second spec)
                    :arg (third spec)
                    :meta (if (eq (second spec) :activity) "ACT" "LAUNCH")
                    :search (fourth spec))
              items))
      ;; Dynamic !command launcher when user types !cmd
      (when (and (> (length q) 1) (char= (char q 0) #\!))
        (push (list :fuzzy-kind :wm-launch
                    :label (format nil "Run ~A" (subseq q 1))
                    :action :launch
                    :arg q
                    :meta "EXEC"
                    :search q)
              items))
      (nreverse items))))

(defun fuzzy-item-p (item)
  (and (consp item) (eq (first item) :fuzzy-kind)))

(defun fuzzy-matches (app)
  (let* ((q (string-trim '(#\Space #\Tab) (app-fuzzy-query app)))
         (ags (visible-desk-agents app :include-quiet t))
         (gx-items (gx-fuzzy-items app))
         (all (append ags gx-items)))
    (if (zerop (length q))
        all
        (let ((scored nil))
          (dolist (item all)
            (let* ((hay (if (fuzzy-item-p item)
                            (getf item :search)
                            (agent-search-text item)))
                   (sc (fuzzy-score q hay)))
              (when sc (push (cons sc item) scored))))
          (mapcar #'cdr (stable-sort scored #'> :key #'car))))))

(defun open-fuzzy-picker (app)
  (when (gx-configured-p (app-gx app))
    (multiple-value-bind (wins err) (gx-list-windows-data (app-gx app))
      (unless err (setf (app-gx-windows app) wins))))
  (setf (app-fuzzy-open app) t
        (app-fuzzy-query app) ""
        (app-fuzzy-sel app) 0
        (app-f12-open app) nil
        (app-jump-mode app) nil
        (app-dirty app) t))

(defun activate-fuzzy-item (app chosen)
  "Execute ENTER on fuzzy picker item CHOSEN (Side2 agent or Generix WM window/launcher)."
  (cond
    ((fuzzy-item-p chosen)
     (case (getf chosen :fuzzy-kind)
       (:wm-window
        (multiple-value-bind (ok err) (gx-focus-window (getf chosen :id) (app-gx app))
          (setf (app-last-echo app)
                (if ok
                    (format nil "(gx-focus-window ~S)" (getf chosen :id))
                    (format nil "; focus failed: ~A" err))
                (app-dirty app) t)
          (when ok (trigger-action-flash app))))
       (:wm-launch
        (let ((act (getf chosen :action))
              (arg (getf chosen :arg)))
          (multiple-value-bind (ok err)
              (if (eq act :activity)
                  (gx-switch-activity arg (app-gx app))
                  (gx-launch-app arg (app-gx app)))
            (setf (app-last-echo app)
                  (if ok
                      (format nil "(gx-~(~A~) ~S)" act arg)
                      (format nil "; wm action failed: ~A" err))
                  (app-dirty app) t)
            (when ok (trigger-action-flash app)))))))
    (t
     (select-agent app chosen)
     (setf (app-last-echo app) (format nil "(attach #~D)" (agent-session-id chosen)))
     (switch-room app :terminal))))

(defun render-fuzzy-overlay (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (bar-bg (theme-color th :bar))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber))
         (st (app-store app))
         (matches (fuzzy-matches app))
         (n (length matches))
         (w (max 44 (min 84 (- cols 8))))
         (h (max 12 (min 24 (- rows 6))))
         (x0 (floor (- cols w) 2))
         (y0 (floor (- rows h) 2)))
    (setf (app-fuzzy-sel app) (if (> n 0) (max 0 (min (1- n) (app-fuzzy-sel app))) 0))
    (grid-fill-rect g y0 x0 h w bg2 fg)
    (grid-draw-box g y0 x0 h w cyan bg2 :double t :shadow-bg bg)
    (grid-put g y0 (+ x0 2) " FUZZY PICKER " cyan bg2 +attr-bold+)
    (let ((cnt (format nil " ~D / ~D " n (length (store-agents st)))))
      (grid-put g y0 (- (+ x0 w) (length cnt) 2) cnt dim bg2))
    (let ((qy (+ y0 1)))
      (grid-fill g qy (1+ x0) (- w 2) bg2 fg-s)
      (grid-put g qy (+ x0 2) "/" amber bg2 +attr-bold+)
      (grid-put g qy (+ x0 4) (app-fuzzy-query app) fg-s bg2 0 (- w 6))
      (setf (cell-grid-cursor-x g) (min (+ x0 w -3) (+ x0 4 (length (app-fuzzy-query app))))
            (cell-grid-cursor-y g) qy
            (cell-grid-cursor-visible g) t))
    (grid-hline g (+ y0 2) (1+ x0) (- w 2) rule bg2)
    (let* ((list-y (+ y0 3))
           (list-h (max 1 (- h 5)))
           (start (max 0 (- (app-fuzzy-sel app) (max 0 (1- list-h))))))
      (if (zerop n)
          (grid-put g list-y (+ x0 2) "No matching spaces, tabs, or agents." dim bg2 0 (- w 4))
          (loop for item in (nthcdr start matches) for i from 0 below list-h
                for ry = (+ list-y i)
                for abs-i = (+ start i)
                for is-sel = (= abs-i (app-fuzzy-sel app))
                for rbg = (if is-sel sel-bg bg2) do
                  (grid-fill g ry (1+ x0) (- w 2) rbg fg)
                  (add-hitbox! app ry (1+ x0) (+ x0 w -1) (list :fuzzy-idx abs-i))
                  (if (fuzzy-item-p item)
                      (let* ((kind (getf item :fuzzy-kind))
                             (tag (if (eq kind :wm-window) "WIN" "RUN"))
                             (tcol (if (eq kind :wm-window) cyan (theme-color th :green)))
                             (lbl (or (getf item :label) ""))
                             (meta (or (getf item :meta) "")))
                        (grid-put g ry (+ x0 2) (if (eq kind :wm-window) "◆" "▶") tcol rbg +attr-bold+)
                        (grid-put g ry (+ x0 4) tag (if is-sel fg-s tcol) rbg +attr-bold+ 8)
                        (grid-put g ry (+ x0 13) lbl (if is-sel cyan fg-s) rbg (if is-sel +attr-bold+ 0)
                                  (max 8 (- w 16 (length meta))))
                        (grid-put g ry (max (+ x0 14) (- (+ x0 w) (length meta) 2)) meta dim rbg 0))
                      (multiple-value-bind (glyph badge scol sattr) (agent-status-style st item th)
                        (grid-put g ry (+ x0 2) glyph scol rbg +attr-bold+)
                        (grid-put g ry (+ x0 4) (agent-harness item) (if is-sel fg-s fg) rbg (if is-sel +attr-bold+ 0) 8)
                        (let* ((sp (if (> (length (agent-space-name item)) 0) (agent-space-name item) "-"))
                               (tt (if (> (length (agent-title item)) 0) (agent-title item) ""))
                               (lbl (if (and (> (length tt) 0) (not (string= tt sp)))
                                        (format nil "~A · ~A" sp tt)
                                        sp))
                               (meta (format nil "@~A #~D ~A" (agent-host item) (agent-session-id item) badge)))
                          (grid-put g ry (+ x0 13) lbl (if is-sel cyan fg-s) rbg (if is-sel +attr-bold+ 0)
                                    (max 8 (- w 16 (length meta))))
                          (grid-put g ry (max (+ x0 14) (- (+ x0 w) (length meta) 2)) meta
                                    (if (string= badge "ASK") scol dim) rbg sattr)))))))
    (let ((fy (+ y0 h -2)))
      (grid-fill g fy (1+ x0) (- w 2) bar-bg dim)
      (grid-put g fy (+ x0 2) "[Enter] attach F2   [Tab] select F1   [Ctrl+T] log F3   [Esc] close"
                dim bar-bg 0 (- w 4)))))

;;; ============================================================================
;;; Room F10: Switchyard Model Board (Hosts, Workloads, Device Locks)
;;; ============================================================================

(defun filtered-sy-workloads (app)
  (let* ((sy (app-sy app))
         (wls (sy-store-workloads sy))
         (hosts (sy-store-hosts sy))
         (sel-host (when (and hosts (< (app-sy-host-idx app) (length hosts)))
                     (sy-host-id (nth (app-sy-host-idx app) hosts)))))
    (remove-if-not
     (lambda (w)
       (and (or (not (app-sy-running-only app))
                (string= (sy-wl-lifecycle w) "running"))
            (or (not (app-sy-filter-host app))
                (null sel-host)
                (string= (sy-wl-host-id w) sel-host))))
     wls)))

(defun render-yard (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (sel-bg (theme-color th :sel))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (green (theme-color th :green))
         (amber (theme-color th :amber))
         (red (theme-color th :red))
         (sy (app-sy app))
         (hosts (sy-store-hosts sy))
         (wls (filtered-sy-workloads app))
         (locks (sy-store-locks sy))
         (held-locks (remove-if (lambda (l) (string-equal (sy-lock-state l) "free")) locks))
         (free-count (- (length locks) (length held-locks)))
         (split (max 44 (min 58 (floor (* cols 45) 100))))
         (locks-h (min 7 (+ 3 (max 1 (length held-locks)))))
         (locks-y (- rows 1 locks-h)))
    (grid-vline g split 1 (1- rows) rule bg)
    ;; Left header: Hosts
    (let ((focus-h (eq (app-sy-pane app) :hosts)))
      (grid-put g 1 2
                (format nil "SWITCHYARD HOSTS (~D)~A"
                        (length hosts) (if (sy-store-last-sync sy) (format nil " · ~A" (sy-store-last-sync sy)) ""))
                (if focus-h cyan dim) bg +attr-bold+ (- split 4))
      (grid-hline g 2 1 (1- split) rule bg)
      (cond
        ((sy-store-last-error sy)
         (let ((y 4))
           (grid-put g y 2 "Switchyard error:" red bg +attr-bold+)
           (dolist (ln (wrap-text (sy-store-last-error sy) (- split 4)))
             (incf y)
             (when (< y locks-y) (grid-put g y 2 ln fg bg 0 (- split 4))))
           (grid-put g (+ y 2) 2 "Press [r] to retry." dim bg)))
        ((null hosts)
         (grid-put g 4 2 "No Switchyard hosts loaded. Press [r] to fetch." dim bg 0 (- split 4)))
        (t
         (let* ((avail (max 1 (- locks-y 3)))
                (hidx (max 0 (min (1- (length hosts)) (app-sy-host-idx app))))
                (start (max 0 (- hidx (max 0 (1- avail))))))
           (setf (app-sy-host-idx app) hidx)
           (loop for h in (nthcdr start hosts) for i from 0 below avail
                 for abs-i = (+ start i)
                 for y = (+ 3 i)
                 for is-sel = (= abs-i hidx)
                 for rbg = (if is-sel (if focus-h sel-bg bg2) bg) do
                   (let* ((fresh (string-equal (sy-host-freshness h) "fresh"))
                          (cpu-s (if (sy-host-cpu-pct h) (format nil "~3D%" (round (sy-host-cpu-pct h))) "  - "))
                          (mem-s (if (sy-host-mem-tot-gb h)
                                     (format nil "~,1F/~,0FG" (or (sy-host-mem-used-gb h) 0.0) (sy-host-mem-tot-gb h))
                                     "-"))
                          (gpu-s (if (and (sy-host-vram-tot h) (> (sy-host-vram-tot h) 0.5))
                                     (format nil " G:~,0F/~,0FG" (or (sy-host-vram-used h) 0.0) (sy-host-vram-tot h))
                                     ""))
                          (stats (format nil "~A ~A~A" cpu-s mem-s gpu-s)))
                     (grid-fill g y 1 (1- split) rbg fg)
                     (add-hitbox! app y 1 split (list :sy-host abs-i))
                     (grid-put g y 2 (if fresh "●" "○") (if fresh green dim) rbg)
                     (grid-put g y 4 (sy-host-hostname h) (if is-sel (if focus-h cyan fg-s) fg) rbg
                               (if is-sel +attr-bold+ 0) (max 8 (- split (length stats) 6)))
                     (grid-put g y (max 16 (- split (length stats) 1)) stats dim rbg)))))))

    ;; Left bottom: Active Device Locks (held/blocked shown, free collapsed to one line)
    (grid-hline g locks-y 1 (1- split) rule bg)
    (grid-put g (1+ locks-y) 2 "DEVICE LOCKS" dim bg +attr-bold+)
    (let ((ly (+ locks-y 2)))
      (dolist (l held-locks)
        (when (< ly (- rows 2))
          (let ((col (if (string-equal (sy-lock-state l) "blocked") amber cyan)))
            (grid-put g ly 2 "◆" col bg +attr-bold+)
            (grid-put g ly 4 (format nil "~A (~A) ~A" (sy-lock-device l) (sy-lock-state l) (sy-lock-owner l))
                      fg-s bg 0 (- split 6)))
          (incf ly)))
      (when (< ly (1- rows))
        (grid-put g ly 2 (format nil "○ ~D devices free (SQLite authority)" free-count) dim bg 0 (- split 3))))

    ;; Right pane: Workloads
    (let* ((rx (+ split 2))
           (rw (- cols rx 1))
           (focus-w (eq (app-sy-pane app) :workloads))
           (mode-str (format nil "~A~A"
                             (if (app-sy-running-only app) "RUNNING" "ALL")
                             (if (app-sy-filter-host app) " · HOST" ""))))
      (grid-put g 1 rx (format nil "WORKLOADS (~D · ~A)" (length wls) mode-str)
                (if focus-w cyan amber) bg +attr-bold+ (- rw 30))
      (grid-put g 1 (max rx (- cols 31)) "Tab pane  f run  h host  r sync" dim bg)
      (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
      (if (null wls)
          (grid-put g 4 rx "No workloads match current filter. Press [f] for all or [h] for all hosts." dim bg 0 rw)
          (let* ((avail (max 1 (- rows 6)))
                 (widx (max 0 (min (1- (length wls)) (app-sy-wl-idx app))))
                 (start (max 0 (- widx (max 0 (1- avail))))))
            (setf (app-sy-wl-idx app) widx)
            (loop for w in (nthcdr start wls) for i from 0 below avail
                  for abs-i = (+ start i)
                  for y = (+ 3 i)
                  for is-sel = (= abs-i widx)
                  for rbg = (if is-sel (if focus-w sel-bg bg2) bg) do
                    (let* ((lc (sy-wl-lifecycle w))
                           (dot (cond ((string= lc "running") "●")
                                      ((string= lc "degraded") "▲")
                                      (t "○")))
                           (col (cond ((string= lc "running") green)
                                      ((string= lc "degraded") amber)
                                      (t dim)))
                           (right-meta (format nil "@~A  ~A" (sy-wl-host-id w) lc)))
                      (grid-fill g y rx rw rbg fg)
                      (add-hitbox! app y rx (+ rx rw) (list :sy-wl abs-i))
                      (grid-put g y rx dot col rbg +attr-bold+)
                      (grid-put g y (+ rx 2) (sy-wl-name w) (if is-sel (if focus-w cyan fg-s) fg) rbg
                                (if is-sel +attr-bold+ 0) (max 10 (- rw (length right-meta) 4)))
                      (grid-put g y (max (+ rx 14) (- (+ rx rw) (length right-meta))) right-meta col rbg)))
            ;; Selected workload purpose + selected host CPU sparkline footer
            (let* ((sel-w (nth widx wls))
                   (sel-h (when (and hosts (< (app-sy-host-idx app) (length hosts)))
                            (nth (app-sy-host-idx app) hosts)))
                   (spark (when sel-h
                            (let ((hist (gethash (sy-host-id sel-h) (app-sy-cpu-hist app))))
                              (when hist (format nil " CPU ~A" (sparkline-string hist 12))))))
                   (fy (- rows 3)))
              (grid-hline g (1- fy) (1+ split) (- cols split 1) rule bg)
              (grid-put g fy rx
                        (format nil "~A (~A): ~A" (sy-wl-id sel-w) (sy-wl-backend sel-w) (sy-wl-purpose sel-w))
                        dim bg 0 (max 10 (- rw (if spark (length spark) 0) 1)))
              (when spark
                (grid-put g fy (max rx (- (+ rx rw) (length spark))) spark cyan bg))))))))

;;; ============================================================================
;;; F1 Desk Modals: Add Space / Tab / Shell & Delete (with Confirm)
;;; ============================================================================

(defun spaces-for-host (store host-id)
  "Return sorted list of SIDE2-SPACE objects belonging to HOST-ID."
  (let ((acc nil))
    (maphash (lambda (k sp)
               (declare (ignore k))
               (when (or (null host-id) (string= host-id "")
                         (string= (space-host sp) host-id))
                 (push sp acc)))
             (store-spaces store))
    (sort acc #'< :key #'space-id)))

(defun host-ids-list (store)
  (let ((ids (mapcar #'host-id (store-hosts store))))
    (dolist (a (store-agents store))
      (pushnew (agent-host a) ids :test #'string=))
    (or ids (list (store-server-host store)))))

(defun desk-focused-node (app)
  (when (eq (app-desk-view app) :tree)
    (let ((nodes (build-desk-tree app)))
      (when (> (length nodes) 0)
        (aref nodes (desk-cursor-index app nodes))))))

(defun tabs-for-space (store host-id space-id)
  "Return ordered list of (tab-id . title) pairs belonging to (HOST-ID, SPACE-ID)."
  (let ((seen (make-hash-table :test #'eql))
        (out nil))
    (when (integerp space-id)
      (let ((fleet (cl-side2:client-fleet (store-client store))))
        (dolist (tb (cl-side2:fleet-list-tabs fleet :peer-id host-id :space-id space-id))
          (let ((tid (cl-side2:tab-id tb))
                (tt (cl-side2:tab-title tb)))
            (when (and (integerp tid) (> tid 0))
              (setf (gethash tid seen) (if (> (length tt) 0) tt (format nil "tab-~D" tid)))))))
      (dolist (a (store-agents store))
        (when (and (or (null host-id) (string= host-id "") (string= (agent-host a) host-id))
                   (eql (agent-space-id a) space-id)
                   (integerp (agent-tab-id a))
                   (> (agent-tab-id a) 0))
          (unless (gethash (agent-tab-id a) seen)
            (setf (gethash (agent-tab-id a) seen)
                  (if (> (length (agent-tab-title a)) 0)
                      (agent-tab-title a)
                      (format nil "tab-~D" (agent-tab-id a)))))))
      (maphash (lambda (tid title) (push (cons tid title) out)) seen))
    (sort out #'< :key #'car)))

(defun tab-sibling-agents (app &optional agent)
  "Return ordered list of live/visible sibling agents sharing the same (host, tab-id) as AGENT."
  (let* ((st (app-store app))
         (a (or agent (current-agent app)))
         (nd (when (null a) (desk-focused-node app)))
         (h (cond (a (agent-host a))
                  ((and nd (eq (desk-node-kind nd) :tab)) (second (desk-node-key nd)))
                  (t nil)))
         (tid (cond (a (agent-tab-id a))
                    ((and nd (eq (desk-node-kind nd) :tab))
                     (let ((v (fourth (desk-node-key nd)))) (when (integerp v) v)))
                    (t nil))))
    (when (and h (integerp tid) (> tid 0))
      (let* ((shells (tab-shells-for st h tid))
             (order (loop for sh in shells
                          when (integerp (cl-side2:pane-session-id sh))
                            collect (cl-side2:pane-session-id sh)))
             (matches (remove-if-not (lambda (x)
                                       (and (string= (agent-host x) h)
                                            (eql (agent-tab-id x) tid)))
                                     (store-agents st))))
        (sort (copy-list matches)
              (lambda (x y)
                (let ((px (position (agent-session-id x) order :test #'eql))
                      (py (position (agent-session-id y) order :test #'eql)))
                  (cond
                    ((and px py) (< px py))
                    (px t)
                    (py nil)
                    (t (< (agent-session-id x) (agent-session-id y)))))))))))

(defun cycle-tab-shell (app delta)
  "Cycle sibling shells inside the current tab by DELTA (+1 or -1), emitting tab.select_shell."
  (let* ((st (app-store app))
         (cur (current-agent app))
         (sibs (tab-sibling-agents app cur))
         (n (length sibs)))
    (when (> n 1)
      (let* ((pos (or (and cur (position cur sibs :test #'eq)) 0))
             (next-idx (mod (+ pos n delta) n))
             (target (nth next-idx sibs))
             (tid (agent-tab-id target))
             (h (agent-host target)))
        (select-agent app target)
        (send-tab-select-shell st tid :host h :session-id (agent-session-id target) :index next-idx)
        (pulse-tx-led app)
        (when (eq (app-room app) :terminal)
          (let ((g (app-grid app)))
            (send-terminal-attach st target (cell-grid-cols g) (max 10 (- (cell-grid-rows g) 3)))))
        (setf (app-last-echo app)
              (format nil "(select-shell tab#~D [~D/~D] #~D ~A)"
                      tid (1+ next-idx) n (agent-session-id target) (agent-display-name target))
              (app-dirty app) t)
        target))))

(defun sync-create-dialog-tab! (app)
  (let* ((tbs (tabs-for-space (app-store app) (app-dlg-host app) (app-dlg-space-id app)))
         (cur (app-dlg-tab-id app)))
    (unless (and (integerp cur) (find cur tbs :key #'car :test #'eql))
      (setf (app-dlg-tab-id app) (when tbs (caar tbs))))))

(defun sync-create-dialog-space! (app)
  (let* ((sps (spaces-for-host (app-store app) (app-dlg-host app)))
         (cur (app-dlg-space-id app)))
    (unless (and cur (find cur sps :key #'space-id :test #'eql))
      (setf (app-dlg-space-id app) (when sps (space-id (first sps))))))
  (sync-create-dialog-tab! app))

(defun open-create-dialog (app &key kind)
  "Open the Add Space / Add Tab / Add Shell modal pre-filled from the focused Desk tree node."
  (let* ((st (app-store app))
         (nd (desk-focused-node app))
         (sel (current-agent app))
         (h (cond
              ((and nd (eq (desk-node-kind nd) :host)) (second (desk-node-key nd)))
              ((and nd (member (desk-node-kind nd) '(:space :tab))) (second (desk-node-key nd)))
              ((and nd (eq (desk-node-kind nd) :agent) (desk-node-agent nd)) (agent-host (desk-node-agent nd)))
              (sel (agent-host sel))
              (t (first (host-ids-list st)))))
         (sp-id (cond
                  ((and nd (eq (desk-node-kind nd) :space))
                   (let ((v (third (desk-node-key nd)))) (when (integerp v) v)))
                  ((and nd (eq (desk-node-kind nd) :tab))
                   (let ((v (third (desk-node-key nd)))) (when (integerp v) v)))
                  ((and nd (eq (desk-node-kind nd) :agent) (desk-node-agent nd))
                   (agent-space-id (desk-node-agent nd)))
                  (sel (agent-space-id sel))
                  (t nil)))
         (tb-id (cond
                  ((and nd (eq (desk-node-kind nd) :tab))
                   (let ((v (fourth (desk-node-key nd)))) (when (integerp v) v)))
                  ((and nd (eq (desk-node-kind nd) :agent) (desk-node-agent nd))
                   (agent-tab-id (desk-node-agent nd)))
                  (sel (agent-tab-id sel))
                  (t nil)))
         (eff-kind (or kind
                       (cond
                         ((and nd (eq (desk-node-kind nd) :host)) :space)
                         ((and nd (eq (desk-node-kind nd) :space)) :tab)
                         ((and nd (member (desk-node-kind nd) '(:tab :agent))) :shell)
                         ((null (spaces-for-host st h)) :space)
                         (t :tab)))))
    (setf (app-dialog-mode app) :create
          (app-dlg-kind app) eff-kind
          (app-dlg-field app) 0
          (app-dlg-host app) (or h (store-server-host st))
          (app-dlg-space-id app) sp-id
          (app-dlg-tab-id app) tb-id
          (app-dlg-template app) "shell"
          (app-dlg-name app) ""
          (app-dlg-cwd app) ""
          (app-jump-mode app) nil
          (app-dirty app) t)
    (sync-create-dialog-space! app)))

(defun sync-delete-dialog-meta! (app)
  (let* ((st (app-store app))
         (h (app-dlg-host app))
         (kind (app-dlg-kind app)))
    (case kind
      (:shell
       (let ((a (or (app-dlg-target-agent app)
                    (and (app-dlg-session-id app) (find-agent st h (app-dlg-session-id app))))))
         (setf (app-dlg-target-agent app) a
               (app-dlg-target-count app) (if a 1 0)
               (app-dlg-target-label app)
               (if a
                   (format nil "~A · ~A (#~D) @ ~A"
                           (agent-harness a) (agent-display-name a) (agent-session-id a) (agent-host a))
                   "No shell selected"))))
      (:tab
       (let* ((tid (app-dlg-tab-id app))
              (kids (remove-if-not (lambda (a) (and (string= (agent-host a) h) (equal (agent-tab-id a) tid)))
                                   (store-agents st)))
              (tt (or (loop for a in kids when (> (length (agent-tab-title a)) 0) return (agent-tab-title a))
                      (if tid (format nil "tab-~D" tid) "(no tab)"))))
         (setf (app-dlg-target-count app) (length kids)
               (app-dlg-target-label app)
               (if tid
                   (format nil "Tab ~A (#~D) @ ~A" tt tid h)
                   "No tab_id available for this item"))))
      (:space
       (let* ((spid (app-dlg-space-id app))
              (kids (remove-if-not (lambda (a) (and (string= (agent-host a) h) (equal (agent-space-id a) spid)))
                                   (store-agents st)))
              (sn (or (space-name-for st h spid) "")))
         (setf (app-dlg-target-count app) (length kids)
               (app-dlg-target-label app)
               (if spid
                   (format nil "Space ~A (#~D) @ ~A"
                           (if (> (length sn) 0) sn (format nil "space-~D" spid)) spid h)
                   "No space_id available for this item")))))))

(defun open-delete-dialog (app)
  "Open Delete Shell / Delete Tab / Delete Space confirmation modal for the focused Desk item."
  (let* ((nd (desk-focused-node app))
         (sel (current-agent app))
         (kind nil)
         (h nil)
         (sp-id nil)
         (tb-id nil)
         (sid nil)
         (ag nil))
    (cond
      ((and nd (eq (desk-node-kind nd) :space))
       (let ((v (third (desk-node-key nd))))
         (when (integerp v)
           (setf kind :space h (second (desk-node-key nd)) sp-id v))))
      ((and nd (eq (desk-node-kind nd) :tab))
       (let ((sv (third (desk-node-key nd)))
             (tv (fourth (desk-node-key nd))))
         (setf h (second (desk-node-key nd))
               sp-id (when (integerp sv) sv)
               tb-id (when (integerp tv) tv)
               kind (cond (tb-id :tab) (sp-id :space) (t nil)))))
      ((and nd (eq (desk-node-kind nd) :agent) (desk-node-agent nd))
       (setf ag (desk-node-agent nd)))
      ((and nd (member (desk-node-kind nd) '(:host :unread)))
       (setf (app-last-echo app) "; select a Space, Tab, or Shell to delete"
             (app-dirty app) t)
       (return-from open-delete-dialog nil))
      (sel (setf ag sel)))
    (when ag
      (setf kind :shell
            h (agent-host ag)
            sp-id (agent-space-id ag)
            tb-id (agent-tab-id ag)
            sid (agent-session-id ag)))
    (unless kind
      (setf (app-last-echo app) "; nothing deletable selected"
            (app-dirty app) t)
      (return-from open-delete-dialog nil))
    (setf (app-dialog-mode app) :delete
          (app-dlg-kind app) kind
          (app-dlg-host app) (or h "")
          (app-dlg-space-id app) sp-id
          (app-dlg-tab-id app) tb-id
          (app-dlg-session-id app) sid
          (app-dlg-target-agent app) ag
          (app-jump-mode app) nil
          (app-dirty app) t)
    (sync-delete-dialog-meta! app)))

(defun sync-rename-dialog-meta! (app &optional (prefill-name t))
  (let* ((st (app-store app))
         (h (app-dlg-host app))
         (kind (app-dlg-kind app)))
    (case kind
      (:shell
       (let ((a (or (app-dlg-target-agent app)
                    (and (app-dlg-session-id app) (find-agent st h (app-dlg-session-id app))))))
         (setf (app-dlg-target-agent app) a
               (app-dlg-target-label app)
               (if a
                   (format nil "Shell #~D (~A) @ ~A" (agent-session-id a) (agent-harness a) h)
                   "No shell selected"))
         (when prefill-name
           (setf (app-dlg-name app) (if a (or (agent-pane-name a) "") "")))))
      (:tab
       (let* ((tid (app-dlg-tab-id app))
              (kids (remove-if-not (lambda (a) (and (string= (agent-host a) h) (equal (agent-tab-id a) tid)))
                                   (store-agents st)))
              (tt (or (loop for a in kids when (> (length (agent-tab-title a)) 0) return (agent-tab-title a))
                      "")))
         (setf (app-dlg-target-label app)
               (if tid
                   (format nil "Tab #~D (~A) @ ~A" tid (if (> (length tt) 0) tt "untitled") h)
                   "No tab selected"))
         (when prefill-name
           (setf (app-dlg-name app) tt))))
      (:space
       (let* ((spid (app-dlg-space-id app))
              (sn (or (and spid (space-name-for st h spid)) "")))
         (setf (app-dlg-target-label app)
               (if spid
                   (format nil "Space #~D (~A) @ ~A" spid (if (> (length sn) 0) sn "unnamed") h)
                   "No space selected"))
         (when prefill-name
           (setf (app-dlg-name app) sn)))))))

(defun open-rename-dialog (app)
  "Open context-aware Rename Shell / Tab / Space modal pre-filled from the focused Desk node."
  (let* ((nd (desk-focused-node app))
         (sel (current-agent app))
         (kind nil)
         (h nil)
         (sp-id nil)
         (tb-id nil)
         (sid nil)
         (ag nil))
    (cond
      ((and nd (eq (desk-node-kind nd) :space))
       (let ((v (third (desk-node-key nd))))
         (when (integerp v)
           (setf kind :space h (second (desk-node-key nd)) sp-id v))))
      ((and nd (eq (desk-node-kind nd) :tab))
       (let* ((sv (third (desk-node-key nd)))
              (tv (fourth (desk-node-key nd)))
              (first-ag (first (desk-node-agents nd))))
         (setf h (second (desk-node-key nd))
               sp-id (when (integerp sv) sv)
               tb-id (when (integerp tv) tv)
               ag first-ag
               sid (when first-ag (agent-session-id first-ag))
               kind (cond (tb-id :tab) (first-ag :shell) (sp-id :space) (t nil)))))
      ((and nd (eq (desk-node-kind nd) :agent) (desk-node-agent nd))
       (setf ag (desk-node-agent nd)))
      ((and nd (member (desk-node-kind nd) '(:host :unread)))
       (setf (app-last-echo app) "; select a Space, Tab, or Shell to rename"
             (app-dirty app) t)
       (return-from open-rename-dialog nil))
      (sel (setf ag sel)))
    (when (and ag (null kind))
      (setf kind :shell
            h (agent-host ag)
            sp-id (agent-space-id ag)
            tb-id (agent-tab-id ag)
            sid (agent-session-id ag)))
    (unless kind
      (setf (app-last-echo app) "; nothing renamable selected"
            (app-dirty app) t)
      (return-from open-rename-dialog nil))
    (setf (app-dialog-mode app) :rename
          (app-dlg-kind app) kind
          (app-dlg-field app) 1
          (app-dlg-host app) (or h "")
          (app-dlg-space-id app) sp-id
          (app-dlg-tab-id app) tb-id
          (app-dlg-session-id app) sid
          (app-dlg-target-agent app) ag
          (app-jump-mode app) nil
          (app-dirty app) t)
    (sync-rename-dialog-meta! app t)))

(defun create-dialog-fields (app)
  (case (app-dlg-kind app)
    (:space '(:kind :host :template :name :cwd))
    (:shell '(:kind :host :space :tab :name :cwd))
    (t      '(:kind :host :space :template :name :cwd))))

(defun render-desk-dialog (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (bar-bg (theme-color th :bar))
         (sel-bg (theme-color th :sel))
         (err-bg (theme-color th :err-bg))
         (fg (theme-color th :fg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber))
         (green (theme-color th :green))
         (red (theme-color th :red)))
    (setf (cell-grid-cursor-visible g) nil)
    (cond
      ((eq (app-dialog-mode app) :create)
       (let* ((fields (create-dialog-fields app))
              (nf (length fields))
              (fidx (max 0 (min (1- nf) (app-dlg-field app))))
              (w (max 54 (min 74 (- cols 8))))
              (h (+ 8 (* nf 2)))
              (x0 (floor (- cols w) 2))
              (y0 (max 2 (floor (- rows h) 2)))
              (st (app-store app)))
         (setf (app-dlg-field app) fidx)
         (grid-fill-rect g y0 x0 h w bg2 fg)
         (grid-draw-box g y0 x0 h w cyan bg2 :double t :shadow-bg bg)
         (grid-put g (1+ y0) (+ x0 2)
                   (format nil "ADD SPACE / TAB / SHELL  (~A)"
                           (protocol-subprotocol-string (store-protocol st)))
                   cyan bg2 +attr-bold+ (- w 4))
         (grid-hline g (+ y0 2) (1+ x0) (- w 2) rule bg2)
         (loop for fk in fields for i from 0
               for ry = (+ y0 4 (* i 2))
               for foc = (= i fidx)
               for vbg = (if foc sel-bg bg) do
                 (let ((lbl (case fk
                              (:kind     "KIND")
                              (:host     "HOST")
                              (:space    "SPACE")
                              (:tab      "TAB")
                              (:template "TEMPLATE")
                              (:name     (case (app-dlg-kind app)
                                           (:space "NAME*")
                                           (:shell "NAME")
                                           (t      "TITLE")))
                              (:cwd      "CWD")))
                       (val (case fk
                              (:kind
                               (case (app-dlg-kind app)
                                 (:space "< Space >")
                                 (:shell "< Shell (in Tab) >")
                                 (t      "< Tab / Agent >")))
                              (:host
                               (format nil "< ~A >" (app-dlg-host app)))
                              (:space
                               (let* ((spid (app-dlg-space-id app))
                                      (sn (and spid (space-name-for st (app-dlg-host app) spid))))
                                 (if spid
                                     (format nil "< ~A (#~D) >" (if (> (length sn) 0) sn "space") spid)
                                     "< (no spaces — pick KIND=Space) >")))
                              (:tab
                               (let* ((tid (app-dlg-tab-id app))
                                      (tbs (tabs-for-space st (app-dlg-host app) (app-dlg-space-id app)))
                                      (pair (and (integerp tid) (assoc tid tbs :test #'eql))))
                                 (if pair
                                     (format nil "< ~A (#~D) >" (cdr pair) (car pair))
                                     "< (new tab) >")))
                              (:template
                               (format nil "< ~A >" (app-dlg-template app)))
                              (:name (app-dlg-name app))
                              (:cwd  (app-dlg-cwd app)))))
                   (grid-put g ry (+ x0 2) lbl (if foc cyan dim) bg2 +attr-bold+ 10)
                   (grid-fill g ry (+ x0 13) (- w 15) vbg fg-s)
                   (grid-put g ry (+ x0 14) val
                             (cond ((member fk '(:kind :template :tab)) (if foc amber fg-s))
                                   (foc fg-s)
                                   (t fg))
                             vbg (if foc +attr-bold+ 0) (- w 17))
                   (when (and foc (member fk '(:name :cwd)))
                     (setf (cell-grid-cursor-x g) (min (+ x0 w -3) (+ x0 14 (length val)))
                           (cell-grid-cursor-y g) ry
                           (cell-grid-cursor-visible g) t))))
         (let ((fy (+ y0 h -2)))
           (grid-fill g fy (1+ x0) (- w 2) bar-bg dim)
           (grid-put g fy (+ x0 2) "[Tab/Up/Dn] field   [Left/Right] cycle   [Enter] create   [Esc] cancel"
                     dim bar-bg 0 (- w 4)))))

      ((eq (app-dialog-mode app) :delete)
       (let* ((w (max 56 (min 76 (- cols 8))))
              (h 12)
              (x0 (floor (- cols w) 2))
              (y0 (max 2 (floor (- rows h) 2)))
              (kind (app-dlg-kind app))
              (cnt (app-dlg-target-count app))
              (severe (or (eq kind :space) (> cnt 1)))
              (d-bg (if severe err-bg bg2))
              (b-col (if severe red amber))
              (hdr (case kind
                     (:space "CONFIRM DELETE SPACE")
                     (:tab   "CONFIRM DELETE TAB")
                     (t      "CONFIRM DELETE SHELL")))
              (warn-msg (case kind
                          (:space (format nil "Permanently deletes this space and ~D active terminal~:P!" cnt))
                          (:tab   (format nil "Closes this tab and ~D terminal session~:P inside it." cnt))
                          (t      "Closes this terminal session (SIGHUP to remote process)."))))
         (grid-fill-rect g y0 x0 h w d-bg fg-s)
         (grid-draw-box g y0 x0 h w b-col d-bg :double t :shadow-bg bg)
         (grid-put g (+ y0 1) (+ x0 2) (format nil "! ~A" hdr) b-col
                   d-bg +attr-bold+ (- w 4))
         (grid-hline g (+ y0 2) (1+ x0) (- w 2) rule d-bg)
         (grid-put g (+ y0 4) (+ x0 3) "TARGET:" dim d-bg +attr-bold+)
         (grid-put g (+ y0 4) (+ x0 12) (app-dlg-target-label app) fg-s d-bg +attr-bold+ (- w 14))
         (grid-put g (+ y0 6) (+ x0 3) warn-msg b-col d-bg 0 (- w 6))
         (grid-put g (+ y0 8) (+ x0 3) "Scope: [Left/Right] switch Shell / Tab / Space when available"
                   dim d-bg 0 (- w 6))
         (let ((fy (+ y0 h -2)))
           (grid-fill g fy (1+ x0) (- w 2) bar-bg fg-s)
           (grid-put g fy (+ x0 3) "[y] CONFIRM DELETE" b-col bar-bg +attr-bold+)
           (grid-put g fy (+ x0 26) "[n / Esc] Cancel (safe default)" green bar-bg +attr-bold+ (- w 28)))))

      ((eq (app-dialog-mode app) :rename)
       (let* ((w (max 58 (min 76 (- cols 8))))
              (h 12)
              (x0 (floor (- cols w) 2))
              (y0 (max 2 (floor (- rows h) 2)))
              (fidx (if (= (app-dlg-field app) 0) 0 1))
              (kind (app-dlg-kind app))
              (kind-str (case kind
                          (:space "< Space Name >")
                          (:tab   "< Tab Title >")
                          (t      "< Shell / Pane Name >")))
              (val (app-dlg-name app)))
         (grid-fill-rect g y0 x0 h w bg2 fg)
         (grid-draw-box g y0 x0 h w cyan bg2 :double t :shadow-bg bg)
         (grid-put g (1+ y0) (+ x0 2)
                   (format nil "RENAME SHELL / TAB / SPACE  (~A)"
                           (protocol-subprotocol-string (store-protocol (app-store app))))
                   cyan bg2 +attr-bold+ (- w 4))
         (grid-hline g (+ y0 2) (1+ x0) (- w 2) rule bg2)
         (let ((vbg (if (= fidx 0) sel-bg bg)))
           (grid-put g (+ y0 4) (+ x0 2) "SCOPE" (if (= fidx 0) cyan dim) bg2 +attr-bold+ 9)
           (grid-fill g (+ y0 4) (+ x0 12) (- w 14) vbg fg-s)
           (grid-put g (+ y0 4) (+ x0 13)
                     (format nil "~A  ~A" kind-str (app-dlg-target-label app))
                     (if (= fidx 0) amber fg-s) vbg (if (= fidx 0) +attr-bold+ 0) (- w 16)))
         (let ((vbg (if (= fidx 1) sel-bg bg)))
           (grid-put g (+ y0 6) (+ x0 2) (if (eq kind :tab) "TITLE" "NAME")
                     (if (= fidx 1) cyan dim) bg2 +attr-bold+ 9)
           (grid-fill g (+ y0 6) (+ x0 12) (- w 14) vbg fg-s)
           (grid-put g (+ y0 6) (+ x0 13) val fg-s vbg (if (= fidx 1) +attr-bold+ 0) (- w 16))
           (when (= fidx 1)
             (setf (cell-grid-cursor-x g) (min (+ x0 w -3) (+ x0 13 (length val)))
                   (cell-grid-cursor-y g) (+ y0 6)
                   (cell-grid-cursor-visible g) t)))
         (grid-put g (+ y0 8) (+ x0 3)
                   (if (eq kind :shell)
                       "Tip: Ctrl+U clears input; empty resets custom shell name."
                       "Tip: Ctrl+U clears input; Tab/Up switches Scope (Shell/Tab/Space).")
                   dim bg2 0 (- w 6))
         (let ((fy (+ y0 h -2)))
           (grid-fill g fy (1+ x0) (- w 2) bar-bg dim)
           (grid-put g fy (+ x0 2) "[Enter] rename   [Ctrl+U] clear   [Tab/Up] scope   [Esc] cancel"
                     dim bar-bg 0 (- w 4))))))))

(defun cycle-list-item (items current delta)
  (if (null items)
      current
      (let ((pos (or (position current items :test #'equal) 0)))
        (nth (mod (+ pos (length items) delta) (length items)) items))))

(defun submit-create-dialog (app)
  (let* ((st (app-store app))
         (kind (app-dlg-kind app))
         (host (app-dlg-host app))
         (name (string-trim '(#\Space #\Tab) (app-dlg-name app)))
         (cwd  (string-trim '(#\Space #\Tab) (app-dlg-cwd app)))
         (tmpl (if (eq kind :shell) "shell" (app-dlg-template app))))
    (cond
      ((eq kind :space)
       (if (zerop (length name))
           (setf (app-last-echo app) "; Space name is required" (app-dirty app) t)
           (progn
             (send-space-create st host name :cwd cwd :template tmpl)
             (pulse-tx-led app)
             (setf (app-dialog-mode app) nil
                   (app-last-echo app) (format nil "(space.create ~S @~A ~A)" name host tmpl)
                   (app-dirty app) t)
             (trigger-action-flash app))))
      ((eq kind :shell)
       (let ((tid (app-dlg-tab-id app))
             (spid (app-dlg-space-id app)))
         (cond
           ((integerp tid)
            (send-tab-add-shell st tid :host host :name name :cwd cwd)
            (pulse-tx-led app)
            (setf (app-dialog-mode app) nil
                  (app-last-echo app) (format nil "(tab.add_shell tab#~D ~@[~S ~]@~A)"
                                              tid (and (> (length name) 0) name) host)
                  (app-dirty app) t)
            (trigger-action-flash app))
           ((integerp spid)
            (send-tab-create st spid "shell" :host host :cwd cwd :title name)
            (pulse-tx-led app)
            (setf (app-dialog-mode app) nil
                  (app-last-echo app) (format nil "(tab.create space#~D shell @~A)" spid host)
                  (app-dirty app) t)
            (trigger-action-flash app))
           (t
            (setf (app-last-echo app) "; No tab or space on this host — pick KIND=Space first"
                  (app-dirty app) t)))))
      (t
       (let ((spid (app-dlg-space-id app)))
         (if (null spid)
             (setf (app-last-echo app) "; No space on this host — pick KIND=Space first" (app-dirty app) t)
             (progn
               (send-tab-create st spid tmpl :host host :cwd cwd :title name)
               (pulse-tx-led app)
               (setf (app-dialog-mode app) nil
                     (app-last-echo app) (format nil "(tab.create space#~D ~A @~A)" spid tmpl host)
                     (app-dirty app) t)
               (trigger-action-flash app))))))))

(defun submit-delete-dialog (app)
  (let ((st (app-store app))
        (kind (app-dlg-kind app))
        (h (app-dlg-host app)))
    (case kind
      (:shell
       (let ((a (app-dlg-target-agent app)))
         (when a
           (send-terminal-close st a)
           (pulse-tx-led app)
           (setf (app-last-echo app) (format nil "(terminal.close #~D @~A)" (agent-session-id a) (agent-host a))))))
      (:tab
       (when (integerp (app-dlg-tab-id app))
         (send-tab-close st h (app-dlg-tab-id app))
         (pulse-tx-led app)
         (setf (app-last-echo app) (format nil "(tab.close #~D @~A)" (app-dlg-tab-id app) h))))
      (:space
       (when (integerp (app-dlg-space-id app))
         (send-space-delete st h (app-dlg-space-id app))
         (pulse-tx-led app)
         (setf (app-last-echo app) (format nil "(space.delete #~D @~A)" (app-dlg-space-id app) h)))))
    (setf (app-dialog-mode app) nil
          (app-dirty app) t)
    (trigger-action-flash app)))

(defun submit-rename-dialog (app)
  (let* ((st (app-store app))
         (kind (app-dlg-kind app))
         (h (app-dlg-host app))
         (clean (string-trim '(#\Space #\Tab #\Return #\Newline) (or (app-dlg-name app) ""))))
    (case kind
      (:shell
       (let ((a (app-dlg-target-agent app)))
         (when a
           (side2-rename-terminal st a clean)
           (pulse-tx-led app)
           (setf (app-dialog-mode app) nil
                 (app-last-echo app) (if (> (length clean) 0)
                                         (format nil "(rename-terminal #~D ~S)" (agent-session-id a) clean)
                                         (format nil "(rename-terminal #~D :clear)" (agent-session-id a)))
                 (app-dirty app) t)
           (trigger-action-flash app))))
      (:tab
       (cond
         ((not (integerp (app-dlg-tab-id app)))
          (setf (app-last-echo app) "; no tab_id for this item" (app-dirty app) t))
         ((zerop (length clean))
          (setf (app-last-echo app) "; Tab title is required" (app-dirty app) t))
         (t
          (side2-rename-tab st h (app-dlg-tab-id app) clean)
          (pulse-tx-led app)
          (setf (app-dialog-mode app) nil
                (app-last-echo app) (format nil "(rename-tab #~D ~S)" (app-dlg-tab-id app) clean)
                (app-dirty app) t)
          (trigger-action-flash app))))
      (:space
       (cond
         ((not (integerp (app-dlg-space-id app)))
          (setf (app-last-echo app) "; no space_id for this item" (app-dirty app) t))
         ((zerop (length clean))
          (setf (app-last-echo app) "; Space name is required" (app-dirty app) t))
         (t
          (side2-rename-space st h (app-dlg-space-id app) clean)
          (pulse-tx-led app)
          (setf (app-dialog-mode app) nil
                (app-last-echo app) (format nil "(rename-space #~D ~S)" (app-dlg-space-id app) clean)
                (app-dirty app) t)
          (trigger-action-flash app)))))))

(defun handle-desk-dialog-key (app key)
  (cond
    ((eq key :esc)
     (setf (app-dialog-mode app) nil (app-last-echo app) "; cancelled" (app-dirty app) t))
    ((eq (app-dialog-mode app) :delete)
     (cond
       ((member key '(#\y #\Y))
        (submit-delete-dialog app))
       ((or (member key '(#\n #\N)) (eq key :enter))
        (setf (app-dialog-mode app) nil (app-last-echo app) "; delete cancelled" (app-dirty app) t))
       ((or (eq key :left) (eq key :right) (eql key #\h) (eql key #\l))
        (let* ((avail (remove nil
                              (list (when (app-dlg-target-agent app) :shell)
                                    (when (integerp (app-dlg-tab-id app)) :tab)
                                    (when (integerp (app-dlg-space-id app)) :space))))
               (delta (if (or (eq key :left) (eql key #\h)) -1 1)))
          (when (> (length avail) 1)
            (setf (app-dlg-kind app) (cycle-list-item avail (app-dlg-kind app) delta)
                  (app-dirty app) t)
            (sync-delete-dialog-meta! app))))))
    ((eq (app-dialog-mode app) :rename)
     (let ((fidx (if (= (app-dlg-field app) 0) 0 1)))
       (cond
         ((or (eq key :tab) (eq key :shift-tab) (eq key :up) (eq key :down))
          (setf (app-dlg-field app) (if (= fidx 0) 1 0) (app-dirty app) t))
         ((eq key :enter)
          (submit-rename-dialog app))
         ((and (= fidx 0) (or (eq key :left) (eq key :right) (eql key #\h) (eql key #\l) (eql key #\Space)))
          (let* ((avail (remove nil
                                (list (when (app-dlg-target-agent app) :shell)
                                      (when (integerp (app-dlg-tab-id app)) :tab)
                                      (when (integerp (app-dlg-space-id app)) :space))))
                 (delta (if (or (eq key :left) (eql key #\h)) -1 1)))
            (when (> (length avail) 1)
              (setf (app-dlg-kind app) (cycle-list-item avail (app-dlg-kind app) delta)
                    (app-dirty app) t)
              (sync-rename-dialog-meta! app t))))
         ((eq key :backspace)
          (let ((s (app-dlg-name app)))
            (when (> (length s) 0)
              (setf (app-dlg-field app) 1
                    (app-dlg-name app) (subseq s 0 (1- (length s)))
                    (app-dirty app) t))))
         ((equal key '(:ctrl #\u))
          (setf (app-dlg-field app) 1 (app-dlg-name app) "" (app-dirty app) t))
         ((characterp key)
          (setf (app-dlg-field app) 1
                (app-dlg-name app) (concatenate 'string (app-dlg-name app) (string key))
                (app-dirty app) t)))))
    ((eq (app-dialog-mode app) :create)
     (let* ((fields (create-dialog-fields app))
            (nf (length fields))
            (fidx (max 0 (min (1- nf) (app-dlg-field app))))
            (fk (nth fidx fields))
            (st (app-store app)))
       (cond
         ((or (eq key :tab) (eq key :down))
          (setf (app-dlg-field app) (mod (1+ fidx) nf) (app-dirty app) t))
         ((or (eq key :shift-tab) (eq key :up))
          (setf (app-dlg-field app) (mod (+ fidx nf -1) nf) (app-dirty app) t))
         ((eq key :enter)
          (submit-create-dialog app))
         ((and (member fk '(:kind :host :space :tab :template))
               (or (eq key :left) (eq key :right) (eql key #\Space)))
          (let ((delta (if (eq key :left) -1 1)))
            (case fk
              (:kind
               (setf (app-dlg-kind app) (cycle-list-item '(:space :tab :shell) (app-dlg-kind app) delta))
               (when (eq (app-dlg-kind app) :shell) (setf (app-dlg-template app) "shell"))
               (sync-create-dialog-space! app))
              (:host
               (setf (app-dlg-host app) (cycle-list-item (host-ids-list st) (app-dlg-host app) delta))
               (sync-create-dialog-space! app))
              (:space
               (let ((sp-ids (mapcar #'space-id (spaces-for-host st (app-dlg-host app)))))
                 (when sp-ids
                   (setf (app-dlg-space-id app) (cycle-list-item sp-ids (app-dlg-space-id app) delta))
                   (sync-create-dialog-tab! app))))
              (:tab
               (let ((tb-ids (mapcar #'car (tabs-for-space st (app-dlg-host app) (app-dlg-space-id app)))))
                 (when tb-ids
                   (setf (app-dlg-tab-id app) (cycle-list-item tb-ids (app-dlg-tab-id app) delta)))))
              (:template
               (let ((tmpls (if (eq (app-dlg-kind app) :space)
                                '("shell" "claude" "codex" "agy" "none")
                                '("shell" "claude" "codex" "agy"))))
                 (setf (app-dlg-template app) (cycle-list-item tmpls (app-dlg-template app) delta))))))
          (setf (app-dirty app) t))
         ((eq key :backspace)
          (case fk
            (:name (let ((s (app-dlg-name app)))
                     (when (> (length s) 0) (setf (app-dlg-name app) (subseq s 0 (1- (length s))) (app-dirty app) t))))
            (:cwd  (let ((s (app-dlg-cwd app)))
                     (when (> (length s) 0) (setf (app-dlg-cwd app) (subseq s 0 (1- (length s))) (app-dirty app) t))))))
         ((equal key '(:ctrl #\u))
          (case fk
            (:name (setf (app-dlg-name app) "" (app-dirty app) t))
            (:cwd  (setf (app-dlg-cwd app) "" (app-dirty app) t))))
         ((characterp key)
          (case fk
            (:name (setf (app-dlg-name app) (concatenate 'string (app-dlg-name app) (string key)) (app-dirty app) t))
            (:cwd  (setf (app-dlg-cwd app)  (concatenate 'string (app-dlg-cwd app)  (string key)) (app-dirty app) t)))))))))

;;; ============================================================================
;;; Global Prompt V2 Interactive Modal (side2_ask_user)
;;; ============================================================================

(defun %prompt-trim (s)
  (string-trim '(#\Space #\Tab #\Return #\Newline) (or s "")))

(defun %prompt-step-item (pm &optional (step (prompt-modal-step pm)))
  (let* ((items (question-effective-items (prompt-modal-question pm)))
         (idx (max 0 (min (1- (length items)) step))))
    (nth idx items)))

(defun %prompt-step-draft (pm &optional (step (prompt-modal-step pm)))
  (let* ((ds (prompt-modal-drafts pm))
         (idx (max 0 (min (1- (length ds)) step))))
    (aref ds idx)))

(defun %prompt-step-allows-custom-p (item)
  (or (cl-side2:prompt-question-allow-custom-p item)
      (null (cl-side2:prompt-question-options item))))

(defun %prompt-step-row-count (item)
  (+ (length (cl-side2:prompt-question-options item))
     (if (%prompt-step-allows-custom-p item) 1 0)))

(defun %prompt-step-answered-p (item draft)
  (let ((multi (cl-side2:prompt-question-multi-select-p item))
        (sel (prompt-draft-selected draft))
        (ctxt (%prompt-trim (prompt-draft-custom-text draft))))
    (if multi
        (or (plusp (length sel)) (plusp (length ctxt)))
        (or (and (prompt-draft-use-custom draft) (plusp (length ctxt)))
            (plusp (length sel))
            (and (null (cl-side2:prompt-question-options item))
                 (plusp (length ctxt)))))))

(defun %prompt-default-cursor (item draft)
  (let* ((opts (cl-side2:prompt-question-options item))
         (n-opts (length opts)))
    (cond
      ((zerop n-opts) 0)
      ((and (prompt-draft-use-custom draft) (%prompt-step-allows-custom-p item)) n-opts)
      ((prompt-draft-selected draft) (first (prompt-draft-selected draft)))
      (t (or (position-if #'cl-side2:prompt-option-recommended-p opts) 0)))))

(defun %prompt-save-draft! (app pm)
  (when pm
    (setf (gethash (question-key (prompt-modal-question pm)) (app-prompt-drafts app))
          (list (prompt-modal-step pm)
                (prompt-modal-cursor pm)
                (prompt-modal-scroll pm)
                (prompt-modal-drafts pm)))))

(defun sync-prompt-modal! (app)
  "Rebind open prompt modal to the live question object in store, or close if resolved externally."
  (let ((pm (app-prompt-modal app)))
    (when pm
      (let* ((st (app-store app))
             (qkey (question-key (prompt-modal-question pm)))
             (live (find qkey (store-questions st) :key #'question-key :test #'equal)))
        (if live
            (setf (prompt-modal-question pm) live)
            (progn
              (remhash qkey (app-prompt-drafts app))
              (setf (app-prompt-modal app) nil
                    (app-last-echo app) "; prompt resolved"
                    (app-dirty app) t)))))))

(defun open-prompt-modal (app &optional question)
  "Open (or focus) the global Prompt V2 interactive modal for QUESTION or current/first pending prompt."
  (sync-globals app)
  (let* ((st (app-store app))
         (cur (current-agent app))
         (q (or question
                (and cur (agent-question st cur))
                (first (store-questions st)))))
    (unless q
      (setf (app-last-echo app) "; no pending side2_ask_user prompts"
            (app-dirty app) t)
      (return-from open-prompt-modal nil))
    ;; Ensure Q is the live instance in store-questions
    (let ((live (find (question-key q) (store-questions st) :key #'question-key :test #'equal)))
      (when live (setf q live)))
    (let* ((items (question-effective-items q))
           (n (length items))
           (saved (gethash (question-key q) (app-prompt-drafts app)))
           (drafts (if (and saved (= (length (fourth saved)) n))
                       (fourth saved)
                       (let ((v (make-array n)))
                         (dotimes (i n v)
                           (setf (aref v i) (make-prompt-draft))))))
           (step (if saved (max 0 (min (1- n) (first saved))) 0))
           (it0 (nth step items))
           (d0 (aref drafts step))
           (cursor (if saved
                       (max 0 (min (max 0 (1- (%prompt-step-row-count it0))) (second saved)))
                       (%prompt-default-cursor it0 d0)))
           (auto-edit (null (cl-side2:prompt-question-options it0))))
      (setf (app-prompt-modal app)
            (make-prompt-modal :question q
                               :step step
                               :cursor cursor
                               :scroll (if saved (third saved) 0)
                               :editing-custom auto-edit
                               :drafts drafts)
            (app-f12-open app) nil
            (app-fuzzy-open app) nil
            (app-interactor-open app) nil
            (app-jump-mode app) nil
            (app-dirty app) t)
      (app-prompt-modal app))))

(defun minimize-prompt-modal! (app)
  (let ((pm (app-prompt-modal app)))
    (when pm
      (%prompt-save-draft! app pm)
      (setf (app-prompt-modal app) nil
            (app-last-echo app) "; prompt minimized (Alt+Q to resume)"
            (app-dirty app) t))))

(defun %prompt-set-step! (pm new-step)
  (let* ((items (question-effective-items (prompt-modal-question pm)))
         (n (length items))
         (idx (max 0 (min (1- n) new-step)))
         (it (nth idx items))
         (dr (aref (prompt-modal-drafts pm) idx)))
    (setf (prompt-modal-step pm) idx
          (prompt-modal-cursor pm) (%prompt-default-cursor it dr)
          (prompt-modal-scroll pm) 0
          (prompt-modal-editing-custom pm) (null (cl-side2:prompt-question-options it)))))

(defun submit-prompt-modal! (app)
  "Validate all steps in the open Prompt V2 modal and submit the answer to side2d."
  (sync-prompt-modal! app)
  (let ((pm (app-prompt-modal app)))
    (unless pm (return-from submit-prompt-modal! nil))
    (let* ((st (app-store app))
           (q (prompt-modal-question pm))
           (items (question-effective-items q))
           (n (length items))
           (drafts (prompt-modal-drafts pm)))
      ;; Check every step has an answer
      (loop for it in items for i from 0
            for dr = (aref drafts i)
            unless (%prompt-step-answered-p it dr) do
              (%prompt-set-step! pm i)
              (setf (app-last-echo app)
                    (if (> n 1)
                        (format nil "; please answer question ~D/~D before submitting" (1+ i) n)
                        "; select an option or type a custom answer first")
                    (app-dirty app) t)
              (return-from submit-prompt-modal! nil))
      (let ((ok
              (handler-case
                  (if (= n 1)
                      (let* ((it (first items))
                             (dr (aref drafts 0))
                             (multi (cl-side2:prompt-question-multi-select-p it))
                             (sel (sort (copy-list (prompt-draft-selected dr)) #'<))
                             (ctxt (%prompt-trim (prompt-draft-custom-text dr))))
                        (cond
                          (multi
                           (send-question-answer st q nil
                                                 :selected-indices (when sel sel)
                                                 :custom-text (when (plusp (length ctxt)) ctxt)))
                          ((and (plusp (length ctxt))
                                (or (prompt-draft-use-custom dr) (null sel)))
                           (send-question-answer st q nil :custom-text ctxt))
                          (t
                           (send-question-answer st q (first sel)))))
                      ;; Batched multi-question submission
                      (let ((batch
                              (loop for it in items for i from 0
                                    for dr = (aref drafts i)
                                    for multi = (cl-side2:prompt-question-multi-select-p it)
                                    for sel = (sort (copy-list (prompt-draft-selected dr)) #'<)
                                    for ctxt = (%prompt-trim (prompt-draft-custom-text dr))
                                    for qid = (cl-side2:prompt-question-id it)
                                    collect
                                    (let ((entry (list :question-index i)))
                                      (when (plusp (length qid))
                                        (setf entry (append (list :id qid) entry)))
                                      (cond
                                        (multi
                                         (when sel
                                           (setf entry (append entry (list :selected-indices sel))))
                                         (when (plusp (length ctxt))
                                           (setf entry (append entry (list :custom-text ctxt)))))
                                        ((and (plusp (length ctxt))
                                              (or (prompt-draft-use-custom dr) (null sel)))
                                         (setf entry (append entry (list :custom-text ctxt))))
                                        (t
                                         (setf entry (append entry (list :option-index (first sel))))))
                                      entry))))
                        (send-question-answer st q nil :answers batch)))
                (error (err)
                  (setf (app-last-echo app) (format nil "; prompt submit failed: ~A" err)
                        (app-dirty app) t)
                  nil))))
        (if ok
            (progn
              (remhash (question-key q) (app-prompt-drafts app))
              (setf (app-prompt-modal app) nil
                    (app-last-echo app)
                    (format nil "(prompt.answer #~D~A)"
                            (question-prompt-id q)
                            (if (> n 1) (format nil " ~D answers" n) ""))
                    (app-dirty app) t)
              (pulse-tx-led app)
              (trigger-action-flash app)
              t)
            (when (store-send-problem st)
              (setf (app-last-echo app) (store-send-problem st)
                    (app-dirty app) t)
              nil))))))

(defun cancel-prompt-modal! (app)
  "Cancel the active Prompt V2 question (sends :cancel t to side2d)."
  (sync-prompt-modal! app)
  (let ((pm (app-prompt-modal app)))
    (when pm
      (let* ((st (app-store app))
             (q (prompt-modal-question pm))
             (ok (handler-case (send-question-answer st q nil :cancel t)
                   (error (err)
                     (setf (app-last-echo app) (format nil "; cancel failed: ~A" err)
                           (app-dirty app) t)
                     nil))))
        (if ok
            (progn
              (remhash (question-key q) (app-prompt-drafts app))
              (setf (app-prompt-modal app) nil
                    (app-last-echo app) (format nil "(prompt.cancel #~D)" (question-prompt-id q))
                    (app-dirty app) t)
              (pulse-tx-led app)
              (trigger-action-flash app)
              t)
            (when (store-send-problem st)
              (setf (app-last-echo app) (store-send-problem st)
                    (app-dirty app) t)
              nil))))))

(defun %prompt-advance-or-submit! (app pm)
  (let* ((items (question-effective-items (prompt-modal-question pm)))
         (n (length items))
         (step (prompt-modal-step pm))
         (drafts (prompt-modal-drafts pm)))
    (if (= n 1)
        (submit-prompt-modal! app)
        (let ((next-unanswered
                (or (loop for i from (1+ step) below n
                          unless (%prompt-step-answered-p (nth i items) (aref drafts i))
                            return i)
                    (loop for i from 0 below step
                          unless (%prompt-step-answered-p (nth i items) (aref drafts i))
                            return i))))
          (if next-unanswered
              (progn
                (%prompt-set-step! pm next-unanswered)
                (setf (app-dirty app) t))
              (if (< step (1- n))
                  (progn
                    (%prompt-set-step! pm (1+ step))
                    (setf (app-dirty app) t))
                  (submit-prompt-modal! app)))))))

(defun %prompt-build-body-rows (pm inner-w)
  "Build virtual display rows for the active step of PM.
Returns (values rows-vector cursor-row-start cursor-row-end)."
  (let* ((q (prompt-modal-question pm))
         (it (%prompt-step-item pm))
         (dr (%prompt-step-draft pm))
         (opts (cl-side2:prompt-question-options it))
         (n-opts (length opts))
         (multi (cl-side2:prompt-question-multi-select-p it))
         (allow-custom (%prompt-step-allows-custom-p it))
         (cur (prompt-modal-cursor pm))
         (editing (prompt-modal-editing-custom pm))
         (sel-list (prompt-draft-selected dr))
         (ctxt (prompt-draft-custom-text dr))
         (use-custom (prompt-draft-use-custom dr))
         (qhdr (cl-side2:prompt-question-header it))
         (qtitle (question-title q))
         (qtext (if (plusp (length (cl-side2:prompt-question-text it)))
                    (cl-side2:prompt-question-text it)
                    (question-text q)))
         (rows nil)
         (cur-start nil)
         (cur-end nil))
    (flet ((emit (row) (push row rows)))
      (when (and (plusp (length qtitle)) (not (string= qtitle qhdr)))
        (emit (list :title qtitle)))
      (when (plusp (length qhdr))
        (emit (list :header qhdr)))
      (dolist (ln (wrap-text qtext (max 20 (- inner-w 2))))
        (emit (list :qline ln)))
      (emit (list :blank))
      (loop for opt in opts for oi from 0
            for label = (cl-side2:prompt-option-label opt)
            for desc = (cl-side2:prompt-option-description opt)
            for rec = (cl-side2:prompt-option-recommended-p opt)
            for is-sel = (and (not (and (not multi) use-custom))
                              (not (null (member oi sel-list))))
            for is-cur = (and (not editing) (= cur oi))
            for start-idx = (length rows) do
              (let* ((prefix-w 9)
                     (lbl-w (max 16 (- inner-w prefix-w (if rec 14 2))))
                     (wrapped (wrap-text label lbl-w)))
                (emit (list :opt-first oi (first wrapped) rec is-sel is-cur multi))
                (dolist (cln (rest wrapped))
                  (emit (list :opt-cont oi cln is-sel is-cur))))
              (when (plusp (length desc))
                (dolist (dln (wrap-text desc (max 16 (- inner-w 10))))
                  (emit (list :opt-desc oi dln is-sel is-cur))))
              (when is-cur
                (setf cur-start start-idx
                      cur-end (1- (length rows)))))
      (when allow-custom
        (when (plusp n-opts) (emit (list :blank)))
        (let* ((start-idx (length rows))
               (is-cur (or editing (= cur n-opts)))
               (has-txt (plusp (length (%prompt-trim ctxt))))
               (is-sel (or (and multi has-txt) (and (not multi) use-custom has-txt)))
               (ph (if (plusp (length (cl-side2:prompt-question-custom-placeholder it)))
                       (cl-side2:prompt-question-custom-placeholder it)
                       "Type your custom answer…")))
          (emit (list :custom-hdr editing is-cur is-sel (zerop n-opts)))
          (let ((disp (if (plusp (length ctxt))
                          (if editing (concatenate 'string ctxt "█") ctxt)
                          (if editing "█" ph))))
            (dolist (ln (wrap-text disp (max 18 (- inner-w 6))))
              (emit (list :custom-line ln editing is-cur (and (zerop (length ctxt)) (not editing))))))
          (when is-cur
            (setf cur-start start-idx
                  cur-end (1- (length rows)))))))
    (let ((vec (coerce (nreverse rows) 'vector)))
      (values vec (or cur-start 0) (or cur-end 0)))))

(defun render-prompt-modal (app)
  (sync-prompt-modal! app)
  (let ((pm (app-prompt-modal app)))
    (unless pm (return-from render-prompt-modal nil))
    (let* ((g (app-grid app))
           (cols (cell-grid-cols g))
           (rows (cell-grid-rows g))
           (th (app-theme app))
           (bg (theme-color th :bg))
           (bg2 (theme-color th :bg2))
           (bar-bg (theme-color th :bar))
           (sel-bg (theme-color th :sel))
           (err-bg (theme-color th :err-bg))
           (fg (theme-color th :fg))
           (fg-s (theme-color th :fg-strong))
           (dim (theme-color th :dim))
           (rule (theme-color th :rule))
           (cyan (theme-color th :cyan))
           (amber (theme-color th :amber))
           (green (theme-color th :green))
           (red (theme-color th :red))
           (st (app-store app))
           (q (prompt-modal-question pm))
           (ag (find-agent st (question-host q) (question-session-id q)))
           (items (question-effective-items q))
           (n-items (length items))
           (step (prompt-modal-step pm))
           (it (%prompt-step-item pm))
           (multi (cl-side2:prompt-question-multi-select-p it))
           (editing (prompt-modal-editing-custom pm))
           (w (max 56 (min 96 (- cols 6))))
           (inner-w (- w 4)))
      (setf (cell-grid-cursor-visible g) nil)
      (multiple-value-bind (body-vec cur-start cur-end)
          (%prompt-build-body-rows pm inner-w)
        (let* ((has-steps (> n-items 1))
               (chrome-h (+ (if has-steps 5 4) 3)) ; top border+hdr+(steps)+rule + bottom rule+buttons+border
               (max-h (max 12 (- rows 4)))
               (want-h (+ chrome-h (length body-vec)))
               (h (max 12 (min max-h want-h)))
               (body-h (max 3 (- h chrome-h)))
               (x0 (floor (- cols w) 2))
               (y0 (max 1 (floor (- rows h) 2)))
               (total-rows (length body-vec))
               (max-scroll (max 0 (- total-rows body-h)))
               (scr (max 0 (min max-scroll (prompt-modal-scroll pm)))))
          ;; Keep active cursor row visible inside viewport
          (when (< cur-start scr) (setf scr cur-start))
          (when (>= cur-end (+ scr body-h))
            (setf scr (min max-scroll (max 0 (- cur-end body-h -1)))))
          (setf (prompt-modal-scroll pm) scr)
          ;; Draw modal box + base hitbox covering modal body
          (grid-fill-rect g y0 x0 h w bg2 fg)
          (grid-draw-box g y0 x0 h w amber bg2 :double t :shadow-bg bg)
          (loop for ry from y0 below (+ y0 h) do
            (add-hitbox! app ry x0 (+ x0 w) :prompt-body))
          ;; Header row
          (let* ((src-lbl (if ag
                              (format nil "~A @ ~A :: ~A"
                                      (agent-harness ag) (agent-host ag) (agent-header-label ag))
                              (format nil "~A #~D" (question-host q) (question-session-id q))))
                 (mode-tag (cond (multi " [MULTI-SELECT]")
                                 ((null (cl-side2:prompt-question-options it)) " [FREE-FORM]")
                                 (t "")))
                 (hdr (format nil "▲ PROMPT #~D~A · ~A~A"
                              (question-prompt-id q)
                              (if has-steps (format nil " [~D/~D]" (1+ step) n-items) "")
                              src-lbl mode-tag)))
            (grid-put g (1+ y0) (+ x0 2) hdr amber bg2 +attr-bold+ (- w 4)))
          ;; Optional multi-question stepper bar
          (let ((body-y0 (+ y0 3)))
            (when has-steps
              (let ((sx (+ x0 2))
                    (srow (+ y0 2)))
                (grid-fill g srow (1+ x0) (- w 2) bar-bg fg)
                (loop for sit in items for si from 0
                      for sdr = (aref (prompt-modal-drafts pm) si)
                      for done = (%prompt-step-answered-p sit sdr)
                      for act = (= si step)
                      for shdr = (let ((sh (cl-side2:prompt-question-header sit)))
                                   (if (plusp (length sh))
                                       (if (> (length sh) 14) (subseq sh 0 14) sh)
                                       (format nil "Q~D" (1+ si))))
                      for pill = (format nil " ~A~D:~A "
                                         (cond (act "▸") (done "✓") (t " "))
                                         (1+ si) shdr)
                      while (< (+ sx (length pill)) (+ x0 w -2)) do
                        (grid-put g srow sx pill
                                  (cond (act bg) (done green) (t fg))
                                  (if act amber bar-bg)
                                  (if act +attr-bold+ 0))
                        (add-hitbox! app srow sx (+ sx (length pill)) (list :prompt-step si))
                        (incf sx (1+ (length pill)))))
              (grid-hline g (+ y0 3) (1+ x0) (- w 2) rule bg2)
              (setf body-y0 (+ y0 4)))
            (unless has-steps
              (grid-hline g (+ y0 2) (1+ x0) (- w 2) rule bg2))
            ;; Scrollable body
            (loop for vy below body-h
                  for ri = (+ scr vy)
                  for gy = (+ body-y0 vy)
                  while (< ri total-rows) do
                    (let ((row (aref body-vec ri)))
                      (case (first row)
                        (:title
                         (grid-put g gy (+ x0 2) (second row) cyan bg2 +attr-bold+ inner-w))
                        (:header
                         (grid-put g gy (+ x0 2) (string-upcase (second row)) amber bg2 +attr-bold+ inner-w))
                        (:qline
                         (grid-put g gy (+ x0 2) (second row) fg-s bg2 0 inner-w))
                        (:blank nil)
                        (:opt-first
                         (destructuring-bind (tag oi text rec is-sel is-cur is-multi) row
                           (declare (ignore tag))
                           (let* ((rbg (if is-cur sel-bg bg2))
                                  (mark (if is-multi
                                            (if is-sel "[x]" "[ ]")
                                            (if is-sel "(●)" "( )")))
                                  (num (if (< oi 9) (format nil "[~D]" (1+ oi)) "   "))
                                  (mcol (cond (is-sel green) (is-cur cyan) (t dim))))
                             (grid-fill g gy (+ x0 2) inner-w rbg fg)
                             (grid-put g gy (+ x0 2) mark mcol rbg +attr-bold+ 3)
                             (grid-put g gy (+ x0 6) num (if is-cur cyan amber) rbg +attr-bold+ 3)
                             (grid-put g gy (+ x0 10) text (if (or is-cur is-sel) fg-s fg) rbg
                                       (if is-cur +attr-bold+ 0) (- inner-w (if rec 22 9)))
                             (when rec
                               (let ((rx (min (+ x0 11 (length text)) (+ x0 w -16))))
                                 (grid-put g gy rx "★ Recommended" green rbg +attr-bold+ 13)))
                             (add-hitbox! app gy (+ x0 2) (+ x0 w -2) (list :prompt-opt oi)))))
                        (:opt-cont
                         (destructuring-bind (tag oi text is-sel is-cur) row
                           (declare (ignore tag))
                           (let ((rbg (if is-cur sel-bg bg2)))
                             (grid-fill g gy (+ x0 2) inner-w rbg fg)
                             (grid-put g gy (+ x0 10) text (if (or is-cur is-sel) fg-s fg) rbg 0 (- inner-w 9))
                             (add-hitbox! app gy (+ x0 2) (+ x0 w -2) (list :prompt-opt oi)))))
                        (:opt-desc
                         (destructuring-bind (tag oi text is-sel is-cur) row
                           (declare (ignore tag))
                           (let ((rbg (if is-cur sel-bg bg2)))
                             (grid-fill g gy (+ x0 2) inner-w rbg fg)
                             (grid-put g gy (+ x0 10) text (if is-sel fg dim) rbg 0 (- inner-w 9))
                             (add-hitbox! app gy (+ x0 2) (+ x0 w -2) (list :prompt-opt oi)))))
                        (:custom-hdr
                         (destructuring-bind (tag ed is-cur is-sel free-only) row
                           (declare (ignore tag))
                           (let ((rbg (if is-cur sel-bg bg2))
                                 (lbl (cond (ed "✎ TYPING CUSTOM ANSWER (Enter=confirm · Ctrl+J=newline · Esc=back):")
                                            (free-only "✎ ANSWER (press Enter or start typing):")
                                            (t "✎ Other / custom answer [o]:"))))
                             (grid-fill g gy (+ x0 2) inner-w rbg fg)
                             (grid-put g gy (+ x0 2) lbl
                                       (cond (ed cyan) (is-sel green) (is-cur amber) (t dim))
                                       rbg +attr-bold+ inner-w)
                             (add-hitbox! app gy (+ x0 2) (+ x0 w -2) :prompt-custom))))
                        (:custom-line
                         (destructuring-bind (tag text ed is-cur ph-p) row
                           (declare (ignore tag))
                           (let ((rbg (if ed bg (if is-cur sel-bg bg2))))
                             (grid-fill g gy (+ x0 3) (- inner-w 2) rbg fg)
                             (grid-put g gy (+ x0 4) text
                                       (cond (ph-p dim) (ed fg-s) (t fg))
                                       rbg 0 (- inner-w 4))
                             (add-hitbox! app gy (+ x0 2) (+ x0 w -2) :prompt-custom)))))))
            ;; Scroll indicator on right border
            (when (> total-rows body-h)
              (when (> scr 0)
                (grid-put g body-y0 (+ x0 w -2) "▲" amber bg2 +attr-bold+ 1))
              (when (< (+ scr body-h) total-rows)
                (grid-put g (+ body-y0 body-h -1) (+ x0 w -2) "▼" amber bg2 +attr-bold+ 1))))
          ;; Bottom rule + clickable action bar
          (let ((ry-rule (+ y0 h -3))
                (ry-btn  (+ y0 h -2)))
            (grid-hline g ry-rule (1+ x0) (- w 2) rule bg2)
            (grid-fill g ry-btn (1+ x0) (- w 2) bar-bg fg)
            (let* ((bx (+ x0 2))
                   (sub-lbl (cond
                              (editing " [Enter] Confirm ")
                              ((and has-steps (< step (1- n-items))) " [Enter] Next → ")
                              (t " [Enter] Submit ")))
                   (min-lbl " [Esc] Minimize ")
                   (can-lbl " [Ctrl+X] Cancel Prompt "))
              (grid-put g ry-btn bx sub-lbl bg green +attr-bold+)
              (add-hitbox! app ry-btn bx (+ bx (length sub-lbl)) :prompt-submit)
              (incf bx (1+ (length sub-lbl)))
              (when (and (not editing) multi)
                (let ((ml " [Space] Toggle "))
                  (grid-put g ry-btn bx ml cyan bar-bg +attr-bold+)
                  (incf bx (1+ (length ml)))))
              (when (and (not editing) has-steps)
                (let ((tl " [Tab] Step "))
                  (grid-put g ry-btn bx tl fg-s bar-bg 0)
                  (incf bx (1+ (length tl)))))
              (grid-put g ry-btn bx min-lbl fg-s sel-bg 0)
              (add-hitbox! app ry-btn bx (+ bx (length min-lbl)) :prompt-minimize)
              (let ((cx (- (+ x0 w -2) (length can-lbl))))
                (when (> cx (+ bx (length min-lbl) 1))
                  (grid-put g ry-btn cx can-lbl red err-bg +attr-bold+)
                  (add-hitbox! app ry-btn cx (+ cx (length can-lbl)) :prompt-cancel))))))))))

(defun handle-prompt-modal-key (app key)
  (sync-prompt-modal! app)
  (let ((pm (app-prompt-modal app)))
    (unless pm (return-from handle-prompt-modal-key nil))
    (let* ((items (question-effective-items (prompt-modal-question pm)))
           (n-items (length items))
           (it (%prompt-step-item pm))
           (dr (%prompt-step-draft pm))
           (opts (cl-side2:prompt-question-options it))
           (n-opts (length opts))
           (multi (cl-side2:prompt-question-multi-select-p it))
           (allow-custom (%prompt-step-allows-custom-p it))
           (n-rows (%prompt-step-row-count it))
           (editing (prompt-modal-editing-custom pm)))
      ;; Universal prompt modal actions
      (cond
        ((equal key '(:ctrl #\x))
         (cancel-prompt-modal! app)
         (return-from handle-prompt-modal-key t))
        ((equal key '(:ctrl #\s))
         (submit-prompt-modal! app)
         (return-from handle-prompt-modal-key t))
        ((and (> n-items 1) (eq key :tab))
         (%prompt-set-step! pm (mod (1+ (prompt-modal-step pm)) n-items))
         (setf (app-dirty app) t)
         (return-from handle-prompt-modal-key t))
        ((and (> n-items 1) (eq key :shift-tab))
         (%prompt-set-step! pm (mod (+ (prompt-modal-step pm) n-items -1) n-items))
         (setf (app-dirty app) t)
         (return-from handle-prompt-modal-key t)))
      (if editing
          ;; Typing inside custom / free-form answer input
          (cond
            ((eq key :esc)
             (if (plusp n-opts)
                 (setf (prompt-modal-editing-custom pm) nil (app-dirty app) t)
                 (minimize-prompt-modal! app)))
            ((eq key :enter)
             (let ((ctxt (%prompt-trim (prompt-draft-custom-text dr))))
               (cond
                 ((plusp (length ctxt))
                  (setf (prompt-draft-use-custom dr) t
                        (prompt-modal-editing-custom pm) nil)
                  (unless multi (setf (prompt-draft-selected dr) nil))
                  (%prompt-advance-or-submit! app pm))
                 ((plusp n-opts)
                  (setf (prompt-modal-editing-custom pm) nil (app-dirty app) t))
                 (t
                  (setf (app-last-echo app) "; type an answer, press Esc to minimize, or Ctrl+X to cancel"
                        (app-dirty app) t)))))
            ((or (equal key '(:ctrl #\j)) (equal key '(:alt :enter)))
             (setf (prompt-draft-custom-text dr)
                   (concatenate 'string (prompt-draft-custom-text dr) (string #\Newline))
                   (prompt-draft-use-custom dr) t
                   (app-dirty app) t))
            ((eq key :backspace)
             (let ((s (prompt-draft-custom-text dr)))
               (when (plusp (length s))
                 (setf (prompt-draft-custom-text dr) (subseq s 0 (1- (length s)))
                       (app-dirty app) t))))
            ((equal key '(:ctrl #\u))
             (setf (prompt-draft-custom-text dr) "" (app-dirty app) t))
            ((characterp key)
             (setf (prompt-draft-custom-text dr)
                   (concatenate 'string (prompt-draft-custom-text dr) (string key))
                   (prompt-draft-use-custom dr) t
                   (app-dirty app) t)))
          ;; Option / step navigation mode
          (cond
            ((eq key :esc)
             (minimize-prompt-modal! app))
            ((or (eq key :down) (eql key #\j) (equal key '(:ctrl #\n)))
             (when (plusp n-rows)
               (setf (prompt-modal-cursor pm) (mod (1+ (prompt-modal-cursor pm)) n-rows)
                     (app-dirty app) t)))
            ((or (eq key :up) (eql key #\k) (equal key '(:ctrl #\p)))
             (when (plusp n-rows)
               (setf (prompt-modal-cursor pm) (mod (+ (prompt-modal-cursor pm) n-rows -1) n-rows)
                     (app-dirty app) t)))
            ((eq key :pgdn)
             (incf (prompt-modal-scroll pm) 6) (setf (app-dirty app) t))
            ((eq key :pgup)
             (setf (prompt-modal-scroll pm) (max 0 (- (prompt-modal-scroll pm) 6))
                   (app-dirty app) t))
            ((and (> n-items 1) (or (eq key :right) (eql key #\l)))
             (%prompt-set-step! pm (mod (1+ (prompt-modal-step pm)) n-items))
             (setf (app-dirty app) t))
            ((and (> n-items 1) (or (eq key :left) (eql key #\h)))
             (%prompt-set-step! pm (mod (+ (prompt-modal-step pm) n-items -1) n-items))
             (setf (app-dirty app) t))
            ((and allow-custom (or (eql key #\o) (eql key #\i)))
             (setf (prompt-modal-cursor pm) n-opts
                   (prompt-modal-editing-custom pm) t
                   (app-dirty app) t))
            ((and (characterp key) (char<= #\1 key #\9))
             (let ((idx (1- (digit-char-p key))))
               (when (< idx n-opts)
                 (setf (prompt-modal-cursor pm) idx)
                 (if multi
                     (progn
                       (setf (prompt-draft-selected dr)
                             (if (member idx (prompt-draft-selected dr))
                                 (remove idx (prompt-draft-selected dr))
                                 (sort (cons idx (copy-list (prompt-draft-selected dr))) #'<))
                             (app-dirty app) t))
                     (progn
                       (setf (prompt-draft-selected dr) (list idx)
                             (prompt-draft-use-custom dr) nil)
                       (%prompt-advance-or-submit! app pm))))))
            ((eql key #\Space)
             (let ((cur (prompt-modal-cursor pm)))
               (cond
                 ((and allow-custom (= cur n-opts))
                  (setf (prompt-modal-editing-custom pm) t (app-dirty app) t))
                 ((< cur n-opts)
                  (if multi
                      (setf (prompt-draft-selected dr)
                            (if (member cur (prompt-draft-selected dr))
                                (remove cur (prompt-draft-selected dr))
                                (sort (cons cur (copy-list (prompt-draft-selected dr))) #'<))
                            (app-dirty app) t)
                      (setf (prompt-draft-selected dr) (list cur)
                            (prompt-draft-use-custom dr) nil
                            (app-dirty app) t))))))
            ((eq key :enter)
             (let ((cur (prompt-modal-cursor pm)))
               (cond
                 ((and allow-custom (= cur n-opts))
                  (if (plusp (length (%prompt-trim (prompt-draft-custom-text dr))))
                      (progn
                        (setf (prompt-draft-use-custom dr) t)
                        (unless multi (setf (prompt-draft-selected dr) nil))
                        (%prompt-advance-or-submit! app pm))
                      (setf (prompt-modal-editing-custom pm) t (app-dirty app) t)))
                 (multi
                  (if (%prompt-step-answered-p it dr)
                      (%prompt-advance-or-submit! app pm)
                      (when (< cur n-opts)
                        (setf (prompt-draft-selected dr) (list cur))
                        (%prompt-advance-or-submit! app pm))))
                 ((< cur n-opts)
                  (setf (prompt-draft-selected dr) (list cur)
                        (prompt-draft-use-custom dr) nil)
                  (%prompt-advance-or-submit! app pm))))))))))

(defun handle-prompt-modal-mouse (app hit button dbl)
  (sync-prompt-modal! app)
  (let ((pm (app-prompt-modal app)))
    (unless pm (return-from handle-prompt-modal-mouse nil))
    (cond
      ((eq button :wheel-up)
       (setf (prompt-modal-scroll pm) (max 0 (- (prompt-modal-scroll pm) 3))
             (app-dirty app) t))
      ((eq button :wheel-down)
       (incf (prompt-modal-scroll pm) 3)
       (setf (app-dirty app) t))
      ((not (eq button :left)) nil)
      ((eq hit :prompt-minimize) (minimize-prompt-modal! app))
      ((eq hit :prompt-cancel)   (cancel-prompt-modal! app))
      ((eq hit :prompt-submit)
       (if (prompt-modal-editing-custom pm)
           (handle-prompt-modal-key app :enter)
           (%prompt-advance-or-submit! app pm)))
      ((eq hit :prompt-custom)
       (let* ((it (%prompt-step-item pm))
              (n-opts (length (cl-side2:prompt-question-options it))))
         (setf (prompt-modal-cursor pm) n-opts
               (prompt-modal-editing-custom pm) t
               (app-dirty app) t)))
      ((and (consp hit) (eq (first hit) :prompt-step))
       (%prompt-set-step! pm (second hit))
       (setf (app-dirty app) t))
      ((and (consp hit) (eq (first hit) :prompt-opt))
       (let* ((oi (second hit))
              (it (%prompt-step-item pm))
              (dr (%prompt-step-draft pm))
              (multi (cl-side2:prompt-question-multi-select-p it)))
         (setf (prompt-modal-cursor pm) oi
               (prompt-modal-editing-custom pm) nil)
         (if multi
             (setf (prompt-draft-selected dr)
                   (if (member oi (prompt-draft-selected dr))
                       (remove oi (prompt-draft-selected dr))
                       (sort (cons oi (copy-list (prompt-draft-selected dr))) #'<))
                   (app-dirty app) t)
             (progn
               (setf (prompt-draft-selected dr) (list oi)
                     (prompt-draft-use-custom dr) nil
                     (app-dirty app) t)
               (when dbl (%prompt-advance-or-submit! app pm))))))
      ((eq hit :prompt-body) nil)
      (t (minimize-prompt-modal! app)))))

(defun render-app-to-grid (app)
  (sync-globals app)
  (sync-prompt-modal! app)
  (setf (app-ui-hitboxes app) nil)
  (let* ((g (app-grid app))
         (th (app-theme app)))
    (if (app-screensaver-on app)
        (render-screensaver app)
        (progn
          (grid-clear g (theme-color th :fg) (theme-color th :bg))
          (render-top-bar app)
          (case (app-room app)
            (:desk       (render-desk app))
            (:terminal   (render-terminal app))
            (:transcript (render-transcript app))
            (:listener   (render-listener app))
            (:notebook   (render-notebook app))
            (:field      (render-field app))
            (:docs       (render-docs app))
            (:yard       (render-yard app)))
          (render-bottom-bar app)
          (when (app-dialog-mode app)
            (render-desk-dialog app))
          (when (app-fuzzy-open app)
            (render-fuzzy-overlay app))
          (when (app-prompt-modal app)
            (render-prompt-modal app))
          (when (app-wifi app)
            (render-wifi app))))))

(defun render-app (app)
  (render-app-to-grid app)
  (let ((ansi (grid-diff-ansi (app-grid app))))
    (when (> (length ansi) 0)
      (fd-write-string 1 ansi)))
  (setf (app-dirty app) nil
        (app-bg-dirty app) nil
        (app-last-render-ms app) (safe-now-ms)))

;;; ============================================================================
;;; Input Handling & Main Event Loop
;;; ============================================================================

(defun cycle-theme (app)
  (let* ((order '(:amber :matrix :paper :slate))
         (from (app-theme app))
         (next (nth (mod (1+ (or (position from order) 0)) (length order)) order)))
    (when (and (app-tty-active app) (symbolp from))
      (dolist (alpha '(0.33 0.66))
        (setf (app-theme app) (lerp-theme-alist from next alpha)
              (cell-grid-force-full (app-grid app)) t)
        (render-app app)
        (poll-fds '() 24)))
    (set-theme next)
    (setf (app-last-echo app) (format nil "(set-theme ~S)" next))
    (trigger-action-flash app)))

(defun run-interactor-command (app cmd)
  (let* ((s (string-trim '(#\Space #\Tab) cmd))
         (lc (string-downcase s)))
    (cond
      ((zerop (length s)) nil)
      ((char= (char s 0) #\() (eval-lisp-string app s))
      ((member lc '("q" "quit" "exit") :test #'string=) (request-app-exit app))
      ((member lc '("saver" "screensaver") :test #'string=) (screensaver t))
      ((string= lc "theme amber") (set-theme :amber) (setf (app-last-echo app) "(set-theme :amber)") (trigger-action-flash app))
      ((string= lc "theme matrix") (set-theme :matrix) (setf (app-last-echo app) "(set-theme :matrix)") (trigger-action-flash app))
      ((string= lc "theme paper") (set-theme :paper) (setf (app-last-echo app) "(set-theme :paper)") (trigger-action-flash app))
      ((string= lc "theme slate") (set-theme :slate) (setf (app-last-echo app) "(set-theme :slate)") (trigger-action-flash app))
      ((string= lc "mouse") (mouse-mode :toggle))
      ((string= lc "mouse on") (mouse-mode t))
      ((string= lc "mouse off") (mouse-mode nil))
      ((string= lc "transition wipe") (set-transition :wipe))
      ((string= lc "transition decode") (set-transition :decode))
      ((string= lc "transition curtain") (set-transition :curtain))
      ((string= lc "transition sweep") (set-transition :sweep))
      ((string= lc "transition off") (set-transition :off))
      ((and (> (length lc) 8) (string= lc "pointer " :end1 8))
       (pointer-speed (parse-float-simple (subseq lc 8) 1.0)))
      ((string= lc "reconnect") (attempt-connect app))
      ((string= lc "attach") (attach))
      ((string= lc "sizing") (toggle-sizing app))
      ((member lc '("add-shell" "+shell") :test #'string=)
       (sync-globals app)
       (add-shell nil))
      ((and (> (length lc) 10) (string= lc "add-shell " :end1 10))
       (sync-globals app)
       (add-shell nil :name (string-trim '(#\Space #\Tab) (subseq s 10))))
      ((and (> (length lc) 7) (string= lc "+shell " :end1 7))
       (sync-globals app)
       (add-shell nil :name (string-trim '(#\Space #\Tab) (subseq s 7))))
      ((string= lc "next-shell") (cycle-tab-shell app 1))
      ((string= lc "prev-shell") (cycle-tab-shell app -1))
      ((and (> (length lc) 13) (string= lc "select-shell " :end1 13))
       (sync-globals app)
       (let ((idx (ignore-errors (parse-integer lc :start 13 :junk-allowed t))))
         (when (integerp idx)
           (select-shell nil :index idx))))
      ((or (string= lc "rename")
           (string= lc ":rename"))
       (sync-globals app)
       (rename-terminal ""))
      ((and (> (length lc) 7) (string= lc "rename " :end1 7))
       (sync-globals app)
       (rename-terminal (string-trim '(#\Space #\Tab) (subseq s 7))))
      ((and (> (length lc) 8) (string= lc ":rename " :end1 8))
       (sync-globals app)
       (rename-terminal (string-trim '(#\Space #\Tab) (subseq s 8))))
      ((and (> (length lc) 11) (string= lc "brightness " :end1 11))
       (let ((n (ignore-errors (parse-integer lc :start 11 :junk-allowed t))))
         (when n (brightness n))))
      (t (eval-lisp-string app (format nil "(~A)" s))))))

(defun toggle-sizing (app)
  (let* ((st (app-store app))
         (next (if (string= (store-sizing-policy st) "desktop-primary")
                   "follow-active"
                   "desktop-primary"))
         (a (current-agent app))
         (g (app-grid app)))
    (setf (store-sizing-policy st) next
          (app-pan-x app) 0
          (app-last-echo app) (format nil "(set-sizing ~S)" next)
          (app-dirty app) t)
    (when (and a (eq (app-room app) :terminal))
      (send-terminal-attach st a (cell-grid-cols g) (max 10 (- (cell-grid-rows g) 3)) next))))

(defun build-sgr-wheel-sequence (direction col row &optional (ticks 5))
  "Build TICKS xterm SGR-1006 mouse wheel sequences (button 64=up, 65=down)."
  (let ((btn (if (eq direction :up) 64 65))
        (cx (max 1 col))
        (cy (max 1 row)))
    (with-output-to-string (out)
      (loop repeat (max 1 ticks) do
        (format out "~C[<~D;~D;~DM" #\Escape btn cx cy)))))

(defun send-sgr-wheel (app direction &optional (ticks 5))
  (let ((st (app-store app))
        (a (current-agent app)))
    (when a
      (let* ((cx (max 1 (floor (max 2 (agent-cols a)) 2)))
             (cy (max 1 (floor (max 2 (agent-rows a)) 2)))
             (seq (build-sgr-wheel-sequence direction cx cy ticks)))
        (send-terminal-input st a seq)
        (pulse-tx-led app)))))

(defun ensure-terminal-scrollback (app a)
  "Fetch a chunk of side2d scrollback for A if the visible scrollback window is not cached."
  (when (and a (not (agent-sb-pending a)) (> (agent-sb-offset a) 0))
    (let* ((st (app-store app))
           (view-rows (max 1 (- (cell-grid-rows (app-grid app)) 3)))
           (chunk 240)
           (sb-rows (agent-sb-rows a)))
      (cond
        ((null sb-rows)
         ;; First fetch: start_row=0 with want-tail=t (single RPC if total <= chunk, auto-tails if larger)
         (send-terminal-scrollback st a 0 chunk t))
        (t
         (let* ((sb-tot (agent-sb-total a))
                (sb-start (agent-sb-start a))
                (sb-end (+ sb-start (length sb-rows)))
                (live-len (agent-live-row-count a))
                (follow (string= (store-sizing-policy st) "follow-active"))
                (py (if follow 0 (app-pan-y app)))
                (need-top (max 0 (- (+ sb-tot live-len) view-rows py (agent-sb-offset a))))
                (need-bot (min sb-tot (+ need-top view-rows))))
           (when (and (> sb-tot 0) (< need-top sb-tot)
                      (or (< need-top sb-start) (> need-bot sb-end)))
             (let ((fetch-start (max 0 (min (max 0 (- sb-tot chunk))
                                            (- need-top (floor chunk 2))))))
               (send-terminal-scrollback st a fetch-start chunk nil)))))))))

(defun terminal-scroll-view (app delta &key to-top to-tail)
  "Scroll F2 TERM by DELTA lines (+ = older/up, - = newer/down), or jump to top/tail.
Uses SGR mouse wheel on alternate-screen TUIs (active_screen=1) and side2d terminal.scrollback
on primary-screen sessions (agy, claude, codex, bash)."
  (let ((a (current-agent app)))
    (when a
      (cond
        ((= (agent-active-screen a) 1)
         (unless to-tail
           (let ((dir (if (or to-top (> delta 0)) :up :down))
                 (ticks (cond (to-top 12)
                              ((>= (abs delta) 12) 5)
                              (t 2))))
             (send-sgr-wheel app dir ticks))))
        (to-tail
         (setf (agent-sb-offset a) 0
               (app-dirty app) t))
        (to-top
         (let ((target (if (agent-sb-rows a) (agent-sb-total a) 999999)))
           (setf (agent-sb-offset a) (max 0 target)
                 (app-dirty app) t)
           (when (and (> (agent-sb-offset a) 0) (not (agent-sb-pending a)))
             (send-terminal-scrollback (app-store app) a 0 240 nil))))
        (t
         (let* ((cur (agent-sb-offset a))
                (raw (+ cur delta))
                (max-off (if (agent-sb-rows a) (agent-sb-total a) most-positive-fixnum))
                (next (max 0 (min max-off raw))))
           (setf (agent-sb-offset a) next
                 (app-dirty app) t)
           (when (> next 0)
             (ensure-terminal-scrollback app a))))))))

(defun %send-terminal-event (st a key)
  (cond
        ((and (consp key) (eq (first key) :text))
         (send-terminal-input st a (second key)))
        ((and (consp key) (eq (first key) :paste))
         (%request st nil #'cl-side2:send-paste (agent-session-id a) (second key)
                   :peer-id (%agent-peer st a)))
        ((member key '(:f1 :f2 :f3 :f4 :f5 :f6 :f7 :f8 :f9 :f10 :f11 :f12 :insert))
         (send-terminal-key st a (symbol-name key)))
        ((characterp key) (send-terminal-input st a (string key)))
        ((eq key :enter)     (send-terminal-key st a "Enter"))
        ((eq key :esc)       (send-terminal-key st a "Escape"))
        ((eq key :tab)       (send-terminal-key st a "Tab"))
        ((eq key :shift-tab) (send-terminal-key st a "Tab" "shift"))
        ((eq key :backspace) (send-terminal-key st a "Backspace"))
        ((eq key :delete)    (send-terminal-key st a "Delete"))
        ((eq key :up)        (send-terminal-key st a "Up"))
        ((eq key :down)      (send-terminal-key st a "Down"))
        ((eq key :left)      (send-terminal-key st a "Left"))
        ((eq key :right)     (send-terminal-key st a "Right"))
        ((equal key '(:shift :left))  (send-terminal-key st a "Left" "shift"))
        ((equal key '(:shift :right)) (send-terminal-key st a "Right" "shift"))
        ((eq key :home)      (send-terminal-key st a "Home"))
        ((eq key :end)       (send-terminal-key st a "End"))
        ((eq key :pgup)      (send-terminal-key st a "PageUp"))
        ((eq key :pgdn)      (send-terminal-key st a "PageDown"))
        ((and (consp key) (eq (first key) :ctrl))
         (send-terminal-key st a (string (second key)) "ctrl"))
        ((and (consp key) (eq (first key) :alt))
         (send-terminal-key st a (string (second key)) "alt"))))

(defun %input-notice (app text)
  (setf (app-input-notice app) text (app-last-echo app) text (app-dirty app) t)
  nil)

(defun forward-key-to-side2 (app key &key retry)
  (let* ((st (app-store app)) (a (current-agent app))
         (client (%sync-store-client-transport! st))
         (saved (app-unsent-key app)))
    (unless (and a (cl-side2:client-connected-p client))
      (return-from forward-key-to-side2 (%input-notice app "Disconnected. Input was not sent.")))
    (when saved
      ;; Keep the rest of a burst of printable characters together. Commands
      ;; and Enter are never appended to a held key or paste.
      (let ((held (fourth saved)))
        (when (and (not retry) (characterp key) (eq a (first saved))
                   (eq client (second saved)) (eql (cl-side2:client-conn-generation client) (third saved))
                   (consp held) (eq (first held) :text) (< (length (second held)) 4096))
          (vector-push-extend key (second held))
          (return-from forward-key-to-side2
            (%input-notice app "Typing held. F12 r retry, F12 d discard"))))
      (unless retry
        (return-from forward-key-to-side2
          (%input-notice app "Input paused. F12 r retry unsent input, F12 d discard")))
      (unless (and (eq a (first saved)) (eq client (second saved))
                   (eql (cl-side2:client-conn-generation client) (third saved)))
        (return-from forward-key-to-side2
          (%input-notice app "Target changed. Input was not sent. F12 d to discard")))
      ;; Consume before sending. Only a definitive queue rejection saves it again.
      (setf key (fourth saved) (app-unsent-key app) nil))
    (when key
      (multiple-value-bind (id problem) (%send-terminal-event st a key)
        (cond
          (id (setf (app-input-notice app) nil)
              (pulse-tx-led app) id)
          ((eq problem :full)
           (when (characterp key)
             (let ((text (make-array 64 :element-type 'character :adjustable t :fill-pointer 0)))
               (vector-push key text)
               (setf key (list :text text))))
           (setf (app-unsent-key app) (list a client (cl-side2:client-conn-generation client) key)
                 (store-send-problem st) nil)
           (%input-notice app "Queue full. Input held. F12 r retry, F12 d discard"))
          (t (%input-notice app (or (shiftf (store-send-problem st) nil) "Input was not sent."))))))))

(defun %paste-in-note (app text)
  (note-clamp-col! app t)
  (note-push-undo! app)
  (let* ((row (app-note-row app)) (col (app-note-col app))
         (lines (app-note-lines app)) (old (nth row lines))
         (parts (split-lines-lf text)) (tail (last parts)))
    (setf (first parts) (concatenate 'string (subseq old 0 col) (first parts))
          (app-note-col app) (length (first tail))
          (first tail) (concatenate 'string (first tail) (subseq old col))
          (app-note-row app) (+ row (1- (length parts)))
          (app-note-lines app) (append (subseq lines 0 row) parts (nthcdr (1+ row) lines))
          (app-note-dirty app) t (app-dirty app) t)))

(defun %handle-paste (app key)
  ;; Never dispatch individual bytes as shortcuts, commands or Enter.
  (let ((text (second key)))
    (cond
      ((app-prompt-modal app)
       (let* ((pm (app-prompt-modal app))
              (it (%prompt-step-item pm))
              (dr (%prompt-step-draft pm)))
         (if (%prompt-step-allows-custom-p it)
             (setf (prompt-modal-cursor pm) (length (cl-side2:prompt-question-options it))
                   (prompt-modal-editing-custom pm) t
                   (prompt-draft-custom-text dr)
                   (concatenate 'string (prompt-draft-custom-text dr) text)
                   (prompt-draft-use-custom dr) t)
             (%input-notice app "This prompt does not accept custom text."))))
      ((or (app-dialog-mode app) (app-fuzzy-open app) (app-f12-open app))
       (%input-notice app "Paste ignored while a menu is open."))
      ((app-interactor-open app)
       (setf (app-interactor-buf app) (concatenate 'string (app-interactor-buf app) text)))
      ((eq (app-room app) :terminal) (forward-key-to-side2 app key))
      ((eq (app-room app) :listener)
       (setf (app-repl-input app) (concatenate 'string (app-repl-input app) text)
             (app-repl-scroll app) 0))
      ((and (eq (app-room app) :notebook) (eq (app-note-focus app) :editor)
            (eq (app-note-vim-mode app) :insert))
       (%paste-in-note app text))
      (t (%input-notice app "Paste requires a text input or a terminal.")))
    (setf (app-dirty app) t)))

(defun answer-visible-option (app hit)
  ;; Mouse and keyboard events can arrive in batches between paints.
  (when (and hit (eq (app-room app) :desk) (not (app-dialog-mode app))
             (not (app-fuzzy-open app)) (not (app-interactor-open app)))
    (destructuring-bind (action index question identity option) hit
      (declare (ignore action))
      (let* ((*app* app)
             (agent (current-agent app))
             (nodes (when (eq (app-desk-view app) :tree) (build-desk-tree app))))
        (when (and agent (equal identity (question-key question))
                   (equal option (nth index (question-options question)))
                   (if nodes
                       (and (plusp (length nodes))
                            (eq agent (desk-node-agent (aref nodes (desk-cursor-index app nodes)))))
                       (member agent (visible-desk-agents app)))
                   (consp (answer index question)))
          (trigger-action-flash app))))))

(defun handle-mouse (app ev)
  "Handle SGR-1006 mouse click and scroll-wheel events (:mouse button x y action)."
  (destructuring-bind (tag button x y action) ev
    (declare (ignore tag))
    (unless (eq action :press)
      (return-from handle-mouse))
    ;; Wake from screensaver on click
    (when (app-screensaver-on app)
      (setf (app-screensaver-on app) nil
            (cell-grid-force-full (app-grid app)) t
            (app-dirty app) t)
      (return-from handle-mouse))
    ;; 1. Scroll wheel (works everywhere!)
    (when (member button '(:wheel-up :wheel-down))
      (when (app-prompt-modal app)
        (handle-prompt-modal-mouse app nil button nil)
        (return-from handle-mouse))
      (let ((up (eq button :wheel-up)))
        (cond
          ((app-fuzzy-open app)
           (handle-key app (if up :up :down)))
          ((eq (app-room app) :terminal)
           (terminal-scroll-view app (if up 5 -5)))
          ((eq (app-room app) :desk)
           (dotimes (i 3) (handle-key app (if up :up :down))))
          ((eq (app-room app) :transcript)
           (setf (app-tx-follow app) nil
                 (app-tx-scroll app) (max 0 (+ (app-tx-scroll app) (if up -4 4)))
                 (app-dirty app) t))
          ((eq (app-room app) :listener)
           (setf (app-repl-scroll app) (max 0 (+ (app-repl-scroll app) (if up 4 -4)))
                 (app-dirty app) t))
          ((eq (app-room app) :notebook)
           (dotimes (i 3) (handle-key app (if up :up :down))))
          ((eq (app-room app) :field)
           (setf (app-serial-scroll app) (max 0 (+ (app-serial-scroll app) (if up 4 -4)))
                 (app-dirty app) t))
          ((eq (app-room app) :docs)
           (setf (app-docs-scroll app) (max 0 (+ (app-docs-scroll app) (if up -4 4)))
                 (app-dirty app) t))
          ((eq (app-room app) :yard)
           (handle-key app (if up :up :down)))))
      (return-from handle-mouse))
    ;; 2. Right-click in F2 TERM scrollback snaps to live tail
    (when (and (eq button :right) (eq (app-room app) :terminal))
      (terminal-scroll-view app 0 :to-tail t)
      (return-from handle-mouse))
    (unless (eq button :left)
      (return-from handle-mouse))
    ;; 3. Left-click double-click tracking + hitbox dispatch
    (let* ((now (safe-now-ms))
           (hit (find-hitbox app x y))
           (ckey (or hit (list :pos x y)))
           (dbl (and (equal ckey (app-last-click-key app))
                     (< (- now (app-last-click-ms app)) 450))))
      (setf (app-last-click-ms app) now
            (app-last-click-key app) ckey)
      ;; Prompt V2 modal captures all clicks when open
      (when (app-prompt-modal app)
        (handle-prompt-modal-mouse app hit button dbl)
        (return-from handle-mouse))
      ;; Dismiss fuzzy picker or dialog if clicking outside its rows
      (when (app-fuzzy-open app)
        (if (and (consp hit) (eq (first hit) :fuzzy-idx))
            (let* ((idx (second hit))
                   (same (= idx (app-fuzzy-sel app))))
              (setf (app-fuzzy-sel app) idx (app-dirty app) t)
              (when (or dbl same)
                (handle-key app :enter)))
            (setf (app-fuzzy-open app) nil (app-dirty app) t))
        (return-from handle-mouse))
      (when (app-dialog-mode app)
        (unless hit
          (setf (app-dialog-mode app) nil (app-dirty app) t))
        (return-from handle-mouse))
      ;; Dispatch registered hitboxes
      (cond
        ((null hit)
         ;; Clicking F2 TERM row 1 while scrolled back snaps to live
         (when (and (eq (app-room app) :terminal) (= y 1))
           (terminal-scroll-view app 0 :to-tail t)))
        ((eq hit :wifi) (open-wifi app))
        ((eq hit :whisper)
         (cond
           ((and (app-prev-room app) (member (app-room app) '(:desk :docs)))
            (return-from-interrupt app))
           ((store-questions (app-store app))
            (open-prompt-modal app))
           ((> (count-blocked-agents (app-store app)) 0)
            (jump-next-blocked app))
           ((unread-agents)
            (jump-next-unread app))
           (t (jump-next-blocked app))))
        ((and (consp hit) (eq (first hit) :open-prompt))
         (open-prompt-modal app (second hit)))
        ((and (consp hit) (eq (first hit) :room))
         (switch-room app (second hit)))
        ((and (consp hit) (eq (first hit) :desk-node))
         (let* ((ni (second hit))
                (indent (third hit))
                (nodes (build-desk-tree app)))
           (when (and (>= ni 0) (< ni (length nodes)))
             (let ((nd (aref nodes ni)))
               (desk-set-cursor-node! app nd)
               (cond
                 ((and (eq (desk-node-kind nd) :agent) dbl)
                  (switch-room app :terminal))
                 ((eq (desk-node-kind nd) :unread)
                  (jump-next-unread app))
                 ((and (not (eq (desk-node-kind nd) :agent))
                       (or dbl (<= x (+ indent 2))))
                  (if (desk-node-collapsed nd)
                      (remhash (desk-node-key nd) (app-desk-collapsed app))
                      (setf (gethash (desk-node-key nd) (app-desk-collapsed app)) t))
                  (setf (app-dirty app) t)))))))
        ((and (consp hit) (eq (first hit) :desk-agent))
         (let ((a (second hit)))
           (select-agent app a)
           (when dbl (switch-room app :terminal))))
        ((and (consp hit) (eq (first hit) :answer))
         (answer-visible-option app hit))
        ((eq hit :note-sidebar-toggle)
         (setf (app-note-sidebar-mode app)
               (if (eq (app-note-sidebar-mode app) :files) :notes :files)
               (app-note-focus app) :list
               (app-dirty app) t)
         (when (eq (app-note-sidebar-mode app) :files)
           (refresh-local-files! app)))
        ((and (consp hit) (eq (first hit) :file-idx))
         (let* ((idx (second hit))
                (entries (app-files-entries app))
                (ent (and (>= idx 0) (< idx (length entries)) (nth idx entries))))
           (when ent
             (setf (app-files-idx app) idx
                   (app-note-focus app) :list
                   (app-dirty app) t)
             (if (getf ent :dir-p)
                 (progn
                   (setf (app-files-idx app) 0)
                   (refresh-local-files! app (getf ent :path)))
                 (open-local-file-into-app app (getf ent :path))))))
        ((and (consp hit) (eq (first hit) :vol))
         (let ((cur (or (hw-snapshot-audio-pct (app-hw app)) 50)))
           (field-volume-set app (+ cur (second hit)))))
        ((eq hit :vol-mute)
         (field-mute-toggle app))
        ((eq hit :field-right-toggle)
         (setf (app-field-right-mode app)
               (if (field-showing-lilac-p app) :serial :lilac)
               (app-dirty app) t))
        ((and (consp hit) (eq (first hit) :note-idx))
         (let* ((idx (second hit))
                (notes (sy-store-notes (app-sy app))))
           (setf (app-note-list-idx app) idx
                 (app-note-focus app) :list
                 (app-dirty app) t)
           (if (zerop idx)
               (progn
                 (load-notebook app)
                 (setf (app-note-focus app) :editor (app-dirty app) t))
               (let ((chosen (nth (1- idx) notes)))
                 (when chosen (open-sy-note-into-app app (sy-note-id chosen)))))))
        ((and (consp hit) (eq (first hit) :docs-topic))
         (setf (app-docs-topic app) (second hit)
               (app-docs-scroll app) 0
               (app-dirty app) t))
        ((and (consp hit) (eq (first hit) :sy-host))
         (setf (app-sy-pane app) :hosts
               (app-sy-host-idx app) (second hit)
               (app-dirty app) t))
        ((and (consp hit) (eq (first hit) :sy-wl))
         (setf (app-sy-pane app) :workloads
               (app-sy-wl-idx app) (second hit)
               (app-dirty app) t))
        ((and (consp hit) (eq (first hit) :power))
         (let ((k (second hit)))
           (power-profile (if (eq k :cycle)
                              (next-power-profile (hw-snapshot-power-profile (app-hw app)))
                              k))))
        ((and (consp hit) (eq (first hit) :bright))
         (let ((cur (or (hw-snapshot-backlight-pct (app-hw app)) 50)))
           (brightness (+ cur (second hit)))))
        ((and (consp hit) (eq (first hit) :bright-bar))
         (let* ((bx0 (second hit))
                (bw (max 1 (third hit)))
                (pct (max 10 (min 100 (round (* 100.0 (/ (float (1+ (- x bx0))) bw)))))))
           (brightness pct)))
        ((and (consp hit) (eq (first hit) :ptr-speed))
         (let ((cur (or (hw-snapshot-pointer-speed (app-hw app)) 1.0)))
           (pointer-speed (+ cur (second hit)))))
        ((and (consp hit) (eq (first hit) :ptr-bar))
         (let* ((bx0 (second hit))
                (bw (max 1 (third hit)))
                (frac (max 0.0 (min 1.0 (/ (float (1+ (- x bx0))) bw))))
                (spd (+ 0.30 (* frac 7.70))))
           (pointer-speed spd)))
        ((eq hit :ptr-tap)
         (pointer-tap :toggle))
        ((eq hit :toggle-mouse)
         (mouse-mode :toggle))
        ((eq hit :cycle-fx)
         (set-transition (next-transition-style (app-transition-style app))))
        ((eq hit :toggle-bell)
         (setf (app-bell-enabled app) (not (app-bell-enabled app))
               (app-last-echo app) (format nil "(bell ~A)" (if (app-bell-enabled app) "on" "off"))
               (app-dirty app) t)
         (trigger-action-flash app))
        ((eq hit :refresh-hw)
         (handle-key app #\r))))))

(defun handle-key (app key)
  (when (app-tty-active app)
    (setf (app-last-input-ms app) (monotonic-ms)))

  ;; 0a. SGR-1006 Mouse events wake screensaver before any hidden modal
  (when (and (app-screensaver-on app) (consp key) (eq (first key) :mouse))
    (handle-mouse app key)
    (return-from handle-key))

  ;; 0. Ambient screensaver: [m] toggles Matrix rain / starfield & [F9] cycles theme in-place; any other key wakes!
  (when (app-screensaver-on app)
    (cond
      ((member key '(#\m #\M))
       (setf (app-saver-mode app)
             (if (eq (app-saver-mode app) :constellation) :matrix :constellation)
             (app-dirty app) t)
       (return-from handle-key))
      ((eq key :f9)
       (cycle-theme app)
       (return-from handle-key))
      (t
       (setf (app-screensaver-on app) nil
             (cell-grid-force-full (app-grid app)) t
             (app-dirty app) t)
       (when (and (consp key) (eq (first key) :alt) (member (second key) '(#\a #\A)))
         (jump-next-blocked app))
       (return-from handle-key))))

  (when (pending-note-action app)
    (resolve-note-action app key)
    (return-from handle-key))

  ;; Wi-Fi owns all input, including paste, mouse and global shortcuts.
  (when (app-wifi app)
    (return-from handle-key (handle-wifi-key app key)))

  ;; SGR-1006 Mouse events
  (when (and (consp key) (eq (first key) :mouse))
    (handle-mouse app key)
    (return-from handle-key))

  (when (member key '(:invalid-input :paste-too-large))
    (return-from handle-key
      (%input-notice app (if (eq key :paste-too-large) "Paste exceeds 256 KiB. Nothing sent."
                             "Incomplete or invalid keyboard input."))))
  (when (and (consp key) (eq (first key) :paste))
    (setf (app-quote-next-key app) nil)
    (return-from handle-key (%handle-paste app key)))
  (when (and (eq (app-room app) :terminal) (not (app-f12-open app))
             (not (app-fuzzy-open app)) (not (app-dialog-mode app))
             (not (app-prompt-modal app))
             (not (app-interactor-open app)))
    (when (shiftf (app-quote-next-key app) nil)
      (setf (app-dirty app) t)
      (return-from handle-key (forward-key-to-side2 app key)))
    (when (eq key :f11)
      (setf (app-quote-next-key app) t (app-input-notice app) nil (app-dirty app) t)
      (return-from handle-key)))

  ;; 1. Global hardware function keys, Alt+1..7/Alt+0 aliases & Interrupt-and-Return (work everywhere!)
  (cond
    ((or (eq key :f1) (equal key '(:alt #\1))) (switch-room app :desk) (return-from handle-key))
    ((or (eq key :f2) (equal key '(:alt #\2))) (switch-room app :terminal) (return-from handle-key))
    ((or (eq key :f3) (equal key '(:alt #\3))) (switch-room app :transcript) (return-from handle-key))
    ((or (eq key :f4) (equal key '(:alt #\4))) (switch-room app :listener) (return-from handle-key))
    ((or (eq key :f5) (equal key '(:alt #\5))) (switch-room app :notebook) (return-from handle-key))
    ((or (eq key :f6) (equal key '(:alt #\6))) (switch-room app :field) (return-from handle-key))
    ((or (eq key :f7) (equal key '(:alt #\7)))
     (switch-room app :docs :remember-return (not (eq (app-room app) :docs)))
     (return-from handle-key))
    ((eq key :f8) (toggle-sizing app) (return-from handle-key))
    ((eq key :f9) (cycle-theme app) (return-from handle-key))
    ((or (eq key :f10) (equal key '(:alt #\0))) (switch-room app :yard) (return-from handle-key))
    ((eq key :f12)
     (if (eq (app-room app) :terminal)
         (setf (app-f12-open app) (not (app-f12-open app)) (app-dirty app) t)
         (setf (app-interactor-open app) (not (app-interactor-open app)) (app-dirty app) t))
     (return-from handle-key))
    ((or (and (consp key) (eq (first key) :alt) (member (second key) '(#\q #\Q)))
         (equal key '(:ctrl #\Q)))
     (if (app-prompt-modal app)
         (minimize-prompt-modal! app)
         (open-prompt-modal app))
     (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (member (second key) '(#\a #\A)))
     (jump-next-blocked app) (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (member (second key) '(#\u #\U)))
     (jump-next-unread app) (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (member (second key) '(#\p #\P)))
     (open-fuzzy-picker app) (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (char= (second key) #\;))
     (return-from-interrupt app) (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (char= (second key) #\[))
     (cycle-tab-shell app -1) (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (char= (second key) #\]))
     (cycle-tab-shell app 1) (return-from handle-key)))

  ;; 1z. Global Prompt V2 interactive modal capture
  (when (app-prompt-modal app)
    (handle-prompt-modal-key app key)
    (return-from handle-key))

  ;; 1a. F1 Desk Create / Delete modal capture
  (when (app-dialog-mode app)
    (handle-desk-dialog-key app key)
    (return-from handle-key))

  ;; 1b. Fuzzy picker overlay capture
  (when (app-fuzzy-open app)
    (let* ((matches (fuzzy-matches app))
           (n (length matches)))
      (cond
        ((eq key :esc)
         (setf (app-fuzzy-open app) nil (app-dirty app) t))
        ((or (eq key :down) (equal key '(:ctrl #\n)) (equal key '(:ctrl #\j)))
         (when (> n 0)
           (setf (app-fuzzy-sel app) (mod (1+ (app-fuzzy-sel app)) n) (app-dirty app) t)))
        ((or (eq key :up) (equal key '(:ctrl #\p)) (equal key '(:ctrl #\k)))
         (when (> n 0)
           (setf (app-fuzzy-sel app) (mod (+ (app-fuzzy-sel app) n -1) n) (app-dirty app) t)))
        ((eq key :pgdn)
         (when (> n 0)
           (setf (app-fuzzy-sel app) (min (1- n) (+ (app-fuzzy-sel app) 8)) (app-dirty app) t)))
        ((eq key :pgup)
         (when (> n 0)
           (setf (app-fuzzy-sel app) (max 0 (- (app-fuzzy-sel app) 8)) (app-dirty app) t)))
        ((eq key :enter)
         (setf (app-fuzzy-open app) nil)
         (when (> n 0)
           (let ((chosen (nth (min (1- n) (app-fuzzy-sel app)) matches)))
             (activate-fuzzy-item app chosen))))
        ((eq key :tab)
         (setf (app-fuzzy-open app) nil)
         (when (> n 0)
           (let ((chosen (nth (min (1- n) (app-fuzzy-sel app)) matches)))
             (if (fuzzy-item-p chosen)
                 (activate-fuzzy-item app chosen)
                 (progn
                   (select-agent app chosen)
                   (switch-room app :desk))))))
        ((equal key '(:ctrl #\t))
         (setf (app-fuzzy-open app) nil)
         (when (> n 0)
           (let ((chosen (nth (min (1- n) (app-fuzzy-sel app)) matches)))
             (if (fuzzy-item-p chosen)
                 (activate-fuzzy-item app chosen)
                 (progn
                   (select-agent app chosen)
                   (switch-room app :transcript))))))
        ((eq key :backspace)
         (let ((q (app-fuzzy-query app)))
           (when (> (length q) 0)
             (setf (app-fuzzy-query app) (subseq q 0 (1- (length q)))
                   (app-fuzzy-sel app) 0 (app-dirty app) t))))
        ((equal key '(:ctrl #\u))
         (setf (app-fuzzy-query app) "" (app-fuzzy-sel app) 0 (app-dirty app) t))
        ((characterp key)
         (setf (app-fuzzy-query app) (concatenate 'string (app-fuzzy-query app) (string key))
               (app-fuzzy-sel app) 0 (app-dirty app) t))))
    (return-from handle-key))

  ;; 2. Bottom Interactor capture
  (when (app-interactor-open app)
    (cond
      ((eq key :esc)
       (setf (app-interactor-open app) nil (app-interactor-buf app) "" (app-dirty app) t))
      ((eq key :enter)
       (let ((cmd (app-interactor-buf app)))
         (setf (app-interactor-open app) nil (app-interactor-buf app) "" (app-dirty app) t)
         (run-interactor-command app cmd)))
      ((eq key :backspace)
       (let ((s (app-interactor-buf app)))
         (when (> (length s) 0)
           (setf (app-interactor-buf app) (subseq s 0 (1- (length s))) (app-dirty app) t))))
      ((characterp key)
       (setf (app-interactor-buf app)
             (concatenate 'string (app-interactor-buf app) (string key))
             (app-dirty app) t)))
    (return-from handle-key))

  ;; 3. Inline Restart strip
  (when (and (or (app-restart-cond app) (app-connect-attempt app))
             (not (member (app-room app) '(:notebook :listener :terminal))))
    (cond
      ((eql key #\r) (attempt-connect app) (return-from handle-key))
      ((eql key #\o)
       (cancel-connect app)
       (setf (app-restart-cond app) nil (app-offline-p app) t
             (app-next-reconnect-ms app) 0)
       (switch-room app :notebook)
       (return-from handle-key))
      ((eql key #\i)
       (push (cons :err (format nil "~S" (app-restart-cond app))) (app-repl-log app))
       (setf (app-restart-cond app) nil)
       (switch-room app :listener)
       (return-from handle-key))))

  ;; 4. F2 Terminal passthrough mode
  (when (eq (app-room app) :terminal)
    (let* ((st (app-store app))
           (a (current-agent app))
           (view-rows (max 1 (- (cell-grid-rows (app-grid app)) 3)))
           (page-step (max 4 (- view-rows 4)))
           (follow (string= (store-sizing-policy st) "follow-active"))
           (live-rows (agent-live-row-count a))
           (max-py (if (or follow (zerop live-rows)) 0 (max 0 (- live-rows view-rows))))
           (scrolled (and a (> (agent-sb-offset a) 0))))
      (cond
        ((app-f12-open app)
         (cond
           ((and (app-unsent-key app) (member key '(#\r #\d)))
            (setf (app-f12-open app) nil (app-dirty app) t)
            (if (eql key #\r)
                (forward-key-to-side2 app nil :retry t)
                (setf (app-unsent-key app) nil (app-input-notice app) "Unsent input discarded.")))
           ((eq key :esc) (setf (app-f12-open app) nil (app-dirty app) t))
           ((eql key #\q)
            (setf (app-f12-open app) nil)
            (open-prompt-modal app))
           ((or (eql key #\/) (eql key #\p)) (open-fuzzy-picker app))
           ((eql key #\+)
            (setf (app-f12-open app) nil)
            (when (and a (integerp (agent-tab-id a)))
              (send-tab-add-shell st (agent-tab-id a) :host (agent-host a))
              (pulse-tx-led app)
              (setf (app-last-echo app) (format nil "(tab.add_shell tab#~D @~A)" (agent-tab-id a) (agent-host a))
                    (app-dirty app) t)
              (trigger-action-flash app)))
           ((eql key #\[)
            (setf (app-f12-open app) nil)
            (cycle-tab-shell app -1))
           ((eql key #\])
            (setf (app-f12-open app) nil)
            (cycle-tab-shell app 1))))
        ((or (eq key :pgup) (equal key '(:shift :pgup)))
         (terminal-scroll-view app page-step))
        ((or (eq key :pgdn) (equal key '(:shift :pgdn)))
         (terminal-scroll-view app (- page-step)))
        ((equal key '(:shift :up))
         (if (< (app-pan-y app) max-py)
             (setf (app-pan-y app) (min max-py (+ (app-pan-y app) 5)) (app-dirty app) t)
             (terminal-scroll-view app 5)))
        ((equal key '(:shift :down))
         (cond
           (scrolled
            (terminal-scroll-view app -5))
           ((> (app-pan-y app) 0)
            (setf (app-pan-y app) (max 0 (- (app-pan-y app) 5)) (app-dirty app) t))
           ((and a (= (agent-active-screen a) 1))
            (terminal-scroll-view app -5))))
        ((and scrolled (eq key :home))
         (terminal-scroll-view app 0 :to-top t))
        ((and scrolled (or (eq key :end) (eq key :esc)))
         (terminal-scroll-view app 0 :to-tail t))
        (t
         ;; Typing or sending a normal key returns cleanly to live tail first
         (when scrolled
           (setf (agent-sb-offset a) 0 (app-dirty app) t))
         (forward-key-to-side2 app key))))
    (return-from handle-key))

  ;; Jump-label mode (relative to current scroll window — supports Tree & Flat Desk)
  (when (app-jump-mode app)
    (setf (app-jump-mode app) nil (app-dirty app) t)
    (when (characterp key)
      (let ((pos (position key *jump-chars*)))
        (when pos
          (if (and (eq (app-room app) :desk) (eq (app-desk-view app) :tree))
              (let* ((nodes (build-desk-tree app))
                     (avail (max 1 (- (cell-grid-rows (app-grid app)) 4)))
                     (scr (app-desk-scroll app))
                     (vis-agents
                       (loop for vy below avail
                             for ni = (+ scr vy)
                             while (< ni (length nodes))
                             for nd = (aref nodes ni)
                             when (eq (desk-node-kind nd) :agent)
                               collect (desk-node-agent nd))))
                (when (< pos (length vis-agents))
                  (let ((chosen (nth pos vis-agents)))
                    (select-agent app chosen)
                    (setf (app-last-echo app) (format nil "(select-agent #~D)" (agent-session-id chosen))))))
              (let* ((g (app-grid app))
                     (hosts-h (min 6 (+ 2 (max 1 (length (store-hosts (app-store app)))))))
                     (slots (max 1 (floor (1+ (- (1- (- (cell-grid-rows g) 1 hosts-h)) 3)) 3)))
                     (start (max 0 (- (app-selected-idx app) (max 0 (1- slots)))))
                     (target (+ start pos)))
                (when (< target (length (store-agents (app-store app))))
                  (select-agent-at app target)
                  (setf (app-last-echo app) (format nil "(select-agent #~D)"
                                                  (agent-session-id (nth target (store-agents (app-store app))))))))))))
    (return-from handle-key))

  ;; 6. F4 Glish Shell / Listener typing, history, Ctrl+O full-TTY escape & PgUp/PgDn scroll
  (when (eq (app-room app) :listener)
    (let ((page (max 4 (- (cell-grid-rows (app-grid app)) 8))))
      (cond
        ((eq key :tab)
         (setf (app-inspector-open app) (not (app-inspector-open app)) (app-dirty app) t))
        ((eq key :pgup)
         (incf (app-repl-scroll app) page) (setf (app-dirty app) t))
        ((eq key :pgdn)
         (setf (app-repl-scroll app) (max 0 (- (app-repl-scroll app) page)) (app-dirty app) t))
        ((eq key :end)
         (setf (app-repl-scroll app) 0 (app-dirty app) t))
        ((eq key :up)
         (let ((hist (app-repl-history app)))
           (when hist
             (let ((next (min (1- (length hist)) (1+ (app-repl-hist-idx app)))))
               (setf (app-repl-hist-idx app) next
                     (app-repl-input app) (nth next hist)
                     (app-dirty app) t)))))
        ((eq key :down)
         (let ((hist (app-repl-history app))
               (cur (app-repl-hist-idx app)))
           (cond
             ((> cur 0)
              (let ((next (1- cur)))
                (setf (app-repl-hist-idx app) next
                      (app-repl-input app) (nth next hist)
                      (app-dirty app) t)))
             ((= cur 0)
              (setf (app-repl-hist-idx app) -1
                    (app-repl-input app) ""
                    (app-dirty app) t)))))
        ((eq key :enter)
         (if (%worker-busy-p app :shell)
             (%input-notice app "Command running. Input retained.")
             (let ((s (app-repl-input app)))
               (setf (app-repl-input app) "" (app-repl-scroll app) 0)
               (eval-lisp-string app s))))
        ((eq key :backspace)
         (let ((s (app-repl-input app)))
           (when (> (length s) 0)
             (setf (app-repl-input app) (subseq s 0 (1- (length s)))
                   (app-repl-scroll app) 0 (app-dirty app) t))))
        ((equal key '(:ctrl #\o))
         (setf (app-want-tty-shell app) t (app-dirty app) t))
        ((equal key '(:ctrl #\l))
         (setf (app-repl-log app) nil (app-repl-scroll app) 0 (app-dirty app) t))
        ((or (equal key '(:ctrl #\c)) (equal key '(:ctrl #\u)))
         (setf (app-repl-input app) "" (app-repl-hist-idx app) -1 (app-repl-scroll app) 0 (app-dirty app) t))
        ((equal key '(:ctrl #\d))
         (request-app-exit app))
        ((characterp key)
         (setf (app-repl-input app)
               (concatenate 'string (app-repl-input app) (string key))
               (app-repl-scroll app) 0
               (app-dirty app) t))))
    (return-from handle-key))

  ;; 7. F5 Notebook (Direct Switchyard Notes sidebar + Minimal Vim Modal Editor)
  (when (eq (app-room app) :notebook)
    (let ((page (max 4 (- (cell-grid-rows (app-grid app)) 6))))
      (cond
        ((equal key '(:ctrl #\b))
         (setf (app-note-sidebar app) (not (app-note-sidebar app))
               (app-note-focus app) :editor
               (app-dirty app) t)
         (return-from handle-key))
        ((and (eq key :tab)
              (or (and (app-note-sidebar app) (eq (app-note-focus app) :list))
                  (eq (or (app-note-vim-mode app) :normal) :normal)))
         (if (app-note-sidebar app)
             (setf (app-note-focus app)
                   (if (eq (app-note-focus app) :list) :editor :list))
             (setf (app-note-sidebar app) t
                   (app-note-focus app) :list))
         (when (eq (app-note-focus app) :editor)
           (setf (app-note-vim-mode app) :normal
                 (app-note-pending-key app) nil))
         (setf (app-dirty app) t)
         (return-from handle-key))
        ((equal key '(:ctrl #\s))
         (save-notebook app)
         (setf (app-dirty app) t)
         (return-from handle-key))
        ((equal key '(:ctrl #\r))
         (if (and (eq (app-note-source app) :switchyard) (app-note-id app))
             (open-sy-note-into-app app (app-note-id app))
             (load-notebook app))
         (setf (app-dirty app) t)
         (return-from handle-key)))

      ;; Sidebar list focus (:notes OR :files browser)
      (when (and (app-note-sidebar app) (eq (app-note-focus app) :list))
        (cond
          ((eql key #\f)
           (setf (app-note-sidebar-mode app)
                 (if (eq (app-note-sidebar-mode app) :files) :notes :files)
                 (app-dirty app) t)
           (when (eq (app-note-sidebar-mode app) :files)
             (refresh-local-files! app)))
          ((eq (app-note-sidebar-mode app) :files)
           (unless (app-files-dir app) (refresh-local-files! app))
           (let* ((entries (app-files-entries app))
                  (total (length entries)))
             (cond
               ((eq key :esc)
                (setf (app-note-focus app) :editor
                      (app-note-vim-mode app) :normal
                      (app-note-pending-key app) nil
                      (app-dirty app) t))
               ((or (eql key #\j) (eq key :down))
                (when (plusp total)
                  (setf (app-files-idx app) (mod (1+ (app-files-idx app)) total)
                        (app-dirty app) t)))
               ((or (eql key #\k) (eq key :up))
                (when (plusp total)
                  (setf (app-files-idx app) (mod (+ (app-files-idx app) total -1) total)
                        (app-dirty app) t)))
               ((eq key :pgdn)
                (when (plusp total)
                  (setf (app-files-idx app) (min (1- total) (+ (app-files-idx app) page))
                        (app-dirty app) t)))
               ((eq key :pgup)
                (when (plusp total)
                  (setf (app-files-idx app) (max 0 (- (app-files-idx app) page))
                        (app-dirty app) t)))
               ((or (eq key :backspace) (eql key #\h) (eq key :left))
                (setf (app-files-idx app) 0)
                (refresh-local-files! app (parent-directory-path (app-files-dir app))))
               ((eql key #\.)
                (setf (app-files-show-hidden app) (not (app-files-show-hidden app))
                      (app-files-idx app) 0)
                (refresh-local-files! app))
               ((eql key #\r)
                (refresh-local-files! app))
               ((or (eq key :enter) (eql key #\l) (eq key :right))
                (when (plusp total)
                  (let ((ent (nth (min (1- total) (app-files-idx app)) entries)))
                    (if (getf ent :dir-p)
                        (progn
                          (setf (app-files-idx app) 0)
                          (refresh-local-files! app (getf ent :path)))
                        (open-local-file-into-app app (getf ent :path)))))))))
          (t
           (let* ((notes (sy-store-notes (app-sy app)))
                  (total (1+ (length notes))))
             (cond
               ((eq key :esc)
                (setf (app-note-focus app) :editor
                      (app-note-vim-mode app) :normal
                      (app-note-pending-key app) nil
                      (app-dirty app) t))
               ((or (eql key #\j) (eq key :down))
                (setf (app-note-list-idx app) (mod (1+ (app-note-list-idx app)) total)
                      (app-dirty app) t))
               ((or (eql key #\k) (eq key :up))
                (setf (app-note-list-idx app) (mod (+ (app-note-list-idx app) total -1) total)
                      (app-dirty app) t))
               ((eq key :pgdn)
                (setf (app-note-list-idx app) (min (1- total) (+ (app-note-list-idx app) page))
                      (app-dirty app) t))
               ((eq key :pgup)
                (setf (app-note-list-idx app) (max 0 (- (app-note-list-idx app) page))
                      (app-dirty app) t))
               ((eql key #\r)
                (%refresh-view app :notes))
               ((eql key #\n)
                (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
                  (declare (ignore sec))
                  (let ((title (format nil "Field Note ~4,'0D-~2,'0D-~2,'0D ~2,'0D:~2,'0D" yr mon day hr min)))
                    (sy-note-new title))))
               ((eq key :enter)
                (let ((idx (app-note-list-idx app)))
                  (if (zerop idx)
                      (progn
                        (load-notebook app)
                        (setf (app-note-focus app) :editor
                              (app-note-vim-mode app) :normal
                              (app-dirty app) t))
                      (let ((chosen (nth (1- idx) notes)))
                        (when chosen (open-sy-note-into-app app (sy-note-id chosen)))))))))))
        (return-from handle-key))

      ;; Editor focus (Vim modal editing)
      (handle-notebook-editor-key app key page))
    (return-from handle-key))

  ;; 8. Cockpit Navigation Mode (F1 Desk, F3 Transcript, F6 Field, F7 Docs)
  (cond
    ((eql key #\/) (open-fuzzy-picker app))
    ((eql key #\y) (switch-room app :yard))
    ((eql key #\S) (screensaver t))
    ((eql key #\:) (setf (app-interactor-open app) t (app-interactor-buf app) "" (app-dirty app) t))
    ((eql key #\?) (open-context-docs app))
    ((eql key #\g) (setf (app-jump-mode app) t (app-dirty app) t))
    ((eql key #\a) (jump-next-blocked app))
    ((eql key #\q) (request-app-exit app))
    ((eq (app-room app) :docs)
     (let ((n (length *docs-topics*)))
       (cond
         ((or (eql key #\j) (eq key :down))
          (setf (app-docs-topic app) (mod (1+ (app-docs-topic app)) n)
                (app-docs-scroll app) 0 (app-dirty app) t))
         ((or (eql key #\k) (eq key :up))
          (setf (app-docs-topic app) (mod (+ (app-docs-topic app) n -1) n)
                (app-docs-scroll app) 0 (app-dirty app) t))
         ((or (eq key :pgdn) (eql key #\Space))
          (incf (app-docs-scroll app) 8) (setf (app-dirty app) t))
         ((eq key :pgup)
          (setf (app-docs-scroll app) (max 0 (- (app-docs-scroll app) 8)) (app-dirty app) t))
         ((eq key :esc)
          (if (app-prev-room app) (return-from-interrupt app) (switch-room app :desk)))
         ((and (characterp key) (char<= #\1 key #\7))
          (setf (app-docs-topic app) (- (char-code key) (char-code #\1))
                (app-docs-scroll app) 0 (app-dirty app) t)))))
    ((eq (app-room app) :desk)
     (let ((n (length (store-agents (app-store app))))
           (tree-mode (eq (app-desk-view app) :tree))
           (page (max 4 (- (cell-grid-rows (app-grid app)) 8))))
       (cond
         ((eq key :tab)
          (setf (app-desk-view app) (if tree-mode :flat :tree)
                (app-last-echo app) (format nil "(desk-view ~S)" (app-desk-view app))
                (app-dirty app) t))
         ((and tree-mode (eql key #\c))
          (desk-toggle-all-collapse app))
         ((eql key #\e)
          (setf (app-desk-show-exited app) (not (app-desk-show-exited app))
                (app-last-echo app) (format nil "(show-exited ~A)" (if (app-desk-show-exited app) "on" "off"))
                (app-dirty app) t))
         ((eql key #\f)
          (setf (app-desk-recent-only app) (not (app-desk-recent-only app))
                (app-desk-scroll app) 0
                (app-last-echo app) (format nil "(desk-recent ~A)" (if (app-desk-recent-only app) ":on" ":off"))
                (app-dirty app) t))
         ((or (eql key #\j) (eq key :down))
          (if tree-mode
              (desk-move-tree-cursor app 1)
              (when (> n 0) (select-agent-at app (1+ (app-selected-idx app))))))
         ((or (eql key #\k) (eq key :up))
          (if tree-mode
              (desk-move-tree-cursor app -1)
              (when (> n 0) (select-agent-at app (+ (app-selected-idx app) n -1)))))
         ((eq key :pgdn)
          (if tree-mode
              (desk-move-tree-cursor app page)
              (when (> n 0) (select-agent-at app (min (1- n) (+ (app-selected-idx app) 5))))))
         ((eq key :pgup)
          (if tree-mode
              (desk-move-tree-cursor app (- page))
              (when (> n 0) (select-agent-at app (max 0 (- (app-selected-idx app) 5))))))
         ((eq key :home)
          (if tree-mode
              (let ((nodes (build-desk-tree app)))
                (when (> (length nodes) 0) (desk-set-cursor-node! app (aref nodes 0))))
              (when (> n 0) (select-agent-at app 0))))
         ((eq key :end)
          (if tree-mode
              (let ((nodes (build-desk-tree app)))
                (when (> (length nodes) 0) (desk-set-cursor-node! app (aref nodes (1- (length nodes))))))
              (when (> n 0) (select-agent-at app (1- n)))))
         ((eql key #\u)
          (jump-next-unread app))
         ((and tree-mode (or (eql key #\h) (eq key :left)))
          (let* ((nodes (build-desk-tree app))
                 (nd (when (> (length nodes) 0) (aref nodes (desk-cursor-index app nodes)))))
            (when nd
              (if (and (member (desk-node-kind nd) '(:host :space :tab)) (not (desk-node-collapsed nd)))
                  (setf (gethash (desk-node-key nd) (app-desk-collapsed app)) t
                        (app-dirty app) t)
                  (when (desk-node-parent-key nd)
                    (let ((pnode (find (desk-node-parent-key nd) nodes :key #'desk-node-key :test #'equal)))
                      (when pnode (desk-set-cursor-node! app pnode))))))))
         ((and tree-mode (or (eql key #\l) (eq key :right)))
          (let* ((nodes (build-desk-tree app))
                 (cidx (desk-cursor-index app nodes))
                 (nd (when (> (length nodes) 0) (aref nodes cidx))))
            (when nd
              (cond
                ((eq (desk-node-kind nd) :agent)
                 (switch-room app :terminal))
                ((eq (desk-node-kind nd) :unread) (jump-next-unread app))
                ((desk-node-collapsed nd)
                 (remhash (desk-node-key nd) (app-desk-collapsed app))
                 (setf (app-dirty app) t))
                ((< (1+ cidx) (length nodes))
                 (desk-set-cursor-node! app (aref nodes (1+ cidx))))))))
         ((and tree-mode (eql key #\Space))
          (let* ((nodes (build-desk-tree app))
                 (nd (when (> (length nodes) 0) (aref nodes (desk-cursor-index app nodes)))))
            (cond ((and nd (eq (desk-node-kind nd) :unread)) (jump-next-unread app))
                  ((and nd (not (eq (desk-node-kind nd) :agent)))
                   (if (desk-node-collapsed nd)
                       (remhash (desk-node-key nd) (app-desk-collapsed app))
                       (setf (gethash (desk-node-key nd) (app-desk-collapsed app)) t))
                   (setf (app-dirty app) t)))))
         ((eq key :enter)
          (if tree-mode
              (let* ((nodes (build-desk-tree app))
                     (nd (when (> (length nodes) 0) (aref nodes (desk-cursor-index app nodes)))))
                (cond
                  ((null nd) nil)
                  ((eq (desk-node-kind nd) :agent)
                   (switch-room app :terminal))
                  ((eq (desk-node-kind nd) :unread) (jump-next-unread app))
                  (t
                   (if (desk-node-collapsed nd)
                       (remhash (desk-node-key nd) (app-desk-collapsed app))
                       (setf (gethash (desk-node-key nd) (app-desk-collapsed app)) t))
                   (setf (app-dirty app) t))))
              (switch-room app :terminal)))
         ((or (eql key #\n) (eql key #\+))
          (open-create-dialog app))
         ((eql key #\s)
          (open-create-dialog app :kind :shell))
         ((eql key #\[)
          (cycle-tab-shell app -1))
         ((eql key #\])
          (cycle-tab-shell app 1))
         ((or (eql key #\d) (eq key :delete))
          (open-delete-dialog app))
         ((eql key #\x)
          (clear-bell))
         ((eql key #\v)   (switch-room app :transcript))
         ((eql key #\i)   (setf (app-inspector-open app) t) (switch-room app :listener))
         ((eql key #\R)
          (open-rename-dialog app))
         ((eql key #\o)
          (open-prompt-modal app))
         ((eql key #\r)
          (refresh-all-fleet-hosts! (app-store app)))
         ((and (characterp key) (char<= #\1 key #\9))
          (let ((idx (1- (digit-char-p key))))
            (loop for box in (app-ui-hitboxes app) for hit = (fourth box)
                  when (and (consp hit) (eq :answer (first hit)) (= idx (second hit)))
                    do (answer-visible-option app hit) (return)))))))
    ((eq (app-room app) :transcript)
     (let* ((a (current-agent app))
            (turns (when a (agent-tx-turns a)))
            (n (length turns))
            (page (max 4 (- (cell-grid-rows (app-grid app)) 6))))
       (cond
         ((or (eql key #\j) (eq key :down))
          (setf (app-tx-follow app) nil
                (app-tx-scroll app) (1+ (app-tx-scroll app))
                (app-dirty app) t))
         ((or (eql key #\k) (eq key :up))
          (setf (app-tx-follow app) nil
                (app-tx-scroll app) (max 0 (1- (app-tx-scroll app)))
                (app-dirty app) t))
         ((eq key :pgdn)
          (setf (app-tx-follow app) nil
                (app-tx-scroll app) (+ (app-tx-scroll app) page)
                (app-dirty app) t))
         ((eq key :pgup)
          (setf (app-tx-follow app) nil
                (app-tx-scroll app) (max 0 (- (app-tx-scroll app) page))
                (app-dirty app) t))
         ((or (eql key #\n) (eql key #\])) (tx-jump-turn app 1))
         ((or (eql key #\p) (eql key #\[)) (tx-jump-turn app -1))
         ((or (eql key #\t) (eq key :home))
          (setf (app-tx-follow app) nil (app-tx-scroll app) 0 (app-tx-selected app) 0 (app-dirty app) t))
         ((or (eql key #\G) (eq key :end))
          (setf (app-tx-follow app) t (app-dirty app) t))
         ((or (eql key #\Space) (eq key :enter))
          (when (and turns (< (app-tx-selected app) n))
            (let ((tr (nth (app-tx-selected app) turns)))
              (when (string= (transcript-turn-role tr) "TOOL")
                (setf (transcript-turn-open tr) (not (transcript-turn-open tr))
                      (app-dirty app) t)))))
         ((eql key #\r) (sync-transcript-view app :refresh)))))
    ((eq (app-room app) :yard)
     (cond
       ((eq key :tab)
        (setf (app-sy-pane app) (if (eq (app-sy-pane app) :hosts) :workloads :hosts)
              (app-dirty app) t))
       ((eql key #\f)
        (setf (app-sy-running-only app) (not (app-sy-running-only app))
              (app-sy-wl-idx app) 0 (app-dirty app) t))
       ((eql key #\h)
        (setf (app-sy-filter-host app) (not (app-sy-filter-host app))
              (app-sy-wl-idx app) 0 (app-dirty app) t))
       ((eql key #\r)
        (%refresh-view app :fleet)
        (setf (app-dirty app) t))
       ((or (eql key #\j) (eq key :down))
        (if (eq (app-sy-pane app) :hosts)
            (let ((n (length (sy-store-hosts (app-sy app)))))
              (when (> n 0) (setf (app-sy-host-idx app) (mod (1+ (app-sy-host-idx app)) n) (app-dirty app) t)))
            (let ((n (length (filtered-sy-workloads app))))
              (when (> n 0) (setf (app-sy-wl-idx app) (mod (1+ (app-sy-wl-idx app)) n) (app-dirty app) t)))))
       ((or (eql key #\k) (eq key :up))
        (if (eq (app-sy-pane app) :hosts)
            (let ((n (length (sy-store-hosts (app-sy app)))))
              (when (> n 0) (setf (app-sy-host-idx app) (mod (+ (app-sy-host-idx app) n -1) n) (app-dirty app) t)))
            (let ((n (length (filtered-sy-workloads app))))
              (when (> n 0) (setf (app-sy-wl-idx app) (mod (+ (app-sy-wl-idx app) n -1) n) (app-dirty app) t)))))
       ((eq key :pgdn)
        (let ((page (max 4 (- (cell-grid-rows (app-grid app)) 10))))
          (if (eq (app-sy-pane app) :hosts)
              (let ((n (length (sy-store-hosts (app-sy app)))))
                (when (> n 0) (setf (app-sy-host-idx app) (min (1- n) (+ (app-sy-host-idx app) page)) (app-dirty app) t)))
              (let ((n (length (filtered-sy-workloads app))))
                (when (> n 0) (setf (app-sy-wl-idx app) (min (1- n) (+ (app-sy-wl-idx app) page)) (app-dirty app) t))))))
       ((eq key :pgup)
        (let ((page (max 4 (- (cell-grid-rows (app-grid app)) 10))))
          (if (eq (app-sy-pane app) :hosts)
              (let ((n (length (sy-store-hosts (app-sy app)))))
                (when (> n 0) (setf (app-sy-host-idx app) (max 0 (- (app-sy-host-idx app) page)) (app-dirty app) t)))
              (let ((n (length (filtered-sy-workloads app))))
                (when (> n 0) (setf (app-sy-wl-idx app) (max 0 (- (app-sy-wl-idx app) page)) (app-dirty app) t))))))))
    ((eq (app-room app) :field)
     (let ((page (max 4 (- (cell-grid-rows (app-grid app)) 8))))
       (cond
         ((eq key :pgup)
          (incf (app-serial-scroll app) page) (setf (app-dirty app) t))
         ((eq key :pgdn)
          (setf (app-serial-scroll app) (max 0 (- (app-serial-scroll app) page)) (app-dirty app) t))
         ((eql key #\w) (open-wifi app))
         ((eql key #\r)
          (setf (app-hw app) (read-hw-snapshot)
                (app-lilac app) (read-lilac-snapshot))
          (record-hw-sample! app)
          (if (sy-configured-p (app-sy app))
              (%refresh-view app :quota)
              (setf (app-last-echo app) "(hw-refresh)"))
          (setf (app-dirty app) t))
         ((eql key #\s)
          (setf (app-field-right-mode app)
                (if (field-showing-lilac-p app) :serial :lilac)
                (app-dirty app) t))
         ((eql key #\{)
          (let ((cur (or (hw-snapshot-audio-pct (app-hw app)) 50)))
            (field-volume-set app (- cur 5))))
         ((eql key #\})
          (let ((cur (or (hw-snapshot-audio-pct (app-hw app)) 50)))
            (field-volume-set app (+ cur 5))))
         ((eql key #\m)
          (field-mute-toggle app))
         ((eql key #\p)
          (power-profile (next-power-profile (hw-snapshot-power-profile (app-hw app)))))
         ((eql key #\1) (power-profile :cool))
         ((eql key #\2) (power-profile :balanced))
         ((eql key #\3) (power-profile :turbo))
         ((eql key #\b)
          (setf (app-bell-enabled app) (not (app-bell-enabled app))
                (app-last-echo app) (format nil "(bell ~A)" (if (app-bell-enabled app) "on" "off"))
                (app-dirty app) t)
          (trigger-action-flash app))
         ((or (eql key #\<) (eql key #\,))
          (pointer-speed (- (or (hw-snapshot-pointer-speed (app-hw app)) 1.0) 0.40)))
         ((or (eql key #\>) (eql key #\.))
          (pointer-speed (+ (or (hw-snapshot-pointer-speed (app-hw app)) 1.0) 0.40)))
         ((eql key #\T)
          (pointer-tap :toggle))
         ((eql key #\M)
          (mouse-mode :toggle))
         ((eql key #\t)
          (set-transition (next-transition-style (app-transition-style app))))
         ((or (eql key #\-) (eql key #\[))
          (let ((cur (or (hw-snapshot-backlight-pct (app-hw app)) 50)))
            (brightness (- cur 10))))
         ((or (eql key #\+) (eql key #\=) (eql key #\]))
          (let ((cur (or (hw-snapshot-backlight-pct (app-hw app)) 50)))
            (brightness (+ cur 10))))
         ((eql key #\c)
          (let ((dev (find-serial-device)))
            (when (and dev (< (app-serial-fd app) 0))
              (let ((fd (%cadrlet-open-serial dev 115200)))
                (if (>= fd 0)
                    (progn
                      (setf (app-serial-fd app) fd (app-serial-dev app) dev
                            (app-serial-scroll app) 0
                            (app-dirty app) t)
                      (setf (app-serial-lines app)
                            (append (app-serial-lines app)
                                    (list (format nil "--- Connected ~A @ 115200 8N1 ---" dev)))))
                    (setf (app-last-echo app) (format nil "; open ~A failed" dev)
                          (app-dirty app) t))))))
         ((eql key #\d)
          (when (>= (app-serial-fd app) 0)
            (%cadrlet-close-fd (app-serial-fd app))
            (setf (app-serial-fd app) -1 (app-dirty app) t)
            (setf (app-serial-lines app)
                  (append (app-serial-lines app) (list "--- Disconnected ---"))))))))))

(defun handle-side2-post-message! (app ev-kind)
  "Preserve remote-host selection across :welcome fleet fan-out and reattach once target agent arrives."
  (let ((st (app-store app)))
    (when (eq ev-kind :welcome)
      (let ((key (app-selected-key app)))
        (when (and key
                   (store-is-fleet st)
                   (not (find key (store-agents st) :key #'agent-key :test #'equal)))
          (setf (app-pending-remote-key-until-ms app) (+ (safe-now-ms) 4000)))))
    (when (and (app-reattach-on-welcome app)
               (member ev-kind '(:welcome :response :terminal-created)))
      (if (not (eq (app-room app) :terminal))
          (setf (app-reattach-on-welcome app) nil)
          (let ((a (current-agent app)))
            (when a
              (setf (app-reattach-on-welcome app) nil
                    (app-pending-remote-key-until-ms app) 0)
              (let ((g (app-grid app)))
                (send-terminal-attach st a
                                      (cell-grid-cols g)
                                      (max 10 (- (cell-grid-rows g) 3))))))))))

(defun detect-wake-and-schedule-reconnect (app now-wall now-ms)
  "Detect S3 suspend/resume via a wall-clock jump (>8s) and schedule clean WS reconnect."
  (let* ((prev-wall (app-last-wall-sec app))
         (gap (- now-wall prev-wall)))
    (setf (app-last-wall-sec app) now-wall)
    (when (and (not (app-offline-p app)) (> (abs gap) 8) (store-ws (app-store app)))
      (let ((ws (store-ws (app-store app))))
        (cancel-connect app)
        (ws-close ws)
        (store-handle-disconnect (app-store app) :reason "S3 suspend/wake" :now-ms now-ms)
        (setf (app-reattach-on-welcome app)
              (or (app-reattach-on-welcome app) (eq (app-room app) :terminal))
              (app-next-reconnect-ms app) (+ now-ms 1500)
              (app-last-echo app) "; woke from S3 — reconnecting..."
              (app-dirty app) t)
        t))))

(defun run-event-loop (app)
  (ensure-tty-shim)
  (%cadrlet-signals-init)
  (let ((sig-fd (%cadrlet-signal-fd))
        (reader (make-key-reader))
        (stdin-buf (make-array 4096 :element-type '(unsigned-byte 8)))
        (raw-ok (zerop (%cadrlet-tty-enter-raw 0))))
    (unwind-protect
         (progn
           ;; Enter alternate screen buffer + SGR-1006 click/wheel mouse mode
           (fd-write-string 1 (format nil "~C[?1049h~C[2J~C[?2004h" #\Escape #\Escape #\Escape))
           (when (app-mouse-enabled app)
             (set-terminal-mouse-mode t))
           (load-notebook app)
           (let ((now (monotonic-ms)))
             (setf (app-tty-active app) t
                   (app-hw app) (read-hw-snapshot)
                   (app-last-hw-ms app) now
                   (app-last-anim-ms app) now
                   (app-last-input-ms app) now))
           (record-hw-sample! app)
           (unless (app-no-intro app)
             (let ((hw (app-hw app))
                   (ws (store-ws (app-store app))))
               (play-crt-boot-intro
                (app-grid app) (app-theme app)
                :subtitle "COMMON LISP CYBERDECK"
                :checks (list (cons "RUNTIME"    (format nil "~A ~A (~A)"
                                                         (lisp-implementation-type)
                                                         (lisp-implementation-version)
                                                         (machine-type)))
                              (cons "POWER"      (if (hw-snapshot-bat-pct hw)
                                                     (format nil "BAT0 ~D% (~A)" (hw-snapshot-bat-pct hw) (hw-snapshot-bat-status hw))
                                                     (format nil "MEM ~D / ~D MiB" (hw-snapshot-mem-used-mb hw) (hw-snapshot-mem-total-mb hw))))
                              (cons "SIDE2"      (if ws
                                                     (format nil "~A (~A)"
                                                             (ws-client-url-summary ws)
                                                             (protocol-subprotocol-string (ws-client-protocol ws)))
                                                     "offline demo"))
                              (cons "SWITCHYARD" (if (sy-configured-p (app-sy app)) "configured (CA pinned)" "not configured"))
                              (cons "GENERIX"    (if (gx-configured-p (app-gx app)) (gx-client-label (app-gx app)) "not configured")))))
             (setf (cell-grid-force-full (app-grid app)) t))
           (when (store-ws (app-store app))
             (attempt-connect app))
           (loop while (app-running app) do
             (poll-connect app)
             (poll-view-workers app)
             ;; Ctrl+O full-TTY interactive shell escape (for vim, htop, doas, ssh)
             (when (and (app-want-tty-shell app) (not (%worker-busy-p app :shell)))
               (setf (app-want-tty-shell app) nil)
               (set-terminal-mouse-mode nil)
               (fd-write-string 1 (format nil "~C[?2004l~C[0m~C[?25h~C[?1049l" #\Escape #\Escape #\Escape #\Escape))
               (when raw-ok (%cadrlet-tty-leave-raw 0))
               (let ((sh (find-interactive-shell-bin)))
                 (fd-write-string 1 (format nil "~%[cadrlet suspended -> ~A; type 'exit' to return]~%" sh))
                 (ignore-errors
                   (sb-ext:run-program sh '("-l") :input t :output t :error t :wait t)))
               (setf raw-ok (zerop (%cadrlet-tty-enter-raw 0)))
               (fd-write-string 1 (format nil "~C[?1049h~C[2J~C[?2004h" #\Escape #\Escape #\Escape))
               (when (app-mouse-enabled app)
                 (set-terminal-mouse-mode t))
               (multiple-value-bind (r c) (tty-size 1)
                 (setf (app-grid app) (make-grid c r)))
               (glish-sync-cwd!)
               (setf (app-last-wall-sec app) (get-universal-time)
                     (cell-grid-force-full (app-grid app)) t
                     (app-last-echo app) "; returned from interactive shell"
                     (app-dirty app) t))
             (when (store-send-problem (app-store app))
               (%input-notice app (shiftf (store-send-problem (app-store app)) nil)))
             (when (or (app-dirty app)
                       (and (app-bg-dirty app)
                            (>= (- (safe-now-ms) (app-last-render-ms app)) +bg-render-interval-ms+)))
               (sync-transcript-view app)
               (render-app app))
             (let* ((ws (store-ws (app-store app)))
                    (ws-fd (if (and ws (ws-client-connected ws)) (ws-client-fd ws) -1))
                    (ser-fd (app-serial-fd app))
                    (timeout-ms (key-reader-wait-ms reader (monotonic-ms)
                                                    (ws-wait-ms ws (compute-poll-timeout-ms app))))
                    (write-fd (if (and ws (ws-client-stream ws)
                                       (cl-side2:transport-wants-write-p (ws-client-stream ws)))
                                  ws-fd -1))
                    (revs (poll-fds (list 0 sig-fd ws-fd ser-fd) timeout-ms write-fd)))
               ;; 0: stdin
               (when (logtest (aref revs 0) +poll-in+)
                 (multiple-value-bind (n st) (fd-read-into 0 stdin-buf)
                   (when (eq st :ok)
                     (let ((keys (feed-key-bytes reader stdin-buf n (monotonic-ms))))
                       (fill stdin-buf 0 :end n)
                       (dolist (k keys) (handle-key app k))))))
               (dolist (k (flush-key-reader reader (monotonic-ms))) (handle-key app k))
               ;; 1: signals (SIGWINCH / SIGTERM)
               (when (logtest (aref revs 1) +poll-in+)
                 (dolist (s (drain-signals))
                   (cond
                     ((= s +sig-winch+)
                      (multiple-value-bind (r c) (tty-size 1)
                        (setf (app-grid app) (make-grid c r)
                              (app-dirty app) t)
                        (when (eq (app-room app) :terminal)
                          (send-terminal-resize (app-store app) (current-agent app) c (max 10 (- r 3))))))
                     ((or (= s +sig-term+) (= s +sig-int+))
                      (setf (app-running app) nil)))))
               ;; 2: side2 WebSocket (text JSON + v2 S2F2 binary frames via cl-side2)
               (when (and (>= ws-fd 0)
                          (eq ws (store-ws (app-store app)))
                          (or (plusp (aref revs 2)) (zerop (ws-wait-ms ws 1))))
                 (handler-case
                     (dolist (ev (ws-poll-events ws))
                       (case (first ev)
                         (:text
                          (handler-case
                              (multiple-value-bind (ev-kind rpc-err-p)
                                  (handle-side2-raw-message (app-store app) (second ev))
                                (handle-side2-post-message! app ev-kind)
                                (when rpc-err-p
                                  (setf (app-last-echo app) (format nil "; ~A" (store-last-note (app-store app)))))
                                (unless (app-screensaver-on app)
                                  (pulse-rx-led app)
                                  (if (member ev-kind '(:welcome :prompt-created :prompt-resolved :response :rpc-error))
                                      (setf (app-dirty app) t)
                                      (setf (app-bg-dirty app) t))))
                            (error () (%input-notice app "Could not apply SIDE2 update. Refresh the view."))))
                         (:binary
                          (handler-case
                              (progn
                                (handle-side2-binary-frame (app-store app) (second ev))
                                (unless (app-screensaver-on app)
                                  (pulse-rx-led app)
                                  (setf (app-dirty app) t)))
                            (error () (%input-notice app "Could not apply terminal frame. Reattach to refresh."))))))
                   (side2-error (c)
                     (ws-close ws)
                     (setf (app-reattach-on-welcome app) (eq (app-room app) :terminal))
                     (%connection-failed app c))))
               ;; 3: USB-Serial
               (when (and (>= ser-fd 0) (logtest (aref revs 3) +poll-in+))
                 (multiple-value-bind (bytes st) (fd-read-octets ser-fd 1024)
                   (when (eq st :ok)
                     (let ((s (sb-ext:octets-to-string bytes :external-format :latin-1)))
                       (setf (app-serial-lines app)
                             (last (append (app-serial-lines app) (list s)) 120)
                             (app-dirty app) t)))))
               ;; Periodic animation tick (~4.5 Hz), blocked bell, idle screensaver, HW refresh
               (let ((now (monotonic-ms))
                     (now-wall (get-universal-time)))
                 ;; The shared client uses its own process-relative clock.
                 (when (and ws (ws-client-connected ws))
                   (cl-side2:client-expire-requests (store-client (app-store app))))
                 ;; Detect S3 suspend/resume via wall-clock jump (CLOCK_MONOTONIC pauses during S3)
                 (detect-wake-and-schedule-reconnect app now-wall now)
                 (when (and ws (not (app-offline-p app)) (not (app-connect-attempt app))
                            (not (ws-client-connected ws)) (plusp (app-next-reconnect-ms app))
                            (>= now (app-next-reconnect-ms app)))
                   (attempt-connect app))
                 ;; Optional alert bell when blocked count increases (zero-alloc)
                 (let ((bl-n (count-blocked-agents (app-store app))))
                   (when (and (app-bell-enabled app) (> bl-n (app-prev-blocked app)))
                     (fd-write-string 1 (string #\Bel)))
                   (setf (app-prev-blocked app) bl-n))
                 ;; Expire TX/RX bus LED and action flash cleanly so poll drops back to 2000ms deep sleep
                 (let ((now-s (safe-now-ms)))
                   (when (and (> (app-rx-flash-ms app) 0) (>= now-s (app-rx-flash-ms app)))
                     (setf (app-rx-flash-ms app) 0 (app-dirty app) t))
                   (when (and (> (app-tx-flash-ms app) 0) (>= now-s (app-tx-flash-ms app)))
                     (setf (app-tx-flash-ms app) 0 (app-dirty app) t))
                   (when (and (> (app-action-flash-ms app) 0) (>= now-s (app-action-flash-ms app)))
                     (setf (app-action-flash-ms app) 0 (app-dirty app) t)))
                 ;; Living telemetry spinner / pulse / screensaver clock tick
                 (let ((tick-ms (if (app-screensaver-on app) +screensaver-tick-ms+ 220)))
                   (when (> (- now (app-last-anim-ms app)) tick-ms)
                     (incf (app-anim-tick app))
                     (setf (app-last-anim-ms app) now)
                     (when (or (app-screensaver-on app)
                               (> (app-prev-blocked app) 0)
                               (and (eq (app-room app) :desk)
                                    (any-working-agent-p (app-store app))))
                       (setf (app-dirty app) t))))
                 ;; Auto idle screensaver
                 (when (and (not (app-screensaver-on app))
                            (integerp (app-idle-secs app))
                            (> (app-idle-secs app) 0)
                            (> (- now (app-last-input-ms app)) (* 1000 (app-idle-secs app))))
                   (close-wifi app)
                   (setf (app-screensaver-on app) t
                         (cell-grid-force-full (app-grid app)) t
                         (app-dirty app) t))
                 (when (> (- now (app-last-hw-ms app)) 5000)
                   (setf (app-hw app) (read-hw-snapshot)
                         (app-last-hw-ms app) now
                         (app-dirty app) t)
                   (record-hw-sample! app))))))
      ;; Always restore terminal cleanly
      (close-wifi app)
      (when (>= (app-serial-fd app) 0) (%cadrlet-close-fd (app-serial-fd app)))
      (cancel-connect app)
      (when (store-ws (app-store app)) (ws-close (store-ws (app-store app))))
      (set-terminal-mouse-mode nil)
      (fd-write-string 1 (format nil "~C[?2004l~C[0m~C[?25h~C[?1049l" #\Escape #\Escape #\Escape #\Escape))
      (when raw-ok (%cadrlet-tty-leave-raw 0))
      (preserve-note-draft app))))
