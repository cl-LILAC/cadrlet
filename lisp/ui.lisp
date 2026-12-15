(in-package #:cadrlet)

;;; ============================================================================
;;; Global Live State (directly inspectable & scriptable from F4 Listener)
;;; ============================================================================

(defvar *app* nil)
(defvar *hosts* nil)
(defvar *agents* nil)
(defvar *inbox* nil)
(defvar *current* nil)

(defclass cadrlet-app ()
  ((store            :initarg :store :accessor app-store)
   (grid             :initarg :grid  :accessor app-grid)
   (room             :initform :desk :accessor app-room)
   (prev-room        :initform nil   :accessor app-prev-room)
   (theme            :initarg :theme :initform :amber :accessor app-theme)
   (running          :initform t     :accessor app-running)
   (selected-idx     :initform 0     :accessor app-selected-idx)
   (jump-mode        :initform nil   :accessor app-jump-mode)
   (interactor-open  :initform nil   :accessor app-interactor-open)
   (interactor-buf   :initform ""    :accessor app-interactor-buf)
   (last-echo        :initform "(cadrlet:ready)" :accessor app-last-echo)
   (restart-cond     :initform nil   :accessor app-restart-cond)
   (f12-open         :initform nil   :accessor app-f12-open)
   (pan-x            :initform 0     :accessor app-pan-x)
   (tx-scroll        :initform 0     :accessor app-tx-scroll)
   (tx-selected      :initform 0     :accessor app-tx-selected)
   ;; F4 Listener state
   (repl-input       :initform ""    :accessor app-repl-input)
   (repl-log         :initform nil   :accessor app-repl-log)
   (inspector-open   :initform t     :accessor app-inspector-open)
   ;; F5 Notebook state
   (note-path        :initform nil   :accessor app-note-path)
   (note-lines       :initform (list "# cadrlet field notes" "" "") :accessor app-note-lines)
   (note-row         :initform 2     :accessor app-note-row)
   (note-col         :initform 0     :accessor app-note-col)
   (note-dirty       :initform nil   :accessor app-note-dirty)
   ;; F6 Field hardware + serial
   (hw               :initform (make-hw-snapshot) :accessor app-hw)
   (last-hw-ms       :initform 0     :accessor app-last-hw-ms)
   (last-ping-ms     :initform 0     :accessor app-last-ping-ms)
   (serial-fd        :initform -1    :accessor app-serial-fd)
   (serial-dev       :initform nil   :accessor app-serial-dev)
   (serial-lines     :initform (list "USB-serial idle. Press [c] to connect /dev/ttyUSB0 (115200 8N1).") :accessor app-serial-lines)
   (serial-input     :initform ""    :accessor app-serial-input)
   (dirty            :initform t     :accessor app-dirty)))

(defun sync-globals (app)
  (let* ((st (app-store app))
         (ags (store-agents st))
         (idx (max 0 (min (max 0 (1- (length ags))) (app-selected-idx app)))))
    (setf (app-selected-idx app) idx
          *app* app
          *hosts* (store-hosts st)
          *agents* ags
          *inbox* (store-questions st)
          *current* (when ags (nth idx ags)))))

(defun current-agent (app)
  (sync-globals app)
  *current*)

;;; ============================================================================
;;; Interactive Lisp API (for F4 Listener & bottom Interactor)
;;; ============================================================================

(declaim (ftype (function (t) t) attempt-connect toggle-sizing)
         (ftype (function (t t &key (:remember-return t)) t) switch-room))

(defun blocked-agents ()
  (when *app*
    (let ((st (app-store *app*)))
      (remove-if-not (lambda (a)
                       (or (agent-question st a)
                           (agent-attention a)
                           (string= (agent-state a) "blocked")))
                     (store-agents st)))))

(defun inbox () (when *app* (store-questions (app-store *app*))))
(defun hosts () (when *app* (store-hosts (app-store *app*))))
(defun agents () (when *app* (store-agents (app-store *app*))))

(defun set-theme (theme)
  (when (and *app* (member theme '(:amber :paper :slate)))
    (setf (app-theme *app*) theme
          (cell-grid-force-full (app-grid *app*)) t
          (app-dirty *app*) t))
  theme)

(defun goto-room (r)
  (when (and *app* (member r '(:desk :terminal :transcript :listener :notebook :field)))
    (switch-room *app* r))
  r)

(defun brightness (pct)
  (let ((res (set-hardware-brightness pct)))
    (when *app*
      (setf (app-hw *app*) (read-hw-snapshot)
            (app-dirty *app*) t))
    (or res :not-writable)))

(defun answer (option-index &optional question)
  (when *app*
    (let* ((st (app-store *app*))
           (q (or question (agent-question st (current-agent *app*)) (first (store-questions st)))))
      (if (and q (>= option-index 0) (< option-index (length (question-options q))))
          (progn
            (send-question-answer st q option-index)
            (setf (app-dirty *app*) t)
            (list :answered (question-prompt-id q) option-index))
          :no-matching-question))))

(defun attach (&optional agent)
  (when *app*
    (let ((a (or agent (current-agent *app*))))
      (when a
        (let ((pos (position a (store-agents (app-store *app*)))))
          (when pos (setf (app-selected-idx *app*) pos)))
        (switch-room *app* :terminal)
        a))))

(defun reconnect ()
  (when *app*
    (attempt-connect *app*)))

(defun format-table (items &optional (cols '(:id :host :space :state)))
  (let ((rows (loop for a in items
                    collect (loop for c in cols
                                  collect (case c
                                            (:id (format nil "#~D" (agent-session-id a)))
                                            (:host (agent-host a))
                                            (:space (if (> (length (agent-space-name a)) 0)
                                                        (agent-space-name a)
                                                        (agent-title a)))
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
  (let ((path (or (app-note-path app) (default-note-path))))
    (setf (app-note-path app) path)
    (when (probe-file path)
      (ignore-errors
        (with-open-file (in path :direction :input :external-format :utf-8)
          (let ((lines (loop for ln = (read-line in nil nil) while ln collect ln)))
            (when lines
              (setf (app-note-lines app) lines
                    (app-note-row app) (min (1- (length lines)) (app-note-row app))
                    (app-note-col app) 0
                    (app-note-dirty app) nil))))))))

(defun save-notebook (app)
  (let ((path (or (app-note-path app) (default-note-path))))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
      (dolist (ln (app-note-lines app))
        (write-line ln out)))
    (setf (app-note-dirty app) nil
          (app-last-echo app) (format nil "(save-notebook ~S)" (namestring path)))))

;;; ============================================================================
;;; Room Switching, Connection & Helpers
;;; ============================================================================

(defun attempt-connect (app)
  (let ((ws (store-ws (app-store app))))
    (unless ws (return-from attempt-connect :demo))
    (handler-case
        (progn
          (ws-connect ws :timeout-ms 4000)
          (setf (app-restart-cond app) nil
                (app-last-echo app) (format nil "(connected ~A:~D)" (ws-client-host ws) (ws-client-port ws))
                (app-dirty app) t)
          :connected)
      (side2-error (c)
        (setf (app-restart-cond app) c
              (app-last-echo app) (format nil "; ~A" c)
              (app-dirty app) t)
        :error))))

(defun switch-room (app target &key remember-return)
  (when (and remember-return (not (eq (app-room app) target)))
    (setf (app-prev-room app) (app-room app)))
  (when (eq target (app-prev-room app))
    (setf (app-prev-room app) nil))
  (setf (app-room app) target
        (app-jump-mode app) nil
        (app-f12-open app) nil
        (app-dirty app) t)
  (let* ((st (app-store app))
         (a (current-agent app))
         (g (app-grid app)))
    (case target
      (:terminal
       (when a
         (setf (app-pan-x app) 0)
         (send-terminal-attach st a (cell-grid-cols g) (max 10 (- (cell-grid-rows g) 3)))))
      (:transcript
       (when (and a (store-ws st) (ws-client-connected (store-ws st)))
         (if (agent-tx-path a)
             (send-transcript-tail st a)
             (send-transcript-find st a))))
      (:field
       (setf (app-hw app) (read-hw-snapshot))))))

(defun jump-next-blocked (app)
  (sync-globals app)
  (let ((bl (blocked-agents)))
    (if (null bl)
        (setf (app-last-echo app) "; all agents clear"
              (app-dirty app) t)
        (let* ((cur (current-agent app))
               (pos (position cur bl))
               (next (nth (if pos (mod (1+ pos) (length bl)) 0) bl))
               (all-idx (position next (store-agents (app-store app)))))
          (when all-idx (setf (app-selected-idx app) all-idx))
          (setf (app-last-echo app) (format nil "(focus-agent #~D)" (agent-session-id next)))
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
  '((:desk       "F1" "DESK")
    (:terminal   "F2" "TERM")
    (:transcript "F3" "TRANSCRIPT")
    (:listener   "F4" "LISTENER")
    (:notebook   "F5" "NOTEBOOK")
    (:field      "F6" "FIELD")))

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
         (amber (theme-color th :amber))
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
              (incf x (1+ w))))))
      ;; Right side: clock + battery + whisper pill (never overlaps tabs)
      (let* ((bat-str (if (hw-snapshot-bat-pct hw)
                          (format nil "BAT ~D%" (hw-snapshot-bat-pct hw))
                          (format nil "MEM ~DM" (hw-snapshot-mem-used-mb hw))))
             (sys-str (format nil "~A  ~A" bat-str (current-hhmm)))
             (sx (max 0 (- cols (length sys-str) 1))))
        (grid-put g 0 sx sys-str dim bar-bg)
        (let ((bl (blocked-agents)))
          (multiple-value-bind (wstr wcol)
              (cond
                ((and (app-prev-room app) (eq (app-room app) :desk))
                 (values (format nil "↩ ~A [Alt+;]" (symbol-name (app-prev-room app))) cyan))
                ((> (length bl) 0)
                 (let ((a (first bl)))
                   (values (format nil "▲ ~D BLOCKED: ~A@~A [Alt+A]"
                                   (length bl) (agent-harness a) (agent-host a))
                           amber)))
                (t (values "● CLEAR" green)))
            (let* ((avail (- sx x 3)))
              (when (> avail 8)
                (let* ((shown (if (> (length wstr) avail)
                                  (subseq wstr 0 avail)
                                  wstr))
                       (wx (- sx (length shown) 2)))
                  (grid-put g 0 wx shown wcol bar-bg +attr-bold+))))))))))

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
      ((app-restart-cond app)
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
       (grid-put g y 4 "PASSTHROUGH -> side2d   F1-F6 rooms   F8 sizing   F9 theme   F12 cockpit" dim bar-bg 0 (- cols 4)))
      (t
       (grid-fill g y 0 cols bar-bg fg)
       (grid-put g y 1 "λ>" cyan bar-bg +attr-bold+)
       (let* ((hints ": interactor  g jump  a blocked  j/k nav  F9 theme  q quit")
              (echo (app-last-echo app))
              (ex (- cols (length echo) 1)))
         (grid-put g y 4 hints dim bar-bg 0 (max 10 (- ex 5)))
         (when (> ex (+ 6 (length hints)))
           (grid-put g y ex echo dim bar-bg)))))))

;;; ============================================================================
;;; Room F1: Desk (Fleet & Attention Inbox + Question Answering)
;;; ============================================================================

(defparameter *jump-chars* "asdfhklmnpqwyz")

(defun agent-status-style (store a th)
  (cond
    ((or (agent-question store a) (agent-attention a) (string= (agent-state a) "blocked"))
     (values "▲" "ASK" (theme-color th :amber) +attr-bold+))
    ((string= (agent-state a) "working")
     (values "●" "RUN" (theme-color th :green) 0))
    ((string= (agent-state a) "exited")
     (values "✓" "EXIT" (theme-color th :dim) 0))
    (t
     (values "○" "IDLE" (theme-color th :dim) 0))))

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
         (ags (store-agents st))
         (sel (current-agent app))
         (split (max 34 (min 50 (floor (* cols 42) 100))))
         (hosts-h (min 6 (+ 2 (max 1 (length (store-hosts st))))))
         (hosts-y (- rows 1 hosts-h)))
    ;; Vertical divider
    (grid-vline g split 1 (1- rows) rule bg)
    ;; Left header
    (grid-put g 1 2 "ATTENTION & FLEET" dim bg +attr-bold+)
    (let ((cnt (format nil "~D hosts · ~D agents" (length (store-hosts st)) (length ags))))
      (grid-put g 1 (max 20 (- split (length cnt) 1)) cnt dim bg))
    (grid-hline g 2 1 (1- split) rule bg)

    ;; Agent list (scrolled to keep selected-idx visible)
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
                         (sp (if (> (length (agent-space-name a)) 0)
                                 (agent-space-name a)
                                 (if (> (length (agent-title a)) 0) (agent-title a)
                                     (format nil "term-~D" (agent-session-id a))))))
                    (multiple-value-bind (glyph badge scol sattr) (agent-status-style st a th)
                      (grid-fill g y 1 (1- split) rbg fg)
                      (grid-fill g (1+ y) 1 (1- split) rbg dim)
                      (let ((cx 2))
                        (when (and (app-jump-mode app) (< i (length *jump-chars*)))
                          (grid-put g y cx (format nil " ~C " (char *jump-chars* i)) tag-fg tag-bg +attr-bold+)
                          (incf cx 4))
                        (grid-put g y cx glyph scol rbg +attr-bold+)
                        (grid-put g y (+ cx 2) (agent-harness a) (if is-sel fg-s fg) rbg (if is-sel +attr-bold+ 0) 9)
                        (grid-put g y (+ cx 11) sp (if is-sel cyan fg-s) rbg +attr-bold+ (max 6 (- split cx 18)))
                        (grid-put g y (max 2 (- split (length badge) 2)) badge scol rbg sattr))
                      (grid-put g (1+ y) 4 (format nil "@~A  #~D  ~Dx~D"
                                                   (agent-host a) (agent-session-id a)
                                                   (agent-cols a) (agent-rows a))
                                dim rbg 0 (- split 5))))
                  (incf y 3))))

    ;; Hosts footer on left
    (grid-hline g hosts-y 1 (1- split) rule bg)
    (grid-put g (1+ hosts-y) 2 "HOSTS (side2.phone.v1)" dim bg +attr-bold+)
    (loop for h in (store-hosts st) for i from 0
          for hy = (+ hosts-y 2 i)
          while (< hy (1- rows)) do
            (let ((online (string-equal (host-status h) "online")))
              (grid-put g hy 2 "●" (if online green (theme-color th :red)) bg)
              (grid-put g hy 4 (host-id h) fg bg 0 (- split 16))
              (grid-put g hy (max 16 (- split 10)) (host-status h) dim bg 0 9)))

    ;; Right pane: Selected prompt or live preview
    (let* ((rx (+ split 2))
           (rw (- cols rx 1)))
      (if (null sel)
          (progn
            (grid-put g 1 rx "CADRLET DESK" cyan bg +attr-bold+)
            (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
            (grid-put g 4 rx "Connect to a side2ctl ws-serve daemon with:" dim bg)
            (grid-put g 6 rx "  cadrlet --url ws://HOST:8782/v1 --token-file ~/.config/side2/phone_token" fg-s bg 0 rw))
          (let* ((q (agent-question st sel))
                 (hdr (format nil "~A~A @ ~A :: ~A"
                              (if q "PENDING PROMPT · " "SELECTED · ")
                              (agent-harness sel) (agent-host sel)
                              (if (> (length (agent-space-name sel)) 0)
                                  (agent-space-name sel) (agent-title sel)))))
            (grid-put g 1 rx hdr (if q amber cyan) bg +attr-bold+ rw)
            (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
            (let ((ry 4))
              (when q
                (let ((qlines (wrap-text (question-text q) (- rw 4))))
                  (grid-fill-rect g ry rx (+ 2 (min 5 (length qlines))) rw bg2 fg-s)
                  (grid-put g ry (+ rx 2)
                            (format nil "side2_ask_user (prompt #~D · epoch ~D)"
                                    (question-prompt-id q) (question-prompt-epoch q))
                            amber bg2 +attr-bold+ (- rw 3))
                  (incf ry)
                  (loop for ln in qlines for li below 5 do
                    (grid-put g ry (+ rx 2) ln fg-s bg2 0 (- rw 3))
                    (incf ry))
                  (incf ry 2)
                  (loop for opt in (question-options q) for oi from 0
                        while (< ry (- rows 8)) do
                          (let ((obg (if (zerop oi) sel-bg bg)))
                            (grid-fill g ry rx rw obg fg)
                            (grid-put g ry (+ rx 1) (format nil "[~D]" (1+ oi))
                                      (if (zerop oi) cyan amber) obg +attr-bold+)
                            (grid-put g ry (+ rx 5) opt (if (zerop oi) fg-s fg) obg 0 (- rw 6)))
                          (incf ry 2))))
              (unless q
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
                              "[1-9] answer   [Enter] attach F2   [v] transcript F3   [i] inspect F4"
                              "[Enter] attach F2   [v] transcript F3   [i] inspect F4   [r] refresh")
                          dim bg 0 rw))))))))

;;; ============================================================================
;;; Room F2: Attached Live side2 Terminal (Ghostty runs -> cell-grid)
;;; ============================================================================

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
        (grid-put g 3 2 "No terminal selected. Press F1 Desk to choose an agent." dim bg)
        (let* ((follow (string= (store-sizing-policy st) "follow-active"))
               (left (format nil "~A @ ~A :: ~A"
                             (agent-harness a) (agent-host a)
                             (if (> (length (agent-space-name a)) 0) (agent-space-name a) (agent-title a))))
               (right (if follow
                          (format nil "PTY ~Dx~D · follow-active [F8]" cols view-rows)
                          (format nil "VIEW ~Dx~D of ~Dx~D · pan:~D · desktop-primary [F8]"
                                  cols view-rows (agent-cols a) (agent-rows a) (app-pan-x app)))))
          (grid-put g 1 1 left fg-s bg2 +attr-bold+ (max 10 (- cols (length right) 4)))
          (grid-put g 1 (max 1 (- cols (length right) 1)) right cyan bg2 +attr-bold+)
          ;; Paint runs from Ghostty terminal snapshot/diff
          (let ((srows (agent-screen-rows a))
                (pan (if follow 0 (app-pan-x app))))
            (if (null srows)
                (grid-put g 3 2 "Attaching to side2d terminal stream..." dim bg)
                (let ((scroll-y (max 0 (- (length srows) view-rows))))
                  (loop for vy below view-rows
                        for sy = (+ scroll-y vy)
                        for gy = (+ 2 vy)
                        when (< sy (length srows)) do
                          (let ((runs (aref srows sy))
                                (col-pos 0))
                            (dolist (run runs)
                              (let* ((txt (or (jget run "t") ""))
                                     (rfg (parse-side2-color (jget run "fg") fg))
                                     (rbg (parse-side2-color (jget run "bg") bg))
                                     (ra (or (jget run "a") 0))
                                     (ru (or (jget run "u") 0))
                                     (attr (logior (logand ra 31) (if (> ru 0) +attr-underline+ 0))))
                                (loop for ch across txt do
                                  (let ((dx (- col-pos pan)))
                                    (when (and (>= dx 0) (< dx cols))
                                      (grid-put g gy dx (string ch) rfg rbg attr 1)))
                                  (incf col-pos))))))))
            ;; Position cursor when visible and not obscured by F12 overlay
            (when (and (agent-cursor-vis a) (not (app-f12-open app)) (not (app-interactor-open app)))
              (let* ((scroll-y (if srows (max 0 (- (length srows) view-rows)) 0))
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
              (grid-put g oy 25 "[F1] Desk  [F3] Transcript  [F8] Toggle Sizing  [F9] Theme  [Esc] Resume"
                        amber (theme-color th :bar) 0 (- cols 27))))))))

;;; ============================================================================
;;; Room F3: Reflowed Transcript Reader (128-col clean reading)
;;; ============================================================================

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
         (a (current-agent app)))
    (grid-put g 1 2
              (if a
                  (format nil "TRANSCRIPT · ~A @ ~A :: ~A"
                          (agent-harness a) (agent-host a)
                          (if (> (length (agent-space-name a)) 0) (agent-space-name a) (agent-title a)))
                  "TRANSCRIPT READER")
              cyan bg +attr-bold+ (- cols 32))
    (grid-put g 1 (max 30 (- cols 30)) "j/k nav  Space fold  r tail" dim bg)
    (grid-hline g 2 0 cols rule bg)
    (if (null a)
        (grid-put g 4 2 "No agent selected." dim bg)
        (let* ((turns (agent-tx-turns a))
               (body-w (max 20 (- cols 12))))
          (if (null turns)
              (grid-put g 4 2 "No transcript turns loaded yet. Press [r] to request transcript.find/tail." dim bg)
              (let ((y 3)
                    (sel-i (max 0 (min (1- (length turns)) (app-tx-selected app)))))
                (setf (app-tx-selected app) sel-i)
                (loop for tr in (nthcdr (min (app-tx-scroll app) (max 0 (1- (length turns)))) turns)
                      for ti from (app-tx-scroll app)
                      while (< y (1- rows)) do
                        (let* ((is-sel (= ti sel-i))
                               (role (transcript-turn-role tr))
                               (rc (cond ((string= role "USER") green)
                                         ((string= role "ASST") cyan)
                                         (t dim)))
                               (rbg (if is-sel sel-bg bg)))
                          (if (string= role "TOOL")
                              (progn
                                (grid-fill g y 0 cols rbg dim)
                                (grid-put g y 2 "TOOL" dim rbg +attr-bold+)
                                (grid-put g y 8 "│" rule rbg)
                                (grid-put g y 10
                                          (format nil "[~A] ~A"
                                                  (if (transcript-turn-open tr) "-" "+")
                                                  (transcript-turn-summary tr))
                                          (if is-sel fg-s dim) rbg 0 body-w)
                                (incf y)
                                (when (and (transcript-turn-open tr) (< y (1- rows)))
                                  (dolist (dln (wrap-text (transcript-turn-detail tr) (- body-w 2)))
                                    (when (< y (1- rows))
                                      (grid-fill g y 10 (- cols 11) bg2 dim)
                                      (grid-put g y 11 dln dim bg2 0 (- body-w 2))
                                      (incf y)))))
                              (let ((wlines (wrap-text (transcript-turn-summary tr) body-w)))
                                (loop for ln in wlines for li from 0
                                      while (< y (1- rows)) do
                                        (when is-sel (grid-fill g y 0 cols rbg fg))
                                        (when (zerop li) (grid-put g y 2 role rc rbg +attr-bold+))
                                        (grid-put g y 8 "│" rule rbg)
                                        (grid-put g y 10 ln (if is-sel fg-s fg) rbg 0 body-w)
                                        (incf y))))
                          (incf y)))))))))

;;; ============================================================================
;;; Room F4: Live SBCL Listener + CLOS Object Inspector
;;; ============================================================================

(defun eval-lisp-string (app expr-str)
  (sync-globals app)
  (let ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) expr-str)))
    (when (zerop (length trimmed)) (return-from eval-lisp-string nil))
    (push (cons :in trimmed) (app-repl-log app))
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
    (when (> (length (app-repl-log app)) 60)
      (setf (app-repl-log app) (subseq (app-repl-log app) 0 60)))
    (setf (app-dirty app) t)))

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
    (grid-put g 1 2
              (format nil "CADRLET LISTENER · ~A ~A (~A)"
                      (lisp-implementation-type) (lisp-implementation-version) (machine-type))
              cyan bg +attr-bold+ (- main-w 4))
    (grid-hline g 2 0 main-w rule bg)
    ;; Expand log into display lines from bottom up
    (let ((disp nil))
      (dolist (entry (reverse (app-repl-log app)))
        (destructuring-bind (kind . txt) entry
          (let ((col (case kind (:in fg-s) (:err red) (t green)))
                (pfx (if (eq kind :in) "λ> " "   ")))
            (loop for ln in (wrap-text txt (- main-w 6)) for li from 0 do
              (push (list (if (and (eq kind :in) (zerop li)) "λ> " pfx) col ln (eq kind :in)) disp)))))
      (let* ((avail (max 1 (- rows 6)))
             (lines (reverse (subseq disp 0 (min avail (length disp)))))
             (y 3))
        (dolist (item lines)
          (destructuring-bind (pfx col ln is-in) item
            (grid-put g y 2 pfx (if is-in cyan dim) bg (if is-in +attr-bold+ 0))
            (grid-put g y 5 ln col bg 0 (- main-w 6))
            (incf y)))))
    ;; Input line
    (let ((iy (- rows 2)))
      (grid-hline g (1- iy) 0 main-w rule bg)
      (grid-put g iy 2 "λ>" cyan bg +attr-bold+)
      (grid-put g iy 5 (app-repl-input app) fg-s bg 0 (- main-w 6))
      (unless (app-interactor-open app)
        (setf (cell-grid-cursor-x g) (min (1- main-w) (+ 5 (length (app-repl-input app))))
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
               (slots
                 (if a
                     (list (cons "CLASS" "SIDE2-AGENT")
                           (cons "SESSION-ID" (format nil "#~D" (agent-session-id a)))
                           (cons "HARNESS" (agent-harness a))
                           (cons "HOST" (agent-host a))
                           (cons "SPACE" (agent-space-name a))
                           (cons "STATE" (string-upcase (agent-state a)))
                           (cons "PTY" (format nil "~Dx~D" (agent-cols a) (agent-rows a)))
                           (cons "SIZING" (store-sizing-policy (app-store app)))
                           (cons "TX-TURNS" (format nil "~D" (length (agent-tx-turns a))))
                           (cons "HEAP-MB" (format nil "~,1F MiB" (/ (sb-kernel:dynamic-usage) 1048576.0))))
                     (list (cons "CLASS" "CADRLET-APP")
                           (cons "THEME" (symbol-name (app-theme app)))
                           (cons "HEAP-MB" (format nil "~,1F MiB" (/ (sb-kernel:dynamic-usage) 1048576.0)))))))
          (loop for (k . v) in slots for i from 0
                for sy = (+ 4 (* i 2))
                while (< sy (1- rows)) do
                  (grid-put g sy (+ ix 2) k cyan bg2 +attr-bold+ 12)
                  (grid-put g sy (+ ix 15) v fg bg2 0 (- iw 16))))))))

;;; ============================================================================
;;; Room F5: Offline-First Notebook / Scratchpad
;;; ============================================================================

(defun render-notebook (app)
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (fg-s (theme-color th :fg-strong))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (cyan (theme-color th :cyan))
         (amber (theme-color th :amber)))
    (grid-put g 1 2
              (format nil "NOTEBOOK · ~A~A"
                      (namestring (or (app-note-path app) #P"~/notes/cadrlet.md"))
                      (if (app-note-dirty app) " [modified]" ""))
              (if (app-note-dirty app) amber cyan) bg +attr-bold+ (- cols 30))
    (grid-put g 1 (max 28 (- cols 28)) "Ctrl+S save  Alt+A blocked" dim bg)
    (grid-hline g 2 0 cols rule bg)
    (let* ((lines (app-note-lines app))
           (avail (- rows 4))
           (start (max 0 (- (app-note-row app) (max 0 (- avail 4))))))
      (loop for i below avail
            for li = (+ start i)
            while (< li (length lines)) do
              (grid-put g (+ 3 i) 3 (nth li lines) fg-s bg 0 (- cols 6)))
      (unless (app-interactor-open app)
        (setf (cell-grid-cursor-x g) (min (- cols 3) (+ 3 (app-note-col app)))
              (cell-grid-cursor-y g) (+ 3 (- (app-note-row app) start))
              (cell-grid-cursor-visible g) t)))))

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
    (grid-put g 1 2 "HARDWARE & SYSTEM" cyan bg +attr-bold+)
    (grid-hline g 2 1 (1- split) rule bg)
    (let ((y 4))
      (grid-put g y 2 (format nil "Load:      ~A   Temp: ~A"
                              (hw-snapshot-load-1m hw)
                              (if (hw-snapshot-cpu-temp-c hw)
                                  (format nil "~DC" (hw-snapshot-cpu-temp-c hw))
                                  "n/a"))
                fg bg 0 (- split 3))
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
        (when bp (grid-put g y 2 (ascii-bar bp 28) cyan bg))
        (incf y 2))
      (let ((bl (hw-snapshot-backlight-pct hw)))
        (grid-put g y 2 (format nil "Backlight: ~A   [-]/[+] adjust"
                                (if bl (format nil "~D%" bl) "n/a"))
                  fg bg 0 (- split 3))
        (incf y)
        (when bl (grid-put g y 2 (ascii-bar bl 28) amber bg))
        (incf y 2))
      (let* ((mu (hw-snapshot-mem-used-mb hw))
             (mt (max 1 (hw-snapshot-mem-total-mb hw)))
             (mp (round (* 100.0 (/ mu mt)))))
        (grid-put g y 2 (format nil "RAM:       ~D / ~D MiB (~D%)" mu mt mp) fg bg 0 (- split 3))
        (incf y)
        (grid-put g y 2 (ascii-bar mp 28) cyan bg)
        (incf y 2))
      (grid-put g y 2 (format nil "zram Swap: ~D / ~D MiB"
                              (hw-snapshot-swap-used-mb hw) (hw-snapshot-swap-total-mb hw))
                dim bg 0 (- split 3))
      (incf y 2)
      (grid-put g y 2 (format nil "SBCL Heap: ~,1F MiB live"
                              (/ (sb-kernel:dynamic-usage) 1048576.0))
                dim bg 0 (- split 3))
      (incf y 2)
      (grid-put g y 2 (format nil "Wi-Fi:     ~A  ~A"
                              (hw-snapshot-wifi-iface hw)
                              (if (hw-snapshot-wifi-dbm hw)
                                  (format nil "~D dBm" (hw-snapshot-wifi-dbm hw))
                                  (if (hw-snapshot-wifi-up hw) "UP" "n/a")))
                green bg 0 (- split 3)))

    ;; Right pane: USB-Serial Console
    (let* ((rx (+ split 2))
           (rw (- cols rx 1)))
      (grid-put g 1 rx
                (if (>= (app-serial-fd app) 0)
                    (format nil "USB-SERIAL · ~A (115200 8N1) [d] disc" (app-serial-dev app))
                    (format nil "USB-SERIAL · ~A [c] connect"
                            (or (find-serial-device) "no /dev/ttyUSB* detected")))
                amber bg +attr-bold+ rw)
      (grid-hline g 2 (1+ split) (- cols split 1) rule bg)
      (let* ((avail (- rows 6))
             (slines (last (app-serial-lines app) avail))
             (y 3))
        (dolist (ln slines)
          (grid-put g y rx ln fg bg 0 rw)
          (incf y)))
      (let ((iy (- rows 2)))
        (grid-hline g (1- iy) (1+ split) (- cols split 1) rule bg)
        (grid-put g iy rx "ser>" amber bg +attr-bold+)
        (grid-put g iy (+ rx 5) (app-serial-input app) fg-s bg 0 (- rw 6))))))

(defun render-app (app)
  (sync-globals app)
  (let* ((g (app-grid app))
         (th (app-theme app)))
    (grid-clear g (theme-color th :fg) (theme-color th :bg))
    (render-top-bar app)
    (case (app-room app)
      (:desk       (render-desk app))
      (:terminal   (render-terminal app))
      (:transcript (render-transcript app))
      (:listener   (render-listener app))
      (:notebook   (render-notebook app))
      (:field      (render-field app)))
    (render-bottom-bar app)
    (let ((ansi (grid-diff-ansi g)))
      (when (> (length ansi) 0)
        (fd-write-string 1 ansi)))
    (setf (app-dirty app) nil)))

;;; ============================================================================
;;; Input Handling & Main Event Loop
;;; ============================================================================

(defun cycle-theme (app)
  (let* ((order '(:amber :paper :slate))
         (next (nth (mod (1+ (or (position (app-theme app) order) 0)) (length order)) order)))
    (set-theme next)
    (setf (app-last-echo app) (format nil "(set-theme ~S)" next))))

(defun run-interactor-command (app cmd)
  (let* ((s (string-trim '(#\Space #\Tab) cmd))
         (lc (string-downcase s)))
    (cond
      ((zerop (length s)) nil)
      ((char= (char s 0) #\() (eval-lisp-string app s))
      ((member lc '("q" "quit" "exit") :test #'string=) (setf (app-running app) nil))
      ((string= lc "theme amber") (set-theme :amber) (setf (app-last-echo app) "(set-theme :amber)"))
      ((string= lc "theme paper") (set-theme :paper) (setf (app-last-echo app) "(set-theme :paper)"))
      ((string= lc "theme slate") (set-theme :slate) (setf (app-last-echo app) "(set-theme :slate)"))
      ((string= lc "reconnect") (attempt-connect app))
      ((string= lc "attach") (attach))
      ((string= lc "sizing") (toggle-sizing app))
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

(defun forward-key-to-side2 (app key)
  (let ((st (app-store app))
        (a (current-agent app)))
    (when a
      (cond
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
        ((eq key :home)      (send-terminal-key st a "Home"))
        ((eq key :end)       (send-terminal-key st a "End"))
        ((eq key :pgup)      (send-terminal-key st a "PageUp"))
        ((eq key :pgdn)      (send-terminal-key st a "PageDown"))
        ((and (consp key) (eq (first key) :ctrl))
         (send-terminal-key st a (string (second key)) "ctrl"))
        ((and (consp key) (eq (first key) :alt))
         (send-terminal-key st a (string (second key)) "alt"))))))

(defun handle-key (app key)
  ;; 1. Global hardware function keys & Interrupt-and-Return (work everywhere!)
  (cond
    ((eq key :f1) (switch-room app :desk) (return-from handle-key))
    ((eq key :f2) (switch-room app :terminal) (return-from handle-key))
    ((eq key :f3) (switch-room app :transcript) (return-from handle-key))
    ((eq key :f4) (switch-room app :listener) (return-from handle-key))
    ((eq key :f5) (switch-room app :notebook) (return-from handle-key))
    ((eq key :f6) (switch-room app :field) (return-from handle-key))
    ((eq key :f8) (toggle-sizing app) (return-from handle-key))
    ((eq key :f9) (cycle-theme app) (return-from handle-key))
    ((eq key :f12)
     (if (eq (app-room app) :terminal)
         (setf (app-f12-open app) (not (app-f12-open app)) (app-dirty app) t)
         (setf (app-interactor-open app) (not (app-interactor-open app)) (app-dirty app) t))
     (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (member (second key) '(#\a #\A)))
     (jump-next-blocked app) (return-from handle-key))
    ((and (consp key) (eq (first key) :alt) (char= (second key) #\;))
     (return-from-interrupt app) (return-from handle-key)))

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
  (when (and (app-restart-cond app) (not (eq (app-room app) :terminal)))
    (cond
      ((eql key #\r) (attempt-connect app) (return-from handle-key))
      ((eql key #\o) (setf (app-restart-cond app) nil) (switch-room app :notebook) (return-from handle-key))
      ((eql key #\i)
       (push (cons :err (format nil "~S" (app-restart-cond app))) (app-repl-log app))
       (setf (app-restart-cond app) nil)
       (switch-room app :listener)
       (return-from handle-key))))

  ;; 4. F2 Terminal passthrough mode
  (when (eq (app-room app) :terminal)
    (cond
      ((app-f12-open app)
       (when (eq key :esc) (setf (app-f12-open app) nil (app-dirty app) t)))
      ((equal key '(:shift :right))
       (setf (app-pan-x app) (min 80 (+ (app-pan-x app) 12)) (app-dirty app) t))
      ((equal key '(:shift :left))
       (setf (app-pan-x app) (max 0 (- (app-pan-x app) 12)) (app-dirty app) t))
      (t (forward-key-to-side2 app key)))
    (return-from handle-key))

    ;; Jump-label mode (relative to current scroll window)
  (when (app-jump-mode app)
    (setf (app-jump-mode app) nil (app-dirty app) t)
    (when (characterp key)
      (let* ((pos (position key *jump-chars*))
             (g (app-grid app))
             (hosts-h (min 6 (+ 2 (max 1 (length (store-hosts (app-store app)))))))
             (slots (max 1 (floor (1+ (- (1- (- (cell-grid-rows g) 1 hosts-h)) 3)) 3)))
             (start (max 0 (- (app-selected-idx app) (max 0 (1- slots)))))
             (target (when pos (+ start pos))))
        (when (and target (< target (length (store-agents (app-store app)))))
          (setf (app-selected-idx app) target
                (app-last-echo app) (format nil "(select-agent #~D)"
                                            (agent-session-id (nth target (store-agents (app-store app)))))))))
    (return-from handle-key))

  ;; 6. F4 Listener typing
  (when (eq (app-room app) :listener)
    (cond
      ((eq key :tab)
       (setf (app-inspector-open app) (not (app-inspector-open app)) (app-dirty app) t))
      ((eq key :enter)
       (let ((s (app-repl-input app)))
         (setf (app-repl-input app) "")
         (eval-lisp-string app s)))
      ((eq key :backspace)
       (let ((s (app-repl-input app)))
         (when (> (length s) 0)
           (setf (app-repl-input app) (subseq s 0 (1- (length s))) (app-dirty app) t))))
      ((equal key '(:ctrl #\c))
       (setf (app-repl-input app) "" (app-dirty app) t))
      ((equal key '(:ctrl #\d))
       (setf (app-running app) nil))
      ((characterp key)
       (setf (app-repl-input app)
             (concatenate 'string (app-repl-input app) (string key))
             (app-dirty app) t)))
    (return-from handle-key))

  ;; 7. F5 Notebook editing
  (when (eq (app-room app) :notebook)
    (let* ((lines (app-note-lines app))
           (r (app-note-row app))
           (c (app-note-col app))
           (cur (nth r lines)))
      (cond
        ((equal key '(:ctrl #\s)) (save-notebook app) (setf (app-dirty app) t))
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
        ((eq key :left)  (when (> c 0) (setf (app-note-col app) (1- c) (app-dirty app) t)))
        ((eq key :right) (when (< c (length cur)) (setf (app-note-col app) (1+ c) (app-dirty app) t)))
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
        ((characterp key)
         (setf (nth r lines) (concatenate 'string (subseq cur 0 c) (string key) (subseq cur c))
               (app-note-col app) (1+ c)
               (app-note-dirty app) t (app-dirty app) t))))
    (return-from handle-key))

  ;; 8. Cockpit Navigation Mode (F1 Desk, F3 Transcript, F6 Field)
  (cond
    ((eql key #\:) (setf (app-interactor-open app) t (app-dirty app) t))
    ((eql key #\g) (setf (app-jump-mode app) t (app-dirty app) t))
    ((eql key #\a) (jump-next-blocked app))
    ((eql key #\q) (setf (app-running app) nil))
    ((eq (app-room app) :desk)
     (let ((n (length (store-agents (app-store app)))))
       (cond
         ((or (eql key #\j) (eq key :down))
          (when (> n 0) (setf (app-selected-idx app) (mod (1+ (app-selected-idx app)) n) (app-dirty app) t)))
         ((or (eql key #\k) (eq key :up))
          (when (> n 0) (setf (app-selected-idx app) (mod (+ (app-selected-idx app) n -1) n) (app-dirty app) t)))
         ((eq key :enter) (switch-room app :terminal))
         ((eql key #\v)   (switch-room app :transcript))
         ((eql key #\i)   (setf (app-inspector-open app) t) (switch-room app :listener))
         ((eql key #\r)   (send-side2-req (app-store app) "inbox.list" nil))
         ((and (characterp key) (char<= #\1 key #\9))
          (answer (- (char-code key) (char-code #\1)))))))
    ((eq (app-room app) :transcript)
     (let* ((a (current-agent app))
            (turns (when a (agent-tx-turns a)))
            (n (length turns)))
       (cond
         ((or (eql key #\j) (eq key :down))
          (when (> n 0)
            (setf (app-tx-selected app) (min (1- n) (1+ (app-tx-selected app))) (app-dirty app) t)))
         ((or (eql key #\k) (eq key :up))
          (when (> n 0)
            (setf (app-tx-selected app) (max 0 (1- (app-tx-selected app))) (app-dirty app) t)))
         ((or (eql key #\Space) (eq key :enter))
          (when (and turns (< (app-tx-selected app) n))
            (let ((tr (nth (app-tx-selected app) turns)))
              (when (string= (transcript-turn-role tr) "TOOL")
                (setf (transcript-turn-open tr) (not (transcript-turn-open tr))
                      (app-dirty app) t)))))
         ((eql key #\r)
          (when a
            (if (agent-tx-path a)
                (send-transcript-tail (app-store app) a)
                (send-transcript-find (app-store app) a)))))))
    ((eq (app-room app) :field)
     (cond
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
                (append (app-serial-lines app) (list "--- Disconnected ---")))))))))

(defun run-event-loop (app)
  (ensure-tty-shim)
  (%cadrlet-signals-init)
  (let ((sig-fd (%cadrlet-signal-fd))
        (raw-ok (zerop (%cadrlet-tty-enter-raw 0))))
    (unwind-protect
         (progn
           ;; Enter alternate screen buffer
           (fd-write-string 1 (format nil "~C[?1049h~C[2J" #\Escape #\Escape))
           (load-notebook app)
           (setf (app-hw app) (read-hw-snapshot)
                 (app-last-hw-ms app) (monotonic-ms)
                 (app-last-ping-ms app) (monotonic-ms))
           (when (store-ws (app-store app))
             (attempt-connect app))
           (loop while (app-running app) do
             (when (app-dirty app)
               (render-app app))
             (let* ((ws (store-ws (app-store app)))
                    (ws-fd (if (and ws (ws-client-connected ws)) (ws-client-fd ws) -1))
                    (ser-fd (app-serial-fd app))
                    (revs (poll-fds (list 0 sig-fd ws-fd ser-fd) 250)))
               ;; 0: stdin
               (when (logtest (aref revs 0) +poll-in+)
                 (multiple-value-bind (bytes st) (fd-read-octets 0 256)
                   (when (eq st :ok)
                     (dolist (k (decode-key-bytes bytes))
                       (handle-key app k)))))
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
               ;; 2: side2 WebSocket
               (when (and (>= ws-fd 0)
                          (logtest (aref revs 2) (logior +poll-in+ +poll-hup+ +poll-err+)))
                 (handler-case
                     (dolist (raw (ws-poll-messages ws))
                       (let ((msg (ignore-errors (json-parse raw))))
                         (when (hash-table-p msg)
                           (handle-side2-message (app-store app) msg)
                           (setf (app-dirty app) t))))
                   (side2-error (c)
                     (setf (app-restart-cond app) c
                           (app-dirty app) t))))
               ;; 3: USB-Serial
               (when (and (>= ser-fd 0) (logtest (aref revs 3) +poll-in+))
                 (multiple-value-bind (bytes st) (fd-read-octets ser-fd 1024)
                   (when (eq st :ok)
                     (let ((s (sb-ext:octets-to-string bytes :external-format :latin-1)))
                       (setf (app-serial-lines app)
                             (last (append (app-serial-lines app) (list s)) 120)
                             (app-dirty app) t)))))
               ;; Periodic hardware + clock refresh (every 5s) & WS ping (every 25s)
               (let ((now (monotonic-ms)))
                 (when (> (- now (app-last-hw-ms app)) 5000)
                   (setf (app-hw app) (read-hw-snapshot)
                         (app-last-hw-ms app) now
                         (app-dirty app) t))
                 (when (and (>= ws-fd 0) (> (- now (app-last-ping-ms app)) 25000))
                   (ws-send-ping ws)
                   (setf (app-last-ping-ms app) now))))))
      ;; Always restore terminal cleanly
      (when (>= (app-serial-fd app) 0) (%cadrlet-close-fd (app-serial-fd app)))
      (when (store-ws (app-store app)) (ws-close (store-ws (app-store app))))
      (fd-write-string 1 (format nil "~C[0m~C[?25h~C[?1049l" #\Escape #\Escape #\Escape))
      (when raw-ok (%cadrlet-tty-leave-raw 0)))))
