(in-package #:cadrlet)

;;; ============================================================================
;;; CLOS Domain Objects for side2.phone.v1
;;; ============================================================================

(defclass side2-host ()
  ((id        :initarg :id        :initform "" :accessor host-id)
   (url       :initarg :url       :initform "" :accessor host-url)
   (daemon-id :initarg :daemon-id :initform 0  :accessor host-daemon-id)
   (status    :initarg :status    :initform "online" :accessor host-status)))

(defclass side2-space ()
  ((host     :initarg :host     :initform "" :accessor space-host)
   (space-id :initarg :space-id :initform 0  :accessor space-id)
   (name     :initarg :name     :initform "" :accessor space-name)
   (cwd      :initarg :cwd      :initform "" :accessor space-cwd)))

(defclass side2-question ()
  ((host         :initarg :host         :initform ""  :accessor question-host)
   (prompt-id    :initarg :prompt-id    :initform 0   :accessor question-prompt-id)
   (prompt-epoch :initarg :prompt-epoch :initform 0   :accessor question-prompt-epoch)
   (session-id   :initarg :session-id   :initform 0   :accessor question-session-id)
   (text         :initarg :text         :initform ""  :accessor question-text)
   (options      :initarg :options      :initform nil :accessor question-options)))

(defclass side2-agent ()
  ((host         :initarg :host         :initform "" :accessor agent-host)
   (session-id   :initarg :session-id   :initform 0  :accessor agent-session-id)
   (space-id     :initarg :space-id     :initform nil :accessor agent-space-id)
   (space-name   :initarg :space-name   :initform "" :accessor agent-space-name)
   (tab-id       :initarg :tab-id       :initform nil :accessor agent-tab-id)
   (title        :initarg :title        :initform "" :accessor agent-title)
   (pane-name    :initarg :pane-name    :initform "" :accessor agent-pane-name)
   (tab-title    :initarg :tab-title    :initform "" :accessor agent-tab-title)
   (harness      :initarg :harness      :initform "shell" :accessor agent-harness)
   (state        :initarg :state        :initform "idle" :accessor agent-state)
   (detail       :initarg :detail       :initform "" :accessor agent-detail)
   (alive        :initarg :alive        :initform t  :accessor agent-alive)
   (exit-status  :initarg :exit-status  :initform -1 :accessor agent-exit-status)
   (attention    :initarg :attention    :initform nil :accessor agent-attention)
   (unread       :initarg :unread       :initform nil :accessor agent-unread)
   (cols         :initarg :cols         :initform 80 :accessor agent-cols)
   (rows         :initarg :rows         :initform 24 :accessor agent-rows)
   (generation   :initarg :generation   :initform 0  :accessor agent-generation)
   (last-active-ms :initarg :last-active-ms :initform 0 :accessor agent-last-active-ms)
   ;; Live Ghostty terminal snapshot rows (vector of run-lists)
   (cursor-x     :initarg :cursor-x     :initform 0  :accessor agent-cursor-x)
   (cursor-y     :initarg :cursor-y     :initform 0  :accessor agent-cursor-y)
   (cursor-vis   :initarg :cursor-vis   :initform t  :accessor agent-cursor-vis)
   (active-screen :initarg :active-screen :initform 0 :accessor agent-active-screen)
   (screen-rows  :initarg :screen-rows  :initform nil :accessor agent-screen-rows)
   ;; Primary-screen terminal scrollback cache (backed by side2.phone.v1 terminal.scrollback)
   (sb-total     :initarg :sb-total     :initform 0   :accessor agent-sb-total)
   (sb-start     :initarg :sb-start     :initform 0   :accessor agent-sb-start)
   (sb-rows      :initarg :sb-rows      :initform nil :accessor agent-sb-rows)
   (sb-offset    :initarg :sb-offset    :initform 0   :accessor agent-sb-offset)
   (sb-pending   :initarg :sb-pending   :initform nil :accessor agent-sb-pending)
   ;; Transcript tail state
   (tx-path      :initarg :tx-path      :initform nil :accessor agent-tx-path)
   (tx-offset    :initarg :tx-offset    :initform 0   :accessor agent-tx-offset)
   (tx-turns     :initarg :tx-turns     :initform nil :accessor agent-tx-turns)))

(defun agent-display-name (a)
  "Short display label for AGENT: custom pane-name if set, else space-name, else title, else term-#id."
  (cond
    ((> (length (agent-pane-name a)) 0) (agent-pane-name a))
    ((> (length (agent-space-name a)) 0) (agent-space-name a))
    ((> (length (agent-title a)) 0) (agent-title a))
    (t (format nil "term-~D" (agent-session-id a)))))

(defun agent-header-label (a)
  "Header label for AGENT: shows 'space / pane-name' when both exist and differ."
  (let ((sp (agent-space-name a))
        (pn (agent-pane-name a)))
    (cond
      ((and (> (length pn) 0) (> (length sp) 0) (not (string= pn sp)))
       (format nil "~A / ~A" sp pn))
      ((> (length pn) 0) pn)
      ((> (length sp) 0) sp)
      (t (agent-title a)))))

(defmethod print-object ((a side2-agent) stream)
  (print-unreadable-object (a stream :type t)
    (format stream "#~D ~A@~A :~A :~A"
            (agent-session-id a) (agent-harness a) (agent-host a)
            (agent-display-name a)
            (string-upcase (agent-state a)))))

(defstruct transcript-turn
  (role "ASST" :type string)
  (summary "" :type string)
  (detail "" :type string)
  (open nil))

;;; ============================================================================
;;; Connection & Fleet State Manager
;;; ============================================================================

(defclass side2-store ()
  ((ws          :initarg :ws          :initform nil :accessor store-ws)
   (server-host :initarg :server-host :initform "local" :accessor store-server-host)
   (is-fleet    :initarg :is-fleet    :initform nil :accessor store-is-fleet)
   (hosts       :initarg :hosts       :initform nil :accessor store-hosts)
   (spaces      :initarg :spaces      :initform (make-hash-table :test #'equal) :accessor store-spaces)
   (agents      :initarg :agents      :initform nil :accessor store-agents)
   (questions   :initarg :questions   :initform nil :accessor store-questions)
   (next-req-id :initarg :next-req-id :initform 1   :accessor store-next-req-id)
   (pending-reqs :initarg :pending-reqs :initform (make-hash-table :test #'eql) :accessor store-pending-reqs)
   (attached-key :initarg :attached-key :initform nil :accessor store-attached-key)
   (sizing-policy :initarg :sizing-policy :initform "desktop-primary" :accessor store-sizing-policy)
   (last-note   :initarg :last-note   :initform "" :accessor store-last-note)))

(defun agent-key (agent)
  (cons (agent-host agent) (agent-session-id agent)))

(defun find-agent (store host session-id)
  (find-if (lambda (a)
             (and (= (agent-session-id a) session-id)
                  (or (null host) (string= host "")
                      (string= (agent-host a) host))))
           (store-agents store)))

(defun agent-question (store agent)
  (when agent
    (find-if (lambda (q)
               (and (= (question-session-id q) (agent-session-id agent))
                    (or (string= (question-host q) "")
                        (string= (question-host q) (agent-host agent)))))
             (store-questions store))))

(defun space-name-for (store host space-id)
  (when space-id
    (let ((sp (gethash (cons host space-id) (store-spaces store))))
      (if sp (space-name sp) ""))))

(defun truthy-json (v)
  (and v (not (eq v :false))))

(defun agent-done-unread-p (store a)
  "True when A finished working and has unread output (and is not currently working/blocked)."
  (and a
       (agent-unread a)
       (not (agent-question store a))
       (not (string= (agent-state a) "working"))
       (not (string= (agent-state a) "blocked"))))

(defun safe-now-ms ()
  "Pure-Lisp monotonic milliseconds (no C shim required)."
  (round (* 1000 (get-internal-real-time)) internal-time-units-per-second))

(defun touch-agent-activity! (a &optional (now (safe-now-ms)))
  "Stamp AGENT with current monotonic activity time for the Desk Recently Active filter."
  (when a
    (setf (agent-last-active-ms a) now)))

(defun agent-recent-active-p (store a &optional (now (safe-now-ms)) (window-secs 1200))
  "True when A is currently active/urgent OR had activity within WINDOW-SECS."
  (and a
       (or (agent-question store a)
           (string= (agent-state a) "blocked")
           (string= (agent-state a) "working")
           (agent-attention a)
           (agent-done-unread-p store a)
           (and (> (agent-last-active-ms a) 0)
                (<= (- now (agent-last-active-ms a)) (* 1000 window-secs))))))

(defun parse-agent-from-summary (store obj default-host)
  (let* ((host (or (jget obj "host") default-host))
         (sid (jget obj "session_id" 0))
         (existing (find-agent store host sid))
         (prev-state (when existing (agent-state existing)))
         (prev-gen (if existing (agent-generation existing) 0))
         (prev-att (when existing (agent-attention existing)))
         (prev-unr (when existing (agent-unread existing)))
         (a (or existing
                (make-instance 'side2-agent :host host :session-id sid)))
         (ag (jget obj "agent"))
         (sp-id (jget obj "space_id"))
         (saw-unread nil))
    (when sp-id
      (setf (agent-space-id a) sp-id)
      (let ((sn (space-name-for store host sp-id)))
        (when (> (length sn) 0) (setf (agent-space-name a) sn))))
    (when (jget obj "tab_id") (setf (agent-tab-id a) (jget obj "tab_id")))
    (multiple-value-bind (pn has-pn) (gethash "pane_name" obj)
      (multiple-value-bind (tt has-tt) (gethash "tab_title" obj)
        (multiple-value-bind (ti has-ti) (gethash "title" obj)
          (when has-tt
            (setf (agent-tab-title a) (if (stringp tt) tt "")))
          (cond
            (has-pn
             (setf (agent-pane-name a) (if (stringp pn) pn "")))
            ((and has-tt (not has-pn))
             (setf (agent-pane-name a) "")))
          (when (or has-pn has-tt has-ti)
            (setf (agent-title a)
                  (cond
                    ((> (length (agent-pane-name a)) 0) (agent-pane-name a))
                    ((> (length (agent-tab-title a)) 0) (agent-tab-title a))
                    ((and has-ti (stringp ti) (> (length ti) 0)) ti)
                    (t "")))))))
    (when (jget obj "cols")   (setf (agent-cols a) (jget obj "cols")))
    (when (jget obj "rows")   (setf (agent-rows a) (jget obj "rows")))
    (when (jget obj "generation") (setf (agent-generation a) (jget obj "generation")))
    (multiple-value-bind (v found) (gethash "alive" obj)
      (when found (setf (agent-alive a) (truthy-json v))))
    (when (jget obj "exit_status") (setf (agent-exit-status a) (jget obj "exit_status")))
    (multiple-value-bind (v found) (gethash "attention" obj)
      (when found (setf (agent-attention a) (truthy-json v))))
    (multiple-value-bind (v found) (gethash "unread" obj)
      (when found
        (setf (agent-unread a) (truthy-json v)
              saw-unread t)))
    (let ((h (or (and (hash-table-p ag) (jget ag "harness"))
                 (jget obj "harness"))))
      (when (and (stringp h) (> (length h) 0))
        (setf (agent-harness a) h)))
    (when (hash-table-p ag)
      (when (jget ag "state")  (setf (agent-state a) (jget ag "state")))
      (when (jget ag "detail") (setf (agent-detail a) (jget ag "detail"))))
    (unless (agent-alive a)
      (setf (agent-state a) "exited"))
    ;; Mirror side2d done-unread semantics locally too when state transitions working -> done
    (cond
      ((string= (agent-state a) "working")
       (setf (agent-unread a) nil))
      ((and (not saw-unread)
            (stringp prev-state)
            (string= prev-state "working")
            (member (agent-state a) '("idle" "unknown" "exited") :test #'string=))
       (setf (agent-unread a) t)))
    ;; Stamp activity recency on active/urgent states or live updates after initial welcome
    (when (or (string= (agent-state a) "working")
              (string= (agent-state a) "blocked")
              (agent-attention a)
              (agent-unread a)
              (and existing
                   (or (> (agent-generation a) prev-gen)
                       (not (string= (agent-state a) (or prev-state "")))
                       (not (eq (agent-attention a) prev-att))
                       (not (eq (agent-unread a) prev-unr)))))
      (touch-agent-activity! a))
    (unless existing
      (setf (store-agents store) (append (store-agents store) (list a))))
    a))

(defun parse-question (obj default-host)
  (let* ((opts-vec (jget obj "options"))
         (opts (if (vectorp opts-vec)
                   (coerce opts-vec 'list)
                   nil)))
    (make-instance 'side2-question
                   :host (or (jget obj "host") default-host)
                   :prompt-id (jget obj "prompt_id" 0)
                   :prompt-epoch (jget obj "prompt_epoch" 0)
                   :session-id (jget obj "session_id" 0)
                   :text (or (jget obj "question") "")
                   :options opts)))

(defun agent-sort-rank (store a)
  (cond
    ((agent-question store a) 0)
    ((or (agent-attention a) (string= (agent-state a) "blocked")) 1)
    ((agent-done-unread-p store a) 2)
    ((string= (agent-state a) "working") 3)
    ((string= (agent-state a) "idle") 4)
    (t 5)))

(defun sort-agents! (store)
  (setf (store-agents store)
        (stable-sort (copy-list (store-agents store))
                     (lambda (a b)
                       (< (agent-sort-rank store a)
                          (agent-sort-rank store b))))))

(defun apply-terminal-frame! (store msg is-snapshot)
  (let* ((host (or (jget msg "host") (store-server-host store)))
         (sid (jget msg "session_id" 0))
         (a (find-agent store host sid)))
    (when a
      (let ((cols (or (jget msg "cols") (agent-cols a)))
            (rows (or (jget msg "rows") (agent-rows a)))
            (cur (jget msg "cursor"))
            (lines (jget msg "lines")))
        (when (or is-snapshot
                  (null (agent-screen-rows a))
                  (/= cols (agent-cols a))
                  (/= rows (agent-rows a)))
          (setf (agent-cols a) cols
                (agent-rows a) rows
                (agent-screen-rows a) (make-array (max 1 rows) :initial-element nil)))
        (when (jget msg "generation")
          (setf (agent-generation a) (jget msg "generation")))
        (unless is-snapshot
          (touch-agent-activity! a))
        (when (integerp (jget msg "active_screen"))
          (setf (agent-active-screen a) (jget msg "active_screen")))
        ;; When sitting at live tail, invalidate cached scrollback so next scroll fetches fresh history
        (when (and (= (agent-sb-offset a) 0) (not (agent-sb-pending a)))
          (setf (agent-sb-rows a) nil))
        (when (hash-table-p cur)
          (setf (agent-cursor-x a) (or (jget cur "x") 0)
                (agent-cursor-y a) (or (jget cur "y") 0)
                (agent-cursor-vis a) (truthy-json (jget cur "visible" :true))))
        (when (vectorp lines)
          (let ((grid-rows (agent-screen-rows a))
                (n (length (agent-screen-rows a))))
            (loop for line across lines do
              (let ((y (jget line "y" -1))
                    (runs (jget line "runs"))
                    (txt (jget line "text")))
                (when (and (>= y 0) (< y n))
                  (setf (aref grid-rows y)
                        (if (and (vectorp runs) (> (length runs) 0))
                            (coerce runs 'list)
                            (when (and (stringp txt) (> (length txt) 0))
                              (list (jhash "t" txt))))))))))))))

(declaim (ftype (function (t t) t) send-transcript-tail send-terminal-detach)
         (ftype (function (t t t &optional t) t) send-side2-req)
         (ftype (function (t t t &optional t t) t) send-terminal-scrollback))

(defun strip-xml-tag (s tag)
  (let* ((open-t (format nil "<~A>" tag))
         (close-t (format nil "</~A>" tag))
         (p1 (search open-t s))
         (p2 (search close-t s)))
    (if (and p1 p2 (> p2 p1))
        (string-trim '(#\Space #\Tab #\Newline #\Return)
                     (subseq s (+ p1 (length open-t)) p2))
        s)))

(defun extract-text-parts (content)
  "Extract readable text from Claude/Codex content (string or vector of blocks)."
  (cond
    ((stringp content) content)
    ((vectorp content)
     (with-output-to-string (out)
       (loop for part across content do
         (when (hash-table-p part)
           (let ((pt (or (jget part "type") ""))
                 (tx (jget part "text")))
             (when (and (stringp tx) (> (length tx) 0)
                        (member pt '("text" "input_text" "output_text" "") :test #'string=))
               (write-string tx out)
               (terpri out)))))))
    (t "")))

(defun parse-jsonl-chunk (agent chunk-str)
  "Parse Claude Code, Codex, and Antigravity (agy) JSONL transcript lines into TRANSCRIPT-TURN objects."
  (let ((turns nil))
    (with-input-from-string (in chunk-str)
      (loop for line = (read-line in nil nil)
            while line do
              (let ((trimmed (string-trim '(#\Space #\Tab #\Return) line)))
                (when (> (length trimmed) 1)
                  (let ((obj (ignore-errors (json-parse trimmed))))
                    (when (hash-table-p obj)
                      (let ((top-type (or (jget obj "type") "")))
                        (cond
                          ;; --- Antigravity (agy) ---
                          ((string= top-type "USER_INPUT")
                           (let ((tx (strip-xml-tag (or (jget obj "content") "") "USER_REQUEST")))
                             (when (> (length tx) 0)
                               (push (make-transcript-turn :role "USER" :summary tx :detail tx) turns))))
                          ((string= top-type "PLANNER_RESPONSE")
                           (let ((tx (or (jget obj "content") ""))
                                 (tcs (jget obj "tool_calls")))
                             (when (and (stringp tx) (> (length (string-trim '(#\Space #\Newline) tx)) 0))
                               (push (make-transcript-turn :role "ASST" :summary tx :detail tx) turns))
                             (when (and (vectorp tcs) (> (length tcs) 0))
                               (let* ((names (loop for tc across tcs
                                                   when (hash-table-p tc)
                                                     collect (or (jget tc "name") "tool")))
                                      (summary (format nil "~{~A~^, ~}" names))
                                      (detail (json-stringify tcs)))
                                 (push (make-transcript-turn
                                        :role "TOOL"
                                        :summary summary
                                        :detail (subseq detail 0 (min 2000 (length detail)))
                                        :open nil)
                                       turns)))))
                          ((member top-type '("SYSTEM_MESSAGE" "GENERIC" "session_meta" "world_state"
                                              "turn_context" "event_msg" "token_usage_record"
                                              "file-history-snapshot" "api-request" "api-request-blob")
                                   :test #'string=)
                           nil)

                          ;; --- Codex ---
                          ((string= top-type "response_item")
                           (let ((pl (jget obj "payload")))
                             (when (hash-table-p pl)
                               (let ((pt (or (jget pl "type") ""))
                                     (role (or (jget pl "role") "")))
                                 (cond
                                   ((and (string= pt "message")
                                         (not (string= role "developer")))
                                    (let ((tx (string-trim '(#\Space #\Tab #\Newline #\Return)
                                                           (extract-text-parts (jget pl "content")))))
                                      (when (and (> (length tx) 0)
                                                 (not (search "<environment_context>" tx))
                                                 (not (search "# AGENTS" tx)))
                                        (push (make-transcript-turn
                                               :role (if (string= role "user") "USER" "ASST")
                                               :summary tx :detail tx)
                                              turns))))
                                   ((or (string= pt "function_call") (string= pt "custom_tool_call"))
                                    (let* ((nm (or (jget pl "name") pt))
                                           (dt (or (jget pl "arguments") (jget pl "input") "")))
                                      (push (make-transcript-turn
                                             :role "TOOL"
                                             :summary (format nil "~A (~D chars)" nm (length (princ-to-string dt)))
                                             :detail (let ((s (princ-to-string dt)))
                                                       (subseq s 0 (min 2000 (length s))))
                                             :open nil)
                                            turns))))))))

                          ;; --- Claude Code (and generic fallback) ---
                          ((and (not (truthy-json (jget obj "isSidechain")))
                                (not (truthy-json (jget obj "isMeta"))))
                           (let* ((msg (jget obj "message"))
                                  (role-raw (or (and (hash-table-p msg) (jget msg "role"))
                                                (jget obj "role")
                                                top-type))
                                  (content (or (and (hash-table-p msg) (jget msg "content"))
                                               (jget obj "content")
                                               (jget obj "text"))))
                             (cond
                               ((stringp content)
                                (let ((tx (string-trim '(#\Space #\Tab #\Newline #\Return) content)))
                                  (when (> (length tx) 0)
                                    (push (make-transcript-turn
                                           :role (if (search "user" role-raw :test #'char-equal) "USER" "ASST")
                                           :summary tx :detail tx)
                                          turns))))
                               ((vectorp content)
                                (loop for part across content do
                                  (when (hash-table-p part)
                                    (let ((pt (or (jget part "type") "")))
                                      (cond
                                        ((string= pt "text")
                                         (let ((tx (string-trim '(#\Space #\Newline) (or (jget part "text") ""))))
                                           (when (> (length tx) 0)
                                             (push (make-transcript-turn
                                                    :role (if (search "user" role-raw :test #'char-equal) "USER" "ASST")
                                                    :summary tx :detail tx)
                                                   turns))))
                                        ((string= pt "tool_use")
                                         (let* ((nm (or (jget part "name") "tool"))
                                                (dt (json-stringify (or (jget part "input") ""))))
                                           (push (make-transcript-turn
                                                  :role "TOOL"
                                                  :summary (format nil "~A (~D chars)" nm (length dt))
                                                  :detail (subseq dt 0 (min 2000 (length dt)))
                                                  :open nil)
                                                 turns)))))))))))))))))))
    (when turns
      (setf (agent-tx-turns agent)
            (let ((all (append (agent-tx-turns agent) (nreverse turns))))
              (if (> (length all) 160)
                  (subseq all (- (length all) 160))
                  all))))))

(defun apply-workspace-tabs! (store tabs-vec default-host)
  "Sync tab_id, space_id, tab-title, pane-name, and effective title from workspace tabs[].panes[]."
  (when (vectorp tabs-vec)
    (loop for tab across tabs-vec
          when (hash-table-p tab) do
            (let* ((tab-host (or (jget tab "host") default-host))
                   (tab-id (jget tab "tab_id"))
                   (space-id (jget tab "space_id"))
                   (panes (jget tab "panes")))
              (multiple-value-bind (tt-raw has-tt) (gethash "title" tab)
                (let ((tab-title (cond
                                   ((and has-tt (stringp tt-raw)) tt-raw)
                                   (has-tt "")
                                   (t nil))))
                  (when (vectorp panes)
                    (loop for pane across panes
                          when (hash-table-p pane) do
                            (let* ((kind (jget pane "kind"))
                                   (sid (jget pane "session_id"))
                                   (phost (or (jget pane "host") tab-host)))
                              (when (and (integerp sid)
                                         (or (null kind) (string= kind "terminal")))
                                (let ((a (find-agent store phost sid)))
                                  (when a
                                    (when tab-id (setf (agent-tab-id a) tab-id))
                                    (when space-id
                                      (setf (agent-space-id a) space-id)
                                      (let ((sn (space-name-for store (agent-host a) space-id)))
                                        (when (> (length sn) 0)
                                          (setf (agent-space-name a) sn))))
                                    (let* ((pn-raw (jget pane "pane_name"))
                                           (pn (if (stringp pn-raw) pn-raw ""))
                                           (h (jget pane "harness")))
                                      (when (and (stringp h) (> (length h) 0))
                                        (setf (agent-harness a) h))
                                      (when tab-title
                                        (setf (agent-tab-title a) tab-title))
                                      (setf (agent-pane-name a) pn
                                            (agent-title a) (if (> (length pn) 0)
                                                                pn
                                                                (agent-tab-title a))))))))))))))))

(defun handle-side2-message (store msg)
  "Process one decoded JSON hash-table message from side2ctl ws-serve."
  (let ((mtype (jget msg "type" "")))
    (cond
      ((string= mtype "welcome")
       (let* ((host (or (jget msg "host") "side2"))
              (hosts-vec (jget msg "hosts"))
              (spaces-vec (jget msg "spaces"))
              (terms-vec (jget msg "terminals"))
              (qs-vec (jget msg "questions")))
         (setf (store-server-host store) host
               (store-is-fleet store) (and (vectorp hosts-vec) (> (length hosts-vec) 0))
               (store-agents store) nil
               (store-questions store) nil)
         (clrhash (store-spaces store))
         (if (store-is-fleet store)
             (setf (store-hosts store)
                   (loop for h across hosts-vec
                         collect (make-instance 'side2-host
                                                :id (or (jget h "host") "unknown")
                                                :daemon-id (or (jget h "daemon_id") 0)
                                                :status (or (jget h "status") "online"))))
             (setf (store-hosts store)
                   (list (make-instance 'side2-host
                                        :id host
                                        :url (if (store-ws store)
                                                 (format nil "ws://~A:~D~A"
                                                         (ws-client-host (store-ws store))
                                                         (ws-client-port (store-ws store))
                                                         (ws-client-path (store-ws store)))
                                                 "demo")
                                        :daemon-id (or (jget msg "daemon_id") 0)
                                        :status "online"))))
         (when (vectorp spaces-vec)
           (loop for sp across spaces-vec do
             (let* ((sh (or (jget sp "host") host))
                    (sid (jget sp "space_id" 0)))
               (setf (gethash (cons sh sid) (store-spaces store))
                     (make-instance 'side2-space
                                    :host sh :space-id sid
                                    :name (or (jget sp "name") "")
                                    :cwd (or (jget sp "cwd") ""))))))
         (when (vectorp terms-vec)
           (loop for tm across terms-vec do
             (parse-agent-from-summary store tm host)))
         (apply-workspace-tabs! store (jget msg "tabs") host)
         (when (vectorp qs-vec)
           (setf (store-questions store)
                 (loop for q across qs-vec collect (parse-question q host))))
         (sort-agents! store)
         (setf (store-last-note store)
               (format nil "connected to ~A (~D agents, ~D prompts)"
                       host (length (store-agents store)) (length (store-questions store))))))

      ((string= mtype "workspace.updated")
       (let ((host (or (jget msg "host") (store-server-host store)))
             (spaces-vec (jget msg "spaces")))
         (when (vectorp spaces-vec)
           (loop for sp across spaces-vec do
             (let* ((sh (or (jget sp "host") host))
                    (sid (jget sp "space_id" 0)))
               (setf (gethash (cons sh sid) (store-spaces store))
                     (make-instance 'side2-space
                                    :host sh :space-id sid
                                    :name (or (jget sp "name") "")
                                    :cwd (or (jget sp "cwd") ""))))))
         (dolist (a (store-agents store))
           (when (agent-space-id a)
             (let ((sn (space-name-for store (agent-host a) (agent-space-id a))))
               (when (> (length sn) 0) (setf (agent-space-name a) sn)))))
         (apply-workspace-tabs! store (jget msg "tabs") host)))

      ((string= mtype "terminal.summary")
       (parse-agent-from-summary store msg (store-server-host store))
       (sort-agents! store))

      ((string= mtype "inbox.event")
       (let ((ev (jget msg "event" ""))
             (host (or (jget msg "host") (store-server-host store))))
         (cond
           ((string= ev "question.opened")
            (let ((qobj (jget msg "question")))
              (when (hash-table-p qobj)
                (let ((q (parse-question qobj host)))
                  (setf (store-questions store)
                        (cons q (remove-if (lambda (x)
                                             (and (equal (question-prompt-id x) (question-prompt-id q))
                                                  (string= (question-host x) (question-host q))))
                                           (store-questions store))))
                  (let ((a (find-agent store (question-host q) (question-session-id q))))
                    (when a (setf (agent-attention a) t (agent-state a) "blocked")))
                  (sort-agents! store)))))
           ((string= ev "question.resolved")
            (let ((pid (jget msg "prompt_id")))
              (setf (store-questions store)
                    (remove-if (lambda (q)
                                 (and (equal (question-prompt-id q) pid)
                                      (or (string= (question-host q) host) (string= host ""))))
                               (store-questions store)))))
           ((or (string= ev "notification") (string= ev "bell"))
            (setf (store-last-note store)
                  (format nil "~A: ~A" (or (jget msg "title") "bell") (or (jget msg "body") "")))))))

      ((string= mtype "terminal.snapshot")
       (apply-terminal-frame! store msg t))

      ((string= mtype "terminal.diff")
       (apply-terminal-frame! store msg nil))

      ((string= mtype "response")
       (let* ((req-id (jget msg "id"))
              (ok (truthy-json (jget msg "ok")))
              (req-name (jget msg "request" ""))
              (res (jget msg "result"))
              (ctx (when req-id (gethash req-id (store-pending-reqs store)))))
         (when req-id (remhash req-id (store-pending-reqs store)))
         (cond
           ((not ok)
            (when (and (string= req-name "terminal.scrollback") (consp ctx) (typep (first ctx) 'side2-agent))
              (setf (agent-sb-pending (first ctx)) nil))
            (let ((err (jget msg "error")))
              (setf (store-last-note store)
                    (format nil "~A error: ~A"
                            req-name (if (hash-table-p err) (jget err "message" "failed") "failed")))))
           ((string= req-name "question.answer")
            (setf (store-last-note store)
                  (format nil "answered prompt (~A)" (or (and (hash-table-p res) (jget res "status")) "ok"))))
           ((string= req-name "terminal.rename")
            (let* ((res-sid (and (hash-table-p res) (jget res "session_id")))
                   (res-host (or (and (hash-table-p res) (jget res "host"))
                                 (and ctx (agent-host ctx))
                                 (store-server-host store)))
                   (res-name (if (and (hash-table-p res) (stringp (jget res "name")))
                                 (jget res "name")
                                 ""))
                   (a (or ctx (and (integerp res-sid) (find-agent store res-host res-sid)))))
              (when a
                (setf (agent-pane-name a) res-name
                      (agent-title a) (if (> (length res-name) 0)
                                          res-name
                                          (agent-tab-title a))))
              (setf (store-last-note store)
                    (if (> (length res-name) 0)
                        (format nil "renamed #~D -> ~A" (or res-sid (and a (agent-session-id a)) 0) res-name)
                        (format nil "cleared name on #~D" (or res-sid (and a (agent-session-id a)) 0))))))
           ((string= req-name "tab.rename")
            (let* ((res-tid (or (and (hash-table-p res) (jget res "tab_id"))
                                (and (consp ctx) (second ctx))))
                   (res-host (or (and (hash-table-p res) (jget res "host"))
                                 (and (consp ctx) (first ctx))
                                 (store-server-host store)))
                   (res-title (or (and (hash-table-p res) (jget res "title"))
                                  (and (consp ctx) (third ctx))
                                  "")))
              (when (and (integerp res-tid) (> (length res-title) 0))
                (dolist (a (store-agents store))
                  (when (and (string= (agent-host a) res-host) (eql (agent-tab-id a) res-tid))
                    (setf (agent-tab-title a) res-title)
                    (when (zerop (length (agent-pane-name a)))
                      (setf (agent-title a) res-title)))))
              (setf (store-last-note store)
                    (format nil "renamed tab #~A -> ~A" (or res-tid "?") res-title))))
           ((string= req-name "space.rename")
            (let* ((res-spid (or (and (hash-table-p res) (jget res "space_id"))
                                 (and (consp ctx) (second ctx))))
                   (res-host (or (and (hash-table-p res) (jget res "host"))
                                 (and (consp ctx) (first ctx))
                                 (store-server-host store)))
                   (res-name (or (and (hash-table-p res) (jget res "name"))
                                 (and (consp ctx) (third ctx))
                                 "")))
              (when (and (integerp res-spid) (> (length res-name) 0))
                (let ((sp (gethash (cons res-host res-spid) (store-spaces store))))
                  (when sp (setf (space-name sp) res-name)))
                (dolist (a (store-agents store))
                  (when (and (string= (agent-host a) res-host) (eql (agent-space-id a) res-spid))
                    (setf (agent-space-name a) res-name))))
              (setf (store-last-note store)
                    (format nil "renamed space #~A -> ~A" (or res-spid "?") res-name))))
           ((string= req-name "transcript.find")
            (when (and ctx (hash-table-p res) (truthy-json (jget res "found")))
              (let ((path (jget res "path")))
                (setf (agent-tx-path ctx) path
                      (agent-tx-offset ctx) 0
                      (agent-tx-turns ctx) nil)
                (send-transcript-tail store ctx))))
           ((string= req-name "transcript.tail")
            (when (and ctx (hash-table-p res))
              (let ((data (jget res "data" ""))
                    (next-off (jget res "next_offset" 0))
                    (fsize (jget res "file_size" 0)))
                (setf (agent-tx-offset ctx) next-off)
                (when (> (length data) 0)
                  (parse-jsonl-chunk ctx data))
                ;; Keep catching up automatically if more bytes remain in transcript
                (when (and (> fsize next-off) (> (length data) 0))
                  (send-transcript-tail store ctx)))))
           ((string= req-name "inbox.list")
            (let ((host (store-server-host store))
                  (terms (and (hash-table-p res) (jget res "terminals")))
                  (qs (and (hash-table-p res) (jget res "questions"))))
              (when (vectorp terms)
                (let ((seen (make-hash-table :test #'equal)))
                  (loop for tm across terms do
                    (let ((a (parse-agent-from-summary store tm host)))
                      (when a (setf (gethash (agent-key a) seen) t))))
                  ;; Drop agents that no longer exist on the server
                  (setf (store-agents store)
                        (remove-if-not (lambda (a) (gethash (agent-key a) seen))
                                       (store-agents store)))))
              (when (vectorp qs)
                (setf (store-questions store)
                      (loop for q across qs collect (parse-question q host))))
              (sort-agents! store)))
           ((string= req-name "space.create")
            (let* ((sp (and (hash-table-p res) (jget res "space")))
                   (sp-host (or (and (hash-table-p sp) (jget sp "host"))
                                (and (hash-table-p res) (jget res "host"))
                                (store-server-host store)))
                   (sp-id (and (hash-table-p sp) (jget sp "space_id")))
                   (sp-name (or (and (hash-table-p sp) (jget sp "name")) "")))
              (when (integerp sp-id)
                (setf (gethash (cons sp-host sp-id) (store-spaces store))
                      (make-instance 'side2-space
                                     :host sp-host :space-id sp-id :name sp-name
                                     :cwd (or (and (hash-table-p sp) (jget sp "cwd")) ""))))
              (setf (store-last-note store) (format nil "created space ~A @ ~A" sp-name sp-host))
              (send-side2-req store "inbox.list" nil)))
           ((string= req-name "tab.create")
            (let* ((sid (and (hash-table-p res) (jget res "session_id")))
                   (thost (or (and (hash-table-p res) (jget res "host")) (store-server-host store))))
              (setf (store-last-note store) (format nil "created tab/shell #~A @ ~A" (or sid "?") thost))
              (send-side2-req store "inbox.list" nil)))
           ((string= req-name "terminal.close")
            (when (typep ctx 'side2-agent)
              (setf (store-agents store) (remove ctx (store-agents store))
                    (store-last-note store) (format nil "closed #~D @ ~A" (agent-session-id ctx) (agent-host ctx)))))
           ((string= req-name "tab.close")
            (when (consp ctx)
              (destructuring-bind (thost . tid) ctx
                (setf (store-agents store)
                      (remove-if (lambda (a) (and (string= (agent-host a) thost) (equal (agent-tab-id a) tid)))
                                 (store-agents store))
                      (store-last-note store) (format nil "closed tab #~A @ ~A" tid thost)))))
           ((string= req-name "space.delete")
            (when (consp ctx)
              (destructuring-bind (shost . sid) ctx
                (remhash (cons shost sid) (store-spaces store))
                (setf (store-agents store)
                      (remove-if (lambda (a) (and (string= (agent-host a) shost) (equal (agent-space-id a) sid)))
                                 (store-agents store))
                      (store-last-note store) (format nil "deleted space #~A @ ~A" sid shost)))))
           ((string= req-name "terminal.clear_flags")
            (when (typep ctx 'side2-agent)
              (setf (agent-attention ctx) nil (agent-unread ctx) nil
                    (store-last-note store) (format nil "cleared bell on #~D" (agent-session-id ctx)))))
           ((string= req-name "terminal.scrollback")
            (when (and (consp ctx) (typep (first ctx) 'side2-agent) (hash-table-p res))
              (let* ((a (first ctx))
                     (want-tail (second ctx))
                     (chunk (or (third ctx) 240))
                     (total (or (jget res "total") 0))
                     (start-row (or (jget res "start_row") 0))
                     (lines (jget res "lines"))
                     (nlines (if (vectorp lines) (length lines) 0))
                     (vec (make-array nlines :initial-element nil)))
                (when (vectorp lines)
                  (loop for i below nlines
                        for line = (aref lines i)
                        for runs = (and (hash-table-p line) (jget line "runs"))
                        for txt = (and (hash-table-p line) (jget line "text")) do
                          (setf (aref vec i)
                                (if (and (vectorp runs) (> (length runs) 0))
                                    (coerce runs 'list)
                                    (when (and (stringp txt) (> (length txt) 0))
                                      (list (jhash "t" txt)))))))
                (setf (agent-sb-total a) total
                      (agent-sb-start a) start-row
                      (agent-sb-rows a) vec
                      (agent-sb-pending a) nil)
                (when (> (agent-sb-offset a) total)
                  (setf (agent-sb-offset a) total))
                ;; First probe used start_row=0; if history exceeds one chunk, fetch the tail chunk right away
                (when (and want-tail (> total (+ start-row nlines)))
                  (let ((tail-start (max 0 (- total chunk))))
                    (send-terminal-scrollback store a tail-start chunk nil))))))))))))

;;; ============================================================================
;;; Request Emitters
;;; ============================================================================

(defun send-side2-req (store type fields &optional ctx)
  (when (and (store-ws store) (ws-client-connected (store-ws store)))
    (let ((id (store-next-req-id store))
          (ht (jhash "type" type)))
      (incf (store-next-req-id store))
      (setf (gethash "id" ht) id)
      (loop for (k v) on fields by #'cddr
            when (not (null v))
              do (setf (gethash k ht) v))
      (when ctx (setf (gethash id (store-pending-reqs store)) ctx))
      (ws-send-text (store-ws store) (json-stringify ht))
      id)))

(defun send-question-answer (store question option-index)
  (when question
    (let ((fields (list "prompt_id" (question-prompt-id question)
                        "prompt_epoch" (question-prompt-epoch question)
                        "option_index" option-index)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (question-host question)))))
      (send-side2-req store "question.answer" fields question)
      ;; Optimistically clear local question card
      (setf (store-questions store) (remove question (store-questions store)))
      (let ((a (find-agent store (question-host question) (question-session-id question))))
        (when a
          (setf (agent-attention a) nil
                (agent-state a) "working"))))))

(defun send-terminal-attach (store agent cols rows &optional (policy (store-sizing-policy store)))
  (when agent
    (let ((prev (store-attached-key store)))
      (when (and prev (not (equal prev (agent-key agent))))
        (let ((old (find-agent store (car prev) (cdr prev))))
          (when old (send-terminal-detach store old)))))
    (setf (store-attached-key store) (agent-key agent)
          (store-sizing-policy store) policy
          (agent-unread agent) nil
          (agent-attention agent) nil
          (agent-sb-offset agent) 0
          (agent-sb-rows agent) nil
          (agent-sb-pending agent) nil)
    (touch-agent-activity! agent)
    (let ((fields (list "session_id" (agent-session-id agent)
                        "sizing_policy" policy)))
      (when (string= policy "follow-active")
        (setf fields (append fields (list "cols" cols "rows" rows))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.attach" fields agent))))

(defun send-terminal-detach (store agent)
  (when agent
    (let ((fields (list "session_id" (agent-session-id agent))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.detach" fields))))

(defun send-terminal-scrollback (store agent start-row &optional (max-rows 240) want-tail)
  "Request a chunk of Ghostty terminal scrollback rows via side2.phone.v1 terminal.scrollback."
  (when agent
    (let* ((sr (max 0 start-row))
           (mr (max 1 (min 512 max-rows)))
           (fields (list "session_id" (agent-session-id agent)
                         "start_row" sr
                         "max_rows" mr)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (setf (agent-sb-pending agent) t)
      (send-side2-req store "terminal.scrollback" fields (list agent want-tail mr)))))

(defun send-terminal-input (store agent text)
  (when (and agent (> (length text) 0))
    (touch-agent-activity! agent)
    (let ((fields (list "session_id" (agent-session-id agent) "text" text)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.input" fields))))

(defun send-terminal-key (store agent key-name &optional mods)
  (when agent
    (touch-agent-activity! agent)
    (let ((fields (list "session_id" (agent-session-id agent) "key" key-name)))
      (when mods (setf fields (append fields (list "mods" mods))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.key" fields))))

(defun send-terminal-resize (store agent cols rows)
  (when (and agent (string= (store-sizing-policy store) "follow-active"))
    (let ((fields (list "session_id" (agent-session-id agent) "cols" cols "rows" rows)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.resize" fields))))

(defun send-transcript-find (store agent)
  (when agent
    (let ((fields (list "session_id" (agent-session-id agent))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "transcript.find" fields agent))))

(defun send-transcript-tail (store agent)
  (when (and agent (agent-tx-path agent))
    (let ((fields (list "path" (agent-tx-path agent)
                        "offset" (agent-tx-offset agent)
                        "max_bytes" 131072)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "transcript.tail" fields agent))))

(defun send-space-create (store host name &key cwd (template "shell"))
  "Create a new Space on HOST via side2.phone.v1 space.create."
  (let* ((clean-name (string-trim '(#\Space #\Tab #\Return #\Newline) (or name "")))
         (clean-cwd  (string-trim '(#\Space #\Tab #\Return #\Newline) (or cwd "")))
         (fields (list "name" clean-name)))
    (when (and (> (length clean-name) 0))
      (when (> (length clean-cwd) 0)
        (setf fields (append fields (list "cwd" clean-cwd))))
      (when (and (stringp template) (> (length template) 0))
        (setf fields (append fields (list "template" template))))
      (when (and (store-is-fleet store) host (> (length host) 0))
        (setf fields (append fields (list "host" host))))
      (send-side2-req store "space.create" fields))))

(defun send-tab-create (store space-id template &key host cwd title)
  "Create a new Tab / Shell / Agent inside SPACE-ID via side2.phone.v1 tab.create."
  (let* ((clean-cwd   (string-trim '(#\Space #\Tab #\Return #\Newline) (or cwd "")))
         (clean-title (string-trim '(#\Space #\Tab #\Return #\Newline) (or title "")))
         (fields (list "space_id" space-id "template" (or template "shell"))))
    (when (> (length clean-cwd) 0)
      (setf fields (append fields (list "cwd" clean-cwd))))
    (when (> (length clean-title) 0)
      (setf fields (append fields (list "title" clean-title))))
    (when (and (store-is-fleet store) host (> (length host) 0))
      (setf fields (append fields (list "host" host))))
    (send-side2-req store "tab.create" fields)))

(defun send-terminal-close (store agent)
  "Close a terminal session via side2.phone.v1 terminal.close."
  (when agent
    (let ((fields (list "session_id" (agent-session-id agent))))
      (when (and (store-is-fleet store) (> (length (agent-host agent)) 0))
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.close" fields agent))))

(defun send-tab-close (store host tab-id)
  "Close a tab via side2.phone.v1 tab.close."
  (when (integerp tab-id)
    (let ((fields (list "tab_id" tab-id)))
      (when (and (store-is-fleet store) host (> (length host) 0))
        (setf fields (append fields (list "host" host))))
      (send-side2-req store "tab.close" fields (cons (or host (store-server-host store)) tab-id)))))

(defun send-space-delete (store host space-id)
  "Delete a space via side2.phone.v1 space.delete."
  (when (integerp space-id)
    (let ((fields (list "space_id" space-id)))
      (when (and (store-is-fleet store) host (> (length host) 0))
        (setf fields (append fields (list "host" host))))
      (send-side2-req store "space.delete" fields (cons (or host (store-server-host store)) space-id)))))

(defun send-terminal-clear-flags (store agent)
  "Clear latched attention/unread flags on AGENT via side2.phone.v1 terminal.clear_flags."
  (when agent
    (let ((fields (list "session_id" (agent-session-id agent))))
      (when (and (store-is-fleet store) (> (length (agent-host agent)) 0))
        (setf fields (append fields (list "host" (agent-host agent)))))
      (setf (agent-attention agent) nil (agent-unread agent) nil)
      (send-side2-req store "terminal.clear_flags" fields agent))))

(defun side2-rename-terminal (store agent new-name)
  "Send terminal.rename for AGENT over side2.phone.v1 (empty string or :clear clears custom name)."
  (when agent
    (let* ((clean-name (cond
                         ((or (null new-name) (eq new-name :clear)) "")
                         ((stringp new-name) (string-trim '(#\Space #\Tab #\Return #\Newline) new-name))
                         (t (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-name)))))
           (host (agent-host agent))
           (fields (list "session_id" (agent-session-id agent)
                         "name" clean-name)))
      (when (or (store-is-fleet store)
                (and (stringp host) (> (length host) 0)))
        (setf fields (append fields (list "host" (or host "")))))
      (setf (agent-pane-name agent) clean-name
            (agent-title agent) (if (> (length clean-name) 0)
                                    clean-name
                                    (agent-tab-title agent))
            (store-last-note store)
            (if (> (length clean-name) 0)
                (format nil "renamed #~D -> ~A" (agent-session-id agent) clean-name)
                (format nil "cleared name on #~D" (agent-session-id agent))))
      (send-side2-req store "terminal.rename" fields agent))))

(defun side2-rename-tab (store host tab-id new-title)
  "Rename a Tab via side2.phone.v1 tab.rename (preserving panes/labels in side2d)."
  (let* ((clean (if (stringp new-title)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) new-title)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-title))))
         (h (or host (store-server-host store))))
    (when (and (integerp tab-id) (> (length clean) 0))
      (let ((fields (list "tab_id" tab-id "title" clean)))
        (when (or (store-is-fleet store) (and (stringp h) (> (length h) 0)))
          (setf fields (append fields (list "host" h))))
        (dolist (a (store-agents store))
          (when (and (string= (agent-host a) h) (eql (agent-tab-id a) tab-id))
            (setf (agent-tab-title a) clean)
            (when (zerop (length (agent-pane-name a)))
              (setf (agent-title a) clean))))
        (setf (store-last-note store) (format nil "renamed tab #~D -> ~A" tab-id clean))
        (send-side2-req store "tab.rename" fields (list h tab-id clean))))))

(defun side2-rename-space (store host space-id new-name)
  "Rename a Space via side2.phone.v1 space.rename (preserving cwd/labels in side2d)."
  (let* ((clean (if (stringp new-name)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) new-name)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-name))))
         (h (or host (store-server-host store))))
    (when (and (integerp space-id) (> (length clean) 0))
      (let ((fields (list "space_id" space-id "name" clean)))
        (when (or (store-is-fleet store) (and (stringp h) (> (length h) 0)))
          (setf fields (append fields (list "host" h))))
        (let ((sp (gethash (cons h space-id) (store-spaces store))))
          (when sp (setf (space-name sp) clean)))
        (dolist (a (store-agents store))
          (when (and (string= (agent-host a) h) (eql (agent-space-id a) space-id))
            (setf (agent-space-name a) clean)))
        (setf (store-last-note store) (format nil "renamed space #~D -> ~A" space-id clean))
        (send-side2-req store "space.rename" fields (list h space-id clean))))))

;;; ============================================================================
;;; Demo / Offline Seed Data (used when launched with --demo)
;;; ============================================================================

(defun seed-demo-store (store)
  (setf (store-server-host store) "steam-machine1"
        (store-hosts store)
        (list (make-instance 'side2-host :id "steam-machine1" :url "ws://100.96.43.31:8782/v1" :status "online")
              (make-instance 'side2-host :id "chungus2"       :url "ws://100.64.0.14:8782/v1"  :status "online")))
  (let ((a1 (make-instance 'side2-agent
                           :host "steam-machine1" :session-id 101 :space-id 1 :tab-id 11 :space-name "lilac-os"
                           :title "claude" :tab-title "claude" :harness "claude" :state "blocked" :attention t
                           :cols 160 :rows 48
                           :tx-turns (list
                                      (make-transcript-turn :role "USER" :summary "Verify image/hardware dependencies and build next smoke.")
                                      (make-transcript-turn :role "TOOL" :summary "make test-unit -> 430/430 PASS (1.84s)" :detail "All unit tests and LDD_MISSING=0 checks green.")
                                      (make-transcript-turn :role "ASST" :summary "All checks green. Ready for serial smoke or full hardware USB image?"))))
        (a2 (make-instance 'side2-agent
                           :host "steam-machine1" :session-id 102 :space-id 2 :tab-id 12 :space-name "cadrlet"
                           :title "agy" :tab-title "agy" :harness "agy" :state "working" :cols 128 :rows 37
                           :tx-turns (list
                                      (make-transcript-turn :role "ASST" :summary "Running Phase 1 pure-CL side2.phone.v1 client on Alpine x86."))))
        (a3 (make-instance 'side2-agent
                           :host "chungus2" :session-id 201 :space-id 3 :tab-id 21 :space-name "switchyard"
                           :title "codex" :tab-title "codex" :harness "codex" :state "idle" :cols 140 :rows 40)))
    (setf (gethash '("steam-machine1" . 1) (store-spaces store))
          (make-instance 'side2-space :host "steam-machine1" :space-id 1 :name "lilac-os" :cwd "~/Repos/lilac/lilac-os")
          (gethash '("steam-machine1" . 2) (store-spaces store))
          (make-instance 'side2-space :host "steam-machine1" :space-id 2 :name "cadrlet" :cwd "~/Repos/lilac/cadrlet")
          (gethash '("chungus2" . 3) (store-spaces store))
          (make-instance 'side2-space :host "chungus2" :space-id 3 :name "switchyard" :cwd "~/Repos/switchyard-public"))
    (setf (agent-screen-rows a1)
          (vector
           (list (jhash "t" "╭─ claude @ steam-machine1 :: ~/Repos/lilac/lilac-os (main)" "fg" 8))
           nil
           (list (jhash "t" "● Bash(make test-unit)" "fg" 6))
           (list (jhash "t" "  ⎿  430/430 unit tests PASSED · LDD_MISSING=0" "fg" 2))
           nil
           (list (jhash "t" "▲ Waiting on side2_ask_user: Run smoke-qemu-serial or full image/hardware?" "fg" 3))))
    (setf (store-agents store) (list a1 a2 a3)
          (store-questions store)
          (list (make-instance 'side2-question
                               :host "steam-machine1" :prompt-id 9 :prompt-epoch 14 :session-id 101
                               :text "Ready to run smoke-qemu-serial first or build full image/hardware?"
                               :options (list "Run smoke-qemu-serial first (Recommended)"
                                              "Build full image/hardware right now"
                                              "Skip image build; unit tests only")))
          (store-last-note store) "demo mode (pass --url ws://HOST:8782/v1 --token-file PATH for live side2d)")))
