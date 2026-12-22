(in-package #:cadrlet)

;;; ============================================================================
;;; CLOS Domain Objects for CADRLET UI (projected from cl-side2/core)
;;;
;;; Protocol decoding, JSON/RFC 6455 framing, S2F2 binary grids, canonical fleet
;;; state reduction, request correlation, connection-generation gating, and
;;; v2 TranscriptStream upsert reduction live in cl-side2/core.
;;; This file provides CADRLET's thin UI projection adapter, local done-unread
;;; and activity-recency UX, legacy v1 JSONL transcript parser, and demo seed.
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
  ((host               :initarg :host               :initform ""  :accessor question-host)
   (prompt-id          :initarg :prompt-id          :initform 0   :accessor question-prompt-id)
   (prompt-epoch       :initarg :prompt-epoch       :initform 0   :accessor question-prompt-epoch)
   (session-id         :initarg :session-id         :initform 0   :accessor question-session-id)
   (text               :initarg :text               :initform ""  :accessor question-text)
   (options            :initarg :options            :initform nil :accessor question-options)
   (schema-version     :initarg :schema-version     :initform 1   :accessor question-schema-version)
   (title              :initarg :title              :initform ""  :accessor question-title)
   (multi-select-p     :initarg :multi-select-p     :initform nil :accessor question-multi-select-p)
   (allow-custom-p     :initarg :allow-custom-p     :initform t   :accessor question-allow-custom-p)
   (custom-placeholder :initarg :custom-placeholder :initform ""  :accessor question-custom-placeholder)
   (items              :initarg :items              :initform nil :accessor question-items)))

(defun question-effective-items (q)
  "Return the non-empty ordered list of cl-side2:side2-prompt-question items for Q."
  (or (question-items q)
      (list (make-instance 'cl-side2:side2-prompt-question
                           :id ""
                           :header (or (question-title q) "")
                           :text (or (question-text q) "")
                           :options (loop for opt in (question-options q)
                                          collect (if (typep opt 'cl-side2:side2-prompt-option)
                                                      opt
                                                      (make-instance 'cl-side2:side2-prompt-option
                                                                     :label (princ-to-string opt))))
                           :multi-select-p (question-multi-select-p q)
                           :allow-custom-p (question-allow-custom-p q)
                           :custom-placeholder (or (question-custom-placeholder q) "")))))

(defun question-rich-v2-p (q)
  "True when Q uses Prompt V2 features (multi-question, multi-select, descriptions, or free-form)."
  (let ((items (question-effective-items q)))
    (or (> (length items) 1)
        (question-multi-select-p q)
        (some (lambda (it)
                (or (cl-side2:prompt-question-multi-select-p it)
                    (null (cl-side2:prompt-question-options it))
                    (some (lambda (opt)
                            (or (> (length (cl-side2:prompt-option-description opt)) 0)
                                (cl-side2:prompt-option-recommended-p opt)))
                          (cl-side2:prompt-question-options it))))
              items))))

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
   (v2-grid      :initarg :v2-grid      :initform nil :accessor agent-v2-grid)
   ;; Primary-screen terminal scrollback cache (backed by terminal.scrollback)
   (sb-total     :initarg :sb-total     :initform 0   :accessor agent-sb-total)
   (sb-start     :initarg :sb-start     :initform 0   :accessor agent-sb-start)
   (sb-rows      :initarg :sb-rows      :initform nil :accessor agent-sb-rows)
   (sb-offset    :initarg :sb-offset    :initform 0   :accessor agent-sb-offset)
   (sb-pending   :initarg :sb-pending   :initform nil :accessor agent-sb-pending)
   ;; Transcript tail / v2 TranscriptStream state
   (tx-path      :initarg :tx-path      :initform nil :accessor agent-tx-path)
   (tx-offset    :initarg :tx-offset    :initform 0   :accessor agent-tx-offset)
   (tx-index :initform (make-hash-table :test #'equal) :reader agent-tx-index)
   (tx-version :initform 0 :accessor agent-tx-version)
   (tx-partial :initform nil :accessor agent-tx-partial)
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
  uid (pos 0)
  (role "ASST" :type string)
  (summary "" :type string)
  (detail "" :type string)
  (open nil))

(defstruct snapshot-read operation peer again stale)

;;; ============================================================================
;;; Connection & Fleet State Manager (backed by cl-side2:side2-client)
;;; ============================================================================

(defclass side2-store ()
  ((ws          :initarg :ws          :initform nil :accessor store-ws)
   (protocol    :initarg :protocol    :initform *side2-default-protocol* :accessor store-protocol)
   (client      :initarg :client      :initform nil :accessor store-client)
   (transport   :initarg :transport   :initform nil :accessor store-transport)
   (server-host :initarg :server-host :initform "local" :accessor store-server-host)
   (is-fleet    :initarg :is-fleet    :initform nil :accessor store-is-fleet)
   (hosts       :initarg :hosts       :initform nil :accessor store-hosts)
   (spaces      :initarg :spaces      :initform (make-hash-table :test #'equal) :accessor store-spaces)
   (placements :initform (make-hash-table :test #'equal) :accessor store-placements)
   (agents      :initarg :agents      :initform nil :accessor store-agents)
   (answer-ids :initform (make-hash-table :test #'equal) :reader store-answer-ids)
   (questions   :initarg :questions   :initform nil :accessor store-questions)
   (next-req-id :initarg :next-req-id :initform 1   :accessor store-next-req-id)
   (pending-reqs :initarg :pending-reqs :initform (make-hash-table :test #'equal) :accessor store-pending-reqs)
   (awaiting-welcome :initform nil :accessor store-awaiting-welcome)
   (transcript-key :initform nil :accessor store-transcript-key)
   (transcript-request :initform nil :accessor store-transcript-request)
   (subscription-id :initform nil :accessor store-subscription-id)
   (attached-key :initarg :attached-key :initform nil :accessor store-attached-key)
   (sizing-policy :initarg :sizing-policy :initform "desktop-primary" :accessor store-sizing-policy)
   (send-problem :initform nil :accessor store-send-problem)
   (last-note   :initarg :last-note   :initform "" :accessor store-last-note)
   ;; Transient reduction context (never persisted across frames)
   (ctx-raw-msg :initform nil :accessor %store-ctx-raw-msg)
   (ctx-last-kind :initform nil :accessor %store-ctx-last-kind)
   (ctx-last-error-p :initform nil :accessor %store-ctx-last-error-p)))

(declaim (ftype (function (t t) t) send-transcript-tail send-terminal-detach)
         (ftype (function (t &optional t) t) send-workspace-get send-terminal-list)
         (ftype (function (t) t) release-transcript %host-connected-p)
         (ftype (function (t t t &optional t) t) %read-snapshot)
         (ftype (function (t t &optional t) t) refresh-fleet-hosts!)
         (ftype (function (t &optional t) t) refresh-all-fleet-hosts!)
         (ftype (function (t t t &optional t t) t) send-terminal-scrollback)
         (ftype (function (t t t) t) %on-cl-side2-event))

(defmethod initialize-instance :after ((store side2-store) &key)
  (let* ((ws (store-ws store))
         (proto (or (and ws (ws-client-protocol ws)) (store-protocol store) *side2-default-protocol* :v1))
         (tr (or (store-transport store)
                 (make-instance 'cadrlet-ws-transport :ws ws)))
         (cl (or (store-client store)
                 (cl-side2:make-client :transport tr :protocol proto))))
    (setf (store-protocol store) proto
          (store-transport store) tr
          (store-client store) cl)
    (cl-side2:client-on-event
     cl
     (lambda (kind payload)
       (%on-cl-side2-event store kind payload)))
    (when (and ws (ws-client-connected ws))
      (setf (cl-side2:client-connected-p cl) t
            (cl-side2:client-conn-generation cl) (ws-client-generation ws)
            (cl-side2:fleet-conn-generation (cl-side2:client-fleet cl)) (ws-client-generation ws)))))

(defun %sync-store-client-transport! (store)
  "Keep cl-side2:side2-client transport/protocol/connection state synced with (store-ws store)."
  (let* ((ws (store-ws store))
         (tr (store-transport store))
         (cl (store-client store)))
    (when (and (typep tr 'cadrlet-ws-transport) (not (eq (cadrlet-transport-ws tr) ws)))
      (setf (cadrlet-transport-ws tr) ws))
    (when (and cl ws)
      (let ((conn (not (null (ws-client-connected ws)))))
        (setf (cl-side2:client-connected-p cl) conn)
        (when conn
          (setf (cl-side2:client-conn-generation cl) (ws-client-generation ws)
                (cl-side2:fleet-conn-generation (cl-side2:client-fleet cl)) (ws-client-generation ws))
          (let ((neg (ws-client-negotiated-protocol ws)))
            (cond
              ((and (stringp neg) (string= neg cl-side2:+ws-subprotocol-v2+))
               (setf (cl-side2:client-protocol cl) :v2
                     (store-protocol store) :v2))
              ((and (stringp neg) (string= neg cl-side2:+ws-subprotocol-v1+))
               (setf (cl-side2:client-protocol cl) :v1
                     (store-protocol store) :v1)))))))
    cl))

(defun safe-now-ms ()
  "Pure-Lisp monotonic milliseconds (no C shim required)."
  (cl-side2:monotonic-ms))

(defun store-note-connected (store &optional (now-ms (safe-now-ms)))
  "Notify cl-side2:side2-client that (store-ws store) completed TCP+WS handshake."
  (setf (store-awaiting-welcome store) t)
  (let ((cl (%sync-store-client-transport! store)))
    (when cl
      (cl-side2:backoff-note-connected (cl-side2:client-backoff cl) now-ms))
    store))

(defun store-handle-disconnect (store &key (reason "disconnected") (now-ms (safe-now-ms)))
  "Notify cl-side2:side2-client of link drop/S3 wake: fails in-flight requests cleanly (never replays writes)."
  (let ((cl (store-client store)))
    (when cl
      (cl-side2:client-handle-disconnect cl :reason reason :now-ms now-ms))
    store))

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
  (cl-side2:jtruthy v))

(defun agent-done-unread-p (store a)
  "True when A finished working and has unread output (and is not currently working/blocked)."
  (and a
       (agent-unread a)
       (not (agent-question store a))
       (not (string= (agent-state a) "working"))
       (not (string= (agent-state a) "blocked"))))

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

;;; ============================================================================
;;; Projection Helpers: cl-side2:side2-fleet -> CADRLET UI Objects
;;; ============================================================================

(defun %project-host (store h)
  (let* ((pid (cl-side2:host-peer-id h))
         (ws (store-ws store))
         (url (if (and (not (store-is-fleet store)) ws)
                  (format nil "~A://~A:~D~A" (if (ws-client-tls-p ws) "wss" "ws")
                          (ws-client-host ws)
                          (ws-client-port ws)
                          (ws-client-path ws))
                  (if (store-is-fleet store) "" "demo"))))
    (make-instance 'side2-host
                   :id pid
                   :url url
                   :daemon-id (cl-side2:host-daemon-id h)
                   :status (cl-side2:host-status h))))

(defun %resolve-peer-id (store pid)
  (if (and (stringp pid) (> (length pid) 0))
      pid
      (store-server-host store)))

(defun %project-space (store sp)
  (make-instance 'side2-space
                 :host (%resolve-peer-id store (cl-side2:space-peer-id sp))
                 :space-id (cl-side2:space-id sp)
                 :name (cl-side2:space-name sp)
                 :cwd (cl-side2:space-cwd sp)))

(defun %project-question (store q)
  (make-instance 'side2-question
                 :host (%resolve-peer-id store (cl-side2:question-peer-id q))
                 :prompt-id (cl-side2:question-prompt-id q)
                 :prompt-epoch (cl-side2:question-prompt-epoch q)
                 :session-id (cl-side2:question-session-id q)
                 :text (cl-side2:question-text q)
                 :options (copy-list (cl-side2:question-options q))
                 :schema-version (cl-side2:question-schema-version q)
                 :title (cl-side2:question-title q)
                 :multi-select-p (cl-side2:question-multi-select-p q)
                 :allow-custom-p (cl-side2:question-allow-custom-p q)
                 :custom-placeholder (cl-side2:question-custom-placeholder q)
                 :items (copy-list (cl-side2:question-items q))))

(defun %sync-hosts-from-fleet! (store)
  (let ((fleet (cl-side2:client-fleet (store-client store))))
    (setf (store-hosts store)
          (loop for h in (cl-side2:fleet-list-hosts fleet)
                collect (%project-host store h)))))

(defun %sync-spaces-from-fleet! (store)
  (let ((fleet (cl-side2:client-fleet (store-client store)))
        (dst (store-spaces store)))
    (clrhash dst)
    (dolist (sp (cl-side2:fleet-list-spaces fleet))
      (let ((sh (%resolve-peer-id store (cl-side2:space-peer-id sp))))
        (setf (gethash (cons sh (cl-side2:space-id sp)) dst)
              (%project-space store sp))))
    (dolist (a (store-agents store))
      (when (agent-space-id a)
        (let ((sn (space-name-for store (agent-host a) (agent-space-id a))))
          (when (> (length sn) 0)
            (setf (agent-space-name a) sn)))))))

(defun question-key (q)
  (list (question-host q) (question-session-id q)
        (question-prompt-id q) (question-prompt-epoch q)))

(defun question-pending-p (store q)
  (loop for ctx being the hash-values of (store-pending-reqs store)
        thereis (and (typep ctx 'side2-question)
                     (equal (question-key q) (question-key ctx)))))

(defun %sync-questions-from-fleet! (store)
  (let ((fleet (cl-side2:client-fleet (store-client store))))
    (setf (store-questions store)
          (loop for q in (cl-side2:fleet-list-questions fleet)
                for projected = (%project-question store q)
                unless (question-pending-p store projected) collect projected))))

(defun %place-agent! (store agent session placement)
  "Apply a workspace binding, or clear one removed by a replacement workspace."
  (let* ((tab (car placement))
         (pane (cdr placement))
         (tid (and tab (cl-side2:tab-id tab)))
         (space-id (and tab (cl-side2:tab-space-id tab)))
         (space (and space-id (plusp space-id) space-id))
         (title (if tab (cl-side2:tab-title tab) ""))
         (name (if pane (cl-side2:pane-name pane) ""))
         (harness (and pane (cl-side2:pane-harness pane))))
    (setf (agent-tab-id agent) (and tid (plusp tid) tid)
          (agent-space-id agent) space
          (agent-space-name agent) (or (space-name-for store (agent-host agent) space) "")
          (agent-tab-title agent) title
          (agent-pane-name agent) name
          (agent-title agent) (cond ((plusp (length name)) name)
                                    (tab title)
                                    (t (cl-side2:session-title session)))
          (cl-side2:session-tab-id session) (agent-tab-id agent)
          (cl-side2:session-space-id session) space
          (cl-side2:session-pane-name session) name
          (cl-side2:session-tab-title session) title)
    (when (plusp (length harness)) (setf (agent-harness agent) harness))))

(defun %project-tabs-from-fleet! (store)
  ;; A workspace can precede its terminals. Keep one placement per peer
  ;; and session so a later creation or list can join it in either order.
  (let ((fleet (cl-side2:client-fleet (store-client store)))
        (old (store-placements store))
        (placements (make-hash-table :test #'equal)))
    (dolist (tab (cl-side2:fleet-list-tabs fleet))
      (let ((host (%resolve-peer-id store (cl-side2:tab-peer-id tab))))
        (dolist (pane (cl-side2:tab-shells tab))
          (let ((sid (cl-side2:pane-session-id pane)))
            (when (and sid (plusp sid) (member (cl-side2:pane-kind pane) '(nil "" "terminal") :test #'equal))
              (setf (gethash (cons host sid) placements) (cons tab pane)))))))
    (setf (store-placements store) placements)
    (dolist (a (store-agents store))
      (let* ((key (agent-key a))
             (placement (gethash key placements))
             (s (cl-side2:fleet-find-session fleet (cdr key) :peer-id (car key))))
        (when (and s (or placement (gethash key old)))
          (%place-agent! store a s placement))))))

(defun %update-agent! (store s existing &optional raw-obj)
  "Reuse the UI object for this peer/session, including its grid and reader state."
  (let* ((host (cl-side2:session-peer-id s))
         (sid (cl-side2:session-id s))
         (prev-state (when existing (agent-state existing)))
         (prev-gen (if existing (agent-generation existing) 0))
         (prev-att (when existing (agent-attention existing)))
         (prev-unr (when existing (agent-unread existing)))
         (a (or existing (make-instance 'side2-agent :host host :session-id sid)))
         (saw-unread (and (hash-table-p raw-obj) (nth-value 1 (gethash "unread" raw-obj)))))
    (when (cl-side2:session-space-id s)
      (setf (agent-space-id a) (cl-side2:session-space-id s))
      (let ((sn (space-name-for store host (cl-side2:session-space-id s))))
        (when (> (length sn) 0)
          (setf (agent-space-name a) sn))))
    (when (cl-side2:session-tab-id s)
      (setf (agent-tab-id a) (cl-side2:session-tab-id s)))
    ;; Sync title / pane-name / tab-title with exact CADRLET precedence
    (if (hash-table-p raw-obj)
        (multiple-value-bind (pn has-pn) (gethash "pane_name" raw-obj)
          (multiple-value-bind (tt has-tt) (gethash "tab_title" raw-obj)
            (multiple-value-bind (ti has-ti) (gethash "title" raw-obj)
              (when has-tt
                (let ((tt-str (if (stringp tt) tt "")))
                  (setf (agent-tab-title a) tt-str
                        (cl-side2:session-tab-title s) tt-str)))
              (cond
                (has-pn
                 (let ((pn-str (if (stringp pn) pn "")))
                   (setf (agent-pane-name a) pn-str
                         (cl-side2:session-pane-name s) pn-str)))
                ((and has-tt (not has-pn))
                 (setf (agent-pane-name a) ""
                       (cl-side2:session-pane-name s) "")))
              (when (or has-pn has-tt has-ti)
                (setf (agent-title a)
                      (cond
                        ((> (length (agent-pane-name a)) 0) (agent-pane-name a))
                        ((> (length (agent-tab-title a)) 0) (agent-tab-title a))
                        ((and has-ti (stringp ti) (> (length ti) 0)) ti)
                        (t "")))))))
        (let ((pn (cl-side2:session-pane-name s))
              (tt (cl-side2:session-tab-title s))
              (ti (cl-side2:session-title s)))
          (setf (agent-pane-name a) pn
                (agent-tab-title a) tt)
          (when (or (> (length pn) 0) (> (length tt) 0) (> (length ti) 0))
            (setf (agent-title a)
                  (cond
                    ((> (length pn) 0) pn)
                    ((> (length tt) 0) tt)
                    (t ti))))))
    (setf (agent-cols a) (cl-side2:session-cols s)
          (agent-rows a) (cl-side2:session-rows s)
          (agent-generation a) (cl-side2:session-generation s)
          (agent-alive a) (cl-side2:session-alive s)
          (agent-exit-status a) (cl-side2:session-exit-status s)
          (agent-attention a) (cl-side2:session-attention s)
          (agent-unread a) (cl-side2:session-unread s)
          (agent-harness a) (cl-side2:session-harness s)
          (agent-state a) (if (cl-side2:session-alive s) (cl-side2:session-state s) "exited")
          (agent-detail a) (cl-side2:session-detail s))
    ;; Mirror side2d done-unread semantics locally when state transitions working -> done
    (cond
      ((string= (agent-state a) "working")
       (setf (agent-unread a) nil
             (cl-side2:session-unread s) nil))
      ((and (not saw-unread)
            (stringp prev-state)
            (string= prev-state "working")
            (member (agent-state a) '("idle" "unknown" "exited") :test #'string=))
       (setf (agent-unread a) t
             (cl-side2:session-unread s) t)))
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
      (let ((placement (gethash (agent-key a) (store-placements store))))
        (when placement (%place-agent! store a s placement))))
    a))

(defun %project-session->agent! (store s &key raw-obj)
  (let* ((existing (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s)))
         (a (%update-agent! store s existing raw-obj)))
    (unless existing (setf (store-agents store) (append (store-agents store) (list a))))
    a))

(defun %sync-agents-from-fleet! (store &optional peer)
  ;; The shared fleet has already pruned just the peer whose list arrived.
  ;; Rebuild from its unique keys so an old duplicate cannot survive a refresh.
  (let ((previous (make-hash-table :test #'equal))
        (fleet (cl-side2:client-fleet (store-client store))))
    (dolist (a (store-agents store))
      (setf (gethash (agent-key a) previous) a))
    (setf (store-agents store)
          (loop for s in (cl-side2:fleet-list-sessions fleet)
                for host = (cl-side2:session-peer-id s)
                for old = (gethash (cons host (cl-side2:session-id s)) previous)
                ;; A response for a different peer cannot reopen a locally
                ;; closed session or change its optimistic UI state.
                if (or (null peer) (equal host peer)) collect (%update-agent! store s old)
                else if old collect old))
    (%sync-questions-from-fleet! store)
    (sort-agents! store)))

;;; ============================================================================
;;; Unified Terminal Grid Projection (JSON v1/v2 + S2F2 Binary v2 -> runs)
;;; ============================================================================

(defun %decode-packed-grid-color (packed)
  "Decode cl-side2 packed u32 color back into CADRLET run color (NIL, palette index 0..255, or \"#RRGGBB\")."
  (let ((tag (ldb (byte 8 24) packed)))
    (case tag
      (0 nil)
      (1 (ldb (byte 8 16) packed))
      (2 (format nil "#~2,'0X~2,'0X~2,'0X"
                 (ldb (byte 8 16) packed)
                 (ldb (byte 8 8) packed)
                 (ldb (byte 8 0) packed)))
      (otherwise nil))))

(defun %grid-row->runs (grid y)
  "Convert row Y of cl-side2:side2-grid into a list of CADRLET run hash-tables for paint-terminal-runs."
  (let* ((cols (cl-side2:grid-cols grid))
         (base (* y cols))
         (cps (cl-side2:grid-codepoints grid))
         (fg-arr (cl-side2:grid-fg grid))
         (bg-arr (cl-side2:grid-bg grid))
         (st-arr (cl-side2:grid-style grid))
         (last-used -1))
    ;; Trim trailing default blank cells so painting stays minimal on 128 MB Eee PC
    (loop for x from (1- cols) downto 0
          for idx = (+ base x) do
            (when (or (/= (aref cps idx) 32)
                      (/= (aref fg-arr idx) 0)
                      (/= (aref bg-arr idx) 0)
                      (/= (aref st-arr idx) 0))
              (setf last-used x)
              (return)))
    (when (< last-used 0)
      (return-from %grid-row->runs nil))
    (let ((runs nil)
          (x 0))
      (loop while (<= x last-used) do
        (let* ((idx0 (+ base x))
               (fg0 (aref fg-arr idx0))
               (bg0 (aref bg-arr idx0))
               (st0 (aref st-arr idx0))
               (buf (make-array 16 :element-type 'character :adjustable t :fill-pointer 0)))
          (loop while (and (<= x last-used)
                           (let ((idx (+ base x)))
                             (and (= (aref fg-arr idx) fg0)
                                  (= (aref bg-arr idx) bg0)
                                  (= (aref st-arr idx) st0))))
                do (let ((cp (aref cps (+ base x))))
                     (when (> cp 0)
                       (vector-push-extend (code-char cp) buf)))
                   (incf x))
          (when (> (length buf) 0)
            (let ((ht (jhash "t" (copy-seq buf)))
                  (dfg (%decode-packed-grid-color fg0))
                  (dbg (%decode-packed-grid-color bg0))
                  (da (logand st0 #xFF))
                  (du (ldb (byte 8 8) st0)))
              (when dfg (setf (gethash "fg" ht) dfg))
              (when dbg (setf (gethash "bg" ht) dbg))
              (when (> da 0) (setf (gethash "a" ht) da))
              (when (> du 0) (setf (gethash "u" ht) du))
              (push ht runs)))))
      (nreverse runs))))

(defun %project-grid-to-agent! (store s &key is-snapshot)
  "Project cl-side2:side2-session S's preallocated grid onto CADRLET's side2-agent.
In side2.v2 mode, attaches S's live side2-grid directly (agent-v2-grid) for zero-churn
direct painting in F2 TERM (zero %grid-row->runs hash-tables or hex strings).
In v1 mode, preserves legacy agent-screen-rows run-list projection."
  (let* ((a (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s)))
         (g (cl-side2:session-grid s)))
    (when (and a g (> (cl-side2:grid-rows g) 0) (> (cl-side2:grid-cols g) 0))
      (let ((cols (cl-side2:grid-cols g))
            (rows (cl-side2:grid-rows g)))
        (setf (agent-cols a) cols
              (agent-rows a) rows
              (agent-generation a) (cl-side2:grid-generation g)
              (agent-active-screen a) (if (cl-side2:grid-alt-screen g) 1 0)
              (agent-cursor-x a) (cl-side2:grid-cursor-x g)
              (agent-cursor-y a) (cl-side2:grid-cursor-y g)
              (agent-cursor-vis a) (cl-side2:grid-cursor-visible g))
        (unless is-snapshot
          (touch-agent-activity! a))
        ;; When sitting at live tail, invalidate cached scrollback so next scroll fetches fresh history
        (when (and (= (agent-sb-offset a) 0) (not (agent-sb-pending a)))
          (setf (agent-sb-rows a) nil))
        (if (eq (store-protocol store) :v2)
            (setf (agent-v2-grid a) g)
            (progn
              (when (or is-snapshot
                        (null (agent-screen-rows a))
                        (/= (length (agent-screen-rows a)) rows))
                (setf (agent-screen-rows a) (make-array (max 1 rows) :initial-element nil)))
              (let ((srows (agent-screen-rows a)))
                (dotimes (y rows)
                  (when (or is-snapshot (cl-side2:grid-row-dirty-p g y))
                    (setf (aref srows y) (%grid-row->runs g y)))))))
        (cl-side2:grid-clear-dirty g)))
    a))

(defun %update-transcript-turn (turn entry)
  ;; Keep the same object, including the reader's fold state.
  (let* ((name (cl-side2:chat-entry-tool-name entry))
         (status (cl-side2:chat-entry-status entry))
         (text (cl-side2:chat-entry-text entry))
         (detail (cl-side2:chat-entry-detail entry))
         (role (cond ((or (string-equal (cl-side2:chat-entry-role entry) "tool")
                          (string-equal (cl-side2:chat-entry-kind entry) "tool")
                          (plusp (length name))) "TOOL")
                     ((string-equal (cl-side2:chat-entry-role entry) "user") "USER")
                     (t "ASST")))
         (result (if (and (string= role "TOOL") (plusp (length text))) text
                     (if (plusp (length detail)) detail text))))
    (setf (transcript-turn-role turn) role
          (transcript-turn-summary turn)
          (cond ((zerop (length name)) text)
                ((and (plusp (length status)) (not (string-equal status "complete")))
                 (format nil "~A [~A]" name status))
                (t name))
          (transcript-turn-detail turn) (subseq result 0 (min 2000 (length result))))))

(defun %project-transcript-from-session! (store s)
  "Retain the latest 160 turns and revise only changed entries."
  (let ((a (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s))))
    (when a
      (let ((index (agent-tx-index a))
            (changes (cl-side2:session-transcript-changes s))
            (removed (cl-side2:session-transcript-removed-uids s))
            (reset (cl-side2:session-transcript-reset-p s)))
        (when (or changes removed reset) (incf (agent-tx-version a)))
        (when reset
          (setf (agent-tx-turns a) nil (agent-tx-partial a) nil)
          (clrhash index))
        (when (cl-side2:session-transcript-truncated-p s) (setf (agent-tx-partial a) t))
        (dolist (uid removed)
          (let ((turn (gethash uid index)))
            (when turn
              (remhash uid index)
              (setf (agent-tx-turns a) (delete turn (agent-tx-turns a) :count 1)))))
        (dolist (entry (last changes 160))
          (let* ((uid (cl-side2:chat-entry-uid entry))
                 (pos (cl-side2:chat-entry-display-pos entry))
                 (turn (gethash uid index)))
            (unless turn
              (setf turn (make-transcript-turn :uid uid :pos pos)
                    (gethash uid index) turn
                    (agent-tx-turns a) (merge 'list (agent-tx-turns a) (list turn) #'<
                                              :key #'transcript-turn-pos))
              (when (> (hash-table-count index) 160)
                (remhash (transcript-turn-uid (pop (agent-tx-turns a))) index)))
            (%update-transcript-turn turn entry)))
        (when (> (hash-table-count (cl-side2:session-transcript-entries s)) 160)
          (setf (agent-tx-partial a) t))))))

;;; ============================================================================
;;; Legacy v1 JSONL Transcript Parser (Claude Code, Codex, Antigravity)
;;; ============================================================================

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

;;; ============================================================================
;;; Pending Request Context Helpers & cl-side2 Event Projection Hook
;;; ============================================================================

(defun %pending-id (store raw-id)
  "Match a reply to the integer or decimal-string ID used on send."
  (cond ((gethash raw-id (store-pending-reqs store)) raw-id)
        ((integerp raw-id) (write-to-string raw-id))
        ((stringp raw-id) (ignore-errors (parse-integer raw-id)))))

(defun %pop-pending-ctx (store raw-id)
  (let* ((id (%pending-id store raw-id))
         (ht (store-pending-reqs store))
         (ctx (gethash id ht)))
    (when (equal id (store-transcript-request store))
      (setf (store-transcript-request store) nil))
    (remhash id ht)
    ctx))

(defun %release-missing-transcript (store)
  (let ((key (store-transcript-key store)))
    (when (and key (not (find-agent store (car key) (cdr key))))
      (release-transcript store))))

(defun %invalidate-snapshot (store operation host)
  ;; An in-flight list predates this lifecycle event. Let it finish, then
  ;; read once more so we also pick up unrelated sessions from that peer.
  (loop for ctx being the hash-values of (store-pending-reqs store)
        when (and (snapshot-read-p ctx)
                  (eq operation (snapshot-read-operation ctx))
                  (or (null (snapshot-read-peer ctx)) (equal host (snapshot-read-peer ctx))))
          do (setf (snapshot-read-stale ctx) t)))

(defun %apply-transcript-tail (store agent res)
  ;; The bridge restarts a truncated file at its recent tail. Otherwise
  ;; NEXT_OFFSET is the exclusive byte boundary of the returned range.
  (let* ((data (jget res "data" ""))
         (next (cl-side2:parse-u64-id (jget res "next_offset" 0)))
         (size (cl-side2:parse-u64-id (jget res "file_size" 0)))
         (offset (agent-tx-offset agent)))
    (cond ((truthy-json (jget res "truncated"))
           (setf (agent-tx-turns agent) nil)
           (clrhash (agent-tx-index agent)))
          ((<= next offset) (return-from %apply-transcript-tail nil))
          ((plusp offset)
           ;; An overlapping read may contain a prefix already displayed.
           (let* ((bytes (cl-side2:string-to-utf8-octets data))
                  (skip (- (length bytes) (- next offset))))
             (when (plusp skip)
               (setf data (sb-ext:octets-to-string bytes :start skip :external-format :utf-8))))))
    (setf (agent-tx-offset agent) next)
    (incf (agent-tx-version agent))
    (when (plusp (length data))
      (parse-jsonl-chunk agent data)
      (when (> size next) (send-transcript-tail store agent)))))

(defun %handle-projected-response! (store req-name raw-id res)
  (let ((ctx (%pop-pending-ctx store raw-id)))
    (when (eq ctx :retired) (return-from %handle-projected-response! nil))
    (when (and (snapshot-read-p ctx) (snapshot-read-stale ctx))
      (return-from %handle-projected-response!
        (%read-snapshot store (snapshot-read-operation ctx) (snapshot-read-peer ctx))))
    (cond
      ((member req-name '("question.answer" "prompt.answer") :test #'string=)
       (when (typep ctx 'side2-question)
         (let ((ids (store-answer-ids store)))
           (maphash (lambda (key id)
                      (declare (ignore id))
                      (when (equal (cdr key) (question-key ctx)) (remhash key ids)))
                    ids)))
       (setf (store-last-note store)
             (format nil "answered prompt (~A)" (or (and (hash-table-p res) (jget res "status")) "ok"))))
      ((string= req-name "terminal.rename")
       (let* ((res-sid (and (hash-table-p res) (jget res "session_id")))
              (res-sid-num (when res-sid (ignore-errors (cl-side2:parse-u64-id res-sid))))
              (res-host (or (and (hash-table-p res) (jget res "host"))
                            (and (typep ctx 'side2-agent) (agent-host ctx))
                            (store-server-host store)))
              (res-name (if (and (hash-table-p res) (stringp (jget res "name")))
                            (jget res "name")
                            ""))
              (a (or (and (typep ctx 'side2-agent) ctx)
                     (and (integerp res-sid-num) (find-agent store res-host res-sid-num)))))
         (when a
           (setf (agent-pane-name a) res-name
                 (agent-title a) (if (> (length res-name) 0) res-name (agent-tab-title a)))
           (let ((s (cl-side2:fleet-find-session (cl-side2:client-fleet (store-client store))
                                                 (agent-session-id a) :peer-id (agent-host a))))
             (when s (setf (cl-side2:session-pane-name s) res-name))))
         (setf (store-last-note store)
               (if (> (length res-name) 0)
                   (format nil "renamed #~D -> ~A" (or res-sid-num (and a (agent-session-id a)) 0) res-name)
                   (format nil "cleared name on #~D" (or res-sid-num (and a (agent-session-id a)) 0))))))
      ((string= req-name "tab.rename")
       (let* ((res-tid-raw (or (and (hash-table-p res) (jget res "tab_id"))
                               (and (consp ctx) (second ctx))))
              (res-tid (when res-tid-raw (ignore-errors (cl-side2:parse-u64-id res-tid-raw))))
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
       (let* ((res-spid-raw (or (and (hash-table-p res) (jget res "space_id"))
                                (and (consp ctx) (second ctx))))
              (res-spid (when res-spid-raw (ignore-errors (cl-side2:parse-u64-id res-spid-raw))))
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
      ((string= req-name "transcript.subscribe")
       (when (typep ctx 'side2-agent)
         (setf (store-subscription-id store)
               (cl-side2:parse-u64-id (jget res "subscription_id") :allow-nil t))))
      ((string= req-name "transcript.find")
       (when (and (typep ctx 'side2-agent) (hash-table-p res) (truthy-json (jget res "found")))
         (let ((path (jget res "path")))
           (setf (agent-tx-path ctx) path
                 (agent-tx-offset ctx) 0
                 (agent-tx-turns ctx) nil)
           (send-transcript-tail store ctx))))
      ((string= req-name "transcript.tail")
       (when (and (typep ctx 'side2-agent) (hash-table-p res))
         (%apply-transcript-tail store ctx res)))
      ((string= req-name "prompt.list")
       (%sync-questions-from-fleet! store)
       (sort-agents! store))
      ((or (string= req-name "inbox.list") (string= req-name "terminal.list"))
       (%sync-agents-from-fleet! store (or (jget res "peer_id") (jget res "host")
                                           (and (snapshot-read-p ctx) (snapshot-read-peer ctx)))))
      ((string= req-name "workspace.get")
       (%sync-spaces-from-fleet! store)
       (%project-tabs-from-fleet! store))
      ((string= req-name "space.create")
       (let* ((sp (and (hash-table-p res) (jget res "space")))
              (sp-host (or (and (hash-table-p sp) (jget sp "host"))
                           (and (hash-table-p res) (jget res "host"))
                           (store-server-host store)))
              (sp-id-raw (and (hash-table-p sp) (jget sp "space_id")))
              (sp-id (when sp-id-raw (ignore-errors (cl-side2:parse-u64-id sp-id-raw))))
              (sp-name (or (and (hash-table-p sp) (jget sp "name")) "")))
         (when (integerp sp-id)
           (setf (gethash (cons sp-host sp-id) (store-spaces store))
                 (make-instance 'side2-space
                                :host sp-host :space-id sp-id :name sp-name
                                :cwd (or (and (hash-table-p sp) (jget sp "cwd")) ""))))
         (setf (store-last-note store) (format nil "created space ~A @ ~A" sp-name sp-host))
         (send-terminal-list store sp-host)))
      ((string= req-name "tab.create")
       (let* ((sid (and (hash-table-p res) (jget res "session_id")))
              (thost (or (and (hash-table-p res) (jget res "host")) (store-server-host store))))
         (setf (store-last-note store) (format nil "created tab/shell #~A @ ~A" (or sid "?") thost))
         (send-terminal-list store thost)))
      ((string= req-name "tab.add_shell")
       (let* ((sid (and (hash-table-p res) (jget res "session_id")))
              (tid (or (and (hash-table-p res) (jget res "tab_id"))
                       (and (consp ctx) (cdr ctx))))
              (thost (or (and (hash-table-p res) (jget res "host"))
                         (and (consp ctx) (car ctx))
                         (store-server-host store))))
         (setf (store-last-note store) (format nil "added shell #~A to tab #~A @ ~A" (or sid "?") (or tid "?") thost))
         (send-terminal-list store thost)
         (send-workspace-get store thost)))
      ((string= req-name "tab.select_shell")
       (let* ((sid (or (and (hash-table-p res) (or (jget res "active_session_id") (jget res "session_id")))
                       (and (consp ctx) (third ctx))))
              (tid (or (and (hash-table-p res) (jget res "tab_id"))
                       (and (consp ctx) (second ctx)))))
         (setf (store-last-note store)
               (format nil "selected shell #~A in tab #~A" (or sid "?") (or tid "?")))))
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
                (req-start (or (fourth ctx) 0))
                (raw-total (jget res "total"))
                (raw-start (jget res "start_row"))
                (total (or (and raw-total (ignore-errors (cl-side2:parse-u64-id raw-total))) 0))
                (start-row (or (and raw-start (ignore-errors (cl-side2:parse-u64-id raw-start)))
                               req-start))
                (lines (or (jget res "lines") (jget res "rows")))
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
               (send-terminal-scrollback store a tail-start chunk nil)))))))
    (when (and (snapshot-read-p ctx) (snapshot-read-again ctx))
      (%read-snapshot store (snapshot-read-operation ctx) (snapshot-read-peer ctx)))
    (when (member req-name '("terminal.list" "inbox.list" "terminal.close" "tab.close" "space.delete")
                  :test #'equal)
      (%release-missing-transcript store))))

(defun %event-peer (store msg)
  (let ((data (cl-side2:event-payload msg)))
    (or (jget data "peer_id") (jget data "host")
        (jget msg "peer_id") (jget msg "host") (store-server-host store))))

(defun %on-cl-side2-event (store kind payload)
  "Event hook invoked by cl-side2:side2-client after each deterministic state reduction."
  (setf (%store-ctx-last-kind store) kind)
  (let* ((cl (store-client store))
         (fleet (cl-side2:client-fleet cl))
         (raw-msg (cl-side2:event-payload (%store-ctx-raw-msg store))))
    (case kind
      (:welcome
       ;; A fresh welcome replaces all sessions, including their streams.
       (release-transcript store)
       (maphash (lambda (id ctx)
                  (when (snapshot-read-p ctx)
                    (setf (gethash id (store-pending-reqs store)) :retired)))
                (store-pending-reqs store))
       (let* ((host (cl-side2:fleet-default-peer-id fleet))
              (hosts-vec (and (hash-table-p raw-msg) (jget raw-msg "hosts")))
              (fleet-p (or (> (hash-table-count (cl-side2:fleet-hosts fleet)) 1)
                           (and (vectorp hosts-vec) (plusp (length hosts-vec))))))
         (setf (store-server-host store) host
               (store-awaiting-welcome store) nil
               (store-protocol store) (cl-side2:client-protocol cl)
               (store-is-fleet store) fleet-p
               (store-agents store) nil
               (store-questions store) nil)
         (%sync-hosts-from-fleet! store)
         (when (> (length (store-hosts store)) 1)
           (setf (store-is-fleet store) t))
         (%sync-spaces-from-fleet! store)
         (%project-tabs-from-fleet! store)
         (%sync-agents-from-fleet! store)
         (setf (store-last-note store)
               (format nil "connected to ~A (~D agents, ~D prompts)"
                       host (length (store-agents store)) (length (store-questions store))))
         (when (eq (store-protocol store) :v2)
           (refresh-all-fleet-hosts! store))))

      (:workspace-updated
       (%invalidate-snapshot store #'cl-side2:get-workspace
                             (%event-peer store (%store-ctx-raw-msg store)))
       (%sync-spaces-from-fleet! store)
       (%project-tabs-from-fleet! store))

      ((:terminal-created :terminal-status :terminal-exited :terminal-detached)
       (when (eq kind :terminal-created)
         (%invalidate-snapshot store #'cl-side2:list-terminals (cl-side2:session-peer-id payload)))
       (%project-session->agent! store payload :raw-obj raw-msg)
       (sort-agents! store))

      (:terminal-removed
       (%invalidate-snapshot store #'cl-side2:list-terminals (cl-side2:session-peer-id payload))
       (let* ((s payload)
              (a (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s))))
         (when a
           (setf (store-agents store) (remove a (store-agents store))
                 (store-last-note store)
                 (format nil "removed #~D @ ~A" (agent-session-id a) (agent-host a))))
         (%release-missing-transcript store)
         (sort-agents! store)))

      (:terminal-frame
       (multiple-value-bind (s snap-p)
           (if (consp payload)
               (values (first payload) (second payload))
               (values payload
                       (and (hash-table-p raw-msg)
                            (or (string= (jget raw-msg "type" "") "terminal.snapshot")
                                (truthy-json (jget raw-msg "snapshot"))))))
         (unless (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s))
           (%project-session->agent! store s))
         (%project-grid-to-agent! store s :is-snapshot snap-p)))

      (:transcript-entries
       (%project-transcript-from-session! store payload))

      (:prompt-created
       (%sync-questions-from-fleet! store)
       (let* ((q payload)
              (a (find-agent store (cl-side2:question-peer-id q) (cl-side2:question-session-id q))))
         (when a
           (setf (agent-attention a) t
                 (agent-state a) "blocked")))
       (sort-agents! store))

      (:prompt-resolved
       (%sync-questions-from-fleet! store))

      (:fleet-updated
       (let ((prev-connected (mapcar #'host-id
                                     (remove-if-not #'%host-connected-p (store-hosts store)))))
         (when (> (hash-table-count (cl-side2:fleet-hosts fleet)) 1)
           (setf (store-is-fleet store) t))
         (%sync-hosts-from-fleet! store)
         (when (eq (store-protocol store) :v2)
           ;; Routine RTT/heartbeat fleet.updated broadcasts keep the same
           ;; connected peer set; only fan out snapshots for newly connected peers.
           (let ((newly-connected
                   (loop for h in (store-hosts store)
                         when (and (%host-connected-p h)
                                   (not (member (host-id h) prev-connected :test #'equal)))
                           collect (host-id h))))
             (when newly-connected
               (refresh-fleet-hosts! store newly-connected :coalesce))))))

      (:callback-error
       (setf (%store-ctx-last-error-p store) t
             (store-last-note store) "SIDE2 update failed. Refresh the view."))
      (:resync-required
       (setf (store-last-note store)
             (format nil "resync required (~A)" payload)))

      (:response
       (destructuring-bind (req-name raw-id res) payload
         (%handle-projected-response! store req-name raw-id res)))

      (:rpc-error
       (let* ((err payload)
              (req-name (cl-side2:side2-rpc-error-method err))
              (raw-id (cl-side2:side2-rpc-error-request-id err))
              (ctx (%pop-pending-ctx store raw-id)))
         (when (eq ctx :retired) (return-from %on-cl-side2-event nil))
         (setf (%store-ctx-last-error-p store) t)
         ;; Restore the optimistic dismissal only while this exact question
         ;; remains pending. A newer epoch may already have replaced it.
         (when (and (typep ctx 'side2-question)
                    (cl-side2:fleet-find-question fleet (question-prompt-id ctx)
                                                 (question-prompt-epoch ctx)
                                                 :peer-id (question-host ctx)))
           (%sync-questions-from-fleet! store)
           (let ((agent (find-agent store (question-host ctx) (question-session-id ctx))))
             (when agent
               (setf (agent-attention agent) t (agent-state agent) "blocked")
               (sort-agents! store))))
         (when (and (string= req-name "terminal.scrollback") (consp ctx) (typep (first ctx) 'side2-agent))
           (setf (agent-sb-pending (first ctx)) nil))
         (setf (store-last-note store)
               (format nil "~A error: ~A" req-name (cl-side2:side2-rpc-error-message err)))))

      (:disconnected
       ;; Clear any pending scrollback flags so UI never wedges on "loading..."
       (maphash (lambda (k ctx)
                  (declare (ignore k))
                  (when (and (consp ctx) (typep (first ctx) 'side2-agent))
                    (setf (agent-sb-pending (first ctx)) nil)))
                (store-pending-reqs store))
       (clrhash (store-pending-reqs store))
       (setf (store-attached-key store) nil (store-transcript-key store) nil
             (store-subscription-id store) nil (store-transcript-request store) nil
             (store-awaiting-welcome store) t
             (store-last-note store) (format nil "disconnected: ~A" payload)))

      (:unknown-event
       (when (consp payload)
         (let ((ev (car payload))
               (data (cdr payload)))
           (when (and (stringp ev) (member ev '("notification" "bell") :test #'string=) (hash-table-p data))
             (setf (store-last-note store)
                   (format nil "~A: ~A" (or (jget data "title") "bell") (or (jget data "body") ""))))))))))

;;; ============================================================================
;;; Public Message Entrypoints (Raw Text, Decoded Hash-Table, Binary S2F2)
;;; ============================================================================

(defun parse-agent-from-summary (store obj default-host)
  "Upsert one terminal summary object OBJ into STORE via cl-side2 and return the side2-agent."
  (let* ((cl (store-client store))
         (fleet (cl-side2:client-fleet cl))
         (host (or (jget obj "host") (jget obj "peer_id") default-host (store-server-host store)))
         (s (cl-side2::%upsert-session fleet obj host)))
    (%project-session->agent! store s :raw-obj obj)))

(defun apply-terminal-frame! (store msg is-snapshot)
  "Apply a JSON terminal.snapshot / terminal.diff hash-table MSG via cl-side2 grid + CADRLET projection."
  (let* ((cl (store-client store))
         (fleet (cl-side2:client-fleet cl))
         (host (or (jget msg "host") (jget msg "peer_id") (store-server-host store)))
         (sid (cl-side2:parse-u64-id (jget msg "session_id" 0)))
         (a (find-agent store host sid)))
    (when a
      (let ((s (or (cl-side2:fleet-find-session fleet sid :peer-id host)
                   (cl-side2::%upsert-session fleet (jhash "peer_id" host "session_id" sid) host))))
        (cl-side2:apply-json-terminal-frame (cl-side2:session-grid s) msg :is-snapshot is-snapshot)
        (setf (cl-side2:session-cols s) (cl-side2:grid-cols (cl-side2:session-grid s))
              (cl-side2:session-rows s) (cl-side2:grid-rows (cl-side2:session-grid s))
              (cl-side2:session-generation s) (cl-side2:grid-generation (cl-side2:session-grid s)))
        (%project-grid-to-agent! store s :is-snapshot is-snapshot)))))

(defun %current-transcript-push-p (store msg)
  ;; Tagged streams can reuse epochs and UIDs after reopening. Older
  ;; producers omit subscription_id and rely on the shared epoch reducer.
  (let* ((data (cl-side2:event-payload msg))
         (sub (jget data "subscription_id"))
         (key (store-transcript-key store)))
    (or (null sub)
        (and key (eql (cl-side2:parse-u64-id sub) (store-subscription-id store))
             (equal (car key) (%event-peer store msg))
             (eql (cdr key) (cl-side2:parse-u64-id (jget data "session_id") :allow-nil t))))))

(defun handle-side2-message (store msg)
  "Project a single decoded message while the shared client applies it."
  (let* ((decoded (if (stringp msg) (json-parse msg) msg))
         (type (jget decoded "type"))
         (id (jget decoded "id")))
    ;; cl-side2 reduces a reply BEFORE notifying the UI. Complete a superseded
    ;; read with its original envelope, withholding the obsolete snapshot from
    ;; both the fleet and the view. Keep generation and correlation checks.
    (when (equal type "response")
      (let ((ctx (gethash (%pending-id store id) (store-pending-reqs store))))
        (when (or (eq :retired ctx) (and (snapshot-read-p ctx) (snapshot-read-stale ctx)))
          (setf decoded (jhash "type" type "id" id "ok" (jget decoded "ok")
                               "conn_generation" (jget decoded "conn_generation"))))))
    (when (and (equal (if (equal type "event") (jget decoded "event") type) "transcript.entries")
               (not (%current-transcript-push-p store decoded)))
      (return-from handle-side2-message (values nil nil)))
    (setf (%store-ctx-raw-msg store) decoded
          (%store-ctx-last-kind store) nil
          (%store-ctx-last-error-p store) nil)
    (unwind-protect
         (progn
           (cl-side2:client-handle-message (store-client store) decoded)
           (values (%store-ctx-last-kind store) (%store-ctx-last-error-p store)))
      (setf (%store-ctx-raw-msg store) nil))))

(defun handle-side2-raw-message (store raw-text)
  "Reduce a text message once and return the event kind and error flag."
  (handle-side2-message store raw-text))

(defun handle-side2-binary-frame (store octets)
  "Reduce one side2.v2 S2F2 binary WebSocket frame through cl-side2:side2-client."
  (setf (%store-ctx-raw-msg store) nil
        (%store-ctx-last-kind store) nil
        (%store-ctx-last-error-p store) nil)
  (cl-side2:client-handle-binary-frame (store-client store) octets))

;;; ============================================================================
;;; UI context stays here. cl-side2 owns encoding, request ids and replay policy.
(defun %request (store context operation &rest args)
  (flet ((reject (kind text)
           (setf (store-send-problem store) text (store-last-note store) text)
           (values nil kind)))
    (handler-case
        (let ((client (%sync-store-client-transport! store)))
          (unless (and client (cl-side2:client-transport client) (cl-side2:client-connected-p client))
            (return-from %request (reject :offline "Disconnected. Request was not sent.")))
          (let ((id (apply operation client args)))
            (setf (store-next-req-id store) (cl-side2:client-next-req-id client))
            (when (and id context) (setf (gethash id (store-pending-reqs store)) context))
            id))
      (cl-side2:side2-backpressure-error ()
        (reject :full "Send queue full. Request was not sent."))
      (cl-side2:side2-rpc-error (e)
        (if (eq (cl-side2:side2-rpc-error-outcome e) :not-sent)
            (reject :rejected "Request was not sent.")
            (reject :unknown "Delivery uncertain. Check the terminal before retrying.")))
      (side2-error ()
        (reject :unknown "Transport error. Check the terminal before retrying.")))))

(defun %agent-peer (store agent)
  (when (store-is-fleet store) (agent-host agent)))

(defun %clean-field (string)
  (let ((clean (string-trim '(#\Space #\Tab #\Return #\Newline) (or string ""))))
    (when (plusp (length clean)) clean)))

(defun send-question-answer (store question option-index
                             &key selected-indices custom-text answers cancel)
  "Submit a Prompt v1/v2 answer or cancellation for QUESTION.
When OPTION-INDEX is a non-negative integer, sends single-select :option-index.
Supports Prompt V2 :selected-indices, :custom-text, batched :answers, and :cancel."
  (let* ((eff-cancel (or cancel (and (integerp option-index) (minusp option-index))))
         (eff-opt (when (and (integerp option-index) (>= option-index 0)) option-index))
         (dedup-sig (list eff-opt selected-indices custom-text answers eff-cancel)))
    (when (and (member question (store-questions store))
               (not (question-pending-p store question))
               (%request store question #'cl-side2:answer-question
                         (question-prompt-id question) (question-prompt-epoch question)
                         :option-index eff-opt
                         :selected-indices selected-indices
                         :custom-text custom-text
                         :answers answers
                         :cancel eff-cancel
                         :request-id
                         (when (eq (store-protocol store) :v2)
                           (let* ((ids (store-answer-ids store))
                                  (key (cons dedup-sig (question-key question))))
                             (or (gethash key ids)
                                 (setf (gethash key ids)
                                       (format nil "cad-~36R-~36R" (get-universal-time)
                                               (random (ash 1 96)))))))
                         :peer-id (when (store-is-fleet store) (question-host question))))
      ;; Optimistically clear local question card
      (setf (store-questions store) (remove question (store-questions store)))
      (let ((a (find-agent store (question-host question) (question-session-id question))))
        (when a
          (setf (agent-attention a) nil
                (agent-state a) "working")))
      t)))

(defun send-terminal-attach (store agent cols rows &optional (policy (store-sizing-policy store)))
  (when agent
    (let ((prev (store-attached-key store)))
      (when (and prev (not (equal prev (agent-key agent))))
        (let ((old (find-agent store (car prev) (cdr prev))))
          (when old (send-terminal-detach store old)))))
    (let ((id (%request store agent #'cl-side2:attach-terminal (agent-session-id agent)
                        :sizing-policy policy :binary-frames-p t
                        :cols (when (equal policy "follow-active") cols)
                        :rows (when (equal policy "follow-active") rows)
                        :peer-id (%agent-peer store agent))))
      (unless id (return-from send-terminal-attach nil))
      (setf (store-attached-key store) (agent-key agent)
            (store-sizing-policy store) policy
            (agent-unread agent) nil
            (agent-attention agent) nil
            (agent-sb-offset agent) 0
            (agent-sb-rows agent) nil
            (agent-sb-pending agent) nil)
      (cl-side2:client-clear-local-flags (store-client store)
                                         (agent-session-id agent)
                                         :peer-id (agent-host agent))
      (touch-agent-activity! agent)
      id)))

(defun send-terminal-detach (store agent)
  (when agent
    (%request store nil #'cl-side2:detach-terminal (agent-session-id agent)
              :peer-id (%agent-peer store agent))))

(defun send-terminal-scrollback (store agent start-row &optional (max-rows 240) want-tail)
  (when agent
    (let ((sr (max 0 start-row)) (mr (max 1 (min 512 max-rows))))
      (let ((id (%request store (list agent want-tail mr sr) #'cl-side2:read-scrollback
                          (agent-session-id agent) :start-row sr :max-rows mr
                          :peer-id (%agent-peer store agent))))
        (setf (agent-sb-pending agent) (not (null id)))
        id))))

(defun send-terminal-input (store agent text)
  (when (and agent (plusp (length text)))
    (touch-agent-activity! agent)
    (%request store nil #'cl-side2:send-input (agent-session-id agent) text
              :peer-id (%agent-peer store agent))))

(defun send-terminal-key (store agent key-name &optional mods)
  (when agent
    (touch-agent-activity! agent)
    (%request store nil #'cl-side2:send-key (agent-session-id agent) key-name
              :mods mods :peer-id (%agent-peer store agent))))

(defun send-terminal-resize (store agent cols rows)
  (when (and agent (equal (store-sizing-policy store) "follow-active"))
    (%request store nil #'cl-side2:resize-terminal (agent-session-id agent) cols rows
              :peer-id (%agent-peer store agent))))

(defun release-transcript (store)
  (let ((key (store-transcript-key store))
        (pending (store-transcript-request store)))
    (when key
      (when (and (eq (store-protocol store) :v2)
                 (cl-side2:client-connected-p (store-client store)))
        (unless (%request store nil #'cl-side2:unsubscribe-transcript (cdr key)
                          :peer-id (when (store-is-fleet store) (car key)))
          (return-from release-transcript nil)))
      (when pending (setf (gethash pending (store-pending-reqs store)) :retired))
      (setf (store-transcript-request store) nil
            (store-subscription-id store) nil
            (store-transcript-key store) nil))))

(defun %transcript-request (store agent operation &rest args)
  ;; Only one foreground read may own the next cursor, including during
  ;; automatic v1 catch-up or while an asynchronous v2 lookup is pending.
  (when (and agent (not (store-awaiting-welcome store)))
    (let ((key (agent-key agent)))
      (unless (equal key (store-transcript-key store))
        (release-transcript store)
        (when (store-transcript-key store) (return-from %transcript-request nil)))
      (unless (store-transcript-request store)
        (let ((id (apply #'%request store agent operation args)))
          (when id
            (setf (store-transcript-key store) key
                  (store-transcript-request store) id)))))))

(defun send-transcript-find (store agent)
  (when agent
    (let ((id (agent-session-id agent)) (peer (%agent-peer store agent)))
      (if (eq (store-protocol store) :v2)
          ;; Reopening a closed view needs a snapshot even if the daemon
          ;; reused the same numeric epoch for a new stream.
          (let ((s (and (store-subscription-id store)
                        (equal (agent-key agent) (store-transcript-key store))
                        (cl-side2:fleet-find-session (cl-side2:client-fleet (store-client store))
                                                     id :peer-id (agent-host agent)))))
            (%transcript-request store agent #'cl-side2:subscribe-transcript id :peer-id peer
                                 :epoch (and s (cl-side2:session-transcript-epoch s))
                                 :cursor (and s (cl-side2:session-transcript-cursor s))))
          (%transcript-request store agent #'cl-side2:find-transcript id :peer-id peer)))))

(defun send-transcript-tail (store agent)
  (when (and agent (agent-tx-path agent))
    (%transcript-request store agent #'cl-side2:tail-transcript
                         (agent-tx-path agent) (agent-tx-offset agent)
                         :peer-id (%agent-peer store agent))))

(defun send-space-create (store host name &key cwd (template "shell"))
  (when (%clean-field name)
    (%request store nil #'cl-side2:create-space (%clean-field name)
              :cwd (%clean-field cwd) :template (%clean-field template)
              :peer-id (when (store-is-fleet store) host))))

(defun send-tab-create (store space-id template &key host cwd title)
  (%request store nil #'cl-side2:create-shell-tab space-id :template (or template "shell")
            :cwd (%clean-field cwd) :title (%clean-field title)
            :peer-id (when (store-is-fleet store) host)))

(defun %host-connected-p (h)
  "True when side2-host H is online/connected (not offline/disconnected/error)."
  (let ((st (string-downcase (or (host-status h) ""))))
    (and (> (length (host-id h)) 0)
         (not (member st '("offline" "disconnected" "error" "unreachable" "dead")
                      :test #'string=)))))


(defun %read-snapshot (store operation host &optional coalesce)
  "Bound automatic refreshes to one pending request and one follow-up per peer and method."
  (let* ((pending (store-pending-reqs store))
         (peer (or host (when (eq (store-protocol store) :v2) (store-server-host store))))
         (old (loop for id being the hash-keys of pending using (hash-value ctx)
                    when (and (snapshot-read-p ctx)
                              (eq operation (snapshot-read-operation ctx))
                              (equal peer (snapshot-read-peer ctx)))
                      return id)))
    (if (and old coalesce)
        (progn (setf (snapshot-read-again (gethash old pending)) t) old)
        (let ((id (%request store (make-snapshot-read :operation operation :peer peer)
                            operation :peer-id host)))
          ;; An explicit refresh supersedes an older in-flight snapshot only
          ;; after the replacement was actually queued.
          (when (and id old) (setf (gethash old pending) :retired))
          id))))

(defun send-workspace-get (store &optional host)
  (%read-snapshot store #'cl-side2:get-workspace host))

(defun send-terminal-list (store &optional host)
  (%read-snapshot store #'cl-side2:list-terminals host))

(defun refresh-fleet-hosts! (store peer-ids &optional coalesce)
  "Refresh only the named v2 PEER-IDS (or whole inbox in v1)."
  (let ((cl (%sync-store-client-transport! store)))
    (when (and cl (cl-side2:client-transport cl) (cl-side2:client-connected-p cl))
      (if (eq (store-protocol store) :v2)
          (dolist (pid peer-ids)
            (%read-snapshot store #'cl-side2:get-workspace pid coalesce)
            (%read-snapshot store #'cl-side2:list-terminals pid coalesce)
            (%read-snapshot store #'cl-side2:list-prompts pid coalesce))
          (progn
            (send-terminal-list store)
            (send-workspace-get store))))))

(defun refresh-all-fleet-hosts! (store &optional coalesce)
  "Refresh connected peers individually in v2 and the whole inbox in v1."
  (let ((hosts (remove-if-not #'%host-connected-p (store-hosts store))))
    (refresh-fleet-hosts! store
                          (if hosts (mapcar #'host-id hosts) (list (store-server-host store)))
                          coalesce)))

(defun tab-shells-for (store host tab-id)
  "Return the flat list of CL-SIDE2:SIDE2-PANE shells for (HOST, TAB-ID), or NIL."
  (when (integerp tab-id)
    (let* ((fleet (cl-side2:client-fleet (store-client store)))
           (tab (cl-side2:fleet-find-tab fleet tab-id :peer-id (or host (store-server-host store)))))
      (when tab
        (cl-side2:tab-shells tab)))))

(defun tab-active-session-id-for (store host tab-id)
  "Return active session ID for (HOST, TAB-ID) from cl-side2 fleet, or NIL."
  (when (integerp tab-id)
    (let* ((fleet (cl-side2:client-fleet (store-client store)))
           (tab (cl-side2:fleet-find-tab fleet tab-id :peer-id (or host (store-server-host store)))))
      (when tab
        (cl-side2:tab-active-session-id tab)))))


(defun send-tab-add-shell (store tab-id &key host name cwd command cols rows)
  (when (integerp tab-id)
    (let ((h (or host (store-server-host store))))
      (%request store (cons h tab-id) #'cl-side2:add-shell tab-id
                :peer-id (if (store-is-fleet store) h host)
                :name (%clean-field name) :cwd (%clean-field cwd) :command (%clean-field command)
                :cols cols :rows rows))))

(defun send-tab-select-shell (store tab-id &key host session-id index)
  (when (integerp tab-id)
    (let ((h (or host (store-server-host store))))
      ;; Optimistically update local cl-side2 tab state
      (let* ((fleet (cl-side2:client-fleet (store-client store)))
             (tab (cl-side2:fleet-find-tab fleet tab-id :peer-id h)))
        (when tab
          (when (integerp session-id)
            (setf (cl-side2:tab-active-session-id tab) session-id))
          (when (integerp index)
            (setf (cl-side2:tab-active-shell-index tab) index))))

      (%request store (list h tab-id session-id) #'cl-side2:select-shell tab-id
                :peer-id (if (store-is-fleet store) h host) :session-id session-id :index index))))

(defun send-terminal-close (store agent)
  (when agent
    (%request store agent #'cl-side2:close-terminal (agent-session-id agent)
              :peer-id (%agent-peer store agent))))

(defun send-tab-close (store host tab-id)
  (when (integerp tab-id)
    (%request store (cons (or host (store-server-host store)) tab-id)
              #'cl-side2:close-tab tab-id :peer-id (when (store-is-fleet store) host))))

(defun send-space-delete (store host space-id)
  (when (integerp space-id)
    (%request store (cons (or host (store-server-host store)) space-id)
              #'cl-side2:delete-space space-id :peer-id (when (store-is-fleet store) host))))

(defun send-terminal-clear-flags (store agent)
  (when agent
    (setf (agent-attention agent) nil (agent-unread agent) nil)
    (cl-side2:client-clear-local-flags (store-client store) (agent-session-id agent)
                                       :peer-id (agent-host agent))
    (%request store agent #'cl-side2:clear-flags (agent-session-id agent)
              :peer-id (%agent-peer store agent))))

(defun side2-rename-terminal (store agent new-name)
  "Send terminal.rename for AGENT (empty string or :clear clears custom name)."
  (when agent
    (let* ((clean-name (cond
                         ((or (null new-name) (eq new-name :clear)) "")
                         ((stringp new-name) (string-trim '(#\Space #\Tab #\Return #\Newline) new-name))
                         (t (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-name)))))
           (host (agent-host agent)))
      (setf (agent-pane-name agent) clean-name
            (agent-title agent) (if (> (length clean-name) 0)
                                    clean-name
                                    (agent-tab-title agent))
            (store-last-note store)
            (if (> (length clean-name) 0)
                (format nil "renamed #~D -> ~A" (agent-session-id agent) clean-name)
                (format nil "cleared name on #~D" (agent-session-id agent))))
      (%request store agent #'cl-side2:rename-terminal (agent-session-id agent) clean-name
                :peer-id host))))

(defun side2-rename-tab (store host tab-id new-title)
  "Rename a Tab via tab.rename (preserving panes/labels in side2d)."
  (let* ((clean (if (stringp new-title)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) new-title)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-title))))
         (h (or host (store-server-host store))))
    (when (and (integerp tab-id) (> (length clean) 0))
        (dolist (a (store-agents store))
          (when (and (string= (agent-host a) h) (eql (agent-tab-id a) tab-id))
            (setf (agent-tab-title a) clean)
            (when (zerop (length (agent-pane-name a)))
              (setf (agent-title a) clean))))
        (setf (store-last-note store) (format nil "renamed tab #~D -> ~A" tab-id clean))
        (%request store (list h tab-id clean) #'cl-side2:rename-tab tab-id clean :peer-id h))))

(defun side2-rename-space (store host space-id new-name)
  "Rename a Space via space.rename (preserving cwd/labels in side2d)."
  (let* ((clean (if (stringp new-name)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) new-name)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-name))))
         (h (or host (store-server-host store))))
    (when (and (integerp space-id) (> (length clean) 0))
        (let ((sp (gethash (cons h space-id) (store-spaces store))))
          (when sp (setf (space-name sp) clean)))
        (dolist (a (store-agents store))
          (when (and (string= (agent-host a) h) (eql (agent-space-id a) space-id))
            (setf (agent-space-name a) clean)))
        (setf (store-last-note store) (format nil "renamed space #~D -> ~A" space-id clean))
        (%request store (list h space-id clean) #'cl-side2:rename-space space-id clean :peer-id h))))

;;; ============================================================================
;;; Demo / Offline Seed Data (used when launched with --demo)
;;; ============================================================================

(defun seed-demo-store (store)
  (setf (store-server-host store) "workstation-01"
        (store-hosts store)
        (list (make-instance 'side2-host :id "workstation-01" :url "wss://side2.example.org:8782/v1" :status "online")
              (make-instance 'side2-host :id "worker02"       :url "wss://peer.example.org:8782/v1"  :status "online")))
  (let ((a1 (make-instance 'side2-agent
                           :host "workstation-01" :session-id 101 :space-id 1 :tab-id 11 :space-name "lilac-os"
                           :title "claude" :tab-title "claude" :harness "claude" :state "blocked" :attention t
                           :cols 160 :rows 48
                           :tx-turns (list
                                      (make-transcript-turn :role "USER" :summary "Verify image/hardware dependencies and build next smoke.")
                                      (make-transcript-turn :role "TOOL" :summary "make test-unit -> 430/430 PASS (1.84s)" :detail "All unit tests and LDD_MISSING=0 checks green.")
                                      (make-transcript-turn :role "ASST" :summary "All checks green. Ready for serial smoke or full hardware USB image?"))))
        (a2 (make-instance 'side2-agent
                           :host "workstation-01" :session-id 102 :space-id 2 :tab-id 12 :space-name "cadrlet"
                           :title "agy" :tab-title "agy" :harness "agy" :state "working" :cols 128 :rows 37
                           :tx-turns (list
                                      (make-transcript-turn :role "ASST" :summary "Running cl-side2 pure-CL client on Alpine x86."))))
        (a3 (make-instance 'side2-agent
                           :host "worker02" :session-id 201 :space-id 3 :tab-id 21 :space-name "switchyard"
                           :title "codex" :tab-title "codex" :harness "codex" :state "idle" :cols 140 :rows 40)))
    (setf (gethash '("workstation-01" . 1) (store-spaces store))
          (make-instance 'side2-space :host "workstation-01" :space-id 1 :name "lilac-os" :cwd "~/Repos/lilac/lilac-os")
          (gethash '("workstation-01" . 2) (store-spaces store))
          (make-instance 'side2-space :host "workstation-01" :space-id 2 :name "cadrlet" :cwd "~/Repos/lilac/cadrlet")
          (gethash '("worker02" . 3) (store-spaces store))
          (make-instance 'side2-space :host "worker02" :space-id 3 :name "switchyard" :cwd "~/Repos/switchyard-public"))
    (setf (agent-screen-rows a1)
          (vector
           (list (jhash "t" "╭─ claude @ workstation-01 :: ~/Repos/lilac/lilac-os (main)" "fg" 8))
           nil
           (list (jhash "t" "● Bash(make test-unit)" "fg" 6))
           (list (jhash "t" "  ⎿  430/430 unit tests PASSED · LDD_MISSING=0" "fg" 2))
           nil
           (list (jhash "t" "▲ Waiting on side2_ask_user: Run smoke-qemu-serial or full image/hardware?" "fg" 3))))
    (setf (store-agents store) (list a1 a2 a3)
          (store-questions store)
          (list (make-instance 'side2-question
                               :host "workstation-01" :prompt-id 9 :prompt-epoch 14 :session-id 101
                               :text "Ready to run smoke-qemu-serial first or build full image/hardware?"
                               :options (list "Run smoke-qemu-serial first (Recommended)"
                                              "Build full image/hardware right now"
                                              "Skip image build; unit tests only")))
          (store-last-note store) "demo mode (pass --url wss://HOST:8782/v1 --token-file PATH for live side2d)")))
