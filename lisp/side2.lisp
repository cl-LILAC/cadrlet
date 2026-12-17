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
   (agents      :initarg :agents      :initform nil :accessor store-agents)
   (questions   :initarg :questions   :initform nil :accessor store-questions)
   (next-req-id :initarg :next-req-id :initform 1   :accessor store-next-req-id)
   (pending-reqs :initarg :pending-reqs :initform (make-hash-table :test #'equal) :accessor store-pending-reqs)
   (attached-key :initarg :attached-key :initform nil :accessor store-attached-key)
   (sizing-policy :initarg :sizing-policy :initform "desktop-primary" :accessor store-sizing-policy)
   (last-note   :initarg :last-note   :initform "" :accessor store-last-note)
   ;; Transient reduction context (never persisted across frames)
   (ctx-raw-msg :initform nil :accessor %store-ctx-raw-msg)
   (ctx-raw-text :initform nil :accessor %store-ctx-raw-text)
   (ctx-last-kind :initform nil :accessor %store-ctx-last-kind)
   (ctx-last-error-p :initform nil :accessor %store-ctx-last-error-p)))

(declaim (ftype (function (t t) t) send-transcript-tail send-terminal-detach)
         (ftype (function (t &optional t) t) send-workspace-get send-terminal-list)
         (ftype (function (t) t) refresh-all-fleet-hosts!)
         (ftype (function (t t t &optional t) t) send-side2-req)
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
  (let ((cl (%sync-store-client-transport! store)))
    (when cl
      (cl-side2:backoff-note-connected (cl-side2::client-backoff cl) now-ms))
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
                  (format nil "ws://~A:~D~A"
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
                 :options (copy-list (cl-side2:question-options q))))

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

(defun %sync-questions-from-fleet! (store)
  (let ((fleet (cl-side2:client-fleet (store-client store))))
    (setf (store-questions store)
          (loop for q in (cl-side2:fleet-list-questions fleet)
                collect (%project-question store q)))))

(defun %project-session->agent! (store s &key raw-obj)
  "Project cl-side2:side2-session S into CADRLET's side2-agent list (creating or updating in-place)."
  (let* ((host (cl-side2:session-peer-id s))
         (sid (cl-side2:session-id s))
         (existing (find-agent store host sid))
         (prev-state (when existing (agent-state existing)))
         (prev-gen (if existing (agent-generation existing) 0))
         (prev-att (when existing (agent-attention existing)))
         (prev-unr (when existing (agent-unread existing)))
         (a (or existing (make-instance 'side2-agent :host host :session-id sid)))
         (saw-unread (cond
                       ((hash-table-p raw-obj) (nth-value 1 (gethash "unread" raw-obj)))
                       ((stringp (%store-ctx-raw-text store))
                        (not (null (search "\"unread\"" (%store-ctx-raw-text store)))))
                       (t nil))))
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
      (setf (store-agents store) (append (store-agents store) (list a))))
    a))

(defun %project-tabs-from-fleet! (store &optional peer-id)
  "Propagate tab_id, space_id, tab_title, pane_name (including explicit/absent clear) from cl-side2 fleet tabs."
  (let ((fleet (cl-side2:client-fleet (store-client store))))
    (dolist (tab (cl-side2:fleet-list-tabs fleet :peer-id peer-id))
      (let ((tab-host (%resolve-peer-id store (cl-side2:tab-peer-id tab)))
            (tab-id (cl-side2:tab-id tab))
            (space-id (cl-side2:tab-space-id tab))
            (tab-title (cl-side2:tab-title tab)))
        (dolist (pane (cl-side2:tab-shells tab))
          (let ((kind (cl-side2:pane-kind pane))
                (sid (cl-side2:pane-session-id pane)))
            (when (and (integerp sid)
                       (or (null kind) (string= kind "") (string= kind "terminal")))
              (let ((a (find-agent store tab-host sid))
                    (s (cl-side2:fleet-find-session fleet sid :peer-id tab-host)))
                (when a
                  (when (and (integerp tab-id) (> tab-id 0))
                    (setf (agent-tab-id a) tab-id))
                  (when (and (integerp space-id) (> space-id 0))
                    (setf (agent-space-id a) space-id)
                    (let ((sn (space-name-for store (agent-host a) space-id)))
                      (when (> (length sn) 0)
                        (setf (agent-space-name a) sn))))
                  (let ((pn (cl-side2:pane-name pane))
                        (h (cl-side2:pane-harness pane)))
                    (when (and (stringp h) (> (length h) 0))
                      (setf (agent-harness a) h))
                    (when (stringp tab-title)
                      (setf (agent-tab-title a) tab-title))
                    (setf (agent-pane-name a) pn
                          (agent-title a) (if (> (length pn) 0) pn (agent-tab-title a)))
                    (when s
                      (setf (cl-side2:session-pane-name s) pn
                            (cl-side2:session-tab-title s) (agent-tab-title a)))))))))))))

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

(defun %project-transcript-from-session! (store s)
  "Project cl-side2 v2 TranscriptStream entries into CADRLET's agent-tx-turns."
  (let ((a (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s))))
    (when a
      (let* ((entries (cl-side2:session-transcript-list s))
             (turns
               (loop for e in entries
                     for role-raw = (cl-side2:chat-entry-role e)
                     for kind-raw = (cl-side2:chat-entry-kind e)
                     for role = (cond
                                  ((or (string-equal role-raw "tool")
                                       (string-equal kind-raw "tool")
                                       (> (length (cl-side2:chat-entry-tool-name e)) 0))
                                   "TOOL")
                                  ((string-equal role-raw "user") "USER")
                                  (t "ASST"))
                     for summary = (if (string= role "TOOL")
                                       (let ((tn (cl-side2:chat-entry-tool-name e))
                                             (st (cl-side2:chat-entry-status e)))
                                         (if (> (length tn) 0)
                                             (if (and (stringp st) (> (length st) 0)
                                                      (not (string-equal st "complete")))
                                                 (format nil "~A [~A]" tn st)
                                                 tn)
                                             (cl-side2:chat-entry-text e)))
                                       (cl-side2:chat-entry-text e))
                     for detail = (if (> (length (cl-side2:chat-entry-detail e)) 0)
                                      (cl-side2:chat-entry-detail e)
                                      (cl-side2:chat-entry-text e))
                     collect (make-transcript-turn
                              :role role
                              :summary summary
                              :detail (subseq detail 0 (min 2000 (length detail)))
                              :open nil))))
        (setf (agent-tx-turns a)
              (if (> (length turns) 160)
                  (subseq turns (- (length turns) 160))
                  turns))))))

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

(defun %pop-pending-ctx (store raw-id)
  "Look up and remove CADRLET request context for RAW-ID (matching integer or decimal-string IDs)."
  (when raw-id
    (let ((ht (store-pending-reqs store)))
      (multiple-value-bind (v found) (gethash raw-id ht)
        (when found
          (remhash raw-id ht)
          (return-from %pop-pending-ctx v)))
      (let ((alt (cond
                   ((integerp raw-id) (format nil "~D" raw-id))
                   ((stringp raw-id) (ignore-errors (parse-integer raw-id)))
                   (t nil))))
        (when alt
          (multiple-value-bind (v found) (gethash alt ht)
            (when found
              (remhash alt ht)
              (return-from %pop-pending-ctx v)))))))
  nil)

(defun %handle-projected-response! (store req-name raw-id res)
  (let ((ctx (%pop-pending-ctx store raw-id)))
    (cond
      ((string= req-name "question.answer")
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
      ((string= req-name "transcript.find")
       (when (and (typep ctx 'side2-agent) (hash-table-p res) (truthy-json (jget res "found")))
         (let ((path (jget res "path")))
           (setf (agent-tx-path ctx) path
                 (agent-tx-offset ctx) 0
                 (agent-tx-turns ctx) nil)
           (send-transcript-tail store ctx))))
      ((string= req-name "transcript.tail")
       (when (and (typep ctx 'side2-agent) (hash-table-p res))
         (let ((data (jget res "data" ""))
               (next-off (jget res "next_offset" 0))
               (fsize (jget res "file_size" 0)))
           (setf (agent-tx-offset ctx) next-off)
           (when (> (length data) 0)
             (parse-jsonl-chunk ctx data))
           ;; Keep catching up automatically if more bytes remain in transcript
           (when (and (> fsize next-off) (> (length data) 0))
             (send-transcript-tail store ctx)))))
      ((or (string= req-name "inbox.list") (string= req-name "terminal.list"))
       (let* ((fleet (cl-side2:client-fleet (store-client store)))
              (seen (make-hash-table :test #'equal)))
         (dolist (s (cl-side2:fleet-list-sessions fleet))
           (let ((a (%project-session->agent! store s)))
             (setf (gethash (agent-key a) seen) t)))
         (setf (store-agents store)
               (remove-if-not (lambda (a) (gethash (agent-key a) seen))
                              (store-agents store)))
         (%sync-questions-from-fleet! store)
         (sort-agents! store)))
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
               (send-terminal-scrollback store a tail-start chunk nil)))))))))

(defun %on-cl-side2-event (store kind payload)
  "Event hook invoked by cl-side2:side2-client after each deterministic state reduction."
  (setf (%store-ctx-last-kind store) kind)
  (let* ((cl (store-client store))
         (fleet (cl-side2:client-fleet cl))
         (raw-msg (%store-ctx-raw-msg store)))
    (case kind
      (:welcome
       (let* ((host (cl-side2:fleet-default-peer-id fleet))
              (hosts-vec (and (hash-table-p raw-msg) (jget raw-msg "hosts")))
              (fleet-p (cond
                         ((> (hash-table-count (cl-side2:fleet-hosts fleet)) 1) t)
                         ((hash-table-p raw-msg)
                          (and (vectorp hosts-vec) (> (length hosts-vec) 0)))
                         ((and (stringp (%store-ctx-raw-text store))
                               (search "\"hosts\"" (%store-ctx-raw-text store)))
                          (let* ((parsed (ignore-errors (json-parse (%store-ctx-raw-text store))))
                                 (hv (and (hash-table-p parsed) (jget parsed "hosts"))))
                            (and (vectorp hv) (> (length hv) 0))))
                         (t nil))))
         (setf (store-server-host store) host
               (store-protocol store) (cl-side2:client-protocol cl)
               (store-is-fleet store) fleet-p
               (store-agents store) nil
               (store-questions store) nil)
         (%sync-hosts-from-fleet! store)
         (when (> (length (store-hosts store)) 1)
           (setf (store-is-fleet store) t))
         (%sync-spaces-from-fleet! store)
         (dolist (s (cl-side2:fleet-list-sessions fleet))
           (%project-session->agent! store s))
         (%project-tabs-from-fleet! store)
         (%sync-questions-from-fleet! store)
         (sort-agents! store)
         (setf (store-last-note store)
               (format nil "connected to ~A (~D agents, ~D prompts)"
                       host (length (store-agents store)) (length (store-questions store))))
         (when (eq (store-protocol store) :v2)
           (refresh-all-fleet-hosts! store))))

      (:workspace-updated
       (%sync-spaces-from-fleet! store)
       (%project-tabs-from-fleet! store))

      ((:terminal-created :terminal-status :terminal-exited :terminal-detached)
       (%project-session->agent! store payload :raw-obj raw-msg)
       (sort-agents! store))

      (:terminal-removed
       (let* ((s payload)
              (a (find-agent store (cl-side2:session-peer-id s) (cl-side2:session-id s))))
         (when a
           (setf (store-agents store) (remove a (store-agents store))
                 (store-last-note store)
                 (format nil "removed #~D @ ~A" (agent-session-id a) (agent-host a))))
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
       (when (> (hash-table-count (cl-side2:fleet-hosts fleet)) 1)
         (setf (store-is-fleet store) t))
       (%sync-hosts-from-fleet! store)
       (when (eq (store-protocol store) :v2)
         (refresh-all-fleet-hosts! store)))

      (:resync-required
       (setf (store-last-note store)
             (format nil "resync required (~A)" payload)))

      (:response
       (destructuring-bind (req-name raw-id res) payload
         (%handle-projected-response! store req-name raw-id res)))

      (:rpc-error
       (setf (%store-ctx-last-error-p store) t)
       (let* ((err payload)
              (req-name (cl-side2:side2-rpc-error-method err))
              (raw-id (cl-side2:side2-rpc-error-request-id err))
              (ctx (%pop-pending-ctx store raw-id)))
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
       (setf (store-last-note store) (format nil "disconnected: ~A" payload)))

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

(defun %ensure-client-pending-for-response! (store msg)
  "Bridge manually-registered store-pending-reqs entries (and guard stale scrollback replies)
into cl-side2:client-pending-reqs so cl-side2's terminal.scrollback response reducer never sees NIL pending."
  (when (and (hash-table-p msg) (string= (or (jget msg "type") "") "response"))
    (let* ((raw-id (jget msg "id"))
           (req-name (or (jget msg "request") (jget msg "method") ""))
           (cl (store-client store))
           (key (when raw-id (cl-side2::%req-id-key raw-id))))
      (when (and key (null (gethash key (cl-side2::client-pending-reqs cl)))
                 (string= req-name "terminal.scrollback"))
        (let* ((ctx (or (gethash raw-id (store-pending-reqs store))
                        (gethash key (store-pending-reqs store))))
               (a (and (consp ctx) (typep (first ctx) 'side2-agent) (first ctx)))
               (cl-ctx (when a (cons (agent-host a) (agent-session-id a)))))
          (setf (gethash key (cl-side2::client-pending-reqs cl))
                (cl-side2::make-pending-request
                 :id raw-id
                 :method req-name
                 :conn-generation (cl-side2:client-conn-generation cl)
                 :context cl-ctx)))))))

(defun handle-side2-raw-message (store raw-text)
  "Reduce one raw UTF-8 JSON WebSocket text message through cl-side2:side2-client (single parse).
Returns (values event-kind rpc-error-p)."
  (when (search "\"terminal.scrollback\"" raw-text)
    (let ((parsed (ignore-errors (json-parse raw-text))))
      (when (hash-table-p parsed)
        (%ensure-client-pending-for-response! store parsed))))
  (setf (%store-ctx-raw-msg store) nil
        (%store-ctx-raw-text store) raw-text
        (%store-ctx-last-kind store) nil
        (%store-ctx-last-error-p store) nil)
  (unwind-protect
       (progn
         (cl-side2:client-handle-text-message (store-client store) raw-text)
         (values (%store-ctx-last-kind store) (%store-ctx-last-error-p store)))
    (setf (%store-ctx-raw-msg store) nil
          (%store-ctx-raw-text store) nil)))

(defun handle-side2-binary-frame (store octets)
  "Reduce one side2.v2 S2F2 binary WebSocket frame through cl-side2:side2-client."
  (setf (%store-ctx-raw-msg store) nil
        (%store-ctx-raw-text store) nil
        (%store-ctx-last-kind store) nil
        (%store-ctx-last-error-p store) nil)
  (cl-side2:client-handle-binary-frame (store-client store) octets))

(defun handle-side2-message (store msg)
  "Process one decoded JSON hash-table (or raw JSON string) message through cl-side2:side2-client."
  (if (stringp msg)
      (handle-side2-raw-message store msg)
      (progn
        (%ensure-client-pending-for-response! store msg)
        (setf (%store-ctx-raw-msg store) msg
              (%store-ctx-raw-text store) nil
              (%store-ctx-last-kind store) nil
              (%store-ctx-last-error-p store) nil)
        (unwind-protect
             (progn
               (cl-side2:client-handle-text-message (store-client store) (json-stringify msg))
               (values (%store-ctx-last-kind store) (%store-ctx-last-error-p store)))
          (setf (%store-ctx-raw-msg store) nil
                (%store-ctx-raw-text store) nil)))))

;;; ============================================================================
;;; Request Emitters (routed through cl-side2:client-send-request)
;;; ============================================================================

(defparameter *non-idempotent-side2-methods*
  '("terminal.input" "terminal.key" "terminal.paste" "terminal.close"
    "tab.create" "tab.add_shell" "tab.close" "space.create" "space.delete" "question.answer")
  "Methods marked non-idempotent in cl-side2 so disconnects report :outcome-unknown and never replay.")

(defun %wire-id (store id)
  "Encode uint64 ID for active wire protocol (decimal string for :v2, integer for :v1)."
  (if (eq (store-protocol store) :v2)
      (cl-side2:format-u64-id id)
      (cl-side2:parse-u64-id id)))

(defun send-side2-req (store type fields &optional ctx)
  (let ((cl (%sync-store-client-transport! store)))
    (when (and cl (cl-side2:client-transport cl) (cl-side2:client-connected-p cl))
      (let* ((non-idemp (not (null (member type *non-idempotent-side2-methods* :test #'string=))))
             (cl-ctx (when (and (string= type "terminal.scrollback")
                                (consp ctx) (typep (first ctx) 'side2-agent))
                       (cons (agent-host (first ctx)) (agent-session-id (first ctx)))))
             (id (cl-side2:client-send-request cl type fields
                                               :non-idempotent-p non-idemp
                                               :context cl-ctx)))
        (setf (store-next-req-id store) (cl-side2::client-next-req-id cl))
        (when ctx
          (setf (gethash id (store-pending-reqs store)) ctx))
        id))))

(defun send-question-answer (store question option-index)
  (when question
    (let ((fields (list "prompt_id" (%wire-id store (question-prompt-id question))
                        "prompt_epoch" (%wire-id store (question-prompt-epoch question))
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
    (cl-side2:client-clear-local-flags (store-client store)
                                       (agent-session-id agent)
                                       :peer-id (agent-host agent))
    (touch-agent-activity! agent)
    (let ((fields (list "session_id" (%wire-id store (agent-session-id agent))
                        "sizing_policy" policy)))
      (when (string= policy "follow-active")
        (setf fields (append fields (list "cols" cols "rows" rows))))
      (when (eq (store-protocol store) :v2)
        (setf fields (append fields (list "binary_frames" :true))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.attach" fields agent))))

(defun send-terminal-detach (store agent)
  (when agent
    (let ((fields (list "session_id" (%wire-id store (agent-session-id agent)))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.detach" fields))))

(defun send-terminal-scrollback (store agent start-row &optional (max-rows 240) want-tail)
  "Request a chunk of Ghostty terminal scrollback rows via terminal.scrollback."
  (when agent
    (let* ((sr (max 0 start-row))
           (mr (max 1 (min 512 max-rows)))
           (fields (list "session_id" (%wire-id store (agent-session-id agent))
                         "start_row" sr
                         "max_rows" mr)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (setf (agent-sb-pending agent) t)
      (send-side2-req store "terminal.scrollback" fields (list agent want-tail mr sr)))))

(defun send-terminal-input (store agent text)
  (when (and agent (> (length text) 0))
    (touch-agent-activity! agent)
    (let ((fields (list "session_id" (%wire-id store (agent-session-id agent)) "text" text)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.input" fields))))

(defun send-terminal-key (store agent key-name &optional mods)
  (when agent
    (touch-agent-activity! agent)
    (let ((fields
            (if (eq (store-protocol store) :v2)
                (let ((mod-bits (cl-side2:encode-ghostty-mods mods)))
                  (multiple-value-bind (kcode kutf8) (cl-side2:encode-ghostty-key key-name mod-bits)
                    (list "session_id" (%wire-id store (agent-session-id agent))
                          "key" kcode
                          "action" 1
                          "mods" mod-bits
                          "utf8" kutf8)))
                (let ((base (list "session_id" (%wire-id store (agent-session-id agent))
                                  "key" key-name)))
                  (when mods (setf base (append base (list "mods" mods))))
                  base))))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.key" fields))))

(defun send-terminal-resize (store agent cols rows)
  (when (and agent (string= (store-sizing-policy store) "follow-active"))
    (let ((fields (list "session_id" (%wire-id store (agent-session-id agent)) "cols" cols "rows" rows)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.resize" fields))))

(defun send-transcript-find (store agent)
  (when agent
    (if (eq (store-protocol store) :v2)
        (let* ((s (cl-side2:fleet-find-session (cl-side2:client-fleet (store-client store))
                                               (agent-session-id agent)
                                               :peer-id (agent-host agent)))
               (fields (list "session_id" (%wire-id store (agent-session-id agent)))))
          (when (and s (cl-side2:session-transcript-epoch s))
            (setf fields (append fields (list "epoch" (%wire-id store (cl-side2:session-transcript-epoch s))))))
          (when (and s (> (cl-side2:session-transcript-cursor s) 0))
            (setf fields (append fields (list "cursor" (%wire-id store (cl-side2:session-transcript-cursor s))))))
          (when (store-is-fleet store)
            (setf fields (append fields (list "host" (agent-host agent)))))
          (send-side2-req store "transcript.subscribe" fields agent))
        (let ((fields (list "session_id" (%wire-id store (agent-session-id agent)))))
          (when (store-is-fleet store)
            (setf fields (append fields (list "host" (agent-host agent)))))
          (send-side2-req store "transcript.find" fields agent)))))

(defun send-transcript-tail (store agent)
  (when (and agent (agent-tx-path agent))
    (let ((fields (list "path" (agent-tx-path agent)
                        "offset" (agent-tx-offset agent)
                        "max_bytes" 131072)))
      (when (store-is-fleet store)
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "transcript.tail" fields agent))))

(defun send-space-create (store host name &key cwd (template "shell"))
  "Create a new Space on HOST via space.create."
  (let* ((clean-name (string-trim '(#\Space #\Tab #\Return #\Newline) (or name "")))
         (clean-cwd  (string-trim '(#\Space #\Tab #\Return #\Newline) (or cwd "")))
         (fields (list "name" clean-name)))
    (when (> (length clean-name) 0)
      (when (> (length clean-cwd) 0)
        (setf fields (append fields (list "cwd" clean-cwd))))
      (when (and (stringp template) (> (length template) 0))
        (setf fields (append fields (list "template" template))))
      (when (and (store-is-fleet store) host (> (length host) 0))
        (setf fields (append fields (list "host" host))))
      (send-side2-req store "space.create" fields))))

(defun send-tab-create (store space-id template &key host cwd title)
  "Create a new Tab / Shell / Agent inside SPACE-ID via tab.create."
  (let* ((clean-cwd   (string-trim '(#\Space #\Tab #\Return #\Newline) (or cwd "")))
         (clean-title (string-trim '(#\Space #\Tab #\Return #\Newline) (or title "")))
         (fields (list "space_id" (%wire-id store space-id) "template" (or template "shell"))))
    (when (> (length clean-cwd) 0)
      (setf fields (append fields (list "cwd" clean-cwd))))
    (when (> (length clean-title) 0)
      (setf fields (append fields (list "title" clean-title))))
    (when (and (store-is-fleet store) host (> (length host) 0))
      (setf fields (append fields (list "host" host))))
    (send-side2-req store "tab.create" fields)))

(defun %host-connected-p (h)
  "True when side2-host H is online/connected (not offline/disconnected/error)."
  (let ((st (string-downcase (or (host-status h) ""))))
    (and (> (length (host-id h)) 0)
         (not (member st '("offline" "disconnected" "error" "unreachable" "dead")
                      :test #'string=)))))

(defun send-workspace-get (store &optional host)
  "Request current workspace snapshot (spaces + tabs/shells) via workspace.get."
  (let ((fields (when (and (or (store-is-fleet store) (eq (store-protocol store) :v2))
                           (stringp host) (> (length host) 0))
                  (list "host" host))))
    (send-side2-req store "workspace.get" fields)))

(defun send-terminal-list (store &optional host)
  "Request terminal list via terminal.list (v2) or inbox.list (v1)."
  (let ((fields (when (and (or (store-is-fleet store) (eq (store-protocol store) :v2))
                           (stringp host) (> (length host) 0))
                  (list "host" host))))
    (send-side2-req store (if (eq (store-protocol store) :v2) "terminal.list" "inbox.list") fields)))

(defun refresh-all-fleet-hosts! (store)
  "Fan out workspace.get + terminal.list with \"host\" for every connected host in :v2 mode.
Falls back to single-host refresh in :v1 mode."
  (let ((cl (%sync-store-client-transport! store)))
    (when (and cl (cl-side2:client-transport cl) (cl-side2:client-connected-p cl))
      (if (eq (store-protocol store) :v2)
          (let ((hosts (remove-if-not #'%host-connected-p (store-hosts store))))
            (if hosts
                (dolist (h hosts)
                  (let ((pid (host-id h)))
                    (send-workspace-get store pid)
                    (send-terminal-list store pid)))
                (progn
                  (send-workspace-get store (store-server-host store))
                  (send-terminal-list store (store-server-host store)))))
          (progn
            (send-terminal-list store)
            (send-workspace-get store))))))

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
  "Add a new shell inside existing TAB-ID via tab.add_shell."
  (when (integerp tab-id)
    (let* ((clean-name (string-trim '(#\Space #\Tab #\Return #\Newline) (or name "")))
           (clean-cwd  (string-trim '(#\Space #\Tab #\Return #\Newline) (or cwd "")))
           (clean-cmd  (string-trim '(#\Space #\Tab #\Return #\Newline) (or command "")))
           (h (or host (store-server-host store)))
           (fields (list "tab_id" (%wire-id store tab-id))))
      (when (> (length clean-name) 0)
        (setf fields (append fields (list "name" clean-name))))
      (when (> (length clean-cwd) 0)
        (setf fields (append fields (list "cwd" clean-cwd))))
      (when (> (length clean-cmd) 0)
        (setf fields (append fields (list "command" clean-cmd))))
      (when (integerp cols)
        (setf fields (append fields (list "cols" cols))))
      (when (integerp rows)
        (setf fields (append fields (list "rows" rows))))
      (when (or (store-is-fleet store) (and (stringp host) (> (length host) 0)))
        (setf fields (append fields (list "host" h))))
      (send-side2-req store "tab.add_shell" fields (cons h tab-id)))))

(defun send-tab-select-shell (store tab-id &key host session-id index)
  "Switch the active shell inside TAB-ID via tab.select_shell."
  (when (integerp tab-id)
    (let* ((h (or host (store-server-host store)))
           (fields (list "tab_id" (%wire-id store tab-id))))
      (when (integerp session-id)
        (setf fields (append fields (list "session_id" (%wire-id store session-id)))))
      (when (integerp index)
        (setf fields (append fields (list "index" index))))
      (when (or (store-is-fleet store) (and (stringp host) (> (length host) 0)))
        (setf fields (append fields (list "host" h))))
      ;; Optimistically update local cl-side2 tab state
      (let* ((fleet (cl-side2:client-fleet (store-client store)))
             (tab (cl-side2:fleet-find-tab fleet tab-id :peer-id h)))
        (when tab
          (when (integerp session-id)
            (setf (cl-side2:tab-active-session-id tab) session-id))
          (when (integerp index)
            (setf (cl-side2:tab-active-shell-index tab) index))))
      (send-side2-req store "tab.select_shell" fields (list h tab-id session-id)))))

(defun send-terminal-close (store agent)
  "Close a terminal session via terminal.close."
  (when agent
    (let ((fields (list "session_id" (%wire-id store (agent-session-id agent)))))
      (when (and (store-is-fleet store) (> (length (agent-host agent)) 0))
        (setf fields (append fields (list "host" (agent-host agent)))))
      (send-side2-req store "terminal.close" fields agent))))

(defun send-tab-close (store host tab-id)
  "Close a tab via tab.close."
  (when (integerp tab-id)
    (let ((fields (list "tab_id" (%wire-id store tab-id))))
      (when (and (store-is-fleet store) host (> (length host) 0))
        (setf fields (append fields (list "host" host))))
      (send-side2-req store "tab.close" fields (cons (or host (store-server-host store)) tab-id)))))

(defun send-space-delete (store host space-id)
  "Delete a space via space.delete."
  (when (integerp space-id)
    (let ((fields (list "space_id" (%wire-id store space-id))))
      (when (and (store-is-fleet store) host (> (length host) 0))
        (setf fields (append fields (list "host" host))))
      (send-side2-req store "space.delete" fields (cons (or host (store-server-host store)) space-id)))))

(defun send-terminal-clear-flags (store agent)
  "Clear latched attention/unread flags on AGENT via terminal.clear_flags."
  (when agent
    (let ((fields (list "session_id" (%wire-id store (agent-session-id agent)))))
      (when (and (store-is-fleet store) (> (length (agent-host agent)) 0))
        (setf fields (append fields (list "host" (agent-host agent)))))
      (setf (agent-attention agent) nil (agent-unread agent) nil)
      (cl-side2:client-clear-local-flags (store-client store)
                                         (agent-session-id agent)
                                         :peer-id (agent-host agent))
      (send-side2-req store "terminal.clear_flags" fields agent))))

(defun side2-rename-terminal (store agent new-name)
  "Send terminal.rename for AGENT (empty string or :clear clears custom name)."
  (when agent
    (let* ((clean-name (cond
                         ((or (null new-name) (eq new-name :clear)) "")
                         ((stringp new-name) (string-trim '(#\Space #\Tab #\Return #\Newline) new-name))
                         (t (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-name)))))
           (host (agent-host agent))
           (fields (list "session_id" (%wire-id store (agent-session-id agent))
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
  "Rename a Tab via tab.rename (preserving panes/labels in side2d)."
  (let* ((clean (if (stringp new-title)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) new-title)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-title))))
         (h (or host (store-server-host store))))
    (when (and (integerp tab-id) (> (length clean) 0))
      (let ((fields (list "tab_id" (%wire-id store tab-id) "title" clean)))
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
  "Rename a Space via space.rename (preserving cwd/labels in side2d)."
  (let* ((clean (if (stringp new-name)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) new-name)
                    (string-trim '(#\Space #\Tab #\Return #\Newline) (princ-to-string new-name))))
         (h (or host (store-server-host store))))
    (when (and (integerp space-id) (> (length clean) 0))
      (let ((fields (list "space_id" (%wire-id store space-id) "name" clean)))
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
                                      (make-transcript-turn :role "ASST" :summary "Running cl-side2 pure-CL client on Alpine x86."))))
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
