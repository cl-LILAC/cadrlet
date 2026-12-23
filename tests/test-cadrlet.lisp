(let ((cl-side2-dir (or (sb-ext:posix-getenv "CL_SIDE2_DIR") "../cl-side2")))
  (dolist (f '("src/package.lisp"
               "src/json.lisp"
               "src/ws-frame.lisp"
               "src/frame-binary.lisp"
               "src/model.lisp"
               "src/transport.lisp"
               "src/tls.lisp"
               "src/client.lisp"
               "src/mock-transport.lisp"))
    (load (format nil "~A/~A" (string-right-trim "/" cl-side2-dir) f))))

(dolist (f '("lisp/package.lisp"
             "lisp/ffi.lisp"
             "lisp/json.lisp"
             "lisp/grid.lisp"
             "lisp/ws.lisp"
             "lisp/hardware.lisp"
             "lisp/side2.lisp"
             "lisp/switchyard.lisp"
             "lisp/generix.lisp"
             "lisp/glish-bridge.lisp"
             "lisp/ui.lisp"
             "lisp/wifi.lisp"
             "lisp/juice.lisp"
             "lisp/greeter.lisp"
             "lisp/main.lisp"))
  (load f))

(in-package #:cadrlet)

(defvar *pass* 0)
(defvar *fail* 0)

(defmacro check (name form)
  `(handler-case
       (if ,form
           (incf *pass*)
           (progn (incf *fail*) (format t "FAIL: ~A~%" ,name)))
     (error (e)
       (incf *fail*)
       (format t "ERROR: ~A -> ~A~%" ,name e))))

;; 0. Image-dump cleanliness (zero sockets, live stores, credentials, or extra threads at load time)
(check "image-clean-globals-nil"
       (and (null *app*) (null *hosts*) (null *agents*) (null *inbox*)
            (null *current*) (null *sy*) (null *gx*)))
(check "image-clean-single-thread"
       (= (length (sb-thread:list-all-threads)) 1))
(check "image-clean-conditions-unified"
       (and (eq 'cadrlet:side2-error 'cl-side2:side2-error)
            (eq 'cadrlet:side2-disconnected 'cl-side2:side2-disconnected)
            (eq 'cadrlet:side2-auth-error 'cl-side2:side2-auth-error)
            (subtypep 'cl-side2:side2-protocol-error 'cadrlet:side2-error)
            (subtypep 'cl-side2:side2-rpc-error 'cadrlet:side2-error)))

;; 1. JSON tests
(let ((obj (json-parse "{\"a\":1,\"b\":\"hi\\n\\u03BB\",\"c\":[true,false,null,42]}")))
  (check "json-int" (= (jget obj "a") 1))
  (check "json-str-unicode" (string= (jget obj "b") (format nil "hi~%~C" #\GREEK_SMALL_LETTER_LAMDA)))
  (check "json-arr-len" (= (length (jget obj "c")) 4))
  (check "json-arr-bools" (and (eq (aref (jget obj "c") 0) :true)
                               (eq (aref (jget obj "c") 1) :false)
                               (null (aref (jget obj "c") 2))
                               (= (aref (jget obj "c") 3) 42)))
  (let* ((s (json-stringify (jhash "type" "ping" "id" 7 "ok" :true)))
         (rt (json-parse s)))
    (check "json-roundtrip" (and (string= (jget rt "type") "ping")
                                 (= (jget rt "id") 7)
                                 (eq (jget rt "ok") :true)))))

;; 2. RFC 6455 SHA-1 + Base64 official vector
(check "rfc6455-accept"
       (string= (ws-expected-accept "dGhlIHNhbXBsZSBub25jZQ==")
                "s3pPLMBiTxaQ9kYGzzhZRbK+xOo="))

;; 3. WebSocket frame encode/decode (short + extended 16-bit + masked + partial)
(let* ((msg "hello side2 λ")
       (bytes (sb-ext:string-to-octets msg :external-format :utf-8))
       (frame (ws-encode-frame #x1 bytes :mask t)))
  (multiple-value-bind (fin op payload used) (ws-decode-frame frame)
    (check "ws-short-masked"
           (and fin (= op 1) (= used (length frame))
                (string= (sb-ext:octets-to-string payload :external-format :utf-8) msg))))
  (multiple-value-bind (fin op payload used) (ws-decode-frame (subseq frame 0 3))
    (declare (ignore fin op payload))
    (check "ws-partial" (zerop used))))

(let* ((big (make-string 300 :initial-element #\X))
       (bytes (sb-ext:string-to-octets big :external-format :utf-8))
       (frame (ws-encode-frame #x1 bytes :mask nil)))
  (multiple-value-bind (fin op payload used) (ws-decode-frame frame)
    (check "ws-ext16"
           (and fin (= op 1) (= used (length frame)) (= (length payload) 300)))))

;; 4. Key decoder tests
(check "key-f1" (equal (decode-key-bytes #(27 79 80)) '(:f1)))
(check "key-linux-f1" (equal (decode-key-bytes #(27 91 91 65)) '(:f1)))
(check "key-linux-f2" (equal (decode-key-bytes #(27 91 91 66)) '(:f2)))
(check "key-linux-f3" (equal (decode-key-bytes #(27 91 91 67)) '(:f3)))
(check "key-linux-f4" (equal (decode-key-bytes #(27 91 91 68)) '(:f4)))
(check "key-linux-f5" (equal (decode-key-bytes #(27 91 91 69)) '(:f5)))
(check "key-linux-f1-f5-pair" (equal (decode-key-bytes #(27 91 91 65 27 91 91 69)) '(:f1 :f5)))
(check "key-f8" (equal (decode-key-bytes #(27 91 49 57 126)) '(:f8)))
(check "key-f9" (equal (decode-key-bytes #(27 91 50 48 126)) '(:f9)))
(check "key-f12" (equal (decode-key-bytes #(27 91 50 52 126)) '(:f12)))
(check "key-alt-a" (equal (decode-key-bytes #(27 97)) '((:alt #\a))))
(check "key-alt-semi" (equal (decode-key-bytes #(27 59)) '((:alt #\;))))
(check "key-shift-right" (equal (decode-key-bytes #(27 91 49 59 50 67)) '((:shift :right))))
(check "key-ctrl-s" (equal (decode-key-bytes #(19)) '((:ctrl #\s))))
(check "key-enter-cr" (equal (decode-key-bytes #(13)) '(:enter)))
(check "key-ctrl-j-lf" (equal (decode-key-bytes #(10)) '((:ctrl #\j))))

;; 5. Cell-grid diff emitter
(let ((g (make-grid 40 10)))
  (grid-clear g #xe8c588 #x12100d)
  (grid-put g 0 0 "CADRLET" #xffb84d #x12100d +attr-bold+)
  (let ((first-out (grid-diff-ansi g))
        (second-out (grid-diff-ansi g)))
    (check "grid-first-nonempty" (> (length first-out) 40))
    (check "grid-second-minimal" (< (length second-out) 30)))
  (grid-put g 2 5 "X" #x92cc7e #x12100d)
  (let ((delta (grid-diff-ansi g)))
    (check "grid-delta-small" (and (search "X" delta) (< (length delta) 90)))))

;; 6. side2.phone.v1 state machine
(let ((st (make-instance 'side2-store)))
  (handle-side2-message
   st
   (json-parse
    "{\"type\":\"welcome\",\"host\":\"workstation-01\",\"daemon_id\":7,
      \"spaces\":[{\"space_id\":1,\"name\":\"cadrlet\",\"cwd\":\"/tmp\"}],
      \"terminals\":[{\"session_id\":42,\"space_id\":1,\"cols\":120,\"rows\":40,\"alive\":true,\"attention\":true,\"harness\":\"claude\",\"agent\":{\"state\":\"blocked\",\"harness\":\"claude\",\"detail\":\"ask\"}}],
      \"questions\":[{\"prompt_id\":5,\"prompt_epoch\":9,\"session_id\":42,\"question\":\"Proceed?\",\"options\":[\"Yes\",\"No\"]}]}"))
  (check "side2-welcome-agents" (= (length (store-agents st)) 1))
  (check "side2-welcome-space" (string= (agent-space-name (first (store-agents st))) "cadrlet"))
  (check "side2-welcome-question" (= (length (store-questions st)) 1))
  (handle-side2-message
   st
   (json-parse
    "{\"type\":\"terminal.snapshot\",\"session_id\":42,\"cols\":80,\"rows\":24,\"cursor\":{\"x\":2,\"y\":0,\"visible\":true},
      \"lines\":[{\"y\":0,\"text\":\"$ hi\",\"runs\":[{\"t\":\"$ \",\"fg\":\"#84c6d1\"},{\"t\":\"hi\",\"fg\":2}]}]}"))
  (let ((a (first (store-agents st))))
    (check "side2-snapshot-rows" (and (agent-screen-rows a)
                                      (= (length (aref (agent-screen-rows a) 0)) 2)))
    (check "side2-color-hex" (= (parse-side2-color "#84c6d1" 0) #x84c6d1))))

;; 6a. Protocol-level terminal renaming (terminal.rename, pane_name, tab_title, workspace.updated)
(let* ((sent nil)
       (orig-send (symbol-function 'ws-send-text)))
  (unwind-protect
       (progn
         (setf (symbol-function 'ws-send-text)
               (lambda (client text)
                 (declare (ignore client))
                 (push text sent)))
         ;; parse-agent-from-summary prefers pane_name over tab_title/title
         (let ((st (make-instance 'side2-store :ws (make-ws-client :connected t))))
           (let ((a1 (parse-agent-from-summary
                      st
                      (json-parse
                       "{\"session_id\":11,\"host\":\"workstation-01\",\"title\":\"zsh\",\"tab_title\":\"zsh\",\"pane_name\":\"API Server\",\"alive\":true}")
                      "workstation-01")))
             (check "summary-prefers-pane-name"
                    (and (string= (agent-pane-name a1) "API Server")
                         (string= (agent-tab-title a1) "zsh")
                         (string= (agent-title a1) "API Server"))))
           ;; Partial terminal.summary without title fields preserves pane_name & tab_title
           (handle-side2-message
            st
            (json-parse "{\"type\":\"terminal.summary\",\"host\":\"workstation-01\",\"session_id\":11,\"attention\":true}"))
           (let ((a1 (find-agent st "workstation-01" 11)))
             (check "partial-summary-preserves-names"
                    (and (string= (agent-pane-name a1) "API Server")
                         (string= (agent-tab-title a1) "zsh")
                         (string= (agent-title a1) "API Server"))))
           ;; Summary with tab_title and empty pane_name falls back to tab_title
           (parse-agent-from-summary
            st
            (json-parse "{\"session_id\":11,\"host\":\"workstation-01\",\"tab_title\":\"zsh\",\"pane_name\":\"\"}")
            "workstation-01")
           (let ((a1 (find-agent st "workstation-01" 11)))
             (check "summary-empty-pane-name-fallback"
                    (and (string= (agent-pane-name a1) "")
                         (string= (agent-tab-title a1) "zsh")
                         (string= (agent-title a1) "zsh"))))

           (handle-side2-message
            st (jhash "type" "event" "event" "terminal.summary"
                      "payload" (jhash "session_id" "11" "host" "workstation-01"
                                       "pane_name" "Build" "unread" :true)))
           (let ((a1 (find-agent st "workstation-01" 11)))
             (check "v2-enveloped-title-and-unread"
                    (and (string= (agent-pane-name a1) "Build") (agent-unread a1))))

           ;; welcome + workspace.updated live update and clear (both empty string and absent pane_name)
           (handle-side2-message
            st
            (json-parse
             "{\"type\":\"welcome\",\"host\":\"workstation-01\",\"daemon_id\":3,
               \"spaces\":[{\"space_id\":1,\"name\":\"side2\",\"cwd\":\"/tmp\"}],
               \"terminals\":[{\"session_id\":20,\"space_id\":1,\"title\":\"claude\",\"tab_title\":\"claude\",\"alive\":true}],
               \"tabs\":[{\"tab_id\":5,\"space_id\":1,\"title\":\"claude\",\"panes\":[{\"kind\":\"terminal\",\"session_id\":20,\"pane_name\":\"Initial\"}]}],
               \"questions\":[]}"))
           (let ((a20 (find-agent st "workstation-01" 20)))
             (check "welcome-tabs-pane-name"
                    (and a20
                         (string= (agent-pane-name a20) "Initial")
                         (string= (agent-tab-title a20) "claude")
                         (string= (agent-title a20) "Initial")))
             ;; Live rename via workspace.updated
             (handle-side2-message
              st
              (json-parse
               "{\"type\":\"workspace.updated\",\"host\":\"workstation-01\",
                 \"spaces\":[{\"space_id\":1,\"name\":\"side2\",\"cwd\":\"/tmp\"}],
                 \"tabs\":[{\"tab_id\":5,\"space_id\":1,\"title\":\"claude\",\"panes\":[{\"kind\":\"terminal\",\"session_id\":20,\"pane_name\":\"Build Watch\"}]}]}"))
             (check "workspace-updated-sets-pane-name"
                    (and (string= (agent-pane-name a20) "Build Watch")
                         (string= (agent-tab-title a20) "claude")
                         (string= (agent-title a20) "Build Watch")))
             ;; Clear via workspace.updated with absent pane_name
             (handle-side2-message
              st
              (json-parse
               "{\"type\":\"workspace.updated\",\"host\":\"workstation-01\",
                 \"spaces\":[{\"space_id\":1,\"name\":\"side2\",\"cwd\":\"/tmp\"}],
                 \"tabs\":[{\"tab_id\":5,\"space_id\":1,\"title\":\"claude\",\"panes\":[{\"kind\":\"terminal\",\"session_id\":20}]}]}"))
             (check "workspace-updated-absent-clears-to-tab-title"
                    (and (string= (agent-pane-name a20) "")
                         (string= (agent-tab-title a20) "claude")
                         (string= (agent-title a20) "claude")))
             ;; Set again then clear with empty string pane_name
             (setf (agent-pane-name a20) "Temp" (agent-title a20) "Temp")
             (handle-side2-message
              st
              (json-parse
               "{\"type\":\"workspace.updated\",\"host\":\"workstation-01\",
                 \"spaces\":[{\"space_id\":1,\"name\":\"side2\",\"cwd\":\"/tmp\"}],
                 \"tabs\":[{\"tab_id\":5,\"space_id\":1,\"title\":\"claude\",\"panes\":[{\"kind\":\"terminal\",\"session_id\":20,\"pane_name\":\"\"}]}]}"))
             (check "workspace-updated-empty-clears-to-tab-title"
                    (and (string= (agent-pane-name a20) "")
                         (string= (agent-title a20) "claude")))

             ;; side2-rename-terminal JSON payload formatting (single-daemon with host)
             (setf sent nil)
             (side2-rename-terminal st a20 "Deploy Runner")
             (let ((req (and sent (json-parse (first sent)))))
               (check "rename-req-payload-host"
                      (and req
                           (string= (jget req "type") "terminal.rename")
                           (integerp (jget req "id"))
                           (= (jget req "session_id") 20)
                           (string= (jget req "host") "workstation-01")
                           (string= (jget req "name") "Deploy Runner")
                           (string= (agent-pane-name a20) "Deploy Runner")
                           (string= (agent-title a20) "Deploy Runner"))))

             ;; Clear with empty string -> sends "name":"" and reverts title
             (setf sent nil)
             (side2-rename-terminal st a20 "")
             (let ((req (and sent (json-parse (first sent)))))
               (check "rename-req-clear-empty-string"
                      (and req
                           (string= (jget req "type") "terminal.rename")
                           (= (jget req "session_id") 20)
                           (multiple-value-bind (v found) (gethash "name" req)
                             (and found (string= v "")))
                           (string= (agent-pane-name a20) "")
                           (string= (agent-title a20) "claude"))))

             ;; Single-daemon with empty host omits "host" key
             (let ((anon (make-instance 'side2-agent :host "" :session-id 33 :tab-title "sh" :title "sh")))
               (setf sent nil)
               (side2-rename-terminal st anon "Local Shell")
               (let ((req (and sent (json-parse (first sent)))))
                 (check "rename-req-omits-empty-host"
                        (and req
                             (= (jget req "session_id") 33)
                             (string= (jget req "name") "Local Shell")
                             (null (nth-value 1 (gethash "host" req)))))))

             ;; Fleet store routes "host" explicitly
             (let ((fst (make-instance 'side2-store :ws (make-ws-client :connected t) :is-fleet t))
                   (fa (make-instance 'side2-agent :host "worker02" :session-id 77 :tab-title "codex" :title "codex")))
               (setf sent nil)
               (side2-rename-terminal fst fa "GPU Worker")
               (let ((req (and sent (json-parse (first sent)))))
                 (check "rename-req-fleet-host-routing"
                        (and req
                             (string= (jget req "type") "terminal.rename")
                             (string= (jget req "host") "worker02")
                             (= (jget req "session_id") 77)
                             (string= (jget req "name") "GPU Worker")))))

             ;; Response handler updates note & synced name
             (handle-side2-message
              st
              (json-parse
               "{\"type\":\"response\",\"request\":\"terminal.rename\",\"id\":999,\"ok\":true,
                 \"result\":{\"host\":\"workstation-01\",\"session_id\":20,\"name\":\"Confirmed\"}}"))
             (check "uncorrelated rename cannot overwrite newer state"
                    (not (equal (agent-pane-name a20) "Confirmed")))
             (side2-rename-terminal st a20 "Request")
             (handle-side2-message st
                (jhash "type" "response" "id" (jget (json-parse (first sent)) "id")
                       "request" "terminal.rename" "ok" :true
                       "result" (jhash "host" "workstation-01" "session_id" 20 "name" "Confirmed")))
             (check "rename-response-sync"
                    (and (string= (agent-pane-name a20) "Confirmed")
                         (string= (agent-title a20) "Confirmed")
                         (search "Confirmed" (store-last-note st))))

             ;; Interactive API (rename-terminal), bottom interactor (:rename), and Desk R keybinding
             (let ((app (make-instance 'cadrlet-app :store st :grid (make-grid 128 37) :theme :amber)))
               (sync-globals app)
               (setf sent nil)
               (let ((res (rename-terminal "Lisp API Name")))
                 (check "api-rename-terminal-set"
                        (and (equal res '(:renamed 20 "Lisp API Name"))
                             (string= (agent-pane-name a20) "Lisp API Name")
                             (= (length sent) 1))))
               (setf sent nil)
               (let ((res (rename-terminal :clear)))
                 (check "api-rename-terminal-clear"
                        (and (equal res '(:cleared 20))
                             (string= (agent-pane-name a20) "")
                             (string= (agent-title a20) "claude")
                             (string= (jget (json-parse (first sent)) "name") ""))))
               ;; Desk R key opens context-aware :rename modal
               (setf (app-room app) :desk (app-dialog-mode app) nil)
               (handle-key app #\R)
               (check "desk-shift-r-opens-rename-modal"
                      (eq (app-dialog-mode app) :rename))
               (handle-key app :esc)
               ;; Interactor :rename <name> and empty :rename clear
               (setf sent nil)
               (run-interactor-command app ":rename Interactor Tab")
               (check "interactor-colon-rename-set"
                      (and (string= (agent-pane-name a20) "Interactor Tab")
                           (string= (jget (json-parse (first sent)) "name") "Interactor Tab")))
               (setf sent nil)
               (run-interactor-command app ":rename ")
               (check "interactor-colon-rename-clear"
                      (and (string= (agent-pane-name a20) "")
                           (string= (agent-title a20) "claude")
                           (string= (jget (json-parse (first sent)) "name") "")))))))
    (setf (symbol-function 'ws-send-text) orig-send)))

;; 6b. Render every room & theme + overlays into a real 128x37 cell-grid (catches nil-color/type bugs!)
(let* ((st (make-instance 'side2-store))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 37) :theme :amber)))
  (seed-demo-store st)
  (dolist (th '(:amber :paper :slate))
    (setf (app-theme app) th)
    (dolist (rm '(:desk :terminal :transcript :listener :notebook :field :docs :yard))
      (setf (app-room app) rm)
      (check (format nil "render-~A-~A" rm th)
             (progn
               (sync-globals app)
               (grid-clear (app-grid app) (theme-color th :fg) (theme-color th :bg))
               (render-top-bar app)
               (case rm
                 (:desk       (render-desk app))
                 (:terminal   (render-terminal app))
                 (:transcript (render-transcript app))
                 (:listener   (render-listener app))
                 (:notebook   (render-notebook app))
                 (:field      (render-field app))
                 (:docs       (render-docs app))
                 (:yard       (render-yard app)))
               (render-bottom-bar app)
               (> (length (grid-diff-ansi (app-grid app))) 0)))))
  ;; Verify all 7 F7 Docs chapters render cleanly and ? context-jumps cleanly
  (dotimes (i (length *docs-topics*))
    (setf (app-room app) :docs (app-docs-topic app) i (app-docs-scroll app) 0)
    (check (format nil "render-docs-topic-~D" i) (progn (render-docs app) t)))
  (setf (app-room app) :field (app-prev-room app) nil)
  (open-context-docs app)
  (check "context-docs-jump" (and (eq (app-room app) :docs)
                                  (eq (app-prev-room app) :field)
                                  (= (app-docs-topic app) 6)))
  ;; Verify fuzzy matcher + overlay render
  (check "fuzzy-score-subseq" (and (integerp (fuzzy-score "cdr" "cadrlet agy @workstation-01"))
                                   (null (fuzzy-score "zzz" "cadrlet agy"))))
  (open-fuzzy-picker app)
  (setf (app-fuzzy-query app) "swy")
  (check "fuzzy-matches-switchyard"
         (and (= (length (fuzzy-matches app)) 1)
              (string= (agent-space-name (first (fuzzy-matches app))) "switchyard")))
  (check "render-fuzzy-overlay" (progn (render-fuzzy-overlay app) t))
  (setf (app-fuzzy-open app) nil)
  ;; Verify stable selected-key survives sort-agents! when idle -> blocked
  (let ((target (third (store-agents st)))) ; switchyard #201 (idle)
    (select-agent app target)
    (setf (agent-state target) "blocked" (agent-attention target) t)
    (sort-agents! st)
    (check "stable-focus-after-resort"
           (eq (current-agent app) target)))
  ;; Verify agy + codex JSONL transcript parsers
  (let ((agy-a (make-instance 'side2-agent :host "h" :session-id 901)))
    (parse-jsonl-chunk
     agy-a
     (format nil "~A~%~A~%~A~%"
             "{\"type\":\"USER_INPUT\",\"content\":\"<USER_REQUEST>\\nHello Eee PC\\n</USER_REQUEST>\"}"
             "{\"type\":\"PLANNER_RESPONSE\",\"tool_calls\":[{\"name\":\"read_file\",\"args\":{\"Path\":\"a\"}}]}"
             "{\"type\":\"PLANNER_RESPONSE\",\"content\":\"All set!\"}"))
    (check "parse-agy-3-turns"
           (and (= (length (agent-tx-turns agy-a)) 3)
                (string= (transcript-turn-role (first (agent-tx-turns agy-a))) "USER")
                (string= (transcript-turn-summary (first (agent-tx-turns agy-a))) "Hello Eee PC")
                (string= (transcript-turn-role (second (agent-tx-turns agy-a))) "TOOL")
                (string= (transcript-turn-role (third (agent-tx-turns agy-a))) "ASST"))))
  (let ((cdx-a (make-instance 'side2-agent :host "h" :session-id 902)))
    (parse-jsonl-chunk
     cdx-a
     (format nil "~A~%~A~%~A~%"
             "{\"type\":\"session_meta\",\"payload\":{\"cwd\":\"/tmp\"}}"
             "{\"type\":\"response_item\",\"payload\":{\"type\":\"message\",\"role\":\"user\",\"content\":[{\"type\":\"input_text\",\"text\":\"Fix bug\"}]}}"
             "{\"type\":\"response_item\",\"payload\":{\"type\":\"function_call\",\"name\":\"exec\",\"arguments\":\"ls\"}}"))
    (check "parse-codex-2-turns"
           (and (= (length (agent-tx-turns cdx-a)) 2)
                (string= (transcript-turn-role (first (agent-tx-turns cdx-a))) "USER")
                (string= (transcript-turn-role (second (agent-tx-turns cdx-a))) "TOOL"))))
  ;; Verify Switchyard fleet + locks parser + F10 Yard render
  (let ((sy (app-sy app)))
    (parse-sy-fleet!
     sy
     (json-parse
      "{\"hosts\":[{\"id\":\"worker02\",\"hostname\":\"cachyos-worker02\",\"platform\":\"linux\",\"architecture\":\"x86_64\",
         \"observation\":{\"freshness\":\"fresh\",\"snapshot\":{\"cpu\":{\"utilization_percent\":12.5,\"load_1m\":0.8},
         \"memory\":{\"total_bytes\":68719476736,\"available_bytes\":34359738368},
         \"gpus\":[{\"driver\":\"amdgpu\",\"busy_percent\":20.0,\"vram_total_bytes\":25769803776,\"vram_used_bytes\":12884901888}]}}}],
        \"workloads\":[{\"id\":\"ollama\",\"name\":\"Ollama\",\"device_id\":\"worker02\",\"lifecycle\":\"running\",\"health\":\"healthy\",\"backend\":\"podman\",\"purpose\":\"Local LLM server\"}]}"))
    (parse-sy-locks!
     sy
     (json-parse
      "{\"ledgers\":[{\"device\":\"WORKER02\",\"state\":\"held\",\"current\":{\"owner\":\"swatson\",\"scope\":\"test\"}},{\"device\":\"THOR\",\"state\":\"free\"}]}"))
    (check "sy-parse-hosts" (= (length (sy-store-hosts sy)) 1))
    (check "sy-parse-workloads" (= (length (sy-store-workloads sy)) 1))
    (check "sy-parse-locks" (= (length (sy-store-locks sy)) 2))
    (parse-sy-notes!
     sy
     (json-parse
      "{\"notes_dir\":\"/tmp/notes\",\"notes\":[{\"id\":\"alpha\",\"filename\":\"alpha.md\",\"title\":\"Alpha Note\",\"snippet\":\"hello\",\"size_bytes\":12,\"revision\":\"abc123\"}]}"))
    (check "sy-parse-notes" (and (= (length (sy-store-notes sy)) 1)
                                 (string= (sy-note-id (first (sy-store-notes sy))) "alpha")))
    (check "lines-roundtrip" (equal (split-lines-lf (format nil "a~%b~%c")) '("a" "b" "c")))
    (setf (app-room app) :notebook (app-note-focus app) :list)
    (check "render-notebook-sidebar" (progn (render-notebook app) t))
    (handle-key app :pgdn)
    (check "notebook-list-pgdn" (= (app-note-list-idx app) 1))
    (handle-key app :tab)
    (check "notebook-tab-to-editor" (eq (app-note-focus app) :editor))
    (setf (app-note-lines app) (loop for i below 40 collect (format nil "line ~D" i))
          (app-note-row app) 0)
    (handle-key app :pgdn)
    (check "notebook-editor-pgdn" (> (app-note-row app) 0))
    (handle-key app :pgup)
    (check "notebook-editor-pgup" (= (app-note-row app) 0))
    ;; Global PgUp/PgDn in F4 Listener
    (setf (app-room app) :listener
          (app-repl-log app) (loop for i below 40 collect (cons :out (format nil "val ~D" i)))
          (app-repl-scroll app) 0)
    (handle-key app :pgup)
    (check "listener-pgup" (> (app-repl-scroll app) 0))
    (check "render-listener-scrolled" (progn (render-listener app) t))
    (handle-key app :pgdn)
    (check "listener-pgdn" (= (app-repl-scroll app) 0))
    ;; Global PgUp/PgDn in F10 Yard
    (setf (app-room app) :yard)
    (check "render-yard-populated" (progn (render-yard app) t))
    (handle-key app :pgdn)
    (handle-key app :pgup)
    ;; Shift+PgUp/PgDn decode + SGR mouse wheel + active_screen
    (check "decode-shift-pgup" (equal (decode-key-bytes #(27 91 53 59 50 126)) '((:shift :pgup))))
    (check "decode-shift-pgdn" (equal (decode-key-bytes #(27 91 54 59 50 126)) '((:shift :pgdn))))
    (let ((seq-up (build-sgr-wheel-sequence :up 40 12 2))
          (seq-dn (build-sgr-wheel-sequence :down 40 12 2)))
      (check "sgr-wheel-up" (string= seq-up (format nil "~C[<64;40;12M~C[<64;40;12M" #\Escape #\Escape)))
      (check "sgr-wheel-dn" (string= seq-dn (format nil "~C[<65;40;12M~C[<65;40;12M" #\Escape #\Escape))))
    (let ((a0 (first (store-agents st))))
      (apply-terminal-frame!
       st
       (json-parse (format nil "{\"host\":~S,\"session_id\":~D,\"cols\":100,\"rows\":40,\"active_screen\":1,\"lines\":[]}"
                           (agent-host a0) (agent-session-id a0)))
       t)
      (check "active-screen-parsed" (= (agent-active-screen a0) 1)))
    ;; Generix JSON-RPC framing & parser
    (let ((line (gx-build-rpc-line 7 "tools/call" (jhash "name" "sys_status"))))
      (check "gx-rpc-line" (and (search "\"jsonrpc\":\"2.0\"" line) (search "\"id\":7" line))))
    (multiple-value-bind (res err)
        (gx-parse-rpc-response "{\"jsonrpc\":\"2.0\",\"id\":1,\"result\":{\"isError\":false,\"structuredContent\":{\"ok\":true,\"value\":\"42\"}}}")
      (check "gx-parse-ok" (and (null err) (hash-table-p res) (string= (jget res "value") "42"))))
    (multiple-value-bind (res err)
        (gx-parse-rpc-response "{\"jsonrpc\":\"2.0\",\"id\":2,\"result\":{\"isError\":true,\"structuredContent\":{\"error\":\"boom\"}}}")
      (check "gx-parse-tool-err" (and (null res) (string= err "boom"))))
    (multiple-value-bind (res err)
        (gx-parse-rpc-response "{\"jsonrpc\":\"2.0\",\"id\":3,\"error\":{\"code\":-32000,\"message\":\"offline\"}}")
      (check "gx-parse-rpc-err" (and (null res) (string= err "offline"))))
    ;; Optional live local Generix Lisp-to-Lisp smoke check
    (when (and (equal "1" (sb-ext:posix-getenv "CADRLET_TEST_LIVE_GENERIX"))
               (not (sb-ext:posix-getenv "CADRLET_TEST_PORT"))
               (probe-file "/run/user/1000/generix/generix-mcp.sock")
               (probe-file "/home/swatson/Repos/lilac/generix/scripts/generix-mcp"))
      (let* ((*gx* (make-instance 'gx-client
                                  :command '("/home/swatson/Repos/lilac/generix/scripts/generix-mcp"
                                             "--socket" "/run/user/1000/generix/generix-mcp.sock")
                                  :label "local"))
             (st-str (gx-status)))
        (if (search "Generix (local)" st-str)
            (let ((ev (gx-eval '(+ 40 2))))
              (check "live-gx-status" t)
              (if (search "generix-eval-lock" ev)
                  (format t "LIVE Generix status ok (eval skipped: idle compositor eval-lock)~%")
                  (progn
                    (check "live-gx-eval-42" (string= ev "42"))
                    (format t "LIVE Generix Lisp-to-Lisp verified: ~A (eval => ~A)~%" st-str ev))))
            (format t "LIVE Generix check skipped (~A)~%" st-str)))))
  ;; Overlays: jump-mode, interactor-open, restart-cond, f12-open
  (setf (app-room app) :desk (app-jump-mode app) t (app-interactor-open app) t)
  (check "render-overlays-1" (progn (render-desk app) (render-bottom-bar app) t))
  (setf (app-interactor-open app) nil
        (app-restart-cond app) (make-condition 'side2-disconnected :host "test" :reason "boom"))
  (check "render-restart-strip" (progn (render-bottom-bar app) t))
  (setf (app-restart-cond app) nil (app-room app) :terminal (app-f12-open app) t)
  (check "render-f12-overlay" (progn (render-terminal app) t))
  ;; Juice, Alt+1..0 QoL, screensaver & greetd PAM greeter tests
  (check "rgb-lerp-mid" (= (rgb-lerp #x000000 #xffffff 0.5) #x808080))
  (check "lerp-theme-alist" (integerp (theme-color (lerp-theme-alist :amber :paper 0.5) :bg)))
  (check "sparkline-basic" (string= (sparkline-string '(0 50 100) 10) "▁▅█"))
  (check "push-ring-cap" (equal (push-ring '(1 2 3) 4 3) '(2 3 4)))
  (setf (app-room app) :desk (app-f12-open app) nil)
  (handle-key app '(:alt #\4))
  (check "alt-4-listener" (eq (app-room app) :listener))
  (handle-key app '(:alt #\0))
  (check "alt-0-yard" (eq (app-room app) :yard))
  (handle-key app '(:alt #\1))
  (check "alt-1-desk" (eq (app-room app) :desk))
  ;; Screensaver render + wake
  (screensaver t)
  (check "screensaver-on" (app-screensaver-on app))
  (check "render-screensaver" (progn (render-screensaver app) t))
  (handle-key app #\Space)
  (check "screensaver-wake" (not (app-screensaver-on app)))
  ;; greetd IPC wire framing & greeter render
  (let* ((frame (greetd-encode-frame "{\"type\":\"create_session\",\"username\":\"swatson\"}"))
         (dlen (greetd-decode-length frame)))
    (check "greetd-wire-len" (= dlen (- (length frame) 4))))
  (let ((gr (make-instance 'greeter-state :username "swatson" :password "secret" :demo t)))
    (check "render-greeter-pass" (progn (render-greeter (app-grid app) gr) t))
    (setf (gr-focus gr) :username (gr-theme gr) :paper)
    (check "render-greeter-user-paper" (progn (render-greeter (app-grid app) gr) t))))

;; 6b. F1 Desk Tree View + Create / Delete (with confirm) Dialogs
(let* ((st (make-instance 'side2-store))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35) :theme :amber)))
  (seed-demo-store st)
  (sync-globals app)
  (setf (app-room app) :desk (app-desk-view app) :tree)
  (clrhash (app-desk-collapsed app))
  (let ((nodes (build-desk-tree app)))
    (check "desk-tree-4-levels"
           (and (some (lambda (n) (eq (desk-node-kind n) :host)) nodes)
                (some (lambda (n) (eq (desk-node-kind n) :space)) nodes)
                (some (lambda (n) (eq (desk-node-kind n) :tab)) nodes)
                (some (lambda (n) (eq (desk-node-kind n) :agent)) nodes)))
    (desk-set-cursor-node! app (aref nodes 0))
    (check "desk-tree-render-group-pane" (progn (render-desk app) t))
    ;; Collapse host node -> fewer visible nodes
    (let ((before (length nodes)))
      (handle-key app #\Space)
      (check "desk-tree-collapse-host" (< (length (build-desk-tree app)) before))
      ;; select-agent automatically uncollapses ancestors
      (select-agent app (first (store-agents st)))
      (check "desk-tree-auto-uncollapse" (= (length (build-desk-tree app)) before)))
    ;; c toggles collapse tabs / expand all
    (handle-key app #\c)
    (check "desk-tree-collapse-tabs" (> (hash-table-count (app-desk-collapsed app)) 0))
    (handle-key app #\c)
    (check "desk-tree-expand-all" (= (hash-table-count (app-desk-collapsed app)) 0))
    ;; Tab toggles tree <-> flat view and renders cleanly
    (handle-key app :tab)
    (check "desk-toggle-flat" (eq (app-desk-view app) :flat))
    (check "desk-render-flat" (progn (render-desk app) t))
    (handle-key app :tab)
    (check "desk-toggle-tree" (eq (app-desk-view app) :tree))
    ;; Add Space / Tab / Shell dialog + render + cycling
    (handle-key app #\n)
    (check "create-dlg-open" (eq (app-dialog-mode app) :create))
    (check "create-dlg-render" (progn (render-desk-dialog app) t))
    (handle-key app :right) ; cycle kind
    (check "create-dlg-render-after-cycle" (progn (render-desk-dialog app) t))
    (handle-key app :esc)
    (check "create-dlg-esc" (null (app-dialog-mode app)))
    ;; Delete Shell / Tab / Space dialog (with safe cancel on Enter & explicit y confirm)
    (select-agent app (first (store-agents st)))
    (handle-key app #\d)
    (check "delete-dlg-open" (and (eq (app-dialog-mode app) :delete)
                                  (eq (app-dlg-kind app) :shell)))
    (check "delete-dlg-render-shell" (progn (render-desk-dialog app) t))
    (handle-key app :right)
    (check "delete-dlg-cycle-tab" (eq (app-dlg-kind app) :tab))
    (handle-key app :right)
    (check "delete-dlg-cycle-space" (eq (app-dlg-kind app) :space))
    (check "delete-dlg-render-space" (progn (render-desk-dialog app) t))
    ;; Safe default: Enter cancels instead of deleting!
    (handle-key app :enter)
    (check "delete-dlg-enter-safe-cancel" (null (app-dialog-mode app)))
    ;; Clear bell flag locally via x
    (setf (agent-attention (first (store-agents st))) t)
    (handle-key app #\x)
    (check "clear-bell-key" (not (agent-attention (first (store-agents st)))))
    ;; Done-unread indicator: working -> idle transition, Unread section at top of tree, Alt+U jump, clear on F3/attach
    (let ((a2 (find-agent st "workstation-01" 102))) ; starts working in demo seed
      (check "unread-starts-false-when-working" (not (agent-done-unread-p st a2)))
      (parse-agent-from-summary
       st
       (json-parse "{\"host\":\"workstation-01\",\"session_id\":102,\"agent\":{\"state\":\"idle\",\"detail\":\"Ready\"}}")
       "workstation-01")
      (check "unread-set-on-working-to-idle" (agent-done-unread-p st a2))
      (check "unread-agents-api" (member a2 (unread-agents)))
      (let ((tnodes (build-desk-tree app)))
        (check "desk-tree-unread-section-first" (eq (desk-node-kind (aref tnodes 0)) :unread))
        (check "render-desk-with-unread" (progn (render-desk app) (render-top-bar app) t)))
      (handle-key app '(:alt #\u))
      (check "alt-u-jumps-to-unread" (eq (current-agent app) a2))
      (switch-room app :transcript)
      (check "unread-clears-on-transcript-view" (not (agent-done-unread-p st a2)))
      (setf (app-room app) :desk)
      (check "desk-tree-hides-unread-when-empty" (not (eq (desk-node-kind (aref (build-desk-tree app) 0)) :unread))))
    ;; SS3 arrow decoding
    (check "decode-ss3-arrows" (equal (decode-key-bytes #(27 79 66 27 79 65)) '(:down :up)))
    ;; Exited/dead tombstones hidden by default, toggled with [e]
    (let ((dead (make-instance 'side2-agent :host "workstation-01" :session-id 999 :space-id 1 :tab-id 11
                               :space-name "lilac-os" :tab-title "dead-tab" :alive nil :state "exited")))
      (push dead (store-agents st))
      (setf (app-desk-show-exited app) nil)
      (check "exited-hidden-by-default" (not (member dead (visible-desk-agents app))))
      (handle-key app #\e)
      (check "exited-shown-after-e" (and (app-desk-show-exited app)
                                         (member dead (visible-desk-agents app))))
      (handle-key app #\e)
      (check "exited-hidden-again-after-e" (not (member dead (visible-desk-agents app)))))))

;; 6c. F2 TERM primary-screen scrollback viewer (agy/claude/codex/bash)
(let* ((tr (cl-side2:make-mock-transport :auto-open-p t :subprotocol cl-side2:+ws-subprotocol-v1+))
       (st (make-instance 'side2-store :transport tr))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 100 20))))
  (setf *app* app)
  (seed-demo-store st)
  (let* ((a (first (store-agents st)))
         (srows (make-array 15 :initial-element nil)))
    (dotimes (i 15)
      (setf (aref srows i) (list (jhash "t" (format nil "LIVE-~2,'0D" i)))))
    (setf (agent-active-screen a) 0
          (agent-rows a) 15
          (agent-screen-rows a) srows
          (app-selected-key app) (agent-key a)
          (app-room app) :terminal)
    ;; Shift+Up enters scrollback even when follow-active / live-len <= view-rows
    (handle-key app '(:shift :up))
    (check "shift-up-enters-scrollback" (= (agent-sb-offset a) 5))
    ;; Simulate terminal.scrollback response (total=40, start_row=0, 40 lines)
    (cl-side2:client-connect (store-client st))
    (cl-side2:client-poll (store-client st))
    (let* ((req-id (send-terminal-scrollback st a 0 240 t))
           (lines (make-array 40)))
      (dotimes (i 40)
        (setf (aref lines i) (jhash "y" i "text" (format nil "HIST-~2,'0D" i))))
      (handle-side2-message
       st
       (jhash "type" "response" "id" req-id "ok" t "request" "terminal.scrollback"
              "result" (jhash "session_id" (agent-session-id a)
                              "total" 40 "start_row" 0 "lines" lines))))
    (check "sb-response-total" (= (agent-sb-total a) 40))
    (check "sb-response-rows" (= (length (agent-sb-rows a)) 40))
    (check "sb-response-clears-pending" (not (agent-sb-pending a)))
    ;; Render combined viewport and verify scrollback line appears
    (render-terminal app)
    (let* ((g (app-grid app))
           (row2 (with-output-to-string (out)
                   (dotimes (x 10)
                     (write-char (aref (cell-grid-chars g) (+ (* 2 (cell-grid-cols g)) x)) out)))))
      (check "sb-render-shows-history" (search "HIST-" row2)))
    ;; PgUp / Shift+Down / Home / Esc navigation
    (handle-key app :pgup)
    (check "pgup-scrolls-deeper" (> (agent-sb-offset a) 5))
    (handle-key app '(:shift :down))
    (check "shift-down-scrolls-back" (< (agent-sb-offset a) 18))
    (handle-key app :home)
    (check "home-jumps-to-top" (= (agent-sb-offset a) 40))
    (handle-key app :esc)
    (check "esc-exits-scrollback-to-live" (= (agent-sb-offset a) 0))
    ;; Typing while scrolled back snaps to live tail
    (handle-key app '(:shift :up))
    (check "reenter-scrollback" (= (agent-sb-offset a) 5))
    (handle-key app #\a)
    (check "typing-snaps-to-live" (= (agent-sb-offset a) 0))
    ;; Shift+Left / Shift+Right pass through to side2d (e.g. Codex) instead of panning pan-x
    (setf (app-pan-x app) 0)
    (handle-key app '(:shift :right))
    (handle-key app '(:shift :left))
    (check "shift-lr-passthrough-no-pan" (= (app-pan-x app) 0))))

;; 6d. Context-aware Rename modal (Shell / Tab / Space) & tab.rename / space.rename
(let* ((st (make-instance 'side2-store))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 100 24))))
  (setf *app* app
        (app-room app) :desk
        (app-desk-view app) :tree)
  (seed-demo-store st)
  (let* ((nodes (build-desk-tree app))
         (tab-node (find :tab nodes :key #'desk-node-kind))
         (ag-node (find :agent nodes :key #'desk-node-kind))
         (sp-node (find :space nodes :key #'desk-node-kind)))
    ;; Focus Tab node -> press R -> defaults to :tab, pre-filled with tab title
    (desk-set-cursor-node! app tab-node)
    (handle-key app #\R)
    (check "rename-modal-opens-on-tab" (and (eq (app-dialog-mode app) :rename)
                                            (eq (app-dlg-kind app) :tab)
                                            (= (app-dlg-field app) 1)))
    (check "rename-modal-renders" (progn (render-desk-dialog app) t))
    (handle-key app '(:ctrl #\u))
    (dolist (ch '(#\g #\l #\i #\s #\h)) (handle-key app ch))
    (handle-key app :enter)
    (check "rename-tab-submits-and-closes" (null (app-dialog-mode app)))
    (check "rename-tab-updates-agents"
           (string= (agent-tab-title (first (desk-node-agents tab-node))) "glish"))
    ;; Focus Agent leaf -> press R -> defaults to :shell -> switch scope to :space -> rename space
    (desk-set-cursor-node! app ag-node)
    (handle-key app #\R)
    (check "rename-modal-opens-on-shell" (eq (app-dlg-kind app) :shell))
    (handle-key app :up)
    (handle-key app :right)
    (check "rename-modal-cycles-to-tab" (eq (app-dlg-kind app) :tab))
    (handle-key app :right)
    (check "rename-modal-cycles-to-space" (eq (app-dlg-kind app) :space))
    (handle-key app '(:ctrl #\u))
    (dolist (ch '(#\L #\I #\L #\A #\C)) (handle-key app ch))
    (handle-key app :enter)
    (check "rename-space-updates-store"
           (string= (space-name-for st (agent-host (desk-node-agent ag-node))
                                    (agent-space-id (desk-node-agent ag-node)))
                    "LILAC"))
    ;; Focus Space node -> press R -> defaults to :space -> Esc cancels
    (desk-set-cursor-node! app sp-node)
    (handle-key app #\R)
    (check "rename-modal-opens-on-space" (eq (app-dlg-kind app) :space))
    (handle-key app :esc)
    (check "rename-modal-esc-cancels" (null (app-dialog-mode app))))
  ;; S3 wake detection via wall-clock jump schedules clean WS reconnect & F2 reattach
  (let ((ws (make-ws-client :host "127.0.0.1" :port 8782 :path "/v1" :token "t")))
    (setf (store-ws st) ws
          (app-room app) :terminal
          (app-last-wall-sec app) 1000
          (app-next-reconnect-ms app) 0
          (app-reattach-on-welcome app) nil)
    (check "wake-no-jump-noop" (not (detect-wake-and-schedule-reconnect app 1002 5000)))
    (check "wake-jump-schedules-reconnect" (detect-wake-and-schedule-reconnect app 1120 5200))
    (check "wake-sets-reattach" (and (app-reattach-on-welcome app)
                                     (= (app-next-reconnect-ms app) 6700))))
  ;; TUI-blocked (screen:question without MCP side2_ask_user) renders amber card in F1 Desk
  (let ((a (first (store-agents st))))
    (setf (store-questions st) nil
          (agent-state a) "blocked"
          (agent-detail a) "Question 1/5: How would you like to handle 3D models?"
          (app-room app) :desk
          (app-desk-view app) :flat
          (app-selected-key app) (agent-key a))
    (check "tui-blocked-in-blocked-agents" (member a (blocked-agents)))
    (check "tui-blocked-renders-card" (progn (render-desk app) (render-top-bar app) t)))
  ;; Switchyard AI Quota parsing + F6 HW / Top Bar rendering
  (let* ((sy (app-sy app))
         (payload (json-parse
                   "{\"lowest_pct\":44.9,\"providers\":[{\"id\":\"claude\",\"name\":\"Claude\",\"bar_pct\":72.0,\"bar_text\":\"72%\",\"is_stale\":false,\"last_seen_text\":\"10m ago\",\"items\":[{\"label\":\"Claude 7d\",\"kind\":\"percent\",\"available\":true,\"remaining_pct\":72.0,\"display_value\":\"72%\",\"resets_in_text\":\"resets in 2d 9h\"}]},{\"id\":\"agy\",\"name\":\"Antigravity\",\"bar_pct\":45.0,\"bar_text\":\"45%\",\"is_stale\":false,\"items\":[{\"label\":\"Agy Gemini 5h\",\"kind\":\"percent\",\"available\":true,\"remaining_pct\":97.0,\"display_value\":\"97%\",\"resets_in_text\":\"resets in 4h 32m\"},{\"label\":\"Agy Gemini 7d\",\"kind\":\"percent\",\"available\":true,\"remaining_pct\":45.0,\"display_value\":\"45%\",\"resets_in_text\":\"resets in 3h 33m\"}]},{\"id\":\"codex\",\"name\":\"Codex\",\"bar_pct\":100.0,\"bar_text\":\"100%\",\"credits_compact\":\"1.7k\",\"is_stale\":false,\"items\":[{\"label\":\"Codex 7d\",\"kind\":\"percent\",\"available\":true,\"remaining_pct\":100.0,\"display_value\":\"100%\",\"resets_in_text\":\"resets in 6d 23h\"}]}]}")))
    (setf (sy-store-url sy) "https://switchyard.test:8712")
    (parse-sy-quota! sy payload)
    (check "sy-quota-count" (= (length (sy-store-quotas sy)) 3))
    (check "sy-quota-lowest" (< (abs (- (sy-store-quota-lowest-pct sy) 44.9)) 0.1))
    (check "sy-quota-compact-reset" (string= (sy-q-reset-text (first (sy-store-quotas sy))) "2d 9h"))
    (check "sy-quota-sub-summary" (search "Gemini 7d:45%" (sy-q-sub-summary (second (sy-store-quotas sy)))))
    (check "sy-quota-credits" (string= (sy-q-credits (third (sy-store-quotas sy))) "1.7k"))
    (setf (app-room app) :field)
    (check "sy-quota-renders-in-f6" (progn (render-field app) (render-top-bar app) t)))
  ;; F1 Desk Recently Active dynamic filter ([f])
  (let* ((ags (store-agents st))
         (a-hot (first ags))
         (a-old (second ags)))
    (dolist (a ags)
      (setf (agent-state a) "idle" (agent-attention a) nil (agent-unread a) nil
            (agent-last-active-ms a) 0))
    (setf (store-questions st) nil
          (app-room app) :desk
          (app-desk-view app) :tree
          (app-desk-recent-only app) nil)
    (touch-agent-activity! a-hot (safe-now-ms))
    (handle-key app #\f)
    (check "desk-recent-toggle-on" (app-desk-recent-only app))
    (check "desk-recent-includes-hot" (member a-hot (visible-desk-agents app)))
    (check "desk-recent-excludes-quiet" (not (member a-old (visible-desk-agents app))))
    (check "fuzzy-still-searches-all" (member a-old (fuzzy-matches app)))
    (check "desk-recent-renders" (progn (render-desk app) t))
    ;; Live activity on a-old dynamically brings it into Recent view
    (touch-agent-activity! a-old (safe-now-ms))
    (check "desk-recent-dynamic-entry" (member a-old (visible-desk-agents app)))
    (handle-key app #\f)
    (check "desk-recent-toggle-off" (not (app-desk-recent-only app))))
  ;; F6 HW Power Profile cycle & render
  (check "power-profile-cycle"
         (and (eq (next-power-profile :cool) :balanced)
              (eq (next-power-profile :balanced) :turbo)
              (eq (next-power-profile :turbo) :cool)))
  (setf (hw-snapshot-power-profile (app-hw app)) :cool
        (app-room app) :field)
  (check "power-profile-renders-in-f6" (progn (render-field app) t))
  ;; F4 GLISH embedded shell + pure Lisp + history + Ctrl+O full-TTY escape
  (setf (app-room app) :listener
        (app-repl-log app) nil
        (app-repl-history app) nil
        (app-repl-hist-idx app) -1
        (app-want-tty-shell app) nil)
  (check "glish-loaded-in-image" (glish-available-p))
  (check "pure-lisp-detect-lisp" (pure-lisp-form-p "(+ 40 2)"))
  (check "pure-lisp-detect-shell" (not (pure-lisp-form-p "ls -la /tmp")))
  (check "pure-lisp-detect-subshell" (not (pure-lisp-form-p "(cd /tmp && pwd)")))
  (eval-lisp-string app "echo hello-glish | tr a-z A-Z")
  (check "glish-posix-pipeline" (search "HELLO-GLISH" (cdr (first (app-repl-log app)))))
  (eval-lisp-string app "echo ,(+ 40 2)")
  (check "glish-inline-lisp" (string= (cdr (first (app-repl-log app))) "42"))
  (eval-lisp-string app "echo ,(length (agents))")
  (check "glish-cadrlet-symbols" (string= (cdr (first (app-repl-log app)))
                                          (format nil "~D" (length (agents)))))
  (eval-lisp-string app "(+ 10 5)")
  (check "f4-bare-lisp-still-works" (string= (cdr (first (app-repl-log app))) "15"))
  ;; History Up/Down & Ctrl+O & Ctrl+L
  (handle-key app :up)
  (check "f4-history-up" (string= (app-repl-input app) "(+ 10 5)"))
  (handle-key app '(:ctrl #\o))
  (check "f4-ctrl-o-sets-tty-shell" (app-want-tty-shell app))
  (check "f4-glish-renders" (progn (render-listener app) t))
  (handle-key app '(:ctrl #\l))
  (check "f4-ctrl-l-clears" (null (app-repl-log app))))

;; 6h. Perf optimizations + Matrix/Cyberdeck Juice pass
(let* ((st (make-instance 'side2-store))
       (g (make-grid 128 35))
       (app (make-instance 'cadrlet-app :store st :grid g)))
  (setf *app* app)
  (seed-demo-store st)
  ;; 1. Empty-diff short-circuit emits "" (0 bytes -> 0 foot/cage wakeups)
  (grid-clear g (theme-color :matrix :fg) (theme-color :matrix :bg))
  (grid-put g 2 4 "PHOSPHOR ONLINE" (theme-color :matrix :green) (theme-color :matrix :bg) +attr-bold+)
  (let ((first-ansi (grid-diff-ansi g))
        (second-ansi (grid-diff-ansi g)))
    (check "grid-diff-first-nonempty" (> (length first-ansi) 20))
    (check "grid-diff-unchanged-is-empty" (zerop (length second-ansi))))
  ;; 2. Double-line cyberdeck box helper
  (grid-draw-box g 5 10 8 30 (theme-color :matrix :cyan) (theme-color :matrix :bg2)
                 :double t :shadow-bg (theme-color :matrix :bg))
  (check "draw-box-top-left" (char= (aref (cell-grid-chars g) (+ (* 5 128) 10)) #\╔))
  (check "draw-box-bot-right" (char= (aref (cell-grid-chars g) (+ (* 12 128) 39)) #\╝))
  ;; 3. :matrix theme in cycle-theme, interactor, and parse-theme-arg
  (check "matrix-theme-defined" (not (null (assoc :matrix *themes*))))
  (check "parse-theme-matrix" (eq (parse-theme-arg "matrix") :matrix))
  (setf (app-theme app) :amber)
  (cycle-theme app)
  (check "cycle-amber-to-matrix" (eq (app-theme app) :matrix))
  (cycle-theme app)
  (check "cycle-matrix-to-paper" (eq (app-theme app) :paper))
  (run-interactor-command app "theme matrix")
  (check "interactor-theme-matrix" (eq (app-theme app) :matrix))
  ;; 4. Matrix Digital Rain screensaver + in-place [m] and [F9] toggles
  (screensaver t)
  (check "saver-default-matrix" (eq (app-saver-mode app) :matrix))
  (render-screensaver app)
  (handle-key app #\m)
  (check "saver-m-toggles-constellation" (and (app-screensaver-on app) (eq (app-saver-mode app) :constellation)))
  (render-screensaver app)
  (handle-key app #\m)
  (check "saver-m-toggles-back-matrix" (and (app-screensaver-on app) (eq (app-saver-mode app) :matrix)))
  (handle-key app :f9)
  (check "saver-f9-keeps-saver-on" (and (app-screensaver-on app) (eq (app-theme app) :paper)))
  (handle-key app #\Space)
  (check "saver-other-key-wakes" (not (app-screensaver-on app)))
  ;; 5. Zero-alloc counters & adaptive poll-fds timeout
  (check "count-blocked-matches" (= (count-blocked-agents st) (length (blocked-agents))))
  (check "any-working-matches" (not (null (any-working-agent-p st))))
  ;; Idle on :field with no blocked/flash -> 2000ms deep sleep
  (setf (app-room app) :field
        (app-prev-blocked app) 0
        (app-next-reconnect-ms app) 0
        (app-rx-flash-ms app) 0
        (app-tx-flash-ms app) 0
        (app-action-flash-ms app) 0)
  (check "adaptive-poll-deep-sleep-2000" (= (compute-poll-timeout-ms app 1000) 2000))
  ;; Working agent visible on :desk -> 220ms
  (setf (app-room app) :desk)
  (check "adaptive-poll-desk-working-220" (= (compute-poll-timeout-ms app 1000) 220))
  ;; TX/RX LED flash on :field -> 220ms until expiry
  (setf (app-room app) :field)
  (pulse-rx-led app 300)
  (check "adaptive-poll-rx-flash-220" (= (compute-poll-timeout-ms app) 220))
  ;; 6. Double-line cyberdeck modals render cleanly
  (open-fuzzy-picker app)
  (check "fuzzy-double-box-renders" (progn (render-fuzzy-overlay app) t))
  (setf (app-fuzzy-open app) nil)
  (setf (app-dialog-mode app) :rename (app-dlg-kind app) :tab (app-dlg-name app) "matrix-ui")
  (check "rename-double-box-renders" (progn (render-desk-dialog app) t))
  (setf (app-dialog-mode app) nil)
  ;; 7. 100-frame Eee PC 128x35 F2 TERM run-painting + grid-diff micro-benchmark
  (let* ((sample-runs (list (jhash "t" "swatson@cadrlet:~/Repos/lilac/cadrlet$ " "fg" "#2DE2A6" "a" 1)
                            (jhash "t" "sbcl --eval '(format t \"~A\" :matrix)'  ;; zero-alloc run paint" "fg" "#E8F5EC")))
         (t0 (safe-now-ms)))
    (dotimes (frame 100)
      (loop for gy from 2 below 34 do
        (paint-terminal-runs g gy sample-runs 0 128 #xE8F5EC #x06100A))
      ;; Modify 1 cell per frame like a blinking cursor/spinner
      (grid-put g 2 0 (if (evenp frame) "▸" "◂") #x49FF8A #x06100A +attr-bold+ 1)
      (grid-diff-ansi g))
    (let ((elapsed (max 0 (- (safe-now-ms) t0))))
      (format t "PERF BENCH (100x 128x35 F2 TERM run-paint + diff): ~D ms (~,2F ms/frame)~%"
              elapsed (/ elapsed 100.0))
      (check "perf-bench-100-frames-fast" (< elapsed 2000)))))

;; 6i. Fullscreen transitions, live pointer config, and SGR-1006 mouse UI
(let* ((st (make-instance 'side2-store))
       (g (make-grid 128 35))
       (app (make-instance 'cadrlet-app :store st :grid g)))
  (setf *app* app)
  (seed-demo-store st)
  ;; 1. SGR-1006 mouse byte decoding
  (let* ((s-press (sb-ext:string-to-octets (format nil "~C[<0;14;1M" #\Escape)))
         (s-rel   (sb-ext:string-to-octets (format nil "~C[<0;14;1m" #\Escape)))
         (s-wup   (sb-ext:string-to-octets (format nil "~C[<64;10;5M" #\Escape)))
         (s-wdn   (sb-ext:string-to-octets (format nil "~C[<65;10;5M" #\Escape))))
    (check "mouse-parse-left-press" (equal (first (decode-key-bytes s-press)) '(:mouse :left 13 0 :press)))
    (check "mouse-parse-left-release" (equal (first (decode-key-bytes s-rel)) '(:mouse :left 13 0 :release)))
    (check "mouse-parse-wheel-up" (equal (first (decode-key-bytes s-wup)) '(:mouse :wheel-up 9 4 :press)))
    (check "mouse-parse-wheel-down" (equal (first (decode-key-bytes s-wdn)) '(:mouse :wheel-down 9 4 :press))))
  ;; 2. Pointer sensitivity & tap-to-click config file roundtrip
  (let ((tmp-ptr "/tmp/cadrlet-test-pointer.conf"))
    (multiple-value-bind (ws wt) (write-pointer-config 1.65 nil tmp-ptr)
      (check "pointer-write-speed" (< (abs (- ws 1.65)) 0.01))
      (check "pointer-write-tap-off" (null wt)))
    (multiple-value-bind (rs rt) (read-pointer-config tmp-ptr)
      (check "pointer-read-speed" (< (abs (- rs 1.65)) 0.01))
      (check "pointer-read-tap-off" (null rt)))
    (multiple-value-bind (cs ct) (write-pointer-config 15.0 t tmp-ptr)
      (declare (ignore ct))
      (check "pointer-clamps-max-8.0" (< (abs (- cs 8.0)) 0.01)))
    (ignore-errors (delete-file tmp-ptr)))
  ;; 3. Transition style cycling & grid snap/restore
  (check "transition-default-wipe" (eq (app-transition-style app) :wipe))
  (run-interactor-command app "transition decode")
  (check "transition-interactor-decode" (eq (app-transition-style app) :decode))
  (check "transition-next-curtain" (eq (next-transition-style :decode) :curtain))
  (let ((snap (snapshot-grid-cells g)))
    (grid-put g 2 2 "TEMP" #xffffff #x000000)
    (restore-grid-cells g snap)
    (check "grid-snap-restore-ok" (= (length (aref snap 0)) (* 128 35))))
  ;; 4. Clickable Row-0 room tabs & F6 HW hitboxes
  (setf (app-room app) :desk)
  (render-app-to-grid app)
  (let ((f6-hb (find '(:room :field) (app-ui-hitboxes app) :key #'fourth :test #'equal)))
    (check "row0-f6-hitbox-registered" (not (null f6-hb)))
    (when f6-hb
      (handle-key app (list :mouse :left (second f6-hb) (first f6-hb) :press))
      (check "click-row0-switches-to-field" (eq (app-room app) :field))))
  (render-app-to-grid app)
  (let ((fx-hb (find :cycle-fx (app-ui-hitboxes app) :key #'fourth :test #'equal))
        (ms-hb (find :toggle-mouse (app-ui-hitboxes app) :key #'fourth :test #'equal)))
    (check "f6-fx-hitbox-registered" (not (null fx-hb)))
    (check "f6-mouse-hitbox-registered" (not (null ms-hb)))
    (when fx-hb
      (handle-key app (list :mouse :left (second fx-hb) (first fx-hb) :press))
      (check "click-fx-cycles-to-curtain" (eq (app-transition-style app) :curtain)))
    (when ms-hb
      (handle-key app (list :mouse :left (second ms-hb) (first ms-hb) :press))
      (check "click-mouse-toggles-off" (not (app-mouse-enabled app)))))
  ;; 5. F7 Docs chapter click & F2 TERM scroll-wheel
  (switch-room app :docs)
  (render-app-to-grid app)
  (let ((doc-hb (find '(:docs-topic 3) (app-ui-hitboxes app) :key #'fourth :test #'equal)))
    (check "f7-topic-hitbox-registered" (not (null doc-hb)))
    (when doc-hb
      (handle-key app (list :mouse :left (second doc-hb) (first doc-hb) :press))
      (check "click-f7-topic-selects" (= (app-docs-topic app) 3))))
  (switch-room app :terminal)
  (let ((a (current-agent app)))
    (setf (agent-active-screen a) 0 (agent-sb-offset a) 0)
    (handle-key app '(:mouse :wheel-up 20 10 :press))
    (check "f2-wheel-up-scrolls-back" (= (agent-sb-offset a) 5))
    (handle-key app '(:mouse :right 20 10 :press))
    (check "f2-right-click-snaps-live" (= (agent-sb-offset a) 0))))

(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (st (make-instance 'side2-store :transport tr :protocol :v2))
       (client (store-client st))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 24)))
       (a (make-instance 'side2-agent :host "local" :session-id 8))
       (b (make-instance 'side2-agent :host "remote" :session-id 8)))
  (cl-side2:client-connect client)
  (cl-side2:client-poll client 1000)
  (setf (store-agents st) (list a b) (store-is-fleet st) t (app-room app) :transcript)
  (sync-transcript-view app)
  (sync-transcript-view app)
  (setf (app-selected-key app) (agent-key b))
  (sync-transcript-view app)
  (switch-room app :desk)
  (let ((wire (mapcar (lambda (p) (json-parse (cdr p))) (cl-side2:mock-transport-sent-messages tr))))
    (check "transcript-switch-host-and-leave-releases-exactly-once"
           (equal (mapcar (lambda (msg) (list (jget msg "type") (jget msg "host"))) wire)
                  '(("transcript.subscribe" "local") ("transcript.unsubscribe" "local")
                    ("transcript.subscribe" "remote") ("transcript.unsubscribe" "remote")))))
  (setf (app-selected-key app) (agent-key a) (app-room app) :transcript)
  (flet ((feed (start end epoch)
           (cl-side2::%reduce-transcript-entries
            client (cl-side2:jhash
                    "session_id" "8" "peer_id" "local" "epoch" epoch
                    "entries" (coerce (loop for i from start below end
                                           collect (cl-side2:jhash "uid" (write-to-string i) "rev" 1
                                                                   "display_pos" i "role" "user" "text" "hello"))
                                      'vector)))))
    (feed 0 170 1)
    (setf (app-tx-follow app) nil (app-tx-scroll app) 40)
    (render-transcript app)
    (let ((anchor (third (app-tx-anchor app))))
      (feed 170 171 1)
      (render-transcript app)
      (check "transcript-reader-preserves-scroll-under-trimming"
             (and (eq anchor (third (app-tx-anchor app))) (= 38 (app-tx-scroll app))
                  (= 160 (length (agent-tx-turns a))) (= 160 (hash-table-count (agent-tx-index a))))))
    (feed 0 1 2)
    (check "transcript-window-resets"
           (and (= 1 (length (agent-tx-turns a))) (= 1 (hash-table-count (agent-tx-index a)))
                (not (agent-tx-partial a))))))

(let* ((paste-text (format nil "q~%~C[11~C~A" #\Escape #\~ "🍃"))
       (paste (concatenate '(vector (unsigned-byte 8)) #(27 91 50 48 48 126)
                           (cl-side2:string-to-utf8-octets paste-text) #(27 91 50 48 49 126))))
  (flet ((split-ok (bytes expected)
           (loop for cut from 0 to (length bytes)
                 always (let ((reader (make-key-reader)))
                          (equal expected
                                 (append (feed-key-bytes reader bytes cut 0)
                                         (feed-key-bytes reader (subseq bytes cut) (- (length bytes) cut) 1)
                                         (flush-key-reader reader 1500)))))))
    (check "keys-every-split"
           (and (split-ok #(27 91 65) '(:up))
                (split-ok #(27 91 53 59 50 126) '((:shift :pgup)))
                (split-ok #(27 79 81) '(:f2))
                (split-ok #(27 91 91 65) '(:f1))
                (split-ok #(27 91 91 69) '(:f5))
                (split-ok (cl-side2:string-to-utf8-octets "aé☀😍") (coerce "aé☀😍" 'list))
                (split-ok (cl-side2:string-to-utf8-octets (format nil "~Cé" #\Escape)) '((:alt #\é)))
                (split-ok paste (list (list :paste paste-text)))))
    (let ((reader (make-key-reader)))
      (check "standalone-escape-deadline"
             (and (null (feed-key-bytes reader #(27) 1 10))
                  (= 40 (key-reader-wait-ms reader 20 2000))
                  (null (flush-key-reader reader 59))
                  (equal '(:esc) (flush-key-reader reader 60))))
      (check "paste-oversize-drains-through-terminator"
             (and (null (feed-key-bytes reader #(27 91 50 48 48 126) 6 0))
                  (null (feed-key-bytes reader (make-array (1+ +max-paste-bytes+)
                                                         :element-type '(unsigned-byte 8)
                                                         :initial-element 113)
                                        (1+ +max-paste-bytes+) 1))
                  (equal '(:paste-too-large #\x)
                         (feed-key-bytes reader #(27 91 50 48 49 126 120) 7 2))))))
  (let* ((tr (cl-side2:make-mock-transport :max-send-bytes 32))
         (st (make-instance 'side2-store :transport tr :protocol :v2))
         (client (store-client st))
         (app (make-instance 'cadrlet-app :store st :grid (make-grid 120 24)))
         (a (make-instance 'side2-agent :host "local" :session-id 1))
         (b (make-instance 'side2-agent :host "local" :session-id 2)))
    (cl-side2:client-connect client)
    (cl-side2:client-poll client 10)
    (setf (store-agents st) (list a b) (app-room app) :terminal)
    (handle-key app #\x)
    (check "queue-full-keeps-key-and-redraw-live"
           (and (app-unsent-key app) (search "Queue full" (app-last-echo app))
                (null (cl-side2:mock-transport-sent-messages tr))
                (progn (render-app-to-grid app) t)))
    (handle-key app #\y)
    (handle-key app :enter)
    (check "held-text-never-includes-enter"
           (equal (fourth (app-unsent-key app)) '(:text "xy")))
    (handle-key app :f12) (handle-key app #\d)
    (handle-key app (list :paste paste-text))
    (setf (app-selected-key app) (agent-key b) (cl-side2::mock-max-send-bytes tr) 32768)
    (handle-key app :f12) (handle-key app #\r)
    (check "no-cross-target-paste" (and (app-unsent-key app)
                                       (null (cl-side2:mock-transport-sent-messages tr))))
    (setf (app-selected-key app) (agent-key a))
    (handle-key app :f12) (handle-key app #\r)
    (let* ((wire (cl-side2:mock-transport-sent-messages tr))
           (msg (and wire (json-parse (cdar wire)))))
      (check "explicit-retry-sends-one-paste-no-submit"
             (and (null (app-unsent-key app)) (= 1 (length wire))
                  (equal (jget msg "type") "terminal.paste")
                  (equal (jget msg "text") paste-text))))
    (cl-side2:mock-transport-clear-sent tr)
    (handle-key app :f11) (handle-key app :f1)
    (handle-key app #\a)
    (check "terminal-quoted-shortcut-and-following-key"
           (and (eq (app-room app) :terminal)
                (equal (mapcar (lambda (p) (jget (json-parse (cdr p)) "type"))
                               (cl-side2:mock-transport-sent-messages tr))
                       '("terminal.key" "terminal.input"))))
    (setf (app-room app) :listener)
    (handle-key app (list :paste paste-text))
    (check "paste-never-submits-listener" (string= (app-repl-input app) paste-text))
    (setf (app-room app) :notebook (app-note-focus app) :editor
          (app-note-vim-mode app) :insert (app-note-lines app) (list "ab") (app-note-col app) 1)
    (handle-key app (list :paste (format nil "x~%y")))
    (check "notebook-paste-single-undo" (and (equal '("ax" "yb") (app-note-lines app))
                                             (= 1 (length (app-note-undo-stack app)))))))

;; 6j. Phase 2.3 cl-side2/core integration: v1+v2 reduction, lifecycle, S2F2, TranscriptStream,
;;     CRUD via mock-transport, scrollback resilience, handshake, token fallback & PAM greeter isolation
(let* ((tr-v2 (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (st-v2 (make-instance 'side2-store :transport tr-v2 :protocol :v2))
       (cl-v2 (store-client st-v2))
       (big-sid 9007199254740993)) ; > 2^53 lossless uint64
  (cl-side2:client-connect cl-v2)
  (cl-side2:client-poll cl-v2 1000)
  (check "cl-side2-v2-connected" (and (cl-side2:client-connected-p cl-v2)
                                      (eq (store-protocol st-v2) :v2)))
  ;; v2 welcome with decimal-string uint64 IDs, epoch & cursor
  (handle-side2-raw-message
   st-v2
   (format nil "{\"type\":\"welcome\",\"protocol\":\"side2.v2\",\"peer_id\":\"workstation-01\",\"daemon_id\":\"77\",\"epoch\":\"4\",\"cursor\":\"100\",
     \"spaces\":[{\"space_id\":\"10\",\"name\":\"lilac\",\"cwd\":\"/src\"}],
     \"tabs\":[{\"tab_id\":\"20\",\"space_id\":\"10\",\"title\":\"claude\",\"panes\":[{\"kind\":\"terminal\",\"session_id\":\"~D\",\"pane_name\":\"Main\"}]}],
     \"terminals\":[{\"session_id\":\"~D\",\"space_id\":\"10\",\"tab_id\":\"20\",\"cols\":120,\"rows\":35,\"alive\":true,\"harness\":\"claude\",\"agent\":{\"state\":\"working\",\"detail\":\"building\"}}],
     \"questions\":[]}" big-sid big-sid))
  (let ((a (find-agent st-v2 "workstation-01" big-sid)))
    (check "v2-welcome-lossless-u64-agent"
           (and a (= (agent-session-id a) big-sid)
                (string= (agent-space-name a) "lilac")
                (string= (agent-pane-name a) "Main")
                (= (cl-side2:fleet-epoch (cl-side2:client-fleet cl-v2)) 4)
                (= (cl-side2:fleet-cursor (cl-side2:client-fleet cl-v2)) 100)))
    ;; v2 lifecycle events: terminal.created -> terminal.detached -> terminal.exited -> terminal.removed
    (handle-side2-raw-message
     st-v2
     "{\"type\":\"event\",\"event\":\"terminal.created\",\"epoch\":\"4\",\"cursor\":\"101\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"501\",\"space_id\":\"10\",\"cols\":80,\"rows\":24,\"alive\":true,\"harness\":\"codex\",\"title\":\"codex\"}}")
    (let ((a501 (find-agent st-v2 "workstation-01" 501)))
      (check "v2-lifecycle-created" (and a501 (agent-alive a501) (string= (agent-harness a501) "codex"))))
    (handle-side2-raw-message
     st-v2
     "{\"type\":\"event\",\"event\":\"terminal.detached\",\"epoch\":\"4\",\"cursor\":\"102\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"501\"}}")
    (check "v2-lifecycle-detached-retained"
           (let ((s501 (cl-side2:fleet-find-session (cl-side2:client-fleet cl-v2) 501 :peer-id "workstation-01")))
             (and (find-agent st-v2 "workstation-01" 501)
                  s501 (eq (cl-side2:session-lifecycle s501) :detached))))
    (handle-side2-raw-message
     st-v2
     "{\"type\":\"event\",\"event\":\"terminal.exited\",\"epoch\":\"4\",\"cursor\":\"103\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"501\",\"exit_status\":0}}")
    (let ((a501 (find-agent st-v2 "workstation-01" 501)))
      (check "v2-lifecycle-exited-retained"
             (and a501 (not (agent-alive a501)) (string= (agent-state a501) "exited") (= (agent-exit-status a501) 0))))
    (handle-side2-raw-message
     st-v2
     "{\"type\":\"event\",\"event\":\"terminal.removed\",\"epoch\":\"4\",\"cursor\":\"104\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"501\"}}")
    (check "v2-lifecycle-removed-tombstoned"
           (and (null (find-agent st-v2 "workstation-01" 501))
                (not (null (cl-side2:fleet-find-session (cl-side2:client-fleet cl-v2) 501
                                                        :peer-id "workstation-01" :include-removed t)))))
    ;; v2 S2F2 binary terminal frame -> direct zero-churn agent-v2-grid (no agent-screen-rows churn)
    (let ((s2f2 (cl-side2:encode-s2f2-frame
                 :snapshot t :cols 40 :rows 6 :cursor-x 5 :cursor-y 1 :cursor-visible t
                 :session-id big-sid :generation 9
                 :dirty-rows (list
                              (cons 0 (list (list :fg-tag 2 :fg-r #x84 :fg-g #xC6 :fg-b #xD1 :text "S2F2> ")
                                            (list :fg-tag 1 :fg-r 2 :text "ok")))
                              (cons 1 (list (list :text "line2")))))))
      (handle-side2-binary-frame st-v2 s2f2)
      (check "v2-s2f2-binary-projected"
             (and (agent-v2-grid a)
                  (= (cl-side2:grid-rows (agent-v2-grid a)) 6)
                  (string= (cl-side2:grid-row-text (agent-v2-grid a) 0) "S2F2> ok")
                  (string= (cl-side2:grid-row-text (agent-v2-grid a) 1) "line2")
                  (= (agent-generation a) 9)
                  (= (agent-cursor-x a) 5)
                  (= (agent-cursor-y a) 1))))
    ;; v2 daemon-side TranscriptStream monotonic upsert -> projected into agent-tx-turns
    (handle-side2-raw-message
     st-v2
     (format nil "{\"type\":\"event\",\"event\":\"transcript.entries\",\"epoch\":\"4\",\"cursor\":\"105\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"~D\",\"epoch\":\"1\",\"change_cursor\":\"10\",
         \"entries\":[{\"uid\":\"u1\",\"display_pos\":0,\"rev\":1,\"role\":\"user\",\"text\":\"Run checks\"},
                      {\"uid\":\"t1\",\"display_pos\":1,\"rev\":1,\"role\":\"tool\",\"kind\":\"tool\",\"tool_name\":\"bash\",\"status\":\"running\",\"detail\":\"make test\"}]}}"
             big-sid))
    (check "v2-transcript-initial"
           (and (= (length (agent-tx-turns a)) 2)
                (string= (transcript-turn-role (first (agent-tx-turns a))) "USER")
                (search "running" (transcript-turn-summary (second (agent-tx-turns a))))))
    (setf (transcript-turn-open (second (agent-tx-turns a))) t)
    ;; Revise t1 rev 2 (complete), then send stale rev 1 (must NOT overwrite rev 2!)
    (handle-side2-raw-message
     st-v2
     (format nil "{\"type\":\"event\",\"event\":\"transcript.entries\",\"epoch\":\"4\",\"cursor\":\"106\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"~D\",\"epoch\":\"1\",\"change_cursor\":\"11\",
         \"entries\":[{\"uid\":\"t1\",\"display_pos\":1,\"rev\":2,\"role\":\"tool\",\"kind\":\"tool\",\"tool_name\":\"bash\",\"status\":\"complete\",\"detail\":\"256 passed\"}]}}"
             big-sid))
    (handle-side2-raw-message
     st-v2
     (format nil "{\"type\":\"event\",\"event\":\"transcript.entries\",\"epoch\":\"4\",\"cursor\":\"107\",
       \"data\":{\"peer_id\":\"workstation-01\",\"session_id\":\"~D\",\"epoch\":\"1\",\"change_cursor\":\"12\",
         \"entries\":[{\"uid\":\"t1\",\"display_pos\":1,\"rev\":1,\"role\":\"tool\",\"kind\":\"tool\",\"tool_name\":\"bash\",\"status\":\"running\",\"detail\":\"stale\"}]}}"
             big-sid))
    (check "v2-transcript-fold-preserved" (transcript-turn-open (second (agent-tx-turns a))))
    (check "v2-transcript-monotonic-rev"
           (and (= (length (agent-tx-turns a)) 2)
                (string= (transcript-turn-summary (second (agent-tx-turns a))) "bash")
                (string= (transcript-turn-detail (second (agent-tx-turns a))) "256 passed")))
    ;; v2 CRUD request wire format: decimal-string IDs + non-idempotent disconnect safety
    (cl-side2:mock-transport-clear-sent tr-v2)
    (send-space-create st-v2 "workstation-01" "NewSpace" :cwd "/tmp" :template "claude")
    (send-tab-create st-v2 10 "shell" :host "workstation-01" :title "Work")
    (side2-rename-space st-v2 "workstation-01" 10 "RenamedSpace")
    (side2-rename-tab st-v2 "workstation-01" 20 "RenamedTab")
    (send-terminal-close st-v2 a)
    (send-tab-close st-v2 "workstation-01" 20)
    (send-space-delete st-v2 "workstation-01" 10)
    (let* ((sent-msgs (mapcar (lambda (p) (json-parse (cdr p)))
                              (cl-side2:mock-transport-sent-messages tr-v2)))
           (m-sc (first sent-msgs))
           (m-tc (second sent-msgs))
           (m-sr (third sent-msgs))
           (m-tr (fourth sent-msgs))
           (m-tcl (fifth sent-msgs))
           (m-tabcl (sixth sent-msgs))
           (m-sd (seventh sent-msgs)))
      (check "v2-crud-7-requests-emitted" (= (length sent-msgs) 7))
      (check "v2-crud-string-ids"
             (and (stringp (jget m-sc "id"))
                  (string= (jget m-sc "type") "space.create")
                  (string= (jget m-tc "type") "terminal.create")
                  (string= (jget m-sr "space_id") "10")
                  (string= (jget m-tr "tab_id") "20")
                  (string= (jget m-tcl "session_id") (format nil "~D" big-sid))
                  (string= (jget m-tabcl "tab_id") "20")
                  (string= (jget m-sd "space_id") "10"))))
    ;; Scrollback pending flag clears cleanly on disconnect AND stale scrollback reply does not crash
    (send-terminal-scrollback st-v2 a 0 50 nil)
    (check "sb-pending-set-before-disconnect" (agent-sb-pending a))
    (store-handle-disconnect st-v2 :reason "link dropped" :now-ms 5000)
    (check "disconnect-clears-pending-and-sb"
           (and (not (agent-sb-pending a))
                (zerop (cl-side2:client-pending-count cl-v2))
                (zerop (hash-table-count (store-pending-reqs st-v2)))))
    (check "stale-scrollback-raw-safe"
           (progn
             (handle-side2-raw-message
              st-v2
              "{\"type\":\"response\",\"id\":\"99999\",\"ok\":true,\"request\":\"terminal.scrollback\",\"result\":{\"total\":10,\"start_row\":0,\"lines\":[]}}")
             t))
    ;; Epoch mismatch triggers needs-resync-p
    (handle-side2-raw-message
     st-v2
     "{\"type\":\"event\",\"event\":\"workspace.updated\",\"epoch\":\"99\",\"cursor\":\"1\",\"data\":{\"spaces\":[],\"tabs\":[]}}")
    (check "v2-epoch-mismatch-resync"
           (and (cl-side2:client-needs-resync-p cl-v2)
                (eq (cl-side2:client-resync-reason cl-v2) :epoch-mismatch)))))

;; RFC 6455 handshake verification for both v1 (legacy optional subproto) and v2 (strict subproto + 401 auth)
(multiple-value-bind (req-v1 key-v1 acc-v1)
    (cl-side2:ws-build-handshake-request :path "/v1" :host "192.0.2.2" :port 8782
                                         :subprotocol cl-side2:+ws-subprotocol-v1+ :token "tok123")
  (declare (ignore key-v1))
  (let ((req-str (sb-ext:octets-to-string req-v1 :external-format :latin-1))
        (resp-no-sub (sb-ext:string-to-octets
                      (format nil "HTTP/1.1 101 Switching Protocols~C~CUpgrade: websocket~C~CConnection: Upgrade~C~CSec-WebSocket-Accept: ~A~C~C~C~C"
                              #\Return #\Newline #\Return #\Newline #\Return #\Newline acc-v1 #\Return #\Newline #\Return #\Newline)
                      :external-format :latin-1))
        (resp-401 (sb-ext:string-to-octets
                   (format nil "HTTP/1.1 401 Unauthorized~C~CContent-Length: 0~C~C~C~C"
                           #\Return #\Newline #\Return #\Newline #\Return #\Newline)
                   :external-format :latin-1)))
    (check "ws-handshake-v1-headers"
           (and (search "Sec-WebSocket-Protocol: side2.phone.v1" req-str)
                (search "Authorization: Bearer tok123" req-str)))
    (check "ws-handshake-v1-allows-omitted-subproto"
           (integerp (cl-side2:ws-parse-handshake-response
                      resp-no-sub acc-v1
                      :expected-subprotocol cl-side2:+ws-subprotocol-v1+
                      :require-subprotocol nil)))
    (check "ws-handshake-v2-requires-exact-subproto"
           (handler-case
               (progn
                 (cl-side2:ws-parse-handshake-response
                  resp-no-sub acc-v1
                  :expected-subprotocol cl-side2:+ws-subprotocol-v2+
                  :require-subprotocol t)
                 nil)
             (cl-side2:side2-protocol-error () t)))
    (check "ws-handshake-401-signals-cadrlet-auth-error"
           (handler-case
               (progn
                 (cl-side2:ws-parse-handshake-response resp-401 acc-v1)
                 nil)
             (side2-auth-error () t)))))

;; Token-file fallback & PAM greeter isolation (zero credentials/sockets loaded before login!)
(let* ((tmp-home (format nil "/tmp/cadrlet-test-home-~D" (get-universal-time)))
       (tok-dir (format nil "~A/.config/side2/" tmp-home))
       (tok-path (format nil "~Aphone_token" tok-dir))
       (cfg-path (format nil "~A/config.lisp" tmp-home)))
  (unwind-protect
       (progn
         (ensure-directories-exist tok-path)
         (with-open-file (out tok-path :direction :output :if-exists :supersede)
           (format out "  secret-fallback-token-42  ~%"))
         (with-open-file (out cfg-path :direction :output :if-exists :supersede)
           (format out "(:url \"ws://127.0.0.1:8782/v1\" :token \"cfg-secret\" :token-file ~S :theme :matrix :no-intro t)~%" tok-path))
         ;; 1. Token-file fallback locates ~/.config/side2/phone_token and trims whitespace
         (let ((found (resolve-default-token-file tmp-home)))
           (check "token-file-fallback-found" (and found (string= found tok-path)))
           (check "token-file-fallback-reads-trimmed"
                  (string= (read-token-file found) "secret-fallback-token-42")))
         ;; 2. PAM --greeter exits via run-greeter WITHOUT touching token files or opening sockets!
         (let ((orig-greeter (symbol-function 'run-greeter))
               (orig-read-tok (symbol-function 'read-token-file))
               (orig-resolve-tok (symbol-function 'resolve-default-token-file))
               (orig-ws-connect (symbol-function 'ws-connect))
               (greeter-args nil)
               (touched-creds nil))
           (unwind-protect
                (progn
                  (setf (symbol-function 'run-greeter)
                        (lambda (&rest args) (setf greeter-args args) 0)
                        (symbol-function 'read-token-file)
                        (lambda (&rest args) (declare (ignore args)) (setf touched-creds :read-token-file) nil)
                        (symbol-function 'resolve-default-token-file)
                        (lambda (&rest args) (declare (ignore args)) (setf touched-creds :resolve-default) nil)
                        (symbol-function 'ws-connect)
                        (lambda (&rest args) (declare (ignore args)) (setf touched-creds :ws-connect) nil))
                  (let ((rc (main (list "--greeter" "--config" cfg-path "--greeter-user" "alice" "--demo"))))
                    (check "pam-greeter-exits-cleanly" (= rc 0))
                    (check "pam-greeter-keeps-theme-no-intro"
                           (and (eq (getf greeter-args :theme) :matrix)
                                (getf greeter-args :no-intro)
                                (string= (getf greeter-args :username) "alice")))
                    (check "pam-greeter-zero-creds-or-sockets" (null touched-creds))))
             (setf (symbol-function 'run-greeter) orig-greeter
                   (symbol-function 'read-token-file) orig-read-tok
                   (symbol-function 'resolve-default-token-file) orig-resolve-tok
                   (symbol-function 'ws-connect) orig-ws-connect))))
    (ignore-errors (delete-file tok-path))
    (ignore-errors (delete-file cfg-path))))

;; 6k. Flat Spaces -> Tabs -> Shells & Scoped side2.v2 Multi-Host Mesh Plumbing
(let* ((tmp-home (format nil "/tmp/cadrlet-v2-mesh-~D" (get-universal-time)))
       (cadr-dir (format nil "~A/.config/cadrlet/" tmp-home))
       (s2-dir   (format nil "~A/.config/side2/" tmp-home))
       (cadr-tok (format nil "~Atoken" cadr-dir))
       (old-tok  (format nil "~Aphone_token" s2-dir))
       (env-tok  (format nil "~Aenv_token" cadr-dir))
       (cfg-lisp (format nil "~Aconfig.lisp" cadr-dir))
       (s2-conf  (format nil "~Aside2.conf" cadr-dir)))
  (unwind-protect
       (progn
         (ensure-directories-exist cadr-tok)
         (ensure-directories-exist old-tok)
         (with-open-file (out cadr-tok :direction :output :if-exists :supersede)
           (format out "  scoped-cadrlet-v2-tok  ~%"))
         (with-open-file (out old-tok :direction :output :if-exists :supersede)
           (format out "legacy-phone-tok~%"))
         (with-open-file (out env-tok :direction :output :if-exists :supersede)
           (format out "env-scoped-v2-tok~%"))
         ;; 1. Default token file prefers ~/.config/cadrlet/token over legacy phone_token
         (check "v2-token-prefers-cadrlet-token"
                (and (string= (resolve-default-token-file tmp-home) cadr-tok)
                     (string= (read-token-file cadr-tok) "scoped-cadrlet-v2-tok")))
         ;; 2. Multi-endpoint URL parsing and the native dialer's TLS boundary.
         (check "Cadrlet rejects mixed TLS fallback"
                (handler-case (progn (parse-ws-url-list "ws://local/v2,wss://remote/v2") nil)
                  (cl-side2:side2-transport-error () t)))
         (check "client print representations never include credentials"
                (let* ((ws (make-ws-client-from-urls "wss://host/v2" :token "hidden-fixture"))
                       (serial (prin1-to-string (list ws))))
                  (and (search "WSS" serial) (not (search "hidden-fixture" serial)))))
         (check "CA setting rejects an unencrypted route"
                (handler-case (progn (make-ws-client-from-urls "ws://localhost/v2"
                                                               :tls-ca-file "/ca.pem") nil)
                  (side2-disconnected () t)))
         (check "invalid ports do not silently select the default daemon"
                (handler-case (progn (parse-ws-url-list "ws://localhost:65536/v2") nil)
                  (cl-side2:side2-protocol-error () t)))
         (let ((eps-csv (parse-ws-url-list "wss://192.0.2.1:8786/v2, wss://192.0.2.2:8786/v2"))
               (eps-lst (parse-ws-url-list '("wss://192.0.2.1:8786/v2" "wss://192.0.2.2:8786/v2"))))
           (check "v2-multi-url-csv"
                  (and (= (length eps-csv) 2)
                       (equal (first eps-csv) '("192.0.2.1" 8786 "/v2" t))
                       (equal (second eps-csv) '("192.0.2.2" 8786 "/v2" t))))
           (check "v2-multi-url-list" (equal eps-csv eps-lst))
           (let ((ws (make-ws-client-from-urls eps-lst :token "scoped-tok" :protocol :v2)))
             (check "v2-ws-client-summary"
                    (and (string= (ws-client-host ws) "192.0.2.1")
                         (= (ws-client-port ws) 8786)
                         (string= (ws-client-path ws) "/v2")
                         (= (length (ws-client-endpoints ws)) 2)
                         (string= (ws-client-url-summary ws) "192.0.2.1:8786 (+1)")))))
         ;; 3. config.lisp with :protocol :v2, :urls list, and :token-file (no argv secrets!)
         (with-open-file (out cfg-lisp :direction :output :if-exists :supersede)
           (format out "(:protocol :v2 :urls (\"wss://192.0.2.1:8786/v2\" \"wss://192.0.2.2:8786/v2\") :token-file ~S :theme :matrix)~%" cadr-tok))
         (let ((cfg (resolve-launch-config nil :home tmp-home :env-fn (constantly nil))))
           (check "v2-config-lisp-mesh"
                  (and (eq (getf cfg :protocol) :v2)
                       (= (length (getf cfg :endpoints)) 2)
                       (string= (getf cfg :token) "scoped-cadrlet-v2-tok")
                       (eq (getf cfg :theme) :matrix))))
         ;; 4. side2.conf key=value fallback (protocol=v2, urls=..., token_file=...)
         (delete-file cfg-lisp)
         (with-open-file (out s2-conf :direction :output :if-exists :supersede)
           (format out "# side2 v2 mesh config~%protocol=v2~%urls=wss://192.0.2.1:8786/v2,wss://192.0.2.2:8786/v2~%token_file=~A~%" cadr-tok))
         (let ((s2-pl (load-side2-conf s2-conf))
               (cfg (resolve-launch-config nil :home tmp-home :env-fn (constantly nil))))
           (check "v2-side2-conf-parse"
                  (and (string= (getf s2-pl :protocol) "v2")
                       (search "192.0.2.2:8786/v2" (getf s2-pl :urls))))
           (check "v2-side2-conf-launch"
                  (and (eq (getf cfg :protocol) :v2)
                       (= (length (getf cfg :endpoints)) 2)
                       (string= (getf cfg :token) "scoped-cadrlet-v2-tok"))))
         ;; 5. SIDE2_TOKEN_FILE env var & CLI --protocol v2 / --token-file override cleanly
         (let ((cfg-env (resolve-launch-config nil :home tmp-home
                                               :env-fn (lambda (k)
                                                         (cond ((string= k "SIDE2_TOKEN_FILE") env-tok)
                                                               ((string= k "SIDE2_URLS") "wss://192.0.2.3:8786/v2")
                                                               (t nil)))))
               (cfg-cli (resolve-launch-config (list "--protocol" "v2" "--token-file" cadr-tok
                                                     "--tls-ca-file" "/ca.pem"
                                                     "--url" "wss://192.0.2.1:8786/v2,wss://192.0.2.2:8786/v2")
                                               :home tmp-home :env-fn (constantly nil))))
           (check "v2-env-token-file-and-auto-proto"
                  (and (eq (getf cfg-env :protocol) :v2)
                       (string= (getf cfg-env :token) "env-scoped-v2-tok")
                       (equal (first (getf cfg-env :endpoints)) '("192.0.2.3" 8786 "/v2" t))))
           (check "v2-cli-token-file-and-multi-url"
                  (and (eq (getf cfg-cli :protocol) :v2)
                       (string= (getf cfg-cli :token) "scoped-cadrlet-v2-tok")
                       (equal (getf cfg-cli :tls-ca-file) "/ca.pem")
                       (fourth (first (getf cfg-cli :endpoints)))
                       (= (length (getf cfg-cli :endpoints)) 2))))
         ;; 6. PAM --greeter isolation refuses env SIDE2_TOKEN_FILE and side2.conf completely
         (let ((cfg-gr (resolve-launch-config '("--greeter") :home tmp-home
                                              :env-fn (lambda (k)
                                                        (when (string= k "SIDE2_TOKEN_FILE") env-tok)))))
           (check "v2-greeter-ignores-env-and-side2-conf"
                  (and (getf cfg-gr :greeter)
                       (null (getf cfg-gr :token))
                       (null (getf cfg-gr :endpoints)))))
         ;; 7. Query-string tokens are forbidden on side2.v2; Bearer header emitted cleanly
         (check "v2-rejects-query-string-token"
                (handler-case
                    (progn
                      (cl-side2:ws-build-handshake-request :path "/v2?token=bad" :host "192.0.2.1"
                                                           :port 8786 :subprotocol cl-side2:+ws-subprotocol-v2+)
                      nil)
                  (cl-side2:side2-protocol-error () t)))
         (multiple-value-bind (req-bytes key acc)
             (cl-side2:ws-build-handshake-request :path "/v2" :host "192.0.2.1" :port 8786
                                                  :subprotocol cl-side2:+ws-subprotocol-v2+
                                                  :token "scoped-cadrlet-v2-tok")
           (declare (ignore key acc))
           (let ((req-str (sb-ext:octets-to-string req-bytes :external-format :latin-1)))
             (check "v2-emits-bearer-header-not-query"
                    (and (search "GET /v2 HTTP/1.1" req-str)
                         (search "Sec-WebSocket-Protocol: side2.v2" req-str)
                         (search "Authorization: Bearer scoped-cadrlet-v2-tok" req-str)
                         (null (search "?token=" req-str)))))))
    (ignore-errors (delete-file cadr-tok))
    (ignore-errors (delete-file old-tok))
    (ignore-errors (delete-file env-tok))
    (ignore-errors (delete-file cfg-lisp))
    (ignore-errors (delete-file s2-conf))))

;; 6l. Flat shells UX (tab.add_shell / tab.select_shell), v2 full RPC parity, & S2F2 cell-grid render
(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (st (make-instance 'side2-store :transport tr :protocol :v2))
       (cl (store-client st))
       (g  (make-grid 120 30))
       (app (make-instance 'cadrlet-app :store st :grid g :theme :amber)))
  (setf *app* app)
  (cl-side2:client-connect cl)
  (cl-side2:client-poll cl 100)
  ;; Flat "shells" tab with 2 shells + legacy "panes" tab with is_split skipped
  (handle-side2-raw-message
   st
   "{\"type\":\"welcome\",\"protocol\":\"side2.v2\",\"peer_id\":\"workstation-01\",\"daemon_id\":\"42\",\"epoch\":\"1\",\"cursor\":\"10\",
     \"spaces\":[{\"space_id\":\"1\",\"name\":\"mesh\",\"cwd\":\"/src\"}],
     \"tabs\":[{\"tab_id\":\"10\",\"space_id\":\"1\",\"title\":\"dev\",\"active_shell_index\":0,\"active_session_id\":\"1001\",
                \"shells\":[{\"kind\":\"terminal\",\"session_id\":\"1001\",\"name\":\"main\",\"harness\":\"claude\"},
                            {\"kind\":\"terminal\",\"session_id\":\"1002\",\"name\":\"logs\",\"harness\":\"shell\"}]},
               {\"tab_id\":\"11\",\"space_id\":\"1\",\"title\":\"legacy\",
                \"panes\":[{\"is_split\":true,\"vertical\":true,\"first\":1,\"second\":2},
                           {\"kind\":\"terminal\",\"session_id\":\"1003\",\"pane_name\":\"leaf\",\"harness\":\"codex\"}]}],
     \"terminals\":[{\"session_id\":\"1001\",\"space_id\":\"1\",\"tab_id\":\"10\",\"cols\":120,\"rows\":27,\"alive\":true,\"harness\":\"claude\"},
                    {\"session_id\":\"1002\",\"space_id\":\"1\",\"tab_id\":\"10\",\"cols\":120,\"rows\":27,\"alive\":true,\"harness\":\"shell\"},
                    {\"session_id\":\"1003\",\"space_id\":\"1\",\"tab_id\":\"11\",\"cols\":120,\"rows\":27,\"alive\":true,\"harness\":\"codex\"}],
     \"questions\":[{\"prompt_id\":\"7\",\"prompt_epoch\":\"2\",\"session_id\":\"1001\",\"question\":\"Deploy?\",\"options\":[\"Yes\",\"No\"]}]}")
  (sync-globals app)
  (let ((a1 (find-agent st "workstation-01" 1001))
        (a2 (find-agent st "workstation-01" 1002))
        (a3 (find-agent st "workstation-01" 1003)))
    (check "flat-shells-parsed-both-formats"
           (and a1 a2 a3
                (string= (agent-pane-name a1) "main")
                (string= (agent-pane-name a2) "logs")
                (string= (agent-pane-name a3) "leaf")
                (= (length (tab-shells-for st "workstation-01" 10)) 2)
                (= (length (tab-shells-for st "workstation-01" 11)) 1)
                (= (tab-active-session-id-for st "workstation-01" 10) 1001)))
    ;; F1 Desk [s] opens Create dialog in :shell mode targeting tab 10; Enter submits tab.add_shell!
    (setf (app-room app) :desk (app-desk-view app) :tree)
    (select-agent app a1)
    (cl-side2:mock-transport-clear-sent tr)
    (handle-key app #\s)
    (check "desk-s-opens-shell-create-dialog"
           (and (eq (app-dialog-mode app) :create)
                (eq (app-dlg-kind app) :shell)
                (= (app-dlg-tab-id app) 10)
                (member :tab (create-dialog-fields app))))
    (check "shell-create-dialog-renders" (progn (render-desk-dialog app) t))
    (setf (app-dlg-name app) "worker")
    (handle-key app :enter)
    (let ((m-add (json-parse (cdr (first (cl-side2:mock-transport-sent-messages tr))))))
      (check "create-dialog-emits-tab-add-shell"
             (and (null (app-dialog-mode app))
                  (string= (jget m-add "type") "tab.add_shell")
                  (string= (jget m-add "tab_id") "10")
                  (string= (jget m-add "name") "worker"))))
    ;; Desk ']' and F2 Alt+']' switch between sibling shells via tab.select_shell!
    (cl-side2:mock-transport-clear-sent tr)
    (handle-key app #\])
    (let ((m-sel (json-parse (cdr (first (cl-side2:mock-transport-sent-messages tr))))))
      (check "desk-bracket-switches-shell-via-rpc"
             (and (eq (current-agent app) a2)
                  (string= (jget m-sel "type") "tab.select_shell")
                  (string= (jget m-sel "tab_id") "10")
                  (string= (jget m-sel "session_id") "1002")
                  (= (jget m-sel "index") 1))))
    ;; F2 Terminal Alt+'[' switches back to a1, emits tab.select_shell + terminal.detach(1002) + terminal.attach(1001, binary_frames: true)
    (switch-room app :terminal)
    (cl-side2:mock-transport-clear-sent tr)
    (handle-key app '(:alt #\[))
    (let* ((msgs (mapcar (lambda (p) (json-parse (cdr p)))
                         (cl-side2:mock-transport-sent-messages tr)))
           (m-sel (first msgs))
           (m-det (second msgs))
           (m-att (third msgs)))
      (check "f2-alt-bracket-selects-and-reattaches"
             (and (eq (current-agent app) a1)
                  (string= (jget m-sel "type") "tab.select_shell")
                  (string= (jget m-sel "session_id") "1001")
                  (= (jget m-sel "index") 0)
                  (string= (jget m-det "type") "terminal.detach")
                  (string= (jget m-det "session_id") "1002")
                  (string= (jget m-att "type") "terminal.attach")
                  (string= (jget m-att "session_id") "1001")
                  (eq (jget m-att "binary_frames") :true))))
    ;; F2 Terminal F12 '+' quick-adds a shell inside the current tab
    (cl-side2:mock-transport-clear-sent tr)
    (setf (app-f12-open app) t)
    (handle-key app #\+)
    (let ((m-qadd (json-parse (cdr (first (cl-side2:mock-transport-sent-messages tr))))))
      (check "f2-f12-plus-emits-tab-add-shell"
             (and (not (app-f12-open app))
                  (string= (jget m-qadd "type") "tab.add_shell")
                  (string= (jget m-qadd "tab_id") "10"))))
    ;; S2F2 binary frame paints cleanly into cadrlet's actual cell-grid in F2 Terminal!
    (let ((s2f2 (cl-side2:encode-s2f2-frame
                 :snapshot t :cols 80 :rows 12 :cursor-x 11 :cursor-y 0 :cursor-visible t
                 :session-id 1001 :generation 33
                 :dirty-rows (list
                              (cons 0 (list (list :fg-tag 2 :fg-r #x50 :fg-g #xFA :fg-b #x7B :text "MESH-V2-OK!")))
                              (cons 1 (list (list :text "second-row")))))))
      (handle-side2-binary-frame st s2f2)
      (setf (app-room app) :terminal)
      (render-app-to-grid app)
      (let* ((header-row (with-output-to-string (out)
                           (dotimes (x 80)
                             (write-char (aref (cell-grid-chars g) (+ (* 1 (cell-grid-cols g)) x)) out))))
             (term-row0 (with-output-to-string (out)
                          (dotimes (x 20)
                            (write-char (aref (cell-grid-chars g) (+ (* 2 (cell-grid-cols g)) x)) out)))))
        (check "v2-f2-header-shows-shell-counter" (search "[1/2]" header-row))
        (check "v2-s2f2-rendered-into-cell-grid" (search "MESH-V2-OK!" term-row0))))
    ;; Full v2 RPC parity check (all required methods use string IDs and valid types)
    (cl-side2:mock-transport-clear-sent tr)
    (send-workspace-get st)
    (send-terminal-list st)
    (send-terminal-input st a1 "ls\r")
    (send-terminal-key st a1 "Enter" "ctrl")
    (let ((orig-pol (store-sizing-policy st)))
      (setf (store-sizing-policy st) "follow-active")
      (send-terminal-resize st a1 100 30)
      (setf (store-sizing-policy st) orig-pol))
    (send-terminal-scrollback st a1 0 50 nil)
    (send-terminal-clear-flags st a1)
    (send-question-answer st (first (store-questions st)) 0)
    (let* ((sent (mapcar (lambda (p) (json-parse (cdr p)))
                         (cl-side2:mock-transport-sent-messages tr)))
           (types (mapcar (lambda (m) (jget m "type")) sent)))
      (check "v2-full-rpc-parity-methods"
             (equal types '("workspace.get" "terminal.list" "terminal.input" "terminal.key"
                            "terminal.resize" "terminal.scrollback" "terminal.clear_flags"
                            "prompt.answer")))
      (check "v2-full-rpc-parity-string-ids"
             (every (lambda (m) (stringp (jget m "id"))) sent))
      (let ((answer (car (last sent))))
        (handle-side2-message st (jhash "type" "response" "ok" :false "id" (jget answer "id")
                                        "error" (jhash "code" "busy" "message" "retry")))
        (check "v2-rejected-answer-restores-pending-card"
               (find (cl-side2:parse-u64-id (jget answer "prompt_id"))
                     (store-questions st) :key #'question-prompt-id))
        (send-question-answer st (first (store-questions st)) 0)
        (check "retry-preserves-answer-request-id"
               (equal (jget answer "request_id")
                      (jget (json-parse (cdr (car (last (cl-side2:mock-transport-sent-messages tr)))))
                            "request_id")))))
    ;; Regression test: side2.v2 terminal.scrollback returns decimal-string "total",
    ;; "rows" (not "lines"), and omits "start_row" — PgUp must never crash with TYPE-ERROR!
    (cl-side2:mock-transport-clear-sent tr)
    (setf (agent-sb-offset a1) 15)
    (let ((sb-id (send-terminal-scrollback st a1 10 20 t)))
      (handle-side2-raw-message
       st (json-stringify
           (jhash "type" "response" "id" sb-id "request" "terminal.scrollback" "ok" :true
                  "payload" (jhash "session_id" "1001" "total" "420"
                                   "rows" (vector (jhash "y" 10 "text" "V2_SB_ROW_10")
                                                  (jhash "y" 11 "text" "V2_SB_ROW_11"))))))
      (check "v2-scrollback-string-total-parsed-int" (eql (agent-sb-total a1) 420))
      (check "v2-scrollback-start-fallback-from-req" (eql (agent-sb-start a1) 10))
      (check "v2-scrollback-rows-array-parsed"
             (and (vectorp (agent-sb-rows a1))
                  (= (length (agent-sb-rows a1)) 2)
                  (string= (jget (first (aref (agent-sb-rows a1) 0)) "t" "") "V2_SB_ROW_10")))
      ;; Rendering F2 TERM in scrollback mode must succeed cleanly with zero TYPE-ERROR
      (setf (app-room app) :term)
      (select-agent app a1)
      (check "v2-scrollback-render-term-ok" (progn (render-terminal app) t))
      ;; Follow-up tail chunk request must be emitted cleanly when want-tail=t and total > start+nlines
      (let* ((tail-msgs (mapcar (lambda (p) (json-parse (cdr p)))
                                (cl-side2:mock-transport-sent-messages tr)))
             (tail-req (find "terminal.scrollback" tail-msgs :key (lambda (m) (jget m "type")) :test #'string= :from-end t)))
        (check "v2-scrollback-tail-fetch-emitted"
               (and tail-req (eql (jget tail-req "start_row") 400)))))
    ;; Regression test: side2.v2 terminal.key must encode Ghostty integer key & mods (never string names)
    (cl-side2:mock-transport-clear-sent tr)
    (send-terminal-key st a1 "Backspace")
    (send-terminal-key st a1 "Left")
    (send-terminal-key st a1 "Right")
    (send-terminal-key st a1 "Up")
    (send-terminal-key st a1 "Down")
    (send-terminal-key st a1 "Enter")
    (send-terminal-key st a1 "Escape")
    (send-terminal-key st a1 "Tab" "shift")
    (send-terminal-key st a1 "c" "ctrl")
    (send-terminal-key st a1 "b" "alt")
    (let* ((kms (mapcar (lambda (p) (json-parse (cdr p)))
                        (cl-side2:mock-transport-sent-messages tr)))
           (keys (mapcar (lambda (m) (list (jget m "key") (jget m "mods") (jget m "action") (jget m "utf8"))) kms)))
      (check "v2-terminal-key-ghostty-enums"
             (equal keys
                    '((53 0 1 "")    ; Backspace
                      (76 0 1 "")    ; Left
                      (77 0 1 "")    ; Right
                      (78 0 1 "")    ; Up
                      (75 0 1 "")    ; Down
                      (58 0 1 "")    ; Enter
                      (120 0 1 "")   ; Escape
                      (64 1 1 "")    ; Shift+Tab
                      (22 2 1 "c")   ; Ctrl+c
                      (21 4 1 "b"))))))) ; Alt+b

;; 6m. End-to-end C-shim ws-connect multi-endpoint fallback (dead port -> live v2 loopback + Bearer header)
(ensure-tty-shim)
(require :sb-bsd-sockets)
(let* ((closed-sock (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
       (live-sock   (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp))
       (seen-auth (list nil))
       (seen-req  (list nil))
       (server-thread nil))
  (setf (sb-bsd-sockets:sockopt-reuse-address live-sock) t)
  (unwind-protect
       (progn
         (sb-bsd-sockets:socket-bind closed-sock #(127 0 0 1) 0)
         (let ((dead-port (nth-value 1 (sb-bsd-sockets:socket-name closed-sock))))
           (sb-bsd-sockets:socket-close closed-sock)
           (setf closed-sock nil)
           (sb-bsd-sockets:socket-bind live-sock #(127 0 0 1) 0)
           (sb-bsd-sockets:socket-listen live-sock 4)
           (let ((live-port (nth-value 1 (sb-bsd-sockets:socket-name live-sock))))
             (setf server-thread
                   (sb-thread:make-thread
                    (lambda ()
                      (let ((cs (sb-bsd-sockets:socket-accept live-sock)))
                        (unwind-protect
                             (let ((buf (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
                                   (scratch (make-array 4096 :element-type '(unsigned-byte 8))))
                               (loop
                                 (multiple-value-bind (rb n)
                                     (sb-bsd-sockets:socket-receive cs scratch 4096 :element-type '(unsigned-byte 8))
                                   (when (or (null rb) (null n) (<= n 0)) (return))
                                   (let ((old (length buf)))
                                     (adjust-array buf (+ old n) :fill-pointer (+ old n))
                                     (replace buf scratch :start1 old :end2 n))
                                   (when (search #(13 10 13 10) buf) (return))))
                               (let* ((req (sb-ext:octets-to-string buf :external-format :latin-1))
                                      (req-line (subseq req 0 (or (position #\Return req) (length req))))
                                      (key-pos (search "Sec-WebSocket-Key:" req :test #'char-equal))
                                      (key-end (and key-pos (position #\Return req :start key-pos)))
                                      (key (and key-pos key-end
                                                (string-trim '(#\Space #\Tab) (subseq req (+ key-pos 18) key-end))))
                                      (auth-pos (search "Authorization:" req :test #'char-equal))
                                      (auth-end (and auth-pos (position #\Return req :start auth-pos)))
                                      (auth (and auth-pos auth-end
                                                 (string-trim '(#\Space #\Tab) (subseq req (+ auth-pos 14) auth-end))))
                                      (acc (ws-expected-accept (or key "")))
                                      (crlf (format nil "~C~C" #\Return #\Newline))
                                      (resp (format nil "HTTP/1.1 101 Switching Protocols~AUpgrade: websocket~AConnection: Upgrade~ASec-WebSocket-Accept: ~A~ASec-WebSocket-Protocol: side2.v2~A~A"
                                                    crlf crlf crlf acc crlf crlf crlf))
                                      (rb (sb-ext:string-to-octets resp :external-format :latin-1)))
                                 (setf (car seen-req) req-line
                                       (car seen-auth) auth)
                                 (sb-bsd-sockets:socket-send cs rb (length rb))
                                 ;; Send a v2 welcome text frame followed by a binary S2F2 frame!
                                 (let* ((wel "{\"type\":\"welcome\",\"protocol\":\"side2.v2\",\"peer_id\":\"mesh-hub\",\"daemon_id\":\"9\",\"epoch\":\"1\",\"cursor\":\"1\",\"spaces\":[],\"tabs\":[],\"terminals\":[{\"session_id\":\"777\",\"cols\":40,\"rows\":4,\"alive\":true}],\"questions\":[]}")
                                        (wframe (cl-side2:ws-encode-frame cl-side2:+ws-opcode-text+
                                                                          (cl-side2:string-to-utf8-octets wel)
                                                                          :mask nil :fin t))
                                        (s2f2 (cl-side2:encode-s2f2-frame
                                               :snapshot t :cols 40 :rows 4 :cursor-x 2 :cursor-y 0
                                               :session-id 777 :generation 5
                                               :dirty-rows (list (cons 0 (list (list :text "LIVE-S2F2"))))))
                                        (bframe (cl-side2:ws-encode-frame cl-side2:+ws-opcode-binary+ s2f2 :mask nil :fin t)))
                                   (sb-bsd-sockets:socket-send cs wframe (length wframe))
                                   (sb-bsd-sockets:socket-send cs bframe (length bframe))
                                   (sleep 0.1))))
                          (ignore-errors (sb-bsd-sockets:socket-close cs)))))
                    :name "cadrlet-v2-loopback-test"))
             (let* ((ws (make-ws-client-from-urls
                         (list (format nil "ws://127.0.0.1:~D/v2" dead-port)
                               (format nil "ws://127.0.0.1:~D/v2" live-port))
                         :token "e2e-mesh-bearer-tok"
                         :protocol :v2))
                    (st (make-instance 'side2-store :ws ws :protocol :v2)))
               (let ((app (make-instance 'cadrlet-app :store st :grid (make-grid 80 24))))
                 (check "v2-dial-starts-without-foreground-handshake"
                        (and (eq (attempt-connect app) :connecting)
                             (not (ws-client-connected ws))
                             (eq (attempt-connect app) :connecting)))
                 (loop while (eq (poll-connect app) :connecting) do (sleep 0.005))
                 (setf ws (store-ws st)))
               (check "v2-e2e-fallback-won-second-endpoint"
                      (and (ws-client-connected ws)
                           (= (ws-client-port ws) live-port)
                           (= (ws-client-active-endpoint-idx ws) 1)
                           (string= (ws-client-negotiated-protocol ws) "side2.v2")))
               (check "v2-e2e-bearer-header-and-no-query"
                      (and (string= (car seen-req) "GET /v2 HTTP/1.1")
                           (string= (car seen-auth) "Bearer e2e-mesh-bearer-tok")))
               (let ((got-bin nil))
                 (loop repeat 20 until got-bin do
                   (poll-fds (list (ws-client-fd ws)) 50)
                   (dolist (ev (ws-poll-events ws))
                     (case (first ev)
                       (:text   (handle-side2-raw-message st (second ev)))
                       (:binary (handle-side2-binary-frame st (second ev))
                                (setf got-bin t)))))
                 (let ((a (find-agent st "mesh-hub" 777)))
                   (check "v2-e2e-s2f2-binary-frame-received"
                          (and got-bin a (agent-v2-grid a)
                               (string= (cl-side2:grid-row-text (agent-v2-grid a) 0) "LIVE-S2F2")))))
               (ws-close ws)))))
    (when server-thread (ignore-errors (sb-thread:join-thread server-thread :timeout 2)))
    (when closed-sock (ignore-errors (sb-bsd-sockets:socket-close closed-sock)))
    (ignore-errors (sb-bsd-sockets:socket-close live-sock))))

(let ((listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
  (unwind-protect
       (progn
         (sb-bsd-sockets:socket-bind listener #(127 0 0 1) 0)
         (sb-bsd-sockets:socket-listen listener 2)
         (let* ((port (nth-value 1 (sb-bsd-sockets:socket-name listener)))
                (ws (make-ws-client :host "127.0.0.1" :port port :protocol :v2))
                (store (make-instance 'side2-store :ws ws :protocol :v2))
                (app (make-instance 'cadrlet-app :store store :grid (make-grid 80 24))))
           (dolist (action '(:cancel :supersede))
             (setf (app-room app) :desk)
             (check "dial-active" (eq (attempt-connect app) :connecting))
             ;; Wait for a real TCP connection, withholding the upgrade.
             ;; The tty shim returns zero events on EINTR. Retry within
             ;; the original budget and only accept when readable.
             (let ((fds (list (sb-bsd-sockets:socket-file-descriptor listener)))
                   (deadline (+ (monotonic-ms) 1500)))
               (assert (loop for remaining = (- deadline (monotonic-ms))
                             while (plusp remaining)
                             thereis (logtest +poll-in+ (aref (poll-fds fds remaining) 0)))
                       () "No loopback connection for ~S within 1500 ms" action))
             (let ((incoming (sb-bsd-sockets:socket-accept listener)))
               (unwind-protect
                    (progn
                      (render-app-to-grid app)
                      (ecase action
                        (:cancel (handle-key app #\o))
                        (:supersede (setf (store-ws store) (copy-ws-client ws))
                                    (poll-connect app)))
                      (sb-thread:join-thread (app-connect-worker app) :timeout 1)
                      (check "cancelled-or-superseded-worker-cannot-publish-or-retry"
                             (and (not (app-connect-attempt app))
                                  (zerop (app-next-reconnect-ms app))
                                  (not (cl-side2:client-connected-p (store-client store)))
                                  (not (ws-client-connected (store-ws store))))))
                 (sb-bsd-sockets:socket-close incoming))))))
    (sb-bsd-sockets:socket-close listener)))

(let* ((store (make-instance 'side2-store))
       (app (make-instance 'cadrlet-app :store store :grid (make-grid 100 30)))
       (sy (app-sy app))
       (original-get (symbol-function 'sy-http-get))
       (original-post (symbol-function 'sy-http-post))
       (blocked (sb-thread:make-semaphore))
       (done nil) (writes 0))
  (labels ((release-work ()
             (sb-thread:signal-semaphore blocked)
             (loop repeat 400 while (app-workers app) do
               (poll-view-workers app)
               (sleep 0.005))
             (assert (null (app-workers app)))))
    (unwind-protect
         (progn
           (setf (app-tty-active app) t (app-transition-style app) :off
                 (sy-store-url sy) "https://mock.invalid"
                 (symbol-function 'sy-http-get)
                 (lambda (ignored path)
                   (declare (ignore ignored))
                   (if (string= path "/api/notes")
                       (values (jhash "notes" #()) nil)
                       (progn
                         (sb-thread:wait-on-semaphore blocked :timeout 2)
                         (values (jhash "id" "later" "revision" "late" "content" "stale") nil))))
                 (symbol-function 'sy-http-post)
                 (lambda (ignored path payload)
                   (declare (ignore ignored))
                   (incf writes)
                   (assert (string= path "/api/notes/test"))
                   (assert (string= (jget payload "expected_revision") (if (= writes 1) "1" "2")))
                   (sb-thread:wait-on-semaphore blocked :timeout 2)
                   (values (jhash "id" "test" "revision" (write-to-string (1+ writes))) nil)))
           (setf (app-room app) :notebook (app-note-lines app) (list "local"))
           (open-sy-note-into-app app "later")
           (check "remote-read-leaves-key-handler-live" (%worker-busy-p app :read))
           (handle-key app :f1)
           (render-app-to-grid app)
           (release-work)
           (check "stale-note-read-cannot-replace-buffer-after-switch"
                  (and (eq :desk (app-room app)) (equal '("local") (app-note-lines app))))
           (setf (app-room app) :notebook (app-note-id app) "test" (app-note-rev app) "1"
                 (app-note-source app) :switchyard (app-note-dirty app) t)
           (save-notebook app (lambda () (setf done t)))
           (save-notebook app)
           (setf (app-note-lines app) (list "new edit"))
           (release-work)
           (check "save-ack-advances-revision-and-keeps-new-edit"
                  (and (= 1 writes) (not done) (app-note-dirty app)
                       (equal '("new edit") (app-note-lines app)) (equal "2" (app-note-rev app))))
           (save-notebook app (lambda () (setf done t)))
           (release-work)
           (check "unchanged-save-resumes-pending-action"
                  (and done (not (app-note-dirty app)) (= 2 writes) (equal "3" (app-note-rev app))))
           (setf (app-room app) :listener (app-repl-input app) "sleep 0.12 && echo completed")
           (handle-key app :enter)
           (handle-key app #\x)
           (handle-key app :enter)
           (check "slow-shell-does-not-consume-following-command"
                  (and (%worker-busy-p app :shell) (string= (app-repl-input app) "x")))
           (handle-key app :f1)
           (setf (app-last-echo app) "Desk")
           (release-work)
           (check "late-shell-output-goes-only-to-listener"
                  (and (eq (app-room app) :desk) (string= "Desk" (app-last-echo app))
                       (equal (first (app-repl-log app)) '(:sh . "completed")))))
      (when (app-workers app) (release-work))
      (setf (symbol-function 'sy-http-get) original-get
            (symbol-function 'sy-http-post) original-post))))

;; 6b. Direct side2-grid zero-churn painting + allocation check (100 S2F2 frames)
(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (cl (cl-side2:make-client :transport tr :protocol :v2))
       (st (make-instance 'side2-store :protocol :v2 :transport tr :client cl))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 37))))
  (cl-side2:client-connect cl)
  (cl-side2:mock-transport-inject-open tr cl-side2:+ws-subprotocol-v2+)
  (cl-side2:client-poll cl 10)
  (handle-side2-raw-message
   st
   "{\"type\":\"welcome\",\"protocol\":\"side2.v2\",\"host\":\"workstation-01\",\"epoch\":\"1\",\"cursor\":\"1\",
     \"hosts\":[{\"host\":\"workstation-01\",\"status\":\"connected\"}],
     \"spaces\":[],\"tabs\":[],
     \"terminals\":[{\"session_id\":\"42\",\"title\":\"bench\",\"harness\":\"claude\",\"state\":\"working\",\"alive\":true}]}")
  (let* ((a (find-agent st "workstation-01" 42))
         (frame (cl-side2:encode-s2f2-frame
                 :snapshot nil :cols 128 :rows 34 :cursor-x 12 :cursor-y 3 :cursor-visible t
                 :session-id 42 :generation 50
                 :dirty-rows
                 (loop for y below 34
                       collect (cons y (list (list :fg-tag 2 :fg-r #x84 :fg-g #xC6 :fg-b #xD1
                                                   :bg-tag 1 :bg-r 16 :attrs 1 :underline 1
                                                   :text (format nil "row ~2,'0D> " y))
                                             (list :fg-tag 1 :fg-r 2 :bg-tag 0
                                                   :text "zero-churn S2F2 direct grid paint ok")))))))
    ;; Warm up grid arrays once
    (handle-side2-binary-frame st frame)
    (check "v2-direct-grid-attached" (and a (agent-v2-grid a) (null (agent-screen-rows a))))
    ;; Render full F2 TERM and verify pixel/color/attr accuracy on cell-grid
    (setf (app-room app) :terminal)
    (select-agent app a)
    (render-terminal app)
    (let* ((g (app-grid app))
           (cols (cell-grid-cols g))
           (base (* 2 cols)))
      (check "v2-paint-direct-chars"
             (and (char= (aref (cell-grid-chars g) (+ base 0)) #\r)
                  (char= (aref (cell-grid-chars g) (+ base 8)) #\z)))
      (check "v2-paint-direct-rgb-fg"
             (= (aref (cell-grid-fgs g) (+ base 0)) #x84C6D1))
      (check "v2-paint-direct-palette-bg"
             (= (aref (cell-grid-bgs g) (+ base 0)) (palette-index-to-rgb 16)))
      (check "v2-paint-direct-attrs"
             (= (aref (cell-grid-attrs g) (+ base 0)) (logior +attr-bold+ +attr-underline+))))
    ;; Measure consing over 100 S2F2 frames: decode + project + paint all 34 rows
    (let* ((g (app-grid app))
           (fg (theme-color :amber :fg))
           (bg (theme-color :amber :bg))
           (sgrid (agent-v2-grid a)))
      (let ((b0 (sb-ext:get-bytes-consed)))
        (dotimes (i 100)
          (dotimes (y 34)
            (paint-v2-grid-row g (+ 2 y) sgrid y 0 128 fg bg)))
        (let ((paint-consed (- (sb-ext:get-bytes-consed) b0)))
          (check "v2-paint-row-zero-cons" (= paint-consed 0))
          (format t "PERF BENCH (100x 128x34 paint-v2-grid-row): ~D bytes consed (~,1F B/frame)~%"
                  paint-consed (/ paint-consed 100.0))))
      (let ((b1 (sb-ext:get-bytes-consed)))
        (dotimes (i 100)
          (handle-side2-binary-frame st frame)
          (dotimes (y 34)
            (paint-v2-grid-row g (+ 2 y) sgrid y 0 128 fg bg)))
        (let* ((total-consed (- (sb-ext:get-bytes-consed) b1))
               (per-frame (/ total-consed 100.0)))
          ;; Tiny event-hook cons cell (~32 B/frame) only — orders of magnitude below old ~250 KB/frame!
          (check "v2-100-s2f2-frames-low-cons" (< per-frame 512.0))
          (format t "PERF BENCH (100x 128x34 S2F2 decode+project+paint): ~D bytes consed (~,1F B/frame)~%"
                  total-consed per-frame))))))

;; 6c. Multi-host side2.v2 fleet fan-out, non-clobbering & host-targeted RPCs
(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (cl (cl-side2:make-client :transport tr :protocol :v2))
       (st (make-instance 'side2-store :protocol :v2 :transport tr :client cl))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 37))))
  (cl-side2:client-connect cl)
  (cl-side2:mock-transport-inject-open tr cl-side2:+ws-subprotocol-v2+)
  (cl-side2:client-poll cl 10)
  (cl-side2:mock-transport-clear-sent tr)
  ;; Welcome lists workstation-01 (connected), worker02 (connected), and dead-box (offline)
  (handle-side2-raw-message
   st
   "{\"type\":\"welcome\",\"protocol\":\"side2.v2\",\"host\":\"workstation-01\",\"epoch\":\"1\",\"cursor\":\"1\",
     \"hosts\":[{\"host\":\"workstation-01\",\"status\":\"connected\"},
                {\"host\":\"worker02\",\"status\":\"connected\"},
                {\"host\":\"dead-box\",\"status\":\"offline\"}],
     \"spaces\":[{\"space_id\":\"10\",\"name\":\"local-sp\"}],
     \"tabs\":[{\"tab_id\":\"100\",\"space_id\":\"10\",\"title\":\"local-tab\"}],
     \"terminals\":[{\"session_id\":\"1\",\"space_id\":\"10\",\"tab_id\":\"100\",\"title\":\"local-sh\",\"alive\":true}]}")
  (check "multihost-v2-is-fleet" (not (null (store-is-fleet st))))
  ;; Verify welcome automatically fanned out workspace.get + terminal.list for workstation-01 AND worker02 (not dead-box)
  (let* ((sent (mapcar (lambda (p) (json-parse (cdr p))) (cl-side2:mock-transport-sent-messages tr)))
         (find-req (lambda (mtype host)
                     (find-if (lambda (m) (and (string= (jget m "type" "") mtype)
                                               (string= (jget m "host" "") host)))
                              sent)))
         (ws-local (funcall find-req "workspace.get" "workstation-01"))
         (tl-local (funcall find-req "terminal.list" "workstation-01"))
         (ws-rem   (funcall find-req "workspace.get" "worker02"))
         (tl-rem   (funcall find-req "terminal.list" "worker02"))
         (ws-dead  (funcall find-req "workspace.get" "dead-box")))
    (check "multihost-v2-welcome-fanout"
           (and ws-local tl-local ws-rem tl-rem (null ws-dead)
                (funcall find-req "prompt.list" "workstation-01")
                (funcall find-req "prompt.list" "worker02")
                (not (funcall find-req "prompt.list" "dead-box"))))
    (handle-side2-message
     st (jhash "type" "response" "ok" :true
               "id" (jget (funcall find-req "prompt.list" "worker02") "id")
               "payload" (jhash "prompts"
                                (vector (jhash "prompt_id" "4" "prompt_epoch" "99"
                                               "session_id" "1" "question" "Proceed?"
                                               "options" #("Yes" "No"))))))
    (check "prompt-list-visible-before-terminal-list"
           (equal '("worker02" 1 4 99) (question-key (first (store-questions st)))))
    ;; Deliver responses for BOTH hosts (without "host" in payload -> pending peer-id attributes cleanly!)
    (handle-side2-raw-message
     st
     (format nil "{\"type\":\"response\",\"id\":~S,\"request\":\"workspace.get\",\"ok\":true,
                   \"payload\":{\"spaces\":[{\"space_id\":\"20\",\"name\":\"gpu-sp\"}],
                                \"tabs\":[{\"tab_id\":\"200\",\"space_id\":\"20\",\"title\":\"gpu-tab\"}]}}"
             (jget ws-rem "id")))
    (handle-side2-raw-message
     st
     (format nil "{\"type\":\"response\",\"id\":~S,\"request\":\"terminal.list\",\"ok\":true,
                   \"payload\":{\"terminals\":[{\"session_id\":\"1\",\"space_id\":\"20\",\"tab_id\":\"200\",\"title\":\"gpu-sh\",\"harness\":\"claude\",\"alive\":true}]}}"
             (jget tl-rem "id")))
    (handle-side2-raw-message
     st
     (format nil "{\"type\":\"response\",\"id\":~S,\"request\":\"terminal.list\",\"ok\":true,
                   \"payload\":{\"terminals\":[{\"session_id\":\"1\",\"space_id\":\"10\",\"tab_id\":\"100\",\"title\":\"local-sh\",\"harness\":\"codex\",\"alive\":true}]}}"
             (jget tl-local "id")))
    (let ((a-local (find-agent st "workstation-01" 1))
          (a-rem   (find-agent st "worker02" 1)))
      (check "multihost-v2-both-agents-coexist"
             (and a-local a-rem
                  (= (length (store-agents st)) 2)
                  (string= (agent-space-name a-local) "local-sp")
                  (string= (agent-space-name a-rem) "gpu-sp")
                  (string= (agent-title a-local) "local-sh")
                  (string= (agent-title a-rem) "gpu-sh")))
      ;; Verify all terminal/tab RPCs for remote worker02 agent include "host":"worker02"
      (cl-side2:mock-transport-clear-sent tr)
      (setf (store-sizing-policy st) "follow-active")
      (send-terminal-attach st a-rem 120 32 "follow-active")
      (send-terminal-input st a-rem "ls")
      (send-terminal-key st a-rem "Enter")
      (send-terminal-resize st a-rem 120 32)
      (send-terminal-scrollback st a-rem 0 50 nil)
      (send-terminal-clear-flags st a-rem)
      (send-tab-add-shell st 200 :host "worker02" :name "sh2")
      (send-tab-select-shell st 200 :host "worker02" :session-id 1)
      (send-terminal-detach st a-rem)
      (let ((rpcs (mapcar (lambda (p) (json-parse (cdr p))) (cl-side2:mock-transport-sent-messages tr))))
        (check "multihost-v2-all-rpcs-carry-host"
               (and (= (length rpcs) 9)
                    (every (lambda (m) (string= (jget m "host" "") "worker02")) rpcs))))
      ;; Re-attach worker02 sid=1 and verify S2F2 binary frame routes to worker02, NOT workstation-01
      (send-terminal-attach st a-rem 80 24 "desktop-primary")
      (let ((bin (cl-side2:encode-s2f2-frame
                  :snapshot t :cols 40 :rows 4 :session-id 1 :generation 11
                  :dirty-rows (list (cons 0 (list (list :text "WORKER02-GPU")))))))
        (handle-side2-binary-frame st bin)
        (check "multihost-v2-sid1-binary-routes-to-worker02"
               (and (agent-v2-grid a-rem)
                    (string= (cl-side2:grid-row-text (agent-v2-grid a-rem) 0) "WORKER02-GPU")
                    (null (agent-v2-grid a-local)))))
      ;; fleet.updated adding pop-os triggers fan-out including pop-os
      (cl-side2:mock-transport-clear-sent tr)
      (handle-side2-raw-message
       st
       "{\"type\":\"event\",\"event\":\"fleet.updated\",\"epoch\":\"1\",\"cursor\":\"2\",
         \"payload\":{\"hosts\":[{\"host\":\"pop-os\",\"status\":\"connected\"}]}}")
      (let ((f-sent (mapcar (lambda (p) (json-parse (cdr p))) (cl-side2:mock-transport-sent-messages tr))))
        (check "multihost-v2-fleet-updated-fanout"
               (and (find-if (lambda (m) (and (string= (jget m "type" "") "workspace.get")
                                              (string= (jget m "host" "") "pop-os")))
                             f-sent)
                    (find-if (lambda (m) (and (string= (jget m "type" "") "terminal.list")
                                              (string= (jget m "host" "") "pop-os")))
                             f-sent))))
      ;; Desk [r] refreshes all connected hosts
      (cl-side2:mock-transport-clear-sent tr)
      (setf (app-room app) :desk)
      (handle-key app #\r)
      (let ((r-sent (mapcar (lambda (p) (json-parse (cdr p))) (cl-side2:mock-transport-sent-messages tr))))
        (check "multihost-v2-desk-r-fanout"
               (and (find-if (lambda (m) (and (string= (jget m "type" "") "terminal.list")
                                              (string= (jget m "host" "") "workstation-01")))
                             r-sent)
                    (find-if (lambda (m) (and (string= (jget m "type" "") "terminal.list")
                                              (string= (jget m "host" "") "worker02")))
                             r-sent)
                    (find-if (lambda (m) (and (string= (jget m "type" "") "terminal.list")
                                              (string= (jget m "host" "") "pop-os")))
                             r-sent)))))))

;; Peer IDs are part of the identity. Lists can race workspace replies, a
;; newer refresh or a welcome on a new connection.
(let* ((tr (cl-side2:make-mock-transport))
       (st (make-instance 'side2-store :protocol :v2 :transport tr))
       (client (store-client st))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35)))
       (session (jhash "session_id" "7" "harness" "codex" "unread" :true))
       (terms (jhash "terminals" (vector session session)))
       (tab (jhash "tab_id" "3" "space_id" "2" "title" "build"
                   "shells" (vector (jhash "session_id" "7" "pane_name" "worker"))))
       (space (jhash "space_id" "2" "name" "project"))
       (workspace (jhash "spaces" (vector space space) "tabs" (vector tab tab)))
       (peer (jhash "id" "remote" "state" "connected"))
       (welcome (jhash "type" "welcome" "protocol" "side2.v2" "peer_id" "local"
                       "hosts" (vector (jhash "id" "local") peer peer)
                       "terminals" (vector session session) "workspace" workspace)))
  (flet ((connect ()
           (cl-side2:client-connect client)
           (cl-side2:client-poll client)
           (handle-side2-message st welcome))
         (request-id (method)
           (loop for p in (cl-side2:mock-transport-sent-messages tr)
                 for msg = (json-parse (cdr p))
                 when (and (equal method (jget msg "type")) (equal "remote" (jget msg "host")))
                   return (jget msg "id")))
         (reply (id payload)
           (handle-side2-message st (jhash "type" "response" "id" id "ok" :true "payload" payload)))
         (leaves ()
           (loop for node across (build-desk-tree app) when (desk-node-agent node)
                   collect (agent-key (desk-node-agent node)))))
    (connect)
    (let ((old (request-id "terminal.list")))
      (cl-side2:client-disconnect client)
      (cl-side2:mock-transport-clear-sent tr)
      (connect)
      (reply old terms)
      (check "reconnect-rejects-old-list" (= 1 (length (store-agents st)))))
    (reply (request-id "workspace.get") workspace)
    (reply (request-id "terminal.list") terms)
    (check "workspace-before-terminal-list-joins-by-peer-and-session"
           (and (= 2 (length (store-hosts st))) (= 2 (hash-table-count (store-spaces st)))
                (every (lambda (a) (and (eql 3 (agent-tab-id a))
                                        (equal "project" (agent-space-name a))
                                        (equal "worker" (agent-pane-name a))))
                       (store-agents st))))
    (let ((remote (find-agent st "remote" 7)))
      (select-agent app remote)
      ;; Even a store that already contains the same row twice must converge.
      (push remote (store-agents st))
      (reply (send-terminal-list st "remote") terms)
      (check "list-repairs-existing-duplicate-without-replacing-selection"
             (and (= 2 (length (store-agents st))) (eq remote (current-agent app))))
      (cl-side2:mock-transport-clear-sent tr)
      (dotimes (i 40)
        (handle-side2-message st (jhash "type" "event" "host" "local" "event" "fleet.updated"
                                        "payload" peer))
        (handle-side2-message st (jhash "type" "event" "host" "remote" "event" "terminal.status"
                                        "payload" (jhash "session_id" 7 "unread" :true)))
        (render-app-to-grid app))
      (check "fleet-heartbeat-sends-zero-rpcs"
             (null (cl-side2:mock-transport-sent-messages tr)))
      (dotimes (i 40)
        (refresh-all-fleet-hosts! st :coalesce))
      (check "fleet-burst-bounds-in-flight-reads"
             (and (request-id "terminal.list") (<= (length (cl-side2:mock-transport-sent-messages tr)) 6)))
      (let ((id (request-id "terminal.list")))
        (cl-side2:mock-transport-clear-sent tr)
        (reply id terms)
        (reply id terms)
        (check "fleet-burst-one-follow-up-even-with-replayed-reply"
               (and (request-id "terminal.list") (= 1 (length (cl-side2:mock-transport-sent-messages tr))))))
      (check "unread-one-leaf-per-peer-session-after-replay"
             (and (= 2 (length (store-agents st))) (eq remote (current-agent app))
                  (= 2 (length (leaves))) (member '("remote" . 7) (leaves) :test #'equal)
                  (member '("local" . 7) (leaves) :test #'equal)))
      (desk-set-cursor-node! app (aref (build-desk-tree app) 0))
      (handle-key app :enter)
      (check "unread-summary-jumps-to-canonical-leaf"
             (equal (desk-agent-key (find-agent st "local" 7)) (app-desk-cursor-key app)))
      ;; An older list may still be in flight when a fresh list prunes a peer.
      (let ((old (send-terminal-list st "remote")))
        (reply (send-terminal-list st "remote") (jhash "terminals" #()))
        (reply old terms)
        (check "out-of-order-lists-cannot-revive-removed-agents"
               (and (null (find-agent st "remote" 7)) (= 1 (length (store-agents st))))))
      (handle-side2-message st welcome)
      (reply (send-terminal-list st "remote") terms)
      (reply (send-workspace-get st "remote") workspace)
      (check "repeated-welcome-and-reverse-order-refresh"
             (and (= 2 (length (store-agents st))) (= 2 (length (leaves)))
                  (eql 3 (agent-tab-id (find-agent st "remote" 7)))))
      (let ((old (send-workspace-get st "remote")))
        (handle-side2-message st (jhash "type" "event" "host" "remote" "event" "workspace.updated"
                                        "payload" (jhash "spaces" #() "tabs" #())))
        (reply old workspace)
        (check "replaced-workspace-cannot-leave-ghost-groups"
               (and (null (agent-tab-id (find-agent st "remote" 7)))
                    (null (agent-space-id (find-agent st "remote" 7)))
                    (eql 3 (agent-tab-id (find-agent st "local" 7))))))
      (let ((old (send-terminal-list st "remote")))
        (dotimes (i 3)
          (handle-side2-message st (jhash "type" "terminal.removed" "host" "remote" "session_id" 7))
          (handle-side2-message st (jhash "type" "terminal.status" "host" "remote" "session_id" 7)))
        (reply old terms)
        (check "live-removal-wins-over-previously-issued-list"
               (equal '(("local" . 7)) (leaves))))
      (dotimes (i 10)
        (handle-side2-message st (jhash "type" "terminal.created" "host" "remote" "session_id" "7"))
        (handle-side2-message st (jhash "type" "terminal.snapshot" "host" "remote" "session_id" 7
                                        "cols" 40 "rows" 2 "lines" (vector (jhash "y" 0 "text" "ready")))))
      (check "repeated-creation-and-frames-restore-one-session"
             (and (= 2 (length (leaves))) (= 1 (count '("remote" . 7) (leaves) :test #'equal))
                  (equal "ready" (cl-side2:grid-row-text (agent-v2-grid (find-agent st "remote" 7)) 0)))))))

;; A subscription ID scopes the UID namespace even if a new stream reuses
;; the same session, epoch and cursor. A late push must not enter either cache.
(let* ((tr (cl-side2:make-mock-transport))
       (st (make-instance 'side2-store :protocol :v2 :transport tr))
       (client (store-client st))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35))))
  (cl-side2:client-connect client)
  (cl-side2:client-poll client)
  (handle-side2-message st (jhash "type" "welcome" "peer_id" "local"
                                  "terminals" (vector (jhash "session_id" "8"))))
  (cl-side2:mock-transport-clear-sent tr)
  (let ((a (current-agent app)))
    (labels ((entry (uid pos text &optional (rev 1))
               (jhash "uid" uid "display_pos" pos "rev" rev "role" "user" "text" text))
             (batch (id entries)
               (jhash "session_id" "8" "subscription_id" id "epoch" "1" "entries" entries))
             (snapshot (rid id)
               (let ((data (batch id (vector (entry "1" 0 "same")))))
                 (setf (gethash "reset" data) :true)
                 (handle-side2-message st (jhash "type" "response" "ok" :true "id" rid "payload" data))))
             (deliver (id &rest entries)
               (handle-side2-message st (jhash "type" "event" "event" "transcript.entries"
                                               "host" "local" "payload" (batch id (coerce entries 'vector))))))
      (switch-room app :transcript)
      (sync-transcript-view app)
      (let ((rid (jget (json-parse (cdar (cl-side2:mock-transport-sent-messages tr))) "id")))
        (dotimes (i 10) (handle-key app #\r))
        (check "coalesce-in-flight-subscribe" (= 1 (length (cl-side2:mock-transport-sent-messages tr))))
        (snapshot rid "10"))
      (let ((late (send-transcript-find st a)))
        (switch-room app :desk)
        (switch-room app :transcript)
        (sync-transcript-view app)
        (snapshot (store-transcript-request st) "11")
        (snapshot late "10"))
      (dotimes (i 20)
        (deliver "11" (entry "3" 2 "old") (entry 1 0 "same") (entry "2" 1 "same"))
        (deliver "11" (entry "3" 2 "revised" 2))
        (deliver "10" (entry "4" 3 "obsolete")))
      (check "overlap-and-obsolete-subscription-preserve-genuine-repeated-text"
             (and (equal '("same" "same" "revised") (mapcar #'transcript-turn-summary (agent-tx-turns a)))
                  (= 3 (hash-table-count (agent-tx-index a)))
                  (= 3 (length (cl-side2:session-transcript-list
                                (cl-side2:fleet-find-session (cl-side2:client-fleet client) 8))))
                  (= 6 (length (build-transcript-display-lines (agent-tx-turns a) 80)))))
      (switch-room app :desk)
      (deliver "11" (entry "5" 4 "after release"))
      (check "no-transcript-push-after-leaving-log" (= 3 (length (agent-tx-turns a))))
      (switch-room app :transcript)
      (cl-side2:client-disconnect client)
      (cl-side2:mock-transport-clear-sent tr)
      (cl-side2:client-connect client)
      (cl-side2:client-poll client)
      (sync-transcript-view app)
      (check "reconnect-waits-for-welcome-before-subscribing"
             (null (cl-side2:mock-transport-sent-messages tr)))
      (handle-side2-message st (jhash "type" "welcome" "peer_id" "local"
                                      "terminals" (vector (jhash "session_id" "8"))))
      (cl-side2:mock-transport-clear-sent tr)
      (dotimes (i 3) (sync-transcript-view app))
      (check "reconnect-subscribes-once-without-stale-cursor"
             (let* ((sent (cl-side2:mock-transport-sent-messages tr))
                    (msg (json-parse (cdar sent))))
               (and (= 1 (length sent)) (equal "transcript.subscribe" (jget msg "type"))
                    (null (jget msg "epoch")) (null (jget msg "cursor"))))))))

;; The v1 bridge returns byte offsets. Repeated refreshes must not create
;; parallel catch-up chains or append a rotated file to the previous one.
(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v1+))
       (st (make-instance 'side2-store :protocol :v1 :transport tr))
       (client (store-client st))
       (a (make-instance 'side2-agent :host "local" :session-id 8))
       (line (format nil "{\"type\":\"USER_INPUT\",\"content\":\"λ\"}~%"))
       (bytes (length (cl-side2:string-to-utf8-octets line))))
  (cl-side2:client-connect client)
  (cl-side2:client-poll client)
  (setf (store-agents st) (list a))
  (flet ((reply (msg)
           (let ((id (jget (json-parse (cdr (cl-side2:mock-transport-pop-sent tr))) "id")))
             (handle-side2-message st (jhash "type" "response" "id" id "ok" :true "result" msg)))))
    (dotimes (i 8) (send-transcript-find st a))
    (check "one-v1-find" (= 1 (length (cl-side2:mock-transport-sent-messages tr))))
    (reply (jhash "found" :true "path" "/fixture"))
    (dotimes (i 10) (send-transcript-tail st a))
    (check "one-v1-tail-per-offset" (= 1 (length (cl-side2:mock-transport-sent-messages tr))))
    (reply (jhash "data" line "next_offset" bytes "file_size" (* 2 bytes)))
    (reply (jhash "data" line "next_offset" (* 2 bytes) "file_size" (* 2 bytes)))
    (check "v1-genuine-repeat-at-next-offset" (= 2 (length (agent-tx-turns a))))
    (send-transcript-tail st a)
    (reply (jhash "data" line "next_offset" (* 2 bytes) "file_size" (* 3 bytes)))
    (check "v1-repeated-range-stops-catch-up"
           (and (= 2 (length (agent-tx-turns a))) (null (cl-side2:mock-transport-sent-messages tr))))
    (send-transcript-tail st a)
    (reply (jhash "data" (concatenate 'string line line) "next_offset" (* 3 bytes) "file_size" (* 3 bytes)))
    (check "v1-overlap-appends-only-new-utf8-bytes" (= 3 (length (agent-tx-turns a))))
    (send-transcript-tail st a)
    (reply (jhash "data" line "next_offset" bytes "file_size" bytes "truncated" :true))
    (check "v1-truncation-replaces-old-rows"
           (and (= bytes (agent-tx-offset a)) (= 1 (length (agent-tx-turns a)))))))

;; 6d. Full F5 NOTE Minimal Vim Modal Editing Suite
(let* ((st (make-instance 'side2-store))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 120 34)))
       (tmp-note (pathname (format nil "/tmp/cadrlet-vim-test-~D.md" (get-universal-time)))))
  (flet ((send-keys (keys)
           (dolist (k keys) (handle-key app k)))
         (grid-row-str (g y)
           (let* ((cols (cell-grid-cols g))
                  (base (* y cols))
                  (chars (cell-grid-chars g)))
             (coerce (loop for x below cols collect (aref chars (+ base x))) 'string))))
    (setf (app-room app) :notebook
          (app-note-path app) tmp-note
          (app-note-source app) :local
          (app-note-focus app) :editor
          (app-note-sidebar app) t
          (app-note-vim-mode app) :normal
          (app-note-lines app) (list "  alpha beta gamma" "second line" "third line")
          (app-note-row app) 0
          (app-note-col app) 0
          (app-note-dirty app) nil
          (app-note-undo-stack app) nil)
    (check "vim-starts-normal" (eq (app-note-vim-mode app) :normal))
    ;; NORMAL motions: ^, w, b, $, 0, j, k, G, gg
    (send-keys '(#\^))
    (check "vim-motion-caret" (= (app-note-col app) 2))
    (send-keys '(#\w))
    (check "vim-motion-w" (= (app-note-col app) 8))
    (send-keys '(#\b))
    (check "vim-motion-b" (= (app-note-col app) 2))
    (send-keys '(#\$))
    (check "vim-motion-dollar" (= (app-note-col app) 17))
    (send-keys '(#\0))
    (check "vim-motion-0" (= (app-note-col app) 0))
    (send-keys '(#\j #\l #\l))
    (check "vim-motion-j-l" (and (= (app-note-row app) 1) (= (app-note-col app) 2)))
    (send-keys '(#\h #\k))
    (check "vim-motion-h-k" (and (= (app-note-row app) 0) (= (app-note-col app) 1)))
    (send-keys '(#\G))
    (check "vim-motion-G" (= (app-note-row app) 2))
    (send-keys '(#\g #\g))
    (check "vim-motion-gg" (and (= (app-note-row app) 0) (= (app-note-col app) 0)))
    ;; Enter INSERT with i, a, o, O, type text, return with :esc
    (send-keys '(#\^ #\i #\! :esc))
    (check "vim-insert-i-esc"
           (and (eq (app-note-vim-mode app) :normal)
                (string= (first (app-note-lines app)) "  !alpha beta gamma")))
    (send-keys '(#\a #\? :esc))
    (check "vim-insert-a-esc"
           (string= (first (app-note-lines app)) "  !?alpha beta gamma"))
    (send-keys '(#\o #\h #\i :esc))
    (check "vim-insert-o"
           (and (= (length (app-note-lines app)) 4)
                (string= (nth 1 (app-note-lines app)) "hi")))
    (send-keys '(#\O #\t #\o #\p :esc))
    (check "vim-insert-O"
           (and (= (length (app-note-lines app)) 5)
                (string= (nth 1 (app-note-lines app)) "top")
                (string= (nth 2 (app-note-lines app)) "hi")))
    ;; x, dd, yy, p, P, u (undo)
    (send-keys '(#\0 #\x))
    (check "vim-x-delete-char" (string= (nth 1 (app-note-lines app)) "op"))
    (send-keys '(#\u))
    (check "vim-u-undo-x" (string= (nth 1 (app-note-lines app)) "top"))
    (send-keys '(#\d #\d))
    (check "vim-dd-delete-line"
           (and (= (length (app-note-lines app)) 4)
                (string= (nth 1 (app-note-lines app)) "hi")
                (app-note-yank-linewise app)
                (equal (app-note-yank-buf app) '("top"))))
    (send-keys '(#\p))
    (check "vim-p-paste-below"
           (and (= (length (app-note-lines app)) 5)
                (string= (nth 2 (app-note-lines app)) "top")))
    (send-keys '(#\y #\y #\P))
    (check "vim-yy-P-paste-above"
           (and (= (length (app-note-lines app)) 6)
                (string= (nth 2 (app-note-lines app)) "top")
                (string= (nth 3 (app-note-lines app)) "top")))
    ;; Undo stack cap <= 64
    (dotimes (i 70) (note-push-undo! app))
    (check "vim-undo-stack-capped-64" (<= (length (app-note-undo-stack app)) 64))
    ;; Character VISUAL (v): yank + delete + render highlight
    (setf (app-note-lines app) (list "abcdef" "123456" "uvwxyz")
          (app-note-row app) 0 (app-note-col app) 1)
    (send-keys '(#\v #\l #\l))
    (check "vim-visual-mode-active" (eq (app-note-vim-mode app) :visual))
    (render-notebook app)
    (let* ((g (app-grid app))
           (r1 (grid-row-str g 1))
           (sel-bg (theme-color (app-theme app) :sel)))
      (check "vim-render-visual-badge" (not (null (search "VISUAL" r1))))
      ;; Check at least one cell on text row 3 has sel-bg highlight
      (check "vim-render-visual-highlight"
             (loop for x below (cell-grid-cols g)
                   thereis (= (aref (cell-grid-bgs g) (+ (* 3 (cell-grid-cols g)) x)) sel-bg))))
    (send-keys '(#\y))
    (check "vim-visual-yank"
           (and (eq (app-note-vim-mode app) :normal)
                (not (app-note-yank-linewise app))
                (string= (app-note-yank-buf app) "bcd")))
    (send-keys '(#\v #\l #\l #\d))
    (check "vim-visual-delete"
           (and (eq (app-note-vim-mode app) :normal)
                (string= (first (app-note-lines app)) "aef")))
    ;; Reverse selection includes both endpoints and the whole intervening line.
    (setf (app-note-row app) 2 (app-note-col app) 1)
    (send-keys '(#\v #\k #\k #\y))
    (check "vim-multiline-visual-yank"
           (string= (app-note-yank-buf app) (format nil "ef~%123456~%uv")))
    ;; Line VISUAL (V): yank + delete + render
    (setf (app-note-row app) 0 (app-note-col app) 0)
    (send-keys '(#\V #\j))
    (check "vim-vline-mode-active" (eq (app-note-vim-mode app) :vline))
    (render-notebook app)
    (check "vim-render-vline-badge" (not (null (search "V-LINE" (grid-row-str (app-grid app) 1)))))
    (send-keys '(#\y))
    (check "vim-vline-yank"
           (and (eq (app-note-vim-mode app) :normal)
                (app-note-yank-linewise app)
                (equal (app-note-yank-buf app) '("aef" "123456"))))
    (send-keys '(#\V #\j #\d))
    (check "vim-vline-delete"
           (and (= (length (app-note-lines app)) 1)
                (string= (first (app-note-lines app)) "uvwxyz")))
    ;; Render INSERT and EX modes cleanly
    (send-keys '(#\i))
    (render-notebook app)
    (check "vim-render-insert-badge" (not (null (search "INSERT" (grid-row-str (app-grid app) 1)))))
    (send-keys '(:esc))
    (render-notebook app)
    (check "vim-render-normal-badge" (not (null (search "NORMAL" (grid-row-str (app-grid app) 1)))))
    ;; Ex mode: :q when dirty refuses, :w saves, :q leaves to :list, :wq saves+leaves
    (setf (app-note-dirty app) t)
    (send-keys '(#\: #\q))
    (render-notebook app)
    (check "vim-render-ex-prompt" (not (null (search ":q" (grid-row-str (app-grid app) (- (cell-grid-rows (app-grid app)) 2))))))
    (send-keys '(:enter))
    (check "vim-ex-q-dirty-warns"
           (and (eq (app-note-focus app) :editor)
                (not (null (search "unsaved changes" (or (app-note-status app) ""))))))
    (send-keys '(#\: #\w :enter))
    (check "vim-ex-w-saves"
           (and (not (app-note-dirty app))
                (probe-file tmp-note)))
    (send-keys '(#\: #\q :enter))
    (check "vim-ex-q-clean-leaves-to-list" (eq (app-note-focus app) :list))
    ;; Re-enter editor, edit, :wq saves and leaves
    (send-keys '(:tab #\i #\* :esc #\: #\w #\q :enter))
    (check "vim-ex-wq-saves-and-leaves"
           (and (not (app-note-dirty app))
                (eq (app-note-focus app) :list)))
    (ignore-errors (delete-file tmp-note))))

;; 6k. Regression: ws-send-ping empty frame + remote-host reconnect never bounces to local agent
(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (st (make-instance 'side2-store :transport tr :protocol :v2))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 100 30))))
  ;; 1) Empty ping frame encoding must never fail with ETYPECASE on NIL or #()
  (let ((f-nil (ws-encode-frame cl-side2:+ws-opcode-ping+ nil :mask t))
        (f-vec (ws-encode-frame cl-side2:+ws-opcode-ping+ #() :mask t)))
    (check "ping-encode-nil-valid" (and (typep f-nil '(array (unsigned-byte 8) (*))) (= (length f-nil) 6)))
    (check "ping-encode-empty-vec-valid" (and (typep f-vec '(array (unsigned-byte 8) (*))) (= (length f-vec) 6))))
  ;; 2) Reconnect while in :terminal on remote peer ("worker02" . 1)
  (cl-side2:client-connect (store-client st))
  (cl-side2:client-poll (store-client st) 10)
  (setf (app-room app) :terminal
        (app-selected-key app) '("worker02" . 1)
        (app-reattach-on-welcome app) t)
  ;; Welcome arrives with ONLY workstation-01 sessions (remote peers arrive asynchronously)
  (let ((welcome-json
          (json-stringify
           (jhash "type" "welcome"
                  "protocol" "side2.v2"
                  "peer_id" "workstation-01"
                  "daemon_id" "1"
                  "epoch" "1"
                  "cursor" "10"
                  "hosts" (vector (jhash "id" "workstation-01" "state" "connected")
                                  (jhash "id" "worker02" "state" "connected"))
                  "workspace" (jhash "spaces" (vector) "tabs" (vector))
                  "terminals" (vector (jhash "session_id" "112" "title" "side2-main2" "alive" :true))))))
    (multiple-value-bind (ev-kind err-p) (handle-side2-raw-message st welcome-json)
      (declare (ignore err-p))
      (handle-side2-post-message! app ev-kind)))
  ;; Must NOT clobber selected-key to ("workstation-01" . 112) or attach/send input to 112!
  (check "reconnect-keeps-remote-selected-key"
         (equal (app-selected-key app) '("worker02" . 1)))
  (check "reconnect-current-agent-nil-while-awaiting-remote"
         (null (current-agent app)))
  (check "reconnect-keeps-reattach-armed"
         (not (null (app-reattach-on-welcome app))))
  (let ((sent-before-remote
          (loop for item = (cl-side2:mock-transport-pop-sent tr)
                while item
                collect (json-parse (cdr item)))))
    (check "reconnect-no-premature-attach-to-local-112"
           (not (find-if (lambda (m) (string= (or (jget m "type") "") "terminal.attach"))
                         sent-before-remote)))
    ;; Typing during the brief reconnect window must NOT misroute to session 112
    (forward-key-to-side2 app #\x)
    (check "reconnect-no-misrouted-key-to-local-112"
           (null (cl-side2:mock-transport-pop-sent tr)))
    ;; Find the terminal.list request ID sent for worker02 and inject its reply
    (let* ((chungus-tl (find-if (lambda (m)
                                  (and (string= (or (jget m "type") "") "terminal.list")
                                       (string= (or (jget m "host") "") "worker02")))
                                sent-before-remote))
           (tl-id (and chungus-tl (jget chungus-tl "id"))))
      (check "reconnect-fanned-out-worker02-term-list" (not (null tl-id)))
      (let ((reply-json
              (json-stringify
               (jhash "type" "response"
                      "id" tl-id
                      "ok" :true
                      "payload" (jhash "host" "worker02"
                                       "terminals" (vector (jhash "session_id" "1"
                                                                  "host" "worker02"
                                                                  "title" "switchyard1"
                                                                  "alive" :true)))))))
        (multiple-value-bind (ev-kind err-p) (handle-side2-raw-message st reply-json)
          (declare (ignore err-p))
          (handle-side2-post-message! app ev-kind)))
      ;; Now current-agent resolves to ("worker02" . 1) and terminal.attach was sent for worker02 #1!
      (check "reconnect-restored-remote-current-agent"
             (and (current-agent app)
                  (equal (agent-key (current-agent app)) '("worker02" . 1))))
      (check "reconnect-cleared-reattach-flag"
             (null (app-reattach-on-welcome app)))
      (let* ((att-item (cl-side2:mock-transport-pop-sent tr))
             (att-msg (and att-item (json-parse (cdr att-item)))))
        (check "reconnect-attached-to-worker02-sid1"
               (and (hash-table-p att-msg)
                    (string= (or (jget att-msg "type") "") "terminal.attach")
                    (string= (or (jget att-msg "host") "") "worker02")
                    (string= (or (jget att-msg "session_id") "") "1")))))))

;; Batch keyboard and mouse events before a repaint. Both peers have prompt 9.
(dolist (mode '(:keys :clicks :replaced :offline :hidden))
  (let* ((tr (cl-side2:make-mock-transport))
         (st (make-instance 'side2-store :transport tr :protocol :v2 :is-fleet t))
         (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35)))
         (*app* app))
    (cl-side2:transport-connect tr)
    (setf (cl-side2:client-connected-p (store-client st)) (not (eq mode :offline)))
    (seed-demo-store st)
    (push (make-instance 'side2-question :host "worker02" :session-id 201
                          :prompt-id 9 :prompt-epoch 14 :options '("Yes" "No"))
          (store-questions st))
    (select-agent app (first (store-agents st)))
    (render-app-to-grid app)
    (let* ((box (find-if (lambda (b) (let ((hit (fourth b)))
                                       (and (consp hit) (eq :answer (first hit))
                                            (zerop (second hit))))) (app-ui-hitboxes app)))
           (key (if (member mode '(:clicks :replaced))
                    (list :mouse :left (second box) (first box) :press) #\1)))
      (check "answer-option-painted" box)
      (case mode
        (:replaced (incf (question-prompt-epoch (second (store-questions st)))))
        (:hidden (setf (app-desk-cursor-key app) (desk-host-key "workstation-01"))))
      (handle-key app key)
      (handle-key app key)
      (let ((sent (cl-side2:mock-transport-sent-messages tr)))
        (check (format nil "prompt-bound-to-rendered-option-~A" mode)
               (if (member mode '(:keys :clicks))
                   (and (= 1 (length sent))
                        (equal "workstation-01" (jget (json-parse (cdar sent)) "host"))
                        (= 1 (length (store-questions st))))
                   (and (null sent) (= 2 (length (store-questions st))))))))
    (when (eq mode :keys)
      (cl-side2:mock-transport-clear-sent tr)
      (switch-room app :terminal)
      (switch-room app :desk)
      (check "leaving-terminal-detaches"
             (and (null (store-attached-key st))
                  (equal '("terminal.attach" "terminal.detach")
                         (loop for m in (cl-side2:mock-transport-sent-messages tr)
                               collect (jget (json-parse (cdr m)) "type"))))))))

(let* ((app (make-instance 'cadrlet-app :store (make-instance 'side2-store)
                           :grid (make-grid 128 35)))
       (path (merge-pathnames (format nil "note-test-~D-~36R.md" (sb-posix:getpid)
                                      (random (ash 1 60))) (uiop:temporary-directory))))
  (setf (app-room app) :notebook (app-note-path app) path
        (app-note-lines app) (list "saved"))
  (save-notebook app)
  (setf (app-note-dirty app) t (app-note-lines app) (list "draft")
        (app-note-undo-stack app) '(:preserved))
  (handle-key app '(:ctrl #\r))
  (check "dirty-reload-defers" (and (pending-note-action app) (app-note-dirty app)
                                     (equal '(:preserved) (app-note-undo-stack app))))
  (handle-key app :esc)
  (check "cancel-keeps-note" (equal '("draft") (app-note-lines app)))
  (request-app-exit app)
  (handle-key app :esc)
  (check "cancel-keeps-process" (app-running app))
  (setf (app-note-path app) (uiop:temporary-directory))
  (request-app-exit app)
  (handle-key app #\s)
  (check "failed-save-keeps-unsaved-buffer"
         (and (app-running app) (app-note-dirty app) (equal '("draft") (app-note-lines app))))
  (setf (app-note-path app) path)
  (let ((draft (preserve-note-draft app)))
    (check "private-draft" (and (string= (format nil "draft~%") (uiop:read-file-string draft))
                                (zerop (logand #o077 (sb-posix:stat-mode (sb-posix:stat draft))))))
    (delete-file draft))
  (setf (app-restart-cond app) (make-condition 'side2-disconnected :host "test" :reason "test")
        (app-next-reconnect-ms app) 123 (app-note-focus app) :editor
        (app-note-vim-mode app) :insert)
  (dolist (key '(#\r #\o #\i)) (handle-key app key))
  (check "restart-letters-go-to-editor" (and (eq (app-room app) :notebook)
                                               (search "roi" (first (app-note-lines app)))))
  (switch-room app :desk)
  (handle-key app #\o)
  (check "explicit-offline-disarms-retry" (and (app-offline-p app) (zerop (app-next-reconnect-ms app))))
  (load-notebook app)
  (handle-key app #\d)
  (check "explicit-discard-reloads" (and (equal '("saved") (app-note-lines app))
                                           (not (app-note-dirty app))))
  (delete-file path))

(let ((dir (sb-ext:posix-getenv "SIDE2_FIXTURES")))
  (when dir
    (with-open-file (in (format nil "~A/wide-glyph.s2f2" dir) :element-type '(unsigned-byte 8))
      (let ((bytes (make-array (file-length in) :element-type '(unsigned-byte 8)))
            (g (make-grid 40 10)))
        (read-sequence bytes in)
        (paint-v2-grid-row g 0 (cl-side2:decode-s2f2-frame bytes) 0 0 40 0 0)
        (let ((ansi (grid-diff-ansi g)))
          (check "ansi-wide-continuation-does-not-advance"
                 (and (search "界A" ansi) (not (find (code-char 0) ansi)))))))))

;; Private integration fixture. Never consult the user's configured fleet here.
(when (sb-ext:posix-getenv "CADRLET_TEST_PORT")
  (let* ((port (parse-integer (sb-ext:posix-getenv "CADRLET_TEST_PORT")))
         (ca (sb-ext:posix-getenv "CADRLET_TEST_CA_FILE"))
         (ws (make-ws-client-from-urls
              (format nil "~A://127.0.0.1:~D/v2" (if ca "wss" "ws") port)
              :protocol :v2 :tls-ca-file ca :token (sb-ext:posix-getenv "CADRLET_TEST_TOKEN")))
         (store (make-instance 'side2-store :ws ws :protocol :v2)))
    (dotimes (attempt 2)
      (unwind-protect
           (progn
             (ws-connect ws)
             (store-note-connected store)
             (let ((welcome nil) (reply nil) (deadline (+ (safe-now-ms) 5000))
                   (session (sb-ext:posix-getenv "CADRLET_TEST_SESSION"))
                   (initial nil))
               (cl-side2:client-send-request
                (store-client store) "ping" nil
                :on-success (lambda (value) (declare (ignore value)) (setf reply t)))
               (loop until (and welcome reply (zerop (cl-side2:client-pending-count (store-client store)))) do
                 (assert (< (safe-now-ms) deadline) () "Timed out waiting for welcome, ping and terminal list")
                 (poll-fds (list (ws-client-fd ws)) (ws-wait-ms ws 100)
                           (if (cl-side2:transport-wants-write-p (ws-client-stream ws))
                               (ws-client-fd ws) -1))
                 (dolist (raw (ws-poll-messages ws))
                   (multiple-value-bind (kind failed) (handle-side2-raw-message store raw)
                     (assert (not failed) () "Private SIDE2 snapshot failed")
                     (when (eq :welcome kind)
                       (setf welcome t)
                       (when session
                         (setf initial (find-agent store (store-server-host store) (parse-integer session)))
                         ;; Overlap the welcome fan-out with an explicit refresh.
                         (refresh-all-fleet-hosts! store))))))
               (check "private v2 handshake and correlated ping"
                      (and welcome reply (= (1+ attempt) (ws-client-generation ws))))
               (when session
                 (check "private v2 reconnect and overlapping lists keep a single agent"
                        (and initial (equal (list initial) (store-agents store)) (agent-alive initial)
                             (= 1 (count initial (build-desk-tree (make-instance 'cadrlet-app :store store))
                                         :key #'desk-node-agent)))))
               (when (= attempt 1)
                 ;; Revocation exercises a server-initiated close.
                 (uiop:run-program
                  (list (sb-ext:posix-getenv "SIDE2D") "ctl" "--socket"
                        (sb-ext:posix-getenv "CADRLET_TEST_SOCKET")
                        "token" "revoke" (sb-ext:posix-getenv "CADRLET_TEST_TOKEN_ID") "--json"))
                 (handler-case
                     (loop while (< (safe-now-ms) deadline) do
                       (poll-fds (list (ws-client-fd ws)) 100)
                       (ws-poll-events ws))
                   (side2-disconnected () nil))
                 (check "daemon close releases the Cadrlet socket"
                        (and (not (ws-client-connected ws)) (= -1 (ws-client-fd ws)))))))
        (ws-close ws)
        (store-handle-disconnect store)))))

;; 7. Live smoke requires both an explicit host and an explicit token path.
(when (and (sb-ext:posix-getenv "CADRLET_TEST_LIVE_HOST")
           (sb-ext:posix-getenv "CADRLET_TEST_LIVE_TOKEN_FILE"))
(ensure-tty-shim)
(let* ((tok-path (sb-ext:posix-getenv "CADRLET_TEST_LIVE_TOKEN_FILE"))
       (tok (read-token-file tok-path)))
  (when (and tok (> (length tok) 10))
    (let ((ws (make-ws-client :host (sb-ext:posix-getenv "CADRLET_TEST_LIVE_HOST")
                              :port 8782 :path "/v1" :token tok :tls-p t
                              :tls-ca-file (sb-ext:posix-getenv "SIDE2_TLS_CA_FILE"))))
      (handler-case
          (progn
            (ws-connect ws :timeout-ms 2500)
            (let ((got-welcome nil)
                  (got-sb nil)
                  (sb-total -1)
                  (st (make-instance 'side2-store :ws ws)))
              (loop repeat 20 until got-welcome do
                (poll-fds (list (ws-client-fd ws)) 100)
                (dolist (raw (ws-poll-messages ws))
                  (let ((m (json-parse raw)))
                    (when (string= (jget m "type" "") "welcome")
                      (handle-side2-message st m)
                      (setf got-welcome t)))))
              ;; Also live-verify terminal.scrollback RPC on first live agent
              (let ((live-a (find-if #'agent-alive (store-agents st))))
                (when (and got-welcome live-a)
                  (send-terminal-scrollback st live-a 0 20 nil)
                  (loop repeat 20 until got-sb do
                    (poll-fds (list (ws-client-fd ws)) 100)
                    (dolist (raw (ws-poll-messages ws))
                      (let ((m (json-parse raw)))
                        (handle-side2-message st m)
                        (when (and (string= (jget m "type" "") "response")
                                   (string= (jget m "request" "") "terminal.scrollback")
                                   (truthy-json (jget m "ok")))
                          (setf got-sb t
                                sb-total (agent-sb-total live-a))))))))
              (ws-close ws)
              (check "live-ws-welcome" got-welcome)
              (check "live-ws-terminal-scrollback" got-sb)
              (format t "LIVE side2ctl ws-serve verified: host=~A agents=~D prompts=~D scrollback-total=~D~%"
                      (store-server-host st) (length (store-agents st)) (length (store-questions st)) sb-total)))
        (error (e)
          (error "Live ws-serve check failed: ~A" e)))))))

;;; Wi-Fi. No test invokes a live wireless provider. Stub the command boundary
;;; for CLI contracts and hold a mock scan to exercise real main-loop polling.
(let* ((text (format nil "     Network name               Security   Signal~%~
                         -------------------------------------------~%~
                         ~C[1;30m> ~C[0mOffice   HQ    psk  -7100~C[0m~C~%~
                         Office   HQ    open -3000~%~
                         Other       open    -3900~%~
                         Other       open    -6200~%~
                         Lab: West    psk     -81~%~
                         Visitor      open    **~C[1;30m**~C[0m~%~
                         old          wep (unsupported)  *~%~
                         Secure       8021x   -6500~%~
                         Foo psk Bar  psk     -6040~%~
                         broken psk invalid~%  psk -6500~%~C["
                     #\Escape #\Escape #\Escape #\Return #\Escape #\Escape #\Escape))
       (known (iw-known (format nil "Name    Security    Hidden   Last connected~%~
                                     Office   HQ    psk     yes    Aug 1, 6:00 AM~%~
                                     Lab: West      psk            May 9, 2:42 PM")))
       (nets (wifi-ranked (parse-iw-networks text known))))
  (check "wifi-iwd-scan-ansi-spaces-dedup-saved-priority"
         (equal (mapcar #'wifi-network-ssid nets)
                '("Office   HQ" "Lab: West" "Other" "Foo psk Bar" "Secure" "Visitor" "old")))
  (check "wifi-iwd-retains-connected-bss-and-converts-centidbm"
         (and (wifi-network-connected (first nets)) (wifi-network-profile (first nets))
              (equal (wifi-network-security (first nets)) "WPA-PSK")
              (= (wifi-network-dbm (first nets)) -71)
              (= (wifi-network-dbm (third nets)) -39)))
  (check "wifi-iwd-stars-and-security"
         (and (= 50 (wifi-network-strength (sixth nets)))
              (equal "802.1X" (wifi-network-security (fifth nets)))
              (equal "WEP" (wifi-network-security (seventh nets)))))
  (check "wifi-iwd-adapters"
         (equal (iw-stations (format nil "Devices in Station Mode~%Name State Scanning~%~
                                          wlan0 connected scanning~%wlp2s0 disconnected~%"))
                '(("wlan0" "connected" "scanning") ("wlp2s0" "disconnected")))))

(let* ((text (format nil ":Cafe\\: East:95:~%*:Desk\\\\Lab:70:WPA2 WPA3~%:Cafe\\: East:35:~%~
                         ::80:WPA2~%:Guest:42:WPA3~%:oops:bad:~%"))
       (nets (wifi-ranked (parse-nm-networks text (list (make-nm-profile :ssid "Guest" :uuid "abc" :key-mgmt "sae"))))))
  (check "wifi-nm-escaped-fields-hidden-duplicates"
         (equal (mapcar #'wifi-network-ssid nets) '("Desk\\Lab" "Guest" "Cafe: East")))
  (check "wifi-nm-security-known-and-priority"
         (and (equal (mapcar #'wifi-network-security nets) '("WPA2/3" "WPA3" "Open"))
              (equal (wifi-network-profile (second nets)) "abc")
              (= (wifi-network-strength (third nets)) 95))))

(let* ((calls nil)
       (password (sb-ext:string-to-octets "test wifi secret"))
       (*wifi-command*
         (lambda (program args seconds secret)
           (declare (ignore seconds))
           (push (list program args (eq secret password)) calls)
           (cond ((equal program "iwctl") nil)
                 ((member "DEVICE,TYPE,STATE" args :test #'equal)
                  (format nil "enp0:ethernet:connected~%wlp1:wifi:disconnected~%"))
                 ((member "TYPE,UUID" args :test #'equal) "802-11-wireless:saved-id")
                 ((find "802-11-wireless.ssid" args :test #'search)
                  (format nil "connection.uuid:saved-id~%802-11-wireless.ssid:Other name~%~
                               802-11-wireless-security.key-mgmt:wpa-psk~%~
                               connection.uuid:temp-id~%802-11-wireless.ssid:Cafe: Guest~%~
                               802-11-wireless-security.key-mgmt:sae~%~
                               802-11-wireless-security.psk-flags:2"))
                 (t "")))))
  (check "wifi-unavailable-iwd-falls-back-to-nm"
         (equal (multiple-value-list (wifi-discover nil)) '(:nm ("wlp1"))))
  (let* ((profiles (nm-profiles))
         (net (first (parse-nm-networks ":Other name:90:WPA2" profiles))))
    (check "wifi-nm-volatile-profile-needs-psk-again"
           (let ((row (first (parse-nm-networks ":Cafe\\: Guest:80:WPA3" profiles))))
             (and (equal (wifi-network-temporary-id row) "temp-id")
                  (not (wifi-network-profile row)))))
    (check "wifi-nm-same-ssid-open-never-inherits-psk"
           (not (wifi-network-profile (first (parse-nm-networks ":Other name:90:" profiles)))))
    (wifi-change :nm "wlp1" :connect net nil)
    (check "wifi-nm-activate-by-uuid" (member "saved-id" (second (first calls)) :test #'equal))
    (wifi-change :nm "wlp1" :forget net nil)
    (check "wifi-nm-forget-one-profile-by-uuid"
           (equal (last (second (first calls)) 4) '("connection" "delete" "uuid" "saved-id")))
    (setf (wifi-network-profile net) nil)
    (wifi-change :nm "wlp1" :connect net password)
    (check "wifi-nm-password-via-stdin-only"
           (and (third (first calls))
                (equal (last (second (first calls)) 2) '("passwd-file" "/dev/stdin"))
                (member "wifi-sec.psk-flags" (second (second calls)) :test #'equal)
                (not (search "test wifi secret" (prin1-to-string calls)))))
    (setf (wifi-network-ssid net) "--test with spaces")
    (multiple-value-bind (snapshot status) (wifi-work :iwd "wlan0" :connect net password)
      (check "wifi-iwd-stdin-option-terminator-error-wipes-octets"
             (and (null snapshot) (eq status :connect)
                  (equal (first calls)
                         '("iwctl" ("--" "station" "wlan0" "connect" "--test with spaces" "psk") t))
                  (every #'zerop password)))))
  (let ((*wifi-command* (constantly nil)))
    (check "wifi-neither-service-available"
           (eq :unavailable (nth-value 1 (wifi-work nil nil :scan nil nil))))))

;; Model iwctl's two readline callbacks over an anonymous pipe. If the
;; password and newline arrive as one batch the first read consumes both.
(ensure-tty-shim)
(let* ((proc (sb-ext:run-program
              "timeout" (list "3" "/bin/sh" "-c"
                              "printf 'Network\\n\\033[94mPassphrase: \\033[0m'
                               n=$(dd bs=64 count=1 2>/dev/null | wc -c)
                               test \"$n\" -eq 9 || exit 1
                               printf '*'
                               IFS= read -r end && test -z \"$end\"")
              :search t :input :stream :output :stream :error nil :wait nil))
       (bytes (sb-ext:string-to-octets "test pass")))
  (unwind-protect
       (check "wifi-iwctl-readline-waits-for-redisplay-before-newline"
              (progn (iw-submit proc (sb-sys:fd-stream-fd (sb-ext:process-input proc)) bytes)
                     (sb-ext:process-wait proc)
                     (eql 0 (sb-ext:process-exit-code proc))))
    (fill bytes 0)
    (sb-ext:process-close proc)))

(let ((reader (make-key-reader)))
  (feed-key-bytes reader #(27 91 50 48 48 126 97 98 99) 9 0)
  (let ((buf (key-reader-paste reader)))
    (check "wifi-raw-paste-cleared-after-decode"
           (and (equal (feed-key-bytes reader #(27 91 50 48 49 126) 6 1) '((:paste "abc")))
                (every #'zerop buf)))))

(defstruct (blocked-wifi (:include mock-wifi))
  (gate (sb-thread:make-semaphore)) (started (sb-thread:make-semaphore)))

(defmethod wifi-networks ((backend blocked-wifi) iface rescan)
  (declare (ignore iface rescan))
  (sb-thread:signal-semaphore (blocked-wifi-started backend))
  (sb-thread:wait-on-semaphore (blocked-wifi-gate backend) :timeout 3)
  (call-next-method))

(let* ((mock (make-blocked-wifi))
       (app (make-instance 'cadrlet-app :store (make-instance 'side2-store)
                           :grid (make-grid 128 35) :wifi-backend mock))
       (g (app-grid app)))
  (labels ((key (k) (handle-key app k))
           (panel () (app-wifi app))
           (snapshot () (wifi-panel-snapshot (panel)))
           (selected () (wifi-selected (panel)))
           (view () (render-app-to-grid app) (cell-grid-chars (app-grid app)))
           (click (action)
             (view)
             (let ((box (find action (app-ui-hitboxes app) :key #'fourth :test #'equal)))
               (assert box)
               (key (list :mouse :left (second box) (first box) :press))))
           (drain ()
             (loop repeat 500 while (app-workers app) do (poll-view-workers app) (sleep 0.002))
             (assert (null (app-workers app))))
           (cleared (buf) (every (lambda (ch) (char= ch #\Nul)) buf))
           (type-text (s) (map nil #'key s)))
    (setf (app-room app) :field)
    (check "wifi-f6-button" (search "[w] Wi-Fi" (view)))
    (click :wifi)
    (check "wifi-await-mock-start" (sb-thread:wait-on-semaphore (blocked-wifi-started mock) :timeout 1))
    (key #\r)
    (check "wifi-blocked-scan-still-renders-no-duplicates"
           (and (= 1 (length (app-workers app))) (<= (compute-poll-timeout-ms app) 60)
                (null (snapshot)) (search "Scanning for networks" (view))))
    (key :esc)
    (key #\w)
    (check "wifi-reopen-does-not-overlap" (and (= 1 (length (app-workers app))) (null (snapshot))))
    (sb-thread:signal-semaphore (blocked-wifi-gate mock))
    (loop repeat 200 until (sb-thread:try-semaphore (blocked-wifi-started mock))
          do (poll-view-workers app) (sleep 0.002))
    (check "wifi-stale-completion-not-published" (and (null (snapshot)) (%worker-busy-p app :wifi)))
    (sb-thread:signal-semaphore (blocked-wifi-gate mock) 30)
    (drain)
    (check "wifi-snapshot-active-ip-saved-and-bars"
           (let ((cells (view)))
             (and (search "WI-FI  /  DEMO" cells) (search "[Tab] ‹wlan0›  wlan1" cells)
                  (search "● Observatory  ·  192.0.2.7  ·  WPA3" cells)
                  (search "▂▄▆· -65dBm  ON ✓" cells)
                  (search "› Observatory" cells)
                  (equal (mapcar #'wifi-network-ssid (wifi-rows (panel)))
                         '("Observatory" "Workshop" "Guest" "Cafe")))))
    (key '(:mouse :wheel-down 42 15 :press))
    (check "wifi-wheel" (equal "Workshop" (wifi-network-ssid (selected))))
    (key :enter)
    (drain)
    (check "wifi-saved-connect" (and (wifi-network-connected (selected))
                                     (equal "Workshop" (wifi-network-ssid (selected)))))
    (click '(:wifi #\d))
    (drain)
    (check "wifi-disconnect" (and (null (wifi-snapshot-ip (snapshot)))
                                  (search "○ Disconnected" (view))))
    (key :delete)
    (check "wifi-forget-confirm" (search "Forget Workshop?" (view)))
    (key :enter)
    (key :esc)
    (check "wifi-forget-cancel" (wifi-network-profile (selected)))
    (key #\x)
    (click '(:wifi #\y))
    (drain)
    (check "wifi-forget-yes" (and (equal "Workshop" (wifi-network-ssid (selected)))
                                  (not (wifi-network-profile (selected)))))
    (key #\k)
    (check "wifi-select-open" (equal "Cafe" (wifi-network-ssid (selected))))
    (key :enter)
    (drain)
    (check "wifi-connect-open" (and (wifi-network-connected (selected))
                                    (equal "Cafe" (wifi-network-ssid (selected)))))
    (click '(:wifi 2))
    (click '(:wifi :enter))
    (let ((input (wifi-panel-input (panel))))
      (type-text "sensitive")
      (key :backspace)
      (key :f2)
      (key '(:mouse :left 1 0 :press))
      (let ((cells (view)))
        (check "wifi-input-is-modal-and-masked"
               (and (eq :field (app-room app)) (eq :password (wifi-panel-mode (panel)))
                    (search "••••••••" cells) (not (search "sensitiv" cells))
                    (not (search "sensitiv" (prin1-to-string (panel))))
                    (char= #\Nul (char input 8)))))
      (key '(:ctrl #\u))
      (check "wifi-control-u-zero" (cleared input))
      (type-text "secret123")
      (key :esc)
      (check "wifi-cancel-zero" (and (cleared input) (eq :list (wifi-panel-mode (panel)))))
      (key :enter)
      (type-text "bad")
      (key :enter)
      (check "wifi-short-passphrase-not-sent" (and (null (app-workers app)) (search "8–63" (view))))
      (type-text "secret")
      (key :enter)
      (check "wifi-submit-zero-immediate" (cleared input))
      (drain)
      (check "wifi-wrong-password-no-reflection"
             (let ((cells (view)))
               (and (search "Wrong passphrase" cells) (not (search "badsecret" cells))
                    (not (wifi-network-connected (selected))))))
      (key :enter)
      (let ((paste (copy-seq "starlight")))
        (key (list :paste paste))
        (check "wifi-paste-contained-and-wiped"
               (and (cleared paste) (not (search "starlight" (view))))))
      (key :enter)
      (drain)
      (check "wifi-psk-connect" (and (cleared input) (wifi-network-connected (selected))
                                     (wifi-network-profile (selected))
                                     (equal "Guest" (wifi-network-ssid (selected))))))
    (key :tab)
    (drain)
    (check "wifi-next-adapter" (and (equal "wlan1" (wifi-snapshot-iface (snapshot)))
                                     (not (find-if #'wifi-network-connected (wifi-rows (panel))))))
    (setf (app-grid app) (make-grid 60 12))
    (key :up)
    (check "wifi-compact-grid-scroll" (search "› Workshop" (view)))
    (key :down)
    (check "wifi-compact-grid-wrap" (search "› Guest" (view)))
    (key #\j)
    (check "wifi-compact-grid-j" (search "› Cafe" (view)))
    (setf (app-grid app) g)
    (click '(:wifi :esc))
    (check "wifi-escape-restores-f6" (and (not (panel)) (search "[w] Wi-Fi" (view))))
    (setf (app-wifi-backend app) (make-mock-wifi :adapters nil))
    (key #\w)
    (drain)
    (check "wifi-no-adapter" (search "No wireless adapter" (view)))
    (key :esc)
    (setf (app-wifi-backend app) nil)
    (let ((*wifi-command* (constantly nil)))
      (key #\w)
      (drain)
      (check "wifi-unavailable-in-panel" (search "iwd and NetworkManager unavailable" (view)))
      (key :esc))
    (let ((*wifi-command* (lambda (&rest args)
                            (declare (ignore args))
                            (error "untrusted backend message"))))
      (key #\w)
      (drain)
      (check "wifi-worker-error-redaction"
             (and (search "Wi-Fi operation failed" (view))
                  (not (search "untrusted backend" (view)))))
      (key :esc))))

;;; ============================================================================
;;; 15. Unclosed Paste Timeout, Screensaver Priority & Background Repaint Pacing
;;; ============================================================================
(let* ((reader (make-key-reader))
       (start (sb-ext:string-to-octets (format nil "~C[200~Asecret" #\Escape #\~) :external-format :utf-8))
       (jkey (sb-ext:string-to-octets "j" :external-format :utf-8)))
  (check "unclosed-paste-starts-capture-and-schedules-wait"
         (and (null (feed-key-bytes reader start (length start) 1000))
              (not (null (key-reader-paste reader)))
              (<= (key-reader-wait-ms reader 1000 5000) +paste-timeout-ms+)))
  (let ((buf (key-reader-paste reader)))
    (check "unclosed-paste-times-out-scrubs-and-recovers"
           (and (null (flush-key-reader reader (+ 1000 (- +paste-timeout-ms+ 1))))
                (equal '(:invalid-input) (flush-key-reader reader (+ 1000 +paste-timeout-ms+)))
                (null (key-reader-paste reader))
                (every #'zerop buf)
                (equal '(#\j) (feed-key-bytes reader jkey 1 (+ 1000 +paste-timeout-ms+ 10)))))))

(let* ((reader (make-key-reader))
       (junk (make-array 100 :element-type '(unsigned-byte 8) :initial-element (char-code #\1))))
  (setf (aref junk 0) 27 (aref junk 1) 91)
  (check "oversized-csi-skip-recovers-on-timeout"
         (and (equal '(:invalid-input) (feed-key-bytes reader junk 100 2000))
              (key-reader-skip-csi reader)
              (<= (key-reader-wait-ms reader 2000 5000) +skip-csi-timeout-ms+)
              (progn (flush-key-reader reader (+ 2000 +skip-csi-timeout-ms+))
                     (not (key-reader-skip-csi reader))))))

(let* ((st (make-instance 'side2-store :protocol :v2))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 80 24))))
  (setf (pending-note-action app) (lambda () nil)
        (app-screensaver-on app) t)
  (handle-key app #\j)
  (check "screensaver-wakes-before-hidden-note-prompt"
         (and (not (app-screensaver-on app))
              (not (null (pending-note-action app)))))
  (setf (app-screensaver-on app) t)
  (check "screensaver-uses-lighter-poll-interval"
         (= (compute-poll-timeout-ms app 1000) +screensaver-tick-ms+))
  (setf (app-screensaver-on app) nil
        (app-bg-dirty app) t
        (app-last-render-ms app) 1000)
  (check "bg-dirty-coalesces-within-render-interval"
         (= (compute-poll-timeout-ms app 1040) (- +bg-render-interval-ms+ 40))))

;;; ============================================================================
;;; 16. GC Write-Barrier Safe FFI Reads (Bounce Buffer + Multi-Chunk)
;;; ============================================================================
(ensure-tty-shim)
(multiple-value-bind (rc rfd wfd) (%cadrlet-cancel-pipe)
  (check "ffi-read-pipe-created" (and (zerop rc) (>= rfd 0) (>= wfd 0)))
  (unwind-protect
       (progn
         (%cadrlet-set-nonblock rfd 1)
         (let ((buf (make-array 4096 :element-type '(unsigned-byte 8)))
               (payload (sb-ext:string-to-octets "jjj" :external-format :utf-8)))
           (sb-ext:gc :full t)
           (check "ffi-read-into-empty-returns-again"
                  (multiple-value-bind (n st) (fd-read-into rfd buf)
                    (and (zerop n) (eq st :again))))
           (fd-write-octets wfd payload)
           (check "ffi-read-into-after-full-gc"
                  (multiple-value-bind (n st) (fd-read-into rfd buf)
                    (and (= n 3) (eq st :ok)
                         (equalp (subseq buf 0 3) payload)))))
         ;; Multi-chunk read larger than the 4096-byte C bounce buffer
         (let ((big (make-array 9000 :element-type '(unsigned-byte 8))))
           (dotimes (i 9000) (setf (aref big i) (mod (* i 31) 251)))
           ;; Some builders have 8 KiB pipes. A synchronous 9,000-byte
           ;; write would block before the first read. The nonblocking
           ;; writer also has a bounded poll if the reader fails.
           (%cadrlet-set-nonblock wfd 1)
           (let ((writer (sb-thread:make-thread
                          (lambda () (fd-write-octets wfd big))
                          :name "cadrlet multi-chunk pipe writer")))
             (unwind-protect
                  (let ((got (sb-ext:with-timeout 5 (fd-read-exact rfd (length big)))))
                    (check "ffi-read-exact-multi-chunk" (equalp got big)))
               (check "ffi-write-all-multi-chunk"
                      (eql (length big) (sb-thread:join-thread writer :timeout 4 :default nil))))))
         (%cadrlet-close-fd wfd)
         (setf wfd -1)
         (let ((buf (make-array 64 :element-type '(unsigned-byte 8))))
           (check "ffi-read-into-eof-after-close"
                  (multiple-value-bind (n st) (fd-read-into rfd buf)
                    (and (zerop n) (eq st :eof))))))
    (when (>= rfd 0) (%cadrlet-close-fd rfd))
    (when (>= wfd 0) (%cadrlet-close-fd wfd))))

;;; ============================================================================
;;; 17. Milestone 4: LILAC OS Hardware, Generix WM Switcher & Local Files
;;; ============================================================================

;; 17a. LILAC OS & Reform hardware/system room (mock lilac-ctl) + non-LILAC degradation
(let* ((calls nil)
       (*lilac-ctl-runner*
         (lambda (args)
           (push args calls)
           (cond
             ((equal args '("--sexp" "audio" "status"))
              (values "(:default-sink 42 :nodes ((:id 42 :kind :sink :volume 0.75 :muted nil)))" 0))
             ((equal args '("--sexp" "world" "status"))
              (values "(:active \"gen-42\" :known-good \"gen-41\" :trial \"gen-43\")" 0))
             ((equal args '("--sexp" "list"))
              (values "((:name :hostd :state :running) (:name :pipewire :state :failed))" 0))
             ((and (string= (first args) "audio") (string= (second args) "volume"))
              (values "ok" 0))
             ((and (string= (first args) "audio") (string= (second args) "mute"))
              (values "ok" 0))
             ((and (string= (first args) "power") (string= (second args) "profile"))
              (values "ok" 0))
             (t (values "" 1))))))
  (check "m4-lilac-os-present-mock" (lilac-os-present-p))
  (let ((ls (read-lilac-snapshot))
        (hw (read-hw-snapshot)))
    (check "m4-lilac-snapshot-parsed"
           (and (lilac-snapshot-available-p ls)
                (equal "gen-42" (lilac-snapshot-desktop-gen ls))
                (equal "gen-41" (lilac-snapshot-known-good-gen ls))
                (equal "gen-43" (lilac-snapshot-trial-gen ls))
                (= 1 (lilac-snapshot-running-count ls))
                (= 1 (lilac-snapshot-failed-count ls))
                (= 2 (length (lilac-snapshot-services ls)))))
    (check "m4-hw-snapshot-audio-parsed"
           (and (hw-snapshot-lilac-os-p hw)
                (= 75 (hw-snapshot-audio-pct hw))
                (null (hw-snapshot-audio-muted hw))))
    (let* ((app (make-instance 'cadrlet-app :store (make-instance 'side2-store)
                               :grid (make-grid 128 35))))
      (setf (app-hw app) hw
            (app-lilac app) ls
            (app-room app) :field)
      (render-app-to-grid app)
      (let ((cells (cell-grid-chars (app-grid app))))
        (check "m4-field-renders-lilac-and-audio"
               (and (field-showing-lilac-p app)
                    (search "LILAC OS & HERBARIUM" cells)
                    (search "gen-42" cells)
                    (search "gen-43" cells)
                    (search "1 running · 1 failed" cells)
                    (search "hostd" cells)
                    (search "Audio:" cells)
                    (search "75%" cells))))
      (handle-key app #\})
      (check "m4-field-volume-up"
             (and (= 80 (hw-snapshot-audio-pct (app-hw app)))
                  (equal '("audio" "volume" "default" "80") (first calls))))
      (handle-key app #\{)
      (check "m4-field-volume-down"
             (and (= 75 (hw-snapshot-audio-pct (app-hw app)))
                  (equal '("audio" "volume" "default" "75") (first calls))))
      (handle-key app #\m)
      (check "m4-field-mute-toggle"
             (and (hw-snapshot-audio-muted (app-hw app))
                  (equal '("audio" "mute" "default" "toggle") (first calls))))
      (handle-key app #\s)
      (render-app-to-grid app)
      (check "m4-field-toggle-to-serial"
             (and (not (field-showing-lilac-p app))
                  (search "USB-SERIAL" (cell-grid-chars (app-grid app)))
                  (search "[s] LILAC" (cell-grid-chars (app-grid app)))))
      (handle-key app #\s)
      (render-app-to-grid app)
      (check "m4-field-toggle-back-to-lilac"
             (and (field-showing-lilac-p app)
                  (search "LILAC OS & HERBARIUM" (cell-grid-chars (app-grid app))))))))

;; Non-LILAC host degradation (Alpine/Eee PC)
(let* ((*lilac-ctl-runner* :disabled)
       (hw (read-hw-snapshot))
       (ls (read-lilac-snapshot))
       (app (make-instance 'cadrlet-app :store (make-instance 'side2-store)
                           :grid (make-grid 128 35))))
  (setf (app-hw app) hw
        (app-lilac app) ls
        (app-room app) :field)
  (render-app-to-grid app)
  (let ((cells (cell-grid-chars (app-grid app))))
    (check "m4-non-lilac-degrades-to-serial"
           (and (not (lilac-os-present-p))
                (not (lilac-snapshot-available-p ls))
                (not (field-showing-lilac-p app))
                (null (hw-snapshot-audio-pct hw))
                (search "USB-SERIAL" cells)
                (not (search "LILAC OS & HERBARIUM" cells))))))

;; 17b. Generix WM window switcher & app launcher in / fuzzy picker
(let* ((rpc-log nil)
       (*gx-rpc-override*
         (lambda (method params)
           (let* ((tname (and (hash-table-p params) (gethash "name" params)))
                  (targs (and (hash-table-p params) (gethash "arguments" params))))
             (push (list method tname targs) rpc-log)
             (cond
               ((string= tname "sys_list_windows")
                (values (jhash "windows"
                               (vector (jhash "id" 12 "title" "Mozilla Firefox"
                                              "app_id" "firefox" "activity" "web" "focused" :false)
                                       (jhash "id" 7 "title" "foot"
                                              "app_id" "foot" "activity" "dev" "focused" :true)))
                        nil))
               (t (values (jhash "ok" :true) nil))))))
       (st (make-instance 'side2-store))
       (gx (make-instance 'gx-client :command '("mock-generix-mcp") :label "local"))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35))))
  (setf (app-gx app) gx)
  (seed-demo-store st)
  (multiple-value-bind (wins err) (gx-list-windows-data gx)
    (check "m4-gx-list-windows-data"
           (and (null err) (= 2 (length wins))
                (= 12 (getf (first wins) :id))
                (equal "firefox" (getf (first wins) :app-id)))))
  (open-fuzzy-picker app)
  (render-app-to-grid app)
  (let ((matches (fuzzy-matches app))
        (cells (cell-grid-chars (app-grid app))))
    (check "m4-fuzzy-merges-agents-and-wm-windows"
           (and (find-if (lambda (x) (and (fuzzy-item-p x) (eq (getf x :fuzzy-kind) :wm-window))) matches)
                (find-if (lambda (x) (not (fuzzy-item-p x))) matches)
                (search "◆ WIN" cells)
                (search "Mozilla Firefox" cells))))
  ;; Filter to Firefox window and press Enter -> sys_focus_window id=12
  (dolist (ch (coerce "mozilla" 'list)) (handle-key app ch))
  (handle-key app :enter)
  (check "m4-fuzzy-enter-focuses-wm-window"
         (and (not (app-fuzzy-open app))
              (string= "sys_focus_window" (second (first rpc-log)))
              (eql 12 (gethash "id" (third (first rpc-log))))))
  ;; Switch Activity 2 via fuzzy picker -> sys_run_command switch-activity 2
  (open-fuzzy-picker app)
  (dolist (ch (coerce "activity 2" 'list)) (handle-key app ch))
  (handle-key app :enter)
  (check "m4-fuzzy-enter-switches-activity"
         (and (string= "sys_run_command" (second (first rpc-log)))
              (equal "switch-activity" (gethash "command" (third (first rpc-log))))
              (eql 2 (gethash "argument" (third (first rpc-log))))))
  ;; Dynamic !htop launch -> sys_meta_run input="!htop"
  (open-fuzzy-picker app)
  (dolist (ch (coerce "!htop" 'list)) (handle-key app ch))
  (handle-key app :enter)
  (check "m4-fuzzy-enter-dynamic-meta-run"
         (and (string= "sys_meta_run" (second (first rpc-log)))
              (equal "!htop" (gethash "input" (third (first rpc-log))))))
  ;; Unconfigured Generix client produces no WM items
  (let* ((*gx-rpc-override* nil)
         (app-nogx (make-instance 'cadrlet-app :store st :grid (make-grid 80 24))))
    (setf (app-gx app-nogx) (make-instance 'gx-client :command nil))
    (check "m4-fuzzy-no-gx-keeps-side2-only"
           (null (gx-fuzzy-items app-nogx)))))

;; 17c. Local file browser & local editing in F5 NOTE
(let* ((tmp-root (format nil "~Acadrlet-m4-files-~D-~36R"
                         (namestring (uiop:temporary-directory))
                         (sb-posix:getpid) (random (ash 1 40))))
       (sub-dir (concatenate 'string tmp-root "/sub"))
       (hello-path (concatenate 'string sub-dir "/hello.txt"))
       (top-path (concatenate 'string tmp-root "/top.md"))
       (dot-path (concatenate 'string tmp-root "/.secret"))
       (created-path (concatenate 'string sub-dir "/created.txt")))
  (unwind-protect
       (progn
         (ensure-directories-exist (concatenate 'string sub-dir "/"))
         (with-open-file (out hello-path :direction :output :if-exists :supersede)
           (format out "hello reform~%"))
         (with-open-file (out top-path :direction :output :if-exists :supersede)
           (format out "# top~%"))
         (with-open-file (out dot-path :direction :output :if-exists :supersede)
           (format out "hidden~%"))
         (let* ((app (make-instance 'cadrlet-app :store (make-instance 'side2-store)
                                    :grid (make-grid 128 35))))
           (setf (app-room app) :notebook
                 (app-note-focus app) :list
                 (app-files-dir app) tmp-root)
           ;; Press 'f' in F5 sidebar to toggle NOTES -> FILES
           (handle-key app #\f)
           (check "m4-files-toggle-and-hide-dotfiles"
                  (and (eq :files (app-note-sidebar-mode app))
                       (equal '(".." "sub" "top.md")
                              (mapcar (lambda (e) (getf e :name)) (app-files-entries app)))))
           ;; Render F5 FILES sidebar
           (render-app-to-grid app)
           (check "m4-files-renders-sidebar"
                  (let ((cells (cell-grid-chars (app-grid app))))
                    (and (search "FILES ·" cells) (search "sub/" cells) (search "top.md" cells))))
           ;; Toggle dotfiles with '.'
           (handle-key app #\.)
           (check "m4-files-show-hidden-toggle"
                  (member ".secret" (app-files-entries app)
                          :key (lambda (e) (getf e :name)) :test #'equal))
           (handle-key app #\.)
           ;; Move down to 'sub' (index 1) and Enter -> descends into sub-dir
           (handle-key app #\j)
           (handle-key app :enter)
           (check "m4-files-enter-subdir"
                  (and (equal sub-dir (app-files-dir app))
                       (equal '(".." "hello.txt")
                              (mapcar (lambda (e) (getf e :name)) (app-files-entries app)))))
           ;; Move to hello.txt (index 1) and Enter -> opens into F5 Vim editor
           (handle-key app #\j)
           (handle-key app :enter)
           (check "m4-files-open-in-vim-editor"
                  (and (eq :editor (app-note-focus app))
                       (eq :local (app-note-source app))
                       (equal '("hello reform") (app-note-lines app))))
           ;; Edit line and save via :w
           (setf (app-note-lines app) (list "hello reform edited")
                 (app-note-dirty app) t)
           (note-exec-ex-command! app "w")
           (check "m4-files-save-writes-local-file"
                  (and (not (app-note-dirty app))
                       (search "hello reform edited" (uiop:read-file-string hello-path))))
           ;; Open/create sibling file via :e created.txt and save via :w
           (note-exec-ex-command! app "e created.txt")
           (setf (app-note-lines app) (list "fresh file")
                 (app-note-dirty app) t)
           (note-exec-ex-command! app "w")
           (check "m4-files-ex-edit-creates-and-saves"
                  (and (probe-file created-path)
                       (search "fresh file" (uiop:read-file-string created-path))))
           ;; Backspace in FILES sidebar navigates to parent directory
           (setf (app-note-focus app) :list)
           (handle-key app :backspace)
           (check "m4-files-backspace-parent-dir"
                  (equal tmp-root (app-files-dir app)))))
    (ignore-errors (uiop:delete-directory-tree (pathname (concatenate 'string tmp-root "/"))
                                               :validate t :if-does-not-exist :ignore))))

;; 18. Prompt V2 Interactive Modal (single-select, custom Other, free-form, multi-select, batch, minimize/cancel)
(let* ((tr (cl-side2:make-mock-transport :subprotocol cl-side2:+ws-subprotocol-v2+))
       (st (make-instance 'side2-store :protocol :v2 :transport tr))
       (cl (store-client st))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35))))
  (flet ((last-sent-json ()
           (let ((msgs (cl-side2:mock-transport-sent-messages tr)))
             (when msgs (json-parse (cdr (car (last msgs)))))))
         (row-str (g y)
           (let ((cols (cell-grid-cols g)))
             (subseq (cell-grid-chars g) (* y cols) (* (1+ y) cols)))))
    (cl-side2:client-connect cl)
    (cl-side2:client-poll cl 100)
    ;; Seed connected v2 daemon with one agent (#101)
    (handle-side2-raw-message
     st
     "{\"type\":\"welcome\",\"protocol\":\"side2.v2\",\"daemon_id\":\"42\",\"host_id\":\"reform-lilac\",
       \"hosts\":[{\"id\":\"reform-lilac\",\"daemon_id\":\"42\",\"status\":\"connected\"}]}")
    (handle-side2-raw-message
     st
     "{\"type\":\"event\",\"event\":\"terminal.created\",\"host\":\"reform-lilac\",
       \"payload\":{\"session_id\":\"101\",\"title\":\"codex\",\"harness\":\"codex\",\"cols\":120,\"rows\":32,\"alive\":true}}")
    (cl-side2:mock-transport-clear-sent tr)

    ;; 18a. Rich Prompt V2 batched multi-question event (single + multi + free-form)
    (handle-side2-raw-message
     st
     "{\"type\":\"event\",\"event\":\"prompt.created\",\"host\":\"reform-lilac\",
       \"payload\":{\"prompt_id\":\"55\",\"prompt_epoch\":\"3\",\"session_id\":\"101\",
         \"schema_version\":2,\"title\":\"Release Setup\",
         \"questions\":[
           {\"id\":\"arch\",\"header\":\"Target\",\"question\":\"Which architecture?\",
            \"options\":[
              {\"label\":\"aarch64\",\"description\":\"MNT Reform 2 ARM64\",\"recommended\":true},
              {\"label\":\"x86_64\",\"description\":\"Workstation\"}],
            \"multi_select\":false,\"allow_custom\":true,\"custom_placeholder\":\"Custom triple...\"},
           {\"id\":\"checks\",\"header\":\"Checks\",\"question\":\"Which checks to run?\",
            \"options\":[
              {\"label\":\"Unit tests\",\"description\":\"Fast suite\"},
              {\"label\":\"TLS verify\",\"description\":\"Pin CA check\"},
              {\"label\":\"Smoke bench\",\"description\":\"0 B idle\"}],
            \"multi_select\":true,\"allow_custom\":true},
           {\"id\":\"note\",\"header\":\"Note\",\"question\":\"Release note text?\",
            \"options\":[],\"multi_select\":false,\"allow_custom\":true,\"custom_placeholder\":\"Enter summary...\"}]}}")

    (check "pv2-projected-rich-question"
           (let ((q (first (store-questions st))))
             (and q
                  (= 55 (question-prompt-id q))
                  (= 2 (question-schema-version q))
                  (string= "Release Setup" (question-title q))
                  (= 3 (length (question-effective-items q))))))

    ;; F2 Term displays ▲ ASK badge and opens modal on Alt+Q
    (select-agent app (first (store-agents st)))
    (setf (app-room app) :terminal)
    (render-app-to-grid app)
    (check "pv2-f2-term-shows-ask-badge"
           (not (null (search "ASK (3 Qs) [Alt+Q]" (row-str (app-grid app) 1)))))
    (handle-key app '(:alt #\q))
    (check "pv2-alt-q-opens-modal-from-f2"
           (and (app-prompt-modal app)
                (= 0 (prompt-modal-step (app-prompt-modal app)))))
    (render-app-to-grid app)
    (let ((cells (cell-grid-chars (app-grid app))))
      (check "pv2-modal-renders-batch-and-recommended"
             (and (search "PROMPT #55 [1/3]" cells)
                  (search "Recommended" cells)
                  (search "MNT Reform 2 ARM64" cells))))

    ;; Answer Q1 with '1' (auto-advances to Q2)
    (handle-key app #\1)
    (check "pv2-q1-advances-to-q2"
           (and (app-prompt-modal app)
                (= 1 (prompt-modal-step (app-prompt-modal app)))))
    ;; Q2 is multi-select: toggle option 1 ('1') and option 3 ('3')
    (handle-key app #\1)
    (handle-key app #\3)
    (check "pv2-q2-multi-select-toggles"
           (equal '(0 2) (prompt-draft-selected (aref (prompt-modal-drafts (app-prompt-modal app)) 1))))
    ;; Minimize with Esc (must NOT send cancel, must preserve drafts!)
    (handle-key app :esc)
    (check "pv2-esc-minimizes-without-cancel"
           (and (null (app-prompt-modal app))
                (null (cl-side2:mock-transport-sent-messages tr))
                (= 1 (length (store-questions st)))))
    ;; Reopen with Ctrl+Shift+Q (:ctrl #\Q) -> restores step 1 and selections!
    (handle-key app '(:ctrl #\Q))
    (check "pv2-reopen-restores-draft"
           (and (app-prompt-modal app)
                (= 1 (prompt-modal-step (app-prompt-modal app)))
                (equal '(0 2) (prompt-draft-selected (aref (prompt-modal-drafts (app-prompt-modal app)) 1)))))
    ;; Press Enter on Q2 -> advances to Q3 (free-form, auto-enters custom editing!)
    (handle-key app :enter)
    (check "pv2-q3-freeform-auto-edits"
           (and (= 2 (prompt-modal-step (app-prompt-modal app)))
                (prompt-modal-editing-custom (app-prompt-modal app))))
    ;; Type + paste custom text on Q3, then Enter -> submits complete 3-answer batch!
    (dolist (ch (coerce "ship " 'list)) (handle-key app ch))
    (handle-key app '(:paste "now"))
    (handle-key app :enter)
    (check "pv2-batch-submits-all-three-answers"
           (let* ((req (last-sent-json))
                  (ans (and req (jget req "answers"))))
             (and (null (app-prompt-modal app))
                  (null (store-questions st))
                  req
                  (string= "prompt.answer" (jget req "type"))
                  (vectorp ans) (= 3 (length ans))
                  (string= "arch" (jget (aref ans 0) "id"))
                  (eql 0 (jget (aref ans 0) "option_index"))
                  (string= "checks" (jget (aref ans 1) "id"))
                  (equal '(0 2) (coerce (jget (aref ans 1) "selected_indices") 'list))
                  (string= "note" (jget (aref ans 2) "id"))
                  (string= "ship now" (jget (aref ans 2) "custom_text")))))

    ;; 18b. Single-question "Other..." custom text + Ctrl+X cancel + external resolution
    (cl-side2:mock-transport-clear-sent tr)
    (handle-side2-raw-message
     st
     "{\"type\":\"event\",\"event\":\"prompt.created\",\"host\":\"reform-lilac\",
       \"payload\":{\"prompt_id\":\"56\",\"prompt_epoch\":\"1\",\"session_id\":\"101\",
         \"schema_version\":2,\"question\":\"Pick mode\",
         \"options\":[{\"label\":\"Fast\"},{\"label\":\"Safe\"}],
         \"allow_custom\":true}}")
    (handle-key app '(:alt #\q))
    (handle-key app #\o)
    (dolist (ch (coerce "balanced" 'list)) (handle-key app ch))
    (handle-key app :enter)
    (check "pv2-single-other-sends-custom-text"
           (let ((req (last-sent-json)))
             (and req
                  (string= "prompt.answer" (jget req "type"))
                  (string= "balanced" (jget req "custom_text"))
                  (null (jget req "option_index")))))

    ;; Cancel via Ctrl+X
    (cl-side2:mock-transport-clear-sent tr)
    (handle-side2-raw-message
     st
     "{\"type\":\"event\",\"event\":\"prompt.created\",\"host\":\"reform-lilac\",
       \"payload\":{\"prompt_id\":\"57\",\"prompt_epoch\":\"1\",\"session_id\":\"101\",
         \"schema_version\":2,\"question\":\"Cancel me?\",\"options\":[\"Yes\",\"No\"]}}")
    (handle-key app '(:alt #\q))
    (handle-key app '(:ctrl #\x))
    (check "pv2-ctrl-x-cancels-prompt"
           (let ((req (last-sent-json)))
             (and (null (app-prompt-modal app))
                  req
                  (string= "prompt.answer" (jget req "type"))
                  (cl-side2:jtruthy (jget req "cancel")))))

    ;; External prompt.resolved closes open modal cleanly
    (cl-side2:mock-transport-clear-sent tr)
    (handle-side2-raw-message
     st
     "{\"type\":\"event\",\"event\":\"prompt.created\",\"host\":\"reform-lilac\",
       \"payload\":{\"prompt_id\":\"58\",\"prompt_epoch\":\"1\",\"session_id\":\"101\",
         \"schema_version\":2,\"question\":\"Resolved elsewhere?\",\"options\":[\"Yes\"]}}")
    (handle-key app '(:alt #\q))
    (check "pv2-modal-open-before-external-resolve" (not (null (app-prompt-modal app))))
    (handle-side2-raw-message
     st
     "{\"type\":\"event\",\"event\":\"prompt.resolved\",\"host\":\"reform-lilac\",
       \"payload\":{\"prompt_id\":\"58\",\"prompt_epoch\":\"1\",\"status\":\"answered\"}}")
    (render-app-to-grid app)
    (check "pv2-external-resolve-auto-closes-modal"
           (null (app-prompt-modal app)))

    ;; Small 80x24 grid render check + mouse hitbox minimize/outside-click
    (let ((small-app (make-instance 'cadrlet-app :store st :grid (make-grid 80 24))))
      (handle-side2-raw-message
       st
       "{\"type\":\"event\",\"event\":\"prompt.created\",\"host\":\"reform-lilac\",
         \"payload\":{\"prompt_id\":\"59\",\"prompt_epoch\":\"1\",\"session_id\":\"101\",
           \"schema_version\":2,\"question\":\"Small viewport check with a longer question prompt?\",
           \"options\":[{\"label\":\"Alpha\",\"description\":\"First choice\"},
                        {\"label\":\"Beta\",\"description\":\"Second choice\"}],
           \"multi_select\":true,\"allow_custom\":true}}")
      (open-prompt-modal small-app)
      (render-app-to-grid small-app)
      (check "pv2-small-80x24-renders-cleanly"
             (not (null (search "PROMPT #59" (cell-grid-chars (app-grid small-app))))))
      (let ((min-box (find :prompt-minimize (app-ui-hitboxes small-app) :key #'fourth)))
        (check "pv2-mouse-minimize-hitbox-works"
               (and min-box
                    (progn
                      (handle-mouse small-app (list :mouse :left (second min-box) (first min-box) :press))
                      (null (app-prompt-modal small-app)))))))))

;;; ============================================================================
;;; 19. Regression: build-desk-tree must never corrupt store-agents via sort
;;; ============================================================================
;; Regression for SBCL remove-if-not tail sharing: when a working agent with a
;; higher session-id sorts ahead of another host, while an idle sibling in the
;; same (host, space, tab) sits at the tail of store-agents, remove-if-not can
;; share the tail cons cell. Calling destructive SORT without copying spliced
;; duplicate copies of the working agent onto store-agents on every Desk frame.
(let* ((st (make-instance 'side2-store :protocol :v2))
       (app (make-instance 'cadrlet-app :store st :grid (make-grid 128 35)))
       (a19 (make-instance 'side2-agent :host "chungus2" :session-id 19
                           :space-id 2 :tab-id 2 :harness "nanocoder"
                           :state "working" :alive t))
       (other (make-instance 'side2-agent :host "z13-lilac" :session-id 3
                             :space-id 1 :tab-id 1 :harness "shell"
                             :state "idle" :alive t))
       (a5 (make-instance 'side2-agent :host "chungus2" :session-id 5
                          :space-id 2 :tab-id 2 :harness "shell"
                          :state "idle" :alive t)))
  (setf (store-hosts st) (list (make-instance 'side2-host :id "chungus2")
                               (make-instance 'side2-host :id "z13-lilac"))
        (store-agents st) (list a19 other a5)
        (app-room app) :desk)
  (loop repeat 10 do
    (build-desk-tree app)
    (render-app-to-grid app))
  (let* ((ags (store-agents st))
         (c19 (count-if (lambda (a) (and (string= (agent-host a) "chungus2")
                                         (= (agent-session-id a) 19)))
                        ags)))
    (check "desk-tree-sort-does-not-duplicate-working-agent"
           (and (= (length ags) 3)
                (= c19 1)
                (equal (mapcar #'agent-session-id ags) '(19 3 5))))))

(format t "CADRLET TESTS: ~D passed, ~D failed~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
