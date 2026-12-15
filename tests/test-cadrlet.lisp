(dolist (f '("lisp/package.lisp"
             "lisp/ffi.lisp"
             "lisp/json.lisp"
             "lisp/grid.lisp"
             "lisp/ws.lisp"
             "lisp/hardware.lisp"
             "lisp/side2.lisp"
             "lisp/switchyard.lisp"
             "lisp/generix.lisp"
             "lisp/ui.lisp"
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
    "{\"type\":\"welcome\",\"host\":\"steam-machine1\",\"daemon_id\":7,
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
  (check "fuzzy-score-subseq" (and (integerp (fuzzy-score "cdr" "cadrlet agy @steam-machine1"))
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
      "{\"hosts\":[{\"id\":\"chungus2\",\"hostname\":\"cachyos-chungus2\",\"platform\":\"linux\",\"architecture\":\"x86_64\",
         \"observation\":{\"freshness\":\"fresh\",\"snapshot\":{\"cpu\":{\"utilization_percent\":12.5,\"load_1m\":0.8},
         \"memory\":{\"total_bytes\":68719476736,\"available_bytes\":34359738368},
         \"gpus\":[{\"driver\":\"amdgpu\",\"busy_percent\":20.0,\"vram_total_bytes\":25769803776,\"vram_used_bytes\":12884901888}]}}}],
        \"workloads\":[{\"id\":\"ollama\",\"name\":\"Ollama\",\"device_id\":\"chungus2\",\"lifecycle\":\"running\",\"health\":\"healthy\",\"backend\":\"podman\",\"purpose\":\"Local LLM server\"}]}"))
    (parse-sy-locks!
     sy
     (json-parse
      "{\"ledgers\":[{\"device\":\"CHUNGUS2\",\"state\":\"held\",\"current\":{\"owner\":\"swatson\",\"scope\":\"test\"}},{\"device\":\"THOR\",\"state\":\"free\"}]}"))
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
    (when (and (probe-file "/run/user/1000/generix/generix-mcp.sock")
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

;; 7. Optional live integration check against local side2ctl ws-serve if token exists
(ensure-tty-shim)
(let* ((tok-path (merge-pathnames ".config/side2/phone_token"
                                  (pathname (concatenate 'string (sb-ext:posix-getenv "HOME") "/"))))
       (tok (read-token-file tok-path)))
  (when (and tok (> (length tok) 10))
    (let ((ws (make-ws-client :host "100.96.43.31" :port 8782 :path "/v1" :token tok)))
      (handler-case
          (progn
            (ws-connect ws :timeout-ms 2500)
            (let ((got-welcome nil)
                  (st (make-instance 'side2-store :ws ws)))
              (loop repeat 20 until got-welcome do
                (poll-fds (list (ws-client-fd ws)) 100)
                (dolist (raw (ws-poll-messages ws))
                  (let ((m (json-parse raw)))
                    (when (string= (jget m "type" "") "welcome")
                      (handle-side2-message st m)
                      (setf got-welcome t)))))
              (ws-close ws)
              (check "live-ws-welcome" got-welcome)
              (format t "LIVE side2ctl ws-serve verified: host=~A agents=~D prompts=~D~%"
                      (store-server-host st) (length (store-agents st)) (length (store-questions st)))))
        (error (e)
          (format t "LIVE ws-serve check skipped (~A)~%" e))))))

(format t "CADRLET TESTS: ~D passed, ~D failed~%" *pass* *fail*)
(sb-ext:exit :code (if (zerop *fail*) 0 1))
