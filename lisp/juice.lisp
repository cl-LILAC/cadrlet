(in-package #:cadrlet)

;;; ============================================================================
;;; Cyberdeck Juice Engine: CRT Boot Intro, Theme Crossfade, Spinners,
;;; Rolling Sparklines, Hairline Room Sweep, & Idle Fleet Constellation Saver
;;; ============================================================================

(defparameter *braille-spinner* #("⠋" "⠙" "⠹" "⠸" "⠼" "⠴" "⠦" "⠧"))
(defparameter *quad-spinner*    #("◐" "◓" "◑" "◒"))
(defparameter *spark-glyphs*    "▁▂▃▄▅▆▇█")

(defun braille-spinner-char (tick)
  (aref *braille-spinner* (mod (max 0 tick) (length *braille-spinner*))))

(defun quad-spinner-char (tick)
  (aref *quad-spinner* (mod (max 0 tick) (length *quad-spinner*))))

;;; ---- RGB Color Math & Theme Dimmer Crossfade -------------------------------

(defun rgb-lerp (c1 c2 alpha)
  "Linearly interpolate 24-bit RGB integers C1 -> C2 by ALPHA in [0.0, 1.0]."
  (let* ((a (max 0.0 (min 1.0 (float alpha))))
         (r1 (ldb (byte 8 16) c1)) (g1 (ldb (byte 8 8) c1)) (b1 (ldb (byte 8 0) c1))
         (r2 (ldb (byte 8 16) c2)) (g2 (ldb (byte 8 8) c2)) (b2 (ldb (byte 8 0) c2))
         (r (round (+ r1 (* a (- r2 r1)))))
         (g (round (+ g1 (* a (- g2 g1)))))
         (b (round (+ b1 (* a (- b2 b1))))))
    (logior (ash (max 0 (min 255 r)) 16)
            (ash (max 0 (min 255 g)) 8)
            (max 0 (min 255 b)))))

(defun lerp-theme-alist (from-theme to-theme alpha)
  "Build an interpolated theme alist between FROM-THEME and TO-THEME."
  (let ((from-al (or (cdr (assoc from-theme *themes*)) (cdr (first *themes*))))
        (to-al   (or (cdr (assoc to-theme *themes*))   (cdr (first *themes*)))))
    (loop for (k . v1) in from-al
          for v2 = (or (cdr (assoc k to-al)) v1)
          collect (cons k (rgb-lerp v1 v2 alpha)))))

(defun whisper-pulse-color (theme tick)
  "Gentle 2-beat phosphor pulse between amber and bright highlight."
  (let* ((base (theme-color theme :amber))
         (hi   (theme-color theme :fg-strong))
         (phase (mod (max 0 tick) 6))
         (alpha (case phase
                  (0 0.0) (1 0.35) (2 0.65) (3 0.35) (t 0.0))))
    (rgb-lerp base hi alpha)))

;;; ---- Rolling Sparklines ----------------------------------------------------

(defun push-ring (lst val &optional (limit 24))
  (let ((next (append lst (list val))))
    (if (> (length next) limit)
        (nthcdr (- (length next) limit) next)
        next)))

(defun sparkline-string (values &optional (width 24))
  "Render numeric VALUES as a Unicode block sparkline (▁▂▃▄▅▆▇█)."
  (let ((nums (remove-if-not #'numberp values)))
    (when (null nums)
      (return-from sparkline-string (make-string (min 12 width) :initial-element #\─)))
    (let* ((tail (if (> (length nums) width)
                     (nthcdr (- (length nums) width) nums)
                     nums))
           (lo (reduce #'min tail))
           (hi (reduce #'max tail))
           (span (if (> (- hi lo) 1e-6) (- hi lo) 1.0)))
      (with-output-to-string (out)
        (dolist (v tail)
          (let* ((norm (if (> (- hi lo) 1e-6) (/ (- v lo) span) 0.5))
                 (idx (max 0 (min 7 (round (* norm 7.0))))))
            (write-char (char *spark-glyphs* idx) out)))))))

;;; ---- CRT Phosphor Power-On / Cold-Boot Sequence ----------------------------

(defun crt-sleep-or-key (ms)
  "Wait up to MS milliseconds; returns T if stdin has a key ready (user skip)."
  (let ((revs (poll-fds '(0) ms)))
    (and (> (length revs) 0) (logtest (aref revs 0) +poll-in+))))

(defun play-crt-boot-intro (grid theme &key (subtitle "CONSOLE LISP COCKPIT") (checks nil))
  "Render a crisp ~420ms CRT phosphor warm-up beam + POST tick sequence. Skips instantly on any key."
  (let* ((cols (cell-grid-cols grid))
         (rows (cell-grid-rows grid))
         (mid-y (floor rows 2))
         (mid-x (floor cols 2))
         (bg (theme-color theme :bg))
         (bg2 (theme-color theme :bg2))
         (fg (theme-color theme :fg))
         (fg-s (theme-color theme :fg-strong))
         (dim (theme-color theme :dim))
         (rule (theme-color theme :rule))
         (amber (theme-color theme :amber))
         (cyan (theme-color theme :cyan))
         (green (theme-color theme :green))
         (box-w (min 66 (- cols 6)))
         (box-h (min 14 (- rows 4)))
         (bx (floor (- cols box-w) 2))
         (by (floor (- rows box-h) 2))
         (post-items (or checks
                         (list (cons "RUNTIME" (format nil "~A ~A (~A)"
                                                       (lisp-implementation-type)
                                                       (lisp-implementation-version)
                                                       (machine-type)))
                               (cons "DISPLAY" (format nil "~Dx~D TrueColor cell-grid" cols rows))
                               (cons "HEAP"    (format nil "~,1F MiB live dynamic space"
                                                       (/ (sb-kernel:dynamic-usage) 1048576.0)))))))
    (flet ((flush ()
             (let ((ansi (grid-diff-ansi grid)))
               (when (> (length ansi) 0) (fd-write-string 1 ansi)))))
      ;; Phase 1: Horizontal CRT phosphor beam expansion (3 frames)
      (dolist (frac '(0.18 0.55 1.0))
        (grid-clear grid fg bg)
        (let* ((half (max 2 (round (* (floor cols 2) frac))))
               (x0 (max 0 (- mid-x half)))
               (w (min (- cols x0) (* 2 half))))
          (grid-hline grid mid-y x0 w amber bg)
          (grid-put grid mid-y (max 0 (- mid-x 2)) "━━━━" fg-s bg +attr-bold+))
        (flush)
        (when (crt-sleep-or-key 42) (return-from play-crt-boot-intro :skipped)))

      ;; Phase 2: Vertical iris open into framed boot box (3 frames)
      (dolist (frac '(0.30 0.70 1.0))
        (grid-clear grid fg bg)
        (let* ((cur-h (max 3 (round (* box-h frac))))
               (cy0 (max 1 (- mid-y (floor cur-h 2)))))
          (grid-fill-rect grid cy0 bx cur-h box-w bg2 fg)
          (grid-hline grid cy0 bx box-w amber bg2)
          (grid-hline grid (+ cy0 cur-h -1) bx box-w amber bg2)
          (when (>= cur-h 5)
            (grid-put grid (+ cy0 1) (+ bx 3) "CADRLET" fg-s bg2 +attr-bold+)
            (grid-put grid (+ cy0 1) (+ bx 12) subtitle cyan bg2 +attr-bold+ (- box-w 15))))
        (flush)
        (when (crt-sleep-or-key 42) (return-from play-crt-boot-intro :skipped)))

      ;; Phase 3: Crisp LispM POST check ticks (1 frame per check)
      (loop for idx from 1 to (length post-items) do
        (grid-clear grid fg bg)
        (grid-fill-rect grid by bx box-h box-w bg2 fg)
        (grid-hline grid by bx box-w rule bg2)
        (grid-hline grid (+ by box-h -1) bx box-w rule bg2)
        (grid-put grid (+ by 1) (+ bx 3) "CADRLET" amber bg2 +attr-bold+)
        (grid-put grid (+ by 1) (+ bx 12) subtitle cyan bg2 +attr-bold+ (- box-w 15))
        (grid-hline grid (+ by 2) (+ bx 2) (- box-w 4) rule bg2)
        (loop for item in post-items for i below idx
              for py = (+ by 4 i)
              while (< py (+ by box-h -2)) do
                (grid-put grid py (+ bx 3) "●" green bg2 +attr-bold+)
                (grid-put grid py (+ bx 5) (car item) dim bg2 +attr-bold+ 11)
                (grid-put grid py (+ bx 17) (cdr item) fg-s bg2 0 (- box-w 20)))
        (grid-put grid (+ by box-h -2) (+ bx 3) "PHOSPHOR ONLINE · ANY KEY TO SKIP" dim bg2 0 (- box-w 6))
        (flush)
        (when (crt-sleep-or-key 55) (return-from play-crt-boot-intro :skipped))))
    :done))

;;; ---- Room-Switch Phosphor Decode Sweep (3 frames, ~50ms, row 1-2 only) ----

(defparameter *decode-hex-glyphs* "0123456789ABCDEFλ◈░▒▓")

(defun play-room-sweep (grid theme &optional room-label)
  (let* ((cols (cell-grid-cols grid))
         (bg (theme-color theme :bg))
         (cyan (theme-color theme :cyan))
         (amber (theme-color theme :amber))
         (green (theme-color theme :green))
         (fg-s (theme-color theme :fg-strong))
         (lbl (or room-label "LINK")))
    (loop for step from 0 below 3
          for frac in '(0.38 0.78 1.0) do
            (let ((w (max 6 (round (* cols frac)))))
              (grid-hline grid 2 0 w (if (= step 2) cyan amber) bg)
              (when (< w cols)
                (grid-put grid 2 (max 0 (- w 3)) "━━━" fg-s bg +attr-bold+))
              ;; Crisp phosphor hex-decode shimmer on row 1 (resolves cleanly on final render)
              (let ((tag (case step
                           (0 (format nil "0x~2,'0X·SYNC·~A" (mod (+ 17 (length lbl) cols) 255) lbl))
                           (1 (format nil "◈ ~A · LOCK" lbl))
                           (t (format nil "● ~A" lbl)))))
                (grid-fill grid 1 0 (min cols (+ 6 (length tag))) bg)
                (grid-put grid 1 2 tag (if (= step 0) green cyan) bg +attr-bold+ (- cols 4)))
              (let ((ansi (grid-diff-ansi grid)))
                (when (> (length ansi) 0) (fd-write-string 1 ansi)))
              (poll-fds '(0) 16)))))

;;; ---- Fullscreen Cyberdeck Room Transitions (:wipe / :decode / :curtain) ----

(defun snapshot-grid-cells (g)
  "Snapshot grid G's current cell arrays as a 4-element vector (chars fgs bgs attrs)."
  (vector (copy-seq (cell-grid-chars g))
          (copy-seq (cell-grid-fgs g))
          (copy-seq (cell-grid-bgs g))
          (copy-seq (cell-grid-attrs g))))

(defun restore-grid-cells (g snap)
  "Restore grid G's current cell arrays from SNAP."
  (replace (cell-grid-chars g) (aref snap 0))
  (replace (cell-grid-fgs g)   (aref snap 1))
  (replace (cell-grid-bgs g)   (aref snap 2))
  (replace (cell-grid-attrs g) (aref snap 3))
  g)

(defun copy-grid-row-from-snap (g y snap)
  "Copy row Y from SNAP into grid G (0-alloc)."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum y))
  (let* ((cols (cell-grid-cols g))
         (start (the fixnum (* y cols)))
         (end (the fixnum (+ start cols))))
    (declare (type fixnum cols start end))
    (replace (the (simple-array character (*)) (cell-grid-chars g))
             (the (simple-array character (*)) (aref snap 0))
             :start1 start :end1 end :start2 start :end2 end)
    (replace (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g))
             (the (simple-array (unsigned-byte 32) (*)) (aref snap 1))
             :start1 start :end1 end :start2 start :end2 end)
    (replace (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g))
             (the (simple-array (unsigned-byte 32) (*)) (aref snap 2))
             :start1 start :end1 end :start2 start :end2 end)
    (replace (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g))
             (the (simple-array (unsigned-byte 8) (*)) (aref snap 3))
             :start1 start :end1 end :start2 start :end2 end)))

(defun play-fullscreen-transition (grid theme style old-snap new-snap &optional room-label)
  "Play a crisp 4-frame (~95ms) fullscreen transition from OLD-SNAP to NEW-SNAP.
STYLE: :wipe (CRT phosphor scanline wipe), :decode (Matrix glyph dissolve), :curtain (CRT iris).
Aborts immediately on any incoming keystroke so fast keyboard navigation never lags."
  (let* ((cols (cell-grid-cols grid))
         (rows (cell-grid-rows grid))
         (bg (theme-color theme :bg))
         (cyan (theme-color theme :cyan))
         (amber (theme-color theme :amber))
         (green (theme-color theme :green))
         (fg-s (theme-color theme :fg-strong))
         (lbl (or room-label "ROOM"))
         (tag (format nil " ◈ ~A · SYNC " lbl))
         (saved-vis (cell-grid-cursor-visible grid))
         (gstr *decode-hex-glyphs*)
         (glen (length gstr)))
    (setf (cell-grid-cursor-visible grid) nil)
    (flet ((flush ()
             (let ((ansi (grid-diff-ansi grid)))
               (when (> (length ansi) 0) (fd-write-string 1 ansi)))))
      (case style
        (:wipe
         ;; Start from old frame with new top/bottom chrome, sweep a blazing scanline top -> bottom
         (restore-grid-cells grid old-snap)
         (copy-grid-row-from-snap grid 0 new-snap)
         (copy-grid-row-from-snap grid (1- rows) new-snap)
         (let ((prev-by 1))
           (loop for step from 1 to 4 do
             (let ((by (min (- rows 2) (max 1 (round (* (- rows 2) (/ step 4.2)))))))
               (loop for y from prev-by below by do
                 (copy-grid-row-from-snap grid y new-snap))
               (grid-hline grid by 0 cols (if (evenp step) cyan amber) bg #\━)
               (let ((tx (max 2 (floor (- cols (length tag)) 2))))
                 (grid-put grid by tx tag fg-s bg +attr-bold+ (- cols tx)))
               (when (< (1+ by) (1- rows))
                 (grid-hline grid (1+ by) 0 cols green bg #\─))
               (flush)
               (setf prev-by by)
               (when (crt-sleep-or-key 20) (return))))))
        (:curtain
         ;; Horizontal CRT iris expanding outward from center row
         (restore-grid-cells grid old-snap)
         (copy-grid-row-from-snap grid 0 new-snap)
         (copy-grid-row-from-snap grid (1- rows) new-snap)
         (let ((mid (floor rows 2)))
           (loop for step from 1 to 4 do
             (let* ((hh (max 1 (round (* (floor (- rows 2) 2) (/ step 4.0)))))
                    (top-y (max 1 (- mid hh)))
                    (bot-y (min (- rows 2) (+ mid hh))))
               (loop for y from (1+ top-y) below bot-y do
                 (copy-grid-row-from-snap grid y new-snap))
               (grid-hline grid top-y 0 cols cyan bg #\━)
               (grid-hline grid bot-y 0 cols cyan bg #\━)
               (when (= step 1)
                 (let ((tx (max 2 (floor (- cols (length tag)) 2))))
                   (grid-put grid top-y tx tag fg-s bg +attr-bold+ (- cols tx))))
               (flush)
               (when (crt-sleep-or-key 20) (return))))))
        (:decode
         ;; 3-frame Matrix phosphor glyph dissolve across all non-space cells of the new room
         (restore-grid-cells grid new-snap)
         (let ((chars (cell-grid-chars grid))
               (fgs   (cell-grid-fgs grid))
               (attrs (cell-grid-attrs grid))
               (nchars (aref new-snap 0))
               (nfgs   (aref new-snap 1))
               (nattrs (aref new-snap 3)))
           (loop for step from 0 below 3 do
             (loop for y from 1 below (1- rows)
                   for base = (* y cols) do
                     (loop for x below cols
                           for idx = (+ base x)
                           for ch = (aref nchars idx) do
                             (when (and (char/= ch #\Space) (char/= ch #\─) (char/= ch #\│))
                               (let ((bucket (mod (+ (* y 13) (* x 7)) 3)))
                                 (if (>= bucket step)
                                     (setf (aref chars idx)
                                           (char gstr (mod (+ idx (* step 11)) glen))
                                           (aref fgs idx) (if (= bucket step) cyan green)
                                           (aref attrs idx) +attr-bold+)
                                     (setf (aref chars idx) ch
                                           (aref fgs idx) (aref nfgs idx)
                                           (aref attrs idx) (aref nattrs idx)))))))
             (flush)
             (when (crt-sleep-or-key 24) (return)))))
        (t nil))
      ;; Always finish cleanly on the exact target frame
      (restore-grid-cells grid new-snap)
      (setf (cell-grid-cursor-visible grid) saved-vis)
      (flush))))

;;; ---- Big 5-Row Block Digit Font & Idle Fleet Constellation Saver -----------

(defparameter *big-digits*
  '((#\0 . ("█████" "█   █" "█   █" "█   █" "█████"))
    (#\1 . ("  ██ " " ███ " "  ██ " "  ██ " "█████"))
    (#\2 . ("█████" "    █" "█████" "█    " "█████"))
    (#\3 . ("█████" "    █" " ████" "    █" "█████"))
    (#\4 . ("█   █" "█   █" "█████" "    █" "    █"))
    (#\5 . ("█████" "█    " "█████" "    █" "█████"))
    (#\6 . ("█████" "█    " "█████" "█   █" "█████"))
    (#\7 . ("█████" "    █" "   █ " "  █  " "  █  "))
    (#\8 . ("█████" "█   █" "█████" "█   █" "█████"))
    (#\9 . ("█████" "█   █" "█████" "    █" "█████"))
    (#\: . ("     " "  █  " "     " "  █  " "     "))))

(defun draw-big-clock (grid y x str fg bg)
  (let ((cx x))
    (loop for ch across str do
      (let ((glyph (or (cdr (assoc ch *big-digits*))
                       '("     " "     " "     " "     " "     "))))
        (loop for row in glyph for dy from 0 do
          (grid-put grid (+ y dy) cx row fg bg +attr-bold+))
        (incf cx 7)))))

(defparameter *matrix-rain-glyphs*
  "0123456789ABCDEFλΩΣΨｱｲｳｴｵｶｷｸｹｺｻｼｽｾｿﾀﾁﾂﾃﾄﾅﾆﾇﾈﾉﾊﾋﾌﾍﾎ")

(defun draw-matrix-rain-bg (grid theme tick)
  "Draw sparse, low-CPU Matrix digital rain streams behind the screensaver HUD."
  (let* ((cols (cell-grid-cols grid))
         (rows (cell-grid-rows grid))
         (bg (theme-color theme :bg))
         (head-col (theme-color theme :fg-strong))
         (mid-col  (theme-color theme :green))
         (tail-col (theme-color theme :dim))
         (fade-col (theme-color theme :rule))
         (gstr *matrix-rain-glyphs*)
         (glen (length gstr))
         (step (max 5 (floor cols 18))))
    (loop for x from 2 below (- cols 2) by step
          for col-i from 0 do
            (let* ((speed (if (zerop (mod col-i 3)) 2 1))
                   (phase (mod (+ (* col-i 13) (* tick speed)) (+ rows 14)))
                   (trail (+ 5 (mod (* col-i 7) 5))))
              (loop for d from 0 below trail
                    for y = (- phase d)
                    when (and (>= y 0) (< y rows)) do
                      (let* ((gi (mod (+ (* x 31) (* y 17) (if (zerop d) tick (floor tick 3))) glen))
                             (ch (string (char gstr gi)))
                             (col (cond ((zerop d) head-col)
                                        ((<= d 2) mid-col)
                                        ((<= d 4) tail-col)
                                        (t fade-col)))
                             (attr (if (zerop d) +attr-bold+ 0)))
                        (grid-put grid y x ch col bg attr 1)))))))

(defun render-screensaver (app)
  "Cyberdeck phosphor screensaver: Matrix digital rain [m] + big block clock + live fleet constellation."
  (let* ((g (app-grid app))
         (cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (th (app-theme app))
         (bg (theme-color th :bg))
         (bg2 (theme-color th :bg2))
         (fg (theme-color th :fg))
         (dim (theme-color th :dim))
         (rule (theme-color th :rule))
         (amber (theme-color th :amber))
         (green (theme-color th :green))
         (cyan (theme-color th :cyan))
         (tick (app-anim-tick app))
         (st (app-store app))
         (ags (store-agents st))
         (bl (blocked-agents))
         (hw (app-hw app))
         (rain-p (not (eq (app-saver-mode app) :constellation))))
    (grid-clear g fg bg)
    (setf (cell-grid-cursor-visible g) nil)
    (when rain-p
      (draw-matrix-rain-bg g th tick))
    (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
      (let* ((time-str (format nil "~2,'0D:~2,'0D:~2,'0D" hr min sec))
             (clock-w (* (length time-str) 7))
             ;; Gentle slow drift (+-3 cols, +-1 row over time) for phosphor aesthetics
             (drift-x (round (* 3 (sin (* tick 0.04)))))
             (drift-y (round (* 1 (cos (* tick 0.03)))))
             (panel-w (min 76 (- cols 6)))
             (panel-h (if bl 16 14))
             (px (max 2 (min (- cols panel-w 2) (+ (floor (- cols panel-w) 2) drift-x))))
             (py (max 2 (min (- rows panel-h 3) (+ (floor (- rows panel-h) 2) drift-y))))
             (cx (max (+ px 2) (+ px (floor (- panel-w clock-w) 2))))
             (cy (+ py 2))
             (qlow (sy-store-quota-lowest-pct (app-sy app)))
             (date-str (format nil "~4,'0D-~2,'0D-~2,'0D · CADRLET · ~A~A"
                               yr mon day
                               (if (hw-snapshot-bat-pct hw)
                                   (format nil "BAT ~D% (~A)" (hw-snapshot-bat-pct hw) (hw-snapshot-bat-status hw))
                                   (format nil "MEM ~DM" (hw-snapshot-mem-used-mb hw)))
                               (if (numberp qlow) (format nil " · Q:~D%" (round qlow)) ""))))
        ;; Floating cyberdeck HUD card over Matrix rain
        (grid-fill-rect g py px panel-h panel-w bg2 fg)
        (grid-draw-box g py px panel-h panel-w (if bl (whisper-pulse-color th tick) cyan) bg2 :double t :shadow-bg bg)
        (draw-big-clock g cy cx time-str (if bl (whisper-pulse-color th tick) amber) bg2)
        (grid-put g (+ cy 6) (max (+ px 2) (+ px (floor (- panel-w (length date-str)) 2)))
                  date-str dim bg2 0 (- panel-w 4))

        ;; Live Fleet Constellation strip
        (let ((const-y (+ cy 8)))
          (when (< (+ const-y 3) (+ py panel-h -1))
            (grid-hline g const-y (+ px 2) (- panel-w 4) rule bg2)
            (let ((hdr (format nil "FLEET · ~D AGENTS · ~D HOSTS"
                               (length ags) (length (sy-store-hosts (app-sy app))))))
              (grid-put g (+ const-y 1) (max (+ px 2) (+ px (floor (- panel-w (length hdr)) 2))) hdr dim bg2))
            ;; Plot each side2 agent as a live phosphor glyph
            (let ((dx (+ px 3))
                  (dy (+ const-y 2)))
              (if (null ags)
                  (grid-put g dy (+ px (floor (- panel-w 20) 2)) "○ No active sessions" dim bg2)
                  (dolist (a ags)
                    (when (< dx (+ px panel-w -4))
                      (let* ((is-bl (or (agent-question st a) (string= (agent-state a) "blocked")))
                             (is-unr (agent-done-unread-p st a))
                             (is-run (string= (agent-state a) "working"))
                             (glyph (cond (is-bl "▲")
                                          (is-unr "λ")
                                          (is-run (braille-spinner-char tick))
                                          ((agent-attention a) "◆")
                                          (t "○")))
                             (col (cond (is-bl (whisper-pulse-color th tick))
                                        ((or is-unr is-run) green)
                                        ((agent-attention a) cyan)
                                        (t dim))))
                        (grid-put g dy dx glyph col bg2 (if (or is-bl is-unr is-run) +attr-bold+ 0))
                        (incf dx 2))))))
            ;; Blocked alert banner if any agent needs attention
            (when (and bl (< (+ const-y 4) (+ py panel-h -1)))
              (let* ((a (first bl))
                     (msg (format nil "▲ ~D NEEDING ATTENTION: ~A@~A :: ~A"
                                  (length bl) (agent-harness a) (agent-host a)
                                  (if (> (length (agent-space-name a)) 0)
                                      (agent-space-name a) (agent-title a))))
                     (by (+ const-y 4)))
                (grid-put g by (+ px 3) msg (whisper-pulse-color th tick) bg2 +attr-bold+ (- panel-w 6))))))

        (let ((foot (format nil "ANY KEY WAKE · [m] ~A · [F9] THEME · [Alt+A] BLOCKED"
                            (if rain-p "STARFIELD" "MATRIX RAIN"))))
          (grid-put g (- rows 2) (max 2 (floor (- cols (length foot)) 2)) foot dim bg))))))
