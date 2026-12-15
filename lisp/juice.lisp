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

;;; ---- Room-Switch Hairline Sweep (2 frames, ~40ms) --------------------------

(defun play-room-sweep (grid theme)
  (let* ((cols (cell-grid-cols grid))
         (bg (theme-color theme :bg))
         (amber (theme-color theme :amber))
         (fg-s (theme-color theme :fg-strong)))
    (dolist (frac '(0.45 1.0))
      (let ((w (max 4 (round (* cols frac)))))
        (grid-hline grid 2 0 w amber bg)
        (when (< w cols)
          (grid-put grid 2 (max 0 (- w 2)) "━━" fg-s bg +attr-bold+))
        (let ((ansi (grid-diff-ansi grid)))
          (when (> (length ansi) 0) (fd-write-string 1 ansi)))
        (poll-fds '(0) 18)))))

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

(defun render-screensaver (app)
  "Calm LispM phosphor screensaver: big block clock + live fleet constellation + blocked alert."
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
         (amber (theme-color th :amber))
         (green (theme-color th :green))
         (cyan (theme-color th :cyan))
         (tick (app-anim-tick app))
         (st (app-store app))
         (ags (store-agents st))
         (bl (blocked-agents))
         (hw (app-hw app)))
    (grid-clear g fg bg)
    (setf (cell-grid-cursor-visible g) nil)
    (multiple-value-bind (sec min hr day mon yr) (get-decoded-time)
      (let* ((time-str (format nil "~2,'0D:~2,'0D:~2,'0D" hr min sec))
             (clock-w (* (length time-str) 7))
             ;; Gentle slow drift (+-4 cols, +-2 rows over time) for phosphor burn-in aesthetics
             (drift-x (round (* 4 (sin (* tick 0.04)))))
             (drift-y (round (* 1.5 (cos (* tick 0.03)))))
             (cx (max 2 (min (- cols clock-w 2) (+ (floor (- cols clock-w) 2) drift-x))))
             (cy (max 3 (min (- rows 16) (+ (floor (- rows 12) 2) drift-y))))
             (date-str (format nil "~4,'0D-~2,'0D-~2,'0D  ·  CADRLET CYBERDECK  ·  ~A"
                               yr mon day
                               (if (hw-snapshot-bat-pct hw)
                                   (format nil "BAT ~D% (~A)" (hw-snapshot-bat-pct hw) (hw-snapshot-bat-status hw))
                                   (format nil "MEM ~DM" (hw-snapshot-mem-used-mb hw))))))
        (draw-big-clock g cy cx time-str (if bl (whisper-pulse-color th tick) amber) bg)
        (grid-put g (+ cy 6) (max 2 (floor (- cols (length date-str)) 2)) date-str dim bg)

        ;; Live Fleet Constellation strip
        (let* ((const-y (+ cy 8))
               (panel-w (min 76 (- cols 8)))
               (px (floor (- cols panel-w) 2)))
          (when (< (+ const-y 5) rows)
            (grid-hline g const-y px panel-w rule bg)
            (let ((hdr (format nil "FLEET CONSTELLATION · ~D AGENTS · ~D HOSTS"
                               (length ags) (length (sy-store-hosts (app-sy app))))))
              (grid-put g (+ const-y 1) (max 2 (floor (- cols (length hdr)) 2)) hdr dim bg))
            ;; Plot each side2 agent as a live phosphor glyph
            (let ((dx (+ px 2))
                  (dy (+ const-y 3)))
              (if (null ags)
                  (grid-put g dy (max 2 (floor (- cols 20) 2)) "○ No active sessions" dim bg)
                  (dolist (a ags)
                    (when (< dx (+ px panel-w -3))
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
                        (grid-put g dy dx glyph col bg (if (or is-bl is-unr is-run) +attr-bold+ 0))
                        (incf dx 2))))))
            ;; Blocked alert banner if any agent needs attention
            (when bl
              (let* ((a (first bl))
                     (msg (format nil "▲ ~D AGENT~P NEEDING ATTENTION: ~A@~A :: ~A — PRESS ANY KEY"
                                  (length bl) (length bl) (agent-harness a) (agent-host a)
                                  (if (> (length (agent-space-name a)) 0)
                                      (agent-space-name a) (agent-title a))))
                     (by (+ const-y 5)))
                (when (< by (1- rows))
                  (grid-fill g by px panel-w bg2 fg-s)
                  (grid-put g by (max px (floor (- cols (min panel-w (length msg))) 2))
                            msg (whisper-pulse-color th tick) bg2 +attr-bold+ panel-w))))))

        (let ((foot "ANY KEY TO WAKE · ALT+A BLOCKED · F9 THEME"))
          (grid-put g (- rows 2) (max 2 (floor (- cols (length foot)) 2)) foot dim bg))))))
