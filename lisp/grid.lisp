(in-package #:cadrlet)

;;; ============================================================================
;;; Themes (Amber Phosphor, Phosphor Matrix, Warm Paper, Muted Slate)
;;; ============================================================================

(defparameter *themes*
  '((:amber . ((:bg        . #x12100d)
               (:bg2       . #x1b1712)
               (:bar       . #x221c14)
               (:sel       . #x30271a)
               (:fg        . #xe8c588)
               (:fg-strong . #xf6dfb1)
               (:dim       . #x8a7352)
               (:rule      . #x443828)
               (:amber     . #xffb84d)
               (:green     . #x92cc7e)
               (:red       . #xeb6f5c)
               (:cyan      . #x84c6d1)
               (:tag-bg    . #xffb84d)
               (:tag-fg    . #x12100d)
               (:err-bg    . #x3b1d18)))
    (:matrix . ((:bg        . #x050a06)
                (:bg2       . #x0a140d)
                (:bar       . #x0d1c12)
                (:sel       . #x142e1d)
                (:fg        . #x76e888)
                (:fg-strong . #xd4ffdc)
                (:dim       . #x3d7a4a)
                (:rule      . #x1a3d24)
                (:amber     . #xffc44d)
                (:green     . #x34f57b)
                (:red       . #xff5c6c)
                (:cyan      . #x4ce8c2)
                (:tag-bg    . #x34f57b)
                (:tag-fg    . #x050a06)
                (:err-bg    . #x2b1016)))
    (:paper . ((:bg        . #xf3efe6)
               (:bg2       . #xe9e3d6)
               (:bar       . #xe0d9cb)
               (:sel       . #xd5cbb8)
               (:fg        . #x24211d)
               (:fg-strong . #x12100e)
               (:dim       . #x756d61)
               (:rule      . #xc4bcae)
               (:amber     . #xb86212)
               (:green     . #x2b7a44)
               (:red       . #xb5342a)
               (:cyan      . #x1a6684)
               (:tag-bg    . #x24211d)
               (:tag-fg    . #xf3efe6)
               (:err-bg    . #xf4d8d4)))
    (:slate . ((:bg        . #x13171d)
               (:bg2       . #x1a2029)
               (:bar       . #x1d242f)
               (:sel       . #x263140)
               (:fg        . #xd7dde6)
               (:fg-strong . #xf1f5f9)
               (:dim       . #x778496)
               (:rule      . #x343f4f)
               (:amber     . #xf2b85c)
               (:green     . #x76d194)
               (:red       . #xeb6f77)
               (:cyan      . #x74c7ec)
               (:tag-bg    . #x74c7ec)
               (:tag-fg    . #x13171d)
               (:err-bg    . #x381d23)))))

(defun theme-color (theme key)
  (let* ((alist (if (consp theme)
                    theme
                    (or (cdr (assoc theme *themes*))
                        (cdr (first *themes*)))))
         (pair (assoc key alist)))
    (if pair (cdr pair) #xe8c588)))

(defconstant +attr-bold+      1)
(defconstant +attr-italic+    2)
(defconstant +attr-inverse+   4)
(defconstant +attr-strike+    8)
(defconstant +attr-faint+     16)
(defconstant +attr-underline+ 32)

;;; ============================================================================
;;; 2D Virtual Cell Grid (double-buffered for flicker-free diff emission)
;;; ============================================================================

(defstruct (cell-grid (:constructor %make-cell-grid))
  (cols 128 :type fixnum)
  (rows 37  :type fixnum)
  (chars nil)
  (fgs   nil)
  (bgs   nil)
  (attrs nil)
  (prev-chars nil)
  (prev-fgs   nil)
  (prev-bgs   nil)
  (prev-attrs nil)
  (cursor-x 0 :type fixnum)
  (cursor-y 0 :type fixnum)
  (cursor-visible nil)
  (prev-cursor-x -1 :type fixnum)
  (prev-cursor-y -1 :type fixnum)
  (prev-cursor-visible :init)
  (force-full t))

(defun make-grid (cols rows)
  (let* ((c (max 20 cols))
         (r (max 8 rows))
         (n (* c r)))
    (%make-cell-grid
     :cols c
     :rows r
     :chars      (make-array n :element-type 'character :initial-element #\Space)
     :fgs        (make-array n :element-type '(unsigned-byte 32) :initial-element #xe8c588)
     :bgs        (make-array n :element-type '(unsigned-byte 32) :initial-element #x12100d)
     :attrs      (make-array n :element-type '(unsigned-byte 8)  :initial-element 0)
     :prev-chars (make-array n :element-type 'character :initial-element #\Null)
     :prev-fgs   (make-array n :element-type '(unsigned-byte 32) :initial-element 0)
     :prev-bgs   (make-array n :element-type '(unsigned-byte 32) :initial-element 0)
     :prev-attrs (make-array n :element-type '(unsigned-byte 8)  :initial-element 255)
     :force-full t)))

(defun grid-clear (g fg bg)
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 32) fg bg))
  (let ((n (the fixnum (* (cell-grid-cols g) (cell-grid-rows g))))
        (chars (the (simple-array character (*)) (cell-grid-chars g)))
        (fgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
        (bgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
        (attrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g))))
    (declare (type fixnum n))
    (dotimes (i n)
      (setf (aref chars i) #\Space
            (aref fgs i)   fg
            (aref bgs i)   bg
            (aref attrs i) 0)))
  (setf (cell-grid-cursor-visible g) nil))

(defun grid-fill (g y x w bg &optional (fg nil))
  (declare (optimize (speed 3) (safety 1))
           (type fixnum y x w)
           (type (unsigned-byte 32) bg))
  (let ((cols (cell-grid-cols g))
        (rows (cell-grid-rows g)))
    (declare (type fixnum cols rows))
    (when (and (>= y 0) (< y rows) (> w 0))
      (let* ((x0 (max 0 x))
             (x1 (min cols (+ x w)))
             (base (the fixnum (* y cols)))
             (chars (the (simple-array character (*)) (cell-grid-chars g)))
             (fgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
             (bgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
             (attrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g))))
        (declare (type fixnum x0 x1 base))
        (if fg
            (let ((fg32 (the (unsigned-byte 32) fg)))
              (loop for cx fixnum from x0 below x1
                    for idx fixnum = (+ base cx)
                    do (setf (aref chars idx) #\Space
                             (aref fgs idx) fg32
                             (aref bgs idx) bg
                             (aref attrs idx) 0)))
            (loop for cx fixnum from x0 below x1
                  for idx fixnum = (+ base cx)
                  do (setf (aref chars idx) #\Space
                           (aref bgs idx) bg
                           (aref attrs idx) 0)))))))

(defun grid-fill-rect (g y0 x0 h w bg &optional fg)
  (loop for dy fixnum below h do (grid-fill g (+ y0 dy) x0 w bg fg)))

(declaim (inline sanitize-cell-char))
(defun sanitize-cell-char (ch)
  (declare (optimize (speed 3) (safety 1))
           (type character ch))
  (let ((code (char-code ch)))
    (if (or (< code 32) (= code 127)) #\Space ch)))

(defun grid-put (g y x text fg &optional bg (attr 0) max-cols)
  "Write TEXT onto grid G at (Y, X). Clips cleanly at grid width or MAX-COLS (0-alloc hot path)."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum y x)
           (type (unsigned-byte 32) fg)
           (type (unsigned-byte 8) attr))
  (let ((cols (cell-grid-cols g))
        (rows (cell-grid-rows g)))
    (declare (type fixnum cols rows))
    (when (and (stringp text) (>= y 0) (< y rows))
      (let* ((limit (the fixnum (if max-cols (min cols (+ x (the fixnum max-cols))) cols)))
             (tlen (length text))
             (start-i (if (< x 0) (- x) 0))
             (cx (if (< x 0) 0 x))
             (base (the fixnum (* y cols)))
             (chars (the (simple-array character (*)) (cell-grid-chars g)))
             (fgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
             (bgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
             (attrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g))))
        (declare (type fixnum limit tlen start-i cx base))
        (if bg
            (let ((bg32 (the (unsigned-byte 32) bg)))
              (loop for i fixnum from start-i below tlen
                    while (< cx limit)
                    do (let ((idx (the fixnum (+ base cx))))
                         (setf (aref chars idx) (sanitize-cell-char (char text i))
                               (aref fgs idx) fg
                               (aref bgs idx) bg32
                               (aref attrs idx) attr))
                       (incf cx)))
            (loop for i fixnum from start-i below tlen
                  while (< cx limit)
                  do (let ((idx (the fixnum (+ base cx))))
                       (setf (aref chars idx) (sanitize-cell-char (char text i))
                             (aref fgs idx) fg
                             (aref attrs idx) attr))
                     (incf cx)))
        cx))))

(defun grid-hline (g y x w color &optional bg (ch #\─))
  "Zero-alloc horizontal rule writer."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum y x w)
           (type (unsigned-byte 32) color)
           (type character ch))
  (let ((cols (cell-grid-cols g))
        (rows (cell-grid-rows g)))
    (declare (type fixnum cols rows))
    (when (and (>= y 0) (< y rows) (> w 0))
      (let* ((x0 (max 0 x))
             (x1 (min cols (+ x w)))
             (base (the fixnum (* y cols)))
             (chars (the (simple-array character (*)) (cell-grid-chars g)))
             (fgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
             (bgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
             (attrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g))))
        (declare (type fixnum x0 x1 base))
        (loop for cx fixnum from x0 below x1
              for idx fixnum = (+ base cx)
              do (setf (aref chars idx) ch
                       (aref fgs idx) color
                       (aref attrs idx) 0)
                 (when bg (setf (aref bgs idx) (the (unsigned-byte 32) bg))))))))

(defun grid-vline (g x y0 y1 color &optional bg (ch #\│))
  "Zero-alloc vertical rule writer."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum x y0 y1)
           (type (unsigned-byte 32) color)
           (type character ch))
  (let ((cols (cell-grid-cols g))
        (rows (cell-grid-rows g)))
    (declare (type fixnum cols rows))
    (when (and (>= x 0) (< x cols))
      (let ((start (max 0 y0))
            (end (min rows y1))
            (chars (the (simple-array character (*)) (cell-grid-chars g)))
            (fgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
            (bgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
            (attrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g))))
        (declare (type fixnum start end))
        (loop for y fixnum from start below end
              for idx fixnum = (+ (the fixnum (* y cols)) x)
              do (setf (aref chars idx) ch
                       (aref fgs idx) color
                       (aref attrs idx) 0)
                 (when bg (setf (aref bgs idx) (the (unsigned-byte 32) bg))))))))

(defun grid-draw-box (g y0 x0 h w border-fg bg &key (double t) shadow-bg)
  "Draw a crisp double-line (╔═══╗) or single-line cyberdeck frame with optional drop shadow."
  (when (and (>= h 2) (>= w 2))
    (let ((tl (if double "╔" "┌"))
          (tr (if double "╗" "┐"))
          (bl (if double "╚" "└"))
          (br (if double "╝" "┘"))
          (hc (if double #\═ #\─))
          (vc (if double #\║ #\│))
          (y1 (+ y0 h -1))
          (x1 (+ x0 w -1)))
      (when shadow-bg
        (grid-fill g (1+ y1) (1+ x0) w shadow-bg)
        (loop for sy from (1+ y0) to (1+ y1) do
          (grid-fill g sy (1+ x1) 1 shadow-bg)))
      (grid-hline g y0 (1+ x0) (- w 2) border-fg bg hc)
      (grid-hline g y1 (1+ x0) (- w 2) border-fg bg hc)
      (grid-vline g x0 (1+ y0) y1 border-fg bg vc)
      (grid-vline g x1 (1+ y0) y1 border-fg bg vc)
      (grid-put g y0 x0 tl border-fg bg +attr-bold+ 1)
      (grid-put g y0 x1 tr border-fg bg +attr-bold+ 1)
      (grid-put g y1 x0 bl border-fg bg +attr-bold+ 1)
      (grid-put g y1 x1 br border-fg bg +attr-bold+ 1))))

(declaim (inline write-uint-fast))
(defun write-uint-fast (n stream)
  "Fast zero-alloc non-negative integer decimal writer for ANSI escape generation."
  (declare (optimize (speed 3) (safety 1))
           (type fixnum n))
  (cond
    ((< n 10)
     (write-char (code-char (+ 48 n)) stream))
    ((< n 100)
     (multiple-value-bind (q r) (truncate n 10)
       (write-char (code-char (+ 48 q)) stream)
       (write-char (code-char (+ 48 r)) stream)))
    ((< n 1000)
     (multiple-value-bind (q1 r1) (truncate n 100)
       (multiple-value-bind (q2 r2) (truncate r1 10)
         (write-char (code-char (+ 48 q1)) stream)
         (write-char (code-char (+ 48 q2)) stream)
         (write-char (code-char (+ 48 r2)) stream))))
    (t (princ n stream))))

(defun emit-sgr (stream fg bg attr)
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 32) fg bg)
           (type (unsigned-byte 8) attr))
  (write-char #\Escape stream)
  (write-string "[0" stream)
  (when (logtest attr +attr-bold+)      (write-string ";1" stream))
  (when (logtest attr +attr-faint+)     (write-string ";2" stream))
  (when (logtest attr +attr-italic+)    (write-string ";3" stream))
  (when (logtest attr +attr-underline+) (write-string ";4" stream))
  (when (logtest attr +attr-inverse+)   (write-string ";7" stream))
  (when (logtest attr +attr-strike+)    (write-string ";9" stream))
  (write-string ";38;2;" stream)
  (write-uint-fast (ldb (byte 8 16) fg) stream) (write-char #\; stream)
  (write-uint-fast (ldb (byte 8 8) fg) stream)  (write-char #\; stream)
  (write-uint-fast (ldb (byte 8 0) fg) stream)
  (write-string ";48;2;" stream)
  (write-uint-fast (ldb (byte 8 16) bg) stream) (write-char #\; stream)
  (write-uint-fast (ldb (byte 8 8) bg) stream)  (write-char #\; stream)
  (write-uint-fast (ldb (byte 8 0) bg) stream)
  (write-char #\m stream))

(defun grid-diff-ansi (g)
  "Compute minimal ANSI escape delta between front and back buffers, and swap.
Returns empty string \"\" when 0 cells and cursor state changed (zero foot/cage wakeups!)."
  (declare (optimize (speed 3) (safety 1)))
  (let* ((cols (cell-grid-cols g))
         (rows (cell-grid-rows g))
         (chars  (the (simple-array character (*)) (cell-grid-chars g)))
         (fgs    (the (simple-array (unsigned-byte 32) (*)) (cell-grid-fgs g)))
         (bgs    (the (simple-array (unsigned-byte 32) (*)) (cell-grid-bgs g)))
         (attrs  (the (simple-array (unsigned-byte 8) (*)) (cell-grid-attrs g)))
         (pchars (the (simple-array character (*)) (cell-grid-prev-chars g)))
         (pfgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-prev-fgs g)))
         (pbgs   (the (simple-array (unsigned-byte 32) (*)) (cell-grid-prev-bgs g)))
         (pattrs (the (simple-array (unsigned-byte 8) (*)) (cell-grid-prev-attrs g)))
         (full (cell-grid-force-full g))
         (cur-vis (not (null (cell-grid-cursor-visible g))))
         (cur-x (max 0 (min (1- cols) (cell-grid-cursor-x g))))
         (cur-y (max 0 (min (1- rows) (cell-grid-cursor-y g))))
         (cur-changed (or full
                          (not (eq cur-vis (cell-grid-prev-cursor-visible g)))
                          (and cur-vis
                               (or (/= cur-x (cell-grid-prev-cursor-x g))
                                   (/= cur-y (cell-grid-prev-cursor-y g))))))
         (any-dirty nil)
         (last-fg -1)
         (last-bg -1)
         (last-attr -1)
         (last-y -1)
         (last-x -1))
    (declare (type fixnum cols rows cur-x cur-y last-y last-x)
             (type (signed-byte 36) last-fg last-bg last-attr))
    ;; Fast pre-scan when not full-redraw: skip emitting ANSI altogether if frame is identical!
    (unless (or full cur-changed)
      (let ((n (the fixnum (* cols rows))))
        (declare (type fixnum n))
        (dotimes (i n)
          (when (or (not (char= (aref chars i) (aref pchars i)))
                    (/= (aref fgs i) (aref pfgs i))
                    (/= (aref bgs i) (aref pbgs i))
                    (/= (aref attrs i) (aref pattrs i)))
            (setf any-dirty t)
            (return))))
      (unless any-dirty
        (return-from grid-diff-ansi "")))
    (prog1
        (with-output-to-string (out)
          ;; Begin synchronized update (foot / modern terminals) + hide cursor
          (write-char #\Escape out) (write-string "[?2026h" out)
          (write-char #\Escape out) (write-string "[?25l" out)
          (dotimes (y rows)
            (let ((row-base (the fixnum (* y cols))))
              (declare (type fixnum row-base))
              (dotimes (x cols)
                (let* ((idx (the fixnum (+ row-base x)))
                       (ch (aref chars idx))
                       (fg (aref fgs idx))
                       (bg (aref bgs idx))
                       (at (aref attrs idx)))
                  (when (or full
                            (not (char= ch (aref pchars idx)))
                            (/= fg (aref pfgs idx))
                            (/= bg (aref pbgs idx))
                            (/= at (aref pattrs idx)))
                    ;; A wide base has already advanced the terminal by two.
                    (unless (char= ch #\Null)
                      (unless (and (= y last-y) (= x last-x))
                        (write-char #\Escape out) (write-char #\[ out)
                        (write-uint-fast (1+ y) out) (write-char #\; out)
                        (write-uint-fast (1+ x) out) (write-char #\H out))
                      (when (or (/= fg last-fg) (/= bg last-bg) (/= at last-attr))
                        (emit-sgr out fg bg at)
                        (setf last-fg fg last-bg bg last-attr at))
                      (write-char ch out)
                      (setf last-y y last-x
                            (if (and (< (1+ x) cols) (char= #\Null (aref chars (1+ idx))))
                                (+ x 2) (1+ x))))
                    (setf (aref pchars idx) ch
                          (aref pfgs idx)   fg
                          (aref pbgs idx)   bg
                          (aref pattrs idx) at))))))
          (write-char #\Escape out) (write-string "[0m" out)
          (when cur-vis
            (write-char #\Escape out) (write-char #\[ out)
            (write-uint-fast (1+ cur-y) out) (write-char #\; out)
            (write-uint-fast (1+ cur-x) out) (write-char #\H out)
            (write-char #\Escape out) (write-string "[?25h" out))
          (write-char #\Escape out) (write-string "[?2026l" out))
      (setf (cell-grid-force-full g) nil
            (cell-grid-prev-cursor-x g) cur-x
            (cell-grid-prev-cursor-y g) cur-y
            (cell-grid-prev-cursor-visible g) cur-vis))))

;;; ============================================================================
;;; 256-Color Palette & #rrggbb Color Helpers (for side2 terminal runs)
;;; ============================================================================

(defparameter *ansi-16-rgb*
  #(#x1b1712 #xeb6f5c #x92cc7e #xffb84d #x84c6d1 #xc89ec4 #x84c6d1 #xe8c588
    #x8a7352 #xf28b79 #xa9db98 #xffd080 #x9ed8e2 #xddb8da #x9ed8e2 #xf6dfb1))

(defparameter *xterm-256-rgb*
  (let ((tbl (make-array 256 :element-type '(unsigned-byte 32) :initial-element #xe8c588))
        (levels #(0 95 135 175 215 255)))
    (dotimes (i 16)
      (setf (aref tbl i) (aref *ansi-16-rgb* i)))
    (loop for idx from 16 below 232 do
      (let* ((n (- idx 16))
             (r (floor n 36))
             (g (floor (mod n 36) 6))
             (b (mod n 6)))
        (setf (aref tbl idx)
              (logior (ash (aref levels r) 16)
                      (ash (aref levels g) 8)
                      (aref levels b)))))
    (loop for idx from 232 below 256 do
      (let ((v (+ 8 (* (- idx 232) 10))))
        (setf (aref tbl idx) (logior (ash v 16) (ash v 8) v))))
    tbl))

(declaim (inline palette-index-to-rgb decode-packed-v2-color))

(defun palette-index-to-rgb (idx)
  (declare (optimize (speed 3) (safety 1))
           (type fixnum idx))
  (if (and (>= idx 0) (< idx 256))
      (aref (the (simple-array (unsigned-byte 32) (256)) *xterm-256-rgb*) idx)
      #xe8c588))

(defun decode-packed-v2-color (packed default-rgb)
  "Decode cl-side2 packed u32 color directly into 24-bit RGB fixnum with zero allocation."
  (declare (optimize (speed 3) (safety 1))
           (type (unsigned-byte 32) packed default-rgb))
  (let ((tag (ldb (byte 8 24) packed)))
    (declare (type (unsigned-byte 8) tag))
    (cond
      ((= tag 0) default-rgb)
      ((= tag 2) (logand packed #xFFFFFF))
      ((= tag 1) (palette-index-to-rgb (ldb (byte 8 16) packed)))
      (t default-rgb))))

(defun parse-side2-color (val default-rgb)
  (cond
    ((null val) default-rgb)
    ((integerp val) (palette-index-to-rgb val))
    ((and (stringp val) (= (length val) 7) (char= (char val 0) #\#))
     (or (ignore-errors (parse-integer val :start 1 :radix 16)) default-rgb))
    (t default-rgb)))

;;; ============================================================================
;;; ANSI / VT / Foot Key Decoder
;;; ============================================================================

(defun decode-csi-sequence (bytes start len)
  "Decode CSI sequence starting right after ESC [. Returns (values key consumed)."
  ;; Linux virtual console (TERM=linux) emits ESC [ [ A..E for F1..F5.
  (when (and (< start len) (= (aref bytes start) 91))
    (when (>= (1+ start) len)
      (return-from decode-csi-sequence (values nil 0)))
    (let ((ch (code-char (aref bytes (1+ start)))))
      (return-from decode-csi-sequence
        (values (case ch
                  (#\A :f1) (#\B :f2) (#\C :f3) (#\D :f4) (#\E :f5)
                  (t (list :csi "[" ch)))
                2))))
  (let ((i start))
    (loop while (and (< i len) (<= #x30 (aref bytes i) #x3f)) do (incf i))
    (loop while (and (< i len) (<= #x20 (aref bytes i) #x2f)) do (incf i))
    (when (>= i len)
      (return-from decode-csi-sequence (values nil 0)))
    (let* ((final (code-char (aref bytes i)))
           (params-str (map 'string #'code-char (subseq bytes start i)))
           (consumed (1+ (- i start))))
      (values
       (case final
         (#\A (if (search ";2" params-str) '(:shift :up) :up))
         (#\B (if (search ";2" params-str) '(:shift :down) :down))
         (#\C (if (search ";2" params-str) '(:shift :right) :right))
         (#\D (if (search ";2" params-str) '(:shift :left) :left))
         (#\H :home)
         (#\F :end)
         (#\Z :shift-tab)
         (#\P :f1) (#\Q :f2) (#\R :f3) (#\S :f4)
         ((#\M #\m)
          ;; SGR-1006 mouse event: ESC [ < btn ; col ; row M/m
          (if (and (> (length params-str) 1) (char= (char params-str 0) #\<))
              (let* ((s1 (position #\; params-str :start 1))
                     (s2 (and s1 (position #\; params-str :start (1+ s1)))))
                (if (and s1 s2)
                    (let* ((btn (or (ignore-errors (parse-integer params-str :start 1 :end s1)) 0))
                           (col (or (ignore-errors (parse-integer params-str :start (1+ s1) :end s2)) 1))
                           (row (or (ignore-errors (parse-integer params-str :start (1+ s2))) 1))
                           (x (max 0 (1- col)))
                           (y (max 0 (1- row)))
                           (action (if (char= final #\M) :press :release))
                           (button (cond
                                     ((logtest btn 64) (if (logtest btn 1) :wheel-down :wheel-up))
                                     ((logtest btn 32) :drag)
                                     ((= (logand btn 3) 0) :left)
                                     ((= (logand btn 3) 1) :middle)
                                     ((= (logand btn 3) 2) :right)
                                     (t :other))))
                      (list :mouse button x y action))
                    (list :csi params-str final)))
              (list :csi params-str final)))
         (#\~
          (let ((code (or (ignore-errors
                            (parse-integer params-str :junk-allowed t))
                          0))
                (shift (search ";2" params-str)))
            (case code
              (1 :home) (2 :insert) (3 :delete) (4 :end)
              (5 (if shift '(:shift :pgup) :pgup))
              (6 (if shift '(:shift :pgdn) :pgdn))
              (11 :f1) (12 :f2) (13 :f3) (14 :f4)
              (15 :f5) (17 :f6) (18 :f7) (19 :f8)
              (20 :f9) (21 :f10) (23 :f11) (24 :f12)
              (200 :paste-start) (201 :paste-end)
              (t (list :csi params-str final)))))
         (#\u
          ;; CSI-u / Kitty keyboard encoding: codepoint;modifiers u
          (let* ((semi (position #\; params-str))
                 (cp (or (ignore-errors (parse-integer params-str :end semi)) 0))
                 (mod (if semi
                          (or (ignore-errors (parse-integer params-str :start (1+ semi) :junk-allowed t)) 1)
                          1))
                 (bits (max 0 (1- mod))))
            (cond
              ((or (>= cp char-code-limit) (<= #xd800 cp #xdfff)) :invalid-input)
              ((= cp 13) :enter)
              ((= cp 27) :esc)
              ((= cp 9)  (if (logtest bits 1) :shift-tab :tab))
              ((= cp 127) :backspace)
              ((logtest bits 4) (list :ctrl (code-char cp)))
              ((logtest bits 2) (list :alt (code-char cp)))
              ((<= 32 cp 126) (code-char cp))
              (t (list :csi-u cp bits)))))
         (t (list :csi params-str final)))
       consumed))))

(defconstant +max-paste-bytes+ (* 256 1024))
(defconstant +paste-timeout-ms+ 2000)
(defconstant +skip-csi-timeout-ms+ 500)
(defparameter *paste-end-bytes* #(27 91 50 48 49 126))

(defstruct key-reader
  carry deadline paste paste-deadline (matched 0) overflow skip-csi skip-csi-deadline)

(defun %paste-byte (reader byte)
  ;; The terminator can itself straddle reads. On overflow, keep discarding
  ;; until it arrives, so the rest of the paste never becomes keyboard input.
  (let ((buf (key-reader-paste reader))
        (n (key-reader-matched reader)))
    (if (< (length buf) (+ +max-paste-bytes+ (length *paste-end-bytes*)))
        (vector-push-extend byte buf)
        (setf (key-reader-overflow reader) t))
    (setf n (cond ((= byte (aref *paste-end-bytes* n)) (1+ n))
                  ((= byte 27) 1)
                  (t 0)))
    (setf (key-reader-matched reader) n)
    (when (= n (length *paste-end-bytes*))
      (setf (key-reader-paste reader) nil
            (key-reader-paste-deadline reader) nil
            (key-reader-matched reader) 0)
      ;; Bracketed paste may contain a Wi-Fi passphrase.
      (unwind-protect
           (cond ((shiftf (key-reader-overflow reader) nil) :paste-too-large)
                 (t (handler-case
                        (list :paste (sb-ext:octets-to-string buf :end (- (length buf) n)
                                                                 :external-format :utf-8))
                      (error () :invalid-input))))
        (fill buf 0)))))

(defun key-reader-wait-ms (reader now timeout)
  (let ((wait timeout))
    (dolist (deadline (list (key-reader-deadline reader)
                            (key-reader-paste-deadline reader)
                            (key-reader-skip-csi-deadline reader))
             wait)
      (when deadline
        (setf wait (min wait (max 0 (- deadline now))))))))

(defun flush-key-reader (reader now)
  (let ((out nil))
    (when (and (key-reader-paste reader)
               (key-reader-paste-deadline reader)
               (>= now (key-reader-paste-deadline reader)))
      ;; Never allow an unclosed bracketed paste to lock out keyboard/mouse input forever.
      (let ((buf (shiftf (key-reader-paste reader) nil)))
        (setf (key-reader-paste-deadline reader) nil
              (key-reader-matched reader) 0
              (key-reader-overflow reader) nil)
        (when buf (fill buf 0))
        (push :invalid-input out)))
    (when (and (key-reader-skip-csi reader)
               (key-reader-skip-csi-deadline reader)
               (>= now (key-reader-skip-csi-deadline reader)))
      (setf (key-reader-skip-csi reader) nil
            (key-reader-skip-csi-deadline reader) nil))
    (when (and (key-reader-deadline reader) (>= now (key-reader-deadline reader)))
      (let ((carry (shiftf (key-reader-carry reader) nil)))
        (setf (key-reader-deadline reader) nil)
        (push (if (and (= 1 (length carry)) (= 27 (aref carry 0))) :esc :invalid-input) out)))
    (nreverse out)))

(defun feed-key-bytes (reader input len now)
  "Keep only an incomplete control sequence or UTF-8 scalar between reads."
  (let* ((carry (shiftf (key-reader-carry reader) nil))
         (bytes (if carry (concatenate '(vector (unsigned-byte 8)) carry (subseq input 0 len)) input))
         (end (+ (length carry) len))
         (i 0) (out nil))
    (setf (key-reader-deadline reader) nil)
    (labels ((defer (ms)
               (setf (key-reader-carry reader) (subseq bytes i end)
                     (key-reader-deadline reader) (+ now ms)
                     i end))
             (character-event (alt)
               (let* ((start (if alt (1+ i) i))
                      (b (aref bytes start))
                      (size (cond ((< b 128) 1) ((<= #xc2 b #xdf) 2)
                                  ((<= #xe0 b #xef) 3) ((<= #xf0 b #xf4) 4) (t 0))))
                 (cond
                   ((or (zerop size)
                        (loop for j from (1+ start) below (min end (+ start size))
                              thereis (not (<= #x80 (aref bytes j) #xbf))))
                    (push :invalid-input out) (setf i (1+ start)))
                   ((> (+ start size) end) (defer 1000))
                   (t
                    (let ((ch (if (= size 1) (code-char b)
                                  (ignore-errors
                                    (char (sb-ext:octets-to-string
                                           (subseq bytes start (+ start size))
                                           :external-format :utf-8) 0)))))
                      (push (cond ((null ch) :invalid-input) (alt (list :alt ch)) (t ch)) out))
                    (setf i (+ start size)))))))
      (loop for i-valid = (< i end) for b = (and i-valid (aref bytes i)) while i-valid do
        (cond
          ((key-reader-paste reader)
           (let ((event (%paste-byte reader b)))
             (when event (push event out))
             (when (key-reader-paste reader)
               (setf (key-reader-paste-deadline reader) (+ now +paste-timeout-ms+))))
           (incf i))
          ((key-reader-skip-csi reader)
           (if (<= #x40 b #x7e)
               (setf (key-reader-skip-csi reader) nil
                     (key-reader-skip-csi-deadline reader) nil)
               (setf (key-reader-skip-csi-deadline reader) (+ now +skip-csi-timeout-ms+)))
           (incf i))
          ((= b 27)
           (cond
             ((= (1+ i) end) (defer 50))
             ((= (aref bytes (1+ i)) 91)
              (multiple-value-bind (key used)
                  (decode-csi-sequence bytes (+ i 2) (min end (+ i 96)))
                (cond
                  (key
                   (incf i (+ 2 used))
                   (case key
                     (:paste-start
                      (setf (key-reader-paste reader)
                            (make-array 256 :element-type '(unsigned-byte 8)
                                            :adjustable t :fill-pointer 0)
                            (key-reader-paste-deadline reader) (+ now +paste-timeout-ms+)))
                     (:paste-end nil)
                     (otherwise (push key out))))
                  ((>= (- end i) 96)
                   (push :invalid-input out)
                   (setf (key-reader-skip-csi reader) t
                         (key-reader-skip-csi-deadline reader) (+ now +skip-csi-timeout-ms+))
                   (incf i 96))
                  (t (defer 500)))))
             ((= (aref bytes (1+ i)) 79)
              (if (>= (+ i 2) end) (defer 500)
                  (let ((ch (code-char (aref bytes (+ i 2)))))
                    (push (case ch
                            (#\A :up) (#\B :down) (#\C :right) (#\D :left)
                            (#\P :f1) (#\Q :f2) (#\R :f3) (#\S :f4)
                            (#\H :home) (#\F :end) (t (list :ss3 ch))) out)
                    (incf i 3))))
             (t (character-event t))))
          ((= b 13) (push :enter out) (incf i))
          ((= b 10) (push (list :ctrl #\j) out) (incf i))
          ((= b 9) (push :tab out) (incf i))
          ((or (= b 127) (= b 8)) (push :backspace out) (incf i))
          ((< b 32) (push (list :ctrl (code-char (+ b 96))) out) (incf i))
          (t (character-event nil)))))
    (nreverse out)))

(defun decode-key-bytes (bytes &optional (len (length bytes)))
  "Decode one complete input buffer. Interactive input uses a persistent reader."
  (let ((reader (make-key-reader)))
    (nconc (feed-key-bytes reader bytes len 0) (flush-key-reader reader 1000))))
