(in-package #:cadrlet)

;;; ============================================================================
;;; Real Linux / Eee PC 900A Hardware Sensors (F6 Field Room & Top Bar)
;;; ============================================================================

(defstruct hw-snapshot
  (bat-pct nil)
  (bat-status "n/a" :type string)
  (bat-watts nil)
  (bat-hours nil)
  (ac-online nil)
  (backlight-path nil)
  (backlight-pct nil)
  (backlight-cur 0 :type fixnum)
  (backlight-max 0 :type fixnum)
  (audio-pct nil)
  (audio-muted nil)
  (mem-used-mb 0 :type fixnum)
  (mem-total-mb 0 :type fixnum)
  (swap-used-mb 0 :type fixnum)
  (swap-total-mb 0 :type fixnum)
  (cpu-temp-c nil)
  (cpu-mhz nil)
  (she-mode nil)
  (power-profile nil)
  (load-1m "0.00" :type string)
  (wifi-iface "wlan0" :type string)
  (wifi-up nil)
  (wifi-dbm nil)
  (pointer-speed 1.0)
  (pointer-tap t)
  (lilac-os-p nil))

(defstruct lilac-snapshot
  (available-p nil)
  (desktop-gen nil)
  (known-good-gen nil)
  (trial-gen nil)
  (session-profile nil)
  (running-count 0 :type fixnum)
  (failed-count 0 :type fixnum)
  (services nil)
  (error-text nil))

(defvar *lilac-ctl-runner* nil
  "Optional test override: function (lambda (args)) returning (values stdout exit-code), or :disabled to simulate a non-LILAC host.")

(defun lilac-ctl-path ()
  (let ((env (sb-ext:posix-getenv "LILAC_CTL_BIN")))
    (dolist (cand (remove nil (list env "/usr/local/bin/lilac-ctl" "/usr/bin/lilac-ctl")))
      (when (and (stringp cand) (plusp (length cand)) (probe-file cand))
        (return cand)))))

(defun lilac-os-present-p ()
  (cond
    ((eq *lilac-ctl-runner* :disabled) nil)
    ((functionp *lilac-ctl-runner*) t)
    (t (and (lilac-ctl-path)
            (or (probe-file "/etc/lilac/session.sexp")
                (probe-file "/etc/lilac/policy.sexp")
                (sb-ext:posix-getenv "LILAC_DESKTOP_GENERATION")
                (sb-ext:posix-getenv "LILAC_SESSION_PROFILE"))))))

(defun %normalize-sexp-booleans (form)
  (cond
    ((eq form :nil) nil)
    ((eq form :t) t)
    ((consp form)
     (cons (%normalize-sexp-booleans (car form))
           (%normalize-sexp-booleans (cdr form))))
    (t form)))

(defun read-sexp-safe (str)
  "Read a pure-data s-expression from STR with *READ-EVAL* NIL, returning NIL on error."
  (when (and (stringp str) (plusp (length (string-trim '(#\Space #\Tab #\Return #\Newline) str))))
    (ignore-errors
      (with-standard-io-syntax
        (let ((*read-eval* nil)
              (*package* (find-package :keyword)))
          (%normalize-sexp-booleans (read-from-string str nil nil)))))))

(defun run-lilac-ctl (args)
  "Run lilac-ctl with ARGS (list of strings). Returns (values stdout-string exit-code)."
  (when (eq *lilac-ctl-runner* :disabled)
    (return-from run-lilac-ctl (values nil -1)))
  (when (functionp *lilac-ctl-runner*)
    (return-from run-lilac-ctl (funcall *lilac-ctl-runner* args)))
  (let ((bin (lilac-ctl-path)))
    (unless bin
      (return-from run-lilac-ctl (values nil -1)))
    (handler-case
        (let* ((out (make-string-output-stream))
               (proc (sb-ext:run-program bin args :search nil :input nil :output out :error nil :wait t)))
          (values (get-output-stream-string out) (sb-ext:process-exit-code proc)))
      (error () (values nil -1)))))

(defun lilac-ctl-sexp (&rest args)
  "Invoke lilac-ctl --sexp ARGS... and return parsed pure-data form, or NIL."
  (multiple-value-bind (out code) (run-lilac-ctl (cons "--sexp" args))
    (when (and (eql code 0) (stringp out))
      (read-sexp-safe out))))

(defun list-sysfs-subdirs (parent)
  "Return sorted list of immediate child paths under sysfs directory PARENT."
  (ignore-errors
    (let* ((dir-pn (sb-ext:parse-native-namestring
                    (concatenate 'string (string-right-trim "/" parent) "/")
                    nil *default-pathname-defaults* :as-directory t))
           (pat (make-pathname :name :wild :type :wild :defaults dir-pn))
           (entries (directory pat :resolve-symlinks nil)))
      (sort (mapcar (lambda (p) (string-right-trim "/" (sb-ext:native-namestring p))) entries)
            #'string<))))

(defun read-file-line (path)
  (ignore-errors
    (with-open-file (in path :direction :input :if-does-not-exist nil)
      (when in
        (let ((ln (read-line in nil nil)))
          (when ln (string-trim '(#\Space #\Tab #\Return #\Newline) ln)))))))

(defun read-file-int (path)
  (let ((s (read-file-line path)))
    (when s (ignore-errors (parse-integer s :junk-allowed t)))))

(defun find-backlight-dir ()
  (or (dolist (p '("/sys/class/backlight/eeepc"
                   "/sys/class/backlight/intel_backlight"
                   "/sys/class/backlight/amdgpu_bl0"
                   "/sys/class/backlight/amdgpu_bl1"
                   "/sys/class/backlight/pwm_backlight"
                   "/sys/class/backlight/backlight"
                   "/sys/class/backlight/edp-backlight"
                   "/sys/class/backlight/acpi_video0"))
        (when (probe-file (concatenate 'string p "/max_brightness"))
          (return p)))
      (dolist (p (list-sysfs-subdirs "/sys/class/backlight"))
        (when (probe-file (concatenate 'string p "/max_brightness"))
          (return p)))))

(defun find-battery-dir ()
  (or (dolist (p '("/sys/class/power_supply/BAT0"
                   "/sys/class/power_supply/BAT1"
                   "/sys/class/power_supply/reform-battery"))
        (when (probe-file (concatenate 'string p "/capacity"))
          (return p)))
      (dolist (p (list-sysfs-subdirs "/sys/class/power_supply"))
        (when (and (string-equal (or (read-file-line (concatenate 'string p "/type")) "") "Battery")
                   (probe-file (concatenate 'string p "/capacity")))
          (return p)))))

(defun find-ac-dir ()
  (or (dolist (p '("/sys/class/power_supply/AC0"
                   "/sys/class/power_supply/AC"
                   "/sys/class/power_supply/ACAD"))
        (when (probe-file (concatenate 'string p "/online"))
          (return p)))
      (dolist (p (list-sysfs-subdirs "/sys/class/power_supply"))
        (when (and (member (or (read-file-line (concatenate 'string p "/type")) "")
                           '("Mains" "USB") :test #'string-equal)
                   (probe-file (concatenate 'string p "/online")))
          (return p)))))

(declaim (ftype (function (t) t) split-whitespace)
         (ftype (function (&optional t) (values t t)) read-pointer-config))

(defun wireless-signal (&optional iface)
  "Return the first linked interface (or IFACE) and its RSSI in dBm."
  (handler-case
      (with-open-file (in "/proc/net/wireless" :if-does-not-exist nil)
        (when in
          (loop for line = (read-line in nil) while line
                for colon = (position #\: line)
                when colon do
                  (let* ((name (string-trim '(#\Space #\Tab) (subseq line 0 colon)))
                         (fields (split-whitespace (subseq line (1+ colon))))
                         (dbm (and (third fields) (parse-integer (third fields) :junk-allowed t))))
                    (when (and (or (null iface) (equal name iface)) dbm (minusp dbm))
                      (return (values name dbm)))))))
    (error () nil)))

(defun read-hw-snapshot ()
  (let ((hw (make-hw-snapshot))
        (lilac-p (lilac-os-present-p)))
    (setf (hw-snapshot-lilac-os-p hw) (not (null lilac-p)))
    ;; Battery (BAT0 / Reform / generic power_supply Battery)
    (let* ((bdir (find-battery-dir))
           (adir (find-ac-dir))
           (cap (when bdir (read-file-int (concatenate 'string bdir "/capacity"))))
           (st  (when bdir (read-file-line (concatenate 'string bdir "/status"))))
           (ac  (when adir (read-file-int (concatenate 'string adir "/online"))))
           (pnow (when bdir (read-file-int (concatenate 'string bdir "/power_now"))))
           (cur (when bdir (read-file-int (concatenate 'string bdir "/current_now"))))
           (vol (when bdir (read-file-int (concatenate 'string bdir "/voltage_now"))))
           (enow (when bdir (read-file-int (concatenate 'string bdir "/energy_now"))))
           (cnow (when bdir (read-file-int (concatenate 'string bdir "/charge_now")))))
      (setf (hw-snapshot-bat-pct hw) cap
            (hw-snapshot-bat-status hw) (or st "AC")
            (hw-snapshot-ac-online hw) (and ac (= ac 1)))
      (cond
        ((and pnow (> (abs pnow) 0))
         (let ((watts (/ (float (abs pnow)) 1.0e6)))
           (setf (hw-snapshot-bat-watts hw) watts)
           (when (and enow (> enow 0) (string-equal (or st "") "Discharging"))
             (setf (hw-snapshot-bat-hours hw) (/ (float enow) (float (abs pnow)))))))
        ((and cur vol (> (abs cur) 0) (> vol 0))
         (let ((watts (/ (* (float (abs cur)) (float vol)) 1.0e12)))
           (setf (hw-snapshot-bat-watts hw) watts)
           (when (and cnow (> cnow 0) (string-equal (or st "") "Discharging"))
             (setf (hw-snapshot-bat-hours hw) (/ (float cnow) (float (abs cur)))))))))
    ;; Backlight
    (let ((bdir (find-backlight-dir)))
      (when bdir
        (let ((cur (or (read-file-int (concatenate 'string bdir "/brightness")) 0))
              (mx  (or (read-file-int (concatenate 'string bdir "/max_brightness")) 1)))
          (setf (hw-snapshot-backlight-path hw) bdir
                (hw-snapshot-backlight-cur hw) cur
                (hw-snapshot-backlight-max hw) mx
                (hw-snapshot-backlight-pct hw) (round (* 100.0 (/ (float cur) (max 1.0 (float mx)))))))))
    ;; LILAC OS audio & power fallback via lilac-ctl --sexp
    (when lilac-p
      (let ((audio (lilac-ctl-sexp "audio" "status")))
        (when (and (consp audio) (keywordp (first audio)))
          (let* ((nodes (getf audio :nodes))
                 (def-id (getf audio :default-sink))
                 (node (or (and def-id (find def-id nodes :key (lambda (n) (getf n :id)) :test #'equal))
                           (find-if (lambda (n) (eq (getf n :kind) :sink)) nodes)
                           (first nodes)))
                 (vol (or (getf audio :volume) (and node (getf node :volume))))
                 (muted (or (getf audio :muted) (and node (getf node :muted)))))
            (when (numberp vol)
              (setf (hw-snapshot-audio-pct hw)
                    (if (<= vol 2.0) (round (* vol 100.0)) (round vol))
                    (hw-snapshot-audio-muted hw) (not (null muted))))))))
    ;; Memory (/proc/meminfo)
    (ignore-errors
      (with-open-file (in "/proc/meminfo" :direction :input :if-does-not-exist nil)
        (when in
          (let ((mt 0) (ma 0) (st 0) (sf 0))
            (loop for ln = (read-line in nil nil) while ln do
              (cond
                ((and (>= (length ln) 9) (string= ln "MemTotal:" :end1 9))
                 (setf mt (or (parse-integer ln :start 9 :junk-allowed t) 0)))
                ((and (>= (length ln) 13) (string= ln "MemAvailable:" :end1 13))
                 (setf ma (or (parse-integer ln :start 13 :junk-allowed t) 0)))
                ((and (>= (length ln) 10) (string= ln "SwapTotal:" :end1 10))
                 (setf st (or (parse-integer ln :start 10 :junk-allowed t) 0)))
                ((and (>= (length ln) 9) (string= ln "SwapFree:" :end1 9))
                 (setf sf (or (parse-integer ln :start 9 :junk-allowed t) 0)))))
            (setf (hw-snapshot-mem-total-mb hw) (round mt 1024)
                  (hw-snapshot-mem-used-mb hw) (round (max 0 (- mt ma)) 1024)
                  (hw-snapshot-swap-total-mb hw) (round st 1024)
                  (hw-snapshot-swap-used-mb hw) (round (max 0 (- st sf)) 1024))))))
    ;; Loadavg
    (let ((ld (read-file-line "/proc/loadavg")))
      (when ld
        (let ((sp (position #\Space ld)))
          (setf (hw-snapshot-load-1m hw) (if sp (subseq ld 0 sp) ld)))))
    ;; CPU temp
    (dolist (p '("/sys/class/thermal/thermal_zone0/temp"
                 "/sys/class/hwmon/hwmon0/temp1_input"
                 "/sys/class/hwmon/hwmon1/temp1_input"))
      (let ((mc (read-file-int p)))
        (when (and mc (> mc 1000))
          (setf (hw-snapshot-cpu-temp-c hw) (round mc 1000))
          (return))))
    ;; CPU frequency (MHz) & ASUS Eee PC Super Hybrid Engine (cpufv)
    (let ((khz (read-file-int "/sys/devices/system/cpu/cpu0/cpufreq/scaling_cur_freq")))
      (when (and khz (> khz 100000))
        (setf (hw-snapshot-cpu-mhz hw) (round khz 1000))))
    (let ((fv (read-file-line "/sys/devices/platform/eeepc/cpufv")))
      (when (and fv (> (length fv) 0))
        (let ((last-ch (char fv (1- (length fv)))))
          (setf (hw-snapshot-she-mode hw)
                (case last-ch
                  (#\2 "COOL")
                  (#\1 "NORM")
                  (#\0 "PERF")
                  (t fv))))))
    ;; Active power profile (saved state or derived from SHE / scaling_max_freq)
    (let* ((saved (read-file-line "/var/lib/cadrlet/power-profile"))
           (maxf (read-file-int "/sys/devices/system/cpu/cpu0/cpufreq/scaling_max_freq")))
      (setf (hw-snapshot-power-profile hw)
            (cond
              ((and saved (string-equal saved "cool")) :cool)
              ((and saved (string-equal saved "balanced")) :balanced)
              ((and saved (string-equal saved "turbo")) :turbo)
              ((equal (hw-snapshot-she-mode hw) "COOL") :cool)
              ((equal (hw-snapshot-she-mode hw) "NORM") :balanced)
              ((equal (hw-snapshot-she-mode hw) "PERF") :turbo)
              ((and maxf (<= maxf 900000)) :cool)
              ((and maxf (<= maxf 1200000)) :balanced)
              (maxf :turbo)
              (t nil))))
    ;; Pointer sensitivity & tap-to-click config (~/.config/cadrlet/pointer.conf)
    (multiple-value-bind (spd tap) (read-pointer-config)
      (setf (hw-snapshot-pointer-speed hw) spd
            (hw-snapshot-pointer-tap hw) tap))
    (multiple-value-bind (iface dbm) (wireless-signal)
      (when iface
        (setf (hw-snapshot-wifi-iface hw) iface
              (hw-snapshot-wifi-up hw) t
              (hw-snapshot-wifi-dbm hw) dbm)))
    hw))

(defun split-whitespace (s)
  (let ((out nil) (start nil))
    (dotimes (i (length s))
      (let ((ws (member (char s i) '(#\Space #\Tab))))
        (cond
          ((and (not ws) (null start)) (setf start i))
          ((and ws start) (push (subseq s start i) out) (setf start nil)))))
    (when start (push (subseq s start) out))
    (nreverse out)))

(defun read-lilac-snapshot ()
  "Read LILAC OS generation, session profile, and service summary via lilac-ctl --sexp."
  (let ((ls (make-lilac-snapshot
             :desktop-gen (sb-ext:posix-getenv "LILAC_DESKTOP_GENERATION")
             :session-profile (sb-ext:posix-getenv "LILAC_SESSION_PROFILE"))))
    (unless (lilac-os-present-p)
      (return-from read-lilac-snapshot ls))
    (setf (lilac-snapshot-available-p ls) t)
    (let ((world (lilac-ctl-sexp "world" "status")))
      (when (and (consp world) (keywordp (first world)))
        (let ((active (or (getf world :active) (getf world :running)))
              (good (getf world :known-good))
              (trial (getf world :trial)))
          (when active (setf (lilac-snapshot-desktop-gen ls) (princ-to-string active)))
          (when good (setf (lilac-snapshot-known-good-gen ls) (princ-to-string good)))
          (when trial (setf (lilac-snapshot-trial-gen ls) (princ-to-string trial))))))
    (let ((svcs (lilac-ctl-sexp "list")))
      (when (listp svcs)
        (let ((running 0) (failed 0) (summary nil))
          (dolist (s svcs)
            (when (and (consp s) (keywordp (first s)))
              (let ((name (getf s :name))
                    (state (getf s :state)))
                (when name
                  (cond
                    ((eq state :running) (incf running))
                    ((member state '(:failed :crashed :faulted)) (incf failed)))
                  (push (cons (string-downcase (princ-to-string name))
                              (string-downcase (princ-to-string (or state :unknown))))
                        summary)))))
          (setf (lilac-snapshot-running-count ls) running
                (lilac-snapshot-failed-count ls) failed
                (lilac-snapshot-services ls) (nreverse summary)))))
    ls))

(defun set-hardware-brightness (pct)
  "Write percentage PCT (10..100) to sysfs backlight, falling back to lilac-ctl power backlight."
  (let* ((clamped (max 10 (min 100 pct)))
         (bdir (find-backlight-dir)))
    (or (when bdir
          (let* ((mx (or (read-file-int (concatenate 'string bdir "/max_brightness")) 15))
                 (val (max 1 (round (* mx (/ (float clamped) 100.0)))))
                 (path (concatenate 'string bdir "/brightness")))
            (handler-case
                (progn
                  (with-open-file (out path :direction :output :if-exists :overwrite)
                    (format out "~D~%" val))
                  clamped)
              (error () nil))))
        (when (lilac-os-present-p)
          (multiple-value-bind (out code)
              (run-lilac-ctl (list "power" "backlight" (format nil "~D" clamped)))
            (declare (ignore out))
            (when (eql code 0) clamped))))))

(defun set-hardware-volume (pct)
  "Set PipeWire default sink volume (0..150) via lilac-ctl audio volume."
  (let ((clamped (max 0 (min 150 (round pct)))))
    (when (lilac-os-present-p)
      (multiple-value-bind (out code)
          (run-lilac-ctl (list "audio" "volume" "default" (format nil "~D" clamped)))
        (declare (ignore out))
        (when (eql code 0) clamped)))))

(defun toggle-hardware-mute ()
  "Toggle PipeWire default sink mute via lilac-ctl audio mute."
  (when (lilac-os-present-p)
    (multiple-value-bind (out code)
        (run-lilac-ctl '("audio" "mute" "default" "toggle"))
      (declare (ignore out))
      (eql code 0))))

(defun default-pointer-config-path ()
  (or (sb-ext:posix-getenv "CADRLET_POINTER_CONF")
      (let ((home (or (sb-ext:posix-getenv "HOME") "/tmp")))
        (concatenate 'string (string-right-trim "/" home) "/.config/cadrlet/pointer.conf"))))

(defun parse-float-simple (s &optional (default 1.0))
  "Parse a simple decimal float like \"1.40\" safely without invoking the Lisp reader."
  (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) (or s "")))
         (dot (position #\. trimmed)))
    (handler-case
        (if dot
            (let* ((int-part (if (zerop dot) 0 (parse-integer trimmed :end dot)))
                   (frac-str (subseq trimmed (1+ dot)))
                   (flen (length frac-str))
                   (frac-part (if (zerop flen) 0 (parse-integer frac-str))))
              (float (+ int-part (/ frac-part (expt 10.0 flen)))))
            (float (parse-integer trimmed)))
      (error () default))))

(defun read-pointer-config (&optional (path (default-pointer-config-path)))
  "Return (values speed tap-enabled) from pointer.conf."
  (let ((speed 1.0)
        (tap t))
    (ignore-errors
      (with-open-file (in path :direction :input :if-does-not-exist nil)
        (when in
          (loop for ln = (read-line in nil nil) while ln do
            (let ((s (string-trim '(#\Space #\Tab #\Return #\Newline) ln)))
              (cond
                ((and (>= (length s) 6) (string= s "speed=" :end1 6))
                 (let ((v (parse-float-simple (subseq s 6) 1.0)))
                   (setf speed (max 0.30 (min 8.00 v)))))
                ((and (>= (length s) 4) (string= s "tap=" :end1 4))
                 (setf tap (not (string= (subseq s 4) "0"))))))))))
    (values speed tap)))

(defun write-pointer-config (speed tap &optional (path (default-pointer-config-path)))
  "Atomically write pointer sensitivity & tap-to-click config for libcadrlet_input.so."
  (let* ((clamped (/ (round (* (max 0.30 (min 8.00 (float speed))) 100.0)) 100.0))
         (tap-i (if tap 1 0))
         (tmp (concatenate 'string path ".tmp")))
    (handler-case
        (progn
          (ensure-directories-exist path)
          (with-open-file (out tmp :direction :output :if-exists :supersede)
            (format out "speed=~,2F~%tap=~D~%" clamped tap-i))
          (rename-file tmp path)
          (values clamped (not (null tap))))
      (error () (values nil nil)))))

(defun set-hardware-power-profile (mode)
  "Apply power profile (:COOL, :BALANCED, or :TURBO) via cadrlet-power-tune (Eee PC) or lilac-ctl (LILAC OS)."
  (let* ((key (cond ((keywordp mode) mode)
                    ((stringp mode)
                     (cond ((string-equal mode "cool") :cool)
                           ((string-equal mode "balanced") :balanced)
                           ((string-equal mode "turbo") :turbo)))
                    (t nil)))
         (arg (case key
                (:cool "cool")
                (:balanced "balanced")
                (:turbo "turbo")))
         (lilac-arg (case key
                      (:cool "power-saver")
                      (:balanced "balanced")
                      (:turbo "performance"))))
    (cond
      ((and arg (probe-file "/usr/local/sbin/cadrlet-power-tune"))
       (handler-case
           (let ((proc (sb-ext:run-program "doas"
                                           (list "/usr/local/sbin/cadrlet-power-tune" arg)
                                           :search t :output nil :error nil :wait t)))
             (when (zerop (sb-ext:process-exit-code proc))
               key))
         (error () nil)))
      ((and lilac-arg (lilac-os-present-p))
       (multiple-value-bind (out code)
           (run-lilac-ctl (list "power" "profile" lilac-arg))
         (declare (ignore out))
         (when (eql code 0) key)))
      (t nil))))

(defun find-serial-device ()
  (dolist (p '("/dev/ttyUSB0" "/dev/ttyUSB1" "/dev/ttyACM0"))
    (when (probe-file p) (return p))))
