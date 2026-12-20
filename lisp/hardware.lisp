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
  (pointer-tap t))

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
                   "/sys/class/backlight/backlight"
                   "/sys/class/backlight/acpi_video0"))
        (when (probe-file (concatenate 'string p "/max_brightness"))
          (return p)))
      (let ((found (first (ignore-errors (directory "/sys/class/backlight/*/max_brightness")))))
        (when found
          (string-right-trim
           "/" (namestring (make-pathname :name nil :type nil :defaults found)))))))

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
  (let ((hw (make-hw-snapshot)))
    ;; Battery (BAT0)
    (let ((cap (read-file-int "/sys/class/power_supply/BAT0/capacity"))
          (st  (read-file-line "/sys/class/power_supply/BAT0/status"))
          (ac  (read-file-int "/sys/class/power_supply/AC0/online"))
          (cur (read-file-int "/sys/class/power_supply/BAT0/current_now"))
          (vol (read-file-int "/sys/class/power_supply/BAT0/voltage_now"))
          (cnow (read-file-int "/sys/class/power_supply/BAT0/charge_now")))
      (setf (hw-snapshot-bat-pct hw) cap
            (hw-snapshot-bat-status hw) (or st "AC")
            (hw-snapshot-ac-online hw) (and ac (= ac 1)))
      (when (and cur vol (> cur 0) (> vol 0))
        (let ((watts (/ (* (float cur) (float vol)) 1.0e12)))
          (setf (hw-snapshot-bat-watts hw) watts)
          (when (and cnow (> cnow 0) (string-equal (or st "") "Discharging"))
            (setf (hw-snapshot-bat-hours hw) (/ (float cnow) (float cur)))))))
    ;; Backlight
    (let ((bdir (find-backlight-dir)))
      (when bdir
        (let ((cur (or (read-file-int (concatenate 'string bdir "/brightness")) 0))
              (mx  (or (read-file-int (concatenate 'string bdir "/max_brightness")) 1)))
          (setf (hw-snapshot-backlight-path hw) bdir
                (hw-snapshot-backlight-cur hw) cur
                (hw-snapshot-backlight-max hw) mx
                (hw-snapshot-backlight-pct hw) (round (* 100.0 (/ (float cur) (max 1.0 (float mx)))))))))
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

(defun set-hardware-brightness (pct)
  "Write percentage PCT (10..100) to Eee PC / Intel backlight if writable."
  (let* ((clamped (max 10 (min 100 pct)))
         (bdir (find-backlight-dir)))
    (if bdir
        (let* ((mx (or (read-file-int (concatenate 'string bdir "/max_brightness")) 15))
               (val (max 1 (round (* mx (/ (float clamped) 100.0)))))
               (path (concatenate 'string bdir "/brightness")))
          (handler-case
              (progn
                (with-open-file (out path :direction :output :if-exists :overwrite)
                  (format out "~D~%" val))
                clamped)
            (error () nil)))
        nil)))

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
  "Apply Eee PC power profile (:COOL, :BALANCED, or :TURBO) via /usr/local/sbin/cadrlet-power-tune."
  (let* ((key (cond ((keywordp mode) mode)
                    ((stringp mode)
                     (cond ((string-equal mode "cool") :cool)
                           ((string-equal mode "balanced") :balanced)
                           ((string-equal mode "turbo") :turbo)))
                    (t nil)))
         (arg (case key
                (:cool "cool")
                (:balanced "balanced")
                (:turbo "turbo"))))
    (when (and arg (probe-file "/usr/local/sbin/cadrlet-power-tune"))
      (handler-case
          (let ((proc (sb-ext:run-program "doas"
                                          (list "/usr/local/sbin/cadrlet-power-tune" arg)
                                          :search t :output nil :error nil :wait t)))
            (when (zerop (sb-ext:process-exit-code proc))
              key))
        (error () nil)))))

(defun find-serial-device ()
  (dolist (p '("/dev/ttyUSB0" "/dev/ttyUSB1" "/dev/ttyACM0"))
    (when (probe-file p) (return p))))
