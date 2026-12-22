(in-package #:cadrlet)

;;; Wi-Fi providers run exclusively on the :wifi view worker. A provider
;;; returns a fresh snapshot. Only the main loop installs it in the panel.
(defstruct wifi-network ssid security connected profile temporary-id dbm (strength 0))
(defgeneric wifi-adapters (backend))
(defgeneric wifi-networks (backend iface rescan)
  (:documentation "Return networks and the adapter's IP address."))
(defgeneric wifi-change (backend iface operation network secret)
  (:documentation "Connect, disconnect or forget. SECRET is borrowed UTF-8 octets."))

(define-condition wifi-error (error)
  ((reason :initarg :reason :reader wifi-reason)))

(defun wifi-fail (reason)
  (error 'wifi-error :reason reason))

(defun wifi-priority (net)
  (cond ((wifi-network-connected net) 2) ((wifi-network-profile net) 1) (t 0)))

(defun wifi-ranked (networks)
  ;; Keep the winning BSS intact. In particular, never copy a saved PSK
  ;; profile to an open network advertising the same name.
  (let ((seen (make-hash-table :test 'equal)))
    (loop for net in (stable-sort (copy-list networks) #'>
                                 :key (lambda (n) (+ (* 101 (wifi-priority n))
                                                     (wifi-network-strength n))))
          for ssid = (wifi-network-ssid net)
          when (and (plusp (length ssid)) (every #'graphic-char-p ssid)
                    (not (gethash ssid seen)))
            collect net and do (setf (gethash ssid seen) t))))

(defun wifi-bars (strength)
  (cond ((>= strength 80) "▂▄▆█") ((>= strength 60) "▂▄▆·")
        ((>= strength 35) "▂▄··") ((plusp strength) "▂···") (t "····")))

(defun wifi-rssi-percent (dbm)
  (max 1 (min 100 (* 2 (+ dbm 100)))))

;;; Run one bounded command without a shell. Never pass a secret as :INPUT
;;; stream data (SBCL can spool that to a temporary file). :STREAM creates
;;; a pipe. Never turn credential exchange output into Lisp strings.
(defun iw-submit (proc fd secret)
  ;; iwctl's readline callback updates its masked buffer only AFTER a read
  ;; batch. Sending the newline in that batch can submit an empty password.
  ;; Synchronize with the prompt and redisplay, not an assumed startup delay.
  ;; The redisplay can echo raw input. Consume it only in a wiped byte buffer.
  (let ((out (sb-sys:fd-stream-fd (sb-ext:process-output proc)))
        (buf (make-array 1 :element-type '(unsigned-byte 8)))
        (prompt "Passphrase: ") (matched 0) (escape nil) (sent nil))
    (unwind-protect
         (loop for count = (fd-read-into out buf)
               for b = (aref buf 0)
               while (plusp count) do
           (cond ((= b 27) (setf escape :esc))
                 ((eq escape :esc) (setf escape :csi))
                 (escape (when (<= 64 b 126) (setf escape nil)))
                 (sent
                  (fd-write-string fd (string #\Newline))
                  (return))
                 ((= b 10) (setf matched 0))
                 ((and matched (= b (char-code (char prompt matched))))
                  (when (= (incf matched) (length prompt))
                    (unless (= (length secret) (fd-write-octets fd secret))
                      (wifi-fail :connect))
                    (setf sent t)))
                 (t (setf matched nil))))
      (fill buf 0))))

(defun run-wifi-command (program args seconds secret)
  (let ((proc (sb-ext:run-program
               "timeout" (list* "-s" "KILL" (princ-to-string seconds) program args)
               :search t :wait nil :environment '("LC_ALL=C.UTF-8" "PATH=/usr/bin:/bin:/usr/sbin:/sbin")
               :input (and secret :stream)
               :output (unless (and secret (equal program "nmcli")) :stream)
               :error nil :external-format :utf-8)))
    (unwind-protect
         (progn
           (when secret
             (let* ((in (sb-ext:process-input proc))
                    (fd (sb-sys:fd-stream-fd in)))
               (if (equal program "iwctl")
                   (iw-submit proc fd secret)
                   (progn
                     (fd-write-string fd "802-11-wireless-security.psk:")
                     (unless (= (length secret) (fd-write-octets fd secret))
                       (wifi-fail :connect))
                     (fd-write-string fd (string #\Newline))
                     (close in)))))
           (let ((text (unless secret
                         (with-output-to-string (out)
                           (loop with in = (sb-ext:process-output proc)
                                 for line = (read-line in nil) while line
                                 do (write-line line out))))))
             (sb-ext:process-wait proc)
             (when (and (eq :exited (sb-ext:process-status proc))
                        (eql 0 (sb-ext:process-exit-code proc)))
               (or text ""))))
      (when (sb-ext:process-alive-p proc)
        (ignore-errors (sb-ext:process-kill proc 9)))
      (sb-ext:process-close proc))))

(defvar *wifi-command* #'run-wifi-command)

(defun wifi-command (program args &key (seconds 5) secret)
  (funcall *wifi-command* program args seconds secret))

(defun wifi-lines (text)
  (remove "" (split-lines-lf text) :test #'equal))

(defun wifi-trim (s)
  (string-trim '(#\Space #\Tab #\Return) s))

;;; iwd. Request numeric hundredths of dBm. In the default stars view iwctl
;;; dims unused stars with ANSI grey, so count lit stars before stripping CSI.
(defun iw-clean-line (line)
  (with-output-to-string (out)
    (loop with dim = nil
          for i from 0 below (length line)
          for ch = (char line i) do
      (cond ((and (char= ch #\Escape) (< (1+ i) (length line))
                  (char= #\[ (char line (1+ i))))
             (let ((start (+ i 2)))
               (setf i start)
               (loop while (and (< i (length line)) (not (char<= #\@ (char line i) #\~)))
                     do (incf i))
               (when (and (< i (length line)) (char= #\m (char line i)))
                 (setf dim (member (subseq line start i) '("1;30" "1;90" "90" "2") :test #'equal)))))
            ((and dim (char= ch #\*)) nil)
            (t (write-char ch out))))))

(defun iw-lines (text)
  (mapcar (lambda (line) (wifi-trim (iw-clean-line line))) (wifi-lines text)))

(defun iw-security (s)
  (cond ((equalp s "open") "Open") ((equalp s "psk") "WPA-PSK")
        ((equalp s "8021x") "802.1X") ((equalp s "wep") "WEP")
        ((member s '("wpa2" "wpa3" "sae") :test #'equalp) (string-upcase s))))

(defun iw-known (text)
  ;; Match the type column, not a word in the SSID or the date.
  (loop for line in (iw-lines text)
        for fields = (split-whitespace line)
        for type = (find-if #'iw-security (rest fields) :from-end t)
        when type
          collect (cons (wifi-trim (subseq line 0 (search type line :from-end t)))
                        (iw-security type))))

(defun parse-iw-networks (text &optional known)
  (loop for line in (iw-lines text)
        for fields = (reverse (split-whitespace line))
        for signal = (first fields)
        for type = (if (equalp (second fields) "(unsupported)") (third fields) (second fields))
        for security = (iw-security type)
        for value = (and signal (ignore-errors (parse-integer signal)))
        for dbm = (and value (minusp value) (if (< value -150) (round value 100) value))
        for stars = (and signal (every (lambda (c) (char= c #\*)) signal) (length signal))
        when (and security (or dbm stars))
          collect
          (let* ((active (eql (char line 0) #\>))
                 (ssid (wifi-trim (subseq line (if active 1 0) (search type line :from-end t)))))
            (make-wifi-network :ssid ssid :security security :connected active
                               :profile (equal (cdr (assoc ssid known :test #'equal)) security)
                               :dbm dbm :strength (if dbm (wifi-rssi-percent dbm) (* 25 stars))))))

(defun iw-stations (text)
  (loop for line in (iw-lines text)
        for fields = (split-whitespace line)
        when (member (second fields) '("connected" "disconnected" "connecting" "disconnecting"
                                       "roaming" "autoconnect_quick" "autoconnect_full")
                     :test #'equalp)
          collect fields))

(defun iw-property (lines name)
  (loop for line in lines
        when (and (eql 0 (search name line :test #'char-equal))
                  (> (length line) (length name)))
          return (wifi-trim (subseq line (length name)))))

(defun iw-query (&rest args)
  (wifi-command "iwctl" (cons "--" args)))

(defmethod wifi-adapters ((backend (eql :iwd)))
  (mapcar #'first (iw-stations (or (wifi-command "iwctl" '("station" "list") :seconds 2)
                                  (wifi-fail :unavailable)))))

(defmethod wifi-networks ((backend (eql :iwd)) iface rescan)
  (when rescan
    ;; Scan only acknowledges the request. Wait for the station to settle.
    (let ((started (iw-query "station" iface "scan")))
      (loop repeat 30
            for rows = (progn (sleep 0.2)
                              (iw-stations (or (iw-query "station" "list") (wifi-fail :scan))))
            for scanning = (equalp "scanning" (third (assoc iface rows :test #'equal)))
            unless (or started scanning) do (wifi-fail :scan)
            unless scanning return nil
            do (setf started t)
            finally (wifi-fail :scan))))
  (let* ((known (iw-known (iw-query "known-networks" "list")))
         (info (iw-lines (iw-query "station" iface "show")))
         (text (or (iw-query "station" iface "get-networks" "rssi-dbms")
                   (iw-query "station" iface "get-networks")
                   (wifi-fail :scan)))
         (nets (parse-iw-networks text known))
         (ssid (iw-property info "Connected network")))
    (when ssid
      (let ((active (or (find-if #'wifi-network-connected nets)
                        (find ssid nets :key #'wifi-network-ssid :test #'equal))))
        (unless active
          (let ((saved (cdr (assoc ssid known :test #'equal))))
            (setf active (make-wifi-network :ssid ssid :security (or saved "?") :profile saved))
            (push active nets)))
        (setf (wifi-network-connected active) t)))
    (values nets (or (iw-property info "IPv4 address") (iw-property info "IPv6 address")))))

(defmethod wifi-change ((backend (eql :iwd)) iface operation network secret)
  (let ((ssid (and network (wifi-network-ssid network))))
    (or (ecase operation
          (:connect
           (wifi-command "iwctl"
                         (append (unless secret '("--dont-ask"))
                                 (list "--" "station" iface "connect" ssid
                                       (cond ((equal "Open" (wifi-network-security network)) "open")
                                             ((equal "802.1X" (wifi-network-security network)) "8021x")
                                             (t "psk"))))
                         :seconds 45 :secret secret))
          (:disconnect (iw-query "station" iface "disconnect"))
          (:forget (iw-query "known-networks" ssid "forget")))
        (wifi-fail operation))))

;;; NetworkManager. Parse terse escaping before splitting columns. A profile
;;; name need not be the SSID. Resolve the actual SSID and act by UUID.
(defun nm-fields (line)
  (let ((field (make-string-output-stream)) (fields nil) (escape nil))
    (loop for ch across line do
      (cond (escape (write-char ch field) (setf escape nil))
            ((char= ch #\\) (setf escape t))
            ((char= ch #\:) (push (get-output-stream-string field) fields))
            (t (write-char ch field))))
    (nreverse (cons (get-output-stream-string field) fields))))

(defun nm-query (&rest args)
  (wifi-command "nmcli" (list* "-t" "-c" "no" args) :seconds 15))

(defun nm-security (s)
  (cond ((member s '("" "--") :test #'equal) "Open")
        ((search "802.1X" s) "802.1X")
        ((search "OWE" s) "OWE")
        ((search "WPA3" s) (if (search "WPA2" s) "WPA2/3" "WPA3"))
        ((search "WPA2" s) "WPA2")
        ((search "WPA1" s) "WPA1")
        (t s)))

(defstruct nm-profile ssid uuid key-mgmt ask)

(defun nm-profile-matches (profile ssid security)
  (and (equal ssid (nm-profile-ssid profile))
       (let ((key (nm-profile-key-mgmt profile)))
         (cond ((equal security "Open") (null key))
               ((equal security "OWE") (equal key "owe"))
               ((equal security "802.1X") (and key (or (search "eap" key) (equal key "ieee8021x"))))
               ((equal security "WEP") (equal key "none"))
               (t (member key '("sae" "wpa-psk") :test #'equal))))))

(defun parse-nm-networks (text known)
  (loop for line in (wifi-lines text)
        for (used ssid percent security) = (nm-fields line)
        for strength = (and percent (ignore-errors (parse-integer percent)))
        when (and security strength (<= 0 strength 100))
          collect
          (let* ((badge (nm-security security))
                 (profile (find-if (lambda (p) (nm-profile-matches p ssid badge)) known))
                 (id (and profile (nm-profile-uuid profile)))
                 (ask (and profile (nm-profile-ask profile))))
            (make-wifi-network :ssid ssid :security badge :connected (equal used "*")
                               :strength strength :profile (unless ask id)
                               :temporary-id (when ask id)))))

(defmethod wifi-adapters ((backend (eql :nm)))
  (loop for line in (wifi-lines (or (nm-query "-f" "DEVICE,TYPE,STATE" "device" "status")
                                    (wifi-fail :unavailable)))
        for (iface type state) = (nm-fields line)
        when (and (equal type "wifi") (not (equal state "unmanaged"))) collect iface))

(defun nm-profiles ()
  ;; Batch the detail query instead of starting a process per saved network.
  ;; In multiline mode only the first colon separates the key and value.
  (let ((ids (loop for line in (wifi-lines (nm-query "-f" "TYPE,UUID" "connection" "show"))
                   for (type uuid) = (nm-fields line)
                   when (and uuid (member type '("802-11-wireless" "wifi") :test #'equal))
                     append (list "uuid" uuid)))
        (profiles nil))
    (when ids
      (dolist (line (wifi-lines
                     (apply #'nm-query "-e" "no" "-f"
                            "connection.uuid,802-11-wireless.ssid,802-11-wireless-security.key-mgmt,802-11-wireless-security.psk-flags"
                            "connection" "show" ids)))
        (let* ((colon (position #\: line))
               (key (subseq line 0 colon))
               (value (and colon (subseq line (1+ colon)))))
          (cond ((equal key "connection.uuid") (push (make-nm-profile :uuid value) profiles))
                ((null profiles) nil)
                ((equal key "802-11-wireless.ssid") (setf (nm-profile-ssid (car profiles)) value))
                ((equal key "802-11-wireless-security.key-mgmt")
                 (setf (nm-profile-key-mgmt (car profiles)) value))
                ((equal key "802-11-wireless-security.psk-flags")
                 (setf (nm-profile-ask (car profiles))
                       (logbitp 1 (or (parse-integer value :junk-allowed t) 0))))))))
    (nreverse profiles)))

(defmethod wifi-networks ((backend (eql :nm)) iface rescan)
  (let ((text (or (nm-query "-f" "IN-USE,SSID,SIGNAL,SECURITY" "device" "wifi" "list"
                            "ifname" iface "--rescan" (if rescan "yes" "no"))
                  (wifi-fail :scan))))
    (values (parse-nm-networks text (nm-profiles))
            (first (wifi-lines (nm-query "-e" "no" "-g" "IP4.ADDRESS,IP6.ADDRESS"
                                         "device" "show" iface))))))

(defun nm-connect-private (iface network secret)
  ;; Create an in-memory profile. NM_SECRET_FLAG_NOT_SAVED keeps the
  ;; supplied PSK out of NetworkManager's persistent profile store too.
  (let* ((existing (wifi-network-temporary-id network))
         (uuid (or existing (read-file-line "/proc/sys/kernel/random/uuid") (wifi-fail :connect)))
         (ssid (wifi-network-ssid network)))
    (unless (or existing
                (nm-query "connection" "add" "save" "no" "type" "wifi" "ifname" iface
                          "con-name" ssid "ssid" ssid "connection.uuid" uuid
                          "connection.autoconnect" "no" "wifi-sec.psk-flags" "2"
                          "wifi-sec.key-mgmt" (if (equal (wifi-network-security network) "WPA3")
                                                  "sae" "wpa-psk")))
      (wifi-fail :connect))
    (let (ok)
      (unwind-protect
           (setf ok (wifi-command "nmcli" (list "-w" "40" "connection" "up" "uuid" uuid
                                               "ifname" iface "passwd-file" "/dev/stdin")
                                  :seconds 45 :secret secret))
        (unless (or ok existing) (nm-query "connection" "delete" "uuid" uuid))))))

(defmethod wifi-change ((backend (eql :nm)) iface operation network secret)
  (let ((profile (and network (wifi-network-profile network))))
    (or (ecase operation
          (:connect
           (cond (secret (nm-connect-private iface network secret))
                 (profile (wifi-command "nmcli" (list "-w" "40" "connection" "up" "uuid" profile
                                                      "ifname" iface) :seconds 45))
                 (t (wifi-command "nmcli" (list "-w" "40" "device" "wifi" "connect"
                                                (wifi-network-ssid network) "ifname" iface)
                                  :seconds 45))))
          (:disconnect (nm-query "device" "disconnect" iface))
          (:forget (and profile (nm-query "connection" "delete" "uuid" profile))))
        (wifi-fail operation))))

;;; Offline demo and tests. Each instance owns its state, including the
;;; list of saved networks. A mock never falls through to a real provider.
(defstruct mock-wifi
  (adapters '("wlan0" "wlan1"))
  (links (list (cons "wlan0" "Observatory")))
  (saved (list "Observatory" "Workshop"))
  (stations '(("Cafe" "Open" -54) ("Workshop" "WPA2" -74)
              ("Observatory" "WPA3" -65) ("Guest" "WPA2" -46))))

(defmethod wifi-adapters ((backend mock-wifi))
  (mock-wifi-adapters backend))

(defmethod wifi-networks ((backend mock-wifi) iface rescan)
  (declare (ignore rescan))
  (let ((active (cdr (assoc iface (mock-wifi-links backend) :test #'equal))))
    (values (loop for (ssid security dbm) in (mock-wifi-stations backend)
                  collect (make-wifi-network
                           :ssid ssid :security security :dbm dbm :strength (wifi-rssi-percent dbm)
                           :connected (equal active ssid)
                           :profile (find ssid (mock-wifi-saved backend) :test #'equal)))
            (when active "192.0.2.7"))))

(defmethod wifi-change ((backend mock-wifi) iface operation network secret)
  (let ((name (and network (wifi-network-ssid network))))
    (ecase operation
      (:connect
       (unless (or (wifi-network-profile network) (equal (wifi-network-security network) "Open")
                   (equalp secret (sb-ext:string-to-octets "starlight")))
         (wifi-fail :password))
       (pushnew name (mock-wifi-saved backend) :test #'equal)
       (setf (mock-wifi-links backend)
             (acons iface name (remove iface (mock-wifi-links backend) :key #'car :test #'equal))))
      (:disconnect
       (setf (mock-wifi-links backend)
             (remove iface (mock-wifi-links backend) :key #'car :test #'equal)))
      (:forget
       (setf (mock-wifi-saved backend) (remove name (mock-wifi-saved backend) :test #'equal)
             (mock-wifi-links backend)
             (remove name (mock-wifi-links backend) :key #'cdr :test #'equal))))))

;;; Keep backend selection and all I/O (including probes) off the UI thread.
(defun wifi-discover (provider)
  (let (available)
    (dolist (backend (if provider (list provider) '(:iwd :nm)))
      (handler-case
          (let ((adapters (wifi-adapters backend)))
            (setf available t)
            (when adapters (return-from wifi-discover (values backend adapters))))
        (wifi-error (c)
          (unless (eq :unavailable (wifi-reason c)) (error c)))))
    (wifi-fail (if available :no-adapter :unavailable))))

(defstruct wifi-snapshot provider adapters iface networks ip)
(defstruct (wifi-panel (:print-object (lambda (panel out)
                                        (print-unreadable-object (panel out :type t)))))
  snapshot (index 0) (mode :list) (status "") error
  (input (make-string 63 :initial-element #\Nul)) (used 0))

(defun wifi-rows (panel)
  (let ((snapshot (wifi-panel-snapshot panel)))
    (and snapshot (wifi-snapshot-networks snapshot))))

(defun wifi-selected (panel)
  (nth (wifi-panel-index panel) (wifi-rows panel)))

(defun wifi-feedback (panel state)
  (multiple-value-bind (text err)
      (case state
        (:scan (values "Scan failed. Check the radio and permissions, then retry." t))
        (:no-adapter (values "No wireless adapter found." t))
        (:unavailable (values "iwd and NetworkManager unavailable. Check service and access." t))
        (:connect (values "Connection failed. Check passphrase, signal and access." t))
        (:password (values "Wrong passphrase. Press Enter to retry." t))
        (:length (values "Enter 8–63 bytes. Ctrl+U clears the field." t))
        (:disconnect (values "Disconnect failed. Check adapter and access." t))
        (:forget (values "Could not forget profile. Check permissions." t))
        (:not-saved (values "No saved profile for this network." t))
        (:no-link (values "This adapter is already disconnected." t))
        (:unsupported (values "This security type needs a preconfigured profile." t))
        (:scanning "Scanning for networks…")
        (:connecting "Connecting…")
        (:disconnecting "Disconnecting…")
        (:forgetting "Removing saved profile…")
        (:connected "Connected.")
        (:disconnected "Disconnected.")
        (:forgotten "Saved profile removed.")
        (:ready "Select a network to connect.")
        (:empty "No visible networks. Press r to rescan.")
        (t (values "Wi-Fi operation failed. Press r to retry." t)))
    (setf (wifi-panel-status panel) text (wifi-panel-error panel) err)))

(defun wifi-refresh (provider iface scan)
  (multiple-value-bind (backend adapters) (wifi-discover provider)
    (unless (member iface adapters :test #'equal) (setf iface (first adapters)))
    (multiple-value-bind (nets ip) (wifi-networks backend iface scan)
      (let ((active (find-if #'wifi-network-connected nets)))
        (when (and active (member backend '(:iwd :nm)))
          (let ((dbm (nth-value 1 (wireless-signal iface))))
            (when dbm
              (setf (wifi-network-dbm active) dbm
                    (wifi-network-strength active) (wifi-rssi-percent dbm))))))
      (make-wifi-snapshot :provider backend :adapters adapters :iface iface
                          :networks (wifi-ranked nets) :ip ip))))

(defun wifi-work (provider iface operation network secret)
  (handler-case
      (progn
        (unless (eq operation :scan)
          (unwind-protect (wifi-change provider iface operation network secret)
            (when secret (fill secret 0))))
        (let ((snapshot (wifi-refresh provider iface (eq operation :scan))))
          (values snapshot
                  (case operation
                    (:connect :connected) (:disconnect :disconnected) (:forget :forgotten)
                    (t (if (wifi-snapshot-networks snapshot) :ready :empty))))))
    (wifi-error (c) (values nil (wifi-reason c)))))

(defun wifi-request (app operation &key adapter secret)
  (let* ((panel (app-wifi app))
         (runner *wifi-command*)
         (old (wifi-panel-snapshot panel))
         (network (wifi-selected panel))
         (iface (or adapter (and old (wifi-snapshot-iface old))))
         (provider (if (eq operation :scan) (app-wifi-backend app) (wifi-snapshot-provider old))))
    (when (%worker-busy-p app :wifi)
      (when secret (fill secret 0))
      (return-from wifi-request))
    (wifi-feedback panel (ecase operation
                           (:scan :scanning) (:connect :connecting)
                           (:disconnect :disconnecting) (:forget :forgetting)))
    (handler-case
        (%start-view-worker
         app :wifi
         (lambda ()
           (let ((*wifi-command* runner))
             (wifi-work provider iface operation network secret)))
         (lambda (results)
           (cond
             ((eq panel (app-wifi app))
              (let ((snapshot (first results)))
                (when (or snapshot (eq operation :scan))
                  (setf (wifi-panel-snapshot panel) snapshot
                        (wifi-panel-index panel)
                        (or (and network (not adapter)
                                 (position (wifi-network-ssid network) (wifi-rows panel)
                                           :test #'equal :key #'wifi-network-ssid))
                            0)))
                (wifi-feedback panel (second results))
                (setf (app-ui-hitboxes app) nil (app-dirty app) t)))
             ;; Reopened during previous operation. Read current state afresh.
             ((app-wifi app) (wifi-request app :scan)))))
      (error ()
        (when secret (fill secret 0))
        (wifi-feedback panel :failed)))))

(defun wifi-clear-input (panel)
  (fill (wifi-panel-input panel) #\Nul)
  (setf (wifi-panel-used panel) 0))

(defun close-wifi (app)
  (when (app-wifi app)
    (wifi-clear-input (app-wifi app))
    (setf (app-wifi app) nil (app-ui-hitboxes app) nil (app-dirty app) t)))

(defun open-wifi (app)
  (setf (app-wifi app) (make-wifi-panel) (app-ui-hitboxes app) nil (app-dirty app) t)
  (if (%worker-busy-p app :wifi)
      (setf (wifi-panel-status (app-wifi app)) "Waiting for previous Wi-Fi operation…")
      (wifi-request app :scan)))

(defun wifi-password-key (app panel key)
  (let ((input (wifi-panel-input panel)))
    (cond
      ((eq key :enter)
       (let ((secret (sb-ext:string-to-octets input :end (wifi-panel-used panel)
                                                    :external-format :utf-8)))
         (if (<= 8 (length secret) 63)
             (progn
               (wifi-clear-input panel)
               (setf (wifi-panel-mode panel) :list)
               (wifi-request app :connect :secret secret))
             (progn (fill secret 0) (wifi-feedback panel :length)))))
      ((equal key '(:ctrl #\u)) (wifi-clear-input panel))
      ((eq key :backspace)
       (when (plusp (wifi-panel-used panel))
         (setf (char input (decf (wifi-panel-used panel))) #\Nul)))
      ((and (characterp key) (graphic-char-p key))
       (if (< (wifi-panel-used panel) (length input))
           (progn (setf (char input (wifi-panel-used panel)) key)
                  (incf (wifi-panel-used panel)))
           (wifi-feedback panel :length))))))

(defun wifi-mouse-key (app event)
  (destructuring-bind (tag button x y action) event
    (declare (ignore tag))
    (when (eq action :press)
      (case button
        (:wheel-up :up) (:wheel-down :down)
        (:left (let ((hit (find-hitbox app x y)))
                 (when (and (consp hit) (eq :wifi (first hit))) (second hit))))))))

(defun handle-wifi-key (app key)
  (let* ((panel (app-wifi app))
         (mode (wifi-panel-mode panel))
         (snapshot (wifi-panel-snapshot panel))
         (network (wifi-selected panel))
         (rows (wifi-rows panel)))
    (when (and (consp key) (eq (first key) :mouse))
      (setf key (wifi-mouse-key app key)))
    (when (null key) (return-from handle-wifi-key))
    (setf (app-dirty app) t)
    (cond
      ((or (eq key :esc) (equal key '(:ctrl #\c)))
       (if (eq mode :list) (close-wifi app)
           (progn (wifi-clear-input panel) (setf (wifi-panel-mode panel) :list)
                  (wifi-feedback panel :ready))))
      ((%worker-busy-p app :wifi) nil)
      ((eq mode :password)
       (if (and (consp key) (eq (first key) :paste))
           (let ((text (second key)))
             (unwind-protect
                  (if (and (every #'graphic-char-p text)
                           (<= (+ (length text) (wifi-panel-used panel)) 63))
                      (loop for ch across text do (wifi-password-key app panel ch))
                      (wifi-feedback panel :length))
               (fill text #\Nul)))
           (wifi-password-key app panel key)))
      ((eq mode :forget)
       (cond ((member key '(#\y #\Y))
              (setf (wifi-panel-mode panel) :list)
              (wifi-request app :forget))
             ((member key '(#\n #\N)) (setf (wifi-panel-mode panel) :list))))
      ((eql key #\r) (wifi-request app :scan))
      ((and snapshot (eq key :tab))
       (let ((names (wifi-snapshot-adapters snapshot)))
         (wifi-request app :scan :adapter
                       (or (second (member (wifi-snapshot-iface snapshot) names :test #'equal))
                           (first names)))))
      ((and rows (member key '(:up :down #\j #\k)))
       (setf (wifi-panel-index panel)
             (mod (+ (wifi-panel-index panel) (if (member key '(:up #\k)) -1 1)) (length rows))))
      ((and (integerp key) (nth key rows)) (setf (wifi-panel-index panel) key))
      ((and snapshot (eql key #\d))
       (if (find-if #'wifi-network-connected rows)
           (wifi-request app :disconnect)
           (wifi-feedback panel :no-link)))
      ((and network (member key '(#\x :delete)))
       (if (wifi-network-profile network)
           (setf (wifi-panel-mode panel) :forget)
           (wifi-feedback panel :not-saved)))
      ((and network (eq key :enter))
       (cond ((wifi-network-connected network) (wifi-feedback panel :connected))
             ((or (wifi-network-profile network)
                  (member (wifi-network-security network) '("Open" "OWE") :test #'equal))
              (wifi-request app :connect))
             ((member (wifi-network-security network) '("WPA-PSK" "WPA1" "WPA2" "WPA2/3" "WPA3" "SAE")
                      :test #'equal)
              (setf (wifi-panel-mode panel) :password (wifi-panel-error panel) nil))
             (t (wifi-feedback panel :unsupported)))))
    (unless (eq mode (wifi-panel-mode panel))
      (setf (app-ui-hitboxes app) nil))))

(defun render-wifi (app)
  (let* ((panel (app-wifi app))
         (snapshot (wifi-panel-snapshot panel))
         (nets (wifi-rows panel))
         (active (find-if #'wifi-network-connected nets))
         (selected (wifi-panel-index panel))
         (g (app-grid app))
         (th (app-theme app))
         (bg (theme-color th :bg2)) (fg (theme-color th :fg))
         (dim (theme-color th :dim)) (cyan (theme-color th :cyan))
         (green (theme-color th :green)) (amber (theme-color th :amber))
         (red (theme-color th :red)) (sel (theme-color th :sel))
         (w (min 80 (cell-grid-cols g)))
         (h (min 23 (cell-grid-rows g) (max 15 (+ 10 (length nets)))))
         (x (floor (- (cell-grid-cols g) w) 2)) (y (floor (- (cell-grid-rows g) h) 2))
         (width (- w 4)) (bottom (+ y h -4)) (left (+ x 2))
         (provider (and snapshot (wifi-snapshot-provider snapshot)))
         (busy (%worker-busy-p app :wifi)))
    (setf (cell-grid-cursor-visible g) nil (app-ui-hitboxes app) nil)
    (grid-fill-rect g y x h w bg fg)
    (grid-draw-box g y x h w amber bg :shadow-bg (theme-color th :bg))
    (when (or (< w 50) (< h 12))
      (grid-put g (1+ y) left "Wi-Fi needs 50×12 · Esc closes" amber bg 0 width)
      (return-from render-wifi))
    (labels ((line (row text color)
               (grid-put g row left text color bg +attr-bold+ width))
             (button (row offset text key)
               (let ((col (+ left offset)))
                 (grid-put g row col text cyan bg +attr-bold+ (- width offset))
                 (add-hitbox! app row col (min (+ col (length text)) (+ left width))
                              (list :wifi key)))))
      (line (1+ y) (format nil "WI-FI  /  ~A"
                           (case provider (:iwd "iwd") (:nm "NetworkManager")
                                 (nil "RADIO") (t "DEMO"))) amber)
      (when snapshot
        (let* ((ifaces (wifi-snapshot-adapters snapshot))
               (iface (wifi-snapshot-iface snapshot))
               (names (format nil "[Tab] ~{~A~^  ~}"
                              (loop for name in ifaces
                                    collect (if (equal name iface) (format nil "‹~A›" name) name))))
               (label (if (<= (length names) (- width 27)) names
                          (format nil "[Tab] ~A  ~D/~D" iface
                                  (1+ (position iface ifaces :test #'equal)) (length ifaces)))))
          (button (1+ y) (- width (length label)) label :tab)))
      (cond
        ((eq (wifi-panel-mode panel) :password)
         (line (+ y 2) (format nil "Join ~A" (wifi-network-ssid (wifi-selected panel))) cyan))
        (active (line (+ y 2)
                      (format nil "● ~A  ·  ~A  ·  ~A"
                              (wifi-network-ssid active) (or (wifi-snapshot-ip snapshot) "No IP")
                              (wifi-network-security active)) green))
        (snapshot (line (+ y 2) "○ Disconnected" dim)))
      (grid-hline g (+ y 3) left width (theme-color th :rule) bg)
      (let* ((page (- h 10)) (count (length nets))
             (offset (max 0 (min (- count page) (- selected (floor page 2)))))
             (sec (+ left width -28)) (sig (+ sec 11)))
        (grid-put g (+ y 4) (+ left 2)
                  (format nil "SSID  ~D/~D" (if nets (1+ selected) 0) count) dim bg)
        (grid-put g (+ y 4) sec "SECURITY   SIGNAL       LINK" dim bg)
        (loop for net in (nthcdr offset nets) for i from offset for row from (+ y 5)
              repeat page
              for current = (wifi-network-connected net)
              for picked = (= i selected)
              for color = (cond (current green) (picked amber) (t fg))
              for base = (if picked sel bg)
              for dbm = (wifi-network-dbm net) do
          (grid-fill g row left width base)
          (grid-put g row left (if picked "›" " ") amber base +attr-bold+)
          (grid-put g row (+ left 2) (wifi-network-ssid net) color base +attr-bold+ (- sec left 3))
          (grid-put g row sec (wifi-network-security net) color base 0 10)
          (grid-put g row sig (wifi-bars (wifi-network-strength net)) color base)
          (grid-put g row (+ sig 5)
                    (if dbm (format nil "~DdBm" dbm) (format nil "~D%" (wifi-network-strength net)))
                    color base 0 7)
          (grid-put g row (+ sig 13)
                    (cond (current (if (wifi-network-profile net) "ON ✓" "ON"))
                          ((wifi-network-profile net) "✓") (t "·")) color base +attr-bold+)
          (add-hitbox! app row left (+ left width) (list :wifi i))))
      (grid-hline g (1- bottom) left width (theme-color th :rule) bg)
      (case (wifi-panel-mode panel)
        (:password
         (line bottom (if (wifi-panel-error panel) (wifi-panel-status panel)
                          (case provider
                            (:iwd "iwd may save this passphrase on disk.")
                            (:nm "NetworkManager will not save the passphrase.")
                            (t "Demo network · enter passphrase")))
               (if (wifi-panel-error panel) red amber))
         (line (1+ bottom) "PASS" cyan)
         (grid-fill g (1+ bottom) (+ left 6) (- width 6) sel)
         (grid-put g (1+ bottom) (+ left 6)
                   (make-string (wifi-panel-used panel) :initial-element #\•)
                   amber sel +attr-bold+ (- width 6))
         (button (+ bottom 2) 0 "[Enter] Connect" :enter)
         (button (+ bottom 2) 17 "[Ctrl+U] Clear" '(:ctrl #\u))
         (button (+ bottom 2) 33 "[Esc] Cancel" :esc))
        (:forget
         (line bottom (format nil "Forget ~A?" (wifi-network-ssid (wifi-selected panel))) red)
         (line (1+ bottom) "Removes the profile and may disconnect it." amber)
         (button (+ bottom 2) 0 "[y] Forget" #\y)
         (button (+ bottom 2) 14 "[Esc] Cancel" :esc))
        (:list
         (line bottom (wifi-panel-status panel)
               (cond ((wifi-panel-error panel) red) (busy amber) (t green)))
         (unless busy
           (line (1+ bottom) "↑↓ / j k  Select     ✓ Saved" dim)
           (let ((wide (>= width 56)))
             (button (+ bottom 2) 0 (if wide "[Enter] Connect" "[Enter] Join") :enter)
             (button (+ bottom 2) (if wide 17 14) (if wide "[r] Rescan" "[r] Scan") #\r)
             (button (+ bottom 2) (if wide 29 24) (if wide "[d] Disconnect" "[d] Drop") #\d)
             (button (+ bottom 2) (if wide 45 34) "[x] Forget" #\x)))
         (button (1+ bottom) (- width 11) "[Esc] Close" :esc))))))
