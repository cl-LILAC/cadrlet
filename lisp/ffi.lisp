(in-package #:cadrlet)

(defconstant +poll-in+  1)
(defconstant +poll-out+ 2)
(defconstant +poll-err+ 4)
(defconstant +poll-hup+ 8)

(defconstant +sig-winch+ 1)
(defconstant +sig-int+   2)
(defconstant +sig-term+  3)

(defvar *tty-shim-loaded* nil)

(defun uiop-or-cwd ()
  (or *default-pathname-defaults* #P"./"))

(defun find-tty-shim-path ()
  (let* ((env-path (sb-ext:posix-getenv "CADRLET_SHIM"))
         (exe-dir (when sb-ext:*runtime-pathname*
                    (make-pathname :name nil :type nil
                                   :defaults sb-ext:*runtime-pathname*)))
         (candidates
           (remove nil
                   (list (when (and env-path (> (length env-path) 0))
                           (pathname env-path))
                         (when exe-dir
                           (merge-pathnames "libcadrlet_tty.so" exe-dir))
                         (when exe-dir
                           (merge-pathnames "../lib/cadrlet/libcadrlet_tty.so" exe-dir))
                         #P"/usr/local/lib/cadrlet/libcadrlet_tty.so"
                         (merge-pathnames "build/libcadrlet_tty.so"
                                          (uiop-or-cwd))))))
    (or (find-if #'probe-file candidates)
        (first candidates))))

(defun ensure-tty-shim ()
  (unless *tty-shim-loaded*
    (let ((path (find-tty-shim-path)))
      (unless (and path (probe-file path))
        (error "libcadrlet_tty.so not found (checked CADRLET_SHIM, executable dir, /usr/local/lib/cadrlet/, build/)"))
      (sb-alien:load-shared-object path)
      (setf *tty-shim-loaded* t))))

(sb-alien:define-alien-routine ("cadrlet_isatty" %cadrlet-isatty)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_tty_enter_raw" %cadrlet-tty-enter-raw)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_tty_leave_raw" %cadrlet-tty-leave-raw)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_tty_size" %cadrlet-tty-size)
    sb-alien:int
  (fd sb-alien:int)
  (out-rows (* sb-alien:int))
  (out-cols (* sb-alien:int)))

(sb-alien:define-alien-routine ("cadrlet_signals_init" %cadrlet-signals-init)
    sb-alien:int)

(sb-alien:define-alien-routine ("cadrlet_signal_fd" %cadrlet-signal-fd)
    sb-alien:int)

(sb-alien:define-alien-routine ("cadrlet_signal_drain" %cadrlet-signal-drain)
    sb-alien:int
  (buf (* sb-alien:unsigned-char))
  (cap sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_set_nonblock" %cadrlet-set-nonblock)
    sb-alien:int (fd sb-alien:int) (enable sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_poll_io" %cadrlet-poll-io)
    sb-alien:int
  (fds (* sb-alien:int))
  (n sb-alien:int)
  (timeout-ms sb-alien:int)
  (revents-out (* sb-alien:unsigned-short))
  (write-fd sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_socket_send" %cadrlet-socket-send)
    sb-alien:int
  (fd sb-alien:int)
  (buf (* sb-alien:unsigned-char))
  (len sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_read_fd" %cadrlet-read-fd)
    sb-alien:int
  (fd sb-alien:int)
  (buf (* sb-alien:unsigned-char))
  (cap sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_write_all" %cadrlet-write-all)
    sb-alien:int
  (fd sb-alien:int)
  (buf (* sb-alien:unsigned-char))
  (len sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_close_fd" %cadrlet-close-fd)
    sb-alien:int (fd sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_tcp_connect" %cadrlet-tcp-connect)
    sb-alien:int
  (host sb-alien:c-string)
  (port sb-alien:int)
  (timeout-ms sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_cancel_pipe" %cadrlet-cancel-pipe)
    sb-alien:int
  (reader sb-alien:int :out)
  (writer sb-alien:int :out))

(sb-alien:define-alien-routine ("cadrlet_tcp_connect_cancel" %cadrlet-tcp-connect-cancel)
    sb-alien:int
  (host sb-alien:c-string)
  (port sb-alien:int)
  (timeout-ms sb-alien:int)
  (cancel-fd sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_unix_connect" %cadrlet-unix-connect)
    sb-alien:int
  (path sb-alien:c-string))

(sb-alien:define-alien-routine ("cadrlet_open_serial" %cadrlet-open-serial)
    sb-alien:int
  (path sb-alien:c-string)
  (baud sb-alien:int))

(sb-alien:define-alien-routine ("cadrlet_monotonic_ms" %cadrlet-monotonic-ms)
    (sb-alien:signed 64))

(defun tty-size (&optional (fd 1))
  (sb-alien:with-alien ((r sb-alien:int 37)
                        (c sb-alien:int 128))
    (if (zerop (%cadrlet-tty-size fd (sb-alien:addr r) (sb-alien:addr c)))
        (values r c)
        (values 37 128))))

(defun fd-write-octets (fd octets)
  (declare (type (simple-array (unsigned-byte 8) (*)) octets))
  (let ((len (length octets)))
    (if (zerop len)
        0
        (sb-sys:with-pinned-objects (octets)
          (%cadrlet-write-all fd (sb-sys:vector-sap octets) len)))))

(defun fd-write-string (fd str)
  (fd-write-octets fd (sb-ext:string-to-octets str :external-format :utf-8)))

(defun %ensure-writable-octets (buf cap)
  "Touch one byte per 4 KiB page of BUF so SBCL gencgc unprotects any promoted
PROT_READ page in Lisp before a foreign routine writes into BUF."
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum cap))
  (let ((n (min cap (length buf))))
    (declare (type fixnum n))
    (when (> n 0)
      (loop for i of-type fixnum from 0 below n by 4096
            do (setf (aref buf i) 0))
      (setf (aref buf (the fixnum (1- n))) 0)))
  (values))

(defun fd-read-into (fd buf &optional (max-bytes (length buf)))
  "Read up to MAX-BYTES from FD directly into preallocated octet vector BUF (zero allocation).
Returns (values n status) where status is :ok (n > 0), :again (0), :eof (0), or :error (0)."
  (declare (type (simple-array (unsigned-byte 8) (*)) buf)
           (type fixnum max-bytes))
  (let ((cap (min max-bytes (length buf))))
    (declare (type fixnum cap))
    (sb-sys:with-pinned-objects (buf)
      (%ensure-writable-octets buf cap)
      (let ((n (%cadrlet-read-fd fd (sb-sys:vector-sap buf) cap)))
        (cond
          ((> n 0) (values n :ok))
          ((= n 0) (values 0 :eof))
          ((= n -2) (values 0 :again))
          (t (values 0 :error)))))))

(defun fd-read-octets (fd &optional (max-bytes 16384))
  "Returns (values octets status) where status is :ok, :again, :eof, or :error."
  (let ((buf (make-array max-bytes :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buf)
      (%ensure-writable-octets buf max-bytes)
      (let ((n (%cadrlet-read-fd fd (sb-sys:vector-sap buf) max-bytes)))
        (cond
          ((> n 0) (values (subseq buf 0 n) :ok))
          ((= n 0) (values #() :eof))
          ((= n -2) (values #() :again))
          (t (values #() :error)))))))

(defun poll-fds (fd-list timeout-ms &optional (write-fd -1))
  "Poll FD-LIST for reads and optional WRITE-FD for writes. Return revent masks."
  (let ((n (length fd-list)))
    (if (zerop n)
        #()
        (sb-alien:with-alien ((fds (sb-alien:array sb-alien:int 64))
                              (revs (sb-alien:array sb-alien:unsigned-short 64)))
          (let ((count (min n 64)))
            (loop for i below count
                  for fd in fd-list
                  do (setf (sb-alien:deref fds i) (or fd -1)))
            (%cadrlet-poll-io (sb-alien:cast fds (* sb-alien:int))
                                 count
                                 timeout-ms
                                 (sb-alien:cast revs (* sb-alien:unsigned-short)) write-fd)
            (let ((out (make-array count :initial-element 0)))
              (loop for i below count
                    do (setf (aref out i) (sb-alien:deref revs i)))
              out))))))

(defun drain-signals ()
  (let ((buf (make-array 32 :element-type '(unsigned-byte 8))))
    (sb-sys:with-pinned-objects (buf)
      (%ensure-writable-octets buf 32)
      (let ((n (%cadrlet-signal-drain (sb-sys:vector-sap buf) 32)))
        (if (> n 0)
            (loop for i below n collect (aref buf i))
            nil)))))

(defun fd-read-exact (fd n)
  "Read exactly N bytes from blocking FD. Returns octet vector or NIL on EOF/error."
  (let ((out (make-array n :element-type '(unsigned-byte 8)))
        (off 0))
    (loop while (< off n) do
      (multiple-value-bind (chunk st) (fd-read-octets fd (- n off))
        (cond
          ((eq st :ok)
           (replace out chunk :start1 off)
           (incf off (length chunk)))
          ((eq st :again)
           (poll-fds (list fd) 50))
          (t (return-from fd-read-exact nil)))))
    out))

(defun monotonic-ms ()
  (%cadrlet-monotonic-ms))
