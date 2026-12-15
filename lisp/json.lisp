(in-package #:cadrlet)

;;; ============================================================================
;;; Pure Common Lisp RFC 8259 JSON Parser & Serializer (zero external deps)
;;; Representation:
;;;   object -> hash-table (:test #'equal)
;;;   array  -> vector (on parse); vector or list (on stringify)
;;;   string -> string
;;;   number -> integer or double-float
;;;   true   -> :true
;;;   false  -> :false
;;;   null   -> nil
;;; ============================================================================

(defun jget (obj key &optional default)
  (if (hash-table-p obj)
      (multiple-value-bind (v found) (gethash key obj)
        (if found v default))
      default))

(defun jhash (&rest kvs)
  (let ((ht (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr
          do (setf (gethash k ht) v))
    ht))

(defun json-skip-ws (s pos len)
  (loop while (and (< pos len)
                   (member (char s pos) '(#\Space #\Tab #\Newline #\Return)))
        do (incf pos))
  pos)

(defun json-parse-string (s pos len)
  (incf pos) ; skip opening "
  (let ((out (make-array 32 :element-type 'character :adjustable t :fill-pointer 0)))
    (loop while (< pos len) do
      (let ((ch (char s pos)))
        (cond
          ((char= ch #\")
           (return-from json-parse-string (values (copy-seq out) (1+ pos))))
          ((char= ch #\\)
           (incf pos)
           (when (>= pos len) (error "JSON: unterminated escape"))
           (let ((esc (char s pos)))
             (incf pos)
             (case esc
               (#\" (vector-push-extend #\" out))
               (#\\ (vector-push-extend #\\ out))
               (#\/ (vector-push-extend #\/ out))
               (#\b (vector-push-extend #\Backspace out))
               (#\f (vector-push-extend #\Page out))
               (#\n (vector-push-extend #\Newline out))
               (#\r (vector-push-extend #\Return out))
               (#\t (vector-push-extend #\Tab out))
               (#\u
                (when (> (+ pos 4) len) (error "JSON: truncated \\u escape"))
                (let ((code (parse-integer s :start pos :end (+ pos 4) :radix 16)))
                  (incf pos 4)
                  ;; Handle UTF-16 surrogate pair
                  (if (and (<= #xd800 code #xdbff)
                           (<= (+ pos 6) len)
                           (char= (char s pos) #\\)
                           (char= (char s (1+ pos)) #\u))
                      (let ((low (parse-integer s :start (+ pos 2) :end (+ pos 6) :radix 16)))
                        (incf pos 6)
                        (let ((cp (+ #x10000
                                     (ash (- code #xd800) 10)
                                     (- low #xdc00))))
                          (vector-push-extend (code-char cp) out)))
                      (vector-push-extend (code-char code) out))))
               (t (vector-push-extend esc out)))))
          (t
           (vector-push-extend ch out)
           (incf pos)))))
    (error "JSON: unterminated string")))

(defun json-parse-number (s pos len)
  (let ((start pos)
        (is-float nil))
    (when (and (< pos len) (char= (char s pos) #\-)) (incf pos))
    (loop while (and (< pos len) (digit-char-p (char s pos))) do (incf pos))
    (when (and (< pos len) (char= (char s pos) #\.))
      (setf is-float t)
      (incf pos)
      (loop while (and (< pos len) (digit-char-p (char s pos))) do (incf pos)))
    (when (and (< pos len) (member (char s pos) '(#\e #\E)))
      (setf is-float t)
      (incf pos)
      (when (and (< pos len) (member (char s pos) '(#\+ #\-))) (incf pos))
      (loop while (and (< pos len) (digit-char-p (char s pos))) do (incf pos)))
    (let ((tok (subseq s start pos)))
      (values (if is-float
                  (let ((*read-default-float-format* 'double-float))
                    (read-from-string tok))
                  (parse-integer tok))
              pos))))

(defun json-parse-value (s pos len)
  (setf pos (json-skip-ws s pos len))
  (when (>= pos len) (error "JSON: unexpected EOF"))
  (let ((ch (char s pos)))
    (cond
      ((char= ch #\") (json-parse-string s pos len))
      ((char= ch #\{)
       (incf pos)
       (setf pos (json-skip-ws s pos len))
       (let ((ht (make-hash-table :test #'equal)))
         (when (and (< pos len) (char= (char s pos) #\}))
           (return-from json-parse-value (values ht (1+ pos))))
         (loop
           (setf pos (json-skip-ws s pos len))
           (multiple-value-bind (k p2) (json-parse-string s pos len)
             (setf pos (json-skip-ws s p2 len))
             (unless (and (< pos len) (char= (char s pos) #\:))
               (error "JSON: expected ':'"))
             (multiple-value-bind (v p3) (json-parse-value s (1+ pos) len)
               (setf (gethash k ht) v
                     pos (json-skip-ws s p3 len))
               (cond
                 ((and (< pos len) (char= (char s pos) #\,)) (incf pos))
                 ((and (< pos len) (char= (char s pos) #\}))
                  (return-from json-parse-value (values ht (1+ pos))))
                 (t (error "JSON: expected ',' or '}'"))))))))
      ((char= ch #\[)
       (incf pos)
       (setf pos (json-skip-ws s pos len))
       (let ((items nil))
         (when (and (< pos len) (char= (char s pos) #\]))
           (return-from json-parse-value (values #() (1+ pos))))
         (loop
           (multiple-value-bind (v p2) (json-parse-value s pos len)
             (push v items)
             (setf pos (json-skip-ws s p2 len))
             (cond
               ((and (< pos len) (char= (char s pos) #\,)) (incf pos))
               ((and (< pos len) (char= (char s pos) #\]))
                (return-from json-parse-value
                  (values (coerce (nreverse items) 'vector) (1+ pos))))
               (t (error "JSON: expected ',' or ']'")))))))
      ((and (<= (+ pos 4) len) (string= s "true" :start1 pos :end1 (+ pos 4)))
       (values :true (+ pos 4)))
      ((and (<= (+ pos 5) len) (string= s "false" :start1 pos :end1 (+ pos 5)))
       (values :false (+ pos 5)))
      ((and (<= (+ pos 4) len) (string= s "null" :start1 pos :end1 (+ pos 4)))
       (values nil (+ pos 4)))
      ((or (char= ch #\-) (digit-char-p ch))
       (json-parse-number s pos len))
      (t (error "JSON: unexpected char ~S at ~D" ch pos)))))

(defun json-parse (str)
  (multiple-value-bind (val pos) (json-parse-value str 0 (length str))
    (declare (ignore pos))
    val))

(defun json-write-string (s out)
  (write-char #\" out)
  (loop for ch across s do
    (let ((code (char-code ch)))
      (cond
        ((char= ch #\") (write-string "\\\"" out))
        ((char= ch #\\) (write-string "\\\\" out))
        ((char= ch #\Backspace) (write-string "\\b" out))
        ((char= ch #\Page) (write-string "\\f" out))
        ((char= ch #\Newline) (write-string "\\n" out))
        ((char= ch #\Return) (write-string "\\r" out))
        ((char= ch #\Tab) (write-string "\\t" out))
        ((< code 32) (format out "\\u~4,'0X" code))
        (t (write-char ch out)))))
  (write-char #\" out))

(defun json-write-value (val out)
  (cond
    ((null val) (write-string "null" out))
    ((eq val :true) (write-string "true" out))
    ((eq val :false) (write-string "false" out))
    ((eq val t) (write-string "true" out))
    ((stringp val) (json-write-string val out))
    ((integerp val) (princ val out))
    ((realp val) (format out "~F" (coerce val 'double-float)))
    ((hash-table-p val)
     (write-char #\{ out)
     (let ((first t))
       (maphash (lambda (k v)
                  (if first (setf first nil) (write-char #\, out))
                  (json-write-string (if (stringp k) k (string-downcase (string k))) out)
                  (write-char #\: out)
                  (json-write-value v out))
                val))
     (write-char #\} out))
    ((vectorp val)
     (write-char #\[ out)
     (loop for i below (length val) do
       (when (> i 0) (write-char #\, out))
       (json-write-value (aref val i) out))
     (write-char #\] out))
    ((listp val)
     (write-char #\[ out)
     (loop for elem in val for i from 0 do
       (when (> i 0) (write-char #\, out))
       (json-write-value elem out))
     (write-char #\] out))
    (t (json-write-string (princ-to-string val) out))))

(defun json-stringify (val)
  (with-output-to-string (out)
    (json-write-value val out)))
