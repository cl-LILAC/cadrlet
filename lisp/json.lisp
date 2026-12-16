(in-package #:cadrlet)

;;; ============================================================================
;;; RFC 8259 JSON Adapter — delegates directly to cl-side2/core
;;; Preserves CADRLET's convention where JSON null decodes to NIL (while
;;; cl-side2 uses :null internally), true -> :true, false -> :false,
;;; object -> equal hash-table, array -> vector.
;;; ============================================================================

(defun %normalize-json-nulls (val)
  "Recursively convert CL-SIDE2 :NULL sentinel values to NIL for CADRLET callers."
  (cond
    ((eq val :null) nil)
    ((hash-table-p val)
     (maphash (lambda (k v)
                (let ((nv (%normalize-json-nulls v)))
                  (unless (eq nv v)
                    (setf (gethash k val) nv))))
              val)
     val)
    ((and (vectorp val) (not (stringp val)))
     (dotimes (i (length val))
       (let* ((v (aref val i))
              (nv (%normalize-json-nulls v)))
         (unless (eq nv v)
           (setf (aref val i) nv))))
     val)
    (t val)))

(defun jget (obj key &optional default)
  "Look up KEY in hash-table OBJ, treating :NULL as NIL and returning DEFAULT if absent."
  (if (hash-table-p obj)
      (multiple-value-bind (v found) (gethash key obj)
        (if found
            (if (eq v :null) nil v)
            default))
      default))

(defun jhash (&rest kvs)
  (apply #'cl-side2:jhash kvs))

(defun json-parse (str)
  (%normalize-json-nulls (cl-side2:json-parse str)))

(defun json-stringify (val)
  (cl-side2:json-stringify val))
