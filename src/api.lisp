(in-package #:atomic-protocol)

(defun atomic-implementation ()
  "Which implementation backs this library here: :SBCL, :CCL, :ECL, :ABCL
(lock-free) or :LOCKS (one lock per object, any other Lisp)."
  (%implementation))

(defun memory-barrier (&optional (kind :full))
  "Order memory accesses on this thread and return NIL.
:READ orders earlier reads before later reads, :WRITE orders writes, and
:FULL orders all earlier accesses before all later ones. Any other KIND
signals TYPE-ERROR. An implementation may use a stronger barrier."
  (unless (typep kind '(member :read :write :full))
    (error 'type-error :datum kind :expected-type '(member :read :write :full)))
  (%full-fence)
  nil)

;;; References

(defstruct (atomic-reference (:include %cell)
                             (:constructor %make-reference (store))
                             (:copier nil)
                             (:conc-name %reference-)
                             (:predicate atomic-reference-p))
  "A cell holding any Lisp object, updated atomically.")

(defun make-atomic-reference (&key value)
  "A new ATOMIC-REFERENCE holding VALUE."
  (%make-reference (%cell-init value)))

(defun atomic-reference-value (reference)
  "REFERENCE's current value."
  (declare (type atomic-reference reference))
  (%cell-get reference))

(defun (setf atomic-reference-value) (value reference)
  "Store VALUE in REFERENCE. → VALUE"
  (declare (type atomic-reference reference))
  (%cell-set reference value))

(defun atomic-reference-compare-and-set (reference old new)
  "Store NEW in REFERENCE if its value is EQ to OLD. → T if stored, else NIL."
  (declare (type atomic-reference reference))
  (%cell-cas reference old new))

(defun atomic-reference-swap (reference new)
  "Store NEW in REFERENCE. → the previous value"
  (declare (type atomic-reference reference))
  (%cell-swap reference new))

(defun atomic-reference-update (reference function)
  "Store (FUNCALL FUNCTION old) in REFERENCE. FUNCTION is called again when
another thread changed the value meanwhile, so keep it free of side effects.
→ the new value"
  (declare (type atomic-reference reference))
  (let ((function (coerce function 'function)))
    (loop for old = (%cell-get reference)
          for new = (funcall function old)
          when (%cell-cas reference old new)
            return new)))

(defmethod print-object ((object atomic-reference) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (atomic-reference-value object) stream)))

;;; Flags

(defstruct (atomic-flag (:include %cell)
                        (:constructor %make-flag (store))
                        (:copier nil)
                        (:conc-name %flag-)
                        (:predicate atomic-flag-p))
  "A boolean, set and cleared atomically.")

(defun make-atomic-flag (&key value)
  "A new ATOMIC-FLAG, set when VALUE is true."
  (%make-flag (%cell-init (and value t))))

(defun atomic-flag-value (flag)
  "T when FLAG is set, else NIL."
  (declare (type atomic-flag flag))
  (%cell-get flag))

(defun atomic-flag-test-and-set (flag)
  "Set FLAG. → T if it was set already, NIL if this call set it"
  (declare (type atomic-flag flag))
  (%cell-swap flag t))

(defun atomic-flag-clear (flag)
  "Clear FLAG. → NIL"
  (declare (type atomic-flag flag))
  (%cell-set flag nil)
  nil)

(defmethod print-object ((object atomic-flag) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (atomic-flag-value object) stream)))

;;; Integers (the struct comes from the implementation file)

(setf (documentation 'atomic-integer 'type)
      "A signed 64-bit integer, updated atomically. Arithmetic wraps (two's complement).")

;; the defstruct made the predicate
(setf (documentation 'atomic-integer-p 'function)
      "True when OBJECT is an ATOMIC-INTEGER.")

(defun make-atomic-integer (&key (value 0))
  "A new ATOMIC-INTEGER holding VALUE, a (SIGNED-BYTE 64)."
  (%check-int64 value)
  (%make-integer (%integer-init value)))

(defun atomic-integer-value (integer)
  "INTEGER's current value."
  (declare (type atomic-integer integer))
  (%integer-get integer))

(defun (setf atomic-integer-value) (value integer)
  "Store VALUE, a (SIGNED-BYTE 64), in INTEGER. → VALUE"
  (declare (type atomic-integer integer))
  (%check-int64 value)
  (%integer-set integer value)
  value)

(defun atomic-integer-compare-and-set (integer old new)
  "Store NEW in INTEGER if its value is = to OLD. → T if stored, else NIL."
  (declare (type atomic-integer integer))
  (%check-int64 old)
  (%check-int64 new)
  (%integer-cas integer old new))

(defun atomic-integer-swap (integer new)
  "Store NEW in INTEGER. → the previous value"
  (declare (type atomic-integer integer))
  (%check-int64 new)
  (%integer-swap integer new))

(defun atomic-integer-incf (integer &optional (delta 1))
  "Add DELTA, a (SIGNED-BYTE 64), to INTEGER, wrapping at 64 bits. → the new value"
  (declare (type atomic-integer integer))
  (%check-int64 delta)
  (%integer-add integer delta))

(defun atomic-integer-decf (integer &optional (delta 1))
  "Subtract DELTA, a (SIGNED-BYTE 64), from INTEGER, wrapping at 64 bits. → the new value"
  (declare (type atomic-integer integer))
  (%check-int64 delta)
  (%integer-add integer (%wrap64 (- delta))))

(defmethod print-object ((object atomic-integer) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (prin1 (atomic-integer-value object) stream)))
