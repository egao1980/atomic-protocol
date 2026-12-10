(in-package #:atomic-protocol)

;;; ECL (>= 16.1): mp:compare-and-swap on struct slots and places. Integers are
;;; a CAS loop on a boxed integer (mp:atomic-incf wraps at fixnum width). All
;;; lock-free.

(defun %implementation () :ecl)

(defstruct (%cell (:constructor nil) (:copier nil) (:predicate nil))
  (store nil))

(declaim (inline %cell-init %cell-get %cell-set %cell-cas %cell-swap))

(defun %cell-init (value) value)

(defun %cell-get (cell) (%cell-store cell))

(defun %cell-cas (cell old new)
  (eq old (mp:compare-and-swap (%cell-store cell) old new)))

(defun %cell-swap (cell new)
  (loop for old = (%cell-store cell)
        when (eq old (mp:compare-and-swap (%cell-store cell) old new))
          return old))

(defun %cell-set (cell value)
  (%cell-swap cell value)
  value)

;;; Integers: any integer in the slot, kept in signed 64-bit range.

(defstruct (atomic-integer (:constructor %make-integer (store))
                           (:copier nil)
                           (:conc-name %integer-))
  (store 0 :type integer))

(declaim (inline %integer-init %integer-get %integer-set %integer-cas
                 %integer-add %integer-swap))

(defun %integer-init (value) value)

(defun %integer-get (int) (%integer-store int))

(defun %integer-swap (int new)
  (loop for old = (%integer-store int)
        when (eq old (mp:compare-and-swap (%integer-store int) old new))
          return old))

(defun %integer-set (int value)
  (%integer-swap int value)
  value)

(defun %integer-cas (int old new)
  ;; numeric =: a bignum equal to OLD need not be EQ to the stored one
  (loop for cur = (%integer-store int)
        do (cond ((/= cur old) (return nil))
                 ((eq cur (mp:compare-and-swap (%integer-store int) cur new))
                  (return t)))))

(defun %integer-add (int delta)
  (loop for old = (%integer-store int)
        for new = (%wrap64 (+ old delta))
        when (eq old (mp:compare-and-swap (%integer-store int) old new))
          return new))

;;; Places

(defun %place-kinds () '(:car :cdr :svref :symbol-value :struct-slot))

(defun %cas-form (kind place old new)
  (declare (ignore kind))
  `(eq ,old (mp:compare-and-swap ,place ,old ,new)))
