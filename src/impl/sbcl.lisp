(in-package #:atomic-protocol)

;;; SBCL (64-bit): sb-ext:compare-and-swap on struct slots, sb-ext:atomic-incf
;;; on a word slot. All lock-free.

(defun %implementation () :sbcl)

(defun %full-fence ()
  (sb-thread:barrier (:memory) nil))

;;; Cells: the slot holds the value.

(defstruct (%cell (:constructor nil) (:copier nil) (:predicate nil))
  (store nil))

(declaim (inline %cell-init %cell-get %cell-set %cell-cas %cell-swap))

(defun %cell-init (value) value)

(defun %cell-get (cell) (%cell-store cell))

(defun %cell-cas (cell old new)
  (eq old (sb-ext:compare-and-swap (%cell-store cell) old new)))

(defun %cell-swap (cell new)
  (loop for old = (%cell-store cell)
        when (eq old (sb-ext:compare-and-swap (%cell-store cell) old new))
          return old))

(defun %cell-set (cell value)
  ;; a CAS orders the store after earlier writes (publication)
  (%cell-swap cell value)
  value)

;;; Integers: an unsigned word; atomic-incf wraps modulo 2^64.

(defstruct (atomic-integer (:constructor %make-integer (store))
                           (:copier nil)
                           (:conc-name %integer-))
  (store 0 :type sb-ext:word))

(declaim (inline %integer-init %integer-get %integer-set %integer-cas
                 %integer-add %integer-swap))

(defun %integer-init (value) (ldb (byte 64 0) value))

(defun %integer-get (int) (%wrap64 (%integer-store int)))

(defun %integer-set (int value)
  ;; through the CAS loop: a plain store is not sequentially consistent (#6)
  (%integer-swap int value)
  value)

(defun %integer-cas (int old new)
  (let ((o (ldb (byte 64 0) old)))
    (= o (sb-ext:compare-and-swap (%integer-store int) o (ldb (byte 64 0) new)))))

(defun %integer-add (int delta)
  (declare (type int64 delta))
  (%wrap64 (+ (sb-ext:atomic-incf (%integer-store int) delta) delta)))

(defun %integer-swap (int new)
  (let ((n (ldb (byte 64 0) new)))
    (loop for old = (%integer-store int)
          when (= old (sb-ext:compare-and-swap (%integer-store int) old n))
            return (%wrap64 old))))

;;; Places

(defun %place-kinds () '(:car :cdr :svref :symbol-value :struct-slot))

(defun %cas-form (kind place old new)
  (declare (ignore kind))
  `(eq ,old (sb-ext:compare-and-swap ,place ,old ,new)))

(defun %struct-slot-place-p (place env)
  "True when SBCL's own CAS expander takes one-argument PLACE as a structure
slot (anything else would call an undefined #'(CAS op) at run time)."
  (let ((form (handler-case (nth-value 4 (sb-ext:get-cas-expansion place env))
                (error () nil))))
    (and (consp form)
         (not (and (eq (first form) 'funcall)
                   (equal (second form) `(function (sb-ext:cas ,(first place)))))))))
