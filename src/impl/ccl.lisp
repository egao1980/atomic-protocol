(in-package #:atomic-protocol)

;;; Clozure CL: ccl::conditional-store on struct slots (lib/macros.lisp, 1.14),
;;; ccl::%rplaca-conditional / %rplacd-conditional for conses. Integers are a
;;; CAS loop on a boxed integer. All lock-free.

(defun %implementation () :ccl)

(defstruct (%cell (:constructor nil) (:copier nil) (:predicate nil))
  (store nil))

(declaim (inline %cell-init %cell-get %cell-set %cell-cas %cell-swap))

(defun %cell-init (value) value)

(defun %cell-get (cell) (%cell-store cell))

(defun %cell-cas (cell old new)
  (and (ccl::conditional-store (%cell-store cell) old new) t))

(defun %cell-swap (cell new)
  (loop for old = (%cell-store cell)
        when (ccl::conditional-store (%cell-store cell) old new)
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
        when (ccl::conditional-store (%integer-store int) old new)
          return old))

(defun %integer-set (int value)
  (%integer-swap int value)
  value)

(defun %integer-cas (int old new)
  ;; numeric =: a bignum equal to OLD need not be EQ to the stored one
  (loop for cur = (%integer-store int)
        do (cond ((/= cur old) (return nil))
                 ((ccl::conditional-store (%integer-store int) cur new) (return t)))))

(defun %integer-add (int delta)
  (loop for old = (%integer-store int)
        for new = (%wrap64 (+ old delta))
        when (ccl::conditional-store (%integer-store int) old new)
          return new))

(defun %full-fence ()
  ;; Successful conditional store uses LOCK CMPXCHG on x86 and DMB ISH on ARM.
  (%integer-swap (load-time-value (%make-integer 0)) 0))

;;; Places

(defun %place-kinds () '(:car :cdr :svref :symbol-value :struct-slot))

(defun %cas-form (kind place old new)
  (ecase kind
    (:car `(and (ccl::%rplaca-conditional ,(second place) ,old ,new) t))
    (:cdr `(and (ccl::%rplacd-conditional ,(second place) ,old ,new) t))
    (:symbol-value
     (if (symbolp place)
         `(and (ccl::conditional-store ,place ,old ,new) t)
         (let ((base (gensym "BASE")) (offset (gensym "OFFSET")))
           ;; what conditional-store does for a special variable, at run time
           `(multiple-value-bind (,base ,offset)
                (ccl::%symbol-binding-address ,(second place))
              (and (ccl::%store-node-conditional ,offset ,base ,old ,new) t)))))
    ((:svref :struct-slot)
     `(and (ccl::conditional-store ,place ,old ,new) t))))

(defun %struct-slot-place-p (place env)
  "True when CCL's CONDITIONAL-STORE expands one-argument PLACE (a structure
slot accessor); it signals at expansion for anything else."
  (handler-case (progn (macroexpand-1 `(ccl::conditional-store ,place nil nil) env) t)
    (error () nil)))
