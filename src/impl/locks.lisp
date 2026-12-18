(in-package #:atomic-protocol)

;;; Fallback for any other Lisp (or with :atomic-protocol-locks on *features*):
;;; one bordeaux-threads lock per object. Correct, not lock-free.

(defun %implementation () :locks)

(defstruct (%cell (:constructor nil) (:copier nil) (:predicate nil))
  (store nil)
  (lock (bt2:make-lock :name "atomic cell") :read-only t))

(declaim (inline %cell-init %cell-get %cell-set %cell-cas %cell-swap))

(defun %cell-init (value) value)

(defun %cell-get (cell)
  (bt2:with-lock-held ((%cell-lock cell)) (%cell-store cell)))

(defun %cell-set (cell value)
  (bt2:with-lock-held ((%cell-lock cell)) (setf (%cell-store cell) value)))

(defun %cell-cas (cell old new)
  (bt2:with-lock-held ((%cell-lock cell))
    (when (eq old (%cell-store cell))
      (setf (%cell-store cell) new)
      t)))

(defun %cell-swap (cell new)
  (bt2:with-lock-held ((%cell-lock cell))
    (shiftf (%cell-store cell) new)))

(defstruct (atomic-integer (:constructor %make-integer (store))
                           (:copier nil)
                           (:conc-name %integer-))
  (store 0 :type integer)
  (lock (bt2:make-lock :name "atomic integer") :read-only t))

(declaim (inline %integer-init %integer-get %integer-set %integer-cas
                 %integer-add %integer-swap))

(defun %integer-init (value) value)

(defun %integer-get (int)
  (bt2:with-lock-held ((%integer-lock int)) (%integer-store int)))

(defun %integer-set (int value)
  (bt2:with-lock-held ((%integer-lock int)) (setf (%integer-store int) value)))

(defun %integer-cas (int old new)
  (bt2:with-lock-held ((%integer-lock int))
    (when (= old (%integer-store int))
      (setf (%integer-store int) new)
      t)))

(defun %integer-add (int delta)
  (bt2:with-lock-held ((%integer-lock int))
    (setf (%integer-store int) (%wrap64 (+ (%integer-store int) delta)))))

(defun %integer-swap (int new)
  (bt2:with-lock-held ((%integer-lock int))
    (shiftf (%integer-store int) new)))

(defun %full-fence ()
  ;; Release and reacquire the same lock between the caller's accesses.
  (let ((word (load-time-value (%make-integer (%integer-init 0)))))
    (%integer-set word 0)
    (%integer-get word)))

(defun %place-kinds () '())

(defun %struct-slot-place-p (place env)
  "No CAS places here: nothing is a structure slot place."
  (declare (ignore place env))
  nil)

(defun %cas-form (kind place old new)
  (declare (ignore old new))
  (error 'unsupported-place :form place :kind kind :implementation :locks))
