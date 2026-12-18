(in-package #:atomic-protocol)

;;; ECL (>= 16.1): mp:compare-and-swap on struct slots and places. Integers are
;;; a CAS loop on a boxed integer (mp:atomic-incf wraps at fixnum width). All
;;; lock-free.
;;;
;;; Fences: ECL's mp:compare-and-swap is a relaxed CAS (AO_fetch_compare_and_swap,
;;; plain `cas` on arm64). Without a fence another core can see a pushed cons
;;; before its car / cdr (a garbage item from atomic-pop-all). Every CAS here
;;; has a full fence on each side; a plain read has an acquire fence after it.

(defun %implementation () :ecl)

;;; Bytecodes (no C compiler): a lock and unlock; POSIX mutexes synchronize
;;; memory (XBD 4.12).
(defvar *fence-lock* (mp:make-lock :name "atomic-protocol fence"))

(defmacro %fence ()
  "Full memory fence."
  `(ext:with-backend
     :c/c++ (ffi:c-inline () () :void "__atomic_thread_fence(__ATOMIC_SEQ_CST)"
                          :one-liner t :side-effects t)
     :bytecodes (mp:with-lock (*fence-lock*) nil)))

(defun %full-fence ()
  ;; In bytecodes, release the shared mutex before acquiring it again.
  (ext:with-backend
      :c/c++ (%fence)
    :bytecodes (progn (%fence) (%fence)))
  nil)

(defmacro %acquire-fence ()
  "Later loads and stores stay after earlier loads."
  `(ext:with-backend
     :c/c++ (ffi:c-inline () () :void "__atomic_thread_fence(__ATOMIC_ACQUIRE)"
                          :one-liner t :side-effects t)
     :bytecodes (mp:with-lock (*fence-lock*) nil)))

(defmacro %cas (place old new)
  "mp:compare-and-swap with full fences. → the value PLACE held"
  `(progn (%fence)
          (prog1 (mp:compare-and-swap ,place ,old ,new)
            (%fence))))

(defstruct (%cell (:constructor nil) (:copier nil) (:predicate nil))
  (store nil))

(declaim (inline %cell-init %cell-get %cell-set %cell-cas %cell-swap))

(defun %cell-init (value) value)

(defun %cell-get (cell)
  (prog1 (%cell-store cell) (%acquire-fence)))

(defun %cell-cas (cell old new)
  (eq old (%cas (%cell-store cell) old new)))

(defun %cell-swap (cell new)
  (loop for old = (%cell-store cell)
        when (eq old (%cas (%cell-store cell) old new))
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

(defun %integer-get (int)
  (prog1 (%integer-store int) (%acquire-fence)))

(defun %integer-swap (int new)
  (loop for old = (%integer-store int)
        when (eq old (%cas (%integer-store int) old new))
          return old))

(defun %integer-set (int value)
  (%integer-swap int value)
  value)

(defun %integer-cas (int old new)
  ;; numeric =: a bignum equal to OLD need not be EQ to the stored one
  (loop for cur = (%integer-get int)
        do (cond ((/= cur old) (return nil))
                 ((eq cur (%cas (%integer-store int) cur new))
                  (return t)))))

(defun %integer-add (int delta)
  (loop for old = (%integer-get int)
        for new = (%wrap64 (+ old delta))
        when (eq old (%cas (%integer-store int) old new))
          return new))

;;; Places

(defun %place-kinds () '(:car :cdr :svref :symbol-value :struct-slot))

(defun %cas-form (kind place old new)
  (declare (ignore kind))
  `(eq ,old (%cas ,place ,old ,new)))

(defun %struct-slot-place-p (place env)
  "True when ECL's CAS expander takes one-argument PLACE (a structure slot
accessor); it signals for anything else."
  (handler-case (progn (mp:get-cas-expansion place env) t)
    (error () nil)))
