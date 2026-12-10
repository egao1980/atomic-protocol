(in-package #:atomic-protocol)

;;; ABCL: java.util.concurrent.atomic.AtomicReference / AtomicLong through
;;; java:jcall, methods looked up once at load (LOAD-TIME-VALUE). Lock-free.
;;; No native place CAS: CAS signals UNSUPPORTED-PLACE.

(defun %implementation () :abcl)

(defmacro %jmethod (class name &rest params)
  `(load-time-value (java:jmethod ,class ,name ,@params) t))

;;; jcall turns strings, numbers, characters and Java objects into fresh Java
;;; values, so they would not come back EQ. Those go in a box.

(defstruct (%box (:constructor %box (value)) (:copier nil))
  (value nil :read-only t))

(declaim (inline %wrap %unwrap))

(defun %wrap (value)
  (if (typep value '(or cons symbol structure-object standard-object function hash-table))
      value
      (%box value)))

(defun %unwrap (stored)
  (if (%box-p stored) (%box-value stored) stored))

(defstruct (%cell (:constructor nil) (:copier nil) (:predicate nil))
  (store nil :read-only t))             ; an AtomicReference

(declaim (inline %cell-init %cell-get %cell-set %cell-cas %cell-swap %cell-raw))

(defun %cell-init (value)
  (java:jnew (load-time-value
              (java:jconstructor "java.util.concurrent.atomic.AtomicReference"
                                 "java.lang.Object")
              t)
             (%wrap value)))

(defun %cell-raw (cell)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicReference" "get")
              (%cell-store cell)))

(defun %cell-get (cell) (%unwrap (%cell-raw cell)))

(defun %cell-set (cell value)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicReference" "set"
                        "java.lang.Object")
              (%cell-store cell) (%wrap value))
  value)

(defun %cell-cas (cell old new)
  ;; compare the unboxed value by EQ, swap the stored object by identity
  (let ((n (%wrap new)))
    (loop for cur = (%cell-raw cell)
          do (cond ((not (eq (%unwrap cur) old)) (return nil))
                   ((java:jcall (%jmethod "java.util.concurrent.atomic.AtomicReference"
                                          "compareAndSet" "java.lang.Object" "java.lang.Object")
                                (%cell-store cell) cur n)
                    (return t))))))

(defun %cell-swap (cell new)
  (%unwrap (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicReference" "getAndSet"
                                 "java.lang.Object")
                       (%cell-store cell) (%wrap new))))

;;; Integers: AtomicLong (signed 64-bit, wraps).

(defstruct (atomic-integer (:constructor %make-integer (store))
                           (:copier nil)
                           (:conc-name %integer-))
  (store nil :read-only t))             ; an AtomicLong

(declaim (inline %integer-init %integer-get %integer-set %integer-cas
                 %integer-add %integer-swap))

(defun %integer-init (value)
  (java:jnew (load-time-value
              (java:jconstructor "java.util.concurrent.atomic.AtomicLong" "long") t)
             value))

(defun %integer-get (int)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicLong" "get")
              (%integer-store int)))

(defun %integer-set (int value)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicLong" "set" "long")
              (%integer-store int) value)
  value)

(defun %integer-cas (int old new)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicLong" "compareAndSet" "long" "long")
              (%integer-store int) old new))

(defun %integer-add (int delta)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicLong" "addAndGet" "long")
              (%integer-store int) delta))

(defun %integer-swap (int new)
  (java:jcall (%jmethod "java.util.concurrent.atomic.AtomicLong" "getAndSet" "long")
              (%integer-store int) new))

;;; Places: none.

(defun %place-kinds () '())

(defun %cas-form (kind place old new)
  (declare (ignore old new))
  (error 'unsupported-place :form place :kind kind :implementation :abcl))
