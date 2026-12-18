(in-package #:atomic-protocol)

;;; ABCL: java.util.concurrent.atomic.AtomicReference / AtomicLong through
;;; java:jcall, methods looked up once at load (LOAD-TIME-VALUE). Lock-free.
;;; No native place CAS: CAS signals UNSUPPORTED-PLACE.

(defun %implementation () :abcl)

(defmacro %jmethod (class name &rest params)
  `(load-time-value (java:jmethod ,class ,name ,@params) t))

(defmacro %ref (method &rest params)
  `(%jmethod "java.util.concurrent.atomic.AtomicReference" ,method ,@params))

;;; Slot 0 of %BOX, %CELL and ATOMIC-INTEGER. A defstruct reader costs
;;; ~30 ns here, STRUCTURE-REF ~2 ns.
(defmacro %store (object)
  `(sys:structure-ref ,object 0))

;;; jcall turns numbers, characters and strings into fresh Java values.
;;; ENSURE-JAVA-OBJECT wraps the Lisp object itself: it goes through as is and
;;; comes back EQ. A JAVA-OBJECT comes back in a fresh wrapper: it goes in a box.

(defstruct (%box (:constructor %box (value)) (:copier nil))
  (value nil :read-only t))

(declaim (inline %wrap %unwrap))

(defun %wrap (value)
  ;; NUMBERP etc. are ~5 ns each; a compound TYPEP is ~100 ns
  (cond ((or (numberp value) (characterp value) (stringp value))
         (java:ensure-java-object value))
        ((java:java-object-p value) (%box value))
        (t value)))

(defun %unwrap (stored)
  ;; CLASS-OF + EQ ~4 ns, %BOX-P ~13 ns
  (if (eq (class-of stored) (load-time-value (find-class '%box) t))
      (%store stored)
      stored))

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
  (java:jcall (%ref "get") (%store cell)))

(defun %cell-get (cell) (%unwrap (%cell-raw cell)))

(defun %cell-set (cell value)
  (java:jcall (%ref "set" "java.lang.Object") (%store cell) (%wrap value))
  value)

(defun %cell-cas (cell old new)
  (let ((n (%wrap new)))
    (if (java:java-object-p old)
        ;; boxed: compare the unboxed value by EQ, swap the box by identity
        (loop for cur = (%cell-raw cell)
              do (cond ((not (eq (%unwrap cur) old)) (return nil))
                       ((java:jcall (%ref "compareAndSet" "java.lang.Object" "java.lang.Object")
                                    (%store cell) cur n)
                        (return t))))
        (java:jcall (%ref "compareAndSet" "java.lang.Object" "java.lang.Object")
                    (%store cell) (%wrap old) n))))

(defun %cell-swap (cell new)
  (%unwrap (java:jcall (%ref "getAndSet" "java.lang.Object") (%store cell) (%wrap new))))

;;; Integers: AtomicLong (signed 64-bit, wraps).

(defstruct (atomic-integer (:constructor %make-integer (store))
                           (:copier nil)
                           (:conc-name %integer-))
  (store nil :read-only t))             ; an AtomicLong

(declaim (inline %integer-init %integer-get %integer-set %integer-cas
                 %integer-add %integer-swap))

(defmacro %long (method &rest params)
  `(%jmethod "java.util.concurrent.atomic.AtomicLong" ,method ,@params))

(defun %integer-init (value)
  (java:jnew (load-time-value
              (java:jconstructor "java.util.concurrent.atomic.AtomicLong" "long") t)
             value))

(defun %integer-get (int)
  (java:jcall (%long "get") (%store int)))

(defun %integer-set (int value)
  (java:jcall (%long "set" "long") (%store int) value)
  value)

(defun %integer-cas (int old new)
  (java:jcall (%long "compareAndSet" "long" "long") (%store int) old new))

(defun %integer-add (int delta)
  (java:jcall (%long "addAndGet" "long") (%store int) delta))

(defun %integer-swap (int new)
  (java:jcall (%long "getAndSet" "long") (%store int) new))

(defun %full-fence ()
  ;; AtomicLong.set and get are a volatile write followed by a volatile read.
  (let ((word (load-time-value (%make-integer (%integer-init 0)))))
    (%integer-set word 0)
    (%integer-get word)))

;;; Places: none.

(defun %place-kinds () '())

(defun %struct-slot-place-p (place env)
  "No CAS places here: nothing is a structure slot place."
  (declare (ignore place env))
  nil)

(defun %cas-form (kind place old new)
  (declare (ignore old new))
  (error 'unsupported-place :form place :kind kind :implementation :abcl))
