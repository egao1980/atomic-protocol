(in-package #:atomic-protocol/tests)

(defstruct probe (slot nil))
(defclass probe-object () ())

(deftest implementation-keyword
  (ok (eq (atomic-implementation) (expected-implementation))))

(deftest memory-barrier-kinds
  (ok (equal '(nil) (multiple-value-list (memory-barrier))))
  (dolist (kind '(:read :write :full))
    (ok (equal '(nil) (multiple-value-list (funcall #'memory-barrier kind))))))

(deftest memory-barrier-invalid-kind
  (dolist (kind '(nil :unknown "read" 0))
    (ok (handler-case (progn (memory-barrier kind) nil)
          (type-error (e) (eql kind (type-error-datum e)))))))

(deftest reference-basics
  (let ((r (make-atomic-reference)))
    (ok (atomic-reference-p r))
    (ng (atomic-reference-p (make-atomic-flag)))
    (ok (null (atomic-reference-value r)))
    (ok (eql 5 (setf (atomic-reference-value r) 5)))
    (ok (eql 5 (atomic-reference-value r)))
    (ok (eql 5 (atomic-reference-swap r :a)))
    (ok (eq :a (atomic-reference-value r)))
    (ok (atomic-reference-compare-and-set r :a :b))
    (ng (atomic-reference-compare-and-set r :a :c))
    (ok (eq :b (atomic-reference-value r)))
    (ok (search "atomic-reference" (prin1-to-string r) :test #'char-equal))))

(deftest reference-keeps-identity
  ;; every kind of object comes back EQ and compares by EQ
  (dolist (v (list "abc" 1000 (expt 2 70) 1.5d0 2.5f0 #\a (code-char 955) 3/4
                   :kw nil t (list 1 2) (vector 1 2) (make-hash-table)
                   (make-probe) (make-instance 'probe-object) #'car))
    (let ((r (make-atomic-reference :value v)))
      (ok (eq v (atomic-reference-value r)) (format nil "~S comes back EQ" v))
      (ok (atomic-reference-compare-and-set r v :next) (format nil "CAS from ~S" v))
      (ok (eq v (atomic-reference-swap (make-atomic-reference :value v) nil)))))
  (let ((r (make-atomic-reference :value (copy-seq "abc"))))
    (ng (atomic-reference-compare-and-set r (copy-seq "abc") 1) "EQUAL is not EQ")))

(deftest reference-update
  (let ((r (make-atomic-reference :value 1)))
    (ok (eql 2 (atomic-reference-update r #'1+)))
    (ok (eql 2 (atomic-reference-value r)))
    (ok (eql 4 (atomic-reference-update r (lambda (x) (* x 2)))))))

(deftest reference-update-retries
  ;; a write between the read and the CAS makes UPDATE call FUNCTION again
  (let* ((r (make-atomic-reference :value 0))
         (calls 0)
         (result (atomic-reference-update
                  r (lambda (x)
                      (when (= (incf calls) 1)
                        (setf (atomic-reference-value r) 10))
                      (1+ x)))))
    (ok (= calls 2))
    (ok (= result 11))
    (ok (= (atomic-reference-value r) 11))))

(deftest flag-basics
  (let ((f (make-atomic-flag)))
    (ok (atomic-flag-p f))
    (ng (atomic-flag-value f))
    (ng (atomic-flag-test-and-set f))
    (ok (eq t (atomic-flag-test-and-set f)))
    (ok (eq t (atomic-flag-value f)))
    (ok (null (atomic-flag-clear f)))
    (ng (atomic-flag-value f))
    (ok (eq t (atomic-flag-value (make-atomic-flag :value 7))))))

(deftest integer-basics
  (let ((i (make-atomic-integer)))
    (ok (atomic-integer-p i))
    (ng (atomic-integer-p (make-atomic-reference)))
    (ok (= 0 (atomic-integer-value i)))
    (ok (= 1 (atomic-integer-incf i)))
    (ok (= 11 (atomic-integer-incf i 10)))
    (ok (= 10 (atomic-integer-decf i)))
    (ok (= -5 (atomic-integer-decf i 15)))
    (ok (= -5 (atomic-integer-value i)))
    (ok (= 42 (setf (atomic-integer-value i) 42)))
    (ok (= 42 (atomic-integer-swap i 7)))
    (ok (atomic-integer-compare-and-set i 7 8))
    (ng (atomic-integer-compare-and-set i 7 9))
    (ok (= 8 (atomic-integer-value i)))
    (ok (= 3 (atomic-integer-value (make-atomic-integer :value 3))))))

(deftest integer-64-bit-wrap
  (let* ((max (1- (expt 2 63)))
         (min (- (expt 2 63)))
         (i (make-atomic-integer :value max)))
    (ok (= max (atomic-integer-value i)))
    (ok (= min (atomic-integer-incf i)) "max + 1 wraps to min")
    (ok (= max (atomic-integer-decf i)) "min - 1 wraps to max")
    (ok (= -2 (atomic-integer-incf i max)))
    (ok (= (1- max) (atomic-integer-decf i min)) "decf by min")
    ;; bignums on every Lisp: CAS compares numerically
    (setf (atomic-integer-value i) (expt 2 62))
    (ok (atomic-integer-compare-and-set i (expt 2 62) (1+ (expt 2 62))))
    (ok (= (1+ (expt 2 62)) (atomic-integer-value i)))
    (ok (atomic-integer-compare-and-set
         i (parse-integer (princ-to-string (1+ (expt 2 62)))) 0)
        "a fresh bignum = the stored one")
    (ok (= 0 (atomic-integer-value i)))))

(deftest integer-range-checks
  (let ((i (make-atomic-integer)))
    (ok (signals (make-atomic-integer :value (expt 2 63)) 'type-error))
    (ok (signals (setf (atomic-integer-value i) (- (1+ (expt 2 63)))) 'type-error))
    (ok (signals (atomic-integer-incf i (expt 2 64)) 'type-error))
    (ok (signals (atomic-integer-swap i 1.5) 'type-error))
    (ok (signals (atomic-integer-compare-and-set i 0 (expt 2 70)) 'type-error))
    (ok (= 0 (atomic-integer-value i)) "unchanged")))

(deftest stack-single-thread
  (let ((r (make-atomic-reference)))
    (ok (equal '(1) (atomic-push 1 r)))
    (ok (equal '(2 1) (atomic-push 2 r)))
    (atomic-push 3 r)
    (ok (equal '(3 t) (multiple-value-list (atomic-pop r))))
    (ok (equal '(2 1) (atomic-pop-all r)))
    (ok (null (atomic-reference-value r)))
    (ok (equal '(nil nil) (multiple-value-list (atomic-pop r))))
    (ok (null (atomic-pop-all r)))
    ;; NIL is an item too
    (atomic-push nil r)
    (ok (equal '(nil t) (multiple-value-list (atomic-pop r))))))

;;; ABCL: Lisp values go to Java wrapped (ENSURE-JAVA-OBJECT), Java objects boxed.
#+abcl
(deftest abcl-eq-round-trip
  (dolist (v (list (copy-seq "abc") (make-array 3 :element-type 'character
                                                  :initial-element #\x :fill-pointer 2)
                   most-positive-fixnum 1000000 (expt 2 70) (- (expt 2 64))
                   #\a (code-char 955) 1.5f0 2.5d0 3/4
                   (java:jnew "java.lang.Object") (java:jnew "java.lang.StringBuilder")))
    (let ((r (make-atomic-reference))
          (name (format nil "~S" v)))
      (ok (eq v (setf (atomic-reference-value r) v)) (format nil "set ~A" name))
      (ok (eq v (atomic-reference-value r)) (format nil "get ~A" name))
      (ok (atomic-reference-compare-and-set r v :next) (format nil "CAS from ~A" name))
      (ok (atomic-reference-compare-and-set r :next v) (format nil "CAS to ~A" name))
      (ok (eq v (atomic-reference-value r)) (format nil "get after CAS ~A" name))
      (ng (atomic-reference-compare-and-set r :other 1) (format nil "CAS miss ~A" name))
      (ok (eq v (atomic-reference-update r #'identity)) (format nil "update ~A" name))
      (ok (eq v (atomic-reference-value r)) (format nil "get after update ~A" name))
      (ok (eq v (atomic-reference-swap r nil)) (format nil "swap ~A" name))))
  ;; a Java object compares by EQ of the Lisp wrapper
  (let* ((o (java:jnew "java.lang.Object"))
         (r (make-atomic-reference :value o)))
    (ng (atomic-reference-compare-and-set r (java:jnew "java.lang.Object") 1) "other Java object")
    (ok (eq o (atomic-reference-value r)))))
