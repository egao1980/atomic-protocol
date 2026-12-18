(in-package #:atomic-protocol/tests)

(defparameter *all-kinds* '(:car :cdr :svref :symbol-value :struct-slot))

(deftest place-capabilities
  (let ((expected (if (member (atomic-implementation) '(:sbcl :ccl :ecl))
                      *all-kinds*
                      '())))
    (dolist (k *all-kinds*)
      (ok (eq (and (member k expected) t) (atomic-place-supported-p k))
          (format nil "~S on ~S" k (atomic-implementation))))
    (ng (atomic-place-supported-p :other) "CHANGED :other is never supported")))

(deftest unsupported-place-error
  ;; never a CAS place, on any Lisp
  (let ((c (handler-case (macroexpand-1 '(cas (gethash :k table) nil t))
             (unsupported-place (c) c))))
    (ok (typep c 'unsupported-place))
    (ok (eq :other (unsupported-place-kind c)))
    (ok (eq (atomic-implementation) (unsupported-place-implementation c)))
    (ok (search (lisp-implementation-type) (princ-to-string c)) "names the Lisp"))
  (ok (signals (macroexpand-1 '(cas (aref v 0) 1 2)) 'unsupported-place))
  (ok (signals (macroexpand-1 '(cas (car a b) 1 2)) 'unsupported-place))
  (if (atomic-place-supported-p :car)
      (ok (macroexpand-1 '(cas (car x) 1 2)))
      (ok (signals (macroexpand-1 '(cas (car x) 1 2)) 'unsupported-place))))

(deftest one-argument-non-accessor-is-unsupported
  ;; #7: only a defstruct slot accessor counts as :struct-slot
  (dolist (place '((cadr x) (my-reader obj) (length x) (no-such-function x)))
    (let ((c (handler-case (macroexpand-1 `(cas ,place 2 3))
               (unsupported-place (c) c))))
      (ok (typep c 'unsupported-place) (format nil "~S signals UNSUPPORTED-PLACE" place))
      (ok (and (typep c 'unsupported-place) (eq :other (unsupported-place-kind c)))
          (format nil "~S is :OTHER" place))))
  (when (atomic-place-supported-p :struct-slot)
    (ok (macroexpand-1 '(cas (probe-slot p) 1 2)) "a defstruct accessor still expands")))

#+(and (or (and sbcl 64-bit) ccl ecl) (not atomic-protocol-locks))
(progn
  (defvar *place-var* 0)

  (deftest cas-places
    (let ((c (cons 1 2)) (v (vector :a :b)) (p (make-probe :slot 'x)))
      (ok (cas (car c) 1 10))
      (ng (cas (car c) 1 11))
      (ok (cas (first c) 10 12))
      (ok (cas (cdr c) 2 20))
      (ng (cas (rest c) 2 21))
      (ok (equal '(12 . 20) c))
      (ok (cas (svref v 1) :b :c))
      (ng (cas (svref v 1) :b :d))
      (ok (equalp #(:a :c) v))
      (ok (cas (probe-slot p) 'x 'y))
      (ng (cas (probe-slot p) 'x 'z))
      (ok (eq 'y (probe-slot p)))
      (setf *place-var* 0)
      (ok (cas *place-var* 0 1))
      (ng (cas *place-var* 0 2))
      (ok (cas (symbol-value '*place-var*) 1 3))
      (ok (= 3 *place-var*))))

  (deftest cas-evaluation-order
    (let ((log '()) (v (vector 0)))
      (ok (cas (svref (progn (push :v log) v) (progn (push :i log) 0))
               (progn (push :old log) 0)
               (progn (push :new log) 1)))
      (ok (equal '(:v :i :old :new) (reverse log)))))

  (deftest cas-place-contention
    (let ((c (list 0)))
      (run-threads (lambda (n)
                     (declare (ignore n))
                     (dotimes (k *operations*)
                       (loop for old = (car c)
                             until (cas (car c) old (1+ old))))))
      (ok (= (car c) (* *threads* *operations*))))))
