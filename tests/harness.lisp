(in-package #:atomic-protocol/tests)

;;; N threads x M operations, started together. Thread bodies never call
;;; COMPILE (ECL: bordeaux-threads#140).

(defparameter *threads* 4)
(defparameter *operations* #+abcl 5000 #-abcl 20000)

(defun run-threads (function &key (threads *threads*))
  "Call (FUNCALL FUNCTION index) on THREADS threads at once. → their values, in index order"
  (let* ((go (make-atomic-flag))
         (workers
           (loop for i below threads
                 collect (let ((i i))
                           (bt2:make-thread
                            (lambda ()
                              (loop until (atomic-flag-value go) do (bt2:thread-yield))
                              (funcall function i))
                            :name (format nil "atomic test ~D" i))))))
    (atomic-flag-test-and-set go)
    (mapcar #'bt2:join-thread workers)))

(defun expected-implementation ()
  #+atomic-protocol-locks :locks
  #-atomic-protocol-locks
  (or #+(and sbcl 64-bit) :sbcl #+ccl :ccl #+ecl :ecl #+abcl :abcl :locks))

;;; A racy counter: read, yield, write. Used to check that the harness can see
;;; lost updates at all.
(defun racy-incf (cell)
  (let ((old (car cell)))
    (bt2:thread-yield)
    (setf (car cell) (1+ old))))
