(in-package #:atomic-protocol)

;;; Shared by every implementation file.

(deftype int64 () '(signed-byte 64))

(declaim (inline %wrap64))
(defun %wrap64 (n)
  "N modulo 2^64 as a signed 64-bit integer (two's complement)."
  (declare (integer n))
  (let ((u (ldb (byte 64 0) n)))
    (if (logbitp 63 u) (- u #.(expt 2 64)) u)))

(defmacro %check-int64 (place)
  "CHECK-TYPE PLACE INT64. Fixnums skip it: on ABCL it costs ~190 ns."
  `(unless (typep ,place 'fixnum)
     (check-type ,place int64)))
