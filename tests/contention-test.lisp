(in-package #:atomic-protocol/tests)

(deftest harness-sees-lost-updates
  ;; the same harness with a racy counter loses updates; else it proves nothing
  (if (eq (atomic-implementation) :locks)
      (skip "lock fallback")
      (let ((cell (list 0)))
        (run-threads (lambda (i)
                       (declare (ignore i))
                       (dotimes (k *operations*) (racy-incf cell))))
        (ok (< (car cell) (* *threads* *operations*))
            (format nil "racy counter lost ~D updates"
                    (- (* *threads* *operations*) (car cell)))))))

(deftest counter-incf-decf-exact
  (let ((i (make-atomic-integer)))
    (run-threads (lambda (n)
                   (dotimes (k *operations*)
                     (if (evenp n) (atomic-integer-incf i 3) (atomic-integer-decf i)))))
    (ok (= (atomic-integer-value i)
           (* (/ *threads* 2) *operations* (- 3 1))))))

(deftest counter-cas-loop-exact
  (let ((i (make-atomic-integer)))
    (run-threads (lambda (n)
                   (declare (ignore n))
                   (dotimes (k *operations*)
                     (loop for old = (atomic-integer-value i)
                           until (atomic-integer-compare-and-set i old (1+ old))))))
    (ok (= (atomic-integer-value i) (* *threads* *operations*)))))

(deftest reference-update-exact
  (let ((r (make-atomic-reference :value 0))
        (calls (make-atomic-integer)))
    (run-threads (lambda (n)
                   (declare (ignore n))
                   (dotimes (k *operations*)
                     (atomic-reference-update
                      r (lambda (x) (atomic-integer-incf calls) (1+ x))))))
    (ok (= (atomic-reference-value r) (* *threads* *operations*)))
    (ok (>= (atomic-integer-value calls) (* *threads* *operations*))
        (format nil "~D retries" (- (atomic-integer-value calls)
                                    (* *threads* *operations*))))))

(deftest reference-swap-loses-nothing
  ;; each thread swaps in its own items; every item comes out once
  (let* ((r (make-atomic-reference :value :start))
         (outs (run-threads (lambda (n)
                              (loop for k below *operations*
                                    collect (atomic-reference-swap r (cons n k))))))
         (seen (make-hash-table :test 'equal)))
    (dolist (v (cons (atomic-reference-value r) (reduce #'append outs)))
      (setf (gethash v seen) (1+ (gethash v seen 0))))
    (ok (= (hash-table-count seen) (1+ (* *threads* *operations*))))
    (ok (loop for c being the hash-values of seen always (= c 1)))))

(deftest push-pop-all-loses-nothing
  (let* ((r (make-atomic-reference))
         (drained (make-atomic-reference))
         (producers-done (make-atomic-integer))
         (producers (1- *threads*)))
    (run-threads
     (lambda (n)
       (if (zerop n)
           ;; consumer: drain until the producers are done, then once more
           (loop for done = (= (atomic-integer-value producers-done) producers)
                 do (dolist (x (atomic-pop-all r)) (atomic-push x drained))
                 until done)
           (progn
             (dotimes (k *operations*) (atomic-push (cons n k) r))
             (atomic-integer-incf producers-done)))))
    (let ((items (atomic-reference-value drained))
          (seen (make-hash-table :test 'equal)))
      (dolist (x items) (incf (gethash x seen 0)))
      (ok (= (length items) (* producers *operations*)) "nothing lost")
      (ok (= (hash-table-count seen) (length items)) "nothing duplicated")
      (ok (null (atomic-reference-value r))))))

(deftest concurrent-pop-loses-nothing
  (let* ((total (* *threads* *operations*))
         (r (make-atomic-reference :value (loop for k below total collect k)))
         (outs (run-threads (lambda (n)
                              (declare (ignore n))
                              (let ((got '()))
                                (loop (multiple-value-bind (x present) (atomic-pop r)
                                        (unless present (return got))
                                        (push x got)))))))
         (all (reduce #'append outs)))
    (ok (= (length all) total) "nothing lost or duplicated")
    (ok (equal (sort all #'<) (loop for k below total collect k)))))

(deftest flag-one-winner
  (let* ((f (make-atomic-flag))
         (results (run-threads (lambda (n)
                                 (declare (ignore n))
                                 (atomic-flag-test-and-set f)))))
    (ok (= 1 (count nil results)) "exactly one thread set it")))

(deftest pushed-items-arrive-whole
  ;; a consumer on another core must see each pushed cons whole: ECL's
  ;; mp:compare-and-swap is relaxed, so without fences arm64 shows stale
  ;; car / cdr (garbage items, lost or extra ones). The consumer is a tight
  ;; loop: it must read the head right after each push.
  (let ((producers 8)
        (per (* 10 *operations*))
        (rounds 8)
        (bad 0)
        (counts '()))
    (dotimes (round rounds)
      (let ((r (make-atomic-reference))
            (seen (make-array producers :initial-element 0))
            (producers-done (make-atomic-integer)))
        (flet ((take ()
                 (dolist (it (atomic-pop-all r))
                   (let ((n (and (consp it) (eq (car it) :item)
                                   (consp (cdr it)) (cadr it))))
                     (if (and (typep n 'fixnum) (< -1 n producers))
                         (incf (svref seen n))
                         (incf bad))))))
          (run-threads
           (lambda (n)
             (if (zerop n)
                 (loop for done = (= (atomic-integer-value producers-done) producers)
                       do (take)
                       until done)
                 (progn
                   ;; fresh conses and a string per item: GC pressure, freed
                   ;; memory gets reused
                   (dotimes (k per)
                     (atomic-push (list :item (1- n) (make-string 3)) r))
                   (atomic-integer-incf producers-done))))
           :threads (1+ producers)))
        (push (coerce seen 'list) counts)))
    (ok (zerop bad) (format nil "~D garbage items in ~D rounds" bad rounds))
    (ok (every (lambda (round) (every (lambda (c) (= c per)) round)) counts)
        "each producer's items all arrived, once")))
