(defsystem "atomic-protocol"
  :version "0.2.0"
  :description "Portable atomic references, counters, flags and CAS for cl-stack: lock-free on SBCL, CCL, ECL and ABCL"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; bordeaux-threads only for the lock fallback (any other Lisp)
  :depends-on ((:feature (:or :atomic-protocol-locks
                              (:not (:or (:and :sbcl :64-bit) :ccl :ecl :abcl)))
                         "bordeaux-threads"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "common")
               (:module "impl"
                :components
                ((:file "sbcl" :if-feature (:and :sbcl :64-bit (:not :atomic-protocol-locks)))
                 (:file "ccl" :if-feature (:and :ccl (:not :atomic-protocol-locks)))
                 (:file "ecl" :if-feature (:and :ecl (:not :atomic-protocol-locks)))
                 (:file "abcl" :if-feature (:and :abcl (:not :atomic-protocol-locks)))
                 (:file "locks" :if-feature (:or :atomic-protocol-locks
                                                 (:not (:or (:and :sbcl :64-bit)
                                                            :ccl :ecl :abcl))))))
               (:file "api")
               (:file "places")
               (:file "stack"))
  :in-order-to ((test-op (test-op "atomic-protocol/tests"))))

(defsystem "atomic-protocol/tests"
  :depends-on ("atomic-protocol" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "bordeaux-threads")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "harness")
               (:file "single-thread-test")
               (:file "contention-test")
               (:file "places-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "Tests failed: ~A" (component-name c)))))
