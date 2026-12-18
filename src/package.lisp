(defpackage #:atomic-protocol
  (:use #:cl)
  (:nicknames #:stack-atomic)
  (:export
   ;; implementation
   #:atomic-implementation
   #:memory-barrier
   ;; references
   #:atomic-reference
   #:make-atomic-reference
   #:atomic-reference-p
   #:atomic-reference-value
   #:atomic-reference-compare-and-set
   #:atomic-reference-swap
   #:atomic-reference-update
   ;; integers
   #:atomic-integer
   #:make-atomic-integer
   #:atomic-integer-p
   #:atomic-integer-value
   #:atomic-integer-compare-and-set
   #:atomic-integer-swap
   #:atomic-integer-incf
   #:atomic-integer-decf
   ;; flags
   #:atomic-flag
   #:make-atomic-flag
   #:atomic-flag-p
   #:atomic-flag-value
   #:atomic-flag-test-and-set
   #:atomic-flag-clear
   ;; lists on a reference
   #:atomic-push
   #:atomic-pop
   #:atomic-pop-all
   ;; places
   #:cas
   #:atomic-place-supported-p
   ;; conditions
   #:atomic-error
   #:unsupported-place
   #:unsupported-place-form
   #:unsupported-place-kind
   #:unsupported-place-implementation))
