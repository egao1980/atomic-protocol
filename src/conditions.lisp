(in-package #:atomic-protocol)

(define-condition atomic-error (error)
  ()
  (:documentation "Root of the conditions atomic-protocol signals."))

(define-condition unsupported-place (atomic-error program-error)
  ((form :initarg :form :reader unsupported-place-form
         :documentation "The place form given to CAS.")
   (kind :initarg :kind :reader unsupported-place-kind
         :documentation "Its kind: :car :cdr :svref :symbol-value :struct-slot or :other.")
   (implementation :initarg :implementation :reader unsupported-place-implementation
                   :documentation "ATOMIC-IMPLEMENTATION's keyword."))
  (:report (lambda (c s)
             (format s "atomic-protocol: CAS on ~(~A~) places such as ~S is not supported on ~A (~S). ~
                        Use an ATOMIC-REFERENCE, which works everywhere."
                     (unsupported-place-kind c) (unsupported-place-form c)
                     (lisp-implementation-type) (unsupported-place-implementation c))))
  (:documentation "Signalled while expanding CAS when this Lisp has no native CAS for the place."))
