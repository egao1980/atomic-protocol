(in-package #:atomic-protocol)

;;; CAS on places, where the Lisp has it natively. Optional layer: the objects
;;; in api.lisp work everywhere.

(defun atomic-place-supported-p (kind)
  "True when CAS supports places of KIND here: :CAR, :CDR, :SVREF,
:SYMBOL-VALUE (special variables too) or :STRUCT-SLOT."
  (and (member kind (%place-kinds)) t))

(defparameter *non-cas-operators*
  '(aref row-major-aref gethash slot-value getf get nth elt char schar bit sbit
    fill-pointer symbol-plist)
  "Place operators CAS never takes.")

(defun %classify-place (place env)
  "→ (values kind operator argument-forms) for PLACE after macroexpansion."
  (let ((p (macroexpand place env)))
    (flet ((args (n kind op)
             (if (= (length (rest p)) n)
                 (values kind op (rest p))
                 (values :other nil nil))))
      (cond ((and (symbolp p) p (not (keywordp p)) (not (eq p t)))
             (values :symbol-value p '()))
            ((not (and (consp p) (symbolp (first p))))
             (values :other nil nil))
            (t (case (first p)
                 ((car first) (args 1 :car 'car))
                 ((cdr rest) (args 1 :cdr 'cdr))
                 (svref (args 2 :svref 'svref))
                 (symbol-value (args 1 :symbol-value 'symbol-value))
                 (t (if (and (not (member (first p) *non-cas-operators*))
                             (= (length (rest p)) 1)
                             (%struct-slot-place-p p env))
                        (values :struct-slot (first p) (rest p))
                        (values :other nil nil)))))))))

(defmacro cas (place old new &environment env)
  "Store NEW in PLACE if its value is EQ to OLD, atomically. → T if stored.
PLACE is (car x), (cdr x), (svref v i), (symbol-value s), a special variable
or a defstruct slot accessor, where ATOMIC-PLACE-SUPPORTED-P says so for this
Lisp. Signals UNSUPPORTED-PLACE at expansion time otherwise."
  (multiple-value-bind (kind operator arguments) (%classify-place place env)
    (unless (atomic-place-supported-p kind)
      (error 'unsupported-place :form place :kind kind
                                :implementation (%implementation)))
    ;; left to right: place arguments, OLD, NEW
    (let ((temps (loop repeat (length arguments) collect (gensym "ARG")))
          (o (gensym "OLD"))
          (n (gensym "NEW")))
      `(let* (,@(mapcar #'list temps arguments)
              (,o ,old)
              (,n ,new))
         ,(%cas-form kind (if arguments (cons operator temps) operator) o n)))))
