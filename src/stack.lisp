(in-package #:atomic-protocol)

;;; A lock-free stack (Treiber) on a reference holding a list. Safe from any
;;; thread, finalizers included. Every push conses a fresh cell, so a popped
;;; cell never comes back (no ABA).

(defun atomic-push (item reference)
  "Push ITEM on the list in REFERENCE. → the new list"
  (declare (type atomic-reference reference))
  (let ((cell (cons item nil)))
    (loop (let ((old (%cell-get reference)))
            (setf (cdr cell) old)
            (when (%cell-cas reference old cell)
              (return cell))))))

(defun atomic-pop (reference)
  "Pop the first item of the list in REFERENCE.
→ (values item T), or (values NIL NIL) when the list is empty"
  (declare (type atomic-reference reference))
  (loop (let ((old (%cell-get reference)))
          (when (null old)
            (return (values nil nil)))
          (when (%cell-cas reference old (cdr old))
            (return (values (car old) t))))))

(defun atomic-pop-all (reference)
  "Empty the list in REFERENCE. → its items, newest first"
  (declare (type atomic-reference reference))
  (%cell-swap reference '()))
