(in-package :cs)

(defun make-clearing-set-subject ()
  "Wrong: :REMOVE empties the whole set."
  (let ((items '()))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:add (pushnew x items) nil)
          (:remove (setf items '()) nil)
          (:member (and (member x items) t))
          (:size (length items)))))))

(deftest test-solution-37-2
  (flet ((fails-p (operations)
           (first-disagreement operations #'make-clearing-set-subject #'set-model-step '())))
    (let ((small (shrink-operations
                  (random-operations (make-rng 2) 300 '(:add :remove :member :size) 4)
                  #'fails-p)))
      (check (fails-p small))
      (check (= (length small) 3)))))
