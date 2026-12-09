(in-package :cs)

(defun expression-free-variables (expression)
  "The variables of EXPRESSION, in order of first appearance."
  (cond ((numberp expression) '())
        ((symbolp expression) (list expression))
        (t (remove-duplicates
            (loop for e in (rest expression) append (expression-free-variables e))
            :from-end t))))

(deftest test-solution-1-4
  (check (equal (expression-free-variables '(+ (* x y) (expt x 2))) '(x y)))
  (check (null (expression-free-variables '(+ 1 2))))
  (check (equal (expression-free-variables 'z) '(z))))
