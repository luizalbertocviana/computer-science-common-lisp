(in-package :cs)

(defun evaluate-postfix (tokens)
  (let ((stack '()))
    (dolist (token tokens)
      (if (numberp token)
          (push token stack)
          (let ((b (pop stack))
                (a (pop stack)))
            (assert (and a b))
            (push (ecase token (+ (+ a b)) (- (- a b)) (* (* a b))) stack))))
    (assert (= (length stack) 1))
    (first stack)))

(defun min-push (x stack)
  (cons (cons x (if stack (min x (cdr (first stack))) x)) stack))

(deftest test-solutions-40
  (check (= (evaluate-postfix '(2 3 4 * + 5 -)) 9))
  (check (handler-case (progn (evaluate-postfix '(1 +)) nil) (error () t)))
  (let ((stack '())
        (values '(5 7 3 9 1)))
    (loop for x in values
          for n from 1
          do (setf stack (min-push x stack))
             (check (= (cdr (first stack)) (reduce #'min (subseq values 0 n)))))
    (check (= (cdr (second stack)) 3))))
