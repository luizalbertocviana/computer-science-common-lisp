(in-package :cs)

(deftest test-solution-27-1
  (dotimes (b 30)
    (multiple-value-bind (register steps)
        (ram-run '(top (:jump-zero b end) (:add a 1) (:sub b 1) (:jump top) end (:halt))
                 (list (cons 'a 5) (cons 'b b)))
      (check (= (funcall register 'a) (+ 5 b)))
      (check (= steps (+ (* 4 b) 2))))))
(defparameter *ram-divide*
  '((:set q 0)
    top (:set v b)
    (:sub v a)
    (:jump-zero v take)
    (:halt)
    take (:sub a b)
    (:add q 1)
    (:jump top)))

(deftest test-solution-27-3
  (dotimes (a 40)
    (loop for b from 1 to 9
          do (multiple-value-bind (register steps status)
                 (ram-run *ram-divide* (list (cons 'a a) (cons 'b b)))
               (declare (ignore steps))
               (check (eq status :halted))
               (check (= (funcall register 'q) (floor a b))))))
  (check (eq (nth-value 2 (ram-run *ram-divide* '((a . 3) (b . 0)) :fuel 500))
             :out-of-fuel)))
