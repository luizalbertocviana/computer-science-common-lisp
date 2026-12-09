(in-package :cs)

(deftest test-solution-3-1
  (check (for-all ((n (gen-integer 0 1000)))
           (= (loop for i from 1 to n sum i) (/ (* n (1+ n)) 2)))))

(defvar *fib-calls* 0)
(defun fib-counted (n)
  (incf *fib-calls*)
  (if (< n 2) n (+ (fib-counted (- n 1)) (fib-counted (- n 2)))))

(deftest test-solution-3-7
  (check (loop for n from 0 to 15
               always (progn (setf *fib-calls* 0)
                             (fib-counted n)
                             (= *fib-calls* (1- (* 2 (fib-doubling (1+ n)))))))))
