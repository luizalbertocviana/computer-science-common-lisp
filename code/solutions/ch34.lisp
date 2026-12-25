(in-package :cs)

(defun merge-count (a b)
  (let ((count 0))
    (loop while (and a b)
          do (incf count)
             (if (< (first a) (first b)) (pop a) (pop b)))
    count))

(deftest test-solution-34-2
  (loop for n from 1 to 100
        do (check (= (merge-count (loop for i below n collect (* 2 i))
                                  (loop for i below n collect (1+ (* 2 i))))
                     (1- (* 2 n))))))
