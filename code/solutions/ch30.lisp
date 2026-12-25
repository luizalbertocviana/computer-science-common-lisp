(in-package :cs)

(defun maximum-updates (list)
  (let ((best nil)
        (count 0))
    (dolist (x list count)
      (when (or (null best) (> x best))
        (setf best x)
        (incf count)))))

(deftest test-solution-30-2
  (loop for n from 1 to 7
        do (check (= (nth-value 1 (cost-summary #'maximum-updates
                                                (all-orderings (iota-list n))))
                     (harmonic-number n)))))
(deftest test-solution-30-4
  (loop for n from 1 to 7
        do (check (= (count (binomial n 2) (all-orderings (iota-list n))
                            :key #'quicksort-comparisons)
                     (expt 2 (1- n))))))
