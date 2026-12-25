(in-package :cs)

(deftest test-solution-31-2
  (let ((table (tabulate-recurrence 500 (lambda (table n)
                                          (+ (aref table (1- n)) (* 2 n))))))
    (loop for n from 0 to 500
          do (check (= (aref table n) (* n (1+ n)))))))
