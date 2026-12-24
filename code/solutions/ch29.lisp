(in-package :cs)

(deftest test-solution-29-3
  (loop for n from 0 to 3000
        do (check (= (loop for i = 1 then (* 2 i) while (<= i n) count t)
                     (integer-length n)))))
