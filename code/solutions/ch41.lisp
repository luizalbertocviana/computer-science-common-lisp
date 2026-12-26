(in-package :cs)

(deftest test-solution-41-2
  (let ((table (make-probe-table :hash (constantly 0))))
    (probe-put table 'a 1)
    (probe-put table 'b 2)
    ;; The wrong way: just empty the home slot.
    (setf (svref (probe-table-slots table) 0) nil)
    (check (not (nth-value 1 (probe-get table 'b))))))

(defun birthday-threshold (m)
  "Least n for which n uniform keys in M slots collide with probability over 1/2."
  (loop with distinct = 1
        for n from 1
        do (setf distinct (* distinct (/ (- m (1- n)) m)))
        when (< distinct 1/2) return n))

(deftest test-solution-41-3
  (check (= (birthday-threshold 365) 23)))
