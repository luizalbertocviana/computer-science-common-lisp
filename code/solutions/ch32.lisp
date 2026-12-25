(in-package :cs)

(defun constant-growth-moves (n step)
  (let ((table (make-dtable)))
    (loop for i from 0 below n
          sum (let ((moved (if (= i (dtable-capacity table))
                               (dtable-resize table (+ i step))
                               0)))
                (setf (svref (dtable-store table) i) i)
                (incf (dtable-size table))
                moved))))

(deftest test-solution-32-2
  (loop for n from 8 to 800 by 8
        do (check (= (constant-growth-moves n 8) (/ (* n (- n 8)) 16)))))
