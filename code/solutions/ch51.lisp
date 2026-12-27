(in-package :cs)

(defun skip-range (s low high)
  (loop for x = (svref (skip-node-next (svref (skip-predecessors s low) 0)) 0)
          then (svref (skip-node-next x) 0)
        while (and x (<= (skip-node-key x) high))
        collect (skip-node-key x)))

(deftest test-solution-51
  (let ((s (make-skip-list (make-rng 1))))
    (dolist (k '(8 3 11 5 1)) (skip-insert s k))
    (check (equal (skip-range s 3 8) '(3 5 8)))
    (check (null (skip-range s 12 20)))))
