(in-package :cs)

(defun max-block-sum (list)
  (loop for x in list
        for here = x then (max x (+ here x))
        maximize here))

(deftest test-solution-38-3
  (let ((rng (make-rng 41)))
    (dotimes (trial 200)
      (let ((list (loop repeat (1+ (random-below rng 12))
                        collect (- (random-below rng 21) 10))))
        (check (= (max-block-sum list)
                  (loop for tail on list
                        maximize (loop for x in tail
                                       sum x into s
                                       maximize s))))))))
