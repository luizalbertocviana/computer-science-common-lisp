(in-package :cs)

(defun reservoir-one (list rng)
  (let ((chosen nil))
    (loop for x in list
          for i from 1
          when (zerop (random-below rng i)) do (setf chosen x))
    chosen))

(deftest test-solution-33-3
  (loop for n from 1 to 30
        do (loop for i from 1 to n
                 do (check (= (* (/ 1 i) (loop with p = 1
                                               for j from (1+ i) to n
                                               do (setf p (* p (/ (1- j) j)))
                                               finally (return p)))
                              (/ 1 n)))))
  (let ((rng (make-rng 5)))
    (dotimes (trial 50)
      (check (member (reservoir-one '(a b c) rng) '(a b c))))))
