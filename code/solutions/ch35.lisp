(in-package :cs)

(defun doubling-exponent (cost n)
  (log (/ (funcall cost (* 2 n)) (float (funcall cost n) 1d0)) 2))

(deftest test-solution-35-3
  (check (< 3 (doubling-exponent #'count-triples 100) 31/10))
  (check (> (doubling-exponent #'count-triples 20) (doubling-exponent #'count-triples 100))))
