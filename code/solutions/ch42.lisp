(in-package :cs)

(defun sorted-subset-p (a b)
  (null (sorted-difference a b)))

(defun all-subset-masks (set)
  (loop with out = '()
        for s = set then (logand (1- s) set)
        do (push s out)
        until (zerop s)
        finally (return out)))

(defun gallop-intersection (small large)
  (loop for x across small
        when (binary-search large x) collect x))

(deftest test-solutions-42
  (check (sorted-subset-p '(2 4) '(1 2 3 4)))
  (check (not (sorted-subset-p '(2 5) '(1 2 3 4))))
  (let ((masks (all-subset-masks #b10110)))
    (check (= (length masks) 8))
    (check (= (length (remove-duplicates masks)) 8))
    (check (every (lambda (m) (zerop (logandc2 m #b10110))) masks)))
  (check (equal (gallop-intersection (vector 3 500 999)
                                     (coerce (loop for i below 1000 by 3 collect i) 'vector))
                '(3 999))))
