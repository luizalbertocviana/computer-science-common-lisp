(in-package :cs)

(defun nand (a b) (not (and a b)))

(deftest test-solution-2-3
  ;; not p = nand p p ;  and p q = nand (nand p q) (nand p q)
  (check (function-equivalent-p (lambda (p q) (declare (ignore q)) (not p))
                                (lambda (p q) (declare (ignore q)) (nand p p))
                                2))
  (check (function-equivalent-p (lambda (p q) (and p q))
                                (lambda (p q) (nand (nand p q) (nand p q)))
                                2))
  ;; or follows by De Morgan: or p q = nand (not p) (not q)
  (check (function-equivalent-p (lambda (p q) (or p q))
                                (lambda (p q) (nand (nand p p) (nand q q)))
                                2)))
