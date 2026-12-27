(in-package :cs)

(defun undirected-cycle-p (n edges)
  (let ((d (make-dsu n)))
    (loop for (a b) in edges
          thereis (not (dsu-union d a b)))))

(defun largest-after-each-union (n pairs)
  (let ((d (make-dsu n))
        (largest (min n 1)))
    (loop for (a b) in pairs
          do (when (dsu-union d a b)
               (setf largest (max largest (svref (dsu-size d) (dsu-find d a)))))
          collect largest)))

(deftest test-solutions-49
  (check (not (undirected-cycle-p 4 '((0 1) (1 2) (2 3)))))
  (check (undirected-cycle-p 4 '((0 1) (1 2) (2 0))))
  (check (equal (largest-after-each-union 6 '((0 1) (2 3) (3 4) (0 1) (1 4)))
                '(2 2 3 3 5))))
