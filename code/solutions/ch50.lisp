(in-package :cs)

(defun count-inversions-fenwick (permutation)
  "PERMUTATION is a list of the integers 0..n-1."
  (let ((tree (make-fenwick (length permutation))))
    (loop for x in permutation
          for seen from 0
          sum (- seen (fenwick-prefix tree (1+ x)))
          do (fenwick-add tree x 1))))

(defun block-leaf (x)
  (let ((p (max x 0)))
    (list x p p p)))

(defun block-combine (a b)
  (destructuring-bind (ta pa sa ba) a
    (destructuring-bind (tb pb sb bb) b
      (list (+ ta tb) (max pa (+ ta pb)) (max sb (+ tb sa)) (max ba bb (+ sa pb))))))

(deftest test-solutions-50
  (dolist (p (all-orderings '(0 1 2 3 4 5)))
    (check (= (count-inversions-fenwick p)
              (loop for tail on p sum (count-if (lambda (y) (< y (car tail))) (cdr tail))))))
  (let* ((values (list 2 -5 3 4 -1 2 -9 1))
         (tree (make-segtree (mapcar #'block-leaf values) #'block-combine '(0 0 0 0))))
    (check (= (fourth (segtree-query tree 0 8)) 8))
    (segtree-set tree 1 (block-leaf 5))
    (check (= (fourth (segtree-query tree 0 8)) 15))))
