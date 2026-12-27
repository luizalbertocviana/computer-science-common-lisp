(in-package :cs)

(defun avl-thinnest (h &optional (offset 0))
  "A sparsest AVL tree of height H with keys starting after OFFSET."
  (cond ((<= h 0) (values nil offset))
        (t (multiple-value-bind (left used) (avl-thinnest (- h 1) offset)
             (multiple-value-bind (right used2) (avl-thinnest (- h 2) (1+ used))
               (values (avl-node (1+ used) left right) used2))))))

(deftest test-solution-45-2
  (loop for h to 10
        do (multiple-value-bind (tree size) (avl-thinnest h)
             (check (avl-valid-p tree))
             (check (= (avl-depth tree) h))
             (check (= size (length (avl-keys tree)) (avl-fewest-nodes h))))))
