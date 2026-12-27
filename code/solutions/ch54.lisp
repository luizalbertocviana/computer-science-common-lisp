(in-package :cs)

(defun hnode-size (node)
  (cond ((null node) 0)
        ((hleaf-p node) (length (hleaf-entries node)))
        (t (loop for child across (hbranch-children node) sum (hnode-size child)))))

(deftest test-solutions-54
  (check (= (hamt-position #b10110 4) 2))
  (let ((map (make-hamt :hash (lambda (k) (mod k 50)))))
    (dotimes (i 200) (setf map (hamt-put map i i)))
    (check (= (hnode-size (hamt-root map)) 200))))
