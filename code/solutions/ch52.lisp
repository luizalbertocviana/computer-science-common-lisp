(in-package :cs)

(defun gr-csr (adjacency)
  "(values offsets targets): neighbours of u are targets[offsets[u], offsets[u+1])."
  (let ((offsets (make-array (1+ (length adjacency)) :initial-element 0)))
    (dotimes (u (length adjacency))
      (setf (svref offsets (1+ u)) (+ (svref offsets u) (length (svref adjacency u)))))
    (values offsets (coerce (loop for l across adjacency append l) 'vector))))

(defun count-triangles (adjacency)
  (let ((masks (map 'vector #'bitset adjacency)))
    (loop for (u v) in (gr-edges adjacency)
          sum (logcount (ash (logand (svref masks u) (svref masks v)) (- (1+ v)))))))

(deftest test-solutions-52
  (multiple-value-bind (offsets targets) (gr-csr (gr-from-edges 3 '((0 1) (0 2))))
    (check (equalp offsets #(0 2 3 4)))
    (check (equalp targets #(1 2 0 0))))
  (check (= (count-triangles (gr-from-edges 4 '((0 1) (0 2) (0 3) (1 2) (1 3) (2 3)))) 4))
  (check (= (count-triangles (gr-from-edges 4 '((0 1) (1 2) (2 3) (3 0)))) 0)))
