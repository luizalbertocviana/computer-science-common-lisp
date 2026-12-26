(in-package :cs)

(defun bst-predecessor (tree value)
  (let ((best nil))
    (loop while tree
          do (if (< (bnode-key tree) value)
                 (setf best (bnode-key tree)
                       tree (bnode-right tree))
                 (setf tree (bnode-left tree))))
    best))

(defun balanced-bst (v &optional (low 0) (high (length v)))
  (when (< low high)
    (let ((mid (floor (+ low high) 2)))
      (bnode (aref v mid) (balanced-bst v low mid) (balanced-bst v (1+ mid) high)))))

(defun bst-shape (tree)
  (and tree (cons (bst-shape (bnode-left tree)) (bst-shape (bnode-right tree)))))

(deftest test-solutions-44
  (let ((tree (bst-from-list '(5 2 8 1 9))))
    (check (eql (bst-predecessor tree 5) 2))
    (check (eql (bst-predecessor tree 100) 9))
    (check (null (bst-predecessor tree 1))))
  (loop for n to 40
        do (let ((tree (balanced-bst (coerce (iota-list n) 'vector))))
             (check (= (bst-height tree) (integer-length n)))
             (check (bst-valid-p tree))))
  (loop for n from 0 to 6
        do (check (= (length (remove-duplicates
                              (mapcar (lambda (o) (bst-shape (bst-from-list o)))
                                      (all-orderings (iota-list n)))
                              :test #'equal))
                     (/ (binomial (* 2 n) n) (1+ n))))))
