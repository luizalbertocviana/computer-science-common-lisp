(in-package :cs)

(defun mirror-tree (tree)
  (tree-fold (lambda (key left right) (bnode key right left)) nil tree))

(defun bst-from-preorder (keys)
  (let ((rest keys))
    (labels ((build (low high)
               (and rest
                    (or (null low) (< low (first rest)))
                    (or (null high) (< (first rest) high))
                    (let* ((key (pop rest))
                           (left (build low key)))
                      (bnode key left (build key high))))))
      (prog1 (build nil nil)
        (when rest
          (error 'traversal-mismatch :reason "not a search tree preorder"))))))

(defun bst-descending-cursor (tree)
  "Like BST-CURSOR, from the largest key down; NIL when exhausted."
  (let ((stack '()))
    (labels ((descend (node)
               (loop while node
                     do (push node stack)
                        (setf node (bnode-right node)))))
      (descend tree)
      (lambda ()
        (and stack
             (let ((node (pop stack)))
               (descend (bnode-left node))
               (bnode-key node)))))))

(defun bst-pair-with-sum (tree target)
  "Two different keys adding to TARGET, smaller first, or NIL."
  (let* ((up (bst-cursor tree))
         (down (bst-descending-cursor tree))
         (low (funcall up))
         (high (funcall down)))
    (loop while (and low high (< low high))
          do (let ((sum (+ low high)))
               (cond ((< sum target) (setf low (funcall up)))
                     ((> sum target) (setf high (funcall down)))
                     (t (return (list low high))))))))

(defun map-morris-preorder (function root)
  (let ((node root)
        (reporting t))
    (labels ((visit (x)
               (when reporting (funcall function (mnode-key x))))
             (run ()
               (loop while node
                     do (let ((current node)
                              (left (mnode-left node)))
                          (if (null left)
                              (progn (setf node (mnode-right current))
                                     (visit current))
                              (let ((p left))
                                (loop while (and (mnode-right p)
                                                 (not (eq (mnode-right p) current)))
                                      do (setf p (mnode-right p)))
                                (cond ((mnode-right p)
                                       (setf (mnode-right p) nil
                                             node (mnode-right current)))
                                      (t
                                       (setf (mnode-right p) current
                                             node left)
                                       (visit current)))))))))
      (unwind-protect (run)
        (setf reporting nil)
        (run))))
  nil)

(deftest test-solutions-63
  (dolist (tree (all-small-bsts 7))
    (let ((pre (traversal-model :pre tree))
          (keys (traversal-model :in tree)))
      (check (equal (traversal-model :pre (mirror-tree tree))
                    (reverse (traversal-model :post tree))))
      (check (equalp (bst-from-preorder pre) tree))
      (let ((copy (mutable-copy tree))
            (seen '()))
        (map-morris-preorder (lambda (k) (push k seen)) copy)
        (check (equal (reverse seen) pre))
        (check (equalp copy (mutable-copy tree))))
      (loop for target from 0 to 15
            do (let ((pair (bst-pair-with-sum tree target))
                     (exists (loop for x in keys
                                   thereis (loop for y in keys
                                                 thereis (and (< x y) (= (+ x y) target))))))
                 (check (if exists
                            (and pair
                                 (< (first pair) (second pair))
                                 (= (+ (first pair) (second pair)) target)
                                 (member (first pair) keys)
                                 (member (second pair) keys))
                            (null pair)))))))
  (check (equal (mismatch-reason (lambda () (bst-from-preorder '(2 3 1))))
                "not a search tree preorder"))
  ;; Early exit from the preorder walk restores the tree too.
  (let* ((tree (bst-from-list '(5 3 8 1 4 9)))
         (copy (mutable-copy tree)))
    (catch 'stop
      (map-morris-preorder (lambda (k) (when (= k 1) (throw 'stop nil))) copy))
    (check (equalp copy (mutable-copy tree)))))
