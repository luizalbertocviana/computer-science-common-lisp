(in-package :cs)

(defun map-bst-preorder (function tree)
  (when tree
    (funcall function (bnode-key tree))
    (map-bst-preorder function (bnode-left tree))
    (map-bst-preorder function (bnode-right tree)))
  nil)

(defun map-bst-inorder (function tree)
  (when tree
    (map-bst-inorder function (bnode-left tree))
    (funcall function (bnode-key tree))
    (map-bst-inorder function (bnode-right tree)))
  nil)

(defun map-bst-postorder (function tree)
  (when tree
    (map-bst-postorder function (bnode-left tree))
    (map-bst-postorder function (bnode-right tree))
    (funcall function (bnode-key tree)))
  nil)

(defun traversal-keys (mapper tree)
  "The keys in the order in which MAPPER visits them."
  (let ((keys '()))
    (funcall mapper (lambda (key) (push key keys)) tree)
    (nreverse keys)))

(defun shape->bst (shape)
  "A search tree with keys 1, 2, ... from a Chapter 8 tree shape: NIL or (LEFT RIGHT)."
  (let ((next 0))
    (labels ((build (s)
               (and s (let* ((left (build (first s)))
                             (key (incf next)))
                        (bnode key left (build (second s)))))))
      (build shape))))

(defun all-small-bsts (max-size)
  (loop for n from 0 to max-size
        append (mapcar #'shape->bst (binary-trees n))))

(defun traversal-model (order tree)
  "The definition of 63.4, used as the oracle."
  (and tree
       (let ((k (list (bnode-key tree)))
             (l (traversal-model order (bnode-left tree)))
             (r (traversal-model order (bnode-right tree))))
         (ecase order
           (:pre (append k l r))
           (:in (append l k r))
           (:post (append l r k))))))

(deftest test-recursive-traversals
  (let ((tree (bst-from-list '(5 3 8 1 4 9))))
    (check (equal (traversal-keys #'map-bst-preorder tree) '(5 3 1 4 8 9)))
    (check (equal (traversal-keys #'map-bst-inorder tree) '(1 3 4 5 8 9)))
    (check (equal (traversal-keys #'map-bst-postorder tree) '(1 4 3 9 8 5))))
  (let ((trees (all-small-bsts 8)))
    (check (= (length trees) 2056))
    (check (every (lambda (tree)
                    (and (equal (traversal-keys #'map-bst-preorder tree)
                                (traversal-model :pre tree))
                         (equal (traversal-keys #'map-bst-inorder tree)
                                (traversal-model :in tree))
                         (equal (traversal-keys #'map-bst-postorder tree)
                                (traversal-model :post tree))))
                  trees))
    (check (every (lambda (tree)
                    (equal (traversal-keys #'map-bst-inorder tree)
                           (loop for i from 1 to (length (bst-keys tree)) collect i)))
                  trees))))
(defun euler-tour (tree &key (before (constantly nil))
                             (between (constantly nil))
                             (after (constantly nil)))
  "Walk TREE, calling each hook with the node on the way down, between the two
subtrees, and on the way up."
  (labels ((walk (node)
             (when node
               (funcall before node)
               (walk (bnode-left node))
               (funcall between node)
               (walk (bnode-right node))
               (funcall after node))))
    (walk tree))
  nil)

(defun bst-notation (tree)
  "A parenthesized drawing: each node is written as (left key right)."
  (with-output-to-string (out)
    (euler-tour tree
                :before (lambda (node) (declare (ignore node)) (write-char #\( out))
                :between (lambda (node) (format out "~D" (bnode-key node)))
                :after (lambda (node) (declare (ignore node)) (write-char #\) out)))))

(deftest test-euler-tour
  (check (string= (bst-notation (bst-from-list '(2 1 3))) "((1)2(3))"))
  (check (string= (bst-notation (bst-from-list '(1 2))) "(1(2))"))
  (check (string= (bst-notation nil) ""))
  (let ((events '()))
    (flet ((note (tag) (lambda (node) (push (list tag (bnode-key node)) events))))
      (euler-tour (bst-from-list '(2 1))
                  :before (note :down) :between (note :middle) :after (note :up)))
    (check (equal (reverse events)
                  '((:down 2) (:down 1) (:middle 1) (:up 1) (:middle 2) (:up 2))))))
(defun tree-fold (function empty tree)
  "EMPTY for the empty tree; otherwise (FUNCTION key left-result right-result)."
  (if tree
      (funcall function
               (bnode-key tree)
               (tree-fold function empty (bnode-left tree))
               (tree-fold function empty (bnode-right tree)))
      empty))

(deftest test-tree-fold
  (check (every (lambda (tree)
                  (and (= (tree-fold (lambda (k l r) (declare (ignore k)) (1+ (max l r))) 0 tree)
                          (bst-height tree))
                       (equal (tree-fold (lambda (k l r) (append l r (list k))) '() tree)
                              (traversal-model :post tree))
                       ;; Rebuilding with the constructor is the identity.
                       (equalp (tree-fold #'bnode nil tree) tree)))
                (all-small-bsts 7))))
(defun map-bst-preorder-stack (function tree)
  "Preorder without recursion. Returns the peak stack size."
  (let ((stack (if tree (list tree) '()))
        (size (if tree 1 0))
        (peak 0))
    (loop while stack
          do (setf peak (max peak size))
             (let ((node (pop stack)))
               (decf size)
               (funcall function (bnode-key node))
               ;; Right first, so that left is on top.
               (when (bnode-right node) (push (bnode-right node) stack) (incf size))
               (when (bnode-left node) (push (bnode-left node) stack) (incf size))))
    peak))

(defun map-bst-inorder-stack (function tree)
  "In-order without recursion. Returns the peak stack size."
  (let ((stack '())
        (size 0)
        (peak 0)
        (node tree))
    (loop
      (cond (node (push node stack)
                  (setf peak (max peak (incf size))
                        node (bnode-left node)))
            (stack (let ((top (pop stack)))
                     (decf size)
                     (funcall function (bnode-key top))
                     (setf node (bnode-right top))))
            (t (return peak))))))

(defun map-bst-postorder-stack (function tree)
  "Postorder without recursion. No node may occur twice in TREE. Returns the peak stack size."
  (let ((stack '())
        (size 0)
        (peak 0)
        (node tree)
        (finished nil))                 ; the node visited last
    (loop
      (cond (node (push node stack)
                  (setf peak (max peak (incf size))
                        node (bnode-left node)))
            (stack (let ((right (bnode-right (first stack))))
                     (if (and right (not (eq right finished)))
                         (setf node right)
                         (progn (setf finished (pop stack))
                                (decf size)
                                (funcall function (bnode-key finished))))))
            (t (return peak))))))

(defun map-bst-level-order (function tree)
  "Level order, using the deque of Chapter 40. Returns the peak queue size."
  (let ((queue (make-deque))
        (peak 0))
    (when tree (deque-push-back queue tree))
    (loop while (plusp (deque-count queue))
          do (setf peak (max peak (deque-count queue)))
             (let ((node (deque-pop-front queue)))
               (funcall function (bnode-key node))
               (when (bnode-left node) (deque-push-back queue (bnode-left node)))
               (when (bnode-right node) (deque-push-back queue (bnode-right node)))))
    peak))

(defun bst-levels (tree)
  "A list of levels, each a list of keys from left to right."
  (loop for level = (if tree (list tree) '())
          then (loop for node in level
                     when (bnode-left node) collect (bnode-left node)
                     when (bnode-right node) collect (bnode-right node))
        while level
        collect (mapcar #'bnode-key level)))

(defun max-left-edges (tree)
  "The most left edges on any path down from the root."
  (if tree
      (max (if (bnode-left tree) (1+ (max-left-edges (bnode-left tree))) 0)
           (max-left-edges (bnode-right tree)))
      0))

(deftest test-iterative-traversals
  (check (every (lambda (tree)
                  (and (equal (traversal-keys #'map-bst-preorder-stack tree)
                              (traversal-model :pre tree))
                       (equal (traversal-keys #'map-bst-inorder-stack tree)
                              (traversal-model :in tree))
                       (equal (traversal-keys #'map-bst-postorder-stack tree)
                              (traversal-model :post tree))
                       (equal (traversal-keys #'map-bst-level-order tree)
                              (reduce #'append (bst-levels tree) :from-end t))))
                (all-small-bsts 8)))
  (check (equal (bst-levels (bst-from-list '(5 3 8 1 4 9))) '((5) (3 8) (1 4 9))))
  (check (null (bst-levels nil))))

(deftest test-traversal-space
  ;; An upper bound alone would accept a function that reports too little.
  (check (= (map-bst-preorder-stack (constantly nil) (bst-from-list '(5 3 8 1 4 9))) 3))
  ;; Why postorder forbids a shared node: one of the two visits to LEAF is lost.
  (let ((leaf (bnode 1 nil nil)))
    (check (equal (traversal-keys #'map-bst-postorder-stack (bnode 2 leaf leaf)) '(1 2))))
  (check (every (lambda (tree)
                  (let ((n (length (bst-keys tree)))
                        (h (bst-height tree))
                        (ignore (constantly nil)))
                    (and (<= (map-bst-preorder-stack ignore tree) h)
                         (= (map-bst-inorder-stack ignore tree)
                            (if tree (1+ (max-left-edges tree)) 0))
                         (= (map-bst-postorder-stack ignore tree) h)
                         (<= (map-bst-level-order ignore tree) (ceiling n 2)))))
                (all-small-bsts 8))))
(defun chain-bst (n side)
  "A search tree of height N leaning to SIDE (:LEFT or :RIGHT), built bottom up."
  (let ((tree nil))
    (if (eq side :right)
        (loop for key from n downto 1 do (setf tree (bnode key nil tree)))
        (loop for key from 1 to n do (setf tree (bnode key tree nil))))
    tree))

(deftest test-deep-trees
  (dolist (side '(:left :right))
    (let ((tree (chain-bst 200000 side)))
      (dolist (mapper (list #'map-bst-preorder-stack #'map-bst-inorder-stack
                            #'map-bst-postorder-stack #'map-bst-level-order))
        (let ((count 0))
          (funcall mapper (lambda (key) (declare (ignore key)) (incf count)) tree)
          (check (= count 200000)))))))
(define-do-macro do-bst-keys map-bst-inorder-stack)

(deftest test-do-bst-keys
  (let ((tree (bst-from-list '(5 3 8 1 4 9)))
        (seen '()))
    (check (null (do-bst-keys (key tree) (push key seen))))
    (check (equal (reverse seen) '(1 3 4 5 8 9)))
    (check (eql (do-bst-keys (key tree) (when (> key 3) (return key))) 4))))
(defun bst-cursor (tree)
  "A function that returns the next key in order and T, then NIL and NIL."
  (let ((stack '()))
    (labels ((descend (node)
               (loop while node
                     do (push node stack)
                        (setf node (bnode-left node)))))
      (descend tree)
      (lambda ()
        (if stack
            (let ((node (pop stack)))
              (descend (bnode-right node))
              (values (bnode-key node) t))
            (values nil nil))))))

(defun same-keys-p (a b)
  "Do search trees A and B hold the same keys? Stops at the first difference."
  (let ((next-a (bst-cursor a))
        (next-b (bst-cursor b)))
    (loop (multiple-value-bind (x more-x) (funcall next-a)
            (multiple-value-bind (y more-y) (funcall next-b)
              (cond ((not (eq more-x more-y)) (return nil))
                    ((not more-x) (return t))
                    ((/= x y) (return nil))))))))

(deftest test-bst-cursor
  (let ((next (bst-cursor (bst-from-list '(2 1)))))
    (check (equal (multiple-value-list (funcall next)) '(1 t)))
    (check (equal (multiple-value-list (funcall next)) '(2 t)))
    (check (equal (multiple-value-list (funcall next)) '(nil nil)))
    (check (equal (multiple-value-list (funcall next)) '(nil nil))))
  (check (same-keys-p (bst-from-list '(1 2 3)) (bst-from-list '(2 1 3))))
  (check (same-keys-p nil nil))
  (check (not (same-keys-p (bst-from-list '(1 2)) (bst-from-list '(1 2 3)))))
  (check (not (same-keys-p (bst-from-list '(1 2 3)) (bst-from-list '(1 2)))))
  (check (not (same-keys-p (bst-from-list '(1 2 4)) (bst-from-list '(1 3 4)))))
  (check (for-all ((xs (gen-list (gen-integer 0 6) :max-length 7))
                   (ys (gen-list (gen-integer 0 6) :max-length 7)))
           (let ((a (bst-from-list xs))
                 (b (bst-from-list ys)))
             (eq (same-keys-p a b) (equal (bst-keys a) (bst-keys b)))))))
(define-condition traversal-mismatch (error)
  ((reason :initarg :reason :reader traversal-mismatch-reason))
  (:report (lambda (condition stream)
             (format stream "No tree has this traversal: ~A"
                     (traversal-mismatch-reason condition)))))

(defun tree-from-orders (preorder inorder)
  "The binary tree with these preorder and in-order sequences of distinct keys."
  (let* ((keys (coerce preorder 'simple-vector))
         (n (length keys))
         (position (make-hash-table))
         (next 0))
    (unless (= n (length inorder))
      (error 'traversal-mismatch :reason "the lengths differ"))
    (loop for key in inorder
          for i from 0
          do (when (gethash key position)
               (error 'traversal-mismatch :reason "a key is repeated"))
             (setf (gethash key position) i))
    (labels ((build (low high)          ; the in-order positions [LOW, HIGH)
               (and (< low high)
                    (let* ((key (svref keys next))
                           (i (gethash key position)))
                      (unless (and i (<= low i) (< i high))
                        (error 'traversal-mismatch :reason "the two orders disagree"))
                      (incf next)
                      (let ((left (build low i)))
                        (bnode key left (build (1+ i) high)))))))
      (build 0 n))))

(defun tree->tokens (tree)
  "Preorder with NIL for every empty subtree. Keys must not be NIL."
  (if tree
      (cons (bnode-key tree)
            (nconc (tree->tokens (bnode-left tree))
                   (tree->tokens (bnode-right tree))))
      (list nil)))

(defun tokens->tree (tokens)
  (let ((rest tokens))
    (labels ((build ()
               (unless rest
                 (error 'traversal-mismatch :reason "the tokens end too soon"))
               (let ((key (pop rest)))
                 (and key
                      (let ((left (build)))
                        (bnode key left (build)))))))
      (prog1 (build)
        (when rest
          (error 'traversal-mismatch :reason "tokens are left over"))))))

(defun mismatch-reason (thunk)
  (handler-case (progn (funcall thunk) :accepted)
    (traversal-mismatch (c) (traversal-mismatch-reason c))))

(deftest test-rebuilding
  (check (every (lambda (tree)
                  (and (equalp (tree-from-orders (traversal-model :pre tree)
                                                 (traversal-model :in tree))
                               tree)
                       (equalp (tokens->tree (tree->tokens tree)) tree)
                       (= (length (tree->tokens tree)) (1+ (* 2 (length (bst-keys tree)))))
                       ;; Inserting a search tree's preorder rebuilds its shape.
                       (equalp (bst-from-list (traversal-model :pre tree)) tree)))
                (all-small-bsts 7)))
  ;; Preorder and postorder together do NOT determine a tree.
  (let ((a (bnode 1 (bnode 2 nil nil) nil))
        (b (bnode 1 nil (bnode 2 nil nil))))
    (check (equal (traversal-model :pre a) (traversal-model :pre b)))
    (check (equal (traversal-model :post a) (traversal-model :post b)))
    (check (not (equalp a b))))
  (check (equal (mismatch-reason (lambda () (tree-from-orders '(1 2) '(1))))
                "the lengths differ"))
  (check (equal (mismatch-reason (lambda () (tree-from-orders '(1) '(1 2))))
                "the lengths differ"))
  (check (equal (mismatch-reason (lambda () (tree-from-orders '(1 1) '(1 1))))
                "a key is repeated"))
  (check (equal (mismatch-reason (lambda () (tree-from-orders '(1 2 3) '(3 1 2))))
                "the two orders disagree"))
  ;; The right subtree of 2 asks for a key that lies to the LEFT of its range.
  (check (equal (mismatch-reason (lambda () (tree-from-orders '(2 1 1) '(1 2 3))))
                "the two orders disagree"))
  (check (equal (mismatch-reason (lambda () (tree-from-orders '(1 9) '(1 2))))
                "the two orders disagree"))
  (check (equal (mismatch-reason (lambda () (tokens->tree '(1 nil))))
                "the tokens end too soon"))
  (check (equal (mismatch-reason (lambda () (tokens->tree '(nil nil))))
                "tokens are left over")))
(defstruct (mnode (:constructor mnode (key left right)))
  key left right)

(defun mutable-copy (tree)
  (and tree (mnode (bnode-key tree)
                   (mutable-copy (bnode-left tree))
                   (mutable-copy (bnode-right tree)))))

(defun map-morris (function root &key on-step)
  "In-order over MNODEs in constant extra space. The tree is modified during the walk
and restored afterwards, even if FUNCTION exits early. FUNCTION must not traverse or
change the tree. ON-STEP is called for each move along a right spine."
  (let ((node root)
        (reporting t))
    (labels ((leave ()
               (let ((current node))
                 (setf node (mnode-right current))
                 (when reporting
                   (funcall function (mnode-key current)))))
             (run ()
               (loop while node
                     do (let ((left (mnode-left node)))
                          (if (null left)
                              (leave)
                              (let ((p left))
                                (loop while (and (mnode-right p)
                                                 (not (eq (mnode-right p) node)))
                                      do (setf p (mnode-right p))
                                         (when (and reporting on-step)
                                           (funcall on-step)))
                                (cond ((mnode-right p)
                                       (setf (mnode-right p) nil)
                                       (leave))
                                      (t
                                       (setf (mnode-right p) node
                                             node left))))))))) 
      (unwind-protect (run)
        (setf reporting nil)
        (run))))
  nil)

(defun right-spine-length (tree)
  (loop for node = tree then (bnode-right node)
        while node
        count t))

(defun count-left-children (tree)
  (if tree
      (+ (if (bnode-left tree) 1 0)
         (count-left-children (bnode-left tree))
         (count-left-children (bnode-right tree)))
      0))

(deftest test-morris
  (dolist (tree (all-small-bsts 7))
    (let* ((copy (mutable-copy tree))
           (n (length (bst-keys tree)))
           (seen '())
           (steps 0))
      (map-morris (lambda (k) (push k seen)) copy :on-step (lambda () (incf steps)))
      (check (equal (reverse seen) (traversal-model :in tree)))
      (check (equalp copy (mutable-copy tree)))
      (check (= steps (* 2 (- n (right-spine-length tree) (count-left-children tree))))))))

(deftest test-morris-early-exit
  ;; Leave at every possible key of every small tree: the tree must come back whole.
  (dolist (tree (all-small-bsts 6))
    (loop for stop from 1 to (length (bst-keys tree))
          do (let ((copy (mutable-copy tree))
                   (calls 0))
               (check (eql (catch 'stop
                             (map-morris (lambda (k)
                                           (incf calls)
                                           (when (= k stop) (throw 'stop k)))
                                         copy))
                           stop))
               (check (= calls stop))
               (check (equalp copy (mutable-copy tree)))))))
