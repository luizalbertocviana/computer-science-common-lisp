(in-package :cs)

(defstruct (bnode (:constructor bnode (key left right)))
  (key 0 :read-only t)
  (left nil :read-only t)
  (right nil :read-only t))

(defun bst-contains-p (tree key)
  (loop while tree
        do (cond ((< key (bnode-key tree)) (setf tree (bnode-left tree)))
                 ((> key (bnode-key tree)) (setf tree (bnode-right tree)))
                 (t (return t)))))

(defun bst-insert (tree key)
  "A tree containing KEY and the keys of TREE. Returns TREE itself if KEY is present."
  (if (null tree)
      (bnode key nil nil)
      (let ((k (bnode-key tree))
            (l (bnode-left tree))
            (r (bnode-right tree)))
        (cond ((< key k)
               (let ((new (bst-insert l key)))
                 (if (eq new l) tree (bnode k new r))))
              ((> key k)
               (let ((new (bst-insert r key)))
                 (if (eq new r) tree (bnode k l new))))
              (t tree)))))

(defun bst-min (tree)
  (assert tree)
  (loop while (bnode-left tree)
        do (setf tree (bnode-left tree)))
  (bnode-key tree))

(defun bst-delete (tree key)
  (if (null tree)
      nil
      (let ((k (bnode-key tree))
            (l (bnode-left tree))
            (r (bnode-right tree)))
        (cond ((< key k) (bnode k (bst-delete l key) r))
              ((> key k) (bnode k l (bst-delete r key)))
              ((null l) r)
              ((null r) l)
              (t (let ((successor (bst-min r)))
                   (bnode successor l (bst-delete r successor))))))))

(defun bst-keys (tree)
  "The keys in increasing order (in-order traversal) in O(n)."
  (let ((out '()))
    (labels ((walk (node)
               (when node
                 (walk (bnode-right node))
                 (push (bnode-key node) out)
                 (walk (bnode-left node)))))
      (walk tree))
    out))

(defun bst-valid-p (tree &optional low high)
  "Check every key against the bounds inherited from ALL its ancestors."
  (or (null tree)
      (let ((k (bnode-key tree)))
        (and (or (null low) (< low k))
             (or (null high) (< k high))
             (bst-valid-p (bnode-left tree) low k)
             (bst-valid-p (bnode-right tree) k high)))))

(defun bst-height (tree)
  (if tree
      (1+ (max (bst-height (bnode-left tree)) (bst-height (bnode-right tree))))
      0))

(defun bst-total-depth (tree &optional (depth 0))
  (if tree
      (+ depth
         (bst-total-depth (bnode-left tree) (1+ depth))
         (bst-total-depth (bnode-right tree) (1+ depth)))
      0))

(defun bst-from-list (keys)
  (let ((tree nil))
    (dolist (k keys tree)
      (setf tree (bst-insert tree k)))))
(defun make-bst-subject ()
  (let ((tree nil))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (prog1 (ecase name
                 (:insert (setf tree (bst-insert tree x)) nil)
                 (:delete (setf tree (bst-delete tree x)) nil)
                 (:member (bst-contains-p tree x))
                 (:keys (bst-keys tree)))
          (assert (bst-valid-p tree)))))))

(defun bst-model-step (keys operation)
  (destructuring-bind (name x) operation
    (ecase name
      (:insert (values (sorted-insert x keys) nil))
      (:delete (values (remove x keys) nil))
      (:member (values keys (and (member x keys) t)))
      (:keys (values keys keys)))))

(deftest test-bst
  (let ((rng (make-rng 44)))
    (dotimes (trial 300)
      (check (not (first-disagreement
                   (random-operations rng 80 '(:insert :insert :delete :member :keys) 25)
                   #'make-bst-subject #'bst-model-step '()))))))

(deftest test-bst-is-persistent
  (let* ((old (bst-from-list '(50 30 70 20 40 60 80)))
         (new (bst-delete (bst-insert old 45) 30)))
    (check (equal (bst-keys old) '(20 30 40 50 60 70 80)))
    (check (equal (bst-keys new) '(20 40 45 50 60 70 80)))
    (check (eq (bnode-right old) (bnode-right new)))     ; untouched half is shared
    (check (eq (bst-insert old 40) old))))

(deftest test-local-check-is-not-enough
  ;; Each child is on the correct side of its parent, yet 60 is left of 50.
  (check (not (bst-valid-p (bnode 50 (bnode 30 nil (bnode 60 nil nil)) nil))))
  ;; The mirror image: 40 is right of 50.
  (check (not (bst-valid-p (bnode 50 nil (bnode 70 (bnode 40 nil nil) nil))))))

(deftest test-shape-and-quicksort
  (loop for n from 1 to 7
        for orders = (all-orderings (iota-list n))
        do (check (every (lambda (order)
                           (= (bst-total-depth (bst-from-list order))
                              (quicksort-comparisons order)))
                         orders))
           (check (= (bst-height (bst-from-list (iota-list n))) n))
           (check (= (reduce #'min orders :key (lambda (o) (bst-height (bst-from-list o))))
                     (integer-length n)))))
