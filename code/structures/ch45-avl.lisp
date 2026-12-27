(in-package :cs)

(defstruct (avl (:constructor %avl (key left right height)))
  (key 0 :read-only t)
  (left nil :read-only t)
  (right nil :read-only t)
  (height 1 :read-only t))

(defun avl-depth (tree)
  (if tree (avl-height tree) 0))

(defun avl-node (key left right)
  (%avl key left right (1+ (max (avl-depth left) (avl-depth right)))))

(defun avl-balance (key left right)
  "A balanced node, given subtrees whose heights differ by at most 2."
  (let ((hl (avl-depth left))
        (hr (avl-depth right)))
    (cond ((> hl (1+ hr))
           (let ((ll (avl-left left))
                 (lr (avl-right left)))
             (if (>= (avl-depth ll) (avl-depth lr))
                 (avl-node (avl-key left) ll (avl-node key lr right))
                 (avl-node (avl-key lr)
                           (avl-node (avl-key left) ll (avl-left lr))
                           (avl-node key (avl-right lr) right)))))
          ((> hr (1+ hl))
           (let ((rl (avl-left right))
                 (rr (avl-right right)))
             (if (>= (avl-depth rr) (avl-depth rl))
                 (avl-node (avl-key right) (avl-node key left rl) rr)
                 (avl-node (avl-key rl)
                           (avl-node key left (avl-left rl))
                           (avl-node (avl-key right) (avl-right rl) rr)))))
          (t (avl-node key left right)))))

(defun avl-insert (tree key)
  (cond ((null tree) (avl-node key nil nil))
        ((< key (avl-key tree))
         (avl-balance (avl-key tree) (avl-insert (avl-left tree) key) (avl-right tree)))
        ((> key (avl-key tree))
         (avl-balance (avl-key tree) (avl-left tree) (avl-insert (avl-right tree) key)))
        (t tree)))

(defun avl-min (tree)
  (if (avl-left tree)
      (avl-min (avl-left tree))
      (avl-key tree)))

(defun avl-delete (tree key)
  (if (null tree)
      nil
      (let ((k (avl-key tree))
            (l (avl-left tree))
            (r (avl-right tree)))
        (cond ((< key k) (avl-balance k (avl-delete l key) r))
              ((> key k) (avl-balance k l (avl-delete r key)))
              ((null l) r)
              ((null r) l)
              (t (let ((successor (avl-min r)))
                   (avl-balance successor l (avl-delete r successor))))))))

(defun avl-keys (tree)
  (if tree
      (append (avl-keys (avl-left tree))
              (list (avl-key tree))
              (avl-keys (avl-right tree)))
      '()))

(defun avl-valid-p (tree &optional low high)
  "Order, stored heights and balance, at every node."
  (or (null tree)
      (let ((k (avl-key tree))
            (l (avl-left tree))
            (r (avl-right tree)))
        (and (or (null low) (< low k))
             (or (null high) (< k high))
             (= (avl-height tree) (1+ (max (avl-depth l) (avl-depth r))))
             (<= (abs (- (avl-depth l) (avl-depth r))) 1)
             (avl-valid-p l low k)
             (avl-valid-p r k high)))))

(defun avl-fewest-nodes (h)
  (let ((a 0) (b 1))                       ; N(0), N(1)
    (if (zerop h)
        0
        (loop repeat (1- h)
              do (psetf a b b (+ a b 1))
              finally (return b)))))

(defun avl-from-list (keys)
  (reduce #'avl-insert keys :initial-value nil))
(deftest test-avl-validator-rejects
  (let ((leaf (avl-node 3 nil nil)))
    (check (avl-valid-p (avl-node 2 (avl-node 1 nil nil) leaf)))
    (check (not (avl-valid-p (avl-node 1 nil (avl-node 2 nil leaf)))))   ; unbalanced
    (check (not (avl-valid-p (%avl 3 nil nil 7))))                       ; wrong height
    (check (not (avl-valid-p (avl-node 1 leaf nil))))                    ; 3 left of 1
    (check (not (avl-valid-p (avl-node 5 nil leaf))))))                  ; 3 right of 5

(deftest test-avl-exhaustive
  (loop for n from 0 to 7
        do (dolist (order (all-orderings (iota-list n)))
             (let ((tree (avl-from-list order)))
               (check (and (avl-valid-p tree)
                           (equal (avl-keys tree) (iota-list n))
                           (<= (avl-fewest-nodes (avl-depth tree)) n)))
               (dolist (k (iota-list n))
                 (let ((smaller (avl-delete tree k)))
                   (check (and (avl-valid-p smaller)
                               (equal (avl-keys smaller) (remove k (iota-list n)))))))))))

(defun make-avl-subject ()
  (let ((tree nil))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (prog1 (ecase name
                 (:insert (setf tree (avl-insert tree x)) nil)
                 (:delete (setf tree (avl-delete tree x)) nil)
                 (:member nil)
                 (:keys (avl-keys tree)))
          (assert (avl-valid-p tree)))))))

(defun ordered-set-model-step (keys operation)
  "Like BST-MODEL-STEP, but :MEMBER observes nothing."
  (if (eq (first operation) :member)
      (values keys nil)
      (bst-model-step keys operation)))

(deftest test-avl-random
  (let ((rng (make-rng 45)))
    (dotimes (trial 100)
      (check (not (first-disagreement
                   (random-operations rng 200 '(:insert :insert :delete :keys) 60)
                   #'make-avl-subject #'ordered-set-model-step '()))))))

(deftest test-avl-height
  (check (equal (loop for h to 7 collect (avl-fewest-nodes h)) '(0 1 2 4 7 12 20 33)))
  (check (= (avl-depth (avl-from-list (iota-list 1023))) 10)))
