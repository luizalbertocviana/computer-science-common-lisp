(in-package :cs)

(defstruct (rbn (:constructor rbn (color key left right)))
  (color :black :read-only t)
  (key 0 :read-only t)
  (left nil :read-only t)
  (right nil :read-only t))

(defun rb-red-p (node) (and node (eq (rbn-color node) :red)))
(defun rb-black-node-p (node) (and node (eq (rbn-color node) :black)))

(defun rb-paint (color node)
  (and node (rbn color (rbn-key node) (rbn-left node) (rbn-right node))))

(defun rb-balance (l k r)
  "A node meant to be black, repairing any red-red pair just below it."
  (cond ((and (rb-red-p l) (rb-red-p r))
         (rbn :red k (rb-paint :black l) (rb-paint :black r)))
        ((and (rb-red-p l) (rb-red-p (rbn-left l)))
         (rbn :red (rbn-key l)
              (rb-paint :black (rbn-left l))
              (rbn :black k (rbn-right l) r)))
        ((and (rb-red-p l) (rb-red-p (rbn-right l)))
         (let ((m (rbn-right l)))
           (rbn :red (rbn-key m)
                (rbn :black (rbn-key l) (rbn-left l) (rbn-left m))
                (rbn :black k (rbn-right m) r))))
        ((and (rb-red-p r) (rb-red-p (rbn-right r)))
         (rbn :red (rbn-key r)
              (rbn :black k l (rbn-left r))
              (rb-paint :black (rbn-right r))))
        ((and (rb-red-p r) (rb-red-p (rbn-left r)))
         (let ((m (rbn-left r)))
           (rbn :red (rbn-key m)
                (rbn :black k l (rbn-left m))
                (rbn :black (rbn-key r) (rbn-right m) (rbn-right r)))))
        (t (rbn :black k l r))))

(defun rb-contains-p (tree key)
  (loop while tree
        do (cond ((< key (rbn-key tree)) (setf tree (rbn-left tree)))
                 ((> key (rbn-key tree)) (setf tree (rbn-right tree)))
                 (t (return t)))))

(defun rb-insert (tree key)
  (labels ((ins (node)
             (if (null node)
                 (rbn :red key nil nil)
                 (let ((k (rbn-key node))
                       (l (rbn-left node))
                       (r (rbn-right node)))
                   (flet ((build (left right)
                            (if (rb-red-p node)
                                (rbn :red k left right)
                                (rb-balance left k right))))
                     (if (< key k)
                         (build (ins l) r)
                         (build l (ins r))))))))
    (if (rb-contains-p tree key)
        tree
        (rb-paint :black (ins tree)))))
(defun rb-short-left (l k r)
  "L has black height one less than R; repair."
  (cond ((rb-red-p l) (rbn :red k (rb-paint :black l) r))
        ((rb-black-node-p r) (rb-balance l k (rb-paint :red r)))
        (t (let ((m (rbn-left r)))               ; R is red, M is black
             (rbn :red (rbn-key m)
                  (rbn :black k l (rbn-left m))
                  (rb-balance (rbn-right m) (rbn-key r)
                              (rb-paint :red (rbn-right r))))))))

(defun rb-short-right (l k r)
  "R has black height one less than L; repair."
  (cond ((rb-red-p r) (rbn :red k l (rb-paint :black r)))
        ((rb-black-node-p l) (rb-balance (rb-paint :red l) k r))
        (t (let ((m (rbn-right l)))              ; L is red, M is black
             (rbn :red (rbn-key m)
                  (rb-balance (rb-paint :red (rbn-left l)) (rbn-key l) (rbn-left m))
                  (rbn :black k (rbn-right m) r))))))

(defun rb-join (a b)
  "Join two trees of equal black height, all keys of A below all keys of B."
  (cond ((null a) b)
        ((null b) a)
        ((and (rb-red-p b) (not (rb-red-p a)))
         (rbn :red (rbn-key b) (rb-join a (rbn-left b)) (rbn-right b)))
        ((and (rb-red-p a) (not (rb-red-p b)))
         (rbn :red (rbn-key a) (rbn-left a) (rb-join (rbn-right a) b)))
        (t (let ((m (rb-join (rbn-right a) (rbn-left b)))
                 (color (rbn-color a)))
             (cond ((rb-red-p m)
                    (rbn :red (rbn-key m)
                         (rbn color (rbn-key a) (rbn-left a) (rbn-left m))
                         (rbn color (rbn-key b) (rbn-right m) (rbn-right b))))
                   ((eq color :red)
                    (rbn :red (rbn-key a) (rbn-left a)
                         (rbn :red (rbn-key b) m (rbn-right b))))
                   (t (rb-short-left (rbn-left a) (rbn-key a)
                                     (rbn :black (rbn-key b) m (rbn-right b)))))))))

(defun rb-delete (tree key)
  (labels ((del (node)
             (let ((k (rbn-key node))
                   (l (rbn-left node))
                   (r (rbn-right node)))
               (cond ((< key k)
                      (if (rb-black-node-p l)
                          (rb-short-left (del l) k r)
                          (rbn :red k (del l) r)))
                     ((> key k)
                      (if (rb-black-node-p r)
                          (rb-short-right l k (del r))
                          (rbn :red k l (del r))))
                     (t (rb-join l r))))))
    ;; The repairs assume something is really removed.
    (if (rb-contains-p tree key)
        (rb-paint :black (del tree))
        tree)))
(defun rb-black-height (tree &optional low high)
  "The black height, or NIL if order, colour or balance is violated."
  (if (null tree)
      0
      (let ((k (rbn-key tree))
            (l (rbn-left tree))
            (r (rbn-right tree)))
        (when (and (or (null low) (< low k))
                   (or (null high) (< k high))
                   (not (and (rb-red-p tree) (or (rb-red-p l) (rb-red-p r)))))
          (let ((hl (rb-black-height l low k))
                (hr (rb-black-height r k high)))
            (when (and hl hr (= hl hr))
              (if (rb-red-p tree) hl (1+ hl))))))))

(defun rb-valid-p (tree)
  (and (not (rb-red-p tree)) (rb-black-height tree) t))

(defun rb-keys (tree)
  (let ((out '()))
    (labels ((walk (node)
               (when node
                 (walk (rbn-right node))
                 (push (rbn-key node) out)
                 (walk (rbn-left node)))))
      (walk tree))
    out))

(defun rb-height (tree)
  (if tree
      (1+ (max (rb-height (rbn-left tree)) (rb-height (rbn-right tree))))
      0))

(deftest test-rb-validator-rejects
  (check (rb-valid-p (rbn :black 2 (rbn :red 1 nil nil) nil)))
  (check (not (rb-valid-p (rbn :red 1 nil nil))))                             ; red root
  (check (not (rb-valid-p (rbn :black 3 (rbn :red 2 (rbn :red 1 nil nil) nil) nil))))
  (check (not (rb-valid-p (rbn :black 2 (rbn :black 1 nil nil) nil))))        ; heights
  (check (not (rb-valid-p (rbn :black 1 (rbn :red 2 nil nil) nil))))          ; order
  (check (not (rb-valid-p (rbn :black 3 nil (rbn :red 2 nil nil))))))

(deftest test-rb-exhaustive
  (loop for n from 0 to 7
        do (dolist (order (all-orderings (iota-list n)))
             (let ((tree (reduce #'rb-insert order :initial-value nil)))
               (check (and (rb-valid-p tree) (equal (rb-keys tree) (iota-list n))))
               (dolist (k (iota-list n))
                 (let ((smaller (rb-delete tree k)))
                   (check (and (rb-valid-p smaller)
                               (equal (rb-keys smaller) (remove k (iota-list n))))))))))
  (let ((tree (reduce #'rb-insert '(2 1 3) :initial-value nil)))
    (check (eq (rb-delete tree 9) tree))))

(defun make-rb-subject ()
  (let ((tree nil))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (prog1 (ecase name
                 (:insert (setf tree (rb-insert tree x)) nil)
                 (:delete (setf tree (rb-delete tree x)) nil)
                 (:member (rb-contains-p tree x))
                 (:keys (rb-keys tree)))
          (assert (rb-valid-p tree)))))))

(deftest test-rb-random
  (let ((rng (make-rng 46)))
    (dotimes (trial 200)
      (check (not (first-disagreement
                   (random-operations rng 200 '(:insert :insert :delete :member :keys) 60)
                   #'make-rb-subject #'bst-model-step '())))))
  (let ((tree (reduce #'rb-insert (iota-list 1023) :initial-value nil)))
    (check (<= (rb-height tree) 20))))
