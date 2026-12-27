(in-package :cs)

(defstruct (bt (:constructor bt (keys children)))
  (keys '() :read-only t)
  (children '() :read-only t))             ; empty in a leaf

(defun bt-splice (list start count &rest new)
  "A copy of LIST with COUNT elements at START replaced by NEW."
  (append (subseq list 0 start) new (nthcdr (+ start count) list)))

(defun bt-rank (keys key)
  (count-if (lambda (k) (< k key)) keys))

(defun bt-search (tree key)
  "(values found-p nodes-visited)."
  (loop for visited from 1
        do (let ((i (bt-rank (bt-keys tree) key)))
             (cond ((eql (nth i (bt-keys tree)) key) (return (values t visited)))
                   ((null (bt-children tree)) (return (values nil visited)))
                   (t (setf tree (nth i (bt-children tree))))))))

(defun bt-insert-into (node key d)
  "Return (list node), or (list left median right) if the node had to split."
  (let* ((keys (bt-keys node))
         (children (bt-children node))
         (i (bt-rank keys key)))
    (cond ((eql (nth i keys) key) (return-from bt-insert-into (list node)))
          ((null children) (setf keys (bt-splice keys i 0 key)))
          (t (let ((result (bt-insert-into (nth i children) key d)))
               (if (rest result)
                   (destructuring-bind (left median right) result
                     (setf keys (bt-splice keys i 0 median)
                           children (bt-splice children i 1 left right)))
                   (setf children (bt-splice children i 1 (first result)))))))
    (if (< (length keys) (* 2 d))
        (list (bt keys children))
        (let ((m (1- d)))
          (list (bt (subseq keys 0 m) (and children (subseq children 0 (1+ m))))
                (nth m keys)
                (bt (nthcdr (1+ m) keys) (nthcdr (1+ m) children)))))))

(defun bt-insert (tree key d)
  (let ((result (bt-insert-into tree key d)))
    (if (rest result)
        (destructuring-bind (left median right) result
          (bt (list median) (list left right)))
        (first result))))
(defun bt-max (node)
  (if (bt-children node)
      (bt-max (car (last (bt-children node))))
      (car (last (bt-keys node)))))

(defun bt-fix (keys children i d)
  "A node from KEYS and CHILDREN, after child I may have dropped below d-1 keys."
  (let ((child (nth i children))
        (left (and (plusp i) (nth (1- i) children)))
        (right (nth (1+ i) children)))
    (cond
      ((>= (length (bt-keys child)) (1- d)) (bt keys children))
      ((and left (>= (length (bt-keys left)) d))
       (bt (bt-splice keys (1- i) 1 (car (last (bt-keys left))))
           (bt-splice children (1- i) 2
                      (bt (butlast (bt-keys left)) (butlast (bt-children left)))
                      (bt (cons (nth (1- i) keys) (bt-keys child))
                          (append (last (bt-children left)) (bt-children child))))))
      ((and right (>= (length (bt-keys right)) d))
       (bt (bt-splice keys i 1 (first (bt-keys right)))
           (bt-splice children i 2
                      (bt (append (bt-keys child) (list (nth i keys)))
                          (append (bt-children child)
                                  (and (bt-children right)
                                       (list (first (bt-children right))))))
                      (bt (rest (bt-keys right)) (rest (bt-children right))))))
      (t (let* ((j (if left (1- i) i))
                (a (nth j children))
                (b (nth (1+ j) children)))
           (bt (bt-splice keys j 1)
               (bt-splice children j 2
                          (bt (append (bt-keys a) (list (nth j keys)) (bt-keys b))
                              (append (bt-children a) (bt-children b))))))))))

(defun bt-delete-from (node key d)
  (let* ((keys (bt-keys node))
         (children (bt-children node))
         (i (bt-rank keys key))
         (here (eql (nth i keys) key)))
    (cond ((null children)
           (if here (bt (bt-splice keys i 1) '()) node))
          (here
           (let ((predecessor (bt-max (nth i children))))
             (bt-fix (bt-splice keys i 1 predecessor)
                     (bt-splice children i 1
                                (bt-delete-from (nth i children) predecessor d))
                     i d)))
          (t (bt-fix keys
                     (bt-splice children i 1 (bt-delete-from (nth i children) key d))
                     i d)))))

(defun bt-delete (tree key d)
  (let ((root (bt-delete-from tree key d)))
    (if (and (null (bt-keys root)) (bt-children root))
        (first (bt-children root))             ; the tree shrinks at the root
        root)))
(defun bt-levels (tree d &optional low high (rootp t))
  "The number of levels, or NIL if any B-tree rule is broken."
  (let ((keys (bt-keys tree))
        (children (bt-children tree)))
    (when (and (<= (length keys) (1- (* 2 d)))
               (or rootp (>= (length keys) (1- d)))
               (loop for (a b) on keys always (or (null b) (< a b)))
               (every (lambda (k) (and (or (null low) (< low k))
                                       (or (null high) (< k high))))
                      keys))
      (cond ((null children) 1)
            ((and keys (= (length children) (1+ (length keys))))
             (let ((levels (loop for child in children
                                 for lo in (cons low keys)
                                 for hi in (append keys (list high))
                                 collect (bt-levels child d lo hi nil))))
               (when (and (first levels) (every (lambda (x) (eql x (first levels))) levels))
                 (1+ (first levels)))))))))

(defun bt-all-keys (tree)
  (if (null (bt-children tree))
      (copy-list (bt-keys tree))
      (loop for child in (bt-children tree)
            for tail = (bt-keys tree) then (rest tail)
            nconc (bt-all-keys child)
            when tail collect (first tail))))

(defun bt-from-list (keys d)
  (let ((tree (bt '() '())))
    (dolist (k keys tree)
      (setf tree (bt-insert tree k d)))))

(deftest test-bt-validator-rejects
  (flet ((leaf (&rest keys) (bt keys '())))
    (check (bt-levels (bt '(5) (list (leaf 1) (leaf 9))) 2))
    (check (not (bt-levels (leaf 1 2 3 4) 2)))                          ; overfull
    (check (not (bt-levels (bt '(5) (list (leaf 1) (leaf))) 2)))        ; underfull
    (check (not (bt-levels (leaf 2 1) 2)))                              ; order
    (check (not (bt-levels (bt '(5) (list (leaf 7) (leaf 9))) 2)))      ; separator
    (check (not (bt-levels (bt '(5) (list (leaf 1))) 2)))               ; child count
    (check (not (bt-levels (bt '(5) (list (leaf 1)
                                          (bt '(8) (list (leaf 7) (leaf 9)))))
                           2)))))                                       ; leaf depths

(deftest test-bt-exhaustive
  (dolist (order (all-orderings (iota-list 7)))
    (let ((tree (bt-from-list order 2)))
      (check (and (bt-levels tree 2) (equal (bt-all-keys tree) (iota-list 7))))
      (dolist (k (iota-list 7))
        (let ((smaller (bt-delete tree k 2)))
          (check (and (bt-levels smaller 2)
                      (equal (bt-all-keys smaller) (remove k (iota-list 7))))))))))

(deftest test-bt-drain
  ;; Delete everything, so that the root disappears several times over.
  (dolist (d '(2 3))
    (dolist (order (list (iota-list 60)
                         (reverse (iota-list 60))
                         (loop for i below 60 collect (1+ (mod (* 37 i) 60)))))
      (let ((tree (bt-from-list (iota-list 60) d))
            (left (iota-list 60)))
        (dolist (k order)
          (setf tree (bt-delete tree k d)
                left (remove k left))
          (check (and (bt-levels tree d) (equal (bt-all-keys tree) left))))
        (check (and (null (bt-keys tree)) (null (bt-children tree))))))))

(defun bt-subject (d)
  (lambda ()
    (let ((tree (bt '() '())))
      (lambda (operation)
        (destructuring-bind (name x) operation
          (prog1 (ecase name
                   (:insert (setf tree (bt-insert tree x d)) nil)
                   (:delete (setf tree (bt-delete tree x d)) nil)
                   (:member (values (bt-search tree x)))
                   (:keys (bt-all-keys tree)))
            (assert (bt-levels tree d))))))))

(deftest test-bt-random
  (let ((rng (make-rng 47)))
    (dolist (d '(2 3 5))
      (dotimes (trial 60)
        (check (not (first-disagreement
                     (random-operations rng 300 '(:insert :insert :delete :member :keys) 80)
                     (bt-subject d) #'bst-model-step '())))))))

(deftest test-bt-pages
  (let* ((d 16)
         (tree (bt-from-list (iota-list 5000) d))
         (levels (bt-levels tree d)))
    (check (<= (* 2 (expt d (1- levels))) 5001))
    (loop for k from 1 to 5000 by 37
          do (multiple-value-bind (found visited) (bt-search tree k)
               (check found)
               (check (<= visited levels))))))
(defstruct bpage
  low                                      ; smallest key under this page
  items                                    ; keys in a leaf, pages otherwise
  next                                     ; next leaf
  leafp)

(defun chunks (list size)
  (loop while list
        collect (loop repeat size while list collect (pop list))))

(defun bplus-build (sorted-keys size)
  "Bulk-load a non-empty sorted list into pages of at most SIZE >= 2 entries."
  (let ((pages (mapcar (lambda (keys) (make-bpage :low (first keys) :items keys :leafp t))
                       (chunks (copy-list sorted-keys) size))))
    (loop for (a b) on pages do (setf (bpage-next a) b))
    (loop while (rest pages)
          do (setf pages (mapcar (lambda (group)
                                   (make-bpage :low (bpage-low (first group)) :items group))
                                 (chunks pages size))))
    (first pages)))

(defun bplus-range (root low high)
  "(values keys-in-[low,high] pages-read)."
  (let ((page root)
        (reads 1)
        (out '()))
    (loop until (bpage-leafp page)
          do (let ((chosen (first (bpage-items page))))
               (dolist (child (rest (bpage-items page)))
                 (when (<= (bpage-low child) low)
                   (setf chosen child)))
               (setf page chosen)
               (incf reads)))
    (loop
      (dolist (k (bpage-items page))
        (when (<= low k high) (push k out)))
      (let ((next (bpage-next page)))
        (if (and next (<= (bpage-low next) high))
            (progn (setf page next) (incf reads))
            (return (values (nreverse out) reads)))))))

(deftest test-bplus-range
  (let* ((keys (loop for i from 0 below 200 by 2 collect i))
         (root (bplus-build keys 5)))
    (loop for low from -3 to 203 by 7
          do (loop for high from low to 205 by 11
                   do (check (equal (bplus-range root low high)
                                    (remove-if-not (lambda (k) (<= low k high)) keys)))))
    ;; 100 keys, 5 per page: 20 leaves, 4 index pages, 1 root: three levels.
    (check (= (nth-value 1 (bplus-range root 50 50)) 3))
    ;; The whole range walks the leaf chain.
    (check (= (nth-value 1 (bplus-range root 0 198)) 22))))
