(in-package :cs)

;; 13.1
(deftest test-solution-13-1
  (flet ((printed (form)
           (with-standard-io-syntax
             (let ((*package* (find-package :cs)))      ; the package trap of Chapters 11 and 12
               (prin1-to-string (eval form))))))
    (check (equal (mapcar #'printed '((cons 1 (cons 2 3)) (cons nil nil) (quote (a . (b . (c . nil))))
                                      (list 'a (list 'b)) (cdr '(a)) (cons (cons 1 2) 3)
                                      (cons 1 (cons 2 nil))))
                  '("(1 2 . 3)" "(NIL)" "(A B C)" "(A (B))" "NIL" "((1 . 2) . 3)" "(1 2)")))))

;; 13.2
(deftest test-solution-13-2
  (let* ((a (list 1 2 3)) (b (cons 0 (cdr a))) (c (append a nil)) (d (append nil a))
         (e (copy-list a)) (f (append (list 9) a)))
    (check (eq (cdr b) (cdr a)))
    (check (not (eq c a)))                  ; the LAST argument is shared, but A is not the last
    (check (eq d a))                        ; (append nil a) returns its last argument itself
    (check (not (eq (cdr e) (cdr a))))
    (check (eq (cdr f) a))))

;; 13.3: persistent insertion
(defun list-insert-nth (list n value)
  "A new list with VALUE inserted before position N. The tail from N on is shared."
  (cond ((zerop n) (cons value list))
        ((atom list) (error "Index out of range"))
        (t (cons (car list) (list-insert-nth (cdr list) (1- n) value)))))

(deftest test-solution-13-3
  (let* ((old (list 1 2 3)) (new (list-insert-nth old 1 :x)))
    (check (equal new '(1 :x 2 3)))
    (check (equal old '(1 2 3)))
    (check (eq (cddr new) (cdr old)))          ; the tail starting at the insertion is shared
    (check (equal (list-insert-nth old 3 :end) '(1 2 3 :end)))
    (check (eq (cdr (list-insert-nth old 0 :front)) old))     ; insertion at 0 shares everything
    (check (handler-case (progn (list-insert-nth old 9 :x) nil) (error () t))))
  (check (for-all ((l (lambda (rng) (random-int-list rng))) (n (gen-integer 0 9)) (v (gen-integer 10 19)))
           (or (> n (length l))
               (let ((new (list-insert-nth l n v)))
                 (and (equal new (append (subseq l 0 n) (list v) (subseq l n)))
                      (eq (nthcdr (1+ n) new) (nthcdr n l))))))))

;; 13.4: an in-place reversal by pointer reversal
(defun my-nreverse (list)
  "Reverse LIST in place by turning each cdr around. Returns the new head."
  (let ((previous nil) (current list))
    (loop while (consp current)
          do (let ((next (cdr current)))
               (setf (cdr current) previous
                     previous current
                     current next)))
    previous))

(deftest test-solution-13-4
  (check (null (my-nreverse nil)))
  (check (equal (my-nreverse (list 1)) '(1)))
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (let* ((original (copy-list l)) (cells (list-conses original))
                  (result (my-nreverse original)))
             (and (equal result (reverse l))
                  (equal (list-conses result) (reverse cells))        ; the very same cells
                  (or (null cells) (null (cdr (first cells)))))))))  ; old head is now last

;; 13.5: how much structure is really there?
(defun count-distinct-conses (tree)
  "The number of different cons cells reachable from TREE (by car and cdr); shared cells count
once. Terminates on circular structure too."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (when (and (consp x) (not (gethash x seen)))
                 (setf (gethash x seen) t)
                 (walk (car x))
                 (walk (cdr x)))))
      (walk tree))
    (hash-table-count seen)))

(defun count-cons-visits (tree)
  "The number of cons cells met when the tree is walked as if there were no sharing."
  (if (consp tree)
      (+ 1 (count-cons-visits (car tree)) (count-cons-visits (cdr tree)))
      0))

(deftest test-solution-13-5
  (let* ((shared (list 1 2)) (tree (list shared shared shared)))
    (check (= (count-cons-visits tree) 9))        ; 3 spine cells + 3 copies of a 2-cell list
    (check (= (count-distinct-conses tree) 5)))   ; 3 spine cells + 2 shared cells
  (check (= (count-distinct-conses (make-shaped-list 4 '(:cycle 0))) 4))
  (check (= (count-distinct-conses nil) 0))
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (and (= (count-distinct-conses l) (length l))
                (= (count-distinct-conses (copy-tree l)) (count-cons-visits l))))))

;; 13.6: Brent's cycle detection
(defun circular-p-brent (list)
  "True if LIST is circular. Brent's algorithm: the hare moves one step at a time; the
tortoise jumps to the hare's position whenever the number of steps taken is a power of two."
  (let ((tortoise list) (hare list) (power 1) (steps 0))
    (loop
      (unless (consp hare) (return nil))
      (setf hare (cdr hare))
      (incf steps)
      (when (eq tortoise hare) (return t))
      (when (= steps power)
        (setf tortoise hare power (* 2 power) steps 0)))))

(deftest test-solution-13-6
  (check (not (circular-p-brent nil)))
  (check (not (circular-p-brent '(1 2 . 3))))
  (check (circular-p-brent (make-shaped-list 1 '(:cycle 0))))
  (let ((*property-trials* 600))
    (check (for-all ((x (gen-shaped-list)))
             (eq (circular-p-brent x) (eq (list-shape x) :circular))))))

;; 13.7: a destructive stable merge sort that reuses the cells
(defun merge-lists (a b predicate)
  "Merge two sorted lists destructively; stable: on ties, A's element comes first."
  (let* ((head (cons nil nil)) (tail head))
    (loop while (and a b)
          do (if (funcall predicate (car b) (car a))
                 (setf (cdr tail) b b (cdr b))
                 (setf (cdr tail) a a (cdr a)))
             (setf tail (cdr tail)))
    (setf (cdr tail) (or a b))
    (cdr head)))

(defun merge-sort-list (list predicate)
  "Sort LIST destructively and stably, reusing its cells. Returns the new head."
  (if (or (null list) (null (cdr list)))
      list
      (let* ((middle (floor (length list) 2))
             (second-half (nthcdr middle list)))
        (let ((before (nthcdr (1- middle) list)))
          (setf (cdr before) nil))
        (merge-lists (merge-sort-list list predicate)
                     (merge-sort-list second-half predicate)
                     predicate))))

(deftest test-solution-13-7
  (check (null (merge-sort-list nil #'<)))
  (check (equal (merge-sort-list (list 3 1 2) #'<) '(1 2 3)))
  ;; the predicate compares CARs of pairs: stability and cell reuse
  (check (for-all ((l (lambda (rng) (random-int-list rng 12 6))))
           (let* ((pairs (loop for x in l for i from 0 collect (cons x i)))
                  (cells (list-conses pairs))
                  (mine (merge-sort-list pairs (lambda (a b) (< (car a) (car b)))))
                  (reference (stable-sort (loop for x in l for i from 0 collect (cons x i))
                                          #'< :key #'car)))
             (and (equal mine reference)
                  (= (length (list-conses mine)) (length cells))
                  (every (lambda (c) (member c cells :test #'eq)) (list-conses mine)))))))

;; 13.8: DELETEF, a modify macro over any place
(defun delete-from-list (list item &rest keys)
  (apply #'delete item list keys))
(define-modify-macro deletef (item &rest keys) delete-from-list)

(deftest test-solution-13-8
  (let ((l (list 1 2 3 2)))
    (deletef l 2)
    (check (equal l '(1 3))))
  (let ((l (list 1 2 3)))
    (deletef l 1)                      ; the bare DELETE would have left L looking complete
    (check (equal l '(2 3))))
  (let ((v (vector (list 1 2 3) (list 4 5 6))) (i -1))
    (deletef (aref v (incf i)) 2)
    (check (= i 0))                    ; the place's subform ran exactly once
    (check (equal (aref v 0) '(1 3)))
    (check (equal (aref v 1) '(4 5 6))))
  (let ((l (list "a" "b")))
    (deletef l "a" :test #'string=)
    (check (equal l '("b"))))
  ;; DELETE reuses the cells; REMOVE would copy the first ones (SBCL's behavior)
  (let* ((l (list 1 2 3 4)) (head l))
    (deletef l 3)
    (check (equal l '(1 2 4)))
    (check (eq l head))))
