(in-package :cs)

(defun merge-sets (a b only-a both only-b)
  "Combine strictly increasing lists of reals A and B, keeping the classes whose flag is true."
  (let ((out '()))
    (loop while (and a b)
          do (cond ((< (first a) (first b))
                    (when only-a (push (first a) out))
                    (pop a))
                   ((< (first b) (first a))
                    (when only-b (push (first b) out))
                    (pop b))
                   (t (when both (push (first a) out))
                      (pop a)
                      (pop b))))
    (nreconc out (cond ((and a only-a) (copy-list a))
                       ((and b only-b) (copy-list b))
                       (t '())))))

(defun sorted-union (a b) (merge-sets a b t t t))
(defun sorted-intersection (a b) (merge-sets a b nil t nil))
(defun sorted-difference (a b) (merge-sets a b t nil nil))
(defun sorted-symmetric-difference (a b) (merge-sets a b t nil t))

(defun bitset (elements)
  (reduce (lambda (set x) (logior set (ash 1 x))) elements :initial-value 0))

(defun bitset-elements (set)
  "The members of the non-negative integer SET, in increasing order."
  (check-type set (integer 0))
  (loop for x below (integer-length set)
        when (logbitp x set) collect x))

(defun random-small-set (rng universe)
  (loop for x below universe
        when (zerop (random-below rng 2)) collect x))

(deftest test-set-operations
  (let ((rng (make-rng 42)))
    (dotimes (trial 500)
      (let* ((a (random-small-set rng 12))
             (b (random-small-set rng 12))
             (x (bitset a))
             (y (bitset b)))
        (check (equal (bitset-elements x) a))
        (check (equal (sorted-union a b) (bitset-elements (logior x y))))
        (check (equal (sorted-intersection a b) (bitset-elements (logand x y))))
        (check (equal (sorted-difference a b) (bitset-elements (logandc2 x y))))
        (check (equal (sorted-symmetric-difference a b) (bitset-elements (logxor x y))))
        (check (= (logcount (logior x y))
                  (- (+ (logcount x) (logcount y)) (logcount (logand x y)))))
        ;; Agreement with the standard functions, which promise no particular order.
        (check (equal (sorted-union a b)
                      (sort (copy-list (union a b)) #'<)))))))
(defun pmap-put (map key value)
  "A new sorted alist with KEY bound to VALUE; MAP is unchanged."
  (cond ((or (null map) (< key (car (first map)))) (acons key value map))
        ((= key (car (first map))) (acons key value (rest map)))
        (t (cons (first map) (pmap-put (rest map) key value)))))

(defun pmap-remove (map key)
  (remove key map :key #'car))

(defun bag-counts (items)
  "A hash table from each item (compared by EQUAL) to its number of occurrences."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (item items counts)
      (incf (gethash item counts 0)))))

(defun anagram-p (a b)
  (let ((x (bag-counts (coerce a 'list)))
        (y (bag-counts (coerce b 'list))))
    (and (= (hash-table-count x) (hash-table-count y))
         (loop for key being the hash-keys of x using (hash-value n)
               always (eql (gethash key y) n)))))

(deftest test-maps-and-bags
  (let* ((one (pmap-put '() 5 'five))
         (two (pmap-put one 2 'two))
         (three (pmap-put two 5 'cinq)))
    (check (equal one '((5 . five))))
    (check (equal two '((2 . two) (5 . five))))
    (check (equal three '((2 . two) (5 . cinq))))
    (check (equal (pmap-remove three 2) '((5 . cinq)))))
  (check (anagram-p "listen" "silent"))
  (check (not (anagram-p "aab" "abb")))
  (check (not (anagram-p "ab" "abc"))))
