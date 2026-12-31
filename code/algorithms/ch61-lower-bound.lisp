(in-package :cs)

(defun min-external-path-length (leaves)
  (let ((h (1- (integer-length leaves))))
    (- (* leaves (+ h 2)) (expt 2 (1+ h)))))

(defun best-split-path-length (leaves)
  "The same number by brute force over every way to divide the leaves at the root."
  (let ((memo (make-array (1+ leaves) :initial-element 0)))
    (loop for m from 2 to leaves
          do (setf (aref memo m)
                   (+ m (loop for left from 1 below m
                              minimize (+ (aref memo left) (aref memo (- m left)))))))
    (aref memo leaves)))

(deftest test-external-path-length
  (loop for leaves from 1 to 300
        do (check (= (min-external-path-length leaves) (best-split-path-length leaves))))
  (check (= (min-external-path-length 6) 16)))
(defun total-comparisons (sorter n)
  "Comparisons SORTER makes, summed over all orders of 0 .. N-1."
  (let ((total 0))
    (map-permutations
     (lambda (list)
       (incf total (comparisons-used sorter (coerce list 'vector))))
     (loop for i below n collect i))
    total))

(deftest test-average-bound
  (let ((sorters (list #'merge-sort-vector #'binary-insertion-sort-vector
                       #'heapsort-vector #'insertion-sort-vector)))
    (loop for n from 2 to 7
          for bound = (min-external-path-length (factorial n))
          do (dolist (sorter sorters)
               (check (>= (total-comparisons sorter n) bound)))))
  ;; Both reach the minimum for three elements.
  (check (= (total-comparisons #'merge-sort-vector 3) 16))
  (check (= (total-comparisons #'binary-insertion-sort-vector 3) 16))
  (check (equal (loop for n from 3 to 7
                      collect (list (min-external-path-length (factorial n))
                                    (total-comparisons #'merge-sort-vector n)
                                    (total-comparisons #'binary-insertion-sort-vector n)))
                '((16 16 16) (112 112 112) (832 860 848)
                  (6896 7080 7008) (62368 64176 63456)))))
(defun force-comparisons (sorter n)
  "Run SORTER on the items 0 .. N-1 against the majority adversary (small N only).
Returns (values comparisons INPUT survivors)."
  (let ((alive (mapcar (lambda (order) (coerce order 'simple-vector))
                       (all-orderings (loop for i below n collect i))))
        (comparisons 0))
    (flet ((less (x y)
             (incf comparisons)
             (let (yes no)
               (dolist (ranks alive)
                 (if (< (svref ranks x) (svref ranks y))
                     (push ranks yes)
                     (push ranks no)))
               (let ((answer (>= (length yes) (length no))))
                 (setf alive (if answer yes no))
                 answer))))
      (funcall sorter (coerce (loop for i below n collect i) 'vector) #'less))
    (values comparisons (coerce (first alive) 'vector) (length alive))))

(deftest test-majority-adversary
  (dolist (sorter (list #'merge-sort-vector #'binary-insertion-sort-vector
                        #'heapsort-vector #'insertion-sort-vector #'bubble-sort-vector
                        (quicksort-sorter #'hoare-partition #'median-of-three-pivot)
                        (lambda (vector less) (sort vector less))))
    (loop for n from 1 to 7
          do (multiple-value-bind (comparisons input survivors) (force-comparisons sorter n)
               ;; The sort had to narrow n! inputs down to one.
               (check (= survivors 1))
               (check (>= comparisons (ceiling-log2 (factorial n))))
               ;; And that one input replays the very same run.
               (check (= (comparisons-used sorter input) comparisons))))))
(defun multiset-sorting-bound (counts)
  "Worst-case comparisons needed to sort a multiset with these multiplicities."
  (ceiling-log2 (multinomial counts)))

(defun optimal-merge-bound (m n)
  "The counting bound for merging sorted runs of lengths M and N."
  (multiset-sorting-bound (list m n)))

(deftest test-refined-bounds
  (check (= (multiset-sorting-bound '(1 1 1 1 1)) 7))  ; all distinct: log2 5!
  (check (= (multiset-sorting-bound '(10)) 0))         ; all equal: nothing to learn
  (check (= (multiset-sorting-bound '(500 500)) 995))
  ;; No sort of 0s and 1s beats it, even a three-way quicksort.
  (let ((sorter (quicksort-sorter #'three-way-partition #'middle-pivot)))
    (loop for zeros from 0 to 8
          do (let ((worst 0))
               (dotimes (bits 256)
                 (when (= (logcount bits) (- 8 zeros))
                   (let ((v (coerce (loop for i below 8 collect (ldb (byte 1 i) bits))
                                    'vector)))
                     (setf worst (max worst (comparisons-used sorter v))))))
               (check (>= worst (multiset-sorting-bound (list zeros (- 8 zeros))))))))
  ;; Merging: one element into n is a binary search; equal halves need nearly 2n.
  (loop for n from 1 to 100
        do (check (= (optimal-merge-bound 1 n) (integer-length n)))
           (check (<= (optimal-merge-bound n n) (1- (* 2 n))))))
(defun priority-queue-sort (vector less)
  "Sort by way of the priority queue of Chapter 43. No comparisons of its own."
  (let ((queue (make-bheap less)))
    (loop for x across vector
          do (bheap-push queue x))
    (dotimes (i (length vector) vector)
      (setf (aref vector i) (bheap-pop queue)))))

(deftest test-reduction-to-priority-queue
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30)))
           (equalp (priority-queue-sort (coerce xs 'vector) #'<)
                   (coerce (sort (copy-list xs) #'<) 'vector))))
  (loop for n from 1 to 7
        do (check (>= (force-comparisons #'priority-queue-sort n)
                      (ceiling-log2 (factorial n))))))
