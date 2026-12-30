(in-package :cs)

(defun lomuto-partition (vector start end pivot less key)
  (rotatef (aref vector pivot) (aref vector (1- end)))
  (let ((p (funcall key (aref vector (1- end))))
        (store start))
    (loop for i from start below (1- end)
          when (funcall less (funcall key (aref vector i)) p)
            do (rotatef (aref vector i) (aref vector store))
               (incf store))
    (rotatef (aref vector store) (aref vector (1- end)))
    (values store (1+ store))))

(defun hoare-partition (vector start end pivot less key)
  "Two indexes moving toward each other (Sedgewick's form of Hoare's method)."
  (rotatef (aref vector start) (aref vector pivot))
  (let ((p (funcall key (aref vector start)))
        (i start)
        (j end))
    (loop
      (loop do (incf i)
            while (and (< i end) (funcall less (funcall key (aref vector i)) p)))
      ;; No bounds test: the pivot at START stops this scan.
      (loop do (decf j)
            while (funcall less p (funcall key (aref vector j))))
      (when (>= i j) (return))
      (rotatef (aref vector i) (aref vector j)))
    (rotatef (aref vector start) (aref vector j))
    (values j (1+ j))))

(defun three-way-partition (vector start end pivot less key)
  "Dijkstra's Dutch flag (Chapter 28): less than, equivalent to, greater than."
  (let ((p (funcall key (aref vector pivot)))
        (low start)
        (i start)
        (high end))
    (loop while (< i high)
          do (let ((k (funcall key (aref vector i))))
               (cond ((funcall less k p)
                      (rotatef (aref vector low) (aref vector i))
                      (incf low)
                      (incf i))
                     ((funcall less p k)
                      (decf high)
                      (rotatef (aref vector i) (aref vector high)))
                     (t (incf i)))))
    (values low high)))
(defun last-pivot (vector start end less key)
  (declare (ignore vector start less key))
  (1- end))

(defun middle-pivot (vector start end less key)
  (declare (ignore vector less key))
  (floor (+ start end) 2))

(defun median-index (vector i j k less key)
  "Which of the indexes I, J, K holds the median of the three elements."
  (flet ((before (a b)
           (funcall less (funcall key (aref vector a)) (funcall key (aref vector b)))))
    (if (before i j)
        (cond ((before j k) j) ((before i k) k) (t i))
        (cond ((before i k) i) ((before j k) k) (t j)))))

(defun median-of-three-pivot (vector start end less key)
  (median-index vector start (floor (+ start end) 2) (1- end) less key))

(defun random-pivot-rule (seed)
  "A new pivot rule drawing uniform indexes from a generator seeded with SEED."
  (let ((rng (make-rng seed)))
    (lambda (vector start end less key)
      (declare (ignore vector less key))
      (+ start (random-below rng (- end start))))))
(defun quicksort-vector (vector less &key (key #'identity)
                                          (pivot #'median-of-three-pivot)
                                          (partition #'hoare-partition))
  "Sort VECTOR in place. Not stable. Returns VECTOR."
  (labels ((walk (start end)
             (loop while (> (- end start) 1)
                   do (multiple-value-bind (left-end right-start)
                          (funcall partition vector start end
                                   (funcall pivot vector start end less key) less key)
                        ;; Recurse into the smaller side, loop on the larger.
                        (if (< (- left-end start) (- end right-start))
                            (progn (walk start left-end)
                                   (setf start right-start))
                            (progn (walk right-start end)
                                   (setf end left-end)))))))
    (walk 0 (length vector)))
  vector)
(defun quicksort-sorter (partition pivot)
  "A sorter with the (VECTOR LESS &key KEY) interface of earlier chapters."
  (lambda (vector less &key (key #'identity))
    (quicksort-vector vector less :key key :partition partition
                                  :pivot (if (eql pivot :random) (random-pivot-rule 7) pivot))))

(deftest test-quicksorts
  (check (for-all ((xs (gen-list (gen-integer 0 8) :max-length 40)))
           (let ((expected (coerce (sort (copy-list xs) #'<) 'vector)))
             (loop for partition in (list #'lomuto-partition #'hoare-partition
                                          #'three-way-partition)
                   always (loop for pivot in (list #'last-pivot #'middle-pivot
                                                   #'median-of-three-pivot :random)
                                always (equalp (funcall (quicksort-sorter partition pivot)
                                                        (coerce xs 'vector) #'<)
                                               expected))))))
  ;; The median of three, on every arrangement including ties.
  (dolist (values (all-lists '(1 2 3) 3))
    (when (= (length values) 3)
      (let* ((v (coerce values 'vector))
             (m (median-index v 0 1 2 #'< #'identity)))
        (check (= (aref v m) (second (sort (copy-list values) #'<)))))))
  ;; None of the three is stable.
  (dolist (partition (list #'lomuto-partition #'hoare-partition #'three-way-partition))
    (check (not (for-all ((keys (gen-list (gen-integer 0 3) :max-length 8)))
                  (sorts-like-stable-sort-p
                   (quicksort-sorter partition #'middle-pivot)
                   (loop for k in keys for tag from 0 collect (cons k tag))))))))
(defun ranges-visited (split)
  "The ranges QUICKSORT-VECTOR partitions, in order, when SPLIT dictates the parts.
Both parts SPLIT returns must be smaller than the range, or the sort never ends."
  (let ((visited '()))
    (quicksort-vector (make-array 8 :initial-element 0) #'<
                      :pivot #'last-pivot
                      :partition (lambda (vector start end pivot less key)
                                   (declare (ignore vector pivot less key))
                                   (push (list start end) visited)
                                   (funcall split start end)))
    (reverse visited)))

(deftest test-smaller-side-first
  ;; A stand-in partition makes the order of the recursion visible.
  (check (equal (ranges-visited (lambda (start end)
                                  (values (min (1- end) (+ start 2)) (min end (+ start 3)))))
                '((0 8) (0 2) (3 8) (6 8) (3 5))))
  (check (equal (ranges-visited (lambda (start end)
                                  (values (max start (- end 3)) (max (1+ start) (- end 2)))))
                '((0 8) (6 8) (0 5) (3 5) (0 2)))))

(deftest test-random-pivot-rule
  (let* ((rule (random-pivot-rule 7))
         (draws (loop repeat 200 collect (funcall rule #() 10 20 #'< #'identity))))
    (check (every (lambda (i) (<= 10 i 19)) draws))
    (check (= (length (remove-duplicates draws)) 10))))

(deftest test-quicksort-exact-counts
  ;; Averaged over all orders, Lomuto with the last pivot meets the formula exactly.
  (loop for n from 1 to 7
        for sorter = (quicksort-sorter #'lomuto-partition #'last-pivot)
        do (let ((total 0)
                 (orders 0))
             (map-permutations
              (lambda (list)
                (incf orders)
                (incf total (comparisons-used sorter (coerce list 'vector))))
              (loop for i below n collect i))
             (check (= (/ total orders) (quicksort-average-formula n)))))
  ;; Sorted input, and input with all keys equal: quadratic for Lomuto.
  (let ((sorter (quicksort-sorter #'lomuto-partition #'last-pivot))
        (sorted (coerce (loop for i below 1000 collect i) 'vector))
        (equal-keys (make-array 1000 :initial-element 5)))
    (check (= (comparisons-used sorter sorted) 499500))
    (check (= (comparisons-used sorter equal-keys) 499500))
    ;; Three-way: one pass, two tests per element, finished.
    (check (= (comparisons-used (quicksort-sorter #'three-way-partition #'last-pivot)
                                equal-keys)
              2000))))
(defun quicksort-table-row (input)
  (loop for partition in (list #'lomuto-partition #'hoare-partition #'three-way-partition)
        collect (comparisons-used (quicksort-sorter partition #'median-of-three-pivot)
                                  input)))

(deftest test-quicksort-table
  (check (equal (list (quicksort-table-row (shuffled-vector 1000 1))
                      (quicksort-table-row (coerce (loop for i below 1000 collect i) 'vector))
                      (quicksort-table-row (map 'vector (lambda (x) (mod x 4))
                                                (shuffled-vector 1000 1)))
                      (quicksort-table-row (make-array 1000 :initial-element 5)))
                '((10511 12106 16990) (9032 10031 38452)
                  (128984 10727 3511) (502497 10431 2003)))))
(defun antiquicksort (sorter n)
  "Run SORTER on the items 0 .. N-1, deciding their values as it compares them.
Returns (values INPUT comparisons), where INPUT provokes that same run."
  (let* ((undecided n)
         (value (make-array n :initial-element undecided))
         (frozen 0)
         (candidate nil)
         (comparisons 0))
    (flet ((less (x y)
             (incf comparisons)
             (when (and (= (aref value x) undecided) (= (aref value y) undecided))
               ;; One must be decided: the one that looks like a pivot.
               (setf (aref value (if (eql x candidate) x y)) frozen)
               (incf frozen))
             (cond ((= (aref value x) undecided) (setf candidate x))
                   ((= (aref value y) undecided) (setf candidate y)))
             (< (aref value x) (aref value y))))
      (funcall sorter (coerce (loop for i below n collect i) 'vector) #'less))
    (values value comparisons)))

(deftest test-antiquicksort
  (dolist (partition (list #'lomuto-partition #'hoare-partition #'three-way-partition))
    (dolist (pivot (list #'middle-pivot #'median-of-three-pivot :random))
      (let ((sorter (quicksort-sorter partition pivot)))
        (multiple-value-bind (input comparisons) (antiquicksort sorter 1000)
          ;; The values are frozen into an ordinary input that replays the same run.
          (check (= (comparisons-used sorter input) comparisons))
          (check (> comparisons 100000)))))))
(defun introspective-sort (vector less &key (key #'identity))
  "Quicksort that falls back to merge sort when the recursion gets too deep."
  (labels ((walk (start end depth)
             (cond ((< (- end start) 2))
                   ((zerop depth)
                    (replace vector (merge-sort-vector (subseq vector start end) less :key key)
                             :start1 start))
                   (t (multiple-value-bind (left-end right-start)
                          (hoare-partition
                           vector start end
                           (median-of-three-pivot vector start end less key) less key)
                        (walk start left-end (1- depth))
                        (walk right-start end (1- depth)))))))
    (walk 0 (length vector) (* 2 (integer-length (length vector)))))
  vector)

(deftest test-introspective-sort
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 60)))
           (equalp (introspective-sort (coerce xs 'vector) #'<)
                   (coerce (sort (copy-list xs) #'<) 'vector))))
  (multiple-value-bind (input comparisons) (antiquicksort #'introspective-sort 4096)
    (check (= (comparisons-used #'introspective-sort input) comparisons))
    ;; Every value got decided: the fallback really did compare the deep ranges.
    (check (= (length (remove-duplicates input)) 4096))
    (check (< comparisons (* 4 4096 12)))
    ;; This input reaches the fallback, so check the RESULT there too.
    ;; One item may stay undecided, so compare with a sorted copy, not with 0 .. n-1.
    (check (equalp (introspective-sort (copy-seq input) #'<)
                   (sort (copy-seq input) #'<))))
  ;; The same attack on the unguarded sort costs far more.
  (check (> (nth-value 1 (antiquicksort
                          (quicksort-sorter #'hoare-partition #'median-of-three-pivot)
                          4096))
            (* 16 4096 12))))
