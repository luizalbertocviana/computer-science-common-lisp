(in-package :cs)

(defun sift-down-range (vector base i size less key)
  "Restore the max-heap of SIZE elements at BASE below relative position I."
  (let* ((x (aref vector (+ base i)))
         (x-key (funcall key x)))
    (loop for child = (1+ (* 2 i))
          while (< child size)
          do (when (and (< (1+ child) size)
                        (funcall less (funcall key (aref vector (+ base child)))
                                 (funcall key (aref vector (+ base child 1)))))
               (incf child))
             (unless (funcall less x-key (funcall key (aref vector (+ base child))))
               (return))
             (setf (aref vector (+ base i)) (aref vector (+ base child))
                   i child))
    (setf (aref vector (+ base i)) x)))

(defun heapsort-range (vector start end less key &key (sift #'sift-down-range)
                                                      (count (max 0 (- end start 1))))
  "Heapsort [START,END) in place. After COUNT extractions, stop."
  (let ((size (- end start)))
    (loop for i from (1- (floor size 2)) downto 0
          do (funcall sift vector start i size less key))
    (loop repeat count
          do (decf size)
             (rotatef (aref vector start) (aref vector (+ start size)))
             (funcall sift vector start 0 size less key)))
  vector)

(defun heapsort-vector (vector less &key (key #'identity))
  "Sort VECTOR in place. Not stable."
  (heapsort-range vector 0 (length vector) less key))

(defun max-heap-p (vector less &key (key #'identity) (size (length vector)))
  (loop for i from 1 below size
        never (funcall less (funcall key (aref vector (floor (1- i) 2)))
                       (funcall key (aref vector i)))))
(defun leaf-search-sift (vector base i size less key)
  "Like SIFT-DOWN-RANGE, but search down to a leaf first, then climb. With distinct
keys the result is identical; equal keys may be arranged differently."
  (let ((j i))
    (loop for child = (1+ (* 2 j))
          while (< child size)
          do (when (and (< (1+ child) size)
                        (funcall less (funcall key (aref vector (+ base child)))
                                 (funcall key (aref vector (+ base child 1)))))
               (incf child))
             (setf j child))
    (let* ((x (aref vector (+ base i)))
           (x-key (funcall key x)))
      (loop while (and (> j i)
                       (funcall less (funcall key (aref vector (+ base j))) x-key))
            do (setf j (floor (1- j) 2)))
      ;; Put X at J and move each element of the path above it up one place.
      (let ((carry (aref vector (+ base j))))
        (setf (aref vector (+ base j)) x)
        (loop while (> j i)
              do (setf j (floor (1- j) 2))
                 (rotatef carry (aref vector (+ base j))))))))

(defun bottom-up-heapsort (vector less &key (key #'identity))
  (heapsort-range vector 0 (length vector) less key :sift #'leaf-search-sift))
(deftest test-heapsorts
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 50)))
           (let ((expected (coerce (sort (copy-list xs) #'<) 'vector)))
             (and (equalp (heapsort-vector (coerce xs 'vector) #'<) expected)
                  (equalp (bottom-up-heapsort (coerce xs 'vector) #'<) expected)))))
  ;; A heap after building, and only then.
  (check (max-heap-p #(9 8 2 3 5) #'<))
  (check (not (max-heap-p #(3 9 2 8 5) #'<)))
  (check (equalp (heapsort-range (vector 3 9 2 8 5) 0 5 #'< #'identity :count 0)
                 #(9 8 2 3 5)))
  ;; Only the requested range is touched, and the key is used.
  (dolist (sift (list #'sift-down-range #'leaf-search-sift))
    (check (equalp (heapsort-range (vector 9 7 5 3 1 8) 1 5 #'< #'identity :sift sift)
                   #(9 1 3 5 7 8)))
    (check (equalp (heapsort-range (vector '(:a . 2) '(:b . 1)) 0 2 #'< #'cdr :sift sift)
                   #((:b . 1) (:a . 2)))))
  ;; Not stable.
  (dolist (sorter (list #'heapsort-vector #'bottom-up-heapsort))
    (check (not (for-all ((keys (gen-list (gen-integer 0 2) :max-length 8)))
                  (sorts-like-stable-sort-p
                   sorter (loop for k in keys for tag from 0 collect (cons k tag))))))))

(deftest test-sifts-agree-on-distinct-keys
  (loop for seed from 1 to 200
        for n = (mod seed 40)
        do (check (equalp (heapsort-range (shuffled-vector n seed) 0 n #'< #'identity :count 0)
                          (heapsort-range (shuffled-vector n seed) 0 n #'< #'identity
                                          :count 0 :sift #'leaf-search-sift)))))
(defun heapsort-comparison-bound (n)
  "2n to build, then two per level of a heap of m elements, for m below N."
  (+ (* 2 n)
     (* 2 (loop for m from 1 below n sum (1- (integer-length m))))))

(deftest test-heapsort-counts
  (check (for-all ((xs (gen-list (gen-integer 0 40) :max-length 120)))
           (let ((v (coerce xs 'vector)))
             (and (<= (comparisons-used #'heapsort-vector v)
                      (heapsort-comparison-bound (length v)))
                  (<= (comparisons-used #'bottom-up-heapsort v)
                      (heapsort-comparison-bound (length v)))))))
  ;; All keys equal: every sift stops at once.
  (check (<= (comparisons-used #'heapsort-vector (make-array 1000 :initial-element 5))
             3000))
  (check (equal (loop for input in (list (shuffled-vector 1000 1)
                                         (coerce (loop for i below 1000 collect i) 'vector)
                                         (make-array 1000 :initial-element 5))
                      collect (list (comparisons-used #'heapsort-vector input)
                                    (comparisons-used #'bottom-up-heapsort input)))
                '((16793 10323) (17583 10379) (2994 10458)))))
(defun sort-largest (vector k less &key (key #'identity))
  "Rearrange VECTOR so that its last K elements are the K largest, in order."
  (heapsort-range vector 0 (length vector) less key
                  :count (max 0 (min k (1- (length vector))))))

(deftest test-sort-largest
  (check (for-all ((xs (gen-list (gen-integer 0 30) :max-length 30))
                   (k (gen-integer 0 35)))
           (let* ((v (sort-largest (coerce xs 'vector) k #'<))
                  (kept (min k (length xs))))
             (and (equal (coerce (subseq v (- (length v) kept)) 'list)
                         (nthcdr (- (length xs) kept) (sort (copy-list xs) #'<)))
                  (equal (sort (coerce v 'list) #'<) (sort (copy-list xs) #'<))))))
  (check (< (comparisons-used (lambda (v less) (sort-largest v 10 less))
                              (shuffled-vector 1000 1))
            2500)))
(defun in-place-introsort (vector less &key (key #'identity))
  "Quicksort that hands deep ranges to heapsort. No buffer; not stable."
  (labels ((walk (start end depth)
             (cond ((< (- end start) 2))
                   ((zerop depth) (heapsort-range vector start end less key))
                   (t (multiple-value-bind (left-end right-start)
                          (hoare-partition
                           vector start end
                           (median-of-three-pivot vector start end less key) less key)
                        (walk start left-end (1- depth))
                        (walk right-start end (1- depth)))))))
    (walk 0 (length vector) (* 2 (integer-length (length vector)))))
  vector)

(deftest test-in-place-introsort
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 60)))
           (equalp (in-place-introsort (coerce xs 'vector) #'<)
                   (coerce (sort (copy-list xs) #'<) 'vector))))
  ;; The adversary drives it into the fallback: check the result and the cost.
  (multiple-value-bind (input comparisons) (antiquicksort #'in-place-introsort 4096)
    (check (= (comparisons-used #'in-place-introsort input) comparisons))
    ;; Every value got decided: the fallback really did compare the deep ranges.
    (check (= (length (remove-duplicates input)) 4096))
    (check (< comparisons (* 5 4096 12)))
    (check (equalp (in-place-introsort (copy-seq input) #'<)
                   (sort (copy-seq input) #'<)))))
