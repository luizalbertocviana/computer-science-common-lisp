(in-package :cs)

(defun selection-sort-vector (vector less &key (key #'identity))
  "Sort VECTOR in place. Returns (values VECTOR exchanges). Not stable."
  (let ((n (length vector))
        (exchanges 0))
    (loop for i below (1- n)
          do (let ((best i))
               (loop for j from (1+ i) below n
                     when (funcall less (funcall key (aref vector j))
                                   (funcall key (aref vector best)))
                       do (setf best j))
               (unless (= best i)
                 (rotatef (aref vector i) (aref vector best))
                 (incf exchanges))))
    (values vector exchanges)))
(defun bubble-sort-vector (vector less &key (key #'identity))
  "Sort VECTOR in place. Returns (values VECTOR exchanges passes). Stable."
  (let ((exchanges 0)
        (passes 0))
    (loop for end from (1- (length vector)) downto 1
          do (let ((clean t))
               (incf passes)
               (loop for i below end
                     when (funcall less (funcall key (aref vector (1+ i)))
                                   (funcall key (aref vector i)))
                       do (rotatef (aref vector i) (aref vector (1+ i)))
                          (incf exchanges)
                          (setf clean nil))
               (when clean (return))))
    (values vector exchanges passes)))
(defun insertion-sort-vector (vector less &key (key #'identity) (gap 1))
  "Insertion sort in place with step GAP. Returns (values VECTOR shifts). Stable if GAP is 1."
  (check-type gap (integer 1))
  (let ((shifts 0))
    (loop for i from gap below (length vector)
          do (let* ((x (aref vector i))
                    (x-key (funcall key x))
                    (j i))
               (loop while (and (>= j gap)
                                (funcall less x-key (funcall key (aref vector (- j gap)))))
                     do (setf (aref vector j) (aref vector (- j gap)))
                        (decf j gap)
                        (incf shifts))
               (setf (aref vector j) x)))
    (values vector shifts)))

(defun binary-insertion-sort-vector (vector less &key (key #'identity))
  "Insertion sort that finds each position with PARTITION-POINT. Stable."
  (loop for i from 1 below (length vector)
        do (let* ((x (aref vector i))
                  (x-key (funcall key x))
                  (place (partition-point
                          (lambda (j) (funcall less x-key (funcall key (aref vector j))))
                          0 i)))
             ;; REPLACE copies overlapping regions of one vector correctly.
             (replace vector vector :start1 (1+ place) :start2 place :end2 i)
             (setf (aref vector place) x)))
  vector)
(defun inversion-count (sequence less)
  "Inversions by direct definition, in quadratic time. (Chapter 50 has a faster way.)"
  (let ((v (coerce sequence 'vector)))
    (loop for i below (length v)
          sum (loop for j from (1+ i) below (length v)
                    count (funcall less (aref v j) (aref v i))))))

(defun cycle-count (permutation)
  "The number of cycles of a vector holding 0 .. n-1 in some order."
  (let ((seen (make-array (length permutation) :element-type 'bit :initial-element 0)))
    (loop for start below (length permutation)
          count (when (zerop (sbit seen start))
                  (loop for i = start then (aref permutation i)
                        while (zerop (sbit seen i))
                        do (setf (sbit seen i) 1))
                  t))))

(defun bubble-passes-formula (vector less)
  "For length n >= 2: min(n-1, 1 + the most larger elements standing left of any element)."
  (let ((n (length vector)))
    (min (1- n)
         (1+ (loop for j below n
                   maximize (loop for i below j
                                  count (funcall less (aref vector j) (aref vector i))))))))

(deftest test-exact-costs
  ;; Every permutation of 0 .. n-1 for n up to 7.
  (loop for n from 2 to 7
        do (map-permutations
            (lambda (list)
              (let* ((input (coerce list 'vector))
                     (inversions (inversion-count input #'<))
                     (sorted (coerce (loop for i below n collect i) 'vector)))
                (multiple-value-bind (v exchanges)
                    (selection-sort-vector (copy-seq input) #'<)
                  (check (equalp v sorted))
                  (check (= exchanges (- n (cycle-count input)))))
                (multiple-value-bind (v exchanges passes)
                    (bubble-sort-vector (copy-seq input) #'<)
                  (check (equalp v sorted))
                  (check (= exchanges inversions))
                  (check (= passes (bubble-passes-formula input #'<))))
                (multiple-value-bind (v shifts)
                    (insertion-sort-vector (copy-seq input) #'<)
                  (check (equalp v sorted))
                  (check (= shifts inversions)))))
            (loop for i below n collect i))))

(deftest test-comparison-counts
  (loop for n from 0 to 40
        for input = (coerce (loop for i below n collect (mod (* 17 i) 41)) 'vector)
        do (let ((comparisons 0))
             (flet ((counting (a b) (incf comparisons) (< a b)))
               (selection-sort-vector (copy-seq input) #'counting)
               (check (= comparisons (/ (* n (max 0 (1- n))) 2)))
               (setf comparisons 0)
               (binary-insertion-sort-vector (copy-seq input) #'counting)
               (check (<= comparisons (loop for i from 1 below n
                                            sum (integer-length i))))))))
(defun sorts-like-stable-sort-p (sorter items)
  "Does SORTER agree with STABLE-SORT on ITEMS, a list of (key . tag) conses?"
  (equalp (funcall sorter (coerce items 'vector) #'< :key #'car)
          (stable-sort (coerce items 'vector) #'< :key #'car)))

(deftest test-stability
  (check (for-all ((keys (gen-list (gen-integer 0 3) :max-length 10)))
           (let ((items (loop for k in keys for tag from 0 collect (cons k tag))))
             (and (sorts-like-stable-sort-p #'bubble-sort-vector items)
                  (sorts-like-stable-sort-p #'insertion-sort-vector items)
                  (sorts-like-stable-sort-p #'binary-insertion-sort-vector items)))))
  ;; Selection sort: the long exchange carries the first 2 past the second.
  (let ((items '((2 . :a) (2 . :b) (1 . :c))))
    (check (not (sorts-like-stable-sort-p #'selection-sort-vector items)))))
(defun halving-gaps (n)
  "Shell's original gaps: n/2, n/4, ..., 1."
  (loop for h = (floor n 2) then (floor h 2)
        while (> h 0)
        collect h))

(defun knuth-gaps (n)
  "1, 4, 13, 40, ... below N, largest first."
  (let ((gaps '()))
    (loop for h = 1 then (1+ (* 3 h))
          while (< h n)
          do (push h gaps))
    gaps))

(defun ciura-gaps (n)
  "Ciura's experimentally found gaps (at most 701) that are below N."
  (remove-if (lambda (h) (>= h n)) '(701 301 132 57 23 10 4 1)))

(defun shell-sort-vector (vector less &key (key #'identity) (gaps #'ciura-gaps))
  "Sort in place with the gaps (GAPS length), which must end in 1. Returns
(values VECTOR shifts). Not stable."
  (let ((sequence (funcall gaps (length vector)))
        (total 0))
    (assert (or (< (length vector) 2) (eql (car (last sequence)) 1)))
    (dolist (h sequence)
      (incf total (nth-value 1 (insertion-sort-vector vector less :key key :gap h))))
    (values vector total)))

(defun h-sorted-p (vector h less)
  (loop for i from h below (length vector)
        never (funcall less (aref vector i) (aref vector (- i h)))))

(deftest test-shell-sort
  (check (equal (knuth-gaps 100) '(40 13 4 1)))
  (check (equal (halving-gaps 20) '(10 5 2 1)))
  ;; "Below N" means strictly below: a gap equal to N is left out.
  (check (equal (knuth-gaps 40) '(13 4 1)))
  (check (equal (ciura-gaps 57) '(23 10 4 1)))
  ;; The checker must be able to say no.
  (check (h-sorted-p #(3 1 4 2) 2 #'<))
  (check (not (h-sorted-p #(3 1 4 2) 1 #'<)))
  (check (for-all ((xs (gen-list (gen-integer -20 20) :max-length 60)))
           (let ((expected (coerce (sort (copy-list xs) #'<) 'vector)))
             (loop for gaps in (list #'halving-gaps #'knuth-gaps #'ciura-gaps)
                   always (equalp (shell-sort-vector (coerce xs 'vector) #'< :gaps gaps)
                                  expected)))))
  ;; An h-sorted vector stays h-sorted after it is k-sorted.
  (check (for-all ((xs (gen-list (gen-integer 0 30) :max-length 30))
                   (h (gen-integer 1 7))
                   (k (gen-integer 1 7)))
           (let ((v (coerce xs 'vector)))
             (insertion-sort-vector v #'< :gap h)
             (insertion-sort-vector v #'< :gap k)
             (and (h-sorted-p v h #'<) (h-sorted-p v k #'<)))))
  ;; Not stable.
  (check (not (sorts-like-stable-sort-p
               (lambda (v less &key key)
                 (shell-sort-vector v less :key key :gaps (lambda (n)
                                                            (declare (ignore n))
                                                            '(2 1))))
               '((2 . :a) (2 . :b) (1 . :c))))))
(defun interleaved-halves (n)
  "For even N: 0, N/2, 1, N/2+1, ... Each parity class is already sorted."
  (coerce (loop for i below (floor n 2) collect i collect (+ (floor n 2) i)) 'vector))

(deftest test-halving-gaps-bad-case
  (dolist (n '(8 64 256 1024))
    (let ((half (floor n 2)))
      (check (= (nth-value 1 (shell-sort-vector (interleaved-halves n) #'<
                                                :gaps #'halving-gaps))
                (/ (* half (1- half)) 2))))))
(defun shuffled-vector (n seed)
  "0 .. N-1 in a pseudo-random order fixed by SEED (Fisher-Yates)."
  (let ((v (coerce (loop for i below n collect i) 'vector))
        (rng (make-rng seed)))
    (loop for i from (1- n) downto 1
          do (rotatef (aref v i) (aref v (random-below rng (1+ i)))))
    v))

(defun comparisons-used (sorter input)
  (let ((count 0))
    (funcall sorter (copy-seq input) (lambda (a b) (incf count) (< a b)))
    count))

(defun elementary-sort-comparisons (input)
  (loop for sorter in (list #'selection-sort-vector #'bubble-sort-vector
                            #'insertion-sort-vector #'binary-insertion-sort-vector
                            #'shell-sort-vector)
        collect (comparisons-used sorter input)))

(deftest test-comparison-table
  (check (equal (elementary-sort-comparisons (shuffled-vector 1000 1))
                '(499500 499094 247623 8571 13079)))
  (check (equal (elementary-sort-comparisons (coerce (loop for i below 1000 collect i) 'vector))
                '(499500 999 999 7987 6771))))
(deftest test-standard-sorting
  (let* ((scores (list (cons "Ann" 82) (cons "Bo" 91) (cons "Cy" 82) (cons "Di" 91)))
         ;; Sort a COPY, and keep the RESULT: the argument may be left in any state.
         (ranked (stable-sort (copy-list scores) #'> :key #'cdr)))
    (check (equal (mapcar #'car ranked) '("Bo" "Di" "Ann" "Cy")))
    (check (equal (mapcar #'car scores) '("Ann" "Bo" "Cy" "Di")))))
