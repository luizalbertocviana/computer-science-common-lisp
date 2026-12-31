(in-package :cs)

(defun distinct-integers (vector k)
  (let ((seen (make-array k :element-type 'bit :initial-element 0)))
    (loop for x across vector
          do (setf (sbit seen x) 1))
    (loop for x below k
          when (= (sbit seen x) 1) collect x)))

(defun make-range-counter (vector k)
  "A function of A and B (0 <= A <= B < K) counting the elements in [A, B]."
  (let ((starts (count-starts vector #'identity 0 (1- k))))
    (lambda (a b)
      (- (aref starts (1+ b)) (aref starts a)))))

(defun sort-dates (dates)
  (counting-sort (counting-sort (coerce dates 'vector) :key #'cdr :low 1 :high 31)
                 :key #'car :low 1 :high 12))

(defun chunked-counting-sort (vector k p &key (key #'identity))
  "Stable sort by keys in [0, K), counting in P chunks."
  (let* ((n (length vector))
         (bounds (loop for w to p collect (floor (* w n) p)))
         (tables (loop repeat p collect (make-array k :initial-element 0)))
         (result (make-array n))
         (position 0))
    (loop for table in tables
          for (start end) on bounds
          do (loop for i from start below end
                   do (incf (aref table (funcall key (aref vector i))))))
    ;; Turn each count into that worker's first position for that key.
    (dotimes (j k)
      (dolist (table tables)
        (let ((count (aref table j)))
          (setf (aref table j) position)
          (incf position count))))
    (loop for table in tables
          for (start end) on bounds
          do (loop for i from start below end
                   do (let* ((x (aref vector i))
                             (j (funcall key x)))
                        (setf (aref result (aref table j)) x)
                        (incf (aref table j)))))
    result))

(deftest test-solutions-60
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30))
                   (a (gen-integer 0 9))
                   (width (gen-integer 0 9))
                   (p (gen-integer 1 6)))
           (let ((v (coerce xs 'vector))
                 (b (min 9 (+ a width)))
                 (items (coerce (loop for x in xs for tag from 0 collect (cons x tag))
                                'vector)))
             (and (equal (distinct-integers v 10)
                         (sort (remove-duplicates xs) #'<))
                  (= (funcall (make-range-counter v 10) a b)
                     (count-if (lambda (x) (<= a x b)) xs))
                  (equalp (chunked-counting-sort items 10 p :key #'car)
                          (counting-sort items :key #'car))))))
  (check (equalp (sort-dates '((3 . 9) (1 . 31) (3 . 1) (12 . 2) (1 . 4)))
                 #((1 . 4) (1 . 31) (3 . 1) (3 . 9) (12 . 2)))))
(in-package :cs)

(defun sort-below-square (vector)
  (let ((n (length vector)))
    (counting-sort (counting-sort vector :key (lambda (x) (mod x n)) :low 0 :high (1- n))
                   :key (lambda (x) (floor x n)) :low 0 :high (1- n))))

(defun lsd-sort-fixed-strings (vector width)
  (let ((result vector))
    (loop for position from (1- width) downto 0
          do (setf result (counting-sort result
                                         :key (lambda (s) (char-code (char s position)))
                                         :low 0 :high 255)))
    result))

(defun sort-times (times)
  (let ((result (coerce times 'vector)))
    (loop for (field limit) in (list (list #'third 59) (list #'second 59) (list #'first 23))
          do (setf result (counting-sort result :key field :low 0 :high limit)))
    result))

(defun string-quicksort (vector)
  "Sort a vector of strings in place."
  (labels ((walk (start end position)
             (when (> (- end start) 1)
               (let ((digit (lambda (s) (string-digit s position)))
                     (middle (floor (+ start end) 2)))
                 (multiple-value-bind (low high)
                     (three-way-partition vector start end middle #'< digit)
                   ;; The equal part is [LOW, HIGH); it shares this digit.
                   (let ((pivot (funcall digit (aref vector low))))
                     (walk start low position)
                     (when (plusp pivot)
                       (walk low high (1+ position)))
                     (walk high end position)))))))
    (walk 0 (length vector) 0))
  vector)

(deftest test-solutions-60-radix
  (loop for n from 1 to 30
        for v = (random-keys n (* n n) n)
        do (check (equalp (sort-below-square v) (sort (copy-seq v) #'<))))
  (let ((words (vector "cab" "abc" "bca" "aab" "abc")))
    (check (equalp (lsd-sort-fixed-strings words 3) (sort (copy-seq words) #'string<))))
  (check (equalp (sort-times '((23 0 1) (0 59 59) (23 0 0) (1 0 0)))
                 #((0 59 59) (1 0 0) (23 0 0) (23 0 1))))
  (loop for seed from 1 to 60
        for words = (random-words (mod (* 11 seed) 70) seed)
        do (check (equalp (string-quicksort (copy-seq words))
                          (sort (copy-seq words) #'string<)))))
(defun sort-squares-of-uniform (vector)
  (bucket-sort vector :spread #'sqrt))

(deftest test-solutions-60-bucket
  (let ((v (map 'vector (lambda (u) (expt (/ u 100000d0) 2)) (random-keys 2000 100000 4))))
    (flet ((comparisons (spread)
             (let ((count 0))
               (check (equalp (bucket-sort v :spread spread
                                             :less (lambda (a b) (incf count) (< a b)))
                              (sort (copy-seq v) #'<)))
               count)))
      (check (equalp (sort-squares-of-uniform v) (sort (copy-seq v) #'<)))
      (check (< (comparisons #'sqrt) 2000))
      (check (> (comparisons #'identity) (* 2 (comparisons #'sqrt)))))))
