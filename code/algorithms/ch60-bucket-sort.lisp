(in-package :cs)

(defun bucket-sort (vector &key (low 0) (high 1) (spread #'identity) (less #'<)
                                 (buckets (max 1 (length vector))))
  "A new vector: the reals of VECTOR in order. SPREAD must be non-decreasing and map
every element into [LOW, HIGH]; it is used only to choose the bucket."
  (check-type buckets (integer 1))
  (assert (< low high))
  (flet ((bucket (x)
           (let ((s (funcall spread x)))
             (unless (<= low s high)
               (error "~S is outside [~S, ~S]." s low high))
             (min (1- buckets) (floor (* buckets (- s low)) (- high low))))))
    (let* ((result (counting-sort vector :key #'bucket :low 0 :high (1- buckets)))
           (starts (count-starts result #'bucket 0 (1- buckets))))
      (loop for b below buckets
            for start = (aref starts b)
            for size = (- (aref starts (1+ b)) start)
            when (> size 1)
              do (insertion-sort-vector
                  (make-array size :displaced-to result :displaced-index-offset start)
                  less))
      result)))

(defun sum-of-squared-bucket-sizes (assignment n)
  "ASSIGNMENT lists a bucket number in [0, N) for each element."
  (let ((sizes (make-array n :initial-element 0)))
    (dolist (b assignment)
      (incf (aref sizes b)))
    (loop for s across sizes sum (* s s))))

(deftest test-bucket-sort
  ;; Exact rationals, several bucket counts, both ends of the range included.
  (check (for-all ((xs (gen-list (gen-integer 0 20) :max-length 30))
                   (buckets (gen-integer 1 25)))
           (let ((reals (mapcar (lambda (x) (/ x 20)) xs)))
             (equalp (bucket-sort (coerce reals 'vector) :buckets buckets)
                     (coerce (sort (copy-list reals) #'<) 'vector)))))
  ;; Floating point, another range.
  (let ((v (map 'vector (lambda (x) (- (/ x 7d0) 50)) (random-keys 500 700 3))))
    (check (equalp (bucket-sort v :low -50 :high 50) (sort (copy-seq v) #'<))))
  (check (equalp (bucket-sort #()) #()))
  (check (handler-case (progn (bucket-sort #(2)) nil) (simple-error () t)))
  ;; All values crowded into one bucket, in reverse order: quadratic.
  (let ((comparisons 0)
        (v (coerce (loop for i from 100 downto 1 collect (/ i 100000)) 'vector)))
    (bucket-sort v :less (lambda (a b) (incf comparisons) (< a b)))
    (check (= comparisons 4950)))
  ;; Over ALL ways of putting n elements in n buckets, the mean of the sum is 2n - 1.
  (loop for n from 1 to 5
        do (let ((total 0)
                 (ways 0))
             (labels ((each (assignment left)
                        (if (zerop left)
                            (progn (incf ways)
                                   (incf total (sum-of-squared-bucket-sizes assignment n)))
                            (dotimes (b n)
                              (each (cons b assignment) (1- left))))))
               (each '() n))
             (check (= (/ total ways) (1- (* 2 n)))))))
