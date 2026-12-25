(in-package :cs)

(defun distribution-shift-sum (left right shift weight table)
  "Add to TABLE the distribution of SHIFT + X + Y, scaled by WEIGHT, for independent X, Y."
  (loop for (x . p) in left
        do (loop for (y . q) in right
                 do (incf (gethash (+ shift x y) table 0) (* weight p q)))))

(defun quicksort-distribution (n)
  "An alist (comparisons . probability) for random-pivot quicksort on N distinct values."
  (let ((known (make-array (1+ n))))
    (dotimes (size (1+ n) (aref known n))
      (setf (aref known size)
            (if (<= size 1)
                (list (cons 0 1))
                (let ((table (make-hash-table)))
                  (dotimes (rank size)
                    (distribution-shift-sum (aref known rank) (aref known (- size 1 rank))
                                            (1- size) (/ 1 size) table))
                  (loop for k being the hash-keys of table using (hash-value p)
                        collect (cons k p))))))))

(defun distribution-mean (distribution)
  (loop for (x . p) in distribution sum (* x p)))

(defun distribution-variance (distribution)
  (let ((mean (distribution-mean distribution)))
    (loop for (x . p) in distribution sum (* p (expt (- x mean) 2)))))

(defun distribution-tail (distribution threshold)
  "Pr[X >= THRESHOLD]."
  (loop for (x . p) in distribution
        when (>= x threshold) sum p))

(defun random-pivot-sort (list rng)
  "Las Vegas quicksort of distinct reals: (values sorted-list comparisons)."
  (let ((count 0))
    (labels ((qs (items)
               (if (null items)
                   '()
                   (let* ((pivot (nth (random-below rng (length items)) items))
                          (others (remove pivot items :count 1)))
                     (incf count (length others))
                     (append (qs (remove-if-not (lambda (x) (< x pivot)) others))
                             (list pivot)
                             (qs (remove-if (lambda (x) (< x pivot)) others)))))))
      (values (qs list) count))))

(deftest test-quicksort-distribution
  (loop for n from 0 to 14
        for d = (quicksort-distribution n)
        for mean = (distribution-mean d)
        do (check (= 1 (loop for (nil . p) in d sum p)))
           (when (plusp n)
             (check (= mean (quicksort-average-formula n))))
           (when (>= n 3)
             ;; Markov and Chebyshev hold, computed exactly.
             (check (<= (distribution-tail d (* 3/2 mean)) 2/3))
             (check (<= (+ (distribution-tail d (+ mean 5))
                           (loop for (x . p) in d when (<= x (- mean 5)) sum p))
                        (/ (distribution-variance d) 25)))))
  ;; The quadratic run is possible but rare: probability 2^(n-1)/n!.
  (check (= (distribution-tail (quicksort-distribution 10) (binomial 10 2))
            (/ (expt 2 9) (factorial 10)))))

(deftest test-random-pivot-sort
  (let ((rng (make-rng 33))
        (input (iota-list 60))
        (total 0))
    (dotimes (i 400)
      (multiple-value-bind (sorted count) (random-pivot-sort input rng)
        (check (equal sorted input))
        (incf total count)))
    ;; A sample mean near the exact mean; this is a seeded experiment, not a proof.
    (check (< (abs (- (/ total 400) (quicksort-average-formula 60)))
              (/ (quicksort-average-formula 60) 10)))))
(defun matrix-vector (matrix vector)
  "MATRIX is a list of rows."
  (mapcar (lambda (row) (reduce #'+ (mapcar #'* row vector))) matrix))

(defun freivalds-round (a b c r)
  (equal (matrix-vector a (matrix-vector b r)) (matrix-vector c r)))

(defun freivalds (a b c rounds rng)
  "NIL means A*B differs from C, certainly. T means probably equal."
  (loop repeat rounds
        always (freivalds-round a b c (loop repeat (length c)
                                            collect (random-below rng 2)))))

(defun bit-vectors-of-length (n)
  (if (zerop n)
      (list '())
      (loop for tail in (bit-vectors-of-length (1- n))
            collect (cons 0 tail)
            collect (cons 1 tail))))

(defun freivalds-acceptance (a b c)
  "The exact probability that one round says equal."
  (let ((vectors (bit-vectors-of-length (length c))))
    (/ (count-if (lambda (r) (freivalds-round a b c r)) vectors)
       (length vectors))))

(deftest test-freivalds
  (let ((a '((1 2) (3 4)))
        (b '((5 6) (7 8)))
        (right '((19 22) (43 50)))
        (rng (make-rng 7)))
    (check (= (freivalds-acceptance a b right) 1))
    ;; Every single-entry corruption is accepted with probability at most 1/2.
    (dotimes (i 2)
      (dotimes (j 2)
        (dolist (delta '(-3 1 10))
          (let ((wrong (mapcar #'copy-list right)))
            (incf (nth j (nth i wrong)) delta)
            (check (= (freivalds-acceptance a b wrong) 1/2))
            (check (not (freivalds a b wrong 40 rng)))))))))
