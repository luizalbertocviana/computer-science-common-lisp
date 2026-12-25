(in-package :cs)

(defun sample-median (sample)
  (assert sample)
  (let* ((v (sort (coerce sample 'vector) #'<))
         (k (length v))
         (mid (floor k 2)))
    (if (oddp k)
        (aref v mid)
        (/ (+ (aref v (1- mid)) (aref v mid)) 2))))

(defun median-absolute-deviation (sample)
  (let ((m (sample-median sample)))
    (sample-median (mapcar (lambda (x) (abs (- x m))) sample))))

(defun fit-exponent (points)
  "Least-squares slope of log T against log n, for a list of (n . t) with positive entries."
  (assert (rest points))
  (let* ((xs (mapcar (lambda (p) (log (float (car p) 1d0))) points))
         (ys (mapcar (lambda (p) (log (float (cdr p) 1d0))) points))
         (x-bar (/ (reduce #'+ xs) (length xs)))
         (y-bar (/ (reduce #'+ ys) (length ys))))
    (/ (loop for x in xs
             for y in ys
             sum (* (- x x-bar) (- y y-bar)))
       (loop for x in xs sum (expt (- x x-bar) 2)))))

(defun ranges-overlap-p (a b)
  "A deliberately cautious screen: if the samples' ranges overlap, claim no difference."
  (and (<= (reduce #'min a) (reduce #'max b))
       (<= (reduce #'min b) (reduce #'max a))))

(defun seconds-per-call (thunk &key (minimum-seconds 0.05))
  "Double the repetition count until the run lasts MINIMUM-SECONDS.
Returns (values seconds-per-call repetitions)."
  (loop for reps = 1 then (* 2 reps)
        do (let ((start (get-internal-real-time))
                 (sink nil))
             (dotimes (i reps)
               (setf sink (funcall thunk)))
             (let ((elapsed (/ (- (get-internal-real-time) start)
                               internal-time-units-per-second)))
               (when (>= elapsed minimum-seconds)
                 (return (values (/ elapsed reps) reps (identity sink))))))))

(deftest test-robust-statistics
  (check (= (sample-median '(5 1 3)) 3))
  (check (= (sample-median '(4 1 3 2)) 5/2))
  (check (= (median-absolute-deviation '(10 11 12 13 14)) 1))
  ;; One wild run moves the mean a long way and the median not at all.
  (check (= (sample-median '(10 11 12 13 9000)) 12))
  (check (= (median-absolute-deviation '(10 11 12 13 9000)) 1))
  (check (ranges-overlap-p '(10 12 14) '(13 15 16)))
  (check (not (ranges-overlap-p '(10 11) '(12 13)))))

(deftest test-fit-exponent
  (flet ((points (cost)
           (loop for n = 64 then (* 2 n) repeat 7 collect (cons n (funcall cost n)))))
    (check (< (abs (- (fit-exponent (points (lambda (n) (* 5 n)))) 1)) 1d-9))
    (check (< (abs (- (fit-exponent (points (lambda (n) (* 3 n n)))) 2)) 1d-9))
    ;; n log n looks like a slightly super-linear power.
    (check (< 1.1 (fit-exponent (points (lambda (n) (* n (integer-length n))))) 1.25))
    ;; A large constant term hides the quadratic at small sizes.
    (check (< (fit-exponent (points (lambda (n) (+ 1000000000 (* n n))))) 0.1))))

(deftest test-seconds-per-call
  (let ((calls 0))
    (multiple-value-bind (seconds reps)
        (seconds-per-call (lambda () (incf calls)) :minimum-seconds 0.01)
      (check (plusp seconds))
      (check (= calls (1- (* 2 reps)))))))
