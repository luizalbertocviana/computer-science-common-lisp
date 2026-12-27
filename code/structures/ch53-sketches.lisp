(in-package :cs)

(defun mix64 (x &optional (seed 0))
  "A fixed 64-bit scrambling of the integer X. Not cryptographic."
  (flet ((w (v) (ldb (byte 64 0) v)))
    (let* ((z (w (+ x (* (1+ seed) #x9E3779B97F4A7C15))))
           (z (w (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
           (z (w (* (logxor z (ash z -27)) #x94D049BB133111EB))))
      (logxor z (ash z -31)))))

(defstruct (bloom (:constructor %make-bloom (k bits))) k bits)

(defun make-bloom (m k)
  (%make-bloom k (make-array m :element-type 'bit :initial-element 0)))

(defun bloom-add (b x)
  (dotimes (i (bloom-k b))
    (setf (bit (bloom-bits b) (mod (mix64 x i) (length (bloom-bits b)))) 1)))

(defun bloom-maybe-p (b x)
  (loop for i below (bloom-k b)
        always (= 1 (bit (bloom-bits b) (mod (mix64 x i) (length (bloom-bits b)))))))

(defun make-count-min (depth width)
  (make-array (list depth width) :initial-element 0))

(defun cm-add (sketch x &optional (count 1))
  (dotimes (i (array-dimension sketch 0))
    (incf (aref sketch i (mod (mix64 x i) (array-dimension sketch 1))) count)))

(defun cm-estimate (sketch x)
  (loop for i below (array-dimension sketch 0)
        minimize (aref sketch i (mod (mix64 x i) (array-dimension sketch 1)))))

(defun make-hll (p)
  "2^P registers, 7 <= P <= 16."
  (check-type p (integer 7 16))
  (make-array (ash 1 p) :initial-element 0))

(defun hll-add (registers x)
  (let* ((p (1- (integer-length (length registers))))
         (h (mix64 x))
         (j (ldb (byte p (- 64 p)) h))
         (rest (ldb (byte (- 64 p) 0) h))
         (rank (1+ (- (- 64 p) (integer-length rest)))))
    (setf (svref registers j) (max (svref registers j) rank))))

(defun hll-estimate (registers)
  (let* ((m (length registers))
         (alpha (/ 0.7213d0 (+ 1 (/ 1.079d0 m))))
         (raw (/ (* alpha m m)
                 (loop for r across registers sum (expt 2d0 (- r)))))
         (empty (count 0 registers)))
    (if (and (<= raw (* 2.5d0 m)) (plusp empty))
        (* m (log (/ (float m 1d0) empty)))     ; linear counting for small sets
        raw)))
(deftest test-bloom
  (let ((b (make-bloom 9600 7)))
    (dotimes (i 1000) (bloom-add b i))
    (check (loop for i below 1000 always (bloom-maybe-p b i)))
    (let ((predicted (expt (- 1 (exp (/ (* -7 1000) 9600d0))) 7))
          (observed (/ (loop for i from 1000 below 101000 count (bloom-maybe-p b i))
                       100000d0)))
      (check (< (* 0.7 predicted) observed (* 1.3 predicted))))))

(deftest test-count-min
  (let ((sketch (make-count-min 4 200))
        (truth (make-hash-table))
        (rng (make-rng 53))
        (total 5000))
    (dotimes (i total)
      (let ((x (random-below rng (1+ (random-below rng 1000)))))
        (cm-add sketch x)
        (incf (gethash x truth 0))))
    (check (loop for x being the hash-keys of truth using (hash-value n)
                 always (>= (cm-estimate sketch x) n)))
    (check (<= (loop for x being the hash-keys of truth using (hash-value n)
                     count (> (cm-estimate sketch x) (+ n (/ (* 2.72 total) 200))))
               (* 0.05 (hash-table-count truth))))))

(deftest test-hll
  (dolist (n '(0 10 100 1000 10000 100000))
    (let ((r (make-hll 10)))
      (dotimes (i n) (hll-add r i))
      (dotimes (i n) (hll-add r i))              ; repeats change nothing
      ;; Four standard errors of 1.04/sqrt(1024).
      (check (<= (abs (- (hll-estimate r) n)) (* 0.13 n)))))
  (let ((a (make-hll 8))
        (b (make-hll 8))
        (both (make-hll 8)))
    (dotimes (i 3000) (hll-add a i) (hll-add both i))
    (loop for i from 2000 below 7000 do (hll-add b i) (hll-add both i))
    (check (equalp (map 'vector #'max a b) both))))
