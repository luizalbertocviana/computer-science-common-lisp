(in-package :cs)

(defun divide-and-conquer (problem &key smallp solve divide combine)
  "DIVIDE returns a list of smaller problems; COMBINE takes their solutions as arguments."
  (labels ((walk (p)
             (if (funcall smallp p)
                 (funcall solve p)
                 (apply combine (mapcar #'walk (funcall divide p))))))
    (walk problem)))

(defun halve-range (range)
  "Split the index range (START . END), END exclusive, into two halves."
  (destructuring-bind (start . end) range
    (let ((middle (floor (+ start end) 2)))
      (list (cons start middle) (cons middle end)))))

(deftest test-divide-and-conquer
  (let ((v #(4 -2 7 1 1 9 0)))
    (check (= (divide-and-conquer (cons 0 (length v))
                                  :smallp (lambda (r) (<= (- (cdr r) (car r)) 1))
                                  :solve (lambda (r) (if (< (car r) (cdr r)) (aref v (car r)) 0))
                                  :divide #'halve-range
                                  :combine #'+)
              20))
    ;; Addition cannot see the order of the parts; concatenation can.
    (check (equal (divide-and-conquer (cons 0 (length v))
                                      :smallp (lambda (r) (<= (- (cdr r) (car r)) 1))
                                      :solve (lambda (r) (list (aref v (car r))))
                                      :divide #'halve-range
                                      :combine #'append)
                  (coerce v 'list)))))
(defun run-leaf (x)
  (let ((best (max x 0)))
    (vector x best best best)))

(defun run-join (a b)
  "The summary of a sequence made of the sequence of A followed by that of B."
  (vector (+ (svref a 0) (svref b 0))
          (max (svref a 1) (+ (svref a 0) (svref b 1)))
          (max (svref b 2) (+ (svref b 0) (svref a 2)))
          (max (svref a 3) (svref b 3) (+ (svref a 2) (svref b 1)))))

(defun max-run (vector)
  "The largest sum of a contiguous run of VECTOR, in linear time."
  (if (zerop (length vector))
      0
      (svref (divide-and-conquer
              (cons 0 (length vector))
              :smallp (lambda (r) (= (- (cdr r) (car r)) 1))
              :solve (lambda (r) (run-leaf (aref vector (car r))))
              :divide #'halve-range
              :combine #'run-join)
             3)))

(defun max-run-exhaustive (vector)
  (loop for i from 0 to (length vector)
        maximize (loop for j from i to (length vector)
                       maximize (reduce #'+ (subseq vector i j)))))

(deftest test-max-run
  (check (= (max-run #(-2 1 -3 4 -1 2 1 -5 4)) 6))
  (check (= (max-run #(-3 -1)) 0))
  (check (= (max-run #()) 0))
  (check (for-all ((xs (gen-list (gen-integer -9 9) :max-length 12)))
           (= (max-run (coerce xs 'vector))
              (max-run-exhaustive (coerce xs 'vector)))))
  ;; RUN-JOIN is associative with identity (0 0 0 0): any way of splitting will do.
  (check (for-all ((xs (gen-list (gen-integer -9 9) :max-length 12)))
           (let ((leaves (map 'list #'run-leaf xs))
                 (none (vector 0 0 0 0)))
             (equalp (reduce #'run-join leaves :initial-value none)
                     (reduce #'run-join leaves :initial-value none :from-end t))))))
(defvar *multiplications* 0)

(defun counted* (x y)
  (incf *multiplications*)
  (* x y))

(defun vector+ (a b) (map 'simple-vector #'+ a b))
(defun vector- (a b) (map 'simple-vector #'- a b))

(defun schoolbook-product (a b)
  "The product of two coefficient vectors, by all pairs."
  (if (or (zerop (length a)) (zerop (length b)))
      (vector)
      (let ((c (make-array (1- (+ (length a) (length b))) :initial-element 0)))
        (dotimes (i (length a) c)
          (dotimes (j (length b))
            (incf (svref c (+ i j)) (counted* (aref a i) (aref b j))))))))

(defun karatsuba (a b)
  "The product of two coefficient vectors of the same length, a power of two."
  (let ((n (length a)))
    (assert (and (= n (length b)) (= (logcount n) 1)))
    (if (= n 1)
        (vector (counted* (svref a 0) (svref b 0)))
        (let* ((h (floor n 2))
               (a0 (subseq a 0 h)) (a1 (subseq a h))
               (b0 (subseq b 0 h)) (b1 (subseq b h))
               (low (karatsuba a0 b0))
               (high (karatsuba a1 b1))
               (middle (vector- (vector- (karatsuba (vector+ a0 a1) (vector+ b0 b1)) low)
                                high))
               (c (make-array (1- (* 2 n)) :initial-element 0)))
          (flet ((add (part shift)
                   (dotimes (i (length part))
                     (incf (svref c (+ i shift)) (svref part i)))))
            (add low 0)
            (add middle h)
            (add high n))
          c))))

(deftest test-karatsuba
  (check (equalp (karatsuba #(1 2) #(3 4)) #(3 10 8)))
  (let ((rng (make-rng 11)))
    (loop for k from 0 to 6
          do (let* ((n (ash 1 k))
                    (a (coerce (loop repeat n collect (- (random-below rng 201) 100))
                               'simple-vector))
                    (b (coerce (loop repeat n collect (- (random-below rng 201) 100))
                               'simple-vector))
                    (slow nil))
               (let ((*multiplications* 0))
                 (setf slow (schoolbook-product a b))
                 (check (= *multiplications* (expt 4 k))))
               (let ((*multiplications* 0))
                 (check (equalp (karatsuba a b) slow))
                 (check (= *multiplications* (expt 3 k))))))))
(defun matrix-combine (op a b)
  (let ((c (make-array (array-dimensions a))))
    (dotimes (i (array-total-size a) c)
      (setf (row-major-aref c i) (funcall op (row-major-aref a i) (row-major-aref b i))))))

(defun matrix+ (a b) (matrix-combine #'+ a b))
(defun matrix- (a b) (matrix-combine #'- a b))

(defun matrix-block (m row column size)
  (let ((b (make-array (list size size))))
    (dotimes (i size b)
      (dotimes (j size)
        (setf (aref b i j) (aref m (+ row i) (+ column j)))))))

(defun naive-matrix-product (a b)
  (let* ((n (array-dimension a 0))
         (c (make-array (list n n) :initial-element 0)))
    (dotimes (i n c)
      (dotimes (j n)
        (dotimes (k n)
          (incf (aref c i j) (counted* (aref a i k) (aref b k j))))))))

(defun strassen (a b)
  "The product of two square matrices whose side is a power of two."
  (let ((n (array-dimension a 0)))
    (assert (= (logcount n) 1))
    (if (= n 1)
        (make-array '(1 1) :initial-element (counted* (aref a 0 0) (aref b 0 0)))
        (let* ((h (floor n 2))
               (a11 (matrix-block a 0 0 h)) (a12 (matrix-block a 0 h h))
               (a21 (matrix-block a h 0 h)) (a22 (matrix-block a h h h))
               (b11 (matrix-block b 0 0 h)) (b12 (matrix-block b 0 h h))
               (b21 (matrix-block b h 0 h)) (b22 (matrix-block b h h h))
               (m1 (strassen (matrix+ a11 a22) (matrix+ b11 b22)))
               (m2 (strassen (matrix+ a21 a22) b11))
               (m3 (strassen a11 (matrix- b12 b22)))
               (m4 (strassen a22 (matrix- b21 b11)))
               (m5 (strassen (matrix+ a11 a12) b22))
               (m6 (strassen (matrix- a21 a11) (matrix+ b11 b12)))
               (m7 (strassen (matrix- a12 a22) (matrix+ b21 b22)))
               (c (make-array (list n n))))
          (flet ((place (block row column)
                   (dotimes (i h)
                     (dotimes (j h)
                       (setf (aref c (+ row i) (+ column j)) (aref block i j))))))
            (place (matrix+ (matrix- (matrix+ m1 m4) m5) m7) 0 0)
            (place (matrix+ m3 m5) 0 h)
            (place (matrix+ m2 m4) h 0)
            (place (matrix+ (matrix+ (matrix- m1 m2) m3) m6) h h))
          c))))

(defun random-matrix (n rng)
  (let ((m (make-array (list n n))))
    (dotimes (i (* n n) m)
      (setf (row-major-aref m i) (- (random-below rng 19) 9)))))

(deftest test-strassen
  (let ((rng (make-rng 5)))
    (loop for k from 0 to 4
          do (let* ((n (ash 1 k))
                    (a (random-matrix n rng))
                    (b (random-matrix n rng))
                    (slow nil))
               (let ((*multiplications* 0))
                 (setf slow (naive-matrix-product a b))
                 (check (= *multiplications* (expt 8 k))))
               (let ((*multiplications* 0))
                 (check (equalp (strassen a b) slow))
                 (check (= *multiplications* (expt 7 k))))))))
(defun squared-distance (p q)
  (+ (expt (- (car p) (car q)) 2)
     (expt (- (cdr p) (cdr q)) 2)))

(defun closest-pair-exhaustive (points)
  "The least squared distance between two of POINTS (at least two), by all pairs."
  (loop for (p . rest) on points
        when rest
          minimize (loop for q in rest minimize (squared-distance p q))))

(defun closest-pair (points)
  "POINTS is a list of at least two (x . y). Returns the least squared distance, the
two points, and the most neighbours any strip point was compared with."
  (assert (rest points))
  (let ((best nil)
        (pair nil)
        (widest 0))
    (labels ((consider (p q)
               (let ((d (squared-distance p q)))
                 (when (or (null best) (< d best))
                   (setf best d pair (list p q)))))
             (walk (v)                  ; V sorted by x; returns its points sorted by y
               (if (<= (length v) 3)
                   (progn
                     (loop for i below (length v)
                           do (loop for j from (1+ i) below (length v)
                                    do (consider (svref v i) (svref v j))))
                     (sort (coerce v 'list) #'< :key #'cdr))
                   (let* ((middle (floor (length v) 2))
                          (line (car (svref v middle)))
                          (by-y (merge 'list
                                       (walk (subseq v 0 middle))
                                       (walk (subseq v middle))
                                       #'< :key #'cdr)))
                     (scan (remove-if-not (lambda (p) (< (expt (- (car p) line) 2) best))
                                          by-y))
                     by-y)))
             (scan (strip)
               (loop for (p . above) on strip
                     do (let ((compared 0))
                          (loop for q in above
                                while (< (expt (- (cdr q) (cdr p)) 2) best)
                                do (incf compared)
                                   (consider p q))
                          (setf widest (max widest compared))))))
      (walk (sort (coerce points 'simple-vector) #'< :key #'car)))
    (values best pair widest)))

(deftest test-closest-pair
  (check (= (closest-pair '((0 . 0) (5 . 5) (1 . 1) (9 . 0))) 2))
  (check (= (closest-pair '((3 . 3) (3 . 3))) 0))
  (let ((rng (make-rng 3))
        (widest 0))
    (dotimes (trial 400)
      (let* ((size (+ 2 (random-below rng 40)))
             (span (+ 1 (random-below rng 60)))
             (points (loop repeat size
                           collect (cons (random-below rng span) (random-below rng span)))))
        (multiple-value-bind (d pair w) (closest-pair points)
          (check (= d (closest-pair-exhaustive points)))
          (check (= d (apply #'squared-distance pair)))
          (setf widest (max widest w)))))
    (check (<= widest 7)))
  ;; A wide flat row: without the strip filter, each point would meet all the others.
  (check (<= (nth-value 2 (closest-pair (loop for i below 200 collect (cons (* 10 i) 0))))
             7))
  ;; All x equal: every point lies in the strip, and the y order does the work.
  (multiple-value-bind (d pair widest)
      (closest-pair (loop for i below 200 collect (cons 0 (* i i))))
    (declare (ignore pair))
    (check (= d 1))
    (check (<= widest 7))))
