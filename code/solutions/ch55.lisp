(in-package :cs)

(defun count-sorted (vector item)
  (multiple-value-bind (start end) (equal-range vector item)
    (- end start)))

(defun rotated-minimum-index (vector)
  "VECTOR is non-empty: a rotation of a strictly increasing sequence of reals."
  (let ((last (1- (length vector))))
    (partition-point (lambda (i) (<= (aref vector i) (aref vector last))) 0 last)))

(defun peak-index (vector)
  "VECTOR is non-empty: strictly increasing, then strictly decreasing."
  (partition-point (lambda (i) (> (aref vector i) (aref vector (1+ i))))
                   0 (1- (length vector))))

(defun kth-of-two (a b k)
  "The element of rank K (from 0) in the union of the sorted vectors A and B."
  (let ((n (length a))
        (m (length b)))
    (assert (< -1 k (+ n m)))
    (let* ((i (partition-point (lambda (i) (>= (aref a i) (aref b (- k i 1))))
                               (max 0 (- k m))
                               (min k n)))
           (j (- k i)))
      (cond ((= i n) (aref b j))
            ((= j m) (aref a i))
            (t (min (aref a i) (aref b j)))))))

(deftest test-solutions-55
  (check (= (count-sorted #(1 2 2 2 5) 2) 3))
  (check (= (count-sorted #(1 2 2 2 5) 3) 0))
  (loop for n from 1 to 12
        do (let ((sorted (loop for i below n collect (* 3 i))))
             (loop for shift below n
                   do (let ((v (coerce (append (nthcdr shift sorted) (subseq sorted 0 shift))
                                       'vector)))
                        (check (= (aref v (rotated-minimum-index v)) 0))))
             (loop for top below n
                   do (let ((v (coerce (loop for i below n collect (- (abs (- i top))))
                                       'vector)))
                        (check (= (peak-index v) top))))))
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 8))
                   (ys (gen-list (gen-integer 0 9) :max-length 8)))
           (let ((a (coerce (sort (copy-list xs) #'<) 'vector))
                 (b (coerce (sort (copy-list ys) #'<) 'vector))
                 (all (sort (append (copy-list xs) (copy-list ys)) #'<)))
             (loop for k from 0
                   for expected in all
                   always (= (kth-of-two a b k) expected))))))
