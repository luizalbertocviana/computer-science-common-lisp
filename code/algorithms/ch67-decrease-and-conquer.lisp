(in-package :cs)

(defun insert-at (item list position)
  (append (subseq list 0 position) (cons item (nthcdr position list))))

(defun adjacent-order-permutations (items)
  "All permutations of the distinct ITEMS, each one adjacent swap from the last."
  (if (null items)
      (list '())
      (let ((item (first (last items))))
        (loop for p in (adjacent-order-permutations (butlast items))
              for i from 0
              append (let ((positions (loop for j from 0 to (length p) collect j)))
                       (mapcar (lambda (j) (insert-at item p j))
                               (if (evenp i) (reverse positions) positions)))))))

(defun one-adjacent-swap-p (a b)
  (let ((i (mismatch a b)))
    (and i
         (< (1+ i) (length a))
         (eql (nth i a) (nth (1+ i) b))
         (eql (nth (1+ i) a) (nth i b))
         (equal (nthcdr (+ i 2) a) (nthcdr (+ i 2) b)))))

(deftest test-adjacent-order-permutations
  (check (equal (adjacent-order-permutations '(1 2 3))
                '((1 2 3) (1 3 2) (3 1 2) (3 2 1) (2 3 1) (2 1 3))))
  (check (equal (adjacent-order-permutations '()) '(())))
  (loop for n from 1 to 6
        do (let ((all (adjacent-order-permutations (loop for i below n collect i))))
             (check (= (length all) (factorial n)))
             (check (= (length (remove-duplicates all :test #'equal)) (factorial n)))
             (check (loop for (a b) on all
                          while b
                          always (one-adjacent-swap-p a b))))))
(defun monoid-power (x n operation identity)
  "X combined with itself N times by the associative OPERATION; IDENTITY if N is 0."
  (check-type n (integer 0))
  (labels ((walk (n)
             (cond ((= n 1) x)
                   ((evenp n) (let ((half (walk (floor n 2))))
                                (funcall operation half half)))
                   (t (funcall operation x (walk (1- n)))))))
    (if (zerop n) identity (walk n))))

(defun product-2x2 (a b)
  "Matrices as lists (a11 a12 a21 a22)."
  (destructuring-bind (a11 a12 a21 a22) a
    (destructuring-bind (b11 b12 b21 b22) b
      (list (+ (* a11 b11) (* a12 b21)) (+ (* a11 b12) (* a12 b22))
            (+ (* a21 b11) (* a22 b21)) (+ (* a21 b12) (* a22 b22))))))

(defun fibonacci-by-matrix (n)
  "The Nth Fibonacci number: an entry of the Nth power of ((1 1) (1 0))."
  (second (monoid-power '(1 1 1 0) n #'product-2x2 '(1 0 0 1))))

(deftest test-monoid-power
  (check (= (monoid-power 3 13 #'* 1) (expt 3 13)))
  ;; With + as the operation this is the "Russian peasant" multiplication.
  (check (= (monoid-power 238 13 #'+ 0) (* 238 13)))
  (check (string= (monoid-power "ab" 3 (lambda (a b) (concatenate 'string a b)) "")
                  "ababab"))
  (check (eql (monoid-power 5 0 #'* 1) 1))
  (check (equal (loop for n from 0 to 10 collect (fibonacci-by-matrix n))
                '(0 1 1 2 3 5 8 13 21 34 55)))
  ;; Exactly floor(log2 n) + (number of one bits) - 1 operations.
  (check (loop for n from 1 to 600
               always (let ((count 0))
                        (monoid-power 1 n (lambda (a b) (incf count) (* a b)) 1)
                        (= count (+ (integer-length n) (logcount n) -2))))))
(defun find-light-coin (n balance)
  "The index of the one light coin among N >= 1. BALANCE takes (start1 start2 size)
and returns :LEFT or :RIGHT for the lighter group, or :BALANCED."
  (let ((start 0))
    (loop while (> n 1)
          do (let ((third (ceiling n 3)))
               (ecase (funcall balance start (+ start third) third)
                 (:left (setf n third))
                 (:right (incf start third)
                         (setf n third))
                 (:balanced (incf start (* 2 third))
                            (decf n (* 2 third))))))
    start))

(defun balance-for (light)
  "A balance for coins of which number LIGHT is the light one."
  (lambda (a b size)
    (cond ((< (1- a) light (+ a size)) :left)
          ((< (1- b) light (+ b size)) :right)
          (t :balanced))))

(defun ceiling-log (base n)
  "The least Q with BASE^Q >= N."
  (loop for q from 0
        for reach = 1 then (* reach base)
        when (>= reach n) return q))

(deftest test-find-light-coin
  (loop for n from 1 to 250
        do (let ((worst 0)
                 (right t))
             (dotimes (light n)
               (let* ((weighings 0)
                      (balance (balance-for light))
                      (found (find-light-coin n (lambda (a b size)
                                                  (incf weighings)
                                                  ;; Only real coins may be weighed.
                                                  (unless (<= (max a b) (- n size))
                                                    (setf right nil))
                                                  (funcall balance a b size)))))
                 (unless (= found light) (setf right nil))
                 (setf worst (max worst weighings))))
             (check right)
             (check (= worst (ceiling-log 3 n))))))
(defun josephus (n k)
  (check-type n (integer 1))
  (check-type k (integer 1))
  (let ((survivor 0))
    (loop for size from 2 to n
          do (setf survivor (mod (+ survivor k) size)))
    survivor))

(defun josephus-by-simulation (n k)
  (let ((circle (loop for i below n collect i))
        (position 0))
    (loop while (rest circle)
          do (setf position (mod (+ position k -1) (length circle)))
             (setf circle (append (subseq circle 0 position)
                                  (nthcdr (1+ position) circle))))
    (first circle)))

(deftest test-josephus
  (check (= (josephus 41 3) 30))        ; the traditional story: position 31
  (check (loop for n from 1 to 60
               always (loop for k from 1 to 9
                            always (= (josephus n k) (josephus-by-simulation n k))))))
(defun newton-isqrt (n)
  (check-type n (integer 0))
  (if (zerop n)
      0
      (let ((x (ash 1 (ceiling (integer-length n) 2)))) ; at least the root
        (loop (let ((y (floor (+ x (floor n x)) 2)))
                (if (< y x)
                    (setf x y)
                    (return x)))))))

(deftest test-newton-isqrt
  (check (loop for n from 0 to 5000 always (= (newton-isqrt n) (isqrt n))))
  (check (loop for k from 1 to 60
               for square = (expt (+ (expt 7 k) 1) 2)
               always (and (= (newton-isqrt square) (isqrt square))
                           (= (newton-isqrt (1- square)) (isqrt (1- square)))))))
(defun nim-move (heaps)
  "A winning move as (values heap-index new-size), or NIL if there is none."
  (let ((sum (reduce #'logxor heaps)))
    (loop for heap in heaps
          for i from 0
          when (< (logxor heap sum) heap)
            return (values i (logxor heap sum)))))

(defun nim-wins-p (heaps memo)
  "By exhaustive game search: can the player to move force a win?"
  (multiple-value-bind (value found) (gethash heaps memo)
    (if found
        value
        (setf (gethash heaps memo)
              (loop for heap in heaps
                    for i from 0
                    thereis (loop for new below heap
                                  thereis (let ((next (copy-list heaps)))
                                            (setf (nth i next) new)
                                            (not (nim-wins-p next memo)))))))))

(deftest test-nim
  (let ((memo (make-hash-table :test 'equal)))
    (check (loop for a to 6
                 always (loop for b to 6
                              always (loop for c to 6
                                           always (let ((heaps (list a b c)))
                                                    (multiple-value-bind (i new) (nim-move heaps)
                                                      (and (eq (nim-wins-p heaps memo) (and i t))
                                                           (or (null i)
                                                               (let ((next (copy-list heaps)))
                                                                 (setf (nth i next) new)
                                                                 (and (< new (nth i heaps))
                                                                      (not (nim-wins-p next memo))))))))))))))
