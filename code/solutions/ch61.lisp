(in-package :cs)

(defun checked-sorted-p (vector less)
  (loop for i from 1 below (length vector)
        never (funcall less (aref vector i) (aref vector (1- i)))))

(defun insert-by-search (x chain less)
  "CHAIN is a sorted list; return a new one that includes X."
  (let ((place (partition-point (lambda (i) (funcall less x (nth i chain)))
                                0 (length chain))))
    (append (subseq chain 0 place) (list x) (nthcdr place chain))))

(defun sort-five (a b c d e less)
  "A list of the five values in order, with at most seven calls of LESS."
  (when (funcall less b a) (rotatef a b))
  (when (funcall less d c) (rotatef c d))
  (when (funcall less c a)
    (rotatef a c)
    (rotatef b d))
  (let ((chain (insert-by-search e (list a c d) less)))
    ;; B is above A, so search only what follows A.
    (let ((above (member a chain)))
      (append (ldiff chain above)
              (list a)
              (insert-by-search b (rest above) less)))))

(defun count-bounded-displacements (n k)
  "Orders of 0 .. N-1 in which nothing is more than K places from home."
  (count-if (lambda (order)
              (loop for x in order
                    for i from 0
                    always (<= (abs (- x i)) k)))
            (all-orderings (loop for i below n collect i))))

(deftest test-solutions-61
  (let ((comparisons 0))
    (check (checked-sorted-p #(1 2 2 5) (lambda (a b) (incf comparisons) (< a b))))
    (check (= comparisons 3)))
  (check (not (checked-sorted-p #(1 3 2) #'<)))
  (loop for n from 1 to 200
        do (check (<= (loop for i from 1 below n sum (integer-length i))
                      (+ (ceiling-log2 (factorial n)) (1- n)))))
  (loop for n from 1 to 7
        do (dotimes (k 4)
             (check (>= (count-bounded-displacements n k)
                        (expt (factorial (1+ k)) (floor n (1+ k)))))))
  (map-permutations
   (lambda (order)
     (let ((count 0))
       (destructuring-bind (a b c d e) order
         (check (equal (sort-five a b c d e (lambda (x y) (incf count) (< x y)))
                       '(0 1 2 3 4))))
       (check (<= count 7))))
   (loop for i below 5 collect i)))
