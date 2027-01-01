(in-package :cs)

(defun best-run-sum (vector)
  "The largest sum of a contiguous run; the empty run counts as 0."
  (let ((best 0))
    (dotimes (start (length vector) best)
      (let ((sum 0))
        (loop for end from start below (length vector)
              do (incf sum (aref vector end))
                 (setf best (max best sum)))))))

(defun two-two-four ()
  "All (TWO FOUR) with distinct digits, no leading zero, TWO + TWO = FOUR."
  (let ((found '())
        (digits (loop for d below 10 collect d)))
    (map-combinations
     (lambda (chosen)
       (map-permutations
        (lambda (p)
          (destructuring-bind (tee w o f u r) p
            (unless (or (zerop tee) (zerop f))
              (let ((two (+ (* 100 tee) (* 10 w) o))
                    (four (+ (* 1000 f) (* 100 o) (* 10 u) r)))
                (when (= (* 2 two) four)
                  (push (list two four) found))))))
        chosen))
     digits 6)
    (sort found #'< :key #'first)))

(defun map-gray-sums (function items)
  "Call FUNCTION with each subset's bit mask and sum, in Gray code order."
  (let ((v (coerce items 'simple-vector))
        (sum 0)
        (code 0))
    (funcall function code sum)
    (loop for i from 1 below (ash 1 (length v))
          do (let* ((next (logxor i (ash i -1)))
                    (bit (1- (integer-length (logxor code next)))))
               (if (logbitp bit next)
                   (incf sum (svref v bit))
                   (decf sum (svref v bit)))
               (setf code next)
               (funcall function code sum)))))

(defun next-lex-permutation (v)
  "Change the vector of reals V into the next permutation in lexicographic order and
return V; return NIL, leaving V alone, if V is the last one."
  (let ((i (loop for i from (- (length v) 2) downto 0
                 when (< (aref v i) (aref v (1+ i))) return i)))
    (when i
      (let ((j (loop for j from (1- (length v)) downto (1+ i)
                     when (> (aref v j) (aref v i)) return j)))
        (rotatef (aref v i) (aref v j))
        (loop for a from (1+ i)
              for b downfrom (1- (length v))
              while (< a b)
              do (rotatef (aref v a) (aref v b)))
        v))))

(defun all-lex-permutations (items)
  (let ((v (sort (coerce items 'vector) #'<)))
    (cons (coerce v 'list)
          (loop while (next-lex-permutation v)
                collect (coerce v 'list)))))

(deftest test-solutions-65
  (check (= (best-run-sum #(-2 1 -3 4 -1 2 1 -5 4)) 6))
  (check (= (best-run-sum #(-3 -1)) 0))
  (check (= (best-run-sum #()) 0))
  (check (for-all ((xs (gen-list (gen-integer -9 9) :max-length 8)))
           (= (best-run-sum (coerce xs 'vector))
              (loop for i from 0 to (length xs)
                    maximize (loop for j from i to (length xs)
                                   maximize (reduce #'+ (subseq xs i j)))))))
  (let ((solutions (two-two-four)))
    (check (= (length solutions) 7))
    (check (member '(734 1468) solutions :test #'equal)))
  (let ((masks '())
        (items '(3 -1 4 10)))
    (map-gray-sums (lambda (mask sum)
                     (push mask masks)
                     (check (= sum (loop for x in items
                                         for i from 0
                                         when (logbitp i mask) sum x))))
                   items)
    (check (equal (sort masks #'<) (loop for i below 16 collect i))))
  (check (equal (all-lex-permutations '(2 1 3))
                '((1 2 3) (1 3 2) (2 1 3) (2 3 1) (3 1 2) (3 2 1))))
  (check (equal (all-lex-permutations '(1 2 1)) '((1 1 2) (1 2 1) (2 1 1))))
  (check (= (length (all-lex-permutations '(1 2 3 4 5))) 120))
  (let ((v (vector 3 2 1)))
    (check (null (next-lex-permutation v)))
    (check (equalp v #(3 2 1)))))
