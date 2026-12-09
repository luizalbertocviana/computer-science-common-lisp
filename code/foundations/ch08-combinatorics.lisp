(in-package :cs)

(defun factorial (n)
  (check-type n (integer 0))
  (let ((result 1))
    (loop for i from 2 to n do (setf result (* result i)))
    result))

(defun binomial (n k)
  "C(n, k), exactly, using the multiplicative formula. After step i the running value is
C(n-k'+i, i), always an integer, so no intermediate fraction survives."
  (check-type n (integer 0))
  (cond ((or (< k 0) (> k n)) 0)
        (t (let ((k (min k (- n k))) (result 1))
             (loop for i from 1 to k
                   do (setf result (/ (* result (+ (- n k) i)) i)))
             result))))

(defun pascal-row (n)
  "Row N of Pascal's triangle, built ONLY by Pascal's rule (no factorials)."
  (let ((row (list 1)))
    (loop repeat n
          do (setf row (mapcar #'+ (cons 0 row) (append row (list 0)))))
    row))

(defun catalan (n)
  (/ (binomial (* 2 n) n) (1+ n)))

(defun catalan-by-recurrence (n)
  "C_n from C_{m+1} = sum_i C_i C_{m-i}, with no closed form involved."
  (let ((values (list 1)))                       ; values = (C_0 ... C_m), newest last
    (loop for m from 0 below n
          do (setf values (append values
                                  (list (loop for i from 0 to m
                                              sum (* (nth i values) (nth (- m i) values)))))))
    (nth n values)))

(defun derangements-by-recurrence (n)
  (cond ((= n 0) 1)
        ((= n 1) 0)
        (t (let ((a 1) (b 0))                    ; D_{m-2}, D_{m-1}
             (loop for m from 2 to n
                   do (psetf a b b (* (1- m) (+ a b))))
             b))))

(defun derangements-by-formula (n)
  "Sum over k of (-1)^k n!/k!, an exact integer."
  (loop for k from 0 to n
        sum (* (if (evenp k) 1 -1) (/ (factorial n) (factorial k)))))

(defun stirling2 (n k)
  "S(n, k) by the recurrence S(n,k) = k S(n-1,k) + S(n-1,k-1)."
  (cond ((and (zerop n) (zerop k)) 1)
        ((or (zerop n) (zerop k) (> k n)) 0)
        (t (+ (* k (stirling2 (1- n) k)) (stirling2 (1- n) (1- k))))))

(defun bell (n)
  (loop for k from 0 to n sum (stirling2 n k)))
(defun map-permutations (function list)
  "Call FUNCTION on every permutation of LIST (n! of them, in lexicographic order of
positions in LIST). Returns NIL."
  (labels ((walk (remaining prefix-reversed)
             (if (null remaining)
                 (funcall function (reverse prefix-reversed))
                 (loop for item in remaining
                       for i from 0
                       do (walk (append (subseq remaining 0 i) (nthcdr (1+ i) remaining))
                                (cons item prefix-reversed))))))
    (walk list '())
    nil))

(defun map-subsets (function list)
  "Call FUNCTION on every subset of LIST (2^n of them), elements in LIST order. Returns NIL."
  (labels ((walk (remaining chosen-reversed)
             (if (null remaining)
                 (funcall function (reverse chosen-reversed))
                 (progn (walk (rest remaining) chosen-reversed)
                        (walk (rest remaining) (cons (first remaining) chosen-reversed))))))
    (walk list '())
    nil))

(defun map-combinations (function list k)
  "Call FUNCTION on every K-element subset of LIST (C(n, k) of them), in LIST order."
  (labels ((walk (remaining need chosen-reversed)
             (cond ((zerop need) (funcall function (reverse chosen-reversed)))
                   ((< (length remaining) need) nil)
                   (t (walk (rest remaining) (1- need) (cons (first remaining) chosen-reversed))
                      (walk (rest remaining) need chosen-reversed)))))
    (walk list k '())
    nil))

(defun map-weak-compositions (function n k)
  "Call FUNCTION on every list of K non-negative integers summing to N (stars and bars)."
  (labels ((walk (remaining slots prefix-reversed)
             (if (= slots 1)
                 (funcall function (reverse (cons remaining prefix-reversed)))
                 (loop for x from 0 to remaining
                       do (walk (- remaining x) (1- slots) (cons x prefix-reversed))))))
    (cond ((zerop k) (when (zerop n) (funcall function '())))
          (t (walk n k '())))
    nil))

(defun map-set-partitions (function n)
  "Call FUNCTION on every partition of {0..n-1}, encoded as a restricted growth string:
a list of block indices where each new index is at most 1 + the largest so far."
  (labels ((walk (position prefix-reversed blocks)
             (if (= position n)
                 (funcall function (reverse prefix-reversed))
                 (dotimes (b (1+ blocks))
                   (walk (1+ position) (cons b prefix-reversed) (max blocks (1+ b)))))))
    (walk 0 '() 0)
    nil))

(defun map-dyck-words (function n)
  "Call FUNCTION on every balanced string of N pairs of parentheses."
  (labels ((walk (open close prefix-reversed)
             (cond ((and (= open n) (= close n))
                    (funcall function (coerce (reverse prefix-reversed) 'string)))
                   (t (when (< open n) (walk (1+ open) close (cons #\( prefix-reversed)))
                      (when (< close open) (walk open (1+ close) (cons #\) prefix-reversed)))))))
    (walk 0 0 '())
    nil))

(defun collect-generated (mapper &rest arguments)
  "Everything MAPPER produces, in order. MAPPER is called as (MAPPER FUNCTION . ARGUMENTS)."
  (let ((results '()))
    (apply mapper (lambda (object) (push object results)) arguments)
    (nreverse results)))

(defun count-generated (mapper &rest arguments)
  (let ((count 0))
    (apply mapper (lambda (object) (declare (ignore object)) (incf count)) arguments)
    count))
(defmacro define-do-macro (name mapper)
  "Define a macro NAME such that (NAME (VARIABLE . ARGUMENTS) . BODY) runs BODY once for
each object produced by (MAPPER function . ARGUMENTS). (RETURN) exits early; the
macro returns NIL. ARGUMENTS are evaluated once, before the iteration begins."
  `(defmacro ,name ((variable &rest arguments) &body body)
     (list 'block 'nil
           (list* ',mapper
                  (list* 'lambda (list variable)
                         (list 'declare (list 'ignorable variable))
                         body)
                  arguments)
           nil)))

(define-do-macro do-permutations map-permutations)
(define-do-macro do-subsets map-subsets)
(define-do-macro do-combinations map-combinations)
(define-do-macro do-weak-compositions map-weak-compositions)
(define-do-macro do-set-partitions map-set-partitions)
(define-do-macro do-dyck-words map-dyck-words)
(defun count-divisible-by-none (n divisors)
  "How many integers in 1..N are divisible by none of DIVISORS, by inclusion-exclusion over
every subset of DIVISORS (the term for a subset is +/- floor(N / lcm))."
  (let ((total 0))
    (do-subsets (subset divisors)
      (incf total (* (if (evenp (length subset)) 1 -1)
                     (floor n (reduce #'lcm subset :initial-value 1)))))
    total))

(defun totient-by-inclusion-exclusion (n)
  "Euler's phi (Chapter 7) as the count of 1..N divisible by none of N's prime factors."
  (count-divisible-by-none n (mapcar #'car (prime-factors n))))

(defun permutation-rank (permutation)
  "The position of PERMUTATION (of 0..n-1) in lexicographic order, from 0."
  (let ((n (length permutation)) (rank 0))
    (loop for tail on permutation
          for i from 0
          do (incf rank (* (count-if (lambda (x) (< x (first tail))) (rest tail))
                           (factorial (- n i 1)))))
    rank))

(defun permutation-unrank (rank n)
  "The permutation of 0..n-1 at position RANK in lexicographic order."
  (check-type rank (integer 0))
  (when (>= rank (factorial n))
    (error "Rank ~D is out of range for permutations of ~D elements" rank n))
  (let ((available (loop for i below n collect i)) (result '()))
    (loop for i from 0 below n
          do (multiple-value-bind (q r) (floor rank (factorial (- n i 1)))
               (let ((chosen (nth q available)))
                 (push chosen result)
                 (setf available (remove chosen available)
                       rank r))))
    (nreverse result)))

(defun dyck->tree (word)
  "A Dyck word is empty, or ( A ) B. The binary tree is NIL, or (tree-of-A tree-of-B)."
  (if (zerop (length word))
      nil
      (let ((depth 0) (split nil))
        (dotimes (i (length word))
          (incf depth (if (char= (char word i) #\() 1 -1))
          (when (zerop depth) (setf split i) (return)))
        (list (dyck->tree (subseq word 1 split))
              (dyck->tree (subseq word (1+ split)))))))

(defun tree->dyck (tree)
  (if (null tree)
      ""
      (concatenate 'string "(" (tree->dyck (first tree)) ")" (tree->dyck (second tree)))))

(defun binary-trees (n)
  "Every binary tree shape with N nodes (a tree is NIL or (left right))."
  (if (zerop n)
      (list nil)
      (loop for left-size from 0 below n
            append (loop for left in (binary-trees left-size)
                         append (loop for right in (binary-trees (- n 1 left-size))
                                      collect (list left right))))))

(defun polygon-diagonals (m)
  "The diagonals (i j), i < j, of a convex polygon with vertices 0..M-1."
  (loop for i below m
        append (loop for j from (+ i 2) below m
                     unless (and (= i 0) (= j (1- m)))
                       collect (list i j))))

(defun chords-cross-p (a b)
  "Do the chords A = (i j) and B = (k l), i<j and k<l, cross in their interiors?"
  (destructuring-bind (i j) a
    (destructuring-bind (k l) b
      (or (< i k j l) (< k i l j)))))

(defun non-crossing-sets (m size)
  "Every set of SIZE pairwise non-crossing diagonals of the M-gon, found by brute force."
  (let ((results '()))
    (do-combinations (set (polygon-diagonals m) size)
      (when (loop for (a . rest) on set always (notany (lambda (b) (chords-cross-p a b)) rest))
        (push set results)))
    (nreverse results)))

(defun diagonal< (a b)
  (or (< (first a) (first b))
      (and (= (first a) (first b)) (< (second a) (second b)))))

(defun triangulations (m)
  "Every triangulation of the convex M-gon, each as a sorted list of its diagonals,
built by choosing the apex of the triangle on the edge (0, M-1) and recursing."
  (labels ((tri (lo hi)
             (if (= (- hi lo) 1)
                 (list '())
                 (loop for mid from (1+ lo) below hi
                       append (loop for left in (tri lo mid)
                                    append (loop for right in (tri mid hi)
                                                 collect (append left right
                                                                 (when (> (- mid lo) 1)
                                                                   (list (list lo mid)))
                                                                 (when (> (- hi mid) 1)
                                                                   (list (list mid hi))))))))))
    (mapcar (lambda (diagonals) (sort (copy-list diagonals) #'diagonal<))
            (tri 0 (1- m)))))
(deftest test-counting-functions
  (check (equal (loop for n from 0 to 10 collect (factorial n))
                '(1 1 2 6 24 120 720 5040 40320 362880 3628800)))
  (check (= (binomial 5 2) 10))
  (check (= (binomial 5 0) 1))
  (check (= (binomial 5 7) 0))
  (check (= (binomial 5 -1) 0))
  (check (= (binomial 52 5) 2598960))                       ; poker hands
  (check (= (binomial 100 50) 100891344545564193334812497256))
  (check (handler-case (progn (apply #'factorial '(-1)) nil) (type-error () t)))
  ;; Three independent computations of C(n, k) agree for all n <= 40: the multiplicative
  ;; formula, the factorial formula, and Pascal's rule alone.
  (check (loop for n from 0 to 40
               always (let ((row (pascal-row n)))
                        (loop for k from 0 to n
                              always (and (= (nth k row) (binomial n k))
                                          (= (binomial n k)
                                             (/ (factorial n) (* (factorial k) (factorial (- n k))))))))))
  (check (equal (pascal-row 5) '(1 5 10 10 5 1))))

(deftest test-enumerators-have-the-right-counts
  (check (loop for n from 0 to 7
               always (= (count-generated #'map-permutations (loop for i below n collect i))
                         (factorial n))))
  (check (loop for n from 0 to 12
               always (= (count-generated #'map-subsets (loop for i below n collect i)) (expt 2 n))))
  (check (loop for n from 0 to 10
               always (loop for k from 0 to n
                            always (= (count-generated #'map-combinations
                                                       (loop for i below n collect i) k)
                                      (binomial n k)))))
  ;; Every object is what it claims to be, and all objects are distinct:
  (let ((perms (collect-generated #'map-permutations '(0 1 2 3 4))))
    (check (= (length perms) 120))
    (check (= (length (remove-duplicates perms :test #'equal)) 120))
    (check (every (lambda (p) (equal (sort (copy-list p) #'<) '(0 1 2 3 4))) perms))
    (check (equal (first perms) '(0 1 2 3 4)))
    (check (equal (car (last perms)) '(4 3 2 1 0))))
  (let ((subsets (collect-generated #'map-subsets '(a b c))))
    (check (equal subsets '(() (c) (b) (b c) (a) (a c) (a b) (a b c)))))
  (check (equal (collect-generated #'map-combinations '(a b c d) 2)
                '((a b) (a c) (a d) (b c) (b d) (c d))))
  (check (equal (collect-generated #'map-combinations '(a b) 3) '()))
  (check (equal (collect-generated #'map-combinations '(a b) 0) '(())))
  ;; Agreement with the list-building SUBSETS of Chapter 4:
  (check (loop for n from 0 to 8
               always (let ((items (loop for i below n collect i)))
                        (set-equal-p (collect-generated #'map-subsets items) (subsets items)))))
  ;; Fresh lists: keeping what the enumerator hands out is safe
  (let ((kept (collect-generated #'map-permutations '(1 2 3))))
    (check (equal (first kept) '(1 2 3)))
    (check (equal (second kept) '(1 3 2))))
  ;; Positions, not values, are distinct: a repeated value repeats objects
  (let ((perms (collect-generated #'map-permutations '(a a b))))
    (check (= (length perms) 6))
    (check (= (length (remove-duplicates perms :test #'equal)) 3))))

(deftest test-the-do-macros
  (let ((seen '()))
    (do-combinations (c '(1 2 3 4) 2) (push c seen))
    (check (= (length seen) 6)))
  ;; (RETURN) exits early, and the macro returns what RETURN gives:
  (check (equal (do-permutations (p '(1 2 3)) (when (equal p '(2 1 3)) (return p))) '(2 1 3)))
  (check (null (do-subsets (s '(1 2)) s)))
  ;; The argument forms are evaluated exactly once:
  (let ((evaluations 0) (count 0))
    (do-permutations (p (progn (incf evaluations) '(1 2 3))) (incf count))
    (check (= evaluations 1))
    (check (= count 6)))
  ;; The variable is optional to use (no unused-variable noise), and may shadow anything:
  (let ((count 0))
    (do-subsets (ignored '(a b c)) (incf count))
    (check (= count 8)))
  (let ((list '(9)) (seen '()))
    (do-subsets (list '(1 2)) (push list seen))
    (check (= (length seen) 4)))
  ;; The expansion has the documented shape:
  (check (equal (macroexpand-1 '(do-subsets (s xs) (foo s)))
                '(block nil
                  (map-subsets (lambda (s) (declare (ignorable s)) (foo s)) xs)
                  nil))))
(deftest test-binomial-identities
  ;; Row sums and alternating sums
  (check (loop for n from 0 to 30
               always (= (loop for k from 0 to n sum (binomial n k)) (expt 2 n))))
  (check (loop for n from 1 to 30
               always (zerop (loop for k from 0 to n sum (* (expt -1 k) (binomial n k))))))
  ;; Pascal's rule, symmetry
  (check (loop for n from 1 to 40
               always (loop for k from 1 below n
                            always (= (binomial n k)
                                      (+ (binomial (1- n) (1- k)) (binomial (1- n) k))))))
  (check (loop for n from 0 to 40 always (loop for k from 0 to n always (= (binomial n k) (binomial n (- n k))))))
  ;; Vandermonde, for all m, n <= 10 and all r
  (check (loop for m from 0 to 10
               always (loop for n from 0 to 10
                            always (loop for r from 0 to (+ m n)
                                         always (= (loop for k from 0 to r
                                                         sum (* (binomial m k) (binomial n (- r k))))
                                                   (binomial (+ m n) r))))))
  ;; The special case: sum of squares of a row is the central binomial coefficient
  (check (loop for n from 0 to 30
               always (= (loop for k from 0 to n sum (expt (binomial n k) 2)) (binomial (* 2 n) n))))
  ;; Hockey stick
  (check (loop for r from 0 to 12
               always (loop for n from r to 30
                            always (= (loop for i from r to n sum (binomial i r))
                                      (binomial (1+ n) (1+ r))))))
  ;; Committee-and-chair: sum k C(n, k) = n 2^(n-1), by double counting
  (check (loop for n from 1 to 30
               always (= (loop for k from 0 to n sum (* k (binomial n k))) (* n (expt 2 (1- n))))))
  ;; The binomial theorem on random integers, large exponents included
  (check (for-all ((x (gen-integer -20 20)) (y (gen-integer -20 20)) (n (gen-integer 0 40)))
           (= (expt (+ x y) n)
              (loop for k from 0 to n sum (* (binomial n k) (expt x k) (expt y (- n k))))))))

(deftest test-stars-and-bars-and-multisets
  (check (loop for n from 0 to 8
               always (loop for k from 1 to 8
                            always (= (count-generated #'map-weak-compositions n k)
                                      (binomial (+ n k -1) (1- k))))))
  (check (every (lambda (c) (and (= (length c) 3) (= (reduce #'+ c) 4) (every #'>= c '(0 0 0))))
                (collect-generated #'map-weak-compositions 4 3)))
  (check (equal (collect-generated #'map-weak-compositions 2 2) '((0 2) (1 1) (2 0)))))

(deftest test-inclusion-exclusion
  ;; Against brute force, for every n <= 60 and every subset of {2,3,4,5,6,7} as divisors
  (check (loop for n from 1 to 60
               always (every (lambda (divisors)
                               (= (count-divisible-by-none n divisors)
                                  (count-if (lambda (m) (notany (lambda (d) (zerop (mod m d))) divisors))
                                            (loop for m from 1 to n collect m))))
                             (subsets '(2 3 4 5 6 7)))))
  ;; Chapter 7's totient, a third way
  (check (loop for n from 1 to 300 always (= (totient-by-inclusion-exclusion n) (totient n)))))

(deftest test-derangements
  (check (equal (loop for n from 0 to 9 collect (derangements-by-recurrence n))
                '(1 0 1 2 9 44 265 1854 14833 133496)))
  ;; Three independent computations agree: recurrence, formula, and brute-force enumeration
  (check (loop for n from 0 to 10 always (= (derangements-by-recurrence n) (derangements-by-formula n))))
  (check (loop for n from 0 to 8
               always (let ((indexes (loop for i below n collect i)))
                        (= (derangements-by-recurrence n)
                           (let ((count 0))
                             (do-permutations (p indexes)
                               (when (loop for x in p for i from 0 never (= x i)) (incf count)))
                             count)))))
  ;; D_n / n! approaches 1/e quickly
  (check (< (abs (- (float (/ (derangements-by-recurrence 10) (factorial 10)) 1d0) (exp -1d0)))
            1d-6)))
(defun rgs->relation (rgs)
  "The equivalence relation on 0..n-1 whose classes are the blocks of the partition RGS."
  (loop for i from 0 for a in rgs
        append (loop for j from 0 for b in rgs
                     when (= a b) collect (list i j))))

(deftest test-stirling-bell-and-partitions
  (check (equal (loop for n from 0 to 8 collect (bell n)) '(1 1 2 5 15 52 203 877 4140)))
  (check (equal (loop for k from 0 to 5 collect (stirling2 5 k)) '(0 1 15 25 10 1)))
  ;; Partitions generated directly, sorted by number of blocks, give the Stirling numbers
  (check (loop for n from 0 to 8
               always (let ((by-blocks (make-array (1+ n) :initial-element 0)))
                        (do-set-partitions (rgs n)
                          (incf (aref by-blocks (if rgs (1+ (reduce #'max rgs)) 0))))
                        (loop for k from 0 to n always (= (aref by-blocks k) (stirling2 n k))))))
  ;; The number of surjections n -> k is k! S(n, k): Chapter 5 found 36 by brute force
  (check (= (* (factorial 3) (stirling2 4 3)) 36))
  (check (loop for n from 0 to 5
               always (loop for k from 1 to 4
                            always (= (* (factorial k) (stirling2 n k))
                                      (count-if (lambda (f) (function-surjective-p f (loop for i below k collect i)))
                                                (all-functions (loop for i below n collect i)
                                                               (loop for i below k collect i)))))))
  ;; Bijection with Chapter 5: the relations from partitions ARE the equivalence relations
  (check (loop for n from 1 to 4
               always (let* ((domain (loop for i below n collect i))
                             (from-partitions (mapcar #'rgs->relation
                                                      (collect-generated #'map-set-partitions n)))
                             (all-equivalences (remove-if-not
                                                (lambda (r) (equivalence-relation-p r domain))
                                                (subsets (cartesian-product domain domain)))))
                        (and (= (length from-partitions) (length all-equivalences))
                             (set-equal-p from-partitions all-equivalences))))))

(deftest test-catalan-numbers
  (check (equal (loop for n from 0 to 10 collect (catalan n)) '(1 1 2 5 14 42 132 429 1430 4862 16796)))
  (check (loop for n from 0 to 30 always (= (catalan n) (catalan-by-recurrence n))))
  ;; Dyck words, binary trees, and triangulations are counted by Catalan numbers
  (check (loop for n from 0 to 8 always (= (count-generated #'map-dyck-words n) (catalan n))))
  (check (loop for n from 0 to 8 always (= (length (binary-trees n)) (catalan n))))
  (check (loop for n from 1 to 7 always (= (length (triangulations (+ n 2))) (catalan n))))
  ;; The Dyck-word / binary-tree correspondence is a bijection (n <= 7): inverse functions,
  ;; and the image is exactly the set of all binary trees
  (check (loop for n from 0 to 7
               always (let ((words (collect-generated #'map-dyck-words n)))
                        (and (every (lambda (w) (string= w (tree->dyck (dyck->tree w)))) words)
                             (set-equal-p (mapcar #'dyck->tree words) (binary-trees n))))))
  ;; Every generated Dyck word is balanced: no prefix has more ) than (
  (check (every (lambda (w) (and (loop with depth = 0
                                       for c across w
                                       do (incf depth (if (char= c #\() 1 -1))
                                       always (>= depth 0))
                                 (= (count #\( w) (count #\) w))))
                (collect-generated #'map-dyck-words 6)))
  ;; Triangulations, validated against BRUTE FORCE: the maximal sets of pairwise
  ;; non-crossing diagonals of an m-gon have m-3 diagonals, and these are exactly them.
  (check (loop for m from 3 to 8
               always (let ((brute (mapcar (lambda (s) (sort (copy-list s) #'diagonal<))
                                           (non-crossing-sets m (- m 3))))
                            (built (triangulations m)))
                        (and (= (length brute) (length built))
                             (set-equal-p brute built)
                             (every (lambda (diagonals) (= (length diagonals) (- m 3))) built)))))
  (check (= (length (polygon-diagonals 8)) 20)))

(deftest test-permutation-ranking
  ;; Rank and unrank are inverse bijections between permutations and 0..n!-1; and the
  ;; k-th generated permutation (lexicographic) has rank k.
  (check (loop for n from 0 to 6
               always (let ((perms (collect-generated #'map-permutations (loop for i below n collect i))))
                        (loop for p in perms
                              for k from 0
                              always (and (= (permutation-rank p) k)
                                          (equal (permutation-unrank k n) p))))))
  (check (equal (permutation-unrank 0 4) '(0 1 2 3)))
  (check (equal (permutation-unrank 23 4) '(3 2 1 0)))
  ;; Unranking reaches huge permutations without enumerating: rank 10^20 of 25 elements
  (check (let ((p (permutation-unrank (expt 10 20) 25)))
           (and (= (length p) 25)
                (equal (sort (copy-list p) #'<) (loop for i below 25 collect i))
                (= (permutation-rank p) (expt 10 20)))))
  (check (handler-case (progn (permutation-unrank 24 4) nil) (error () t))))
