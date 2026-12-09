(in-package :cs)

(defun sum-of-first-odds (n)
  "1 + 3 + ... + (2n - 1), computed by a loop (NOT by the closed form)."
  (loop for i from 1 to n sum (1- (* 2 i))))

(defun fib-naive (n)
  "F(n) straight from the recurrence. Exponential time."
  (if (< n 2) n (+ (fib-naive (- n 1)) (fib-naive (- n 2)))))

(defun fib-pair (n)
  "Two values: F(n) and F(n+1), by fast doubling. O(log n) arithmetic steps."
  (if (zerop n)
      (values 0 1)
      (multiple-value-bind (a b) (fib-pair (floor n 2))
        (let ((c (* a (- (* 2 b) a)))
              (d (+ (* a a) (* b b))))
          (if (evenp n)
              (values c d)
              (values d (+ c d)))))))

(defun fib-doubling (n)
  (check-type n (integer 0))
  (values (fib-pair n)))

(defun halving-cost (n)
  "T(1) = 0, T(n) = 2 T(n/2) + n, for N a power of two."
  (if (= n 1)
      0
      (+ n (* 2 (halving-cost (/ n 2))))))
(defun make-rng (seed)
  "A closure returning the next raw state (1 .. 2^31-2) of a Park-Miller
generator. The same SEED always gives the same sequence, on every implementation."
  (let ((state (1+ (mod (1- seed) 2147483646))))
    (lambda ()
      (setf state (mod (* state 48271) 2147483647)))))

(defun random-below (rng n)
  "An integer in [0, N). For N below the generator's modulus it uses MOD directly. For
larger N it combines several draws as digits in base 2^31 - 1 and takes MOD, so ranges
beyond 31 bits are really reached. Both paths use MOD, so there is a (tiny, for N well
below the number of combinations) bias: acceptable for testing, not for statistics or
cryptography."
  (if (< n 2147483647)
      (mod (funcall rng) n)
      (let ((value 0))
        (loop repeat (+ 2 (ceiling (integer-length n) 30))
              do (setf value (+ (* value 2147483647) (funcall rng))))
        (mod value n))))

(defun gen-integer (low high)
  "A generator: a function of an RNG returning an integer in [LOW, HIGH]."
  (lambda (rng) (+ low (random-below rng (1+ (- high low))))))

(defun gen-list (element-generator &key (max-length 8))
  (lambda (rng)
    (loop repeat (random-below rng (1+ max-length))
          collect (funcall element-generator rng))))
(defvar *property-trials* 200 "How many random cases FOR-ALL tries.")
(defvar *property-seed* 20240101 "The seed that makes every run identical.")

(defmacro for-all (bindings &body body)
  "BINDINGS is ((variable generator-form) ...). Runs BODY *property-trials* times with
the variables bound to generated values. Returns T if BODY was true every time;
otherwise prints the first counterexample and returns NIL.
Generator forms are evaluated once, before any trial, and cannot refer to the variables."
  (let* ((rng (gensym "RNG"))
         (trial (gensym "TRIAL"))
         (variables (mapcar #'first bindings))
         (generators (mapcar (lambda (b) (declare (ignore b)) (gensym "GENERATOR"))
                             bindings)))
    `(let ((,rng (make-rng *property-seed*))
           ,@(mapcar (lambda (g b) `(,g ,(second b))) generators bindings))
       (dotimes (,trial *property-trials* t)
         (let* ,(mapcar (lambda (v g) `(,v (funcall ,g ,rng))) variables generators)
           (declare (ignorable ,@variables))
           (unless (progn ,@body)
             (format t "~&  COUNTEREXAMPLE at trial ~D:~{ ~S = ~S~^,~}~%"
                     ,trial (list ,@(loop for v in variables append `(',v ,v))))
             (return nil)))))))
(deftest test-rng-and-for-all-machinery
  ;; Park-Miller from seed 1: the first state is 48271, and 48271 mod 100 = 71.
  (check (= (random-below (make-rng 1) 100) 71))
  (check (equal (let ((r (make-rng 5))) (loop repeat 6 collect (random-below r 1000)))
                (let ((r (make-rng 5))) (loop repeat 6 collect (random-below r 1000)))))
  ;; A false property is caught, and the counterexample is printed:
  (let* ((result t)
         (output (with-output-to-string (*standard-output*)
                   (setf result (for-all ((xs (gen-list (gen-integer 0 9) :max-length 4)))
                                  (equal (reverse xs) xs))))))
    (check (null result))
    (check (search "COUNTEREXAMPLE" output)))
  ;; Generator forms are evaluated exactly once:
  (let ((count 0))
    (for-all ((x (progn (incf count) (gen-integer 0 1)))) t)
    (check (= count 1)))
  ;; No capture: user variables named like the macro's internals are untouched.
  (let ((rng 7) (trial 8))
    (check (for-all ((x (gen-integer 0 3))) (and (= rng 7) (= trial 8) (<= 0 x 3)))))
  ;; The body really runs *property-trials* times:
  (let ((trials 0))
    (for-all ((x (gen-integer 0 1))) (incf trials))
    (check (= trials *property-trials*)))
  ;; Ranges beyond 31 bits are really reached (an earlier version silently stopped at 2^31):
  (let* ((rng (make-rng 11))
         (generator (gen-integer 0 (expt 10 30)))
         (samples (loop repeat 100 collect (funcall generator rng))))
    (check (every (lambda (x) (<= 0 x (expt 10 30))) samples))
    (check (some (lambda (x) (> x (expt 2 62))) samples))
    (check (> (length (remove-duplicates samples)) 95)))
  ;; Generators respect their bounds:
  (check (for-all ((x (gen-integer -5 5))
                   (xs (gen-list (gen-integer 0 3) :max-length 3)))
           (and (<= -5 x 5)
                (<= (length xs) 3)
                (every (lambda (e) (<= 0 e 3)) xs)))))

(defun buggy-maximum (list)
  "BUG: the initial value 0 is wrong when every element is negative."
  (reduce #'max list :initial-value 0))

(deftest test-induction-theorems
  ;; Example A
  (check (for-all ((n (gen-integer 0 300))) (= (sum-of-first-odds n) (* n n))))
  ;; Fast doubling agrees with the recurrence, exhaustively on 0..19, and on known values:
  (check (equal (loop for n below 20 collect (fib-doubling n))
                (loop for n below 20 collect (fib-naive n))))
  (check (= (fib-doubling 100) 354224848179261915075))
  (check (and (= (fib-doubling 0) 0) (= (fib-doubling 1) 1)))
  (check (handler-case (progn (apply #'fib-doubling '(-1)) nil) (type-error () t)))
  ;; Example B: Cassini's identity, for 500 values of n including huge integers
  (check (for-all ((n (gen-integer 1 500)))
           (= (- (* (fib-doubling (1+ n)) (fib-doubling (1- n)))
                 (expt (fib-doubling n) 2))
              (expt -1 n))))
  ;; The defining recurrence holds for the doubling implementation:
  (check (for-all ((n (gen-integer 0 2000)))
           (= (fib-doubling (+ n 2)) (+ (fib-doubling (1+ n)) (fib-doubling n)))))
  ;; Example C and friends: structural properties of lists
  (check (for-all ((xs (gen-list (gen-integer -9 9))) (ys (gen-list (gen-integer -9 9))))
           (= (length (append xs ys)) (+ (length xs) (length ys)))))
  (check (for-all ((xs (gen-list (gen-integer -9 9))))
           (equal (reverse (reverse xs)) xs)))
  (check (for-all ((xs (gen-list (gen-integer 0 5)))
                   (ys (gen-list (gen-integer 0 5)))
                   (zs (gen-list (gen-integer 0 5))))
           (equal (append xs (append ys zs)) (append (append xs ys) zs))))
  (check (for-all ((xs (gen-list (gen-integer 0 5))) (ys (gen-list (gen-integer 0 5))))
           (equal (reverse (append xs ys)) (append (reverse ys) (reverse xs)))))
  ;; Example D, exhaustively for k = 0..16:
  (check (loop for k from 0 to 16
               always (= (halving-cost (expt 2 k)) (* k (expt 2 k)))))
  ;; Property testing finds a real bug: all-negative lists expose BUGGY-MAXIMUM.
  (let* ((result t)
         (output (with-output-to-string (*standard-output*)
                   (setf result
                         (for-all ((xs (gen-list (gen-integer -9 -1) :max-length 5)))
                           (or (null xs)
                               (= (buggy-maximum xs) (apply #'max xs))))))))
    (check (null result))
    (check (search "COUNTEREXAMPLE" output)))
  ;; ...while the same property is true for lists that contain a non-negative number:
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 5)))
           (or (null xs) (= (buggy-maximum xs) (apply #'max xs))))))
