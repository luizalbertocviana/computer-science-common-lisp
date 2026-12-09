(in-package :cs)

(defvar *check-invariants* nil
  "When true, WHILE-INVARIANT evaluates and enforces its invariant. Off by default:
invariants may cost far more than the loops they guard.")

(define-condition invariant-violation (error)
  ((form :initarg :form :reader invariant-violation-form)
   (label :initarg :label :reader invariant-violation-label)
   (phase :initarg :phase :reader invariant-violation-phase))
  (:report (lambda (condition stream)
             (format stream "Invariant of ~A violated (~(~A~)): ~S"
                     (invariant-violation-label condition)
                     (invariant-violation-phase condition)
                     (invariant-violation-form condition)))))

(defmacro while-invariant ((invariant &key (label "loop")) test &body body)
  "Run BODY while TEST is true. When *CHECK-INVARIANTS* is true, signal
INVARIANT-VIOLATION unless INVARIANT holds on entry and after every iteration.
INVARIANT is evaluated only when checking is on. (RETURN) exits the loop; returns NIL."
  (with-gensyms (check phase)
    `(flet ((,check (,phase)
              (when (and *check-invariants* (not ,invariant))
                (error 'invariant-violation :form ',invariant :label ,label :phase ,phase))))
       (,check :entry)
       (loop while ,test
             do (progn ,@body (,check :iteration))))))
(defun euclid-gcd (a0 b0)
  "The greatest common divisor of integers A0 and B0 (0 when both are 0)."
  (let ((a (abs a0)) (b (abs b0)))
    (while-invariant ((= (gcd a b) (gcd a0 b0)) :label "Euclid")
        (/= b 0)
      (psetf a b
             b (mod a b)))
    a))

(defun euclid-steps (a b)
  "How many division steps Euclid's algorithm takes on A and B."
  (let ((steps 0))
    (loop while (/= b 0)
          do (psetf a b b (mod a b))
             (incf steps))
    steps))

(defun extended-gcd (a b)
  "(values g x y) with g = gcd(a, b) >= 0 and a*x + b*y = g."
  (let ((r0 a) (r1 b) (s0 1) (s1 0) (t0 0) (t1 1))
    (while-invariant ((and (= r0 (+ (* a s0) (* b t0)))
                           (= r1 (+ (* a s1) (* b t1))))
                      :label "extended Euclid")
        (/= r1 0)
      (let ((q (floor r0 r1)))
        (psetf r0 r1  r1 (- r0 (* q r1))
               s0 s1  s1 (- s0 (* q s1))
               t0 t1  t1 (- t0 (* q t1)))))
    (if (minusp r0)
        (values (- r0) (- s0) (- t0))
        (values r0 s0 t0))))

(defun solve-linear-diophantine (a b c)
  "One solution (values x y) of a*x + b*y = c, or NIL when there is none."
  (multiple-value-bind (g x y) (extended-gcd a b)
    (cond ((zerop g) (when (zerop c) (values 0 0)))
          ((zerop (mod c g)) (values (* x (/ c g)) (* y (/ c g)))))))

(defun mod-inverse (a m)
  "The inverse of A modulo M (M >= 1) in 0..M-1, or NIL if gcd(a, m) /= 1."
  (check-type m (integer 1))
  (multiple-value-bind (g x) (extended-gcd (mod a m) m)
    (when (= g 1) (mod x m))))

(defun mod-expt (base exponent modulus)
  "BASE^EXPONENT mod MODULUS by repeated squaring: O(log exponent) multiplications."
  (check-type exponent (integer 0))
  (check-type modulus (integer 1))
  (let ((result 1) (b (mod base modulus)) (e exponent))
    (while-invariant ((= (mod (* result (expt b e)) modulus)
                         (mod (expt base exponent) modulus))
                      :label "square-and-multiply")
        (> e 0)
      (when (oddp e) (setf result (mod (* result b) modulus)))
      (setf b (mod (* b b) modulus)
            e (ash e -1)))
    (mod result modulus)))

(defun chinese-remainder (residues moduli)
  "The unique x in 0..M-1 (M the product of MODULI) with x = r_i mod m_i, or NIL when the
moduli are not pairwise coprime."
  (when (loop for (m . rest) on moduli
              always (every (lambda (n) (= 1 (gcd m n))) rest))
    (let ((product (reduce #'* moduli)) (x 0))
      (loop for r in residues
            for m in moduli
            do (let ((partial (/ product m)))
                 (incf x (* r partial (mod-inverse partial m)))))
      (mod x product))))
(defun sieve-primes (limit)
  "All primes <= LIMIT, by the sieve of Eratosthenes: O(n log log n)."
  (let ((composite (make-array (1+ limit) :element-type 'bit :initial-element 0))
        (primes '()))
    (loop for p from 2 to limit
          do (when (zerop (aref composite p))
               (push p primes)
               (loop for multiple from (* p p) to limit by p
                     do (setf (aref composite multiple) 1))))
    (nreverse primes)))

(defun prime-factors (n)
  "The prime factorization of N >= 1 as a list of (prime . exponent), by trial division."
  (check-type n (integer 1))
  (let ((factors '()) (p 2))
    (loop while (<= (* p p) n)
          do (let ((e 0))
               (loop while (zerop (mod n p)) do (setf n (/ n p)) (incf e))
               (when (plusp e) (push (cons p e) factors))
               (incf p (if (= p 2) 1 2))))
    (when (> n 1) (push (cons n 1) factors))
    (nreverse factors)))

(defun totient (n)
  "Euler's phi, from the DEFINITION: how many a in 1..n are coprime to n."
  (count-if (lambda (a) (= 1 (gcd a n))) (loop for a from 1 to n collect a)))

(defun totient-from-factors (n)
  "Euler's phi from the product formula: product of p^(e-1) (p-1)."
  (reduce #'* (mapcar (lambda (f) (* (expt (car f) (1- (cdr f))) (1- (car f))))
                      (prime-factors n))))

(defun fermat-test (n base)
  "True if N passes the Fermat test to BASE (it may still be composite)."
  (= 1 (mod-expt base (1- n) n)))

(defun carmichael-number-p (n)
  "A composite N passing the Fermat test for every base coprime to N."
  (and (> n 3)
       (loop for d from 2 to (isqrt n) thereis (zerop (mod n d)))      ; composite
       (loop for a from 2 below n
             always (or (/= 1 (gcd a n)) (fermat-test n a)))))

(defparameter *miller-rabin-bases* '(2 3 5 7 11 13 17 19 23 29 31 37)
  "Deterministic for every n below 318665857834031151167461 (Sorenson and Webster),
a bound that exceeds 2^64. A cited result; see section 7.5.")

(defun miller-rabin-round-p (a n d s)
  "True if N survives the round for base A, where N - 1 = 2^S * D with D odd."
  (let ((x (mod-expt a d n)))
    (or (= x 1)
        (= x (1- n))
        (loop repeat (1- s)
              do (setf x (mod (* x x) n))
              thereis (= x (1- n))))))

(defun miller-rabin-prime-p (n &optional (bases *miller-rabin-bases*))
  "Is N prime? Exact when BASES is the default set and N < 3.18e23. With a smaller set of
bases, a strong pseudoprime can be reported prime."
  (cond ((< n 2) nil)
        ((member n bases) t)
        ((some (lambda (p) (zerop (mod n p))) bases) nil)
        (t (let ((d (1- n)) (s 0))
             (loop while (evenp d) do (setf d (ash d -1)) (incf s))
             (every (lambda (a) (miller-rabin-round-p a n d s)) bases)))))

(defun next-prime (n)
  "The smallest prime greater than N."
  (loop for k from (1+ n) when (miller-rabin-prime-p k) return k))
(deftest test-division-conventions
  (check (= (mod -7 3) 2))
  (check (= (rem -7 3) -1))
  (check (equal (multiple-value-list (floor -7 3)) '(-3 2)))
  (check (equal (multiple-value-list (truncate -7 3)) '(-2 -1)))
  ;; The division algorithm: a = qb + r with 0 <= r < b, for FLOOR and b > 0.
  (check (for-all ((a (gen-integer -100000 100000)) (b (gen-integer 1 500)))
           (multiple-value-bind (q r) (floor a b)
             (and (= a (+ (* q b) r)) (<= 0 r (1- b)))))))

(deftest test-euclid-gcd
  (check (= (euclid-gcd 48 18) 6))
  (check (= (euclid-gcd 0 5) 5))
  (check (= (euclid-gcd 0 0) 0))
  (check (= (euclid-gcd -12 18) 6))
  (check (= (euclid-gcd 17 5) 1))
  (check (for-all ((a (gen-integer -100000 100000)) (b (gen-integer -100000 100000)))
           (= (euclid-gcd a b) (gcd a b))))
  (check (for-all ((a (gen-integer 1 100000)) (b (gen-integer 1 100000)))
           (= (* (euclid-gcd a b) (lcm a b)) (* a b))))
  ;; With invariant checking ON, every one of the 3,721 pairs on -30..30 passes its invariant:
  (let ((*check-invariants* t))
    (check (loop for a from -30 to 30
                 always (loop for b from -30 to 30
                              always (= (euclid-gcd a b) (gcd a b)))))))

(deftest test-lame-and-the-worst-case
  ;; Consecutive Fibonacci numbers are the worst case: F(n+1), F(n) take exactly n-1 steps.
  (check (loop for n from 2 to 80
               always (= (euclid-steps (fib-doubling (1+ n)) (fib-doubling n)) (1- n))))
  ;; Lame: k steps on a > b > 0 forces a >= F(k+2) and b >= F(k+1).
  (check (for-all ((b (gen-integer 1 1000000)) (d (gen-integer 1 1000000)))
           (let* ((a (+ b d)) (k (euclid-steps a b)))
             (and (>= a (fib-doubling (+ k 2)))
                  (>= b (fib-doubling (1+ k))))))))

(deftest test-extended-gcd
  ;; Bezout's identity for all 41 x 41 pairs on -20..20 (with invariant checking on)
  (let ((*check-invariants* t))
    (check (loop for a from -20 to 20
                 always (loop for b from -20 to 20
                              always (multiple-value-bind (g x y) (extended-gcd a b)
                                       (and (= g (gcd a b))
                                            (= g (+ (* a x) (* b y)))))))))
  (check (for-all ((a (gen-integer -10000000 10000000)) (b (gen-integer -10000000 10000000)))
           (multiple-value-bind (g x y) (extended-gcd a b)
             (and (= g (gcd a b)) (= g (+ (* a x) (* b y)))))))
  ;; Linear Diophantine equations: solvable iff gcd divides c. The oracle: for a, b >= 1, a
  ;; solution exists iff some x in 0..b-1 makes c - a x divisible by b (solutions form a
  ;; residue class mod b/g, so a representative lies in 0..b-1).
  (check (loop for a from 1 to 9
               always (loop for b from 1 to 9
                            always (loop for c from -12 to 12
                                         always (let* ((x (solve-linear-diophantine a b c))
                                                       (y (nth-value 1 (solve-linear-diophantine a b c)))
                                                       (brute (loop for k from 0 below b
                                                                    thereis (zerop (mod (- c (* a k)) b)))))
                                                  (and (eq (not (null x)) (and brute t))
                                                       (or (null x) (= c (+ (* a x) (* b y))))))))))
  (check (equal (multiple-value-list (solve-linear-diophantine 0 0 0)) '(0 0)))
  (check (null (solve-linear-diophantine 0 0 5))))

(deftest test-modular-inverses-exhaustively
  ;; For every modulus 1..40 and every residue: an inverse exists iff gcd = 1, and it is one.
  (check (loop for m from 1 to 40
               always (loop for a from 0 below m
                            always (let ((inverse (mod-inverse a m)))
                                     (and (eq (and inverse t) (= 1 (gcd a m)))
                                          (or (null inverse)
                                              (= (mod (* a inverse) m) (mod 1 m))))))))
  (check (not (mod-inverse 4 8)))
  (check (= (mod-inverse 3 7) 5))
  (check (handler-case (progn (apply #'mod-inverse '(3 0)) nil) (type-error () t))))
(defun count-invertible (m)
  "How many residues mod M have an inverse."
  (loop for a below m count (mod-inverse a m)))

(deftest test-totient-and-euler
  ;; The two definitions of phi agree, n = 1..300, and the first values are the known ones.
  (check (loop for n from 1 to 300 always (= (totient n) (totient-from-factors n))))
  (check (equal (loop for n from 1 to 12 collect (totient n)) '(1 1 2 2 4 2 6 4 6 4 10 4)))
  ;; The invertible residues mod m are counted by phi(m), m = 1..60.
  (check (loop for m from 1 to 60 always (= (count-invertible m) (totient m))))
  ;; Euler's theorem, exhaustively: a^phi(m) = 1 (mod m) for every coprime a, m = 1..60
  (check (loop for m from 1 to 60
               always (loop for a from 1 to m
                            always (or (/= 1 (gcd a m))
                                       (= (mod-expt a (totient m) m) (mod 1 m))))))
  ;; Fermat's little theorem for the primes below 100
  (check (every (lambda (p) (loop for a from 1 below p always (= 1 (mod-expt a (1- p) p))))
                (sieve-primes 100)))
  ;; Wilson's theorem characterizes the primes up to 300 exactly
  (flet ((factorial-mod (k n) (let ((r 1)) (loop for i from 2 to k do (setf r (mod (* r i) n))) r)))
    (let ((primes (sieve-primes 300)))
      (check (loop for n from 2 to 300
                   always (eq (and (member n primes) t)
                              (= (factorial-mod (1- n) n) (1- n))))))))

(deftest test-fast-exponentiation
  ;; With invariant checking on, against the naive definition (small, so the check is cheap)
  (let ((*check-invariants* t))
    (check (for-all ((b (gen-integer -50 50)) (e (gen-integer 0 25)) (m (gen-integer 1 100)))
             (= (mod-expt b e m) (mod (expt b e) m)))))
  ;; Large cases, no invariant, against the naive definition:
  (check (for-all ((b (gen-integer 0 1000000)) (e (gen-integer 0 1500)) (m (gen-integer 1 1000000007)))
           (= (mod-expt b e m) (mod (expt b e) m))))
  (check (= (mod-expt 2 10 1000) 24))
  (check (= (mod-expt 5 0 7) 1))
  (check (= (mod-expt 5 0 1) 0))
  ;; A 64-bit exponent is instant (the naive way could not even be started):
  (check (= (mod-expt 3 (1- (expt 2 64)) 1000000007)
            (mod-expt 3 (mod (1- (expt 2 64)) 1000000006) 1000000007)))   ; Fermat reduces the exponent
  (check (handler-case (progn (apply #'mod-expt '(2 -1 5)) nil) (type-error () t))))

(deftest test-the-invariant-macro
  ;; A correct loop never violates its invariant.
  (let ((*check-invariants* t))
    (check (null (let ((n 5)) (while-invariant ((>= n 0)) (> n 0) (decf n))))))
  ;; A buggy Euclid (sequential SETF instead of parallel PSETF) is caught at once, and the
  ;; error names the invariant's SOURCE TEXT:
  (flet ((buggy-gcd (a0 b0)
           (let ((a a0) (b b0))
             (while-invariant ((= (gcd a b) (gcd a0 b0)) :label "buggy Euclid")
                 (/= b 0)
               (setf a b)
               (setf b (mod a b)))
             a)))
    (check (let ((*check-invariants* t))
             (handler-case (progn (buggy-gcd 12 18) nil)
               (invariant-violation (condition)
                 (and (equal (invariant-violation-form condition) '(= (gcd a b) (gcd a0 b0)))
                      (equal (invariant-violation-label condition) "buggy Euclid")
                      (eq (invariant-violation-phase condition) :iteration))))))
    ;; ... and with checking off, the same bug silently returns a WRONG answer:
    (check (let ((*check-invariants* nil)) (= (buggy-gcd 12 18) 18))))
  ;; Evaluation control: with checking off the invariant form is never evaluated;
  ;; with it on, it runs once on entry and once per iteration (1 + 3 = 4 times).
  (let ((evaluations 0) (n 3))
    (let ((*check-invariants* nil))
      (while-invariant ((progn (incf evaluations) t)) (> n 0) (decf n)))
    (check (= evaluations 0)))
  (let ((evaluations 0) (n 3) (*check-invariants* t))
    (while-invariant ((progn (incf evaluations) t)) (> n 0) (decf n))
    (check (= evaluations 4)))
  ;; The TEST is evaluated exactly once per iteration, plus once to exit:
  (let ((tests 0) (n 3))
    (while-invariant (t) (progn (incf tests) (> n 0)) (decf n))
    (check (= tests 4)))
  ;; No capture: a user variable named like the macro's internals is not disturbed.
  (let ((phase :mine) (check :also-mine) (*check-invariants* t) (n 2))
    (while-invariant ((and (eq phase :mine) (eq check :also-mine))) (> n 0) (decf n))
    (check (= n 0)))
  ;; (RETURN) leaves the loop early:
  (let ((n 0))
    (while-invariant (t) t (incf n) (when (= n 5) (return)))
    (check (= n 5))))

(deftest test-primes-and-factoring
  (let ((primes (sieve-primes 1000000)))
    (check (= (length (sieve-primes 100)) 25))
    (check (= (length (sieve-primes 1000)) 168))
    (check (= (length primes) 78498))
    (check (equal (sieve-primes 30) '(2 3 5 7 11 13 17 19 23 29)))
    (check (null (sieve-primes 1))))
  ;; Factorization: the product is n, every factor is prime, for n = 1..3000
  (check (loop for n from 1 to 3000
               always (let ((factors (prime-factors n)))
                        (and (= n (reduce #'* (mapcar (lambda (f) (expt (car f) (cdr f))) factors)))
                             (every (lambda (f) (= (length (prime-factors (car f))) 1)) factors)))))
  (check (equal (prime-factors 360) '((2 . 3) (3 . 2) (5 . 1))))
  (check (equal (prime-factors 1) '()))
  (check (equal (prime-factors 97) '((97 . 1)))))

(deftest test-fermat-test-and-carmichael-numbers
  (check (fermat-test 101 2))
  (check (not (fermat-test 100 3)))
  ;; 561 fools the Fermat test for EVERY coprime base, though it is composite:
  (check (= 561 (* 3 11 17)))
  (check (loop for a from 1 below 561 always (or (/= 1 (gcd a 561)) (fermat-test 561 a))))
  ;; The Carmichael numbers below 3000, by the definition:
  (check (equal (loop for n from 2 below 3000 when (carmichael-number-p n) collect n)
                '(561 1105 1729 2465 2821))))

(deftest test-miller-rabin
  ;; Against the sieve, EVERY n below 200,000
  (let ((primes (sieve-primes 200000)))
    (check (equal (loop for n from 0 to 200000 when (miller-rabin-prime-p n) collect n) primes)))
  ;; Carmichael numbers do not fool it
  (check (notany #'miller-rabin-prime-p '(561 1105 1729 2465 2821 6601)))
  ;; The base set matters. 2047 = 23 * 89 is a strong pseudoprime to base 2:
  (check (= 2047 (* 23 89)))
  (check (miller-rabin-prime-p 2047 '(2)))           ; WRONG answer, with one base
  (check (not (miller-rabin-prime-p 2047 '(2 3))))
  ;; 3215031751 = 151 * 751 * 28351 is a strong pseudoprime to bases 2, 3, 5 and 7:
  (check (= 3215031751 (* 151 751 28351)))
  (check (miller-rabin-prime-p 3215031751 '(2 3 5 7)))   ; WRONG answer
  (check (not (miller-rabin-prime-p 3215031751)))        ; the default twelve bases get it right
  ;; Known large primes and composites
  (check (miller-rabin-prime-p (1- (expt 2 61))))        ; a Mersenne prime
  (check (miller-rabin-prime-p 1000000007))
  (check (miller-rabin-prime-p (- (expt 2 64) 59)))      ; the largest prime below 2^64
  (check (not (miller-rabin-prime-p (1- (expt 2 64)))))
  (check (not (miller-rabin-prime-p (1+ (expt 2 61)))))  ; divisible by 3
  (check (not (miller-rabin-prime-p (* 1000000007 1000000009))))
  (check (= (next-prime 100) 101))
  (check (= (next-prime 1000000) 1000003)))

(deftest test-chinese-remainder-theorem
  ;; The CRT bijection, exhaustively: mod 3, 5, 7 -> mod 105, all 105 values
  (let ((moduli '(3 5 7)))
    (check (loop for x below 105
                 always (= x (chinese-remainder (mapcar (lambda (m) (mod x m)) moduli) moduli))))
    (check (= 105 (length (remove-duplicates
                           (loop for a below 3
                                 append (loop for b below 5
                                              append (loop for c below 7
                                                           collect (chinese-remainder (list a b c)
                                                                                      moduli)))))))))
  (check (= (chinese-remainder '(2 3 2) '(3 5 7)) 23))      ; Sun Zi's classical problem
  (check (null (chinese-remainder '(1 2) '(4 6))))          ; not coprime
  ;; With three ~20-bit primes the modulus is over 2^60:
  (let* ((p (next-prime 1000000)) (q (next-prime p)) (r (next-prime q)) (moduli (list p q r)))
    (check (for-all ((x (gen-integer 0 (1- (* p q r)))))
             (= x (chinese-remainder (mapcar (lambda (m) (mod x m)) moduli) moduli))))))
