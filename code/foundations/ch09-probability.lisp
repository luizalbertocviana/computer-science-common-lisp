(in-package :cs)

(define-condition conditioning-on-null-event (error)
  ()
  (:report "Cannot condition on an event of probability zero."))

(defun valid-space-p (space)
  "Non-negative rational weights summing to exactly 1."
  (and (every (lambda (entry) (and (rationalp (cdr entry)) (>= (cdr entry) 0))) space)
       (= 1 (reduce #'+ space :key #'cdr))))

(defun weighted-space (pairs)
  "A probability space from (outcome . weight) pairs, normalized to total weight 1."
  (let ((total (reduce #'+ pairs :key #'cdr)))
    (unless (and (every (lambda (pair) (and (rationalp (cdr pair)) (>= (cdr pair) 0))) pairs)
                 (plusp total))
      (error "A space needs non-negative rational weights with a positive total: ~S" pairs))
    (mapcar (lambda (pair) (cons (car pair) (/ (cdr pair) total))) pairs)))

(defun uniform-space (outcomes)
  (let ((n (length outcomes)))
    (mapcar (lambda (outcome) (cons outcome (/ 1 n))) outcomes)))

(defun event-probability (space predicate)
  "P(event), the event being the outcomes satisfying PREDICATE."
  (loop for (outcome . weight) in space
        when (funcall predicate outcome) sum weight))

(defun conditional-probability (space event given)
  "P(EVENT | GIVEN); signals CONDITIONING-ON-NULL-EVENT when P(GIVEN) = 0."
  (let ((given-probability (event-probability space given)))
    (when (zerop given-probability)
      (error 'conditioning-on-null-event))
    (/ (event-probability space (lambda (outcome)
                                  (and (funcall event outcome) (funcall given outcome))))
       given-probability)))

(defun expectation (space function)
  "E[X] where X is FUNCTION applied to the outcome."
  (loop for (outcome . weight) in space
        sum (* weight (funcall function outcome))))

(defun space-variance (space function)
  (let ((mu (expectation space function)))
    (expectation space (lambda (outcome) (expt (- (funcall function outcome) mu) 2)))))

(defun covariance (space x y)
  (- (expectation space (lambda (outcome) (* (funcall x outcome) (funcall y outcome))))
     (* (expectation space x) (expectation space y))))

(defun product-spaces (spaces)
  "The product of a list of spaces: outcomes are lists, weights multiply (independence)."
  (if (null spaces)
      (list (cons '() 1))
      (let ((rest (product-spaces (rest spaces))))
        (loop for (outcome . weight) in (first spaces)
              append (loop for (tuple . tuple-weight) in rest
                           collect (cons (cons outcome tuple) (* weight tuple-weight)))))))

(defun power-space (space n)
  "N independent repetitions of SPACE."
  (product-spaces (make-list n :initial-element space)))

(defun distribution-of (space function)
  "The space of VALUES of FUNCTION: equal values merged, weights added."
  (let ((table '()))
    (loop for (outcome . weight) in space
          do (let* ((value (funcall function outcome))
                    (entry (assoc value table :test #'equal)))
               (if entry
                   (incf (cdr entry) weight)
                   (push (cons value weight) table))))
    (nreverse table)))

(defun bayes-update (prior likelihood)
  "PRIOR is a space of hypotheses; LIKELIHOOD maps a hypothesis to P(evidence | hypothesis).
Returns the posterior space."
  (weighted-space (mapcar (lambda (entry)
                            (cons (car entry) (* (cdr entry) (funcall likelihood (car entry)))))
                          prior)))
(defmacro probability ((&rest bindings) event &key given)
  "The probability of EVENT over the product of the spaces in BINDINGS, ((variable space) ...),
with each VARIABLE bound to its component of the outcome. With :GIVEN, the conditional
probability. Space forms are evaluated once, left to right."
  (with-gensyms (outcome)
    (flet ((predicate (form)
             `(lambda (,outcome)
                (destructuring-bind ,(mapcar #'first bindings) ,outcome
                  (declare (ignorable ,@(mapcar #'first bindings)))
                  ,form))))
      (let ((space `(product-spaces (list ,@(mapcar #'second bindings)))))
        (if given
            `(conditional-probability ,space ,(predicate event) ,(predicate given))
            `(event-probability ,space ,(predicate event)))))))

(defmacro expected-value ((&rest bindings) expression)
  "The expectation of EXPRESSION over the product of the spaces in BINDINGS."
  (with-gensyms (outcome)
    `(expectation (product-spaces (list ,@(mapcar #'second bindings)))
                  (lambda (,outcome)
                    (destructuring-bind ,(mapcar #'first bindings) ,outcome
                      (declare (ignorable ,@(mapcar #'first bindings)))
                      ,expression)))))
(defparameter *die* (uniform-space '(1 2 3 4 5 6)))

(defun birthday-collision-probability (people days)
  "Exact P(at least two of PEOPLE share a birthday among DAYS equally likely days)."
  (- 1 (loop with product = 1
             for i from 0 below people
             do (setf product (* product (/ (max 0 (- days i)) days)))
             finally (return product))))

(defun monty-hall-space ()
  "Outcomes (prize pick host). Prize and pick are uniform over doors 1..3. The host KNOWS:
he opens a door that is neither the pick nor the prize, choosing uniformly when he has
two goat doors to choose from."
  (let ((entries '()))
    (dolist (prize '(1 2 3))
      (dolist (pick '(1 2 3))
        (let ((options (remove-if (lambda (door) (or (= door pick) (= door prize))) '(1 2 3))))
          (dolist (host options)
            (push (cons (list prize pick host) (/ 1 (* 9 (length options)))) entries)))))
    (weighted-space (nreverse entries))))

(defun ignorant-host-space ()
  "The variant in which the host does NOT know: he opens a uniformly random door other than
the pick, and may reveal the prize."
  (let ((entries '()))
    (dolist (prize '(1 2 3))
      (dolist (pick '(1 2 3))
        (dolist (host (remove pick '(1 2 3)))
          (push (cons (list prize pick host) 1/18) entries))))
    (weighted-space (nreverse entries))))

(defun coupon-all-seen-probability (types draws)
  "P(every one of TYPES coupon types has appeared within DRAWS draws), by inclusion-exclusion."
  (loop for j from 0 to types
        sum (* (expt -1 j) (binomial types j) (expt (/ (- types j) types) draws))))

(defun harmonic-number (n)
  (loop for i from 1 to n sum (/ 1 i)))
(deftest test-spaces-and-validation
  (check (valid-space-p *die*))
  (check (= (event-probability *die* #'evenp) 1/2))
  (check (= (expectation *die* #'identity) 7/2))
  (check (= (space-variance *die* #'identity) 35/12))
  (check (valid-space-p (weighted-space '((a . 1) (b . 2) (c . 5)))))
  (check (equal (weighted-space '((a . 1) (b . 3))) '((a . 1/4) (b . 3/4))))
  ;; Bad weights are rejected
  (check (handler-case (progn (weighted-space '((a . -1) (b . 2))) nil) (error () t)))
  (check (handler-case (progn (weighted-space '((a . 0) (b . 0))) nil) (error () t)))
  (check (handler-case (progn (weighted-space '((a . 0.5) (b . 0.5))) nil) (error () t)))
  (check (not (valid-space-p '((a . 1/2) (b . 1/3)))))
  ;; Conditioning on an impossible event is an error, not a division by zero
  (check (handler-case (conditional-probability *die* #'evenp (lambda (x) (> x 6)))
           (conditioning-on-null-event () t)))
  ;; Product spaces: sizes and total weight
  (check (= (length (power-space *die* 3)) 216))
  (check (valid-space-p (power-space *die* 3)))
  (check (valid-space-p (product-spaces '())))
  (check (= (event-probability (product-spaces '()) (constantly t)) 1)))

(deftest test-the-probability-macros
  (check (= (probability ((a *die*) (b *die*)) (= (+ a b) 7)) 1/6))
  (check (= (probability ((a *die*) (b *die*)) (or (= a 6) (= b 6))) 11/36))
  (check (= (probability ((a *die*) (b *die*)) (= (+ a b) 7) :given (= a 3)) 1/6))
  (check (= (probability ((a *die*) (b *die*)) (= a 6) :given (= (+ a b) 12)) 1))
  (check (= (expected-value ((a *die*) (b *die*)) (+ a b)) 7))
  ;; Space forms are evaluated exactly once, even though the macro visits 36 outcomes
  (let ((evaluations 0))
    (probability ((a (progn (incf evaluations) *die*))) (evenp a))
    (check (= evaluations 1)))
  ;; No capture: variables named like the macro's own parameters work
  (check (= (probability ((outcome *die*) (bindings *die*)) (< outcome bindings)) 5/12))
  ;; The expansion has the documented shape
  (check (eq (first (macroexpand-1 '(probability ((a s)) (foo a)))) 'event-probability))
  (check (eq (first (macroexpand-1 '(probability ((a s)) (foo a) :given (bar a))))
             'conditional-probability)))

(deftest test-independence
  (let ((two-dice (product-spaces (list *die* *die*))))
    ;; The sum being 7 is independent of the first die; the sum being 8 is not.
    (flet ((independent-p (a b)
             (= (event-probability two-dice (lambda (o) (and (funcall a o) (funcall b o))))
                (* (event-probability two-dice a) (event-probability two-dice b)))))
      (check (independent-p (lambda (o) (= 7 (+ (first o) (second o)))) (lambda (o) (= 3 (first o)))))
      (check (not (independent-p (lambda (o) (= 8 (+ (first o) (second o)))) (lambda (o) (= 3 (first o))))))))
  ;; Pairwise independent does NOT mean mutually independent.
  (let ((coins (power-space '((h . 1/2) (tl . 1/2)) 2)))
    (flet ((p (&rest predicates)
             (event-probability coins (lambda (o) (every (lambda (f) (funcall f o)) predicates))))
           (first-heads (o) (eq (first o) 'h))
           (second-heads (o) (eq (second o) 'h))
           (equal-coins (o) (eq (first o) (second o))))
      (check (= (p #'first-heads #'second-heads) (* (p #'first-heads) (p #'second-heads))))
      (check (= (p #'first-heads #'equal-coins) (* (p #'first-heads) (p #'equal-coins))))
      (check (= (p #'second-heads #'equal-coins) (* (p #'second-heads) (p #'equal-coins))))
      (check (/= (p #'first-heads #'second-heads #'equal-coins)
                 (* (p #'first-heads) (p #'second-heads) (p #'equal-coins)))))))

(deftest test-bayes-and-the-base-rate-fallacy
  ;; 1% of people are sick. The test detects 99% of the sick and wrongly flags 5% of the healthy.
  (let* ((prior (weighted-space '((sick . 1/100) (healthy . 99/100))))
         (posterior (bayes-update prior (lambda (h) (if (eq h 'sick) 99/100 5/100)))))
    ;; A positive result makes you sick with probability only 1/6.
    (check (= (cdr (assoc 'sick posterior)) 1/6))
    (check (valid-space-p posterior))
    ;; The same number, computed a second way: a two-stage space and conditioning
    (let ((two-stage (weighted-space
                      (loop for (state . p) in prior
                            append (list (cons (list state :positive)
                                               (* p (if (eq state 'sick) 99/100 5/100)))
                                         (cons (list state :negative)
                                               (* p (if (eq state 'sick) 1/100 95/100))))))))
      (check (valid-space-p two-stage))
      (check (= 1/6 (conditional-probability two-stage
                                             (lambda (o) (eq (first o) 'sick))
                                             (lambda (o) (eq (second o) :positive)))))
      (check (= (event-probability two-stage (lambda (o) (eq (second o) :positive)))
                (+ (* 1/100 99/100) (* 99/100 5/100)))))))

(deftest test-monty-hall
  (let ((space (monty-hall-space)))
    (check (valid-space-p space))
    ;; Unconditionally: staying wins 1/3 of the time, switching wins 2/3
    (check (= (event-probability space (lambda (o) (= (first o) (second o)))) 1/3))
    (check (= (event-probability space (lambda (o) (/= (first o) (second o)))) 2/3))
    ;; You pick door 1; the host opens door 3. The prize is behind door 2 with probability 2/3:
    (flet ((picked-1-host-3 (o) (and (= (second o) 1) (= (third o) 3))))
      (check (= (conditional-probability space (lambda (o) (= (first o) 2)) #'picked-1-host-3) 2/3))
      (check (= (conditional-probability space (lambda (o) (= (first o) 1)) #'picked-1-host-3) 1/3))))
  ;; If the host does NOT know where the prize is, and happens to reveal a goat, the odds are even:
  (let ((space (ignorant-host-space)))
    (check (valid-space-p space))
    (check (= (conditional-probability space
                                       (lambda (o) (= (first o) (second o)))
                                       (lambda (o) (/= (third o) (first o))))
              1/2))))

(deftest test-birthday-problem
  (check (= (birthday-collision-probability 0 365) 0))
  (check (= (birthday-collision-probability 1 365) 0))
  (check (= (birthday-collision-probability 366 365) 1))
  (check (< (birthday-collision-probability 22 365) 1/2))
  (check (> (birthday-collision-probability 23 365) 1/2))
  (check (< (abs (- (float (birthday-collision-probability 23 365) 1d0) 0.5072972343d0)) 1d-9))
  ;; The formula agrees with exhaustive enumeration for every small case
  (check (loop for days from 1 to 7
               always (loop for people from 0 to 5
                            always (let ((space (power-space (uniform-space (loop for d below days collect d))
                                                             people)))
                                     (= (birthday-collision-probability people days)
                                        (event-probability space
                                                           (lambda (o) (/= (length (remove-duplicates o))
                                                                           (length o))))))))))

(deftest test-linearity-of-expectation-by-enumeration
  ;; Expected collisions: n items into m bins, by enumeration of all m^n assignments
  (check (= (expected-value ((a *die*) (b *die*))  (if (= a b) 1 0)) 1/6))
  (let ((bin (uniform-space '(0 1 2 3))))
    (check (= (expected-value ((a bin) (b bin) (c bin) (d bin))
                (+ (if (= a b) 1 0) (if (= a c) 1 0) (if (= a d) 1 0)
                   (if (= b c) 1 0) (if (= b d) 1 0) (if (= c d) 1 0)))
              3/2)))                                                  ; C(4,2)/4
  (check (loop for n from 0 to 5
               always (loop for m from 1 to 5
                            always (= (expectation (power-space (uniform-space (loop for i below m collect i)) n)
                                                   (lambda (o) (loop for (x . rest) on o
                                                                     sum (count x rest))))
                                      (/ (binomial n 2) m)))))
  ;; A random permutation has exactly ONE fixed point on average, for every n
  ;; (here over all n! permutations of Chapter 8), and no fixed point with probability D_n / n!
  (check (loop for n from 1 to 7
               always (let ((space (uniform-space (collect-generated #'map-permutations
                                                                     (loop for i below n collect i)))))
                        (and (= 1 (expectation space (lambda (p) (loop for x in p for i from 0 count (= x i)))))
                             (= (event-probability space (lambda (p) (loop for x in p for i from 0 never (= x i))))
                                (/ (derangements-by-recurrence n) (factorial n))))))))

(deftest test-binomial-distribution
  (let ((bernoulli (weighted-space '((1 . 1/3) (0 . 2/3)))) (p 1/3))
    (check (loop for n from 0 to 8
                 always (let* ((space (power-space bernoulli n))
                               (counts (distribution-of space (lambda (o) (reduce #'+ o)))))
                          (and (loop for k from 0 to n
                                     always (= (cdr (assoc k counts))
                                               (* (binomial n k) (expt p k) (expt (- 1 p) (- n k)))))
                               (= (expectation space (lambda (o) (reduce #'+ o))) (* n p))
                               (= (space-variance space (lambda (o) (reduce #'+ o)))
                                  (* n p (- 1 p)))))))))

(deftest test-coupon-collector
  ;; The inclusion-exclusion formula against brute-force enumeration (3 types, up to 7 draws)
  (check (loop for draws from 0 to 7
               always (= (coupon-all-seen-probability 3 draws)
                         (event-probability (power-space (uniform-space '(0 1 2)) draws)
                                            (lambda (o) (= 3 (length (remove-duplicates o))))))))
  ;; Expected draws = n H_n, as the sum of P(not done after t draws), truncated where the
  ;; tail is below 10^-9 (exact rational arithmetic throughout)
  (check (loop for n from 1 to 4
               always (< (abs (- (loop for draws from 0 below 300
                                       sum (- 1 (coupon-all-seen-probability n draws)))
                                 (* n (harmonic-number n))))
                         1/1000000000)))
  (check (= (* 3 (harmonic-number 3)) 11/2)))
(defun gen-triples ()
  "A generator of lists of (weight x y) triples."
  (gen-list (lambda (rng)
              (list (1+ (random-below rng 9)) (random-below rng 21) (random-below rng 21)))
            :max-length 8))

(defun triples->space (triples)
  (weighted-space (mapcar (lambda (triple) (cons triple (first triple))) triples)))

(deftest test-expectation-laws-on-random-spaces
  (check (for-all ((triples (gen-triples)))
           (or (null triples)
               (let* ((space (triples->space triples))
                      (x #'second) (y #'third)
                      (mu (expectation space x))
                      (var (space-variance space x)))
                 (and (valid-space-p space)
                      ;; linearity of expectation, with dependent X and Y
                      (= (expectation space (lambda (o) (+ (* 3 (funcall x o)) (* -2 (funcall y o)))))
                         (- (* 3 mu) (* 2 (expectation space y))))
                      ;; the variance of a sum includes the covariance
                      (= (space-variance space (lambda (o) (+ (funcall x o) (funcall y o))))
                         (+ var (space-variance space y) (* 2 (covariance space x y))))
                      ;; Var X = E[X^2] - E[X]^2
                      (= var (- (expectation space (lambda (o) (expt (funcall x o) 2))) (expt mu 2)))
                      ;; Markov: P(X >= a) <= E[X]/a
                      (loop for a from 1 to 5
                            always (<= (event-probability space (lambda (o) (>= (funcall x o) a)))
                                       (/ mu a)))
                      ;; Chebyshev: P(|X - mu| >= k) <= Var/k^2
                      (loop for k in '(1 2 5)
                            always (<= (event-probability space (lambda (o) (>= (abs (- (funcall x o) mu)) k)))
                                       (/ var (* k k))))
                      ;; the law of total probability, splitting on X >= 10
                      (let ((b (lambda (o) (>= (funcall x o) 10)))
                            (a (lambda (o) (evenp (funcall y o)))))
                        (or (zerop (event-probability space b))
                            (zerop (event-probability space (complement b)))
                            (= (event-probability space a)
                               (+ (* (conditional-probability space a b) (event-probability space b))
                                  (* (conditional-probability space a (complement b))
                                     (event-probability space (complement b))))))))))))
  ;; Independence: on a PRODUCT space, E[XY] = E[X]E[Y] and variances add
  (check (for-all ((s1 (gen-triples)) (s2 (gen-triples)))
           (or (null s1) (null s2)
               (let* ((a (triples->space s1)) (b (triples->space s2))
                      (both (product-spaces (list a b)))
                      (x (lambda (o) (second (first o))))
                      (y (lambda (o) (third (second o)))))
                 (and (zerop (covariance both x y))
                      (= (space-variance both (lambda (o) (+ (funcall x o) (funcall y o))))
                         (+ (space-variance both x) (space-variance both y)))))))))

(deftest test-chebyshev-is-tight
  ;; X = +-k with probability 1/(2k^2) each, else 0: variance 1 and P(|X| >= k) = 1/k^2 exactly.
  (dolist (k '(1 2 3 5 10))
    (let ((space (weighted-space (list (cons (- k) (/ 1 (* 2 k k)))
                                       (cons k (/ 1 (* 2 k k)))
                                       (cons 0 (- 1 (/ 1 (* k k))))))))
      (check (= (space-variance space #'identity) 1))
      (check (= (event-probability space (lambda (x) (>= (abs x) k))) (/ 1 (* k k)))))))
(defun simulate-probability (rng trials experiment)
  "The fraction (a double-float) of TRIALS in which (funcall EXPERIMENT RNG) is true."
  (/ (loop repeat trials count (funcall experiment rng)) (float trials 1d0)))

(defun proportion-tolerance (p trials failure-probability)
  "By Chebyshev: the sample proportion of TRIALS independent trials differs from P by more
than the returned amount with probability at most FAILURE-PROBABILITY."
  (sqrt (/ (* (float p 1d0) (- 1d0 (float p 1d0))) (* trials failure-probability))))

(deftest test-simulation-against-exact-answers
  (dolist (seed '(1 424242 20240101))
    (let ((rng (make-rng seed)))
      ;; Two dice sum to 7: exact 1/6
      (let ((estimate (simulate-probability
                       rng 60000
                       (lambda (r) (= 7 (+ (1+ (random-below r 6)) (1+ (random-below r 6))))))))
        (check (< (abs (- estimate (/ 1d0 6))) (proportion-tolerance 1/6 60000 0.01d0))))
      ;; The birthday problem with 23 people: exact value above 1/2
      (let ((estimate (simulate-probability
                       rng 20000
                       (lambda (r)
                         (let ((days (loop repeat 23 collect (random-below r 365))))
                           (/= (length (remove-duplicates days)) 23)))))
            (exact (birthday-collision-probability 23 365)))
        (check (< (abs (- estimate (float exact 1d0)))
                  (proportion-tolerance exact 20000 0.01d0))))))
  ;; The tolerance shrinks like 1/sqrt(N):
  (check (< (abs (- (/ (proportion-tolerance 1/2 10000 0.01d0)
                       (proportion-tolerance 1/2 40000 0.01d0))
                    2d0))
            1d-9)))
(defun mean (list)
  (/ (reduce #'+ list) (length list)))

(defun population-variance (list)
  "Two-pass: subtract the mean first. Stable."
  (let ((m (mean list)))
    (/ (reduce #'+ (mapcar (lambda (x) (expt (- x m) 2)) list)) (length list))))

(defun sample-variance (list)
  "Bessel's correction: divide by n - 1."
  (let ((m (mean list)))
    (/ (reduce #'+ (mapcar (lambda (x) (expt (- x m) 2)) list)) (1- (length list)))))

(defun naive-population-variance (list)
  "E[x^2] - mean^2. UNSTABLE in floating point: shown here to be avoided."
  (- (/ (reduce #'+ (mapcar (lambda (x) (* x x)) list)) (length list))
     (expt (mean list) 2)))

(defun make-welford ()
  "A closure accumulating a stream with Welford's algorithm. Messages: (:add x), :count,
:mean, :variance (population) and :sample-variance. O(1) time per item, O(1) memory."
  (let ((count 0) (running-mean 0) (sum-of-squares 0))
    (lambda (message &optional x)
      (ecase message
        (:add (incf count)
         (let ((delta (- x running-mean)))
           (incf running-mean (/ delta count))
           (incf sum-of-squares (* delta (- x running-mean))))
         x)
        (:count count)
        (:mean running-mean)
        (:variance (/ sum-of-squares count))
        (:sample-variance (/ sum-of-squares (1- count)))))))

(defun welford-variance (list)
  (let ((w (make-welford)))
    (dolist (x list) (funcall w :add x))
    (funcall w :variance)))

(deftest test-statistics-in-exact-arithmetic
  (check (= (mean '(1 2 3 4)) 5/2))
  (check (= (population-variance '(2 4 4 4 5 5 7 9)) 4))        ; the classic: mean 5, sd 2
  (check (= (sample-variance '(2 4 4 4 5 5 7 9)) 32/7))
  ;; In exact arithmetic, all three formulas and Welford agree on random data
  (check (for-all ((xs (gen-list (gen-integer -1000 1000) :max-length 12)))
           (or (null xs)
               (let ((exact (population-variance xs)))
                 (and (= exact (naive-population-variance xs))
                      (= exact (welford-variance xs))
                      (let ((w (make-welford)))
                        (dolist (x xs) (funcall w :add x))
                        (and (= (funcall w :count) (length xs))
                             (= (funcall w :mean) (mean xs))))))))))

(deftest test-catastrophic-cancellation
  ;; Four measurements near one billion. Exact arithmetic: the offsets 4 7 13 16 have
  ;; population variance exactly 45/2.
  (let* ((data '(1000000004d0 1000000007d0 1000000013d0 1000000016d0))
         (exact (population-variance (mapcar #'rational data))))
    (check (= exact 45/2))
    ;; The textbook one-pass formula in double precision is wildly wrong (squares near 10^18
    ;; are spaced 128 apart), while two-pass and Welford are accurate:
    (check (> (abs (- (naive-population-variance data) 22.5d0)) 1d0))
    (check (minusp (naive-population-variance data)))              ; a NEGATIVE variance
    (check (< (abs (- (population-variance data) 22.5d0)) 1d-6))
    (check (< (abs (- (welford-variance data) 22.5d0)) 1d-6))))
