(in-package :cs)

(defun witness-violation (f g c n0 limit)
  "The first n in [N0, LIMIT] with f(n) > C*g(n), or NIL."
  (loop for n from n0 to limit
        when (> (funcall f n) (* c (funcall g n))) return n))

(defun polynomial-value (coefficients n)
  "COEFFICIENTS run from the constant term upward (Horner's rule)."
  (reduce (lambda (a acc) (+ a (* n acc))) coefficients :from-end t :initial-value 0))

(defun polynomial-theta-witness (coefficients)
  "(values c1 c2 n0) from the theorem of 29.5; the leading coefficient must be positive."
  (let ((leading (car (last coefficients)))
        (rest-sum (reduce #'+ (butlast coefficients) :key #'abs)))
    (check-type leading (rational (0)))
    (values (/ leading 2)
            (+ rest-sum leading)
            (max 1 (ceiling (* 2 rest-sum) leading)))))

(deftest test-polynomial-witness
  (let ((rng (make-rng 2029)))
    (dotimes (trial 300)
      (let* ((degree (random-below rng 5))
             (coefficients (append (loop repeat degree
                                         collect (- (random-below rng 101) 50))
                                   (list (1+ (random-below rng 20))))))
        (multiple-value-bind (c1 c2 n0) (polynomial-theta-witness coefficients)
          (let ((p (lambda (n) (polynomial-value coefficients n)))
                (power (lambda (n) (expt n degree))))
            (check (not (witness-violation p power c2 n0 (+ n0 200))))
            (check (not (witness-violation (lambda (n) (* c1 (funcall power n)))
                                           p 1 n0 (+ n0 200))))))))))

(deftest test-witness-refutation
  ;; 100n <= n^2 fails below 100, so n0 matters ...
  (check (= (witness-violation (lambda (n) (* 100 n)) (lambda (n) (* n n)) 1 1 500) 1))
  (check (not (witness-violation (lambda (n) (* 100 n)) (lambda (n) (* n n)) 1 100 500)))
  ;; ... and n^2 <= 1000n survives every test up to 1000, then fails.
  (check (not (witness-violation (lambda (n) (* n n)) #'identity 1000 1 1000)))
  (check (= (witness-violation (lambda (n) (* n n)) #'identity 1000 1 2000) 1001)))
(defun count-triples (n)
  (let ((count 0))
    (dotimes (i n count)
      (loop for j from (1+ i) below n
            do (loop for k from (1+ j) below n
                     do (incf count))))))

(defun count-multiple-pairs (n)
  (let ((count 0))
    (loop for i from 1 to n
          do (loop for j from i to n by i
                   do (incf count)))
    count))

(deftest test-operation-counts
  (loop for n from 0 to 60
        do (check (= (count-triples n) (binomial n 3))))
  (loop for n from 1 to 300
        for count = (count-multiple-pairs n)
        for harmonic = (harmonic-number n)
        do (check (= count (loop for i from 1 to n sum (floor n i))))
           (check (< (* n (1- harmonic)) count))
           (check (<= count (* n harmonic)))))
(defun growth-compare (f g)
  "F and G are lists (b k m) standing for b^n * n^k * (log n)^m.
Returns :SMALLER when f is in o(g), :LARGER when g is in o(f), else :SAME."
  (loop for x in f
        for y in g
        unless (= x y) return (if (< x y) :smaller :larger)
        finally (return :same)))

(defun log-growth-ratio (f g n)
  "ln(f(n)/g(n)) as a double float, for n >= 3."
  (destructuring-bind (b1 k1 m1) f
    (destructuring-bind (b2 k2 m2) g
      (+ (* n (log (float (/ b1 b2) 1d0)))
         (* (- k1 k2) (log (float n 1d0)))
         (* (- m1 m2) (log (log (float n 1d0))))))))

(deftest test-growth-order
  (let ((ordered '((1 0 0)        ; 1
                   (1 0 1)        ; log n
                   (1 1/2 0)      ; sqrt n
                   (1 1 0)        ; n
                   (1 1 1)        ; n log n
                   (1 2 0)        ; n^2
                   (1 3 0)        ; n^3
                   (2 0 0)        ; 2^n
                   (2 1 0)        ; n 2^n
                   (3 0 0))))     ; 3^n
    (loop for (f . larger) on ordered
          do (check (eq (growth-compare f f) :same))
             (dolist (g larger)
               (check (eq (growth-compare f g) :smaller))
               (check (eq (growth-compare g f) :larger))))))

(deftest test-log-factor-ratio
  ;; n log n over n is log n: the ratio's logarithm is ln ln n.
  (check (< (abs (- (log-growth-ratio '(1 1 1) '(1 1 0) 1000) (log (log 1000d0)))) 1d-9)))

(deftest test-asymptotic-is-eventual
  ;; 1.001^n eventually beats n^10, but not at n = 1000 or n = 100,000.
  (let ((exponential '(1001/1000 0 0))
        (polynomial '(1 10 0)))
    (check (eq (growth-compare exponential polynomial) :larger))
    (check (minusp (log-growth-ratio exponential polynomial 1000)))
    (check (minusp (log-growth-ratio exponential polynomial 100000)))
    (check (plusp (log-growth-ratio exponential polynomial 200000)))))
(deftest test-incomparable-growth
  (let ((f (lambda (n) (if (evenp n) n 1)))
        (g (lambda (n) (if (evenp n) 1 n))))
    ;; Each candidate witness c = 1000 fails in both directions.
    (check (witness-violation f g 1000 1 5000))
    (check (witness-violation g f 1000 1 5000))))
