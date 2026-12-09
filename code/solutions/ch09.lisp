(in-package :cs)

;; 9.6: merging Welford accumulators (Chan, Golub and LeVeque)
(defun welford-state (list)
  "(count mean sum-of-squared-deviations) for LIST."
  (let ((count 0) (mean 0) (m2 0))
    (dolist (x list)
      (incf count)
      (let ((delta (- x mean)))
        (incf mean (/ delta count))
        (incf m2 (* delta (- x mean)))))
    (list count mean m2)))

(defun merge-welford-states (a b)
  (destructuring-bind (na mean-a m2a) a
    (destructuring-bind (nb mean-b m2b) b
      (cond ((zerop na) b)
            ((zerop nb) a)
            (t (let* ((n (+ na nb))
                      (delta (- mean-b mean-a)))
                 (list n
                       (+ mean-a (/ (* delta nb) n))
                       (+ m2a m2b (/ (* delta delta na nb) n)))))))))

(deftest test-solutions-ch9
  ;; 9.1
  (check (= (event-probability (power-space *die* 4) (lambda (o) (member 6 o)))
            (- 1 (expt 5/6 4))
            671/1296))
  (check (> 671/1296 1/2))
  (check (< (- 1 (expt 35/36 24)) 1/2))
  (check (< (abs (- (float (- 1 (expt 35/36 24)) 1d0) 0.4914038761d0)) 1d-9))
  ;; 9.2: a dependent pair, with E[X+Y] = E[X] + E[Y] but E[XY] /= E[X]E[Y]
  (check (= (expectation *die* (lambda (x) (+ x x))) 7))
  (check (= (expectation *die* (lambda (x) (* x x))) 91/6))
  (check (/= (expectation *die* (lambda (x) (* x x))) (* (expectation *die* #'identity)
                                                          (expectation *die* #'identity))))
  ;; 9.3: the two-children puzzle
  (let ((children (uniform-space '((b b) (b g) (g b) (g g)))))    ; (older younger)
    (check (= 1/3 (conditional-probability children
                                           (lambda (c) (equal c '(b b)))
                                           (lambda (c) (member 'b c)))))
    (check (= 1/2 (conditional-probability children
                                           (lambda (c) (equal c '(b b)))
                                           (lambda (c) (eq (first c) 'b))))))
  ;; 9.4: the maximum of two dice
  (let* ((two (power-space *die* 2))
         (maximum (distribution-of two (lambda (o) (reduce #'max o)))))
    (check (valid-space-p maximum))
    (check (= (cdr (assoc 6 maximum)) 11/36))
    (check (= (cdr (assoc 1 maximum)) 1/36))
    (check (= (expectation two (lambda (o) (reduce #'max o))) 161/36)))
  ;; 9.5: Var Binomial(n, p) = n p (1 - p), by enumeration, for several p
  (dolist (p '(1/2 1/3 1/5))
    (let ((bernoulli (weighted-space (list (cons 1 p) (cons 0 (- 1 p))))))
      (check (loop for n from 0 to 6
                   always (= (space-variance (power-space bernoulli n) (lambda (o) (reduce #'+ o)))
                             (* n p (- 1 p)))))))
  ;; 9.6: merging two accumulators equals processing the concatenation, exactly
  (check (for-all ((xs (gen-list (gen-integer -100 100) :max-length 10))
                   (ys (gen-list (gen-integer -100 100) :max-length 10)))
           (let ((merged (merge-welford-states (welford-state xs) (welford-state ys)))
                 (whole (welford-state (append xs ys))))
             (and (equal merged whole)
                  (or (null (append xs ys))
                      (= (/ (third merged) (first merged)) (population-variance (append xs ys))))))))
  ;; 9.7: the naive formula's error as the shift grows (double precision, SBCL x86-64)
  (flet ((naive-error (shift)
           (let ((data (mapcar (lambda (x) (+ x shift)) '(4d0 7d0 13d0 16d0))))
             (abs (- (naive-population-variance data) 22.5d0)))))
    (check (zerop (naive-error 0d0)))
    (check (zerop (naive-error 1d6)))
    (check (zerop (naive-error 1d7)))
    (check (>= (naive-error 1d8) 0.4d0))          ; first visible damage (22.0 instead of 22.5)
    (check (> (naive-error 1d9) 100d0))))        ; useless: the result is negative
