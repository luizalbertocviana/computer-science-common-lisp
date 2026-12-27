(in-package :cs)

(define-adt fraction
  ((top :type integer) (bottom :type (integer 1)))
  (:invariant (= (gcd top bottom) 1))
  (:generator (rng)
    (let ((q (/ (- (random-below rng 41) 20) (1+ (random-below rng 12)))))
      (list (numerator q) (denominator q))))
  (:law lowest-terms (f)
    (= (denominator (/ (fraction-top f) (fraction-bottom f))) (fraction-bottom f))))

(deftest test-solution-cap4
  (check (null (test-fraction-laws :trials 200)))
  (check (eq (violation-kind (lambda () (make-fraction 2 4))) :invariant))
  (check (eq (violation-kind (lambda () (make-fraction 1 0))) :type)))
