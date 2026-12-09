(in-package :cs)

(define-sentence unique-successor-p ((r . 2))
  (forall x (exists y (and (r x y) (forall z (implies (r x z) (= z y)))))))

(define-sentence at-least-three-p ((p . 1))
  (exists (x y z) (and (not (= x y)) (not (= x z)) (not (= y z)))))

(define-sentence at-most-two-p ((p . 1))
  (forall (x y z) (or (= x y) (= x z) (= y z))))

(deftest test-solutions-ch4
  ;; 4.1: a 2-cycle has unique successors; a relation giving 0 two successors does not.
  (check (unique-successor-p (make-model '(0 1) '((r (0 1) (1 0))))))
  (check (not (unique-successor-p (make-model '(0 1) '((r (0 0) (0 1) (1 0)))))))
  ;; 4.2: if some object fails P, then (exists x (implies (p x) (q x))) holds,
  ;; because that object makes the implication vacuously true. All models, sizes 1..3.
  (dolist (n '(1 2 3))
    (check (valid-over-p '(implies (exists x (not (p x)))
                           (exists x (implies (p x) (q x))))
                         (unary-models n))))
  ;; 4.4: size thresholds, verified over sizes 0..4.
  (dolist (n '(0 1 2 3 4))
    (let ((m (first (models-of-size n '((p . 1))))))
      (check (eq (at-least-three-p m) (>= n 3)))
      (check (eq (at-most-two-p m) (<= n 2))))))
