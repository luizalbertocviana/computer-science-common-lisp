(in-package :cs)

;; 6.2
(defproof proof-and-implies-or ((and p q)) (or p q)
  (1 (and p q) premise)
  (2 p and-elim-left 1)
  (3 (or p q) or-intro-left 2))

;; 6.3: the other De Morgan law; classical, so it ends in double-negation.
(defproof proof-de-morgan-and ((not (and p q))) (or (not p) (not q))
  (1 (not (and p q)) premise)
  (2 (not (or (not p) (not q))) assume)
  (3 (not p) assume)
  (4 (or (not p) (not q)) or-intro-left 3)
  (5 nil not-elim 4 2)
  (6 (not (not p)) not-intro 3 5)
  (7 p double-negation 6)
  (8 (not q) assume)
  (9 (or (not p) (not q)) or-intro-right 8)
  (10 nil not-elim 9 2)
  (11 (not (not q)) not-intro 8 10)
  (12 q double-negation 11)
  (13 (and p q) and-intro 7 12)
  (14 nil not-elim 13 1)
  (15 (not (not (or (not p) (not q)))) not-intro 2 14)
  (16 (or (not p) (not q)) double-negation 15))

;; 6.4: labeled proofs, renumbered by a plain function.
(defun renumber-proof (labeled-lines)
  "LABELED-LINES use arbitrary labels in place of numbers. Return numbered lines."
  (let ((table (loop for line in labeled-lines
                     for i from 1
                     collect (cons (first line) i))))
    (loop for line in labeled-lines
          for i from 1
          collect (destructuring-bind (label formula rule &rest refs) line
                    (declare (ignore label))
                    `(,i ,formula ,rule
                      ,@(mapcar (lambda (ref)
                                  (or (cdr (assoc ref table :test #'equal))
                                      (error "Unknown label ~S" ref)))
                                refs))))))

;; 6.6: a derived rule, as a function that expands into primitive lines.
(defun de-morgan-lines (source first p q)
  "Lines, numbered from FIRST, proving (and (not P) (not Q)) from line SOURCE,
which must hold (not (or P Q))."
  (let ((ids (loop for i from first below (+ first 9) collect i)))
    (destructuring-bind (a b c d e f g h i) ids
      `((,a ,p assume)
        (,b (or ,p ,q) or-intro-left ,a)
        (,c nil not-elim ,b ,source)
        (,d (not ,p) not-intro ,a ,c)
        (,e ,q assume)
        (,f (or ,p ,q) or-intro-right ,e)
        (,g nil not-elim ,f ,source)
        (,h (not ,q) not-intro ,e ,g)
        (,i (and (not ,p) (not ,q)) and-intro ,d ,h)))))

(deftest test-solutions-ch6
  ;; 6.2, 6.3: both proofs verified at compile time already; check the semantics too.
  (check (entails-p (getf proof-and-implies-or :premises) (getf proof-and-implies-or :conclusion)))
  (check (entails-p (getf proof-de-morgan-and :premises) (getf proof-de-morgan-and :conclusion)))
  ;; 6.4: a proof with symbolic labels verifies after renumbering.
  (let ((lines (renumber-proof '((:imp1 (implies p q) premise)
                                 (:imp2 (implies q r) premise)
                                 (:hyp p assume)
                                 (:mid q implies-elim :imp1 :hyp)
                                 (:end r implies-elim :imp2 :mid)
                                 (:goal (implies p r) implies-intro :hyp :end)))))
    (check (equal (first lines) '(1 (implies p q) premise)))
    (check (equal (sixth lines) '(6 (implies p r) implies-intro 3 5)))
    (check (equal (proof-outcome '((implies p q) (implies q r)) '(implies p r) lines)
                  '(:valid))))
  (check (handler-case (progn (renumber-proof '((:a p premise) (:b p and-elim-left :zzz))) nil)
           (error () t)))
  ;; 6.5: x^3 = x (mod 3) by cases on the residue, and the premise "depends only on the residue":
  (check (holds-for-all-residues-p 3 (lambda (r) (= (mod (expt r 3) 3) r))))
  (check (for-all ((x (gen-integer -100000 100000)))
           (= (mod (expt x 3) 3) (mod x 3))))
  ;; 6.6: the derived rule yields a checkable proof for EVERY pair of formulas of depth <= 1
  ;; over {a, b}: 24 x 24 = 576 instances, each verified by the primitive-rule checker.
  (let ((formulas (formulas-of-depth 1 '(a b))))
    (check (= (length formulas) 24))
    (check (every (lambda (p)
                    (every (lambda (q)
                             (let ((lines (cons `(1 (not (or ,p ,q)) premise)
                                                (de-morgan-lines 1 2 p q))))
                               (equal (proof-outcome `((not (or ,p ,q)))
                                                     `(and (not ,p) (not ,q))
                                                     lines)
                                      '(:valid))))
                           formulas))
                  formulas))))
