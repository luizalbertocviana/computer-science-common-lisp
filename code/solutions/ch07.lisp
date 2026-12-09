(in-package :cs)

;; 7.3: all solutions x in 0..m-1 of a x = c (mod m)
(defun solve-linear-congruence (a c m)
  (let* ((a (mod a m)) (g (gcd a m)))
    (when (zerop (mod c g))
      (let* ((m1 (/ m g))
             (x0 (mod (* (/ c g) (mod-inverse (mod (/ a g) m1) m1)) m1)))
        (loop for k below g collect (+ x0 (* k m1)))))))

;; 7.4: Garner's mixed-radix form of the CRT
(defun garner-crt (residues moduli)
  "x = v1 + v2 m1 + v3 m1 m2 + ... with each v_i found by one modular inverse."
  (let ((x 0) (product 1))
    (loop for r in residues
          for m in moduli
          do (let ((inverse (mod-inverse product m)))
               (unless inverse (return-from garner-crt nil))
               (incf x (* (mod (* (- r x) inverse) m) product))
               (setf product (* product m))))
    x))

;; 7.6: Pollard's rho with Floyd cycle detection, and a complete factorizer
(defun pollard-rho (n)
  "A nontrivial factor of the composite N. Tries successive constants c in x -> x^2 + c."
  (if (evenp n)
      2
      (loop for c from 1 to 200
            do (let ((x 2) (y 2) (d 1))
                 (loop while (= d 1)
                       do (setf x (mod (+ (* x x) c) n)
                                y (mod (+ (* y y) c) n)
                                y (mod (+ (* y y) c) n)
                                d (gcd (abs (- x y)) n)))
                 (when (< 1 d n) (return d)))
            finally (error "POLLARD-RHO gave up on ~D" n))))

(defun factor-integer (n)
  "The prime factors of N >= 1 with multiplicity, ascending."
  (cond ((= n 1) '())
        ((miller-rabin-prime-p n) (list n))
        (t (let ((d (pollard-rho n)))
             (sort (append (factor-integer d) (factor-integer (/ n d))) #'<)))))

;; 7.7: a variant (termination measure) checked alongside the invariant
(defmacro while-invariant-variant ((invariant variant &key (label "loop")) test &body body)
  "Like WHILE-INVARIANT, and also: VARIANT must be a non-negative integer that strictly
decreases between successive checks. Only checked when *CHECK-INVARIANTS* is true."
  (with-gensyms (check phase previous current)
    `(let ((,previous nil))
       (flet ((,check (,phase)
                (when *check-invariants*
                  (unless ,invariant
                    (error 'invariant-violation :form ',invariant :label ,label :phase ,phase))
                  (let ((,current ,variant))
                    (unless (and (integerp ,current) (>= ,current 0)
                                 (or (null ,previous) (< ,current ,previous)))
                      (error 'invariant-violation :form ',variant
                             :label (format nil "~A (variant)" ,label) :phase ,phase))
                    (setf ,previous ,current)))))
         (,check :entry)
         (loop while ,test do (progn ,@body (,check :iteration)))))))

(deftest test-solutions-ch7
  ;; 7.1, 7.2
  (check (= (euclid-gcd 1071 462) 21))
  (check (= (euclid-steps 1071 462) 3))
  (check (= (mod-inverse 17 3120) 2753))
  (check (= (mod (* 17 2753) 3120) 1))
  ;; 7.3: against brute force for every a, c in 0..20 and m in 1..20 (8,820 cases)
  (check (loop for m from 1 to 20
               always (loop for a from 0 to 20
                            always (loop for c from 0 to 20
                                         always (equal (solve-linear-congruence a c m)
                                                       (loop for x below m
                                                             when (zerop (mod (- (* a x) c) m))
                                                               collect x))))))
  ;; 7.4: Garner agrees with the textbook CRT on all 105 residues mod 3, 5, 7 and on big primes
  (check (loop for x below 105
               always (= x (garner-crt (mapcar (lambda (m) (mod x m)) '(3 5 7)) '(3 5 7)))))
  (check (null (garner-crt '(1 2) '(4 6))))
  (let* ((p (next-prime 1000000)) (q (next-prime p)) (r (next-prime q)) (moduli (list p q r)))
    (check (for-all ((x (gen-integer 0 (1- (* p q r)))))
             (let ((residues (mapcar (lambda (m) (mod x m)) moduli)))
               (= x (garner-crt residues moduli) (chinese-remainder residues moduli))))))
  ;; 7.5: the smallest Carmichael number above 3000 is 6601, and Miller-Rabin is not fooled
  (let ((c (loop for n from 3001 when (carmichael-number-p n) return n)))
    (check (= c 6601))
    (check (not (miller-rabin-prime-p c))))
  ;; 7.6: factoring. All n up to 2000, then products of two ~30-bit primes.
  (check (loop for n from 1 to 2000
               always (equal (factor-integer n)
                             (loop for (p . e) in (prime-factors n) append (make-list e :initial-element p)))))
  (check (for-all ((x (gen-integer (expt 2 29) (expt 2 30))) (y (gen-integer (expt 2 29) (expt 2 30))))
           (let ((p (next-prime x)) (q (next-prime y)))
             (equal (factor-integer (* p q)) (sort (list p q) #'<)))))
  ;; 7.7: a correct loop satisfies invariant AND variant ...
  (let ((*check-invariants* t))
    (check (let ((a 48) (b 18))
             (while-invariant-variant ((= (gcd a b) 6) b :label "Euclid") (/= b 0)
               (psetf a b b (mod a b)))
             (= a 6))))
  ;; ... a loop whose variant does not decrease is rejected, naming the variant ...
  (let ((*check-invariants* t) (n 0))
    (check (handler-case (progn (while-invariant-variant (t 5 :label "stuck") (< n 3) (incf n)) nil)
             (invariant-violation (condition)
               (and (equal (invariant-violation-form condition) 5)
                    (search "variant" (invariant-violation-label condition)))))))
  ;; ... and for the buggy Euclid of section 7.7 the INVARIANT fires first: the variant b did
  ;; decrease (to 0), so termination alone would not have revealed the wrong answer.
  (let ((*check-invariants* t))
    (check (handler-case
               (let ((a 12) (b 18))
                 (while-invariant-variant ((= (gcd a b) 6) b :label "buggy Euclid") (/= b 0)
                   (setf a b)
                   (setf b (mod a b)))
                 nil)
             (invariant-violation (condition)
               (equal (invariant-violation-form condition) '(= (gcd a b) 6)))))))
