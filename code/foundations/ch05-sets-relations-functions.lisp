(in-package :cs)

;;; ---- sets, as duplicate-free lists compared with EQUAL ----
(defun make-set (list)
  (remove-duplicates list :test #'equal :from-end t))

(defun set-equal-p (a b)
  (and (subsetp a b :test #'equal) (subsetp b a :test #'equal)))

(defun union-of (a b) (make-set (append a b)))

(defun intersection-of (a b)
  (remove-if-not (lambda (x) (member x b :test #'equal)) a))

(defun difference-of (a b)
  (remove-if (lambda (x) (member x b :test #'equal)) a))

(defun complement-in (universe a) (difference-of universe a))

(defun cartesian-product (a b)
  (loop for x in a append (loop for y in b collect (list x y))))

;;; ---- relations, as lists of (a b) ----
(defun related-p (relation a b)
  (and (member (list a b) relation :test #'equal) t))

(defun relation-reflexive-p (relation domain)
  (every (lambda (a) (related-p relation a a)) domain))

(defun relation-symmetric-p (relation)
  (every (lambda (pair) (related-p relation (second pair) (first pair))) relation))

(defun relation-transitive-p (relation)
  (every (lambda (p)
           (every (lambda (q)
                    (or (not (equal (second p) (first q)))
                        (related-p relation (first p) (second q))))
                  relation))
         relation))

(defun relation-antisymmetric-p (relation)
  (every (lambda (p)
           (or (equal (first p) (second p))
               (not (related-p relation (second p) (first p)))))
         relation))

(defun equivalence-relation-p (relation domain)
  (and (relation-reflexive-p relation domain)
       (relation-symmetric-p relation)
       (relation-transitive-p relation)))

(defun partial-order-p (relation domain)
  (and (relation-reflexive-p relation domain)
       (relation-antisymmetric-p relation)
       (relation-transitive-p relation)))

(defun transitive-closure (relation)
  "The smallest transitive relation containing RELATION (iterate to a fixed point)."
  (let ((closure (make-set relation)))
    (loop
      (let* ((new (loop for p in closure
                        append (loop for q in closure
                                     when (equal (second p) (first q))
                                       collect (list (first p) (second q)))))
             (extended (union-of closure new)))
        (when (= (length extended) (length closure))
          (return closure))
        (setf closure extended)))))

(defun equivalence-classes (relation domain)
  "The classes of an equivalence RELATION on DOMAIN, in order of first element."
  (let ((classes '()))
    (dolist (a domain (nreverse classes))
      (pushnew (remove-if-not (lambda (b) (related-p relation a b)) domain)
               classes :test #'set-equal-p))))

;;; ---- functions, as alists (input . output) ----
(defun all-functions (domain codomain)
  "EVERY function from DOMAIN to CODOMAIN (|codomain|^|domain| of them)."
  (if (null domain)
      (list '())
      (let ((rest (all-functions (rest domain) codomain)))
        (loop for b in codomain
              append (mapcar (lambda (f) (acons (first domain) b f)) rest)))))

(defun function-injective-p (f)
  (let ((outputs (mapcar #'cdr f)))
    (= (length outputs) (length (remove-duplicates outputs :test #'equal)))))

(defun function-surjective-p (f codomain)
  (every (lambda (b) (member b f :key #'cdr :test #'equal)) codomain))

(defun function-bijective-p (f codomain)
  (and (function-injective-p f) (function-surjective-p f codomain)))

(defun compose-functions (g f)
  "g after f, for alists: (a . (g (f a)))."
  (mapcar (lambda (pair) (cons (car pair) (cdr (assoc (cdr pair) g :test #'equal)))) f))

(defun invert-function (f)
  "The inverse of a BIJECTIVE F."
  (mapcar (lambda (pair) (cons (cdr pair) (car pair))) f))

(defun function-as-relation (f)
  (mapcar (lambda (pair) (list (car pair) (cdr pair))) f))

(defun relation-functional-p (relation domain)
  "Each element of DOMAIN is related to exactly one element."
  (every (lambda (a) (= 1 (count a relation :key #'first :test #'equal))) domain))
(defun count-if-all (predicate sequence)
  (count-if predicate sequence))

(deftest test-set-algebra-exhaustive
  (let* ((universe '(0 1 2))
         (all (subsets universe)))
    (check (= (length all) 8))
    ;; every triple of subsets of a 3-element universe: 8^3 = 512 cases
    (dolist (a all)
      (dolist (b all)
        (check (set-equal-p (complement-in universe (union-of a b))
                            (intersection-of (complement-in universe a)
                                             (complement-in universe b))))      ; De Morgan
        (check (set-equal-p (complement-in universe (intersection-of a b))
                            (union-of (complement-in universe a)
                                      (complement-in universe b))))
        (check (set-equal-p a (intersection-of a (union-of a b))))               ; absorption
        (dolist (c all)
          (check (set-equal-p (intersection-of a (union-of b c))
                              (union-of (intersection-of a b) (intersection-of a c)))))))
    (check (= (length (cartesian-product '(1 2 3) '(a b))) 6))
    (check (= (length (subsets '(1 2 3 4 5))) 32))
    (check (equal (make-set '(1 2 1 3 2)) '(1 2 3)))))

(deftest test-relation-properties
  (let ((d '(1 2 3)))
    (check (partial-order-p '((1 1) (2 2) (3 3) (1 2) (1 3) (2 3)) d))
    (check (equivalence-relation-p '((1 1) (2 2) (3 3) (1 2) (2 1)) d))
    (check (not (relation-transitive-p '((1 2) (2 3)))))
    (check (relation-transitive-p (transitive-closure '((1 2) (2 3)))))
    (check (set-equal-p (transitive-closure '((1 2) (2 3) (3 4)))
                        '((1 2) (2 3) (3 4) (1 3) (2 4) (1 4))))
    (check (equal (equivalence-classes '((1 1) (2 2) (3 3) (1 2) (2 1)) d) '((1 2) (3))))
    (check (null (transitive-closure '())))))

(deftest test-transitive-closure-is-the-smallest
  ;; For EVERY relation on a 3-element set (512 of them): the closure contains R, is
  ;; transitive, and is contained in every transitive relation that contains R.
  (let* ((domain '(0 1 2))
         (pairs (cartesian-product domain domain))
         (relations (subsets pairs))
         (transitive (remove-if-not #'relation-transitive-p relations)))
    (check (= (length relations) 512))
    (dolist (r relations)
      (let ((closure (transitive-closure r)))
        (check (subsetp r closure :test #'equal))
        (check (relation-transitive-p closure))
        (check (every (lambda (s) (or (not (subsetp r s :test #'equal))
                                      (subsetp closure s :test #'equal)))
                      transitive))))))

(deftest test-function-counts
  (check (= (length (all-functions '(1 2 3) '(a b))) 8))                  ; 2^3
  (check (= (length (all-functions '(1 2) '(a b c))) 9))                  ; 3^2
  (check (= (length (all-functions '() '(a b))) 1))                       ; the empty function
  (check (= (count-if #'function-injective-p (all-functions '(1 2 3) '(a b c d e))) 60))
  (check (= (count-if (lambda (f) (function-bijective-p f '(a b c d)))
                      (all-functions '(1 2 3 4) '(a b c d)))
            24))
  (check (= (count-if (lambda (f) (function-surjective-p f '(a b c)))
                      (all-functions '(1 2 3 4) '(a b c)))
            36)))

(deftest test-pigeonhole-and-composition
  ;; Pigeonhole: no injection from 4 elements into 3.
  (check (zerop (count-if #'function-injective-p (all-functions '(1 2 3 4) '(a b c)))))
  ;; ... but there are injections from 3 into 4:
  (check (plusp (count-if #'function-injective-p (all-functions '(1 2 3) '(a b c d)))))
  ;; The composition of injections is an injection, over all 27 x 27 pairs on a 3-set:
  (let ((fs (all-functions '(0 1 2) '(0 1 2))))
    (dolist (f fs)
      (dolist (g fs)
        (when (and (function-injective-p f) (function-injective-p g))
          (check (function-injective-p (compose-functions g f)))))))
  ;; Inverse of a bijection undoes it:
  (dolist (f (all-functions '(0 1 2) '(0 1 2)))
    (when (function-bijective-p f '(0 1 2))
      (check (every (lambda (pair) (= (car pair) (cdr pair)))
                    (compose-functions (invert-function f) f)))))
  ;; Functions are exactly the total functional relations: 2^3 of the 64 relations 3 -> 2.
  (let* ((domain '(0 1 2))
         (relations (subsets (cartesian-product domain '(a b)))))
    (check (= (count-if (lambda (r) (relation-functional-p r domain)) relations) 8))))
(defun count-relations-satisfying (n predicate)
  "How many of the 2^(n^2) relations on {0..n-1} satisfy PREDICATE (relation domain)?"
  (let* ((domain (loop for i below n collect i))
         (pairs (cartesian-product domain domain)))
    (count-if (lambda (r) (funcall predicate r domain)) (subsets pairs))))

(deftest test-bell-numbers-and-posets
  ;; equivalence relations: Bell numbers 1, 2, 5, 15
  (check (equal (loop for n from 1 to 4
                      collect (count-relations-satisfying n #'equivalence-relation-p))
                '(1 2 5 15)))
  ;; labeled partial orders: 1, 3, 19, 219
  (check (equal (loop for n from 1 to 4
                      collect (count-relations-satisfying n #'partial-order-p))
                '(1 3 19 219)))
  ;; and the correspondence with partitions: classes cover the domain, pairwise disjoint
  (let* ((domain '(0 1 2))
         (relations (remove-if-not (lambda (r) (equivalence-relation-p r domain))
                                   (subsets (cartesian-product domain domain)))))
    (check (= (length relations) 5))
    (dolist (r relations)
      (let ((classes (equivalence-classes r domain)))
        (check (set-equal-p (reduce #'union-of classes) domain))
        (check (= (reduce #'+ (mapcar #'length classes)) (length domain)))))))
(define-sentence logic-reflexive ((r . 2)) (forall x (r x x)))
(define-sentence logic-symmetric ((r . 2)) (forall (x y) (implies (r x y) (r y x))))
(define-sentence logic-transitive ((r . 2))
  (forall (x y z) (implies (and (r x y) (r y z)) (r x z))))
(define-sentence logic-antisymmetric ((r . 2))
  (forall (x y) (implies (and (r x y) (r y x)) (= x y))))

(defun relation->model (relation domain)
  (make-model domain (list (cons 'r relation))))

(deftest test-two-implementations-agree
  (dolist (n '(1 2 3))
    (let* ((domain (loop for i below n collect i))
           (relations (subsets (cartesian-product domain domain))))
      (dolist (r relations)
        (let ((m (relation->model r domain)))
          (check (eq (relation-reflexive-p r domain) (logic-reflexive m)))
          (check (eq (not (not (relation-symmetric-p r))) (logic-symmetric m)))
          (check (eq (not (not (relation-transitive-p r))) (logic-transitive m)))
          (check (eq (not (not (relation-antisymmetric-p r))) (logic-antisymmetric m))))))))
