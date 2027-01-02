# Solutions to Exercises

Solutions favor the *reasoning*. Blocks marked `;;; [tested]` are extracted by `tools/extract.lisp` and run with the rest of the book; everything else is a worked sketch. Try each exercise before reading its solution.

---

## Chapter 1

**1.1** Add `(cons 'sqrt #'sqrt)` to `*operators*`. `evaluate` and `check-expression` pick it up (one table, one source of truth). `derivative` signals "no rule", which is correct. But `simplify` folds constants only for the hard-coded list `'(+ - * expt)`, so `(sqrt 4)` is not folded. That is a design smell: operator knowledge lives in two places. A better table stores properties (function, foldable-p, derivative rule) together.

**1.2** `(simplify '(* x (+ 0 1)))` gives `x`: the inner sum has only numeric arguments and folds to `1`; the product then has constant 1 and one term.

**1.3** d(a/b) = (a′b − ab′)/b². The rule is easy; the danger is in `simplify`. A rule such as `(* 0 anything) → 0` changes the meaning of `(* 0 (/ 1 y))` at `y = 0`, where the original *signals an error* and the simplified form returns 0. A simplifier that removes a possibly-zero denominator has changed the *domain of definition*.

**1.4**

```lisp
;;; [tested] solutions/ch01.lisp
(in-package :cs)

(defun expression-free-variables (expression)
  "The variables of EXPRESSION, in order of first appearance."
  (cond ((numberp expression) '())
        ((symbolp expression) (list expression))
        (t (remove-duplicates
            (loop for e in (rest expression) append (expression-free-variables e))
            :from-end t))))

(deftest test-solution-1-4
  (check (equal (expression-free-variables '(+ (* x y) (expt x 2))) '(x y)))
  (check (null (expression-free-variables '(+ 1 2))))
  (check (equal (expression-free-variables 'z) '(z))))
```

**1.6** `define-derivative` reads the expression at *macroexpansion* time, so the expression must exist as a literal then. A function `derivative-function` can instead call `derivative` and `simplify` at runtime and then `(compile nil `(lambda ,parameters ,expression))`. It works for runtime-built expressions, at the price of compilation latency per call and of having the compiler in your trust boundary (never do it with untrusted input).

---

## Chapter 2

**2.1** `(iff p (not p))` is false in both rows: it is a **contradiction** (unsatisfiable).

**2.2** `(truth-table-over 'p '(p q))` has four rows, `(((p . t) (q . t)) . t)`, `(((p . t) (q . nil)) . t)`, `(((p . nil) (q . t)) . nil)`, `(((p . nil) (q . nil)) . nil)`, because the formula ignores `q`.

**2.3**

```lisp
;;; [tested] solutions/ch02.lisp
(in-package :cs)

(defun nand (a b) (not (and a b)))

(deftest test-solution-2-3
  ;; not p = nand p p ;  and p q = nand (nand p q) (nand p q)
  (check (function-equivalent-p (lambda (p q) (declare (ignore q)) (not p))
                                (lambda (p q) (declare (ignore q)) (nand p p))
                                2))
  (check (function-equivalent-p (lambda (p q) (and p q))
                                (lambda (p q) (nand (nand p q) (nand p q)))
                                2))
  ;; or follows by De Morgan: or p q = nand (not p) (not q)
  (check (function-equivalent-p (lambda (p q) (or p q))
                                (lambda (p q) (nand (nand p p) (nand q q)))
                                2)))
```

Since `{not, and}` is functionally complete and both are definable from `nand`, `{nand}` is complete.

**2.4** With `implies` expanding to `(or (not a) b)`, if the first operand returns `nil` then `(not a)` is true and `or` short-circuits: the second operand is evaluated **zero** times (the total is one evaluation). `evaluate-formula` also short-circuits here, so they agree. This is harmless for pure formulas, but it means *side effects in operands are not an observable part of the meaning*. Never put effects in a formula.

**2.5** `to-cnf`: after `to-nnf`, distribute: `(or A (and B C)) → (and (or A B) (or A C))`. The family `(or (and a₁ b₁) … (and aₙ bₙ))` becomes 2ⁿ clauses of n literals each.

**2.6** For each row of the truth table where the function is true, form the conjunction of literals that picks out that row; the disjunction of those conjunctions is the DNF (an empty disjunction is `nil`). Replace `or` by `not`/`and` with De Morgan to land in `{not, and}`.

**2.7** Tseitin introduces a fresh variable for each subformula (`x ⇔ (a ⇔ b)`), producing a CNF of linear size that is *equisatisfiable* with the original (not equivalent: it has extra variables).

---

## Chapter 3

**3.1** *Base:* n = 0: the empty sum is 0 = 0·1/2. *Step:* if 1+…+k = k(k+1)/2, then adding k+1 gives (k+1)(k/2 + 1) = (k+1)(k+2)/2. ∎

```lisp
;;; [tested] solutions/ch03.lisp
(in-package :cs)

(deftest test-solution-3-1
  (check (for-all ((n (gen-integer 0 1000)))
           (= (loop for i from 1 to n sum i) (/ (* n (1+ n)) 2)))))

(defvar *fib-calls* 0)
(defun fib-counted (n)
  (incf *fib-calls*)
  (if (< n 2) n (+ (fib-counted (- n 1)) (fib-counted (- n 2)))))

(deftest test-solution-3-7
  (check (loop for n from 0 to 15
               always (progn (setf *fib-calls* 0)
                             (fib-counted n)
                             (= *fib-calls* (1- (* 2 (fib-doubling (1+ n)))))))))
```

**3.2** Structural induction on `xs`. *Base:* `(reverse nil)` is `nil`, both lengths are 0. *Step:* `(reverse (cons a rest))` = `(append (reverse rest) (list a))`, whose length is `length(reverse rest) + 1` by Example C; by hypothesis that is `length(rest) + 1 = length(cons a rest)`. ∎

**3.3** `gen-one-of`: `(lambda (rng) (nth (random-below rng (length items)) items))`. `gen-string`: build a list of characters from `gen-one-of` over a small alphabet and `coerce` it to a string. Idempotence of `string-upcase` holds for the ASCII alphabet; try including `#\ß`, which is a good example of why the *generator's alphabet* is part of the property.

**3.4** T(n) = n(n+1)/2 (base T(0)=0; step as in 3.1), which is Θ(n²): the cost of a loop whose inner loop runs *i* times on iteration *i*.

**3.5** Sketch: pair each generator with a *shrinker*, a function from a value to a list of strictly smaller candidates (integers: 0, halves, one step toward zero; lists: remove one element, shrink one element). On failure, repeatedly replace the counterexample with the first smaller candidate that still fails, until none does. The generator protocol becomes `(values value shrinker)` or a pair of closures.

**3.6** With M = [[1,1],[1,0]], Mⁿ = [[F(n+1),F(n)],[F(n),F(n−1)]]. Then M²ᵏ = (Mᵏ)². Reading the top-left entry: F(2k+1) = F(k+1)² + F(k)². The top-right: F(2k) = F(k)(F(k+1) + F(k−1)) = F(k)(2F(k+1) − F(k)), since F(k−1) = F(k+1) − F(k). ∎

**3.7** Let C(n) be the number of calls. C(0) = C(1) = 1 and C(n) = 1 + C(n−1) + C(n−2). Claim: C(n) = 2F(n+1) − 1. *Base:* C(0) = 1 = 2·1 − 1; C(1) = 1 = 2·1 − 1. *Step:* C(n+2) = 1 + (2F(n+2) − 1) + (2F(n+1) − 1) = 2(F(n+2) + F(n+1)) − 1 = 2F(n+3) − 1. ∎ The test above checks it for n ≤ 15.

---

## Chapter 4

**4.1** "Every element has exactly one successor": for each x there is a y with `r x y`, and any z with `r x z` equals y.

```lisp
;;; [tested] solutions/ch04.lisp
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
```

**4.2** See the test: an object that fails `P` makes `P(x) → Q(x)` true, so the existential holds regardless of `Q`. This is the reason "some P is Q" must be written with ∧, not →.

**4.3** Function symbols add *terms* `(f t₁ … tₙ)`. The model needs an interpretation for each function symbol (a Lisp function on the domain). `check-sentence` must then distinguish terms from formulas, check each function symbol against a function signature and its arity, and `sentence-form` must generate calls rather than treating a list as a predicate.

**4.5** `at-least-three-p` is satisfiable, not valid, and has no model of size below 3 (see the test above). A less trivial answer exists in the binary signature (for instance a relation forcing three pairwise-distinguishable elements); finding one by enumeration is the exercise.

**4.6** One-way matching treats variables on only one side. Implement it as `unify` with the *datum's* variables considered constants, or directly as a recursive comparison that extends bindings only for pattern variables. Datalog facts are *ground*, so matching a rule literal against a fact never needs to bind variables on the fact side; matching is cheaper and simpler than unification.

**4.7** Sketch: shrink a term by replacing a compound with one of its subterms, or a constant `b` with `a`, keeping the candidate only if the property still fails. Repeat until no shrink applies.

---

## Chapter 5

**5.1** `'((1 1) (2 2) (1 2))` is reflexive on `(1 2)`, antisymmetric, and transitive, so it is a partial order. It is not symmetric, so it is not an equivalence relation.

**5.2** The closure of the 3-cycle relates every pair, including each element to itself: all nine pairs.

**5.3, 5.4, 5.5, 5.6, 5.7**

```lisp
;;; [tested] solutions/ch05.lisp
(in-package :cs)

(defun reflexive-closure (relation domain)
  (union-of relation (mapcar (lambda (a) (list a a)) domain)))

(defun symmetric-closure (relation)
  (union-of relation (mapcar #'reverse relation)))

(defun equivalence-closure (relation domain)
  (transitive-closure (symmetric-closure (reflexive-closure relation domain))))

(defun warshall-closure (relation n)
  "Warshall's algorithm on an n x n bit matrix; elements are 0..n-1."
  (let ((m (make-array (list n n) :element-type 'bit :initial-element 0)))
    (dolist (p relation) (setf (aref m (first p) (second p)) 1))
    (dotimes (k n)
      (dotimes (i n)
        (dotimes (j n)
          (when (and (= 1 (aref m i k)) (= 1 (aref m k j)))
            (setf (aref m i j) 1)))))
    (loop for i below n
          append (loop for j below n
                       when (= 1 (aref m i j)) collect (list i j)))))

(defun idempotent-function-p (f)
  (every (lambda (pair)
           (equal (cdr (assoc (cdr pair) f :test #'equal)) (cdr pair)))
         f))

(deftest test-solutions-ch5
  ;; 5.2
  (check (= 9 (length (transitive-closure '((1 2) (2 3) (3 1))))))
  ;; 5.3: the equivalence closure is an equivalence relation, contains R, and is
  ;; contained in every equivalence relation containing R. All 512 relations on 3 points.
  (let* ((domain '(0 1 2))
         (all (subsets (cartesian-product domain domain)))
         (equivalences (remove-if-not (lambda (r) (equivalence-relation-p r domain)) all)))
    (dolist (r all)
      (let ((c (equivalence-closure r domain)))
        (check (equivalence-relation-p c domain))
        (check (subsetp r c :test #'equal))
        (check (every (lambda (e) (or (not (subsetp r e :test #'equal))
                                      (subsetp c e :test #'equal)))
                      equivalences)))
      ;; 5.7: Warshall agrees with the fixed-point closure
      (check (set-equal-p (warshall-closure r 3) (transitive-closure r)))))
  ;; 5.4: labeled preorders: 1, 4, 29, 355
  (check (equal (loop for n from 1 to 4
                      collect (count-relations-satisfying
                               n (lambda (r d) (and (relation-reflexive-p r d)
                                                    (relation-transitive-p r)))))
                '(1 4 29 355)))
  ;; 5.5: idempotent maps of a 3-set: 10
  (check (= 10 (count-if #'idempotent-function-p (all-functions '(0 1 2) '(0 1 2)))))
  ;; 5.6: "same image" is an equivalence relation whose classes are the nonempty
  ;; preimages, so there are as many classes as distinct values.
  (dolist (f (all-functions '(0 1 2) '(a b c)))
    (let* ((domain '(0 1 2))
           (same (loop for a in domain
                       append (loop for b in domain
                                    when (eq (cdr (assoc a f)) (cdr (assoc b f)))
                                      collect (list a b)))))
      (check (equivalence-relation-p same domain))
      (check (= (length (equivalence-classes same domain))
                (length (remove-duplicates (mapcar #'cdr f))))))))
```

**5.3 (reasoning)** Reflexive then symmetric then transitive is the right *order*: transitive closure of a symmetric reflexive relation stays symmetric and reflexive (any path can be reversed), whereas the other orders can fail to produce symmetry. Minimality follows because each step adds only forced pairs.

**5.4** The preorder counts 1, 4, 29, 355 are a known sequence (labeled quasi-orders). Equivalences (Bell numbers) and partial orders are the two special cases (symmetric, antisymmetric).

**5.6 (proof)** Reflexive: f(a)=f(a). Symmetric: equality is symmetric. Transitive: f(a)=f(b)=f(c) gives f(a)=f(c). The class of a is f⁻¹(f(a)), so classes correspond to values in the image.

**5.7** See `warshall-closure`: O(n³) with three nested loops, in contrast to the repeated pair-joining of `transitive-closure`. The loop order **k outermost** is essential: put `k` innermost and the algorithm is wrong. On the chain `((0 3) (3 2) (2 1))` the correct order finds all 6 pairs and the wrong order finds only 5 (I checked). On the chain `0→1→2→3` the wrong order happens to work, which is why a single example is not a test.

---

## Chapter 6

**6.1** Contrapositive of "if n² is odd then n is odd": if n is even then n² is even. Write n = 2k; then n² = 4k² = 2(2k²). ∎ The converse, "if n is odd then n² is odd", is also true (§6.5 A), so here the statement and its converse are both theorems. That is a coincidence of this example, not a general fact: the converse of an implication is logically independent of it.

**6.2, 6.3, 6.4, 6.5, 6.6**

```lisp
;;; [tested] solutions/ch06.lisp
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
```

**6.4 (the honest verdict)** `defproof-labeled` would be `(defmacro defproof-labeled (name premises conclusion &body lines) `(defproof ,name ,premises ,conclusion ,@(renumber-proof lines)))`. It saves one function call per proof, and **loses** the ability to build proofs at runtime or pass the renumbering step around. Since `renumber-proof` is already needed as a function, the macro adds nothing. (Compare `defproof` itself, which *does* add something: a compile-time error and a defined name.)

**6.6 (why derived rules)** A derived rule *expands into primitive rules*, so the checker's trusted core is unchanged: if the expansion verifies, the derived step is justified by the primitive rules alone. Adding a new *primitive* rule enlarges the part of the system that must be trusted, and a mistake there makes **every** proof suspect.

**6.7** What I did, and what the tests said (details in the Verification Record):

1. First, five hand-picked weakenings of the checker. Three were detected; **two survived** every test: `not-elim` no longer checking that the second cited line is the negation of the first, and `implies-elim` no longer checking the antecedent. The fuzz test cannot see these: it tests the *claim* of a mutated proof, and a wrong citation can leave the claim semantically true (for instance, citing `(implies q r)` where `(implies p q)` was needed in a proof whose premises entail the conclusion anyway).
2. Then, one targeted rejection test per side condition (`test-every-side-condition-is-tested`).
3. Then a systematic analysis: neutralize each of the checker's 24 calls to `need`, one at a time. **All 24** are now detected.

Lesson: a soundness fuzz over claims complements, and does not replace, a test per side condition.

**6.8** Sketch (not implemented here): backward search from the goal. To prove `A → B`, assume `A` and prove `B`; to prove `A ∧ B`, prove both; for `A ∨ B` try each disjunct (incomplete by itself, which is why classical proofs of `p ∨ ¬p` need the double-negation detour); for an atom `p`, look for a premise, or derive falsity from `¬p` (reductio). Completeness testing then asks whether the search finds a proof for every tautology of depth ≤ 1 over `p, q`; failures guide which rules the search is missing. Do it as an exercise before looking for a library.

---

## Chapter 7

**7.1** 1071 = 2·462 + 147; 462 = 3·147 + 21; 147 = 7·21 + 0. The gcd is 21 and Euclid takes 3 division steps.

**7.2** `(mod-inverse 17 3120)` is 2753, because 17 × 2753 = 46801 = 15 × 3120 + 1. This is the textbook RSA setting: p = 61, q = 53, n = 3233, and φ(n) = (p − 1)(q − 1) = 3120, with public exponent e = 17 and private exponent d = 2753. (Note that 3120 = 2⁴·3·5·13 is the *order* φ(3233), not a number whose own totient we need.)

**7.3, 7.4, 7.5, 7.6, 7.7**

```lisp
;;; [tested] solutions/ch07.lisp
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
```

**7.5 (why Miller–Rabin is not fooled).** For a Carmichael number n, every coprime base passes the Fermat test, so aⁿ⁻¹ ≡ 1. Miller–Rabin looks at the *chain* of squarings leading to aⁿ⁻¹: for a composite n there is a nontrivial square root of 1 somewhere in that chain for most bases, and a prime has none (§7.5), so the chain exposes what the final value hides.

**7.8** Before the fix, `random-below` returned `(mod (funcall rng) n)` and the raw state is below 2³¹ − 1, so `(gen-integer 0 (expt 10 30))` could never exceed 2³¹. The test added to `test-rng-and-for-all-machinery` (a sample of 100 values must include one above 2⁶² and be almost all distinct) fails on the old code; I confirmed this by reverting the fix and watching it fail.

---

## Chapter 8

**8.1** Fix one person's seat as the reference: the other 5 can be arranged in 5! = 120 ways. Equivalently, the 720 seatings fall into classes of 6 rotations each, and 720 / 6 = 120. The test below groups the permutations by rotation and checks both numbers.

**8.2** *Algebra:* C(n−1, k−1) + C(n−1, k) = (n−1)!/((k−1)!(n−k)!) + (n−1)!/(k!(n−1−k)!) = (n−1)!·(k + (n−k)) / (k!(n−k)!) = n!/(k!(n−k)!). *Double counting:* split the k-subsets of an n-set by whether they contain a fixed element (§8.5). The double-counting proof *is* the recurrence behind `pascal-row`: each entry is the sum of the two above it because each subset either contains the new element or not.

**8.3, 8.4, 8.5, 8.6, 8.8**

```lisp
;;; [tested] solutions/ch08.lisp
(in-package :cs)

;; 8.1: seatings at a round table, grouped by rotation
(defun rotations-of (list)
  (loop for i below (length list)
        collect (append (nthcdr i list) (subseq list 0 i))))

(defun canonical-rotation (list)
  "The rotation of LIST that starts with its smallest element (elements distinct)."
  (let ((smallest (reduce #'min list)))
    (find smallest (rotations-of list) :key #'first)))

;; 8.3: multinomial coefficient
(defun multinomial (counts)
  (/ (factorial (reduce #'+ counts))
     (reduce #'* (mapcar #'factorial counts))))

(defun letter-counts (string)
  (mapcar (lambda (c) (count c string)) (remove-duplicates (coerce string 'list))))

;; 8.4: surjections by inclusion-exclusion
(defun surjections-by-inclusion-exclusion (n k)
  (loop for j from 0 to k
        sum (* (expt -1 j) (binomial k j) (expt (- k j) n))))

;; 8.5: Heap's algorithm, one swap per step
(defun map-permutations-heap (function list)
  "Call FUNCTION on every permutation of LIST, each obtained from the previous by ONE
swap. FUNCTION receives a fresh list."
  (let* ((n (length list))
         (a (coerce list 'vector))
         (c (make-array n :initial-element 0))
         (i 0))
    (funcall function (coerce a 'list))
    (loop while (< i n)
          do (if (< (aref c i) i)
                 (progn
                   (if (evenp i)
                       (rotatef (aref a 0) (aref a i))
                       (rotatef (aref a (aref c i)) (aref a i)))
                   (funcall function (coerce a 'list))
                   (incf (aref c i))
                   (setf i 0))
                 (progn (setf (aref c i) 0)
                        (incf i))))
    nil))

;; 8.6: Dyck words and lattice paths
(defun dyck->lattice-path (word)
  (map 'list (lambda (c) (if (char= c #\() :east :north)) word))

(defun path-stays-below-diagonal-p (path)
  (let ((x 0) (y 0))
    (loop for step in path
          do (ecase step (:east (incf x)) (:north (incf y)))
          always (<= y x))))

;; 8.8: subsets in binary reflected Gray code order
(defun map-subsets-gray (function list)
  "Call FUNCTION on every subset of LIST so that consecutive subsets differ in one element."
  (dotimes (i (expt 2 (length list)) nil)
    (let ((gray (logxor i (ash i -1))))
      (funcall function (loop for item in list
                              for bit from 0
                              when (logbitp bit gray) collect item)))))

(defun symmetric-difference-size (a b)
  (+ (length (set-difference a b :test #'equal)) (length (set-difference b a :test #'equal))))

(deftest test-solutions-ch8
  ;; 8.1: 720 seatings, 120 rotation classes of exactly 6 each
  (let* ((perms (collect-generated #'map-permutations '(0 1 2 3 4 5)))
         (classes (remove-duplicates (mapcar #'canonical-rotation perms) :test #'equal)))
    (check (= (length perms) 720))
    (check (= (length classes) 120))
    (check (= 120 (factorial 5)))
    (check (every (lambda (class)
                    (= 6 (count class perms :key #'canonical-rotation :test #'equal)))
                  classes)))
  ;; 8.3: anagrams
  (check (= (multinomial (letter-counts "MISSISSIPPI")) 34650))
  (check (equal (sort (letter-counts "MISSISSIPPI") #'<) '(1 2 4 4)))
  (dolist (word '("AABBC" "AABBCC" "ABCD" "AAAB"))
    (let ((perms (collect-generated #'map-permutations (coerce word 'list))))
      (check (= (length (remove-duplicates perms :test #'equal))
                (multinomial (letter-counts word))))))
  ;; 8.4: the inclusion-exclusion formula, Stirling numbers, and brute force all agree
  (check (loop for n from 0 to 5
               always (loop for k from 0 to 4
                            always (let ((codomain (loop for i below k collect i)))
                                     (= (surjections-by-inclusion-exclusion n k)
                                        (* (factorial k) (stirling2 n k))
                                        (count-if (lambda (f) (function-surjective-p f codomain))
                                                  (all-functions (loop for i below n collect i)
                                                                 codomain)))))))
  ;; 8.5: Heap's algorithm yields every permutation exactly once, one swap apart
  (check (loop for n from 0 to 7
               always (let ((perms (collect-generated #'map-permutations-heap
                                                      (loop for i below n collect i))))
                        (and (= (length perms) (factorial n))
                             (= (length (remove-duplicates perms :test #'equal)) (factorial n))
                             (loop for (a b) on perms
                                   while b
                                   always (= 2 (count nil (mapcar #'eql a b)))))))) 
  (check (loop for n from 0 to 6
               always (let ((items (loop for i below n collect i)))
                        (set-equal-p (collect-generated #'map-permutations-heap items)
                                     (collect-generated #'map-permutations items)))))
  ;; 8.6: Dyck words are exactly the lattice paths from (0,0) to (n,n) staying below the diagonal
  (check (loop for n from 0 to 7
               always (let* ((words (collect-generated #'map-dyck-words n))
                             (all-paths (mapcar (lambda (east-positions)
                                                  (loop for i below (* 2 n)
                                                        collect (if (member i east-positions) :east :north)))
                                                (collect-generated #'map-combinations
                                                                   (loop for i below (* 2 n) collect i)
                                                                   n)))
                             (good (remove-if-not #'path-stays-below-diagonal-p all-paths)))
                        (and (= (length good) (catalan n))
                             (set-equal-p (mapcar #'dyck->lattice-path words) good)))))
  ;; 8.8: Gray code order
  (check (loop for n from 0 to 8
               always (let* ((items (loop for i below n collect i))
                             (subsets (collect-generated #'map-subsets-gray items)))
                        (and (= (length subsets) (expt 2 n))
                             (= (length (remove-duplicates subsets :test #'equal)) (expt 2 n))
                             (loop for (a b) on subsets while b always (= 1 (symmetric-difference-size a b)))
                             (set-equal-p subsets (collect-generated #'map-subsets items)))))))
```

**8.3 (derivation)** To arrange n letters with multiplicities c₁, …, c_m, first treat equal letters as distinct (n! orders), then divide by c₁!⋯c_m!, since permuting equal letters among themselves does not change the word. MISSISSIPPI has 1 M, 4 I, 4 S, 2 P: 11!/(1!·4!·4!·2!) = 34650.

**8.4 (proof)** Count all functions n → k: kⁿ. Let Aⱼ be the functions missing element j. Inclusion–exclusion over the set of *missed* elements: the number missing none is Σ_S (−1)^{|S|} (k−|S|)ⁿ = Σⱼ (−1)ʲ C(k, j)(k−j)ⁿ. The test confirms it equals both k!·S(n, k) and the brute-force count.

**8.6 (the lattice path correspondence)** Read "(" as an east step and ")" as a north step. A word is balanced iff no prefix has more ")" than "(", which is exactly "the path never goes above the diagonal y = x". The test builds *all* C(2n, n) paths with n east steps and checks that the filtered set equals the image of the Dyck words.

**8.7** A non-empty Dyck word has a unique decomposition `( A ) B`: the first "(" is matched by some ")", enclosing the balanced word A and followed by the balanced word B. Choosing |A| = i gives Cᵢ choices for A and Cₙ₋₁₋ᵢ for B, so Cₙ = Σᵢ Cᵢ Cₙ₋₁₋ᵢ. `dyck->tree` *is* this proof as a program: it splits at the matching parenthesis and recurses on A and B, which is why the tree shape mirrors the recurrence.

---

## Chapter 9

**9.1** At least one six in 4 rolls: 1 − (5/6)⁴ = 671/1296 ≈ 0.5177, above one half. At least one double six in 24 rolls of two dice: 1 − (35/36)²⁴ ≈ 0.4914, below one half. The first is confirmed by enumerating all 6⁴ outcomes; the second has 36²⁴ outcomes, far too many to enumerate, so it rests on the formula (independence of the rolls) alone.

**9.2** *Proof of linearity:* E[aX + bY] = Σ P(ω)(aX(ω) + bY(ω)) = a Σ P(ω)X(ω) + b Σ P(ω)Y(ω). Nothing about independence was used. *A dependent pair:* let X be a die roll and Y = X. Then E[X + Y] = 7 = E[X] + E[Y], but E[XY] = E[X²] = 91/6 while E[X]E[Y] = 49/4.

**9.3** *At least one is a boy:* of the four equally likely (older, younger) pairs BB, BG, GB, GG, three qualify and one is BB, so 1/3. *The older is a boy:* two qualify (BB, BG), so 1/2. The conditioning events carry different information.

**9.4, 9.5, 9.6, 9.7**

```lisp
;;; [tested] solutions/ch09.lisp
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
```

**9.5 (proof)** Write X = X₁ + ⋯ + Xₙ with independent Bernoulli(p) indicators Xᵢ. Each has Var Xᵢ = E[Xᵢ²] − p² = p − p² = p(1−p), and variances of independent variables add, so Var X = np(1−p).

**9.7 (what the numbers say)** With data 4, 7, 13, 16 shifted by 10⁶ and 10⁷ the naive formula is still exact; at a shift of 10⁸ it first loses accuracy (22.0 instead of 22.5), and at 10⁹ it returns −128.0. The point at which it becomes useless depends on the spread of the data relative to the *square* of the shift, since the formula subtracts two numbers of size shift².

**9.8** Let k ≥ 1 and let X take the value −k and k each with probability 1/(2k²), and 0 otherwise. Then E[X] = 0 and Var X = 2 · k² · 1/(2k²) = 1. P(|X| ≥ k) = 1/k² = Var X / k², so Chebyshev's bound holds with equality. The chapter's `test-chebyshev-is-tight` checks this exactly for k = 1, 2, 3, 5, 10.

---

## Chapter 10

**10.1** H = ½·log₂ 2 + 5 · (1/10) · log₂ 10 = 0.5 + 0.5 · 3.3219… ≈ 2.1610 bits, a little below the 2.585 bits of a fair die (log₂ 6).

**10.2** Gibbs' inequality gives D(p ‖ u) ≥ 0 for the uniform distribution u over n outcomes. Expanding, D(p ‖ u) = Σ p log₂ (p · n) = log₂ n − H(p). So log₂ n − H(p) ≥ 0, i.e. H(p) ≤ log₂ n, with equality exactly when p = u.

**10.3** Merge the two 1s into a node of weight 2; the lightest three weights are then 2, 2, 2 (two leaves, one node): merge two of them into 4; then 2 and 4 merge into 6; finally 5 and 6 merge into 11. The cost is the sum of the weights of the *internal* nodes: 2 + 4 + 6 + 11 = 23 bits for the 11 symbols of "abracadabra". The chapter's test checks this against the actual code.

**10.4, 10.5, 10.6, 10.7, 10.8**

```lisp
;;; [tested] solutions/ch10.lisp
(in-package :cs)

;; 10.5: coding blocks of k symbols
(defun block-code-rate (symbol-distribution k)
  "Bits per original symbol when Huffman-coding blocks of K symbols. An exact rational."
  (let ((blocks (power-space symbol-distribution k)))
    (/ (expected-code-length blocks (huffman-code blocks)) k)))

;; 10.6: the extended Hamming (8,4) code: single-error correction, double-error detection
(defun secded-encode (data)
  (let ((word (hamming-encode data)))
    (append word (list (reduce #'logxor word)))))

(defun secded-decode (word)
  "(values data status), status one of :OK, :CORRECTED, :DOUBLE-ERROR (DATA is NIL then)."
  (let* ((seven (subseq word 0 7))
         (syndrome (hamming-syndrome seven))
         (overall-odd (= 1 (reduce #'logxor word))))
    (cond ((and (zerop syndrome) (not overall-odd)) (values (hamming-decode seven) :ok))
          ((and (zerop syndrome) overall-odd) (values (hamming-decode seven) :corrected))
          (overall-odd (values (hamming-decode seven) :corrected))
          (t (values nil :double-error)))))

;; 10.8: cross-entropy
(defun cross-entropy (p q)
  (+ 0d0 (- (loop for (value . pv) in p
                  unless (zerop pv)
                    sum (* (float pv 1d0) (log2 (cdr (assoc value q :test #'equal))))))))

(defun binary-erasure-joint (input-probability erasure)
  "Joint space of (sent received); received is the sent bit, or :E with probability ERASURE."
  (let ((q input-probability) (e erasure))
    (weighted-space (list (cons '(0 0) (* (- 1 q) (- 1 e)))
                          (cons '(0 :e) (* (- 1 q) e))
                          (cons '(1 1) (* q (- 1 e)))
                          (cons '(1 :e) (* q e))))))

(deftest test-solutions-ch10
  ;; 10.1
  (check (close-p (entropy (weighted-space '((1 . 1/2) (2 . 1/10) (3 . 1/10) (4 . 1/10)
                                             (5 . 1/10) (6 . 1/10))))
                  (+ 0.5d0 (* 0.5d0 (log2 10)))))
  (check (< 2.16d0 (entropy (weighted-space '((1 . 1/2) (2 . 1/10) (3 . 1/10) (4 . 1/10)
                                              (5 . 1/10) (6 . 1/10))))
            2.17d0))
  ;; 10.4: two optimal prefix codes with DIFFERENT length sets
  (let ((p '(1/3 1/3 1/6 1/6)))
    (flet ((cost (lengths) (reduce #'+ (mapcar #'* p lengths))))
      (check (= (optimal-prefix-cost p) 2))
      (check (= (cost '(2 2 2 2)) 2))
      (check (= (cost '(1 2 3 3)) 2))
      (check (prefix-free-p (prefix-code-from-lengths '(2 2 2 2))))
      (check (prefix-free-p (prefix-code-from-lengths '(1 2 3 3))))))
  ;; 10.5: coding blocks of a biased coin approaches the entropy (0.469 bits per flip)
  (let* ((coin (weighted-space '((h . 1/10) (tl . 9/10))))
         (h (entropy coin)))
    (check (equal (loop for k from 1 to 5 collect (block-code-rate coin k))
                  '(1 129/200 799/1500 9851/20000 240097/500000)))
    (check (loop for k from 1 to 5
                 always (let ((rate (float (block-code-rate coin k) 1d0)))
                          (and (>= rate (- h 1d-12)) (< rate (+ h (/ 1d0 k)))))))
    (check (<= (block-code-rate coin 2) (block-code-rate coin 1)))
    (check (<= (block-code-rate coin 4) (block-code-rate coin 2))))
  ;; 10.6: SECDED, exhaustively: 16 messages x (no error + 8 single + 28 double errors)
  (let ((messages (all-bit-lists 4)))
    (check (every (lambda (message)
                    (let ((word (secded-encode message)))
                      (and (= (length word) 8)
                           (multiple-value-bind (data status) (secded-decode word)
                             (and (equal data message) (eq status :ok)))
                           (loop for a from 1 to 8
                                 always (multiple-value-bind (data status)
                                            (secded-decode (flip-bits word (list a)))
                                          (and (equal data message) (eq status :corrected))))
                           (loop for a from 1 to 8
                                 always (loop for b from (1+ a) to 8
                                              always (eq :double-error
                                                         (nth-value 1 (secded-decode
                                                                       (flip-bits word (list a b))))))))))
                  messages)))
  ;; 10.7: the binary erasure channel has capacity 1 - epsilon, reached at the uniform input
  (check (loop for k from 0 to 10
               always (close-p (mutual-information (binary-erasure-joint 1/2 (/ k 10)))
                               (- 1d0 (/ k 10d0))
                               1d-12)))
  (let* ((e 1/5)
         (information (loop for k from 0 to 100
                            collect (mutual-information (binary-erasure-joint (/ k 100) e)))))
    (check (= (position (reduce #'max information) information) 50))
    (check (every (lambda (i) (<= i (+ 0.8d0 1d-12))) information)))
  ;; 10.8: H(p, q) = H(p) + D(p || q), on random pairs; and D is not symmetric
  (check (for-all ((p (gen-distribution 5)) (q (gen-distribution 5)))
           (or (/= (length p) (length q))
               (close-p (cross-entropy p q) (+ (entropy p) (kl-divergence p q))))))
  (check (close-p (kl-divergence '((a . 9/10) (b . 1/10)) '((a . 1/2) (b . 1/2))) 0.5310044064107188d0))
  (check (close-p (kl-divergence '((a . 1/2) (b . 1/2)) '((a . 9/10) (b . 1/10))) 0.7369655941662062d0)))
```

**10.4 (what it shows)** For probabilities (1/3, 1/3, 1/6, 1/6), the lengths (2, 2, 2, 2) and (1, 2, 3, 3) both cost exactly 2 bits per symbol, which is the optimum. Huffman's algorithm returns one of them, but optimality does not single out one length profile.

**10.5 (the numbers)** For a coin with P(heads) = 1/10 the entropy is 0.469 bits per flip. The Huffman rate per flip is 1.000 for single flips, 0.645 for blocks of 2, 0.533 for 3, 0.493 for 4, and 0.480 for 5: always at least H, and below H + 1/k. The bound H + 1/k guarantees convergence; the exact values come from the code. (That the rate here decreases at every step is a fact about this distribution, not a general theorem; what *is* guaranteed is that block size 2k is no worse than block size k.)

**10.6 (why it works)** Let s be the Hamming syndrome of the first seven bits and let q be the parity of all eight. A single error flips q; a double error does not. So (s ≠ 0, q odd) means one error at position s; (s = 0, q odd) means the overall parity bit itself was hit; (s ≠ 0, q even) can only come from two errors, which are detected but cannot be located. The test checks all 592 cases.

**10.7 (derivation)** With input probability q, H(X) = H₂(q), and the output reveals X exactly when it is not erased, so I(X; Y) = (1 − ε)·H₂(q), maximized at q = ½ with value 1 − ε. The test confirms I = 1 − ε at the uniform input for ε = 0, 0.1, …, 1, and that over 101 input distributions the maximum is at q = ½ with value 0.8 for ε = 1/5.

**10.8 (proof)** H(p, q) = −Σ p log₂ q = −Σ p log₂ p + Σ p log₂ (p/q) = H(p) + D(p ‖ q). For p = (9/10, 1/10) and q = (1/2, 1/2), D(p ‖ q) ≈ 0.531 while D(q ‖ p) ≈ 0.737, so divergence is not symmetric. Minimizing cross-entropy over q is the same as minimizing D(p ‖ q), which is why it is the training loss of classifiers.

---

## Chapter 11

**11.1** `"1/2"` is the ratio 1/2. `"1.0e3"` is the single-float 1000.0 (the exponent marker `e` means "the default float format", single by default). `"#xFF"` is the integer 255. `"|a b|"` is the symbol whose name is exactly `a b` (bars preserve case and spaces). `"'(a . (b))"` is `(quote (a b))`, since `(a . (b))` is the same structure as `(a b)`. The tests below check all five.

**11.2** Any one of the variables of §11.8 will do. For example, with `*print-base*` set to 16, the integer 255 prints as `FF`, and `FF` reads back as a *symbol*; with `*print-radix*` also true it prints `#xFF`, which reads back as 255.

**11.3, 11.4, 11.5, 11.6, 11.7, 11.8**

```lisp
;;; [tested] solutions/ch11.lisp
(in-package :cs)

;; 11.3: decimal floats for PARSE-SEXP (hook: try PARSE-DECIMAL-TOKEN before PARSE-INTEGER
;; in ATOM-FOR). The conversion is exact: a rational, rounded once by FLOAT.
(defun parse-decimal-token (token)
  "The single-float denoted by TOKEN, of the exact shape [+-]digits.digits, or NIL."
  (let* ((start (if (and (plusp (length token)) (find (char token 0) "+-")) 1 0))
         (dot (position #\. token)))
    (when (and dot
               (> dot start)
               (< (1+ dot) (length token))
               (every #'digit-char-p (subseq token start dot))
               (every #'digit-char-p (subseq token (1+ dot))))
      (let* ((integer-part (parse-integer token :start start :end dot))
             (fraction (parse-integer token :start (1+ dot)))
             (digits (- (length token) dot 1))
             (value (float (+ integer-part (/ fraction (expt 10 digits))) 1f0)))
        (if (char= (char token 0) #\-) (- value) value)))))

(defun gen-decimal-token ()
  (lambda (rng)
    (let ((int-width (1+ (random-below rng 5)))
          (frac-width (1+ (random-below rng 6))))
      (format nil "~A~V,'0D.~V,'0D"
              (nth (random-below rng 3) '("" "+" "-"))
              int-width (random-below rng (expt 10 int-width))
              frac-width (random-below rng (expt 10 frac-width))))))

;; 11.4: the alist literal, usable inside code. Only the OUTERMOST literal is quoted: a literal
;; nested inside another is read while *INSIDE-ALIST-LITERAL* is true and stays plain data.
;; (A first version quoted every level, so {:a {:b 1}} contained a (quote ...) form.)
(defvar *inside-alist-literal* nil)

(defun read-quoted-alist-literal (stream char)
  (if *inside-alist-literal*
      (read-alist-literal stream char)
      (let ((*inside-alist-literal* t))
        (list 'quote (read-alist-literal stream char)))))

(defun read-with-quoted-alist-literals (string)
  (let ((readtable (copy-readtable nil)))
    (set-macro-character #\{ #'read-quoted-alist-literal nil readtable)
    (set-macro-character #\} (get-macro-character #\) nil) nil readtable)
    (let ((*readtable* readtable))
      (read-from-string string))))

;; 11.5: size and depth
(defun sexp-size (x)
  "Nodes in X: every cons, every vector, every atom (including the NIL ending a list)."
  (cond ((consp x) (+ 1 (sexp-size (car x)) (sexp-size (cdr x))))
        ((and (vectorp x) (not (stringp x))) (+ 1 (reduce #'+ (map 'list #'sexp-size x))))
        (t 1)))

(defun sexp-depth (x)
  (cond ((consp x) (1+ (max (sexp-depth (car x)) (sexp-depth (cdr x)))))
        ((and (vectorp x) (not (stringp x)))
         (1+ (reduce #'max (map 'list #'sexp-depth x) :initial-value 0)))
        (t 0)))

;; 11.6: cycle detection by depth-first search; nodes already FINISHED are skipped, so shared
;; (non-circular) structure is visited once and the search is linear in the number of distinct nodes
(defun acyclic-p (object)
  (let ((on-path (make-hash-table :test 'eq))
        (finished (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (when (or (consp x) (and (vectorp x) (not (stringp x))))
                 (cond ((gethash x finished) nil)
                       ((gethash x on-path) (return-from acyclic-p nil))
                       (t (setf (gethash x on-path) t)
                          (if (consp x)
                              (progn (walk (car x)) (walk (cdr x)))
                              (map nil #'walk x))
                          (remhash x on-path)
                          (setf (gethash x finished) t))))))
      (walk object)
      t)))

;; 11.7: a printer for the parser's subset
(defun print-sexp (object)
  (with-output-to-string (out)
    (labels ((emit (x)
               (cond ((consp x) (write-char #\( out) (emit-list x) (write-char #\) out))
                     ((null x) (write-string "NIL" out))
                     ((integerp x) (format out "~D" x))
                     ((symbolp x) (write-string (symbol-name x) out))
                     ((stringp x)
                      (write-char #\" out)
                      (loop for c across x
                            do (when (find c "\"\\") (write-char #\\ out))
                               (write-char c out))
                      (write-char #\" out))
                     (t (error "Cannot print ~S" x))))
             (emit-list (x)
               (emit (car x))
               (let ((tail (cdr x)))
                 (cond ((null tail))
                       ((consp tail) (write-char #\Space out) (emit-list tail))
                       (t (write-string " . " out) (emit tail))))))
      (emit object))))

(deftest test-solutions-ch11
  ;; 11.1
  (check (eql (read-from-string "1/2") 1/2))
  (check (eql (read-from-string "1.0e3") 1000.0))
  (check (eql (read-from-string "#xFF") 255))
  (check (string= (symbol-name (read-from-string "|a b|")) "a b"))
  (check (equal (read-from-string "'(a . (b))") '(quote (a b))))
  ;; 11.2
  (check (eq (let ((*print-base* 16)) (read-from-string (prin1-to-string 255))) (read-from-string "FF")))
  (check (eql (let ((*print-base* 16) (*print-radix* t)) (read-from-string (prin1-to-string 255))) 255))
  ;; 11.3: against the real reader on 300 random decimal tokens, and on tokens that must not match
  (let ((*property-trials* 300))
    (check (for-all ((token (gen-decimal-token)))
             (eql (parse-decimal-token token)
                  (with-standard-io-syntax (read-from-string token))))))
  (check (eql (parse-decimal-token "1.5") 1.5))
  (check (eql (parse-decimal-token "-0.0") -0.0))
  (check (eql (parse-decimal-token "+2.25") 2.25))
  (check (every #'null (mapcar #'parse-decimal-token
                               '("" "5" "1." ".5" "1.2.3" "a.b" "-" "+." "1.5x" "--1.5" "1,5"))))
  ;; 11.4: usable inside code; the form it produces evaluates to the alist
  (check (equal (read-with-quoted-alist-literals "(identity {:a 1})")
                '(identity (quote ((:a . 1))))))
  (check (equal (read-with-quoted-alist-literals "(identity {:a 1 :b {:c 2}})")
                '(identity (quote ((:a . 1) (:b . ((:c . 2))))))))        ; ONE quote, at the top
  (check (equal (eval (read-with-quoted-alist-literals "(identity {:a 1 :b {:c 2}})"))
                '((:a . 1) (:b . ((:c . 2))))))
  (check (null *inside-alist-literal*))                                    ; the binding is undone
  ;; 11.5: depth < size for every random S-expression, and exact values on small cases
  (check (= (sexp-size '(a b c)) 7))                      ; 3 conses, 3 atoms, the final NIL
  (check (= (sexp-depth '(a b c)) 3))
  (check (and (= (sexp-size 'a) 1) (= (sexp-depth 'a) 0)))
  (check (= (sexp-size #(1 2)) 3))
  (let ((*property-trials* 300))
    ;; With vectors only depth <= size holds: the property test found #(#()), where they are equal
    (check (for-all ((x (gen-sexp 3)))
             (and (>= (sexp-size x) 1) (<= (sexp-depth x) (sexp-size x)))))
    ;; Built from conses and atoms alone, the inequality is strict
    (check (for-all ((x (gen-simple-sexp 3)))
             (< (sexp-depth x) (sexp-size x)))))
  (check (= (sexp-depth #(#())) (sexp-size #(#())) 2))
  ;; 11.6
  (check (let ((*property-trials* 300)) (for-all ((x (gen-sexp 3))) (acyclic-p x))))
  (check (not (acyclic-p (let ((l (list 'a))) (setf (cdr l) l) l))))            ; cdr cycle
  (check (not (acyclic-p (let ((l (list 'a))) (setf (car l) l) l))))            ; car cycle
  (check (not (acyclic-p (let ((v (vector 1 nil))) (setf (aref v 1) v) v))))    ; through a vector
  (check (not (acyclic-p (with-standard-io-syntax (read-from-string "#1=(a b . #1#)")))))
  (check (acyclic-p (let ((x (list 1 2))) (list x x x))))                      ; sharing is not a cycle
  (check (acyclic-p (let ((x (list 'leaf)))                                    ; 2^60 paths, linear work
                      (dotimes (i 60 x) (setf x (list x x))))))
  ;; 11.7: our printer agrees with PRIN1 on the subset, and PARSE-SEXP inverts it
  (let ((*property-trials* 300))
    (check (for-all ((x (gen-simple-sexp 3)))
             (string= (print-sexp x)
                      (with-standard-io-syntax (let ((*package* (find-package :cs))) (prin1-to-string x))))))
    (check (for-all ((x (gen-simple-sexp 3)))
             (sexp-equal x (second (parse-outcome (print-sexp x)))))))
  ;; 11.8: PLAIN read-from-string interns keywords and package-qualified names PERMANENTLY
  (let ((scratch (make-package "CH11-SCRATCH" :use '(:common-lisp))))
    (unwind-protect
         (progn
           (check (null (find-symbol "ZZ-SOL8-KEYWORD" :keyword)))
           (check (null (find-symbol "ZZ-SOL8-QUALIFIED" :cs)))
           (let ((*package* scratch))
             (read-from-string ":zz-sol8-keyword")
             (read-from-string "cs::zz-sol8-qualified"))
           (check (find-symbol "ZZ-SOL8-KEYWORD" :keyword))
           (check (find-symbol "ZZ-SOL8-QUALIFIED" :cs)))
      (delete-package scratch)
      (let ((k (find-symbol "ZZ-SOL8-KEYWORD" :keyword))) (when k (unintern k :keyword)))
      (let ((q (find-symbol "ZZ-SOL8-QUALIFIED" :cs))) (when q (unintern q :cs)))))
  ;; ... and the restricted reader refuses both, leaving nothing behind
  (check (handler-case (progn (read-untrusted-data ":zz-sol8-keyword") nil) (error () t)))
  (check (handler-case (progn (read-untrusted-data "(cs::zz-sol8-qualified)") nil) (error () t)))
  (check (null (find-symbol "ZZ-SOL8-KEYWORD" :keyword)))
  (check (null (find-symbol "ZZ-SOL8-QUALIFIED" :cs))))
```

**11.3 (how to hook it in)** In `atom-for` of `parse-sexp`, call `(or (parse-decimal-token token) (handler-case (parse-integer token) ...))`. The conversion builds the exact rational and rounds *once*, which is why it agrees with the standard reader on every random token. A float with an exponent (`1.5e3`) needs the exponent applied to the rational before the single rounding, not after.

**11.5 (what the numbers say)** In `(a b c)` the *cdr* chain counts toward depth, so a list of n atoms has depth n; a "flat" list is deep in this measure. *Claim:* depth(x) ≤ size(x) for every S-expression, and depth(x) < size(x) when x is built from conses and atoms alone. *Proof by structural induction.* An atom has depth 0 and size 1. A cons has depth 1 + max(dₐ, d_d) and size 1 + sₐ + s_d. For the strict claim (no vectors) the hypothesis gives dₐ < sₐ and d_d < s_d, so depth ≤ max(sₐ, s_d) ≤ sₐ + s_d − 1 < size, using that both sizes are at least 1. A vector has depth 1 + the maximum child depth and size 1 + the sum of the child sizes; with only d ≤ s for the children, depth ≤ 1 + max sᵢ ≤ 1 + Σ sᵢ = size, and equality is possible, as in `#(#())`. My first statement of this exercise's property used a strict inequality for *all* S-expressions; the random test found `#(#())` in a few dozen trials, which is why the statement above has two parts.

**11.6 (correctness)** The search keeps two sets. A node is *on the path* from the root to the node being examined, or *finished* (everything reachable from it has been examined with no cycle found). Meeting a node that is on the path means a path leads back to itself: a cycle. Meeting a finished node needs no further work. Each distinct node is entered once, so the work is linear in the number of distinct nodes, and the 2⁶⁰-path structure above (60 distinct conses) is checked instantly. A version without the `finished` set would take exponential time on shared structure, and `sexp-size` would not terminate on a circular one.

**11.8 (why colons)** A scratch package contains the interning of *plain* symbols, but `:name` always goes to `KEYWORD`, and `package::name` always goes to `package`. Only a **terminating macro character** on the colon stops both, because a terminating macro character ends a token even in the middle of one: `a:b` and `a::b` stop at the colon and signal an error. The price, stated in §11.9, is that keywords are not accepted in untrusted input.

## Chapter 12

**12.1** `(quote x)` and `'x` (the reader turns the second into the first): special operator. `#'car` reads as `(function car)`: special operator. `(lambda (x) x)`: a **macro** (`lambda` is a macro in ANSI Common Lisp that expands into `(function (lambda ...))`). `((lambda (x) x) 1)`: a lambda call. `"s"`: self-evaluating. `(setf x 1)`: a macro. `(declare (ignore x))`: neither a function, macro, nor special operator, so `form-kind` calls it `:function-call`, which is wrong: `declare` is not evaluable at all, and `eval` of it is an error (checked). The classifier answers the questions of §12.3 and does not know about declarations; a more careful version would return `:invalid` for `declare`.

**12.2** After the first three forms, `+` is the form `3`, `++` is `2`, `+++` is `1`, so `(list + ++ +++)` gives `(3 2 1)`; that list becomes `*`, with `**` equal to the earlier value `3` and `***` equal to `2`, so the last form gives `((3 2 1) 3 2)`.

**12.3** `let*` is a *special operator*, so its rewriting gives semantics to a primitive; `and`, `or`, `cond` are *macros*, so their rewritings are exactly what the language does. The rewriting of `or` must not capture a variable the user wrote, so it binds the value to an **uninterned symbol**: the capture problem of Chapter 17, solved with the tool of §12.10.

**12.4, 12.5, 12.6, 12.7, 12.8**

```lisp
;;; [tested] solutions/ch12.lisp
(in-package :cs)

;; 12.1
(deftest test-solution-12-1
  (check (equal (mapcar (lambda (text) (form-kind (read-from-string text)))
                        '("(quote x)" "'x" "#'car" "(lambda (x) x)" "((lambda (x) x) 1)"
                          "\"s\"" "(setf x 1)" "(declare (ignore x))"))
                '(:special-form :special-form :special-form :macro-form :lambda-call
                  :self-evaluating :macro-form :function-call)))
  (check (special-operator-p 'function))
  (check (macro-function 'lambda))
  (check (eq (first (safe-eval-outcome (lambda () (eval '(declare (ignore x)))))) :error)))

;; 12.2
(deftest test-solution-12-2
  (check (equal (repl-session '("1" "2" "3" "(list + ++ +++)" "(list * ** ***)"))
                '("1" "2" "3" "(3 2 1)" "((3 2 1) 3 2)"))))

;; 12.3: rewrite LET*, AND, OR, COND into forms SPEC-EVAL understands
(defun rewrite-for-spec-eval (form)
  (cond
    ((atom form) form)
    ((eq (car form) 'quote) form)
    (t
     (case (car form)
       (let* (destructuring-bind (bindings &rest body) (cdr form)
               (if (null bindings)
                   `(let () ,@(mapcar #'rewrite-for-spec-eval body))
                   `(let ((,(first (first bindings))
                           ,(rewrite-for-spec-eval (second (first bindings)))))
                      ,(rewrite-for-spec-eval `(let* ,(rest bindings) ,@body))))))
       (let (destructuring-bind (bindings &rest body) (cdr form)
              `(let ,(mapcar (lambda (b) (list (first b) (rewrite-for-spec-eval (second b))))
                             bindings)
                 ,@(mapcar #'rewrite-for-spec-eval body))))
       (and (cond ((null (cdr form)) t)
                  ((null (cddr form)) (rewrite-for-spec-eval (second form)))
                  (t `(if ,(rewrite-for-spec-eval (second form))
                          ,(rewrite-for-spec-eval `(and ,@(cddr form)))
                          nil))))
       (or (cond ((null (cdr form)) nil)
                 ((null (cddr form)) (rewrite-for-spec-eval (second form)))
                 (t (let ((value (gensym "VALUE")))          ; uninterned: cannot be captured
                      `((lambda (,value)
                          (if ,value ,value ,(rewrite-for-spec-eval `(or ,@(cddr form)))))
                        ,(rewrite-for-spec-eval (second form)))))))
       (cond (cond ((null (cdr form)) nil)
                   ((null (cdr (second form)))
                    (rewrite-for-spec-eval `(or ,(first (second form)) (cond ,@(cddr form)))))
                   (t `(if ,(rewrite-for-spec-eval (first (second form)))
                           (progn ,@(mapcar #'rewrite-for-spec-eval (cdr (second form))))
                           ,(rewrite-for-spec-eval `(cond ,@(cddr form)))))))
       (t (if (and (consp (car form)) (eq (caar form) 'lambda))
              (cons `(lambda ,(second (car form))
                       ,@(mapcar #'rewrite-for-spec-eval (cddr (car form))))
                    (mapcar #'rewrite-for-spec-eval (cdr form)))
              (cons (car form) (mapcar #'rewrite-for-spec-eval (cdr form)))))))))

(defun spec-eval-extended (form &optional env)
  (spec-eval (rewrite-for-spec-eval form) env))

(deftest test-solution-12-3
  (check (special-operator-p 'let*))
  (check (every #'macro-function '(and or cond)))
  (dolist (form '((let* ((x 1) (y (+ x 1))) (* x y))
                  (let* () 5)
                  (and) (and 1) (and 1 2 3) (and 1 nil 3)
                  (or) (or nil) (or nil 2 3) (or nil nil)
                  (cond) (cond ((< 1 2) 10)) (cond ((< 2 1) 10) (t 20)) (cond (7))
                  (cond ((< 2 1) 1)) (cond (nil 1) (3))
                  (let ((x 1)) (or nil (let ((x 2)) x) x))))
    (check (equal (safe-eval-outcome (lambda () (spec-eval-extended form)))
                  (safe-eval-outcome (lambda () (eval form))))))
  ;; the rewritten OR does not capture a user variable named VALUE
  (check (eql (spec-eval-extended '(let ((value 5)) (or nil value))) 5))
  ;; and against the real evaluator on random closed forms (the generator's closed forms,
  ;; combined by the new operators)
  (let ((*property-trials* 200))
    (check (for-all ((a (gen-closed-form 3)) (b (gen-closed-form 3)))
             (every (lambda (wrapper)
                      (let ((form (funcall wrapper a b)))
                        (equal (safe-eval-outcome (lambda () (spec-eval-extended form)))
                               (safe-eval-outcome (lambda () (eval form))))))
                    (list (lambda (a b) `(and ,a ,b))
                          (lambda (a b) `(or (if (< ,a ,b) nil ,a) ,b))
                          (lambda (a b) `(cond ((< ,a ,b) ,a) (t ,b)))
                          (lambda (a b) `(let* ((x ,a) (y ,b)) (+ x y)))))))))

;; 12.4
(defun symbol-home-report (name)
  "Every package in which NAME is accessible: a list of (package-name status symbol)."
  (loop for package in (list-all-packages)
        for (symbol status) = (multiple-value-list (find-symbol name package))
        when status collect (list (package-name package) status symbol)))

(deftest test-solution-12-4
  (with-scratch-package (a)
    (with-scratch-package (b :use (list a))
      (with-scratch-package (c)
        (let ((own-a (intern "REPORTED" a)) (own-c (intern "REPORTED" c)))
          (export own-a a)
          (let* ((names (mapcar #'package-name (list a b c)))
                 (report (remove-if-not (lambda (entry) (member (first entry) names :test #'string=))
                                        (symbol-home-report "REPORTED")))
                 (entry (lambda (package) (assoc (package-name package) report :test #'string=))))
            (check (= (length report) 3))
            (check (eq (second (funcall entry a)) :external))
            (check (eq (second (funcall entry b)) :inherited))
            (check (eq (second (funcall entry c)) :internal))
            (check (eq (third (funcall entry a)) own-a))
            (check (eq (third (funcall entry b)) own-a))      ; inherited: the SAME object
            (check (eq (third (funcall entry c)) own-c))
            (check (not (eq own-a own-c)))))))))

;; 12.5
(defmacro with-current-scratch-package ((variable &key use) &body body)
  "Like WITH-SCRATCH-PACKAGE, and also binds *PACKAGE* to the new package for BODY."
  `(with-scratch-package (,variable :use ,use)
     (let ((*package* ,variable))
       ,@body)))

(deftest test-solution-12-5
  (let ((before *package*) (home nil) (inside nil))
    (with-current-scratch-package (p :use (list (find-package :common-lisp)))
      (setf inside (eq *package* p))
      (let ((symbol (read-from-string "brand-new-name")))
        (setf home (eq (symbol-package symbol) p)))
      (check (eq (read-from-string "list") 'list)))        ; inherited from COMMON-LISP
    (check inside)
    (check home)
    (check (eq *package* before))
    ;; restored even on a non-local exit
    (catch 'out
      (with-current-scratch-package (p) (throw 'out nil)))
    (check (eq *package* before))))

;; 12.6
(defmacro eval-with ((&rest variables) form)
  "Evaluate FORM (an expression that yields CODE) with EVAL, with each of VARIABLES bound,
in the code, to the CURRENT VALUE of the variable of the same name."
  `(eval (list 'let (list ,@(mapcar (lambda (v) `(list ',v (list 'quote ,v))) variables))
               ,form)))

(deftest test-solution-12-6
  (check (eql (let ((x 1) (y 2)) (eval-with (x y) '(+ x y))) 3))
  ;; a copy of the BINDING: assignment inside the evaluated code does not reach the caller
  (check (eql (let ((x 1)) (eval-with (x) '(setq x 99)) x) 1))
  (check (eql (let ((x 1)) (eval-with (x) '(setq x 99))) 99))
  ;; ... but the OBJECT is shared (the very same cons comes back)
  (check (let ((l (list 1 2))) (eq (eval-with (l) '(identity l)) l)))
  ;; single evaluation of the variables' values is by construction; no variables is fine
  (check (eql (eval-with () '(* 6 7)) 42)))

;; 12.7
(deftest test-solution-12-7
  (with-scratch-package (a)
    (with-scratch-package (b :use (list a))
      (with-scratch-package (c :use (list b))
        (let ((x (intern "X" a)))
          (export x a)
          (check (eq (symbol-status "X" b) :inherited))
          (check (null (find-symbol "X" c)))                ; NOT transitive
          (export x b)                                      ; B re-exports what it inherited
          (check (eq (symbol-status "X" b) :external))      ; export imported it into B
          (check (eq (find-symbol "X" c) x))
          (check (eq (symbol-status "X" c) :inherited))))))
  ;; two packages may use each other
  (with-scratch-package (a)
    (with-scratch-package (b)
      (unwind-protect
           (progn
             (use-package a b)
             (use-package b a)
             (check (member b (package-use-list a)))
             (check (member a (package-use-list b)))
             (let ((y (intern "Y" a)))
               (export y a)
               (check (eq (find-symbol "Y" b) y))))
        (unuse-package a b)
        (unuse-package b a)))))

;; 12.8
(defun repl-session-with-minus (inputs &key (package (find-package :cs)))
  (let ((- nil) (* nil) (** nil) (*** nil) (+ nil) (++ nil) (+++ nil)
        (/ nil) (// nil) (/// nil) (*package* package))
    (loop for text in inputs
          collect (handler-case
                      (let* ((form (read-from-string text))
                             (values (progn (setf - form)          ; BEFORE evaluation
                                            (multiple-value-list (eval form)))))
                        (setf +++ ++  ++ +  + form
                              /// //  // /  / values
                              *** **  ** *  * (first values))
                        (format nil "~{~S~^ ~}" values))
                    (error (condition) (list :error (type-of condition)))))))

(deftest test-solution-12-8
  (let ((script '("(list -)" "(+ 1 2)" "(list - +)" "-" "(progn (list -))")))
    (check (equal (repl-session-with-minus script)
                  '("((LIST -))" "3" "((LIST - +) (+ 1 2))" "-" "((PROGN (LIST -)))")))
    (check (equal (repl-session-with-minus script)
                  (parse-real-repl-output (run-in-real-repl script))))))
```

**12.3 (what the test shows)** The test compares the rewriter with `eval` on seventeen fixed forms (including every empty and one-argument edge of `and`, `or`, `cond`, and the `(cond (test))` clause that returns the test's value), on the capture case, and on 200 random pairs of closed forms combined by four wrappers.

**12.5 (why the cleanup order is right)** The `let` that binds `*package*` is *inside* the scratch macro's `unwind-protect`, so the dynamic binding is undone before the package is deleted. Reversing the nesting would delete the package while it is still the current one.

**12.6 (copies of what)** The evaluated code gets its own binding, so `setq` on it never reaches the caller's variable. It does get the same *object*, so destructive operations on a list or vector would be visible to the caller (the test checks `eq` instead of mutating, because mutating a quoted constant is undefined and SBCL warns about it): the same distinction as passing arguments to a function (Chapter 14).

**12.7 (why it is not transitive)** `use-package` inherits only what the used package *exports*, and a package does not export what it merely inherits. Re-exporting (`export` of an inherited symbol) first *imports* it into the re-exporting package, so afterwards it is present and external there (tested: status changes from `:inherited` to `:external`). Cyclic use is allowed. `delete-package` refuses to delete a package that others still use (SBCL signals a package error), so the cycle is broken first.

**12.8 (a detail)** `-` is set **before** the evaluation, `+` and the others **after**: that asymmetry is why the form `-` evaluates to the symbol `-` itself, while a form that mentions `+` sees the previous one.

## Chapter 13

**13.1** `(1 2 . 3)`, `(NIL)`, `(A B C)`, `(A (B))`, `NIL`, `((1 . 2) . 3)`, and `(1 2)` for the last one. The printer writes the shortest notation: a cdr that is a list is not dotted. (The test prints under standard syntax *in package CS*: printing in `CL-USER` would show `CS::A`, the package trap of Chapters 11 and 12, which my first version of this test fell into.)

**13.2** Only `(cons 0 (cdr a))` and `(append (list 9) a)` share cells with `a`: the first shares everything after the first cell, the second shares **all** of `a`, because `a` is the *last* argument of `append`. `(append a nil)` copies `a` (its last argument is `nil`), while `(append nil a)` returns `a` itself, the same object, since an empty first list contributes nothing. `(copy-list a)` shares no cell.

**13.3 to 13.8**

```lisp
;;; [tested] solutions/ch13.lisp
(in-package :cs)

;; 13.1
(deftest test-solution-13-1
  (flet ((printed (form)
           (with-standard-io-syntax
             (let ((*package* (find-package :cs)))      ; the package trap of Chapters 11 and 12
               (prin1-to-string (eval form))))))
    (check (equal (mapcar #'printed '((cons 1 (cons 2 3)) (cons nil nil) (quote (a . (b . (c . nil))))
                                      (list 'a (list 'b)) (cdr '(a)) (cons (cons 1 2) 3)
                                      (cons 1 (cons 2 nil))))
                  '("(1 2 . 3)" "(NIL)" "(A B C)" "(A (B))" "NIL" "((1 . 2) . 3)" "(1 2)")))))

;; 13.2
(deftest test-solution-13-2
  (let* ((a (list 1 2 3)) (b (cons 0 (cdr a))) (c (append a nil)) (d (append nil a))
         (e (copy-list a)) (f (append (list 9) a)))
    (check (eq (cdr b) (cdr a)))
    (check (not (eq c a)))                  ; the LAST argument is shared, but A is not the last
    (check (eq d a))                        ; (append nil a) returns its last argument itself
    (check (not (eq (cdr e) (cdr a))))
    (check (eq (cdr f) a))))

;; 13.3: persistent insertion
(defun list-insert-nth (list n value)
  "A new list with VALUE inserted before position N. The tail from N on is shared."
  (cond ((zerop n) (cons value list))
        ((atom list) (error "Index out of range"))
        (t (cons (car list) (list-insert-nth (cdr list) (1- n) value)))))

(deftest test-solution-13-3
  (let* ((old (list 1 2 3)) (new (list-insert-nth old 1 :x)))
    (check (equal new '(1 :x 2 3)))
    (check (equal old '(1 2 3)))
    (check (eq (cddr new) (cdr old)))          ; the tail starting at the insertion is shared
    (check (equal (list-insert-nth old 3 :end) '(1 2 3 :end)))
    (check (eq (cdr (list-insert-nth old 0 :front)) old))     ; insertion at 0 shares everything
    (check (handler-case (progn (list-insert-nth old 9 :x) nil) (error () t))))
  (check (for-all ((l (lambda (rng) (random-int-list rng))) (n (gen-integer 0 9)) (v (gen-integer 10 19)))
           (or (> n (length l))
               (let ((new (list-insert-nth l n v)))
                 (and (equal new (append (subseq l 0 n) (list v) (subseq l n)))
                      (eq (nthcdr (1+ n) new) (nthcdr n l))))))))

;; 13.4: an in-place reversal by pointer reversal
(defun my-nreverse (list)
  "Reverse LIST in place by turning each cdr around. Returns the new head."
  (let ((previous nil) (current list))
    (loop while (consp current)
          do (let ((next (cdr current)))
               (setf (cdr current) previous
                     previous current
                     current next)))
    previous))

(deftest test-solution-13-4
  (check (null (my-nreverse nil)))
  (check (equal (my-nreverse (list 1)) '(1)))
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (let* ((original (copy-list l)) (cells (list-conses original))
                  (result (my-nreverse original)))
             (and (equal result (reverse l))
                  (equal (list-conses result) (reverse cells))        ; the very same cells
                  (or (null cells) (null (cdr (first cells)))))))))  ; old head is now last

;; 13.5: how much structure is really there?
(defun count-distinct-conses (tree)
  "The number of different cons cells reachable from TREE (by car and cdr); shared cells count
once. Terminates on circular structure too."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (when (and (consp x) (not (gethash x seen)))
                 (setf (gethash x seen) t)
                 (walk (car x))
                 (walk (cdr x)))))
      (walk tree))
    (hash-table-count seen)))

(defun count-cons-visits (tree)
  "The number of cons cells met when the tree is walked as if there were no sharing."
  (if (consp tree)
      (+ 1 (count-cons-visits (car tree)) (count-cons-visits (cdr tree)))
      0))

(deftest test-solution-13-5
  (let* ((shared (list 1 2)) (tree (list shared shared shared)))
    (check (= (count-cons-visits tree) 9))        ; 3 spine cells + 3 copies of a 2-cell list
    (check (= (count-distinct-conses tree) 5)))   ; 3 spine cells + 2 shared cells
  (check (= (count-distinct-conses (make-shaped-list 4 '(:cycle 0))) 4))
  (check (= (count-distinct-conses nil) 0))
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (and (= (count-distinct-conses l) (length l))
                (= (count-distinct-conses (copy-tree l)) (count-cons-visits l))))))

;; 13.6: Brent's cycle detection
(defun circular-p-brent (list)
  "True if LIST is circular. Brent's algorithm: the hare moves one step at a time; the
tortoise jumps to the hare's position whenever the number of steps taken is a power of two."
  (let ((tortoise list) (hare list) (power 1) (steps 0))
    (loop
      (unless (consp hare) (return nil))
      (setf hare (cdr hare))
      (incf steps)
      (when (eq tortoise hare) (return t))
      (when (= steps power)
        (setf tortoise hare power (* 2 power) steps 0)))))

(deftest test-solution-13-6
  (check (not (circular-p-brent nil)))
  (check (not (circular-p-brent '(1 2 . 3))))
  (check (circular-p-brent (make-shaped-list 1 '(:cycle 0))))
  (let ((*property-trials* 600))
    (check (for-all ((x (gen-shaped-list)))
             (eq (circular-p-brent x) (eq (list-shape x) :circular))))))

;; 13.7: a destructive stable merge sort that reuses the cells
(defun merge-lists (a b predicate)
  "Merge two sorted lists destructively; stable: on ties, A's element comes first."
  (let* ((head (cons nil nil)) (tail head))
    (loop while (and a b)
          do (if (funcall predicate (car b) (car a))
                 (setf (cdr tail) b b (cdr b))
                 (setf (cdr tail) a a (cdr a)))
             (setf tail (cdr tail)))
    (setf (cdr tail) (or a b))
    (cdr head)))

(defun merge-sort-list (list predicate)
  "Sort LIST destructively and stably, reusing its cells. Returns the new head."
  (if (or (null list) (null (cdr list)))
      list
      (let* ((middle (floor (length list) 2))
             (second-half (nthcdr middle list)))
        (let ((before (nthcdr (1- middle) list)))
          (setf (cdr before) nil))
        (merge-lists (merge-sort-list list predicate)
                     (merge-sort-list second-half predicate)
                     predicate))))

(deftest test-solution-13-7
  (check (null (merge-sort-list nil #'<)))
  (check (equal (merge-sort-list (list 3 1 2) #'<) '(1 2 3)))
  ;; the predicate compares CARs of pairs: stability and cell reuse
  (check (for-all ((l (lambda (rng) (random-int-list rng 12 6))))
           (let* ((pairs (loop for x in l for i from 0 collect (cons x i)))
                  (cells (list-conses pairs))
                  (mine (merge-sort-list pairs (lambda (a b) (< (car a) (car b)))))
                  (reference (stable-sort (loop for x in l for i from 0 collect (cons x i))
                                          #'< :key #'car)))
             (and (equal mine reference)
                  (= (length (list-conses mine)) (length cells))
                  (every (lambda (c) (member c cells :test #'eq)) (list-conses mine)))))))

;; 13.8: DELETEF, a modify macro over any place
(defun delete-from-list (list item &rest keys)
  (apply #'delete item list keys))
(define-modify-macro deletef (item &rest keys) delete-from-list)

(deftest test-solution-13-8
  (let ((l (list 1 2 3 2)))
    (deletef l 2)
    (check (equal l '(1 3))))
  (let ((l (list 1 2 3)))
    (deletef l 1)                      ; the bare DELETE would have left L looking complete
    (check (equal l '(2 3))))
  (let ((v (vector (list 1 2 3) (list 4 5 6))) (i -1))
    (deletef (aref v (incf i)) 2)
    (check (= i 0))                    ; the place's subform ran exactly once
    (check (equal (aref v 0) '(1 3)))
    (check (equal (aref v 1) '(4 5 6))))
  (let ((l (list "a" "b")))
    (deletef l "a" :test #'string=)
    (check (equal l '("b"))))
  ;; DELETE reuses the cells; REMOVE would copy the first ones (SBCL's behavior)
  (let* ((l (list 1 2 3 4)) (head l))
    (deletef l 3)
    (check (equal l '(1 2 4)))
    (check (eq l head))))
```

**13.3 (note)** Insertion at position *n* shares the tail *starting at* position *n* (`(nthcdr n old)`), one cell further back than the update of §13.8, which replaces the element and shares from *n* + 1.

**13.4 (why it works)** Each step saves the next cell, points the current cell's cdr at the previous one, and advances. The invariant is that `previous` heads the already-reversed prefix and `current` heads the untouched remainder; when `current` is no longer a cell, `previous` is the result. The test checks that the cells of the result are exactly the original cells in reverse order.

**13.5 (what it says)** A tree of three references to one two-cell list has nine cells when walked naively but five distinct ones; the walk without a table would not terminate on a circular structure, the one with a table does.

**13.6 (which to use)** Brent's algorithm moves a single pointer and compares it with a *stationary* one that jumps at powers of two; it does fewer cell accesses than Floyd on average (the tortoise never moves one cell at a time), at the cost of not directly giving μ. Floyd's version here also computes μ and λ, so it answers a stronger question; for pure detection on a long list Brent is the cheaper choice.

**13.7 (stability)** `merge-lists` takes from the *second* list only when its head is strictly smaller than the first's, so on ties the first list's element goes first, which is stability. The test compares with `stable-sort` on separate copies, and checks that the result consists of the same cells as the input.

**13.8 (why a modify macro)** `define-modify-macro` expands into code that binds the place's subforms once and then reads, computes, and writes; the test shows that `(incf i)` in the index of `aref` ran exactly once, which a naive `(setf p (delete x p))` macro would not guarantee.

## Chapter 14

**14.1** `1` (lexical: the `x` written next to `peek`), `:b` (dynamic: the binding in force at the call), `1` (`let` evaluates `(y x)` in the outer scope), `2` (`let*` sees the new `x`), and `(a b c)` for `dolist` (SBCL).

**14.2** The expansion peels one binding per step, which is why `let*` is *sequential*: the second initial form is inside the first `let`. The test checks the order of effects and the expansion.

**14.3, 14.4, 14.5, 14.6, 14.7, 14.8**

```lisp
;;; [tested] solutions/ch14.lisp
(in-package :cs)

;; 14.1
(deftest test-solution-14-1
  (check (eql (let ((x 1)) (flet ((f () x)) (let ((x 2)) (declare (ignorable x)) (f)))) 1))
  (check (eq (let ((*ch14-level* :a)) (flet ((f () *ch14-level*)) (let ((*ch14-level* :b)) (f)))) :b))
  (check (eql (let ((x 1)) (let ((x 2) (y x)) (declare (ignorable x)) y)) 1))
  (check (eql (let ((x 1)) (let* ((x 2) (y x)) (declare (ignorable x)) y)) 2))
  (check (equal (closures-from-dolist) '(a b c))))

;; 14.2: LET* defined as a macro, by nesting LETs
(defmacro my-let* (bindings &body body)
  (if (null bindings)
      `(let () ,@body)
      `(let (,(first bindings))
         (my-let* ,(rest bindings) ,@body))))

(deftest test-solution-14-2
  (check (eql (my-let* () 5) 5))
  (check (eql (my-let* ((a 3) (b (* a a))) b) 9))
  (check (eql (let ((x 1)) (my-let* ((x 2) (y x)) (declare (ignorable x)) y)) 2))
  (let ((trace '()))
    (check (equal (my-let* ((a (progn (push :a trace) 1)) (b (progn (push :b trace) (+ a 1)))) (list a b))
                  '(1 2)))
    (check (equal (reverse trace) '(:a :b))))
  (check (equal (macroexpand-1 '(my-let* ((a 1) (b 2)) a))
                '(let ((a 1)) (my-let* ((b 2)) a)))))

;; 14.3: closures sharing one balance
(defun make-bank (initial)
  "Three closures over one balance: (values deposit withdraw balance)."
  (let ((balance initial))
    (values (lambda (amount) (incf balance amount))
            (lambda (amount)
              (when (> amount balance) (error "Insufficient funds"))
              (decf balance amount))
            (lambda () balance))))

(deftest test-solution-14-3
  (multiple-value-bind (deposit withdraw balance) (make-bank 100)
    (funcall deposit 50)
    (check (eql (funcall withdraw 30) 120))
    (check (eql (funcall balance) 120))
    (check (handler-case (progn (funcall withdraw 500) nil) (error () t)))
    (check (eql (funcall balance) 120)))
  (multiple-value-bind (deposit withdraw balance) (make-bank 0)
    (declare (ignore withdraw))
    (check (eql (funcall balance) 0))
    (funcall deposit 1)
    (check (eql (funcall balance) 1))))

;; 14.4: a variable that is not free cannot influence the value
(defun occurs-free-p (variable form)
  (and (member variable (free-variables form)) t))

(deftest test-solution-14-4
  (check (occurs-free-p 'y '(+ x y)))
  (check (not (occurs-free-p 'x '(let ((x 1)) x))))
  ;; the semantic property, on random bodies: if Y is not free, its binding is irrelevant
  (let ((*property-trials* 400) (irrelevant 0))
    (check (for-all ((form (gen-closed-form 4)))
             (let* ((body (third form))                             ; (let ((x ..) (y ..)) BODY)
                    (low (list (cons 'x 1) (cons 'y 2)))
                    (high (list (cons 'x 1) (cons 'y 99))))
               (if (occurs-free-p 'y body)
                   t
                   (progn (incf irrelevant)
                          (equal (safe-eval-outcome (lambda () (spec-eval body low)))
                                 (safe-eval-outcome (lambda () (spec-eval body high)))))))))
    (check (> irrelevant 30))))                                       ; the property was exercised

;; 14.5: a computation done at most once
(defun make-once (thunk)
  (let ((done nil) (value nil))
    (lambda ()
      (unless done
        (setf value (funcall thunk) done t))
      value)))

(deftest test-solution-14-5
  (let* ((calls 0) (once (make-once (lambda () (incf calls) :result))))
    (check (= calls 0))
    (check (eq (funcall once) :result))
    (check (eq (funcall once) :result))
    (check (= calls 1)))
  ;; two onces are independent
  (let* ((calls 0) (a (make-once (lambda () (incf calls)))) (b (make-once (lambda () (incf calls)))))
    (funcall a) (funcall b) (funcall a)
    (check (= calls 2))))

;; 14.6: LETREC for CLO-EVAL, by rewriting into LET + SETQ
(defun rewrite-letrec (form)
  (cond ((atom form) form)
        ((eq (car form) 'quote) form)
        ((eq (car form) 'letrec)
         (destructuring-bind (bindings &rest body) (cdr form)
           `(let ,(mapcar (lambda (b) (list (first b) nil)) bindings)
              (progn ,@(mapcar (lambda (b) `(setq ,(first b) ,(rewrite-letrec (second b)))) bindings)
                     ,@(mapcar #'rewrite-letrec body)))))
        (t (mapcar #'rewrite-letrec form))))

(defun clo-eval-letrec (form)
  (clo-eval (rewrite-letrec form)))

(deftest test-solution-14-6
  (check (eql (clo-eval-letrec
               '(letrec ((fact (lambda (n) (if (< n 2) 1 (* n (funcall fact (- n 1)))))))
                  (funcall fact 5)))
              120))
  ;; mutual recursion: both closures see both bindings, because the cells exist before the lambdas run
  (let ((program '(letrec ((even (lambda (n) (if (= n 0) t (funcall odd (- n 1)))))
                           (odd (lambda (n) (if (= n 0) nil (funcall even (- n 1))))))
                   (list (funcall even 10) (funcall odd 7) (funcall even 7)))))
    (check (equal (clo-eval-letrec program) '(t t nil)))
    ;; the real evaluator, with LABELS
    (check (equal (labels ((even-p (n) (if (= n 0) t (odd-p (- n 1))))
                           (odd-p (n) (if (= n 0) nil (even-p (- n 1)))))
                    (list (even-p 10) (odd-p 7) (even-p 7)))
                  '(t t nil))))
  ;; without LETREC the lambda cannot see its own name
  (check (handler-case (progn (clo-eval '(let ((f (lambda (n) (funcall f n)))) (funcall f 1))) nil)
           (error () t))))

;; 14.7: capture-avoiding substitution, by renaming first
(defun substitute-variable (form variable replacement)
  "FORM with every FREE occurrence of VARIABLE replaced by REPLACEMENT, without capture:
every bound variable is first renamed to a fresh symbol, so no binder can capture a free
variable of REPLACEMENT."
  (labels ((walk (f)
             (cond ((eq f variable) replacement)
                   ((atom f) f)
                   ((eq (car f) 'quote) f)
                   (t (cons (if (symbolp (car f)) (car f) (walk (car f)))   ; keep function names
                            (mapcar #'walk (cdr f)))))))
    (walk (alpha-rename form))))

(deftest test-solution-14-7
  ;; plain substitution
  (check (equal (substitute-variable '(+ x 1) 'x 5) '(+ 5 1)))
  ;; quote and function position are left alone
  (check (equal (substitute-variable '(list x (quote x)) 'x 5) '(list 5 (quote x))))
  (check (equal (substitute-variable '(x x) 'x 5) '(x 5)))
  ;; the capture case: substituting (+ y 10) for x under a binder of y
  (let* ((form '(let ((y 1)) (+ x y)))
         (result (substitute-variable form 'x '(+ y 10))))
    ;; the free Y of the replacement is NOT captured by the inner binder:
    (check (eql (spec-eval result '((y . 100))) 111))      ; (100 + 10) + inner 1
    ;; naive replacement would capture it, and give (1 + 10) + 1:
    (check (eql (spec-eval (sublis '((x . (+ y 10))) form) '((y . 100))) 12)))
  ;; the substitution lemma on random closed forms: binding X to a closed constant
  ;; equals substituting the constant
  (let ((*property-trials* 300))
    (check (for-all ((form (gen-closed-form 3)))
             (let* ((body (third form))
                    (direct (safe-eval-outcome (lambda () (spec-eval body '((x . 4) (y . 7))))))
                    (substituted (substitute-variable (substitute-variable body 'x 4) 'y 7)))
               (equal direct (safe-eval-outcome (lambda () (spec-eval substituted)))))))))

;; 14.8: recursion with no named binding at all: the Z combinator
(defparameter *z-combinator*
  '(lambda (f)
    ((lambda (x) (funcall f (lambda (v) (funcall (funcall x x) v))))
     (lambda (x) (funcall f (lambda (v) (funcall (funcall x x) v)))))))

(deftest test-solution-14-8
  (let ((factorial `(let ((z ,*z-combinator*))
                      (funcall (funcall z (lambda (self)
                                            (lambda (n)
                                              (if (< n 2) 1 (* n (funcall self (- n 1)))))))
                               6))))
    (check (eql (clo-eval factorial) 720)))
  (let ((fibonacci `(let ((z ,*z-combinator*))
                      (funcall (funcall z (lambda (self)
                                            (lambda (n)
                                              (if (< n 2) n (+ (funcall self (- n 1))
                                                               (funcall self (- n 2)))))))
                               10))))
    (check (eql (clo-eval fibonacci) 55)))
  (check (equal (free-variables *z-combinator*) '())))
```

**14.3 (why the failed withdrawal is safe)** The test is checked *before* the `decf`, so the error leaves the balance unchanged, and the third closure shows it.

**14.4 (what the property says)** When `y` does not occur free in the body, its binding is irrelevant: the two environments differ only in `y`, and the outcomes (value or error) are equal. The test counts how many generated bodies had no free `y` (more than thirty are required), so that the property cannot pass by never being exercised.

**14.5 (state in a closure)** `done` and `value` are two captured bindings; the second call finds `done` true and returns the cached value. Two `make-once` calls have independent bindings.

**14.6 (why plain `let` fails)** In `(let ((f (lambda ... f ...))) ...)` the initial form is evaluated in the *outer* scope, where `f` is not yet bound, so the closure captures an environment without `f`. The rewriting first creates the cells (`(let ((f nil)) ...)`), then assigns the closures, so every closure's environment already contains every cell: that is `letrec`.

**14.7 (renaming first)** After `alpha-rename`, no binder has the name of any free variable, so the replacement can be inserted anywhere without capture. The test shows the two answers (111 with renaming; 12 with the naive replacement, in which the replacement's `y` is captured by the inner `let`). Function names (the first element of a call) and quoted data are left alone.

**14.8 (what the combinator does)** `z` takes a function `f` of "the recursive function" and returns a function that, when it needs to recurse, calls itself through `(funcall x x)`, a self-application that needs no name. The evaluator has no recursive binding at all; this shows that closures alone give recursion, as the lambda calculus does (Chapter 112).

## Chapter 15

**15.1** `(5 50 55 nil)`: `b` defaults to `10 * a`, `c` to `a + b`, and `c` was not supplied. `(1 0 t 3)`: `:y 0` is supplied (so `y-supplied-p` is true, even though `0` is a perfectly good value). `(2 4 nil 4)`: the keyword `:zed` binds the variable `z`; `x` is 2 and `y` is not supplied. `(1 (:a 1))`. `(4 8)`. `floor -7 2` is `-4` and `1`: `floor` rounds toward minus infinity and the remainder has the sign of the divisor.

**15.2 to 15.8**

```lisp
;;; [tested] solutions/ch15.lisp
(in-package :cs)

;; 15.1
(deftest test-solution-15-1
  (check (equal (optional-demo 5) '(5 50 55 nil)))
  (check (equal (key-demo :y 0) '(1 0 t 3)))
  (check (equal (key-demo :zed 4 :x 2) '(2 4 nil 4)))
  (check (equal (rest-key-demo :a 1) '(1 (:a 1))))
  (check (equal (aux-demo 2) '(4 8)))
  (check (equal (multiple-value-list (floor -7 2)) '(-4 1))))

;; 15.2: two results from one pass
(defun min-max (list)
  "(values minimum maximum) of a list of numbers, in one pass; (values nil nil) for NIL."
  (if (null list)
      (values nil nil)
      (let ((low (first list)) (high (first list)))
        (dolist (x (rest list) (values low high))
          (cond ((< x low) (setf low x))
                ((> x high) (setf high x)))))))

(deftest test-solution-15-2
  (check (equal (multiple-value-list (min-max nil)) '(nil nil)))
  (check (equal (multiple-value-list (min-max '(3))) '(3 3)))
  (check (equal (multiple-value-list (min-max '(3 1 4 1 5))) '(1 5)))
  (check (equal (list (min-max '(3 1 4))) '(1)))                ; LIST keeps only the first value
  (check (for-all ((l (lambda (rng) (random-int-list rng 9 9))))
           (or (null l)
               (multiple-value-bind (low high) (min-max l)
                 (and (= low (reduce #'min l)) (= high (reduce #'max l)) (member low l) (member high l)))))))

;; 15.3: a safe MAPCAN
(defun safe-mapcan (function list)
  "Like MAPCAN, but the lists FUNCTION returns are copied, not destroyed."
  (apply #'append (mapcar function list)))

(deftest test-solution-15-3
  (let ((a (list 1)) (b (list 2)))
    (check (equal (safe-mapcan (lambda (x) (if (eq x :a) a b)) '(:a :b)) '(1 2)))
    (check (equal a '(1))))                                     ; A is intact
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (equal (safe-mapcan (lambda (x) (list x (* 2 x))) l)
                  (mapcan (lambda (x) (list x (* 2 x))) l)))))

;; 15.4: a COMPOSE that keeps all the values of the leftmost function
(defun compose-values (&rest functions)
  (if (null functions)
      #'values
      (reduce (lambda (f g)
                (lambda (&rest arguments)
                  (funcall f (apply g arguments))))        ; the call to F is in tail position
              functions)))

(deftest test-solution-15-4
  (check (equal (multiple-value-list (funcall (compose #'floor #'1+) 6)) '(7)))          ; the chapter's
  (check (equal (multiple-value-list (funcall (compose-values #'floor #'1+) 6)) '(7 0)))
  (check (equal (multiple-value-list (funcall (compose-values #'floor #'1+ #'abs) -7)) '(8 0)))
  (check (equal (multiple-value-list (funcall (compose-values) 1 2)) '(1 2)))
  (check (for-all ((f (gen-unary-function)) (g (gen-unary-function)) (x (gen-integer -20 20)))
           (eql (funcall (compose-values f g) x) (funcall (compose f g) x)))))

;; 15.5: a cache with a size limit
(defun memoize-bounded (function limit &key (test 'equal))
  "Memoize FUNCTION, keeping at most LIMIT results; the oldest entry is evicted first.
Returns (values MEMOIZED SIZE-FUNCTION)."
  (let ((cache (make-hash-table :test test)) (order '()) (size 0))
    (values (lambda (&rest arguments)
              (multiple-value-bind (value found) (gethash arguments cache)
                (if found
                    value
                    (let ((result (apply function arguments)))
                      (when (>= size limit)
                        (let ((oldest (car (last order))))
                          (remhash oldest cache)
                          (setf order (butlast order))
                          (decf size)))
                      (setf (gethash arguments cache) result)
                      (push arguments order)
                      (incf size)
                      result))))
            (lambda () size))))

(deftest test-solution-15-5
  (let ((calls 0))
    (multiple-value-bind (f size) (memoize-bounded (lambda (x) (incf calls) (* x x)) 2)
      (funcall f 1) (funcall f 2)
      (check (= calls 2))
      (funcall f 1)                                     ; a hit
      (check (= calls 2))
      (funcall f 3)                                     ; evicts 1, the oldest
      (check (= (funcall size) 2))
      (funcall f 1)                                     ; recomputed
      (check (= calls 4))))
  (check (for-all ((l (lambda (rng) (random-int-list rng 12 5))))
           (multiple-value-bind (f size) (memoize-bounded (lambda (x) (* 10 x)) 3)
             (and (equal (mapcar f l) (mapcar (lambda (x) (* 10 x)) l))
                  (<= (funcall size) 3))))))

;; 15.6: more streams
(defun lazy-zip-with (function a b)
  (when (and a b)
    (lazy-cons (funcall function (lazy-car a) (lazy-car b))
               (lazy-zip-with function (lazy-cdr a) (lazy-cdr b)))))

(defun lazy-iterate (function seed)
  "SEED, F(SEED), F(F(SEED)), ..."
  (lazy-cons seed (lazy-iterate function (funcall function seed))))

(declaim (special *fibonacci-stream*))   ; so the compiler knows the name inside its own definition
(defparameter *fibonacci-stream*
  (lazy-cons 0 (lazy-cons 1 (lazy-zip-with #'+ *fibonacci-stream* (lazy-cdr *fibonacci-stream*))))
  "Defined in terms of ITSELF: the delayed tail refers to the variable when it is forced.")

(deftest test-solution-15-6
  (check (equal (lazy-take 12 *fibonacci-stream*) '(0 1 1 2 3 5 8 13 21 34 55 89)))
  (check (equal (lazy-take 6 (lazy-iterate (lambda (x) (* 2 x)) 1)) '(1 2 4 8 16 32)))
  (check (equal (lazy-take 3 (lazy-zip-with #'list (lazy-from 1) (lazy-from 10))) '((1 10) (2 11) (3 12))))
  (check (for-all ((n (gen-integer 0 20)))
           (let ((fibs (loop with a = 0 and b = 1 repeat n collect a do (psetf a b b (+ a b)))))
             (equal (lazy-take n *fibonacci-stream*) fibs)))))

;; 15.7: automatic currying
(defun curry-n (function arity &rest collected)
  "A function that gathers arguments, any number at a time, until ARITY have arrived, then calls
FUNCTION once with all of them."
  (lambda (&rest arguments)
    (let ((all (append collected arguments)))
      (if (>= (length all) arity)
          (apply function all)
          (apply #'curry-n function arity all)))))

(deftest test-solution-15-7
  (let ((add3 (curry-n #'+ 3)) (list3 (curry-n #'list 3)))
    (check (eql (funcall add3 1 2 3) 6))
    (check (eql (funcall (funcall (funcall add3 1) 2) 3) 6))
    (check (eql (funcall (funcall add3 1 2) 3) 6))
    (check (eql (funcall (funcall add3 1) 2 3) 6))
    (check (equal (funcall (funcall (funcall list3 :a) :b) :c) '(:a :b :c))))
  ;; every way of splitting three arguments into calls gives the same result
  (check (for-all ((a (gen-integer -9 9)) (b (gen-integer -9 9)) (c (gen-integer -9 9)))
           (let ((f (curry-n #'list 3)))
             (and (equal (funcall f a b c) (list a b c))
                  (equal (funcall (funcall f a) b c) (list a b c))
                  (equal (funcall (funcall f a b) c) (list a b c))
                  (equal (funcall (funcall (funcall f a) b) c) (list a b c)))))))

;; 15.8: a trampoline
(defstruct (bounce (:constructor bounce (thunk))) thunk)

(defun trampoline (result)
  "Keep calling the thunks of BOUNCE results until a non-bounce value comes back."
  (loop while (bounce-p result)
        do (setf result (funcall (bounce-thunk result))))
  result)

(defun even-t (n) (if (zerop n) t (bounce (lambda () (odd-t (1- n))))))
(defun odd-t (n) (if (zerop n) nil (bounce (lambda () (even-t (1- n))))))

(deftest test-solution-15-8
  (check (eq (trampoline (even-t 10)) t))
  (check (eq (trampoline (even-t 7)) nil))
  (check (eq (trampoline (odd-t 7)) t))
  ;; a depth that would exhaust the stack if the calls nested: here each step returns first
  (check (eq (trampoline (even-t 1000000)) t))
  (check (eq (trampoline (odd-t 999999)) t))
  (check (eql (trampoline 5) 5)))
```

**15.2 (why `list` loses a value)** `(list (min-max ...))` is a function call whose argument is a form in an argument position; only that form's first value is used. Use `multiple-value-list` to get both.

**15.3 (what is copied)** `append` copies every list but the last, so the lists the function returns are not modified; the cost is the copying, which `mapcan` avoids by destroying them. Use `mapcan` only when the function conses a fresh list on each call, and the extra copy otherwise.

**15.4 (why the simple definition works)** `(funcall f (apply g arguments))` passes *one* value to `f`, but because the call to `f` is the last thing the lambda does, **all** of `f`'s values are returned. The chapter's `compose` stores each result in a variable, which keeps one value. The test shows `(floor 6+1)` giving `(7 0)` with `compose-values` and `(7)` with `compose`.

**15.5 (what the cache holds)** `order` lists the keys, newest first, so the oldest is the *last* one; each miss over the limit removes it from the table and from `order`. The property test also checks the values are right and the size never exceeds the limit. The eviction is `O(n)` because of `last` and `butlast`; a queue would make it `O(1)`.

**15.6 (a stream defined by itself)** `*fibonacci-stream*` refers to the variable inside the delayed tail, so the reference is evaluated only when the stream is forced, by which time the variable has a value. The stream's cells are shared, so each Fibonacci number is computed once. The `declaim special` before the definition is needed under `compile-file`: without it the compiler, which has not yet processed the `defparameter`, warns that the variable inside its own initial form is undefined (found by the compile-mode build).

**15.7 (the shape of the recursion)** If fewer than `arity` arguments have arrived, `curry-n` returns *another* `curry-n` holding everything collected so far; otherwise it calls the function. The property test checks four ways of splitting three arguments.

**15.8 (why it works)** Each step returns a `bounce` *instead of calling* the next function, so the stack never grows; `trampoline` is a loop that keeps calling the thunks. It needs no help from the compiler, which is why it is the portable answer when tail-call elimination is not guaranteed. A `bounce` structure rather than a bare function is used, so that a function that *returns* a function as its real result is not mistaken for a bounce.

## Chapter 16

**16.1** `(my-unless a b)` is `(if a nil (progn b))`; `(my-and)` is `t`; `(my-or a)` is just `a` (one form needs no temporary); `(form-symbol-p x)` is the constant `t`; `(my-cond (a))` has a clause with only a test, so it binds the test's value to a gensym and returns it if true: `(let ((#:value a)) (if #:value #:value (my-cond)))`.

**16.2 to 16.8**

```lisp
;;; [tested] solutions/ch16.lisp
(in-package :cs)

;; 16.1
(deftest test-solution-16-1
  (check (equal (macroexpand-1 '(my-unless a b)) '(if a nil (progn b))))
  (check (eq (macroexpand-1 '(my-and)) t))
  (check (eq (macroexpand-1 '(my-or a)) 'a))
  (check (eq (macroexpand-1 '(form-symbol-p x)) t))
  (check (equal-modulo-gensyms (macroexpand-1 '(my-cond (a)))
                               (let ((g (gensym))) `(let ((,g a)) (if ,g ,g (my-cond)))))))

;; 16.2
(defmacro my-if-not (test then &optional else)
  `(if ,test ,else ,then))

(deftest test-solution-16-2
  (check (equal (macroexpand-1 '(my-if-not a b c)) '(if a c b)))
  (check (equal (macroexpand-1 '(my-if-not a b)) '(if a nil b)))
  (check (eq (my-if-not nil :then :else) :then))
  (check (eq (my-if-not t :then :else) :else))
  (check (null (my-if-not t :then))))

;; 16.3
(defmacro repeat (count &body body)
  "Evaluate BODY COUNT times. COUNT is evaluated once."
  (let ((n (gensym "N")) (i (gensym "I")))
    `(let ((,n ,count))
       (dotimes (,i ,n)
         ,@body))))

(deftest test-solution-16-3
  (let ((evaluations 0) (runs 0))
    (repeat (progn (incf evaluations) 3) (incf runs))
    (check (= evaluations 1))
    (check (= runs 3)))
  (let ((i 100) (n 200) (seen '()))                          ; user variables named like internals
    (declare (ignorable n))
    (repeat 2 (push i seen))
    (check (equal seen '(100 100))))
  (check (eql (repeat 5 (when t (return :early))) :early))   ; DOTIMES provides the NIL block
  (check (null (repeat 0 (error "never")))))

;; 16.4
(defmacro bind1 (variable value &body body)
  (unless (and (symbolp variable) variable (not (keywordp variable)))
    (error "BIND1: ~S cannot be bound as a variable" variable))
  `(let ((,variable ,value)) ,@body))

(deftest test-solution-16-4
  (check (eql (bind1 x 3 (* x 2)) 6))
  (check (handler-case (progn (macroexpand-1 '(bind1 5 1 2)) nil) (error () t)))
  (check (handler-case (progn (macroexpand-1 '(bind1 :k 1 2)) nil) (error () t)))
  (check (handler-case (progn (macroexpand-1 '(bind1 nil 1 2)) nil) (error () t))))

;; 16.5
(defun macro-expands-to-p (form expected)
  "True if the one-step expansion of FORM equals EXPECTED, up to the names of gensyms."
  (equal-modulo-gensyms (macroexpand-1 form) expected))

(deftest test-solution-16-5
  (check (macro-expands-to-p '(my-when a b) '(if a (progn b))))
  (check (not (macro-expands-to-p '(my-when a b) '(if a b))))
  (check (macro-expands-to-p '(my-swap x y) (let ((g (gensym))) `(let ((,g x)) (setf x y y ,g)))))
  (check (not (macro-expands-to-p '(my-swap x y) '(let ((tmp x)) (setf x y y tmp))))))

;; 16.6: CASE, by recursion
(defmacro my-case (key &rest clauses)
  (let ((value (gensym "KEY")))
    `(let ((,value ,key))
       (my-case-clauses ,value ,@clauses))))

(defmacro my-case-clauses (value &rest clauses)
  (if (null clauses)
      nil
      (destructuring-bind ((keys &rest body) &rest more) clauses
        (cond ((member keys '(t otherwise))
               `(progn ,@body))
              (t `(if ,(if (listp keys)
                           `(member ,value ',keys)
                           `(eql ,value ',keys))
                      (progn ,@body)
                      (my-case-clauses ,value ,@more)))))))

(deftest test-solution-16-6
  (check (eq (my-case 2 (1 :one) ((2 3) :two-or-three) (t :other)) :two-or-three))
  (check (eq (my-case 9 (1 :one) (t :other)) :other))
  (check (null (my-case 9 (1 :one))))
  (check (eq (my-case :a (:a :yes)) :yes))
  (let ((count 0))
    (my-case (progn (incf count) 1) (2 :no) (1 :yes))
    (check (= count 1)))                                     ; the key is evaluated once
  (let ((*property-trials* 300))
    (check (for-all ((k (gen-integer 0 6)))
             (eq (my-case k (0 :zero) ((1 2) :small) ((3 4 5) :medium) (otherwise :large))
                 (case k (0 :zero) ((1 2) :small) ((3 4 5) :medium) (otherwise :large)))))))

;; 16.7: computing at compile time
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun fib-number (n)
    (loop with a = 0 and b = 1 repeat n do (psetf a b b (+ a b)) finally (return a))))

(defmacro compile-time-fib (n)
  (unless (integerp n)
    (error "COMPILE-TIME-FIB: ~S is not a literal integer" n))
  (fib-number n))

(deftest test-solution-16-7
  (check (eql (macroexpand-1 '(compile-time-fib 20)) 6765))
  (check (eql (compile-time-fib 30) 832040))
  ;; the rejection comes from the macro's own check, not from some later failure
  (check (handler-case (progn (macroexpand-1 '(compile-time-fib n)) nil)
           (simple-error (e) (and (search "not a literal integer" (princ-to-string e)) t))))
  ;; the macro runs at compile time and never at run time: the function below contains the
  ;; NUMBER; a variable would have been an error when the file was compiled
  (check (eql (funcall (compile nil '(lambda () (compile-time-fib 10)))) 55)))

;; 16.8: a simple macroexpand-all
(defun expand-all-lambda (lambda-expression)
  `(lambda ,(second lambda-expression) ,@(mapcar #'expand-all (cddr lambda-expression))))

(defun expand-all (form)
  "Expand every macro call in FORM, for forms built from function calls, QUOTE, FUNCTION,
IF, PROGN, LET, LET* and LAMBDA. Quoted data is untouched. A teaching tool, not a code
walker: it does not know the other special operators."
  (let ((form (macroexpand form)))
    (cond ((atom form) form)
          (t (case (first form)
               (quote form)
               (function (if (and (consp (second form)) (eq (first (second form)) 'lambda))
                             `(function ,(expand-all-lambda (second form)))
                             form))
               ((let let*)
                `(,(first form)
                  ,(mapcar (lambda (binding)
                             (if (consp binding)
                                 (list (first binding) (expand-all (second binding)))
                                 binding))
                           (second form))
                  ,@(mapcar #'expand-all (cddr form))))
               (t (cons (first form) (mapcar #'expand-all (rest form)))))))))

(deftest test-solution-16-8
  (check (equal (expand-all '(list (my-when a b))) '(list (if a (progn b)))))
  (check (equal (expand-all ''(my-when a b)) ''(my-when a b)))          ; quoted data untouched
  (check (equal (expand-all '(let ((x (my-unless a b))) (my-when x x)))
                '(let ((x (if a nil (progn b)))) (if x (progn x)))))
  (check (equal-modulo-gensyms (expand-all '(my-or a b))
                               (let ((g (gensym))) `(let ((,g a)) (if ,g ,g b)))))
  ;; LAMBDA is itself a macro: it expands to (FUNCTION (LAMBDA ...)), which must be handled
  (check (equal (expand-all '(lambda (x) (my-and x 1))) '(function (lambda (x) (if x 1 nil)))))
  (check (equal (expand-all '(function car)) '(function car)))
  ;; what MACROEXPAND alone does not do
  (check (equal (macroexpand '(list (my-when a b))) '(list (my-when a b)))))
```

**16.3 (what could go wrong)** With a fixed `i`, a caller's body that mentions `i` would see the macro's counter; with a fixed `n`, `(repeat n ...)` would evaluate `n` after rebinding it. Gensyms for both avoid it, and the test uses user variables named `i` and `n`. `dotimes` already provides the `nil` block that makes `(return)` work.

**16.4 (why at expansion time)** The `error` is in the macro body, so it runs when the macro is expanded: the mistake is reported when the file is compiled, not when the program runs. The test calls `macroexpand-1` to trigger it.

**16.6 (why two macros)** `my-case` binds the key to a gensym *once* and hands the variable to a helper macro, `my-case-clauses`, which recurses over the clauses. Doing the binding inside the recursion would rebind the key (and evaluate the form) at every clause. The property test compares with `case` on random keys.

**16.7 (the `eval-when`)** `fib-number` is called when `compile-time-fib` expands, which is during compilation, so under `compile-file` it must exist then. The macro rejects a non-literal: the argument form `n` is a symbol at expansion time and has no value yet. The last test compiles a function containing the call and runs it, so the function body is the constant `55`.

**16.8 (what the macro-ness of `lambda` does)** `(lambda (x) ...)` is a macro that expands to `(function (lambda (x) ...))`. `macroexpand` at the top of `expand-all` therefore turns it into a `function` form before the `case` sees it, and the *first* version of this function, which treated `function` forms as opaque, left the body of every `lambda` unexpanded (the test failed). The fix is to look inside `(function (lambda ...))`. A real code walker (a later chapter) must know every special operator for the same reason.

## Chapter 17

**17.1 (four macros, four verdicts)**

* `ex17-abs-diff` has **multiple evaluation**: each argument form occurs twice in the expansion (the report finds both). When `a > b`, `(incf n)` runs in the test and again in the result, so `(ex17-abs-diff (incf n) 0)` returns 2 and leaves `n` equal to 2, where one evaluation would give 1 and 1.
* `ex17-with-counter` has **capture**: it binds `count`, so the caller's `count` is not the macro's. The report is `((count . count))`, which says that the caller's own variable already has the binder's name. At run time the caller's `(incf count)` increments *the macro's* `count`: the result is 1 and the caller's variable is still 10.
* `ex17-clamp` has an **order bug**: `(max low (min x high))` evaluates `low`, then `x`, then `high`, but the call is written `x`, `low`, `high`. Every form is evaluated exactly once and nothing is introduced, so `hygiene-report` is clean: it cannot see order. Only the trace `(:low :x :high)` shows it.
* `ex17-average` is **correct**: `/` receives `(+ a b)`, whose arguments are evaluated left to right, once each.

```lisp
;;; [tested] solutions/ch17.lisp
(in-package :cs)
;; 17.1: four macros, four verdicts
(defmacro ex17-abs-diff (a b)
  `(if (> ,a ,b) (- ,a ,b) (- ,b ,a)))

(defmacro ex17-with-counter (&body body)
  `(let ((count 0))
     ,@body
     count))

(defmacro ex17-clamp (x low high)
  `(max ,low (min ,x ,high)))

(defmacro ex17-average (a b)
  `(/ (+ ,a ,b) 2))

(deftest test-solution-17-1
  ;; ABS-DIFF: multiple evaluation. Both argument forms occur twice in the text...
  (check (equal (length (getf (hygiene-report 'ex17-abs-diff (list 'f 'a) (list 'g 'b)) :duplicated)) 2))
  ;; ...and at run time (incf n) runs twice when A > B, so the result is wrong too
  (let ((n 0))
    (check (equal (list (ex17-abs-diff (incf n) 0) n) '(2 2))))                   ; 1 would be right
  ;; WITH-COUNTER: capture. The caller's COUNT is not the macro's, and the macro returns ITS count
  (check (equal (getf (hygiene-report 'ex17-with-counter '(incf count)) :capture) '((count . count))))
  (check (equal (let ((count 10)) (list (ex17-with-counter (incf count)) count)) '(1 10)))   ; the macro's COUNT moved
  ;; CLAMP: each form once, but LOW is evaluated before X although X comes first in the call
  (let ((report (hygiene-report 'ex17-clamp (list 'f 'a) (list 'g 'b) (list 'h 'c))))
    (check (equal report '(:capture nil :duplicated nil))))                        ; the report cannot see order
  (setf *ch17-trace* '())
  (ex17-clamp (ch17-note :x 5) (ch17-note :low 0) (ch17-note :high 9))
  (check (equal (reverse *ch17-trace*) '(:low :x :high)))                          ; the call says :x :low :high
  ;; AVERAGE is correct: once each, left to right, nothing introduced
  (check (equal (hygiene-report 'ex17-average (list 'f 'a) (list 'g 'b)) '(:capture nil :duplicated nil)))
  (setf *ch17-trace* '())
  (check (= (ex17-average (ch17-note :a 3) (ch17-note :b 5)) 4))
  (check (equal (reverse *ch17-trace*) '(:a :b))))
```

**17.2** The names are `"G40"`, `"A41"`, `"A"`, `"G42"`, and the counter ends at 43. `gensym` uses the counter and increments it, and a string argument changes the prefix for that call only. `make-symbol` uses the name exactly and does not touch the counter, which is why the third symbol is neither numbered nor counted.

```lisp
;;; [tested] solutions/ch17.lisp
;; 17.2
(deftest test-solution-17-2
  (let ((*gensym-counter* 40))
    (check (equal (list (symbol-name (gensym))
                        (symbol-name (gensym "A"))
                        (symbol-name (make-symbol "A"))
                        (symbol-name (gensym)))
                  '("G40" "A41" "A" "G42")))
    (check (= *gensym-counter* 43))))
```

**17.3** `once-only` binds `a` and then `b` in one `let`, so each form is evaluated once, `a` first, and the test of the expansion shape pins the `let`. The tie rule is `>=`: `(max-of 1 1.0)` returns `1` (the first), and `(max-of 1.0 1)` returns `1.0`; `eql` tells them apart, which a test using `=` could not. The random test compares with the standard `max` on values only, since for integers the tie rule cannot show.

```lisp
;;; [tested] solutions/ch17.lisp
;; 17.3 and 17.4
(defmacro max-of (a b)
  "The larger of A and B (A when they are equal). Each form is evaluated once, A first."
  (once-only (a b) `(if (>= ,a ,b) ,a ,b)))

(defmacro alambda (parameters &body body)
  "A LAMBDA whose body can call itself through the local function SELF."
  `(labels ((self ,parameters ,@body))
     #'self))

(deftest test-solution-17-3
  (let ((n 0))
    (check (equal (list (max-of (incf n) 0) n) '(1 1))))
  (setf *ch17-trace* '())
  (max-of (ch17-note :a 1) (ch17-note :b 2))
  (check (equal (reverse *ch17-trace*) '(:a :b)))
  (let ((g (gensym)) (h (gensym)))
    (check (equal-modulo-gensyms (macroexpand-1 '(max-of p q))
                                 `(let ((,g p) (,h q)) (if (>= ,g ,h) ,g ,h)))))
  (let ((a 1) (b 2))                                                               ; no capture
    (check (= (max-of b a) 2)))
  ;; the tie rule: A is returned when the two are equal (EQL tells 1 from 1.0)
  (check (eql (max-of 1 1.0) 1))
  (check (eql (max-of 1.0 1) 1.0))
  (check (for-all ((pair (lambda (rng) (list (random-below rng 20) (random-below rng 20)))))
           (= (eval `(max-of ,(first pair) ,(second pair))) (max (first pair) (second pair))))))
```

**17.4** `self` names a *local function* introduced by `labels`, so in a nested use the inner `self` is the inner function and the outer one is unreachable from inside, as the nested test shows. `hygiene-report` is clean here, and that is a **blind spot**, not a verdict: the checker understands `let` and `lambda`, and `labels` binds a function name that it does not look at. The capture is the contract of `alambda`, and it should be documented like that of `aif`.

```lisp
;;; [tested] solutions/ch17.lisp
(deftest test-solution-17-4
  (check (= (funcall (alambda (n) (if (<= n 1) 1 (* n (self (1- n))))) 5) 120))
  ;; the inner SELF hides the outer one, as the inner IT hid the outer IT
  (check (equal (funcall (alambda (n) (if (zerop n) (list :outer) (funcall (alambda (m) (if (zerop m) (list :inner) (self (1- m)))) n))) 3)
                '(:inner)))
  (check (equal (hygiene-report 'alambda '(n) '(self n)) '(:capture nil :duplicated nil))))
```

**17.5** `toggle` takes the five values of `get-setf-expansion`, binds the subforms once, computes `(not reader)` into the store variable, and runs the writer. The kept bug names the place twice: `(setf (aref flags (incf i)) (not (aref flags (incf i))))` evaluates `(incf i)` twice, writes element 0 from the negation of element 1 (which is `t`), and so leaves the vector unchanged with `i` equal to 1: nothing was toggled, and no error was signaled.

```lisp
;;; [tested] solutions/ch17.lisp
;; 17.5
(defmacro toggle (place &environment environment)
  "Set PLACE to the logical negation of its value, evaluating PLACE's subforms once."
  (multiple-value-bind (vars vals stores writer reader) (get-setf-expansion place environment)
    (unless (= (length stores) 1)
      (error "TOGGLE: ~S has several store variables" place))
    `(let* (,@(mapcar #'list vars vals)
            (,(first stores) (not ,reader)))
       ,writer)))

(deftest test-solution-17-5
  (let ((flags (vector t nil nil)) (i -1))
    (toggle (aref flags (incf i)))
    (check (equalp flags #(nil nil nil)))
    (check (= i 0)))                                                              ; once
  ;; the version that names the place twice runs (INCF I) twice: element 0 is set from the
  ;; negation of element 1 (T), so nothing was toggled, and I ended at 1
  (let ((flags (vector t nil nil)) (i -1))
    (setf (aref flags (incf i)) (not (aref flags (incf i))))
    (check (equalp flags #(t nil nil)))
    (check (= i 1)))
  (let ((x t)) (toggle x) (check (null x)) (toggle x) (check (eq x t)))
  (let ((table (make-hash-table))) (setf (gethash :k table) t) (toggle (gethash :k table))
    (check (null (gethash :k table)))))
```

**17.6** The function walks the expansion, and each time it meets a cons that is `eq` to an argument it records it (once) and does not look inside. The order of first occurrences must equal the arguments, restricted to those that occur, compared with `eq` elementwise: `equal` could not tell two arguments that look alike. `naive-between` fails because `high` occurs first; `naive-pair-reversed` fails because `b` occurs before `a`; `pair-reversed` passes because the temporaries are bound in the order of the call, even though the body mentions them in the other order. `ex17-clamp` is flagged, which the report of 17.1 could not do. **Limit:** atoms are invisible to this check (there is no way to tell an argument that is a symbol from the same symbol elsewhere), so it covers only arguments that are lists, and an order bug between two symbols is not found.

```lisp
;;; [tested] solutions/ch17.lisp
;; 17.6
(defun first-occurrence-order (expansion arguments)
  "The argument forms (conses, by EQ) in the order of their first occurrence in EXPANSION."
  (let ((order '()))
    (labels ((walk (form)
               (cond ((not (consp form)) nil)
                     ((member form arguments :test #'eq) (pushnew form order :test #'eq))
                     (t (walk (car form)) (walk (cdr form))))))
      (walk expansion))
    (nreverse order)))

(defun argument-order-preserved-p (expansion arguments)
  "True if the argument forms that occur in EXPANSION occur in the order of the call."
  (let* ((order (first-occurrence-order expansion arguments))
         (expected (remove-if-not (lambda (argument) (member argument order :test #'eq)) arguments)))
    (and (= (length order) (length expected))
         (every #'eq order expected))))

(deftest test-solution-17-6
  (flet ((preserved-p (macro &rest arguments)
           (argument-order-preserved-p (macroexpand-1 (cons macro arguments)) arguments)))
    (let ((a (list 'ch17-note :low 0)) (b (list 'ch17-note :x 5)) (c (list 'ch17-note :high 10)))
      (check (not (preserved-p 'naive-between a b c)))
      (check (preserved-p 'between-once a b c))
      (check (preserved-p 'ex17-average a b))
      (check (not (preserved-p 'ex17-clamp a b c)))                               ; LOW (b) before X (a)
      (check (not (preserved-p 'naive-pair-reversed a b)))
      (check (preserved-p 'pair-reversed a b))
      ;; an argument that occurs twice counts at its FIRST occurrence
      (check (preserved-p 'naive-square a))
      (check (preserved-p 'naive-max2 a b)))
    ;; two arguments that look alike but are different objects: EQ tells them apart, EQUAL would not
    (let ((a (list 'f)) (b (list 'f)))
      (check (not (preserved-p 'naive-pair-reversed a b)))
      (check (preserved-p 'pair-reversed a b)))))
```

**17.7** `bind-once` is the form-building half of `once-only`. A skipped form stays in place, and the rest are bound in order by one `let`. Skipping **constants** is safe: they cannot change. Skipping **variable symbols** is not: for the forms `a` and `(setq a 10)` a function call `(list a (setq a 10))` yields `(1 10)`, but with `a` left in place and only the `setq` bound, the `let` runs the `setq` first and `a` is read afterwards, so the result is `(10 10)`. The tests show all three results, and that `:skip #'constantp` gives the same answer as the function call.

```lisp
;;; [tested] solutions/ch17.lisp
;; 17.7
(defun bind-once (forms function &key (skip #'constantp))
  "A LET that evaluates each of FORMS once, in order, and returns (FUNCALL FUNCTION variables).
A form for which SKIP is true is not bound: it appears itself among the VARIABLES."
  (let* ((bindings '())
         (variables (mapcar (lambda (form)
                              (if (funcall skip form)
                                  form
                                  (let ((variable (gensym "ONCE")))
                                    (push (list variable form) bindings)
                                    variable)))
                            forms)))
    `(let ,(nreverse bindings) ,(funcall function variables))))

(deftest test-solution-17-7
  (flet ((list-body (variables) `(list ,@variables)))
    ;; constants are never bound; everything else is, in order
    (let ((g (gensym)))
      (check (equal-modulo-gensyms (bind-once '(1 (f x) :k) #'list-body)
                                   `(let ((,g (f x))) (list 1 ,g :k)))))
    ;; by default a variable symbol IS bound
    (let ((g (gensym)))
      (check (equal-modulo-gensyms (bind-once '(a) #'list-body) `(let ((,g a)) (list ,g)))))
    ;; skipping constants is safe: same result as binding everything
    (check (equal (eval `(let ((n 0)) ,(bind-once '(1 (incf n) 3) #'list-body :skip #'constantp))) '(1 1 3)))
    ;; skipping VARIABLES is not: A is read after (SETQ A 10) has run
    (let ((skip-symbols (lambda (form) (symbolp form))))
      (check (equal (eval `(let ((a 1)) ,(bind-once '(a (setq a 10)) #'list-body :skip skip-symbols)))
                    '(10 10)))
      (check (equal (eval `(let ((a 1)) ,(bind-once '(a (setq a 10)) #'list-body :skip #'constantp)))
                    '(1 10)))
      (check (equal (eval `(let ((a 1)) (list a (setq a 10)))) '(1 10))))))      ; what a call means
```

**17.8** For `my-or`, `my-and` and `while` the report is clean: the first two bind a gensym (uninterned, so nothing can collide with it) or nothing, and `while` binds no variable. The reports are right, and they are all the checker can say. The blind spot is shown by `blind-capture`: `dotimes` binds `i` around the caller's body, so a caller's `i` is replaced by the macro's (the result is `(0 1)`, not `(100 100)`), yet the report is `(:capture nil :duplicated nil)`, because the checker looks for `let` and `lambda` binders only. The lesson is the one of Chapter 16's checklist: a static checker gives *evidence*, never a clearance, and the macro's own tests must include a caller variable with each name the expansion might bind.

```lisp
;;; [tested] solutions/ch17.lisp
;; 17.8
(defmacro blind-capture (&body body)
  "BUGGY: DOTIMES binds I around the caller's BODY."
  `(dotimes (i 2) ,@body))

(deftest test-solution-17-8
  ;; the Chapter 16 macros, as the checker sees them (a binder is uninterned or absent)
  (check (equal (hygiene-report 'my-or (list 'f 'a) (list 'g 'b)) '(:capture nil :duplicated nil)))
  (check (equal (hygiene-report 'my-and (list 'f 'a) (list 'g 'b)) '(:capture nil :duplicated nil)))
  (check (equal (hygiene-report 'while (list '< 'n 3) (list 'incf 'n)) '(:capture nil :duplicated nil)))
  ;; the blind spot: DOTIMES is not a LET or a LAMBDA, so the checker reports nothing...
  (check (equal (hygiene-report 'blind-capture '(push i seen)) '(:capture nil :duplicated nil)))
  ;; ...but the capture is real
  (let ((i 100) (seen '()))
    (declare (ignorable i))
    (blind-capture (push i seen))
    (check (equal (reverse seen) '(0 1)))))
```

## Chapter 18

**18.1** With nothing handling them: `signal` returns `NIL`; `warn` prints and returns `NIL`; `error` and `cerror` invoke the debugger, so the tests leave them through a handler. When a handler merely **returns**, it declines: `signal` and `warn` go on and return `NIL`; a declined `error` goes outward to the next handler (here a `handler-case`); `cerror` returns `NIL` once its `continue` restart has been used.

```lisp
;;; [tested] solutions/ch18.lisp
(in-package :cs)
;; 18.1
(deftest test-solution-18-1
  ;; (a) nothing handles it
  (check (null (signal 'progress-notice :percent 0)))
  (let ((out (make-string-output-stream)))
    (check (null (let ((*error-output* out)) (warn "w"))))                ; prints, returns NIL
    (check (search "w" (get-output-stream-string out))))
  ;; ERROR and CERROR would invoke the debugger, so each is shown leaving through a handler
  ;; (b) a handler that merely returns declines: SIGNAL and WARN go on and return NIL...
  (check (null (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) nil)))
                 (signal 'progress-notice :percent 0))))
  (let ((out (make-string-output-stream)))
    (check (null (let ((*error-output* out))
                   (handler-bind ((warning (lambda (c) (declare (ignore c)) nil))) (warn "w"))))))
  ;; ...but a declined ERROR goes outward to the next handler
  (check (eq (handler-case (handler-bind ((error (lambda (c) (declare (ignore c)) nil)))
                             (error "x"))
               (error () :outer-handler-got-it))
             :outer-handler-got-it))
  ;; CERROR returns NIL once its CONTINUE restart is used
  (check (null (handler-bind ((error (lambda (c) (declare (ignore c)) (continue)))) (cerror "go on" "x")))))
```

**18.2** The slots carry the text and the reason, so a handler reads data instead of parsing a message. `parse-integer` rejects trailing junk by signaling `parse-error`, which the function converts, so `"1.5"` is "not a number" and not a truncated 1.

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.2
(define-condition bad-quantity (error)
  ((text :initarg :text :reader bad-quantity-text)
   (reason :initarg :reason :reader bad-quantity-reason))
  (:report (lambda (condition stream)
             (format stream "Bad quantity ~S: ~A"
                     (bad-quantity-text condition) (bad-quantity-reason condition)))))

(defun parse-quantity (text)
  "A positive integer from TEXT. Signals BAD-QUANTITY otherwise, with the reason as data."
  (let ((n (handler-case (parse-integer text) (parse-error () nil))))
    (cond ((null n) (error 'bad-quantity :text text :reason "not a number"))
          ((<= n 0) (error 'bad-quantity :text text :reason "not positive"))
          (t n))))

(deftest test-solution-18-2
  (check (= (parse-quantity "12") 12))
  (check (equal (handler-case (parse-quantity "x")
                  (bad-quantity (c) (list (bad-quantity-text c) (bad-quantity-reason c))))
                '("x" "not a number")))
  (check (equal (handler-case (parse-quantity "0") (bad-quantity (c) (bad-quantity-reason c)))
                "not positive"))
  (check (equal (handler-case (parse-quantity "-4") (bad-quantity (c) (princ-to-string c)))
                "Bad quantity \"-4\": not positive"))
  (check (typep (handler-case (parse-quantity "1.5") (error (c) c)) 'bad-quantity)))
```

**18.3** The policy uses `handler-bind`, because it must invoke the library's restart `skip-row` *before* the stack is unwound, and records each row number as it goes. Nothing in `parse-rows` changes.

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.3
(defun parse-rows-collecting (lines)
  "POLICY: skip bad rows. Returns the parsed rows and the numbers of the rows left out."
  (let ((bad '()))
    (let ((rows (handler-bind ((malformed-row (lambda (condition)
                                                (push (malformed-row-number condition) bad)
                                                (invoke-restart 'skip-row))))
                  (parse-rows lines))))
      (values rows (nreverse bad)))))

(deftest test-solution-18-3
  (check (equal (multiple-value-list (parse-rows-collecting '("a,b" "oops" "c,d" "x,y,z")))
                '((("a" "b") ("c" "d")) (2 4))))
  (check (equal (multiple-value-list (parse-rows-collecting '())) '(nil nil)))
  (check (equal (multiple-value-list (parse-rows-collecting '("p" "q"))) '(nil (1 2)))))
```

**18.4** `return` inside a `handler-case` inside `dolist` leaves the `dolist` with **all** the values of the call (the second test checks two values). Each failure is pushed as it happens and reversed at the end, so the conditions are in the order of the functions. The `all-failed` condition carries them, so a handler can say which alternative failed how.

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.4
(define-condition all-failed (error)
  ((conditions :initarg :conditions :reader all-failed-conditions))
  (:report (lambda (condition stream)
             (format stream "All ~D alternatives failed" (length (all-failed-conditions condition))))))

(defun first-successful (functions)
  "The value of the first of FUNCTIONS that does not signal an ERROR; ALL-FAILED if none."
  (let ((failures '()))
    (dolist (function functions (error 'all-failed :conditions (nreverse failures)))
      (handler-case (return (funcall function))
        (error (condition) (push condition failures))))))

(deftest test-solution-18-4
  (check (eql (first-successful (list (lambda () 1) (lambda () (error "no")))) 1))
  (check (eq (first-successful (list (lambda () (error "no")) (lambda () :second))) :second))
  (check (equal (multiple-value-list (first-successful (list (lambda () (values 1 2))))) '(1 2)))
  (let ((failure (handler-case (first-successful (list (lambda () (error "a"))
                                                       (lambda () (error 'malformed-row :row-number 1 :text ""))))
                   (all-failed (c) c))))
    (check (typep failure 'all-failed))
    (check (equal (mapcar #'type-of (all-failed-conditions failure)) '(simple-error malformed-row))))
  (check (null (all-failed-conditions (handler-case (first-successful '()) (all-failed (c) c))))))
```

**18.5** The attempt number is kept in a variable of the call (not of the closure of the function), so separate calls do not share it. The notification comes before the `invoke-restart`, so the log reads call, retry 1, call, retry 2, call, and after the last attempt there is no notification: the condition reaches the caller.

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.5
(defun call-with-notified-retries (function &key (attempts 3) (on 'error) (on-retry #'list))
  "Like CALL-WITH-RETRIES, and ON-RETRY is called with the attempt number and the condition
before each retry."
  (let ((attempt 1))
    (loop
      (restart-case
          (return
            (handler-bind ((condition (lambda (condition)
                                        (when (and (typep condition on) (< attempt attempts))
                                          (funcall on-retry attempt condition)
                                          (incf attempt)
                                          (invoke-restart 'retry)))))
              (funcall function)))
        (retry () nil)))))

(deftest test-solution-18-5
  (let ((log '()) (calls 0))
    (check (eq (call-with-notified-retries
                (lambda ()
                  (push :call log)
                  (when (< (incf calls) 3) (error "again"))
                  :ok)
                :attempts 3
                :on-retry (lambda (attempt condition)
                            (push (list :retry attempt (type-of condition)) log)))
               :ok))
    (check (equal (reverse log)
                  '(:call (:retry 1 simple-error) :call (:retry 2 simple-error) :call))))
  ;; no notification after the last attempt: the condition reaches the caller
  (let ((notified 0))
    (check (eq (handler-case (call-with-notified-retries (lambda () (error "always"))
                                                         :attempts 2
                                                         :on-retry (lambda (a c) (declare (ignore a c)) (incf notified)))
                 (error () :gave-up))
               :gave-up))
    (check (= notified 1))))
```

**18.6** The expansion is `block outer` around a `let` whose value is `block handler`, which holds a `handler-bind` that makes each type's handler return `(index . condition)` from `handler`, and whose body returns the form's values from `outer` directly. After the unwinding, a `case` on the index runs the right clause with the variable bound to the condition. The names `outer`, `handler`, `found` and `condition` are gensyms (Chapter 17), so a caller whose variables are called `found`, `handler`, `outer` or `condition` is not affected (tested). `(return-from outer form)` passes **all** the values of the form through. The clause bodies run after the unwinding, which is what makes this a `handler-case` and not a `handler-bind`. The model test substitutes this macro for `handler-case` in the 200 random handler stacks and compares with the model. `:no-error` is not supported.

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.6
(defmacro my-handler-case (form &rest clauses)
  "HANDLER-CASE without :NO-ERROR, from BLOCK, RETURN-FROM and HANDLER-BIND. Each clause is
(TYPE (VARIABLE) . BODY). The clause body runs after the unwinding."
  (with-gensyms (outer handler found condition)
    `(block ,outer
       (let ((,found
               (block ,handler
                 (handler-bind ,(loop for (type) in clauses
                                      for index from 0
                                      collect `(,type (lambda (,condition)
                                                        (return-from ,handler (cons ,index ,condition)))))
                   (return-from ,outer ,form)))))
         (case (car ,found)
           ,@(loop for (nil (variable) . body) in clauses
                   for index from 0
                   collect `(,index (let ,(when variable `((,variable (cdr ,found))))
                                      ,@(when variable `((declare (ignorable ,variable))))
                                      ,@body))))))))

(deftest test-solution-18-6
  (check (eq (my-handler-case (error "x") (error () :caught)) :caught))
  (check (eql (my-handler-case 5 (error () :caught)) 5))
  (check (equal (multiple-value-list (my-handler-case (values 1 2) (error () nil))) '(1 2)))
  (check (equal (my-handler-case (error 'malformed-row :row-number 3 :text "t")
                  (malformed-row (c) (malformed-row-number c)))
                3))
  ;; the first applicable clause, as for HANDLER-CASE
  (check (eq (my-handler-case (error 'malformed-row :row-number 1 :text "")
               (error () :general) (malformed-row () :specific))
             :general))
  ;; no capture of the caller's variables, whatever their names
  (check (equal (let ((found 1) (handler 2) (outer 3) (condition 4))
                  (my-handler-case (error "x") (error () (list found handler outer condition))))
                '(1 2 3 4)))
  ;; the form is evaluated once
  (let ((n 0))
    (my-handler-case (incf n) (error () nil))
    (check (= n 1)))
  ;; against the model: the random handler stacks of Section 18.19, with MY-HANDLER-CASE in place
  ;; of HANDLER-CASE, give the traces the model predicts
  (check (for-all ((case-data (lambda (rng)
                                (list (random-handler-stack rng)
                                      (nth (random-below rng 4)
                                           '(ch18-base ch18-mid ch18-leaf ch18-other))))))
           (destructuring-bind (stack signaled) case-data
             (setf *ch17-trace* '())
             (safe-eval-outcome (lambda ()
                                  (eval (subst 'my-handler-case 'handler-case
                                               (handler-stack-form stack signaled)))))
             (equal (reverse *ch17-trace*) (model-handler-trace stack signaled))))))
```

**18.7** The observer is a handler that declines, so nothing changes. What it sees depends only on **where it is**: a handler nearer to the signal than the observer, and that transfers control (a `handler-case` clause, or a `handler-bind` handler that does a `return-from`), takes the condition first and the search never reaches the observer; a handler that declines does not hide anything. A `handler-case` *outside* the observer does not hide the condition from it, because the observer is nearer.

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.7
(defun call-with-condition-observer (function observer)
  "Call FUNCTION. OBSERVER is called on every condition signaled during the call and then
declines, so nothing that would have happened is changed."
  (handler-bind ((condition (lambda (condition) (funcall observer condition))))
    (funcall function)))

(deftest test-solution-18-7
  (flet ((observed (thunk-maker)
           (let ((seen '()))
             (funcall thunk-maker (lambda (c) (push (type-of c) seen)))
             (reverse seen))))
    ;; the observer sees a condition that nobody handles
    (check (equal (observed (lambda (observer)
                              (call-with-condition-observer
                               (lambda () (signal 'progress-notice :percent 1)) observer)))
                  '(progress-notice)))
    ;; OUTSIDE a HANDLER-CASE that handles the error: not seen (the clause took control first)
    (check (equal (observed (lambda (observer)
                              (call-with-condition-observer
                               (lambda () (handler-case (error "x") (error () :recovered)))
                               observer)))
                  '()))
    ;; INSIDE the HANDLER-CASE: seen, because the observer is nearer to the signal
    (check (equal (observed (lambda (observer)
                              (handler-case (call-with-condition-observer
                                             (lambda () (error "x")) observer)
                                (error () :recovered))))
                  '(simple-error)))
    ;; an inner HANDLER-BIND that declines does not hide the condition from the observer...
    (check (equal (observed (lambda (observer)
                              (handler-case
                                  (call-with-condition-observer
                                   (lambda ()
                                     (handler-bind ((error (lambda (c) (declare (ignore c)) nil)))
                                       (error "x")))
                                   observer)
                                (error () :recovered))))
                  '(simple-error)))
    ;; ...but one that transfers control does: it never lets the search reach the observer
    (check (equal (observed (lambda (observer)
                              (block escape
                                (call-with-condition-observer
                                 (lambda ()
                                   (handler-bind ((error (lambda (c)
                                                           (declare (ignore c))
                                                           (return-from escape :left))))
                                     (error "x")))
                                 observer))))
                  '()))))
```

**18.8** `in-context` binds `*context*` around each row, so at the moment a row fails the handler sees `((:row 2))`, the binding that is still in force because the handler runs on top of the failing code. A `handler-case` clause runs after the unwinding, when the binding has been undone, so it sees `NIL`. If a `handler-case` is to report the context, the signaler must have copied it into the condition (here the row number is a slot, and it is available). The rule: **`handler-bind` for what the program was doing, slots for what the handler is told.**

```lisp
;;; [tested] solutions/ch18.lisp
;; 18.8
(defun parse-rows-in-context (lines)
  "PARSE-ROWS with the row number in *CONTEXT* while each row is parsed."
  (loop for line in lines
        for number from 1
        for row = (restart-case (in-context (list :row number) (parse-row line number))
                    (skip-row () :skip))
        unless (eq row :skip)
          collect row))

(defun parse-rows-reporting-contexts (lines)
  "POLICY with HANDLER-BIND: skip bad rows, and report the context at the moment each one failed."
  (let ((contexts '()))
    (let ((rows (handler-bind ((malformed-row (lambda (condition)
                                                (declare (ignore condition))
                                                (push *context* contexts)
                                                (invoke-restart 'skip-row))))
                  (parse-rows-in-context lines))))
      (values rows (nreverse contexts)))))

(deftest test-solution-18-8
  (check (equal (multiple-value-list (parse-rows-reporting-contexts '("a,b" "bad" "c,d" "worse")))
                '((("a" "b") ("c" "d")) (((:row 2)) ((:row 4))))))
  ;; the HANDLER-CASE version runs after the unwinding: the binding of *CONTEXT* is gone
  (check (null (handler-case (parse-rows-in-context '("a,b" "bad"))
                 (malformed-row () *context*))))
  ;; so it must be told by the condition, whose slots the signaler filled in
  (check (eql (handler-case (parse-rows-in-context '("a,b" "bad"))
                (malformed-row (condition) (malformed-row-number condition)))
              2)))
```

## Chapter 19

**19.1** `equal` is false and `equalp` is true for two temperatures with the same degrees: `equal` compares structures with `eq`, `equalp` compares the slots. The slot is read-only, so `(setf (temperature-degrees x) 2)` is an error. The copier is **shallow**: the copy shares the list in `notes`, so changing the list through the copy changes the original's, while *replacing* the slot of the copy (here with `push`) leaves the original alone.

```lisp
;;; [tested] solutions/ch19.lisp
(in-package :cs)
;; 19.1
(defstruct (temperature (:constructor make-temperature (degrees &optional notes)))
  (degrees 0 :type real :read-only t)
  (notes '()))

(deftest test-solution-19-1
  (let ((a (make-temperature 20)) (b (make-temperature 20)))
    (check (not (equal a b)))                         ; EQUAL compares structures with EQ
    (check (equalp a b)))                             ; EQUALP looks inside
  (check (not (equalp (make-temperature 20) (make-temperature 21))))
  ;; a read-only slot has no SETF accessor
  (check (equal (safe-eval-outcome (lambda () (eval '(let ((x (make-temperature 1))) (setf (temperature-degrees x) 2) x))))
                '(:error)))
  ;; the copier is shallow: the copy shares the list, so changing the list through one changes both...
  (let* ((original (make-temperature 5 (list :outdoor)))
         (copy (copy-temperature original)))
    (check (eq (temperature-notes copy) (temperature-notes original)))
    (setf (car (temperature-notes copy)) :changed)
    (check (equal (temperature-notes original) '(:changed)))
    ;; ...but replacing the slot of the copy leaves the original alone
    (push :windy (temperature-notes copy))
    (check (equal (temperature-notes original) '(:changed)))
    (check (equal (temperature-notes copy) '(:windy :changed)))))
```

**19.2** The `:before` method of the superclass runs first, then the method of the class of the object; the trace shows it for a dog and for a cat.

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.2
(defclass animal () ())
(defclass dog (animal) ())
(defclass cat (animal) ())

(defgeneric speak (animal))
(defmethod speak :before ((animal animal)) (ch17-note :an-animal-is-about-to-speak nil))
(defmethod speak ((animal dog)) (ch17-note :dog nil) "Woof")
(defmethod speak ((animal cat)) (ch17-note :cat nil) "Meow")

(deftest test-solution-19-2
  (setf *ch17-trace* '())
  (check (string= (speak (make-instance 'dog)) "Woof"))
  (check (equal (reverse *ch17-trace*) '(:an-animal-is-about-to-speak :dog)))   ; the before method first
  (setf *ch17-trace* '())
  (check (string= (speak (make-instance 'cat)) "Meow"))
  (check (equal (reverse *ch17-trace*) '(:an-animal-is-about-to-speak :cat))))
```

**19.3** For class 5 of the first hierarchy, after `5` and `3` are placed, two classes are candidates, `1` (a superclass of `3`) and `4` (whose only predecessor, `3`, is placed). The rule picks the one that is a direct superclass of the placed class farthest to the right, which is `3`, so `1` comes first: `(5 3 1 4 2 0)`. In the second hierarchy every step has a single candidate, because the written order `(3 2)` of the superclasses of `4` forces `3 < 2`, and `3 < 1`, `2 < 1`: the list is `(4 3 2 1 0)`.

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.3
(deftest test-solution-19-3
  (let ((first '((0) (1 0) (2 0) (3 1) (4 2) (5 3 4)))
        (second '((0) (1 0) (2 1) (3 1) (4 3 2))))
    (check (equal (model-cpl 5 first) '(5 3 1 4 2 0)))
    (check (equal (real-cpl 5 first) '(5 3 1 4 2 0)))
    (check (equal (model-cpl 4 second) '(4 3 2 1 0)))
    (check (equal (real-cpl 4 second) '(4 3 2 1 0)))))
```

**19.4** `compute-applicable-methods` returns the applicable methods, most specific first; `method-qualifiers` is standard. `method-specializers` is **not** in ANSI Common Lisp, it is in the MOP, so the function is SBCL-specific and says so. For `tags-of`, whose methods have the qualifier `list` (the operator of the combination), each description is `((list) (class))`.

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.4
(defun applicable-method-descriptions (generic &rest arguments)
  "The applicable methods of GENERIC for ARGUMENTS, most specific first, as
(QUALIFIERS SPECIALIZER-NAMES). COMPUTE-APPLICABLE-METHODS and METHOD-QUALIFIERS are standard;
METHOD-SPECIALIZERS is part of the MOP, so this is SBCL-SPECIFIC (package SB-MOP)."
  (mapcar (lambda (method)
            (list (method-qualifiers method)
                  (mapcar (lambda (specializer)
                            (if (typep specializer 'class) (class-name specializer) specializer))
                          #+sbcl (sb-mop:method-specializers method)
                          #-sbcl (error "needs the MOP of this implementation"))))
          (compute-applicable-methods generic arguments)))

(deftest test-solution-19-4
  (check (equal (applicable-method-descriptions #'monthly-fee (make-instance 'checking-account :owner "x"))
                '((nil (checking-account)) (nil (account)))))
  (check (equal (applicable-method-descriptions #'monthly-fee (make-instance 'savings-account :owner "x"))
                '((nil (savings-account)) (nil (account)))))
  (check (equal (applicable-method-descriptions #'tags-of (make-instance 'tagged-leaf))
                '(((list) (tagged-leaf)) ((list) (tagged-mid)) ((list) (tagged-base)))))
  (check (null (applicable-method-descriptions #'tags-of 5))))
```

**19.5** The solution uses a copy of the fee generic function with a trace in each method, so that the global `monthly-fee` is not changed. The `:around` method returns 0 for the owner `"staff"` and does not call `call-next-method`, so the trace holds only `:staff-around`; for anybody else it calls the next method, and the usual method runs.

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.5
(defgeneric ex19-monthly-fee (account)
  (:documentation "A copy of MONTHLY-FEE with a trace in each method, so the test can see what runs."))
(defmethod ex19-monthly-fee ((account account)) (ch17-note :account-method nil) 5)
(defmethod ex19-monthly-fee ((account savings-account)) (ch17-note :savings-method nil) 0)
(defmethod ex19-monthly-fee :around ((account account))
  (if (equal (account-owner account) "staff")
      (progn (ch17-note :staff-around nil) 0)         ; no CALL-NEXT-METHOD: nothing else runs
      (call-next-method)))

(deftest test-solution-19-5
  (setf *ch17-trace* '())
  (check (= (ex19-monthly-fee (make-instance 'savings-account :owner "staff")) 0))
  (check (equal (reverse *ch17-trace*) '(:staff-around)))                 ; neither method ran
  (setf *ch17-trace* '())
  (check (= (ex19-monthly-fee (make-instance 'account :owner "Ann")) 5))
  (check (equal (reverse *ch17-trace*) '(:account-method)))
  (setf *ch17-trace* '())
  (check (= (ex19-monthly-fee (make-instance 'savings-account :owner "Ann")) 0))
  (check (equal (reverse *ch17-trace*) '(:savings-method))))
```

**19.6** The short form of `define-method-combination` takes an operator, and the operator receives the values of the applicable methods **most specific first**. `longest-string` keeps the first among the longest, so a tie is won by the most specific method (`"wxyz"` of the leaf, not `"abcd"` of the base).

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.6
(defun longest-string (&rest strings)
  "The first of STRINGS among the longest. The method combination passes the values most
specific first, so a tie goes to the most specific method."
  (reduce (lambda (best candidate) (if (> (length candidate) (length best)) candidate best))
          strings))

(define-method-combination longest-string)

(defgeneric longest-label (x) (:method-combination longest-string))
(defmethod longest-label longest-string ((x tagged-base)) "base")
(defmethod longest-label longest-string ((x tagged-mid)) "middle!")
(defmethod longest-label longest-string ((x tagged-leaf)) "leaf")

(defgeneric tied-label (x) (:method-combination longest-string))
(defmethod tied-label longest-string ((x tagged-base)) "abcd")
(defmethod tied-label longest-string ((x tagged-leaf)) "wxyz")

(deftest test-solution-19-6
  (check (string= (longest-label (make-instance 'tagged-leaf)) "middle!"))
  (check (string= (longest-label (make-instance 'tagged-base)) "base"))
  ;; the operator receives the values most specific first, so a tie is won by the most specific
  (check (string= (tied-label (make-instance 'tagged-leaf)) "wxyz")))
```

**19.7** The macro checks at expansion time (a required slot with a default is a contradiction, and duplicate slots are an error), and generates `:reader` or `:accessor` by the `read-only` flag, and an `:initform` that signals an error for a required slot. The accessor names come from `accessor-name`, interned in the package of the class name. The test shows that a read-only slot has a reader and no `(setf ...)` function.

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.7
(defmacro define-record (name &body slot-specs)
  "Define the class NAME with slots (SLOT DEFAULT &KEY READ-ONLY REQUIRED)."
  (let ((slots (mapcar #'first slot-specs)))
    (when (/= (length slots) (length (remove-duplicates slots)))
      (error "DEFINE-RECORD ~S: duplicate slot names in ~S" name slots))
    (dolist (spec slot-specs)
      (destructuring-bind (slot default &key read-only required) spec
        (declare (ignore read-only))
        (when (and required default)
          (error "DEFINE-RECORD ~S: slot ~S is required, so it cannot have the default ~S"
                 name slot default))))
    `(progn
       (defclass ,name ()
         ,(mapcar (lambda (spec)
                    (destructuring-bind (slot default &key read-only required) spec
                      `(,slot :initarg ,(intern (symbol-name slot) :keyword)
                              :initform ,(if required
                                             `(error "The slot ~S of ~S is required"
                                                     ',slot ',name)
                                             default)
                              ,(if read-only :reader :accessor) ,(accessor-name name slot))))
                  slot-specs))
       ',name)))

(define-record ex19-person
  (name nil :required t)
  (age 0)
  (id 7 :read-only t))

(deftest test-solution-19-7
  (let ((p (make-instance 'ex19-person :name "Ann")))
    (check (string= (ex19-person-name p) "Ann"))
    (check (= (ex19-person-age p) 0))
    (setf (ex19-person-age p) 41)
    (check (= (ex19-person-age p) 41))
    (check (= (ex19-person-id p) 7))
    ;; a read-only slot has a reader and no writer
    (check (fboundp 'ex19-person-id))
    (check (not (fboundp '(setf ex19-person-id)))))
  (check (eq (handler-case (make-instance 'ex19-person) (error () :rejected)) :rejected))   ; NAME is required
  (check (eq (handler-case (progn (macroexpand-1 '(define-record bad (x 1 :required t))) :accepted)
               (error () :rejected))
             :rejected))
  (check (eq (handler-case (progn (macroexpand-1 '(define-record dup (x 1) (x 2))) :accepted)
               (error () :rejected))
             :rejected))
  (check (eq (first (macroexpand-1 '(define-record fine (x nil :required t)))) 'progn)))
```

**19.8** If an `:around` method does not call the next method, **nothing** inside it runs: not the `:before` methods, not the primaries, not the `:after` methods. If a **primary** method does not call the next one, the rest of the primary chain is skipped, but the `:after` methods still run, because they belong to the combination and not to the chain. The model encodes exactly that, and agrees with SBCL on the two hand cases and on 40 random tables.

```lisp
;;; [tested] solutions/ch19.lisp
;; 19.8
(defun random-stop-table (rng hierarchy)
  "Like RANDOM-METHOD-TABLE, but each entry is (QUALIFIER . STOP), and an :AROUND or primary
method stops, that is does not call the next method, one time in four."
  (loop for (id . qualifiers) in (random-method-table rng hierarchy)
        collect (cons id (mapcar (lambda (qualifier)
                                   (cons qualifier
                                         (and (member qualifier '(:around :primary))
                                              (zerop (random-below rng 4)))))
                                 qualifiers))))

(defun model-trace-with-stops (cpl table)
  "An :AROUND method that stops ends everything. A primary method that stops ends the primary
chain, but the :AFTER methods still run."
  (let ((trace '()))
    (labels ((having (qualifier)
               (loop for id in cpl
                     for entry = (assoc qualifier (cdr (assoc id table)))
                     when entry collect (cons id (cdr entry))))
             (note (qualifier id) (push (list qualifier id) trace)))
      (dolist (method (having :around))
        (note :around (car method))
        (when (cdr method) (return-from model-trace-with-stops (nreverse trace))))
      (dolist (method (having :before)) (note :before (car method)))
      (dolist (method (having :primary))
        (note :primary (car method))
        (when (cdr method) (return)))
      (dolist (method (reverse (having :after))) (note :after (car method)))
      (nreverse trace))))

(defun stop-method-form (generic class-name id qualifier stop)
  (let ((note `(ch17-note '(,qualifier ,id) nil)))
    (ecase qualifier
      (:around `(defmethod ,generic :around ((x ,class-name)) ,note ,@(unless stop '((call-next-method)))))
      (:before `(defmethod ,generic :before ((x ,class-name)) ,note))
      (:after `(defmethod ,generic :after ((x ,class-name)) ,note))
      (:primary `(defmethod ,generic ((x ,class-name))
                   ,note
                   ,@(unless stop '((when (next-method-p) (call-next-method)))))))))

(defun real-trace-with-stops (hierarchy table start)
  (call-with-hierarchy
   hierarchy
   (lambda (names)
     (let ((generic (make-symbol "GENERIC")))
       (eval `(defgeneric ,generic (x)))
       (loop for (id . entries) in table
             do (loop for (qualifier . stop) in entries
                      do (eval (stop-method-form generic (cdr (assoc id names)) id qualifier stop))))
       (setf *ch17-trace* '())
       (funcall generic (make-instance (cdr (assoc start names))))
       (prog1 (reverse *ch17-trace*)
         (fmakunbound generic))))))

(deftest test-solution-19-8
  (let ((hierarchy '((0) (1 0))) (cpl '(1 0)))
    ;; a primary method that stops: the other primary does not run, the :after methods do
    (let ((table '((0 (:primary) (:after)) (1 (:primary . t) (:after)))))
      (check (equal (model-trace-with-stops cpl table) '((:primary 1) (:after 0) (:after 1))))
      (check (equal (real-trace-with-stops hierarchy table 1) '((:primary 1) (:after 0) (:after 1)))))
    ;; an :around method that stops: nothing else runs, not even the :before and :after methods
    (let ((table '((0 (:primary) (:before) (:after)) (1 (:around . t) (:before) (:after)))))
      (check (equal (model-trace-with-stops cpl table) '((:around 1))))
      (check (equal (real-trace-with-stops hierarchy table 1) '((:around 1))))))
  (check (let ((*property-trials* 40))
           (for-all ((case-data (lambda (rng)
                                  (let ((hierarchy (random-hierarchy rng)))
                                    (list hierarchy
                                          (random-stop-table rng hierarchy)
                                          (random-below rng (length hierarchy)))))))
             (destructuring-bind (hierarchy table start) case-data
               (or (not (hierarchy-consistent-p hierarchy))
                   (equal (real-trace-with-stops hierarchy table start)
                          (model-trace-with-stops (model-cpl start hierarchy) table))))))))
```

## Chapter 20

**20.1** The model and the real stream agree on all five. A text that ends in a newline has no empty line after it (`"a\nb\n"` is two lines, both unflagged); a text that does not end in one has a last line flagged `t`; two newlines are two empty lines; a blank line between two lines is an empty line in the middle; and a string of only spaces is one line, flagged, because nothing in it is a newline.

```lisp
;;; [tested] solutions/ch20.lisp
(in-package :cs)
;; 20.1
(deftest test-solution-20-1
  (flet ((real-lines (string) (stream-lines (make-string-input-stream string))))
    (dolist (case-data `((,(format nil "a~%b~%") (("a" . nil) ("b" . nil)))
                         (,(format nil "a~%b") (("a" . nil) ("b" . t)))
                         (,(format nil "~%~%") (("" . nil) ("" . nil)))
                         (,(format nil "a~%~%b") (("a" . nil) ("" . nil) ("b" . t)))
                         ("   " (("   " . t)))))
      (destructuring-bind (string expected) case-data
        (check (equal (model-lines string) expected))
        (check (equal (real-lines string) expected))))))
```

**20.2** The count is the number of lines as `read-line` sees them, not the number of newlines: the file `"a"` has one line and no newline, `"a\n"` has one line, and `"\n"` has one empty line. `do-lines` closes the file; the `declare ignorable` is needed because the body does not use the variable.

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.2
(defun count-lines (pathname)
  "The number of lines in the file PATHNAME, as READ-LINE counts them."
  (let ((count 0))
    (do-lines (line pathname)
      (declare (ignorable line))
      (incf count))
    count))

(deftest test-solution-20-2
  (call-with-temporary-file
   (lambda (path)
     (dolist (case-data `(("" 0) ("a" 1) (,(format nil "a~%") 1) (,(format nil "a~%~%") 2) (,(format nil "~%") 1)))
       (destructuring-bind (text expected) case-data
         (write-file-string path text)
         (check (eql (count-lines path) expected))))))
  (check (for-all ((text #'random-text))
           (call-with-temporary-file
            (lambda (path)
              (write-file-string path text)
              (= (count-lines path) (length (model-lines text))))))))
```

**20.3** The loop reads a chunk, and stops when `read-sequence` returns 0; it writes only the part of the buffer that was filled (`:end count`), which matters for the last chunk. The source is opened first, with `with-open-file`, so a missing source signals before the destination exists, and the destination is opened with `call-with-open-file`, so a failure while copying aborts it. The sizes are 0, 1, 3, 4, 5, 8 and 9 with a chunk of 4, so that every position of the end relative to a chunk boundary occurs.

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.3
(defun copy-file (from to &key (chunk 4096))
  "Copy the file FROM to TO, byte for byte, CHUNK bytes at a time. Returns TO. If FROM does not
exist, TO is not created."
  (with-open-file (in from :element-type '(unsigned-byte 8))
    (call-with-open-file to
                         (lambda (out)
                           (let ((buffer (make-array chunk :element-type '(unsigned-byte 8))))
                             (loop for count = (read-sequence buffer in)
                                   while (plusp count)
                                   do (write-sequence buffer out :end count))))
                         :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)))
  to)

(deftest test-solution-20-3
  (call-with-temporary-file
   (lambda (source)
     (call-with-temporary-file
      (lambda (target)
        ;; sizes on both sides of the chunk size (here 4), including none
        (dolist (size '(0 1 3 4 5 8 9 100))
          (let ((bytes (coerce (loop for i below size collect (mod (* i 37) 256)) 'vector)))
            (write-bytes bytes source)
            (copy-file source target :chunk 4)
            (check (equalp (read-bytes target) bytes))))
        ;; the default chunk size, on more than one chunk
        (let ((bytes (coerce (loop for i below 10000 collect (mod (* i 7) 256)) 'vector)))
          (write-bytes bytes source)
          (copy-file source target)
          (check (equalp (read-bytes target) bytes)))))
     :type "bin"))
  ;; a missing source is a FILE-ERROR, and nothing is created
  (call-with-temporary-file
   (lambda (missing)
     (call-with-temporary-file
      (lambda (target)
        (check (eq (handler-case (copy-file missing target) (file-error () :no-source)) :no-source))
        (check (null (probe-file target))))))))
```

**20.4** The ring buffer keeps the last `n` lines: the line number `count` goes to slot `count mod n`, so a new line replaces the oldest. At the end the kept lines are those numbered `count - min(count, n)` to `count - 1`, read out in that order. Memory is `n` lines whatever the size of the file. The test compares with `(last lines n)`, which reads them all.

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.4
(defun tail-lines (pathname n)
  "The last N lines of the file PATHNAME (all of them if there are fewer), reading it once and
keeping only N lines at a time, in a ring buffer."
  (if (zerop n)
      '()
      (let ((ring (make-array n :initial-element nil))
            (count 0))
        (map-lines (lambda (line)
                     (setf (aref ring (mod count n)) line)
                     (incf count))
                   pathname)
        (loop for i from (- count (min count n)) below count
              collect (aref ring (mod i n))))))

(deftest test-solution-20-4
  (call-with-temporary-file
   (lambda (path)
     (write-lines '("a" "b" "c" "d" "e") path)
     (check (equal (tail-lines path 2) '("d" "e")))
     (check (equal (tail-lines path 5) '("a" "b" "c" "d" "e")))
     (check (equal (tail-lines path 9) '("a" "b" "c" "d" "e")))      ; fewer lines than asked
     (check (null (tail-lines path 0)))
     (write-file-string path "")
     (check (null (tail-lines path 3)))))
  (check (for-all ((case-data (lambda (rng) (list (random-text rng) (random-below rng 5)))))
           (destructuring-bind (text n) case-data
             (call-with-temporary-file
              (lambda (path)
                (write-file-string path text)
                (let ((lines (mapcar #'car (model-lines text))))
                  (equal (tail-lines path n) (last lines n)))))))))
```

**20.5** The function captures the output and reads it back with `read-line`, so the answer is what `read-line` would see: the text `"x\n"` is one line, not two.

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.5
(defun lines-of-output (function)
  "The lines that FUNCTION writes to *STANDARD-OUTPUT*, as READ-LINE would read them."
  (with-input-from-string (in (capture-output function))
    (loop for line = (read-line in nil nil)
          while line collect line)))

(deftest test-solution-20-5
  (check (equal (lines-of-output (lambda () (write-string "a") (terpri) (write-string "b"))) '("a" "b")))
  (check (equal (lines-of-output (lambda () (write-line "x"))) '("x")))                 ; no empty line after it
  (check (equal (lines-of-output (lambda () nil)) '()))
  (check (equal (lines-of-output (lambda () (terpri) (terpri))) '("" "")))
  (check (equal (lines-of-output (lambda () (format t "~D~%~D" 1 2))) '("1" "2"))))
```

**20.6** The function reads the lines and gives them to the policy functions of Chapter 18. The `file-error` for a missing file passes through, because `read-lines` is outside the handlers of the policies: the two kinds of failure are different and are handled by different code.

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.6
(defun import-file (pathname &key (policy :skip))
  "Import the rows of the file PATHNAME with the importer of Chapter 18. POLICY is :SKIP (leave
out bad rows) or :STRICT (give up at the first). A missing file is a FILE-ERROR, which is a
different thing from a malformed row and is not handled here."
  (let ((lines (read-lines pathname)))
    (ecase policy
      (:skip (parse-rows-skipping lines))
      (:strict (parse-rows-strictly lines)))))

(deftest test-solution-20-6
  (call-with-temporary-file
   (lambda (path)
     (write-lines '("a,b" "oops" "c,d") path)
     (check (equal (import-file path) '(("a" "b") ("c" "d"))))
     (check (equal (import-file path :policy :skip) '(("a" "b") ("c" "d"))))
     (check (equal (import-file path :policy :strict) '(:failed 2)))
     (write-lines '("a,b") path)
     (check (equal (import-file path :policy :strict) '(("a" "b"))))))
  (call-with-temporary-file
   (lambda (path)
     (check (eq (handler-case (import-file path) (file-error () :no-file) (malformed-row () :bad-row))
                :no-file)))))
```

**20.7** (a) An infinity prints as `#.SB-EXT:DOUBLE-FLOAT-POSITIVE-INFINITY`, so reading it needs `*read-eval*` true; the constant is SBCL's, and the case is SBCL-specific. (b) A symbol is printed without a package prefix when it is accessible in the current package, so printed under one package and read under another it is a different symbol. (c) A symbol whose name has a space or lowercase letters is printed with bars, which the reader understands, so it round trips; (d) `*print-case*` changes how a symbol is *printed* (`alpha` or `ALPHA`), and the reader upcases, so it is the same symbol.

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.7
(deftest test-solution-20-7
  ;; (a) an infinity prints with #., so READ needs *READ-EVAL* (SBCL-SPECIFIC constant)
  (let ((text (prin1-to-string sb-ext:double-float-positive-infinity)))
    (check (eql (search "#." text) 0))
    (check (eq (handler-case (let ((*read-eval* nil)) (read-from-string text)) (reader-error () :refused))
               :refused))
    (check (eql (let ((*read-eval* t)) (read-from-string text)) sb-ext:double-float-positive-infinity)))
  ;; (b) a symbol printed under one *PACKAGE* and read under another is a different symbol
  (with-scratch-package (package :use '(:common-lisp))
    (let* ((symbol (intern "FOO" package))
           (text (let ((*package* package)) (prin1-to-string symbol)))
           (back (let ((*package* (find-package :cs))) (read-from-string text))))
      (check (string= text "FOO"))
      (check (not (eq back symbol)))
      (check (eq (symbol-package back) (find-package :cs)))))
  ;; (c) not a failure: the printer escapes what the reader needs, so odd symbols come back
  (with-scratch-package (package :use '(:common-lisp))
    (let* ((odd (intern "foo bar" package))
           (text (let ((*package* package)) (prin1-to-string odd))))
      (check (string= text "|foo bar|"))
      (check (eq (let ((*package* package)) (read-from-string text)) odd))))
  ;; (d) not a failure: *PRINT-CASE* changes how a symbol looks, not what it is
  (check (eq (let ((*print-case* :downcase) (*package* (find-package :cs)))
               (read-from-string (prin1-to-string 'alpha)))
             'alpha)))
```

**20.8** `read-sequence` fills as much of the buffer as the stream has and returns how much, so each chunk is as long as that count (the last ones are shorter, and then empty). The model is a pure function of the text and the sizes. The cases with a size of 0 are included by the generator (sizes are 0-4).

```lisp
;;; [tested] solutions/ch20.lisp
;; 20.8
(defun read-in-chunks (stream sizes)
  "Read STREAM with READ-SEQUENCE, one chunk for each size in SIZES. Returns the list of the
strings read (each as long as the count READ-SEQUENCE returned)."
  (loop for size in sizes
        collect (let* ((buffer (make-string size))
                       (count (read-sequence buffer stream)))
                  (subseq buffer 0 count))))

(defun model-chunks (text sizes)
  "The model: successive pieces of TEXT of the given sizes, the last ones shorter or empty."
  (let ((position 0))
    (loop for size in sizes
          collect (let ((end (min (length text) (+ position size))))
                    (prog1 (subseq text position end)
                      (setf position end))))))

(deftest test-solution-20-8
  (check (equal (read-in-chunks (make-string-input-stream "abcdefg") '(3 3 3)) '("abc" "def" "g")))
  (check (equal (read-in-chunks (make-string-input-stream "abc") '(3 3)) '("abc" "")))
  (check (equal (read-in-chunks (make-string-input-stream "") '(2)) '("")))
  (check (equal (model-chunks "abcdefg" '(3 3 3)) '("abc" "def" "g")))
  (check (for-all ((case-data (lambda (rng)
                                (list (random-text rng)
                                      (loop repeat (random-below rng 5) collect (random-below rng 5))))))
           (destructuring-bind (text sizes) case-data
             (equal (read-in-chunks (make-string-input-stream text) sizes) (model-chunks text sizes))))))
```

## Chapter 21

**21.1** A tolerance relative to the larger magnitude fails near zero, where every relative difference is large, so the tolerance also serves as an absolute floor.

```lisp
;;; [tested] solutions/ch21.lisp
(in-package :cs)

;; 21.1
(defun approximately= (a b &optional (tolerance 1d-9))
  (<= (abs (- a b)) (* tolerance (max 1 (abs a) (abs b)))))

(deftest test-solution-21-1
  (check (not (= (+ 0.1d0 0.2d0) 0.3d0)))
  (check (approximately= (+ 0.1d0 0.2d0) 0.3d0))
  (check (approximately= 1d12 (+ 1d12 1d0)))
  (check (approximately= 0d0 1d-12))
  (check (not (approximately= 1d0 1.001d0))))
```

**21.2** The handler records and then muffles, so the computation continues.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.2
(defun warnings-from (function)
  (let ((messages '()))
    (handler-bind ((warning (lambda (w)
                              (push (princ-to-string w) messages)
                              (muffle-warning w))))
      (funcall function))
    (nreverse messages)))

(deftest test-solution-21-2
  (check (equal (warnings-from (lambda () (warn "one") (warn "two ~D" 2))) '("one" "two 2")))
  (check (null (warnings-from (lambda () 1))))
  ;; muffled: nothing reaches a handler further out
  (let ((escaped 0))
    (handler-bind ((warning (lambda (w) (incf escaped) (muffle-warning w))))
      (warnings-from (lambda () (warn "inner"))))
    (check (eql escaped 0))))
```

**21.3** Sorting a random list is the simplest way to get the distribution of lengths you asked for.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.3
(defun gen-sorted-list (element-generator &key (max-length 8))
  (let ((lists (gen-list element-generator :max-length max-length)))
    (lambda (rng) (sort (funcall lists rng) #'<))))

(deftest test-solution-21-3
  (let ((generator (gen-sorted-list (gen-integer 0 9))))
    (check (for-all ((list generator)) (equal list (sort (copy-list list) #'<))))
    (check (> (coverage-count generator #'null) 5))
    (check (> (coverage-count generator
                              (lambda (l) (/= (length l) (length (remove-duplicates l)))))
              50))))
```

**21.4** Each element is shrunk with the others held fixed, using the current values of those already shrunk.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.4
(defun shrink-elements (fails list)
  (let ((current (copy-list list)))
    (dotimes (i (length current) current)
      (setf (nth i current)
            (shrink-integer (lambda (n)
                              (let ((candidate (copy-list current)))
                                (setf (nth i candidate) n)
                                (funcall fails candidate)))
                            (nth i current))))))

(deftest test-solution-21-4
  (flet ((fails (l) (>= (count-if (lambda (n) (> n 10)) l) 2)))
    (let ((input (list 3 500 -7 90 12)))
      (check (equal (shrink-elements #'fails (shrink-list #'fails input)) '(11 11)))
      (check (equal input '(3 500 -7 90 12))))))
```

**21.5** It counts calls that go through the function name. Inlined calls, and calls made through a function object taken before the wrapper was installed (`#'name` saved in a variable), are invisible. A file compiler may also call a function directly from the same file, without looking up its name.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.5
(defun count-calls (name function)
  (let ((count 0)
        (original (fdefinition name)))
    (call-with-stub name
                    (lambda (&rest arguments)
                      (incf count)
                      (apply original arguments))
                    function)
    count))

(defun halve (n) (floor n 2))
(declaim (notinline halve))
(defun pack (&rest items) items)
(declaim (notinline pack))

(deftest test-solution-21-5
  (check (eql (count-calls 'halve (lambda () (halve 8) (halve (halve 8)))) 3))
  (check (eql (count-calls 'halve (lambda () nil)) 0))
  (let ((saved #'halve))
    ;; all the arguments are passed on
    (let ((result nil))
      (count-calls 'pack (lambda () (setf result (pack 1 2 3))))
      (check (equal result '(1 2 3))))
    (check (eql (count-calls 'halve (lambda () (funcall saved 8))) 0))
    (check (eq (fdefinition 'halve) saved))))
```

**21.6** For an even number of trials this takes the mean of the two middle values.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.6
(defun median-duration (thunk &key (trials 5) (clock #'get-internal-real-time))
  (let* ((durations (sort (loop repeat trials
                                collect (let ((start (funcall clock)))
                                          (setf *sink* (funcall thunk))
                                          (- (funcall clock) start)))
                          #'<))
         (middle (floor trials 2)))
    (if (oddp trials)
        (nth middle durations)
        (/ (+ (nth middle durations) (nth (1- middle) durations)) 2))))

(deftest test-solution-21-6
  (flet ((clock (ticks) (lambda () (pop ticks))))
    (check (eql (median-duration (lambda () 0) :trials 3 :clock (clock (list 0 7 10 13 20 29))) 7))
    (check (eql (median-duration (lambda () 0) :trials 4
                                 :clock (clock (list 0 7 10 13 20 29 30 31)))
                5))))
```

**21.7** Every mutant is a well-formed program, and comments and strings are never touched, so none is invalid for syntax and none is wasted on a comment. It loses the text: after reading, the original layout and comments are gone, and faults that are not operator swaps cannot be expressed. This walker also treats every occurrence of the symbol as an operator, so a *variable* named `and` or `+` would be swapped too.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.7
(defparameter *operator-swaps*
  '((< . <=) (<= . <) (> . >=) (>= . >) (+ . -) (- . +) (and . or) (or . and)))

(defun operator-mutants (form)
  (cond ((symbolp form)
         (let ((swap (assoc form *operator-swaps*)))
           (if swap (list (cdr swap)) '())))
        ((atom form) '())
        ((eq (first form) 'quote) '())
        (t (append (mapcar (lambda (head) (cons head (rest form)))
                           (operator-mutants (car form)))
                   (mapcar (lambda (tail) (cons (car form) tail))
                           (operator-mutants-in-tail (cdr form)))))))

(defun operator-mutants-in-tail (tail)
  "Mutants of the elements of a list tail; the tail itself is never read as a form."
  (if (consp tail)
      (append (mapcar (lambda (head) (cons head (rest tail))) (operator-mutants (car tail)))
              (mapcar (lambda (rest) (cons (car tail) rest)) (operator-mutants-in-tail (cdr tail))))
      '()))

(deftest test-solution-21-7
  (check (equal (operator-mutants '(< a b)) '((<= a b))))
  (check (equal (operator-mutants '(and (> x 0) (< x 9)))
                '((or (> x 0) (< x 9)) (and (>= x 0) (< x 9)) (and (> x 0) (<= x 9)))))
  (check (null (operator-mutants '(list '+ 'and "a < b" 3))))
  ;; an argument list that happens to begin with QUOTE's name is still walked
  (check (equal (operator-mutants '(f quote (+ 1 2))) '((f quote (- 1 2))))))
```

**21.8** With blocks of half the list, then a quarter, and so on down to one, large irrelevant regions go in one call. The last pass, with blocks of one, makes the result 1-minimal by the argument of Theorem 1, because it restarts until no single deletion fails. This is a simplified relative of Zeller and Hildebrandt's *ddmin*, not that algorithm.

```lisp
;;; [tested] solutions/ch21.lisp
;; 21.8
(defun delete-block (start size list)
  (append (subseq list 0 start) (nthcdr (min (length list) (+ start size)) list)))

(defun shrink-chunks (fails list)
  (let ((size (max 1 (floor (length list) 2))))
    (loop
      (let ((smaller (loop for start below (length list) by size
                           for candidate = (delete-block start size list)
                           when (funcall fails candidate) return (list candidate))))
        (cond (smaller (setf list (first smaller)))
              ((= size 1) (return list))
              (t (setf size (floor size 2))))))))

(deftest test-solution-21-8
  (let* ((input (loop for i below 200 collect i))
         (calls 0))
    (flet ((fails (l) (incf calls) (and (member 17 l) (member 150 l) t)))
      (check (equal (shrink-chunks #'fails input) '(17 150)))
      (let ((with-chunks calls))
        (setf calls 0)
        (check (equal (shrink-list #'fails input) '(17 150)))
        (check (< (* 5 with-chunks) calls)))))
  (check (equal (shrink-chunks (lambda (l) (declare (ignore l)) t) '(1 2 3)) '()))
  ;; no block of two can go, but a single element can: the last pass must use blocks of one
  (check (eql (length (shrink-chunks (lambda (l) (>= (length l) 3)) '(1 2 3 4))) 3))
  ;; the failing list can be the empty one only if FAILS says so
  (check (equal (shrink-chunks (lambda (l) (and l t)) '(1 2 3)) '(3))))
```

## Chapter 22

**22.1** One filter over the entries.

```lisp
;;; [tested] solutions/ch22.lisp
(in-package :cs)

;; 22.1
(defun direct-dependents (graph name)
  (loop for (file . dependencies) in graph
        when (member name dependencies :test #'equal) collect file))

(deftest test-solution-22-1
  (let ((graph '(("a") ("b" "a") ("c" "b") ("d" "a" "c"))))
    (check (equal (direct-dependents graph "a") '("b" "d")))
    (check (equal (direct-dependents graph "c") '("d")))
    (check (null (direct-dependents graph "d")))))
```

**22.2** Each file depends on all earlier ones, so a change to the *k*-th of *n* (counting from 1) affects it and every later file: *n − k + 1* files.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.2
(defun serial-graph (names)
  (loop for name in names
        for i from 0
        collect (cons name (subseq names 0 i))))

(deftest test-solution-22-2
  (let ((graph (serial-graph '("a" "b" "c" "d"))))
    (check (equal (third graph) '("c" "a" "b")))
    (check (equal (affected-components graph "b") '("b" "c" "d")))
    (check (equal (affected-components graph "a") '("a" "b" "c" "d")))))
```

**22.3** A depth-first search that keeps the current path. Meeting a name already on the path closes a cycle. A name searched without success is remembered, so it is not searched again.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.3
(defun find-cycle (graph)
  (let ((done '()))
    (labels ((visit (name path)
               (cond ((member name path :test #'equal)
                      (let ((from (position name (reverse path) :test #'equal)))
                        (return-from find-cycle (subseq (reverse path) from))))
                     ((member name done :test #'equal) nil)
                     (t (dolist (next (rest (assoc name graph :test #'equal)))
                          (visit next (cons name path)))
                        (push name done)))))
      (dolist (entry graph nil)
        (visit (first entry) '())))))

(deftest test-solution-22-3
  (check (null (find-cycle '(("a") ("b" "a") ("c" "a" "b")))))
  (check (equal (find-cycle '(("x" "a") ("a" "b") ("b" "c") ("c" "a"))) '("a" "b" "c")))
  (check (equal (find-cycle '(("a" "a"))) '("a")))
  ;; agreement with dependency-order on random graphs that may have cycles
  (check (for-all ((graph (lambda (rng)
                            (loop for i below 4
                                  collect (cons i (loop for j below 4
                                                        when (< (random-below rng 5) 1)
                                                          collect j))))))
           (eq (not (find-cycle graph))
               (eq (condition-signaled 'dependency-cycle
                                       (lambda () (dependency-order graph)))
                   :none)))))
```

**22.4** The level of a component is one more than the highest level among its dependencies.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.4
(defun build-levels (graph)
  (let ((levels (make-hash-table :test 'equal))
        (top -1))
    (dolist (name (dependency-order graph))
      (let ((level (1+ (reduce #'max (rest (assoc name graph :test #'equal))
                               :key (lambda (d) (gethash d levels))
                               :initial-value -1))))
        (setf (gethash name levels) level
              top (max top level))))
    (loop for level from 0 to top
          collect (loop for (name) in graph
                        when (= (gethash name levels) level) collect name))))

(deftest test-solution-22-4
  (check (equal (build-levels '(("u" "m") ("o" "p") ("m" "p") ("p")))
                '(("p") ("o" "m") ("u"))))
  (check (equal (build-levels '(("a") ("b" "a") ("c" "a" "b"))) '(("a") ("b") ("c"))))
  (check (null (build-levels '()))))
```

**22.5** An arrow from *c* to *d* is redundant if another dependency of *c* reaches *d*. Removing it leaves every "affected" set unchanged, because the longer path carries the same change, so it is harmless for rebuilding in this model. It does cost documentation: the file really does use `d`, and if the middle file later stops depending on `d`, the need is silently lost.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.5
(defun all-dependencies (graph name)
  "Everything NAME depends on, directly or indirectly (GRAPH without cycles)."
  (let ((direct (rest (assoc name graph :test #'equal))))
    (remove-duplicates
     (append direct (loop for d in direct append (all-dependencies graph d)))
     :test #'equal)))

(defun redundant-arrows (graph)
  (loop for (name . direct) in graph
        append (loop for d in direct
                     when (some (lambda (other)
                                  (member d (all-dependencies graph other) :test #'equal))
                                direct)
                       collect (list name d))))

(deftest test-solution-22-5
  (check (equal (redundant-arrows '(("p") ("m" "p") ("u" "p" "m"))) '(("u" "p"))))
  (check (null (redundant-arrows '(("p") ("m" "p") ("u" "m")))))
  (check (for-all ((graph (gen-dependency-graph :size 5)))
           (let* ((redundant (redundant-arrows graph))
                  (reduced (loop for (name . direct) in graph
                                 collect (cons name (remove-if
                                                     (lambda (d)
                                                       (member (list name d) redundant :test #'equal))
                                                     direct)))))
             (loop for (name) in graph
                   always (null (set-exclusive-or (affected-components graph name)
                                                  (affected-components reduced name)
                                                  :test #'equal)))))))
```

**22.6** A reference is covered if it is among all the dependencies, not only the direct ones. A file referring to itself needs no declaration.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.6
(defun undeclared-uses (graph uses)
  "USES is a list of (file referred-file...). Returns (file missing...) for each problem."
  (loop for (file . referred) in uses
        for missing = (remove-if (lambda (r)
                                   (or (equal r file)
                                       (member r (all-dependencies graph file) :test #'equal)))
                                 referred)
        when missing collect (cons file missing)))

(deftest test-solution-22-6
  (let ((graph '(("p") ("m" "p") ("u" "m") ("o"))))
    (check (null (undeclared-uses graph '(("u" "m" "p" "u") ("m" "p")))))
    (check (equal (undeclared-uses graph '(("o" "m") ("u" "o" "m"))) '(("o" "m") ("u" "o"))))))
```

**22.7** The model rebuilds a file if its source is strictly newer than its output, or if something it depends on was rebuilt.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.7
(defun stale-components (graph source-times output-times)
  "The files a date-comparing tool rebuilds. The times are association lists."
  (let ((result '()))
    (dolist (name (dependency-order graph) (nreverse result))
      (when (or (> (cdr (assoc name source-times :test #'equal))
                   (cdr (assoc name output-times :test #'equal)))
                (intersection (rest (assoc name graph :test #'equal)) result :test #'equal))
        (push name result)))))

(deftest test-solution-22-7
  (let ((declared '(("mac") ("use" "mac")))
        (undeclared '(("mac") ("use")))
        (outputs '(("mac" . 100) ("use" . 100))))
    (flet ((rebuilt (graph mac-time)
             (stale-components graph (list (cons "mac" mac-time) (cons "use" 50)) outputs)))
      (check (equal (rebuilt declared 110) '("mac" "use")))
      (check (equal (rebuilt undeclared 110) '("mac")))      ; use is stale
      (check (null (rebuilt declared 100)))                  ; same second
      (check (null (rebuilt declared 0))))))                 ; older copy
```

**22.8** Three set differences.

```lisp
;;; [tested] solutions/ch22.lisp
;; 22.8
(defun manifest-problems (manifest existing)
  (list :twice (remove-duplicates
                (loop for (file . later) on manifest
                      when (member file later :test #'string=) collect file)
                :test #'string=)
        :missing (remove-if (lambda (f) (member f existing :test #'string=))
                            (remove-duplicates manifest :test #'string=))
        :unlisted (remove-if (lambda (f) (member f manifest :test #'string=)) existing)))

(deftest test-solution-22-8
  (check (equal (manifest-problems '("a" "b" "a" "a" "c") '("a" "c" "d"))
                '(:twice ("a") :missing ("b") :unlisted ("d"))))
  (check (equal (manifest-problems '("a") '("a")) '(:twice nil :missing nil :unlisted nil)))
  (check (equal (getf (manifest-problems '("z" "z") '()) :missing) '("z"))))
```

## Chapter 23

**23.1** A setf function. Both directions need at least two elements.

```lisp
;;; [tested] solutions/ch23.lisp
(in-package :cs)

;; 23.1
(defun second-from-end (list)
  (first (last list 2)))

(defun (setf second-from-end) (new list)
  (assert (rest list) () "~S has fewer than two elements" list)
  (setf (first (last list 2)) new))

(deftest test-solution-23-1
  (let ((l (list 1 2 3)))
    (check (eql (second-from-end l) 2))
    (incf (second-from-end l) 10)
    (check (equal l '(1 12 3))))
  (check (signals error (setf (second-from-end (list 1)) 0))))
```

**23.2** `define-modify-macro` needs only the function's name.

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.2
(define-modify-macro togglef () not)

(deftest test-solution-23-2
  (let ((v (vector nil t))
        (i -1))
    (togglef (aref v (incf i)))
    (check (equalp v #(t t)))
    (check (eql i 0))))
```

**23.3** Bind the item first, then the temporaries.

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.3
(defmacro my-push (item place &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (held)
      `(let* ((,held ,item)
              ,@(mapcar #'list temporaries forms)
              (,(first stores) (cons ,held ,reader)))
         ,writer))))

(deftest test-solution-23-3
  (let ((v (vector '() '())))
    (setf *ch17-trace* '())
    (check (equal (my-push (ch17-note :item 'x) (aref v (ch17-note :index 1))) '(x)))
    (check (equalp v #(() (x))))
    (check (equal (reverse *ch17-trace*) '(:item :index))))
  ;; the item is evaluated before the place is READ
  (let ((l (list 1)))
    (my-push (progn (setf l (list 9)) 2) l)
    (check (equal l '(2 9)))))
```

**23.4** Read once into a temporary, store the rest, return the first element.

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.4
(defmacro my-pop (place &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (old)
      `(let* (,@(mapcar #'list temporaries forms)
              (,old ,reader)
              (,(first stores) (cdr ,old)))
         ,writer
         (car ,old)))))

(deftest test-solution-23-4
  (let ((v (vector (list 1 2)))
        (i -1))
    (check (eql (my-pop (aref v (incf i))) 1))
    (check (equalp v #((2))))
    (check (eql i 0)))
  (let ((l '()))
    (check (null (my-pop l)))
    (check (null l))))
```

**23.5** The new number goes into the inner place, so an expander is needed. For an old value of zero there is no sign to keep, and the result is positive.

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.5
(defun magnitude (x) (abs x))

(define-setf-expander magnitude (place &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (new)
      (values temporaries forms (list new)
              `(let ((,(first stores) (if (minusp ,reader) (- ,new) ,new)))
                 ,writer
                 ,new)
              `(abs ,reader)))))

(deftest test-solution-23-5
  (let ((v (vector -3 4 0))
        (i -1))
    (incf (magnitude (aref v (incf i))) 10)
    (check (equalp v #(-13 4 0)))
    (check (eql i 0))
    (setf (magnitude (aref v 1)) 7
          (magnitude (aref v 2)) 2)
    (check (equalp v #(-13 7 2)))))
```

**23.6** The macro is named `with-saved-value` here. `unwind-protect` around the body; the temporaries keep the restore from re-evaluating anything.

My first attempt had the lambda list `((place &environment environment) &body body)`. That is **not allowed**: `&environment` may appear only at the top level of a macro lambda list, and loading the file signaled an error. It goes outside the nested list:

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.6
(defmacro with-saved-value ((place) &body body &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (saved)
      `(let* (,@(mapcar #'list temporaries forms)
              (,saved ,reader))
         (unwind-protect (progn ,@body)
           (let ((,(first stores) ,saved))
             ,writer))))))

(deftest test-solution-23-6
  (let ((v (vector 1 2))
        (i -1))
    (check (eql (with-saved-value ((aref v (incf i)))
                  (setf (aref v 0) 100)
                  (aref v 0))
                100))
    (check (equalp v #(1 2)))
    (check (eql i 0))
    (handler-case (with-saved-value ((aref v 1))
                    (setf (aref v 1) 50)
                    (error "leave"))
      (simple-error () nil))
    (check (equalp v #(1 2)))))
```

**23.7** Collect every temporary and every new value first, then store.

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.7
(defmacro my-psetf (&rest pairs &environment environment)
  (let ((bindings '())
        (writes '()))
    (loop for (place value) on pairs by #'cddr
          do (multiple-value-bind (temporaries forms stores writer)
                 (get-setf-expansion place environment)
               (setf bindings (append bindings
                                      (mapcar #'list temporaries forms)
                                      (list (list (first stores) value))))
               (push writer writes)))
    `(let* ,bindings ,@(nreverse writes) nil)))

(deftest test-solution-23-7
  (let ((a 1) (b 2))
    (check (null (my-psetf a b b a)))
    (check (equal (list a b) '(2 1))))
  ;; this macro's choice for a repeated place: the stores run left to right
  (let ((a 0))
    (my-psetf a 1 a 2)
    (check (eql a 2)))
  (let ((v (vector 10 20))
        (i 0))
    (my-psetf i 1 (aref v i) (aref v 1))
    ;; the subform I of the second place was evaluated after the NEW VALUE 1 was computed
    ;; but before I was assigned
    (check (eql i 1))
    (check (equalp v #(20 20)))))
```

**23.8** Two store variables, two values from the reader.

```lisp
;;; [tested] solutions/ch23.lisp
;; 23.8
(defun endpoints (vector)
  (values (aref vector 0) (aref vector (1- (length vector)))))

(define-setf-expander endpoints (vector-form)
  (with-gensyms (vector first last)
    (values (list vector)
            (list vector-form)
            (list first last)
            `(progn (setf (aref ,vector 0) ,first
                          (aref ,vector (1- (length ,vector))) ,last)
                    (values ,first ,last))
            `(endpoints ,vector))))

(deftest test-solution-23-8
  (let ((v (vector 1 2 3)))
    (check (equal (multiple-value-list (setf (endpoints v) (values 10 30))) '(10 30)))
    (check (equalp v #(10 2 30)))
    ;; two store variables, so UPDATE-PLACE passes both values
    (update-place (endpoints v) (lambda (first last) (values (1+ first) (1- last))))
    (check (equalp v #(11 2 29)))))
```

## Chapter 24

**24.1** The macro of the chapter already keeps the first value. The test makes the choice visible.

```lisp
;;; [tested] solutions/ch24.lisp
(in-package :cs)

;; 24.1
(deftest test-solution-24-1
  (eval '(define-constant +ch24-keep+ (list :first)))
  (eval '(define-constant +ch24-keep+ (list :second)))
  (check (equal (symbol-value '+ch24-keep+) '(:first)))
  (check (eql (eval '(define-constant +ch24-number+ 1 "documented")) '+ch24-number+))
  (check (equal (documentation '+ch24-number+ 'variable) "documented")))
```

Keeping the first value hides a change made by editing the second form. That is convenient while developing and wrong for a value that must follow its source: for those, restart the image.

**24.2** Evaluate with `eval`, in the null lexical environment: a form that names a local variable fails at expansion. A list or a symbol is quoted so that it is not evaluated again.

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.2
(defmacro compile-time-value (form)
  (let ((value (eval form)))
    (if (or (consp value) (symbolp value))
        `',value
        value)))

(deftest test-solution-24-2
  (check (eql (macroexpand-1 '(compile-time-value (* 6 7))) 42))
  (check (equal (macroexpand-1 '(compile-time-value (list 1 2))) ''(1 2)))
  (check (equal (compile-time-value (list 1 2)) '(1 2)))
  (check (eq (compile-time-value 'sym) 'sym))
  (check (equal (compile-time-value (format nil "~D" 12)) "12"))
  (check (signals unbound-variable (macroexpand-1 '(compile-time-value ch24-no-such-variable)))))
```

**24.3**

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.3
(defun starts-with (string prefix)
  (let ((n (length prefix)))
    (and (>= (length string) n)
         (string= string prefix :end1 n))))

(define-compiler-macro starts-with (&whole form string prefix)
  (if (stringp prefix)
      (let ((s (gensym "S"))
            (n (length prefix)))
        `(let ((,s ,string))
           (and (>= (length ,s) ,n)
                (string= ,s ,prefix :end1 ,n))))
      form))

(defun gen-ab-string ()
  (lambda (rng)
    (coerce (loop repeat (random-below rng 6)
                  collect (if (zerop (random-below rng 2)) #\a #\b))
            'string)))

(deftest test-solution-24-3
  (dolist (prefix '("" "a" "ab" "aba"))
    (let ((compiled (compile-quietly-for-test `(lambda (s) (starts-with s ,prefix)))))
      (check (for-all ((s (gen-ab-string)))
               (eq (and (funcall compiled s) t)
                   (and (funcall (symbol-function 'starts-with) s prefix) t))))))
  (check (not (equal (funcall (compiler-macro-function 'starts-with) '(starts-with s "ab") nil)
                     '(starts-with s "ab"))))
  ;; the string form is evaluated once, whether or not the call is rewritten
  (check (eql (evaluations-of-argument '(lambda () (starts-with (ch17-note :arg "abc") "ab"))) 1))
  (check (eql (evaluations-of-argument '(lambda () (starts-with (ch17-note :arg "abc")
                                                                 (ch17-note :prefix "ab"))))
              2)))
```

**24.4**

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.4
(defun plain-function-without-compiler-macro () 1)

(defun compiler-macro-declines-p (call &optional environment)
  (let ((expander (compiler-macro-function (first call) environment)))
    (or (null expander)
        (eq (funcall expander call environment) call))))

(deftest test-solution-24-4
  (check (not (compiler-macro-declines-p '(raise y 3))))
  (check (compiler-macro-declines-p '(raise y n)))
  (check (compiler-macro-declines-p '(raise y 5)))
  (check (compiler-macro-declines-p '(plain-function-without-compiler-macro)))
  (check (not (compiler-macro-declines-p '(starts-with s "ab"))))
  (check (compiler-macro-declines-p '(starts-with s prefix))))
```

**24.5** The macro reads the file while expanding; the fasl contains a **copy**. Nothing in the fasl records which file it came from, so neither `load` nor ASDF knows that the fasl is stale when the file changes (Chapter 22: an undeclared dependency). Declare the file as a component or rebuild.

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.5
(defmacro embed-file (path)
  (or (read-file-string path)
      (error "EMBED-FILE: there is no file ~A" path)))

(deftest test-solution-24-5
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "hello")
     (check (equal (macroexpand-1 `(embed-file ,path)) "hello"))
     (check (equal (funcall (compile-quietly-for-test `(lambda () (embed-file ,path)))) "hello"))))
  (check (signals error (macroexpand-1 '(embed-file "/tmp/cs-no-such-file-ch24"))))
  (check (search "cs-no-such-file-ch24"
                 (princ-to-string (condition-signaled 'error
                                                      (lambda () (macroexpand-1 '(embed-file "/tmp/cs-no-such-file-ch24")))))))
  #+sbcl
  (call-with-lab
   (list (cons "data.txt" "old")
         (cons "embed.lisp"
               (lines "(defmacro embed-file (path)"
                      "  (with-open-file (s path)"
                      "    (let ((text (make-string (file-length s))))"
                      "      (subseq text 0 (read-sequence text s)))))"
                      "(defun contents () (embed-file #.(concatenate 'string cl-user::*lab-directory* \"data.txt\")))")))
   (lambda (directory)
     (check (equal (lab-run directory
                            (lines "(lab-compile \"embed\")"
                                   "(with-open-file (out (concatenate 'string cl-user::*lab-directory* \"data.txt\")"
                                   "                     :direction :output :if-exists :supersede)"
                                   "  (write-string \"new\" out))"
                                   "(lab-load \"embed\")"
                                   "(emit (contents))"))
                   '("old"))))))
```

**24.6** Without the `defvar` known at compile time, the `let` binds a *lexical* variable and the called function sees the global value.

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.6
#+sbcl
(deftest test-solution-24-6
  (call-with-lab
   (list (cons "dyn.lisp"
               (lines "(defvar *dyn* 0)"
                      "(defun read-dyn () *dyn*)"
                      "(defun bind-dyn () (let ((*dyn* 5)) (read-dyn)))"
                      "(let () (defvar *dyn2* 0))"
                      "(defun read-dyn2 () *dyn2*)"
                      "(defun bind-dyn2 () (let ((*dyn2* 5)) (read-dyn2)))")))
   (lambda (directory)
     (check (equal (lab-run directory
                            (lines "(lab-compile \"dyn\")"
                                   "(lab-load \"dyn\")"
                                   "(emit (list (bind-dyn) (bind-dyn2)))"))
                   '((5 0)))))))
```

**24.7** Only `+`, `-` and `*` are folded. Anything that signals an error is left for run time, where it will signal it at the proper moment.

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.7
(defun fold-constants (form)
  (cond ((atom form) form)
        ((member (first form) '(+ - *))
         (let ((arguments (mapcar #'fold-constants (rest form))))
           (if (every #'numberp arguments)
               (handler-case (apply (first form) arguments)
                 (error () (cons (first form) arguments)))
               (cons (first form) arguments))))
        (t form)))

(defun gen-arithmetic-tree (&optional (depth 3))
  (labels ((tree (rng depth)
             (if (or (zerop depth) (< (random-below rng 4) 1))
                 (if (zerop (random-below rng 3)) 'x (random-below rng 10))
                 (list (nth (random-below rng 3) '(+ - *))
                       (tree rng (1- depth))
                       (tree rng (1- depth))
                       (tree rng (1- depth))))))
    (lambda (rng) (tree rng depth))))

(defun value-of-tree (tree x)
  (eval `(let ((x ,x)) ,tree)))

(deftest test-solution-24-7
  (check (eql (fold-constants '(+ 1 (* 2 3))) 7))
  (check (equal (fold-constants '(+ x (* 2 3))) '(+ x 6)))
  (check (equal (fold-constants '(/ 1 0)) '(/ 1 0)))
  (check (equal (fold-constants '(+ 1 (/ 1 0))) '(+ 1 (/ 1 0))))
  (check (equal (fold-constants '(* 1.0d300 1.0d300)) '(* 1.0d300 1.0d300)))
  (check (equal (fold-constants ''(+ 1 2)) ''(+ 1 2)))
  (check (for-all ((tree (gen-arithmetic-tree)))
           (let ((folded (fold-constants tree)))
             (loop for x in '(0 1 7 -3)
                   always (eql (value-of-tree tree x) (value-of-tree folded x))))))
  ;; folding does something: some trees collapse to a number
  (check (> (coverage-count (gen-arithmetic-tree) (lambda (tree) (numberp (fold-constants tree))))
            20)))
```

**24.8** After `compile-file`, equal strings are one object, in one function and in two. After `load` of source and after `compile`, they are not (and the same literal is of course `eq` to itself).

```lisp
;;; [tested] solutions/ch24.lisp
;; 24.8
#+sbcl
(deftest test-solution-24-8
  (call-with-lab
   (list (cons "strings.lisp"
               (lines "(defun s1 () \"abc\")"
                      "(defun s2 () \"abc\")"
                      "(defun pair () (list \"abc\" \"abc\"))")))
   (lambda (directory)
     (check (equal (lab-run directory
                            (lines "(lab-compile \"strings\")"
                                   "(lab-load \"strings\")"
                                   "(emit (list (eq (s1) (s2)) (eq (first (pair)) (second (pair)))))"
                                   "(lab-load-source \"strings\")"
                                   "(emit (list (eq (s1) (s2)) (eq (first (pair)) (second (pair)))))"
                                   "(let ((f (compile nil '(lambda () (list \"abc\" \"abc\"))))"
                                   "      (g (compile nil '(lambda () \"abc\")))"
                                   "      (h (compile nil '(lambda () \"abc\"))))"
                                   "  (emit (list (eq (first (funcall f)) (second (funcall f)))"
                                   "              (eq (funcall g) (funcall h))"
                                   "              (eq (funcall g) (funcall g)))))"))
                   '((t t) (nil nil) (nil nil t)))))))
```

## Chapter 25

**25.1** Two inclusion questions, and one emptiness question for the intersection. Each answer is "yes", "no" or "cannot tell".

```lisp
;;; [tested] solutions/ch25.lisp
(in-package :cs)

;; 25.1
(defun type-relation (a b)
  (flet ((sub (x y)
           (multiple-value-bind (answer certain) (subtypep x y)
             (cond ((not certain) :unknown)
                   (answer t)
                   (t nil)))))
    (let ((ab (sub a b))
          (ba (sub b a)))
      (cond ((and (eq ab t) (eq ba t)) :equivalent)
            ((eq ab t) :subtype)
            ((eq ba t) :supertype)
            ((or (eq ab :unknown) (eq ba :unknown)) :unknown)
            (t (let ((meet (sub `(and ,a ,b) nil)))
                 (cond ((eq meet t) :disjoint)
                       ((eq meet :unknown) :unknown)
                       (t :overlapping))))))))

(deftest test-solution-25-1
  (check (eq (type-relation 'integer 'fixnum) :supertype))
  (check (eq (type-relation 'fixnum 'integer) :subtype))
  (check (eq (type-relation '(integer 0 5) '(mod 6)) :equivalent))
  (check (eq (type-relation '(integer 0 5) '(integer 6 9)) :disjoint))
  (check (eq (type-relation '(integer 0 5) '(integer 3 9)) :overlapping))
  (check (eq (type-relation 'integer 'string) :disjoint))
  (check (eq (type-relation '(satisfies evenp) 'integer) :unknown))
  (check (eq (type-relation 'string 'symbol) :disjoint)))
```

**25.2** A clause is unreachable when its type is a subtype of the union of the earlier ones (for the first clause: when it is empty). The model of 25.7 gives the same answer for integer types.

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.2
(defun unreachable-clauses (types)
  (loop for type in types
        for i from 0
        when (multiple-value-bind (answer certain)
                 (subtypep type `(or ,@(subseq types 0 i)))
               (and answer certain))
          collect i))

(defun unreachable-clauses-by-model (types)
  (loop for type in types
        for i from 0
        when (null (type-intervals `(and ,type (not (or ,@(subseq types 0 i))))))
          collect i))

(deftest test-solution-25-2
  (check (equal (unreachable-clauses '(integer (integer 0 5) string (or integer string))) '(1 3)))
  (check (equal (unreachable-clauses '(integer t string)) '(2)))
  (check (equal (unreachable-clauses '(nil integer)) '(0)))
  (check (null (unreachable-clauses '(integer string symbol))))
  (let ((generator (gen-list (gen-integer-type-spec) :max-length 4)))
    (check (for-all ((specs generator))
             (equal (unreachable-clauses (mapcar #'integer-only specs))
                    (unreachable-clauses-by-model specs))))
    (check (> (coverage-count generator (lambda (specs) (unreachable-clauses-by-model specs)))
              60))))
```

**25.3** The element type is an argument; a `deftype` produces a specifier for a **fixed** set of objects, and the only way to make it depend on a test is `(satisfies name)`, which names one global one-argument function and cannot close over an element type. A function can take the element type as an argument. (A circular list never ends; this function does not detect one.)

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.3
(defun list-of-p (object element-type)
  (loop for tail = object then (cdr tail)
        while (consp tail)
        always (typep (car tail) element-type)
        finally (return (null tail))))

(deftest test-solution-25-3
  (check (list-of-p '(1 2 3) 'integer))
  (check (list-of-p '() 'integer))
  (check (not (list-of-p '(1 "a") 'integer)))
  (check (not (list-of-p '(1 2 . 3) 'integer)))
  (check (not (list-of-p 5 'integer)))
  (check (list-of-p '(1 :a) '(or integer keyword))))
```

**25.4**

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.4
(defmacro check-types (&rest specifications)
  `(progn
     ,@(loop for (variable type) in specifications
             collect `(check-type ,variable ,type))
     nil))

(deftest test-solution-25-4
  (check (equal (macroexpand-1 '(check-types (x integer) (y string)))
                '(progn (check-type x integer) (check-type y string) nil)))
  (let ((x 1) (y "a"))
    (check (null (check-types (x integer) (y string)))))
  (let ((x 1) (y (ch18-opaque 5)))
    (check (eql (type-error-datum (condition-signaled 'type-error
                                                      (lambda () (check-types (x integer) (y string)))))
                5))))
```

**25.5**

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.5
(defun gen-for-type (spec)
  (cond ((eq spec 'bit) (gen-integer 0 1))
        ((eq spec 'integer) (gen-integer -1000 1000))
        ((atom spec) (error "GEN-FOR-TYPE: unsupported type ~S" spec))
        (t (ecase (first spec)
             (integer (gen-integer (if (integerp (second spec)) (second spec) -1000)
                                   (if (integerp (third spec)) (third spec) 1000)))
             (member (let ((items (rest spec)))
                       (lambda (rng) (nth (random-below rng (length items)) items))))
             (or (let ((generators (mapcar #'gen-for-type (rest spec))))
                   (lambda (rng)
                     (funcall (nth (random-below rng (length generators)) generators) rng))))))))

(deftest test-solution-25-5
  (dolist (spec '((integer 3 7) (member :a :b :c) bit (integer * 10)
                  (or (integer 0 3) (member :a)) (or (integer 0 3) (integer 10 12))))
    (let ((generator (gen-for-type spec))
          (rng (make-rng 5)))
      (check (loop repeat 200 always (typep (funcall generator rng) spec)))))
  ;; every branch of an OR occurs
  (let ((generator (gen-for-type '(or (integer 0 3) (member :a) (integer 10 12)))))
    (check (> (coverage-count generator #'keywordp) 20))
    (check (> (coverage-count generator (lambda (x) (and (integerp x) (<= x 3)))) 20))
    (check (> (coverage-count generator (lambda (x) (and (integerp x) (>= x 10)))) 20))))
```

**25.6** `(integer-length n)` is the number of bits of `n`. The array element type that SBCL uses may be wider; the portable guarantee is that it contains the type asked for.

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.6
(defun smallest-unsigned-byte (maximum)
  (assert (>= maximum 0))
  `(unsigned-byte ,(max 1 (integer-length maximum))))

(deftest test-solution-25-6
  (check (equal (mapcar #'smallest-unsigned-byte '(0 1 2 3 4 255 256 65535))
                '((unsigned-byte 1) (unsigned-byte 1) (unsigned-byte 2) (unsigned-byte 2)
                  (unsigned-byte 3) (unsigned-byte 8) (unsigned-byte 9) (unsigned-byte 16))))
  (check (for-all ((n (gen-integer 0 100000)))
           (let ((type (smallest-unsigned-byte n)))
             (and (typep n type)
                  (or (= n 0) (not (typep n `(unsigned-byte ,(1- (second type))))))
                  (subtypep type (upgraded-array-element-type type))))))
  #+sbcl (check (equal (upgraded-array-element-type (smallest-unsigned-byte 255)) '(unsigned-byte 8)))
  #+sbcl (check (equal (upgraded-array-element-type (smallest-unsigned-byte 31)) '(unsigned-byte 7))))
```

**25.7** Run the laws on random canonical lists, and check that the function can fail, with a list that is *not* canonical.

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.7
(defun boolean-algebra-laws-hold-p (a b c)
  (flet ((u (x y) (union-intervals x y))
         (i (x y) (intersect-intervals x y))
         (n (x) (complement-intervals x)))
    (and (equal (u a b) (u b a))
         (equal (i a b) (i b a))
         (equal (u a (u b c)) (u (u a b) c))
         (equal (i a (i b c)) (i (i a b) c))
         (equal (i a (u b c)) (u (i a b) (i a c)))
         (equal (u a (i b c)) (i (u a b) (u a c)))
         (equal (n (u a b)) (i (n a) (n b)))
         (equal (n (i a b)) (u (n a) (n b)))
         (equal (u a (n a)) *all-integers*)
         (null (i a (n a)))
         (equal (u a a) a)
         (equal (i a a) a)
         (equal (u a nil) a)
         (equal (i a *all-integers*) a))))

(deftest test-solution-25-7
  (let ((generator (gen-integer-type-spec)))
    (check (for-all ((x generator) (y generator) (z generator))
             (boolean-algebra-laws-hold-p (type-intervals x) (type-intervals y) (type-intervals z)))))
  ;; the laws assume canonical lists: an unsorted list is detected
  (check (not (boolean-algebra-laws-hold-p '((5 . 6) (1 . 2) (3 . 4)) nil nil))))
```

**25.8** `subtypep` recognizes that a type is a subtype of itself without looking at the predicate, so asking about a `satisfies` type against itself says nothing about whether the predicate is ever true. And asking whether such a type is a subtype of `nil` (is it empty?) gets "cannot tell".

```lisp
;;; [tested] solutions/ch25.lisp
;; 25.8
(defun ch25-never-true (object)
  (declare (ignore object))
  nil)

(deftest test-solution-25-8
  ;; a predicate that is never true, yet "(satisfies p)" is a subtype of itself
  #+sbcl (check (equal (subtype-answer '(satisfies ch25-never-true) '(satisfies ch25-never-true))
                       '(t t)))
  (check (not (typep 1 '(satisfies ch25-never-true))))
  ;; the question that matters, "is it empty?", cannot be answered
  (check (equal (subtype-answer '(satisfies ch25-never-true) nil) '(nil nil))))
```

## Chapter 26

**26.1** The four loops and what each does. (a) `for i from 1 to 3 collect ...` evaluates its body three times, then `finally` once: the value is `(1 2 3)`. (b) `until` is tested *before* the accumulation clause on each pass, so the pass for `x = 2` ends the loop and `collect` is not run for it: the value is `(1)` after two tests. (c) `repeat 2` allows two passes; `for i = (note :i 0) then (1+ i)` evaluates its first form only on the first pass, so the trace has one `:i`; the sum is 0 + 1 = 1. (d) `thereis` returns `2` from the loop on the second element; the epilogue is skipped, so `:fin` is never recorded.

```lisp
;;; [tested] solutions/ch26.lisp
(in-package :cs)

;; 26.1 Predict the value and the trace, then let both loops confirm it.
(deftest test-solution-26-1
  (both-loops ((1 2 3)) (:body :body :body :fin)
              for i from 1 to 3 collect (ml-note :body i) finally (ml-note :fin))
  ;; UNTIL is tested before each body, and ends the loop, but FINALLY still runs
  (both-loops ((1)) (:until :until)
              for x in '(1 2 3) until (ml-note :until (> x 1)) collect x)
  ;; REPEAT stops after two iterations; the THEN form is evaluated only once
  (both-loops (1) (:i)
              repeat 2 for i = (ml-note :i 0) then (1+ i) sum i)
  ;; THEREIS returns from the loop, and FINALLY is skipped
  (both-loops (2) (:t :t)
              for x in '(1 2) thereis (ml-note :t (and (> x 1) x)) finally (ml-note :fin)))
```

**26.2** `~#[` selects a clause by the *number of arguments that remain*: clause 0 for none, 1 for one, 2 for two, and the `~:;` clause for more. For three or more, `~@{~A~#[~; and ~:;, ~]~}` prints each item followed by a separator chosen by how many arguments are left *after* it: none left, nothing; one left, " and "; more, ", ". The subset has no `~#[`, and says so (the last check) instead of guessing.

```lisp
;;; [tested] solutions/ch26.lisp
;; 26.2 "none", "1", "1 and 2", "1, 2 and 3": the control string uses ~#[ ... ~], which selects by the
;; NUMBER OF REMAINING ARGUMENTS and which the subset does not have.
(defparameter *english-list-control*
  "~#[none~;~A~;~A and ~A~:;~@{~A~#[~; and ~:;, ~]~}~]")

(defun english-list (items)
  (apply #'format nil *english-list-control* items))

(deftest test-solution-26-2
  (check (string= (english-list '()) "none"))
  (check (string= (english-list '(1)) "1"))
  (check (string= (english-list '(1 2)) "1 and 2"))
  (check (string= (english-list '(1 2 3)) "1, 2 and 3"))
  (check (string= (english-list '(1 2 3 4 5)) "1, 2, 3, 4 and 5"))
  ;; the subset refuses ~#[ rather than guessing what it means
  (check (handler-case (progn (mf-parse *english-list-control*) nil)
           (mini-format-syntax-error () t))))
```

**26.3** The parser already returns everything needed; `ml-walk-clauses` visits the clauses inside conditionals too, which is why the conditional in the second example is counted and its `sum` and `count` are found.

```lisp
;;; [tested] solutions/ch26.lisp
;; 26.3 A profile of a loop, from the parsed clauses.
(defun ex26-loop-profile (tokens)
  (multiple-value-bind (name clauses) (ml-parse tokens)
    (let ((drivers 0) (conditionals 0) (kinds '()) (stops '()))
      (ml-walk-clauses
       (lambda (clause)
         (case (first clause)
           ((:repeat :for-in :for-equals :for-then :for-arith) (incf drivers))
           (:cond (incf conditionals))
           (:acc (pushnew (second clause) kinds))
           ((:while :until :always :never :thereis) (pushnew (first clause) stops))))
       clauses)
      (list :named name :drivers drivers :conditionals conditionals
            :accumulation (sort kinds #'string<) :stops (sort stops #'string<)))))

(deftest test-solution-26-3
  (check (equal (ex26-loop-profile '(for x in l collect x))
                '(:named nil :drivers 1 :conditionals 0 :accumulation (:collect) :stops ())))
  (check (equal (ex26-loop-profile '(named n for x in l for i from 0 when (oddp i) sum x
                                     else count x into c until (> i 9)))
                '(:named n :drivers 2 :conditionals 1 :accumulation (:count :sum)
                  :stops (:until)))))
```

**26.4** The tree makes this a small recursion: each block directive counts itself and walks its clauses. Note that `~^` and `~%` are counted as ordinary directives, and that text between directives is a string and is skipped.

```lisp
;;; [tested] solutions/ch26.lisp
;; 26.4 Count the directives of a control string, inside blocks too.
(defun ex26-count-directives (control)
  (let ((counts '()))
    (labels ((bump (key)
               (let ((entry (assoc key counts)))
                 (if entry
                     (incf (cdr entry))
                     (push (cons key 1) counts))))
             (walk (nodes)
               (dolist (node nodes)
                 (unless (stringp node)
                   (ecase (first node)
                     (:simple (bump (second node)))
                     (:iterate (bump #\{) (walk (fourth node)))
                     (:select (bump #\[) (mapc #'walk (fourth node)))
                     (:case (bump #\() (walk (fourth node))))))))
      (walk (mf-parse control)))
    (sort counts #'char< :key #'car)))

(deftest test-solution-26-4
  (check (equal (ex26-count-directives "") '()))
  (check (equal (ex26-count-directives "~A and ~A")
                '((#\A . 2))))
  (check (equal (ex26-count-directives "~{~A~^, ~}~%~[x~;~D~]")
                '((#\% . 1) (#\A . 1) (#\D . 1) (#\[ . 1) (#\^ . 1) (#\{ . 1)))))
```

**26.5** Only two shapes are translated, and the function returns `nil` otherwise: that is honest, and the tests check that the unsupported shapes (a range driver, two accumulations) are refused. The equivalence test runs the translation and the original on the same inputs, with the trace, which is how Chapter 16 tested macros against the standard ones.

```lisp
;;; [tested] solutions/ch26.lisp
;; 26.5 From a simple loop to DOLIST (or to a PUSH loop), or NIL for anything else.
(defun ex26-loop-to-dolist (tokens)
  (destructuring-bind (&optional for var in list verb &rest more) tokens
    (when (and (ml-word-p for "FOR") (symbolp var) (ml-word-p in "IN"))
      (cond ((and (ml-word-p verb "DO") more (every #'consp more))
             `(progn (dolist (,var ,list) ,@more) nil))
            ((and (ml-word-p verb "COLLECT") (= (length more) 1))
             (let ((acc (gensym "ACC")))
               `(let ((,acc '()))
                  (dolist (,var ,list) (push ,(first more) ,acc))
                  (nreverse ,acc))))))))

(deftest test-solution-26-5
  (check (null (ex26-loop-to-dolist '(for x from 1 to 3 do (print x)))))
  (check (null (ex26-loop-to-dolist '(for x in l collect x sum x))))
  (dolist (tokens '((for x in (list 1 2 3) collect (* x x))
                    (for x in nil collect x)
                    (for x in '(a b) do (push x trace) (push x trace))))
    (let ((translation (ex26-loop-to-dolist tokens)))
      (check (consp translation))
      (check (equal (with-ml-trace (let ((trace '())) (eval `(let ((trace '())) ,translation))))
                    (with-ml-trace (let ((trace '())) (eval `(let ((trace '())) (loop ,@tokens))))))))))
```

**26.6** The rules are the Boolean identities: `(:not (:not x))` is `x`; nested `:and` flatten; duplicates and the identity element drop out; the absorbing element wins (`(:or)` in an `:and` makes it false). The proof obligation is **semantic**, so it is a truth-table check over *every* expression up to depth 2 (more than 500 of them) and every one of the four feature sets, plus idempotence and that the result is never larger.

```lisp
;;; [tested] solutions/ch26.lisp
;; 26.6 Simplify feature expressions, and prove the simplifier right by truth tables.
(defun simplify-feature (expression)
  (if (atom expression)
      expression
      (let ((arguments (mapcar #'simplify-feature (rest expression))))
        (ecase (first expression)
          (:not (let ((x (first arguments)))
                  (cond ((equal x '(:and)) '(:or))
                        ((equal x '(:or)) '(:and))
                        ((and (consp x) (eq (first x) :not)) (second x))
                        (t (list :not x)))))
          ((:and :or)
           (let* ((operator (first expression))
                  (identity (if (eq operator :and) '(:and) '(:or)))
                  (absorbing (if (eq operator :and) '(:or) '(:and)))
                  (flat (loop for a in arguments
                              append (if (and (consp a) (eq (first a) operator)) (rest a) (list a))))
                  (unique (remove-duplicates (remove identity flat :test #'equal)
                                             :test #'equal :from-end t)))
             (cond ((member absorbing unique :test #'equal) absorbing)
                   ((null unique) identity)
                   ((null (rest unique)) (first unique))
                   (t (cons operator unique)))))))))

(defun all-feature-expressions (depth names)
  (let ((level (append names '((:and) (:or)))))
    (dotimes (i depth level)
      (setf level
            (remove-duplicates
             (append level
                     (loop for x in level collect (list :not x))
                     (loop for x in level
                           append (loop for y in level
                                        append (list (list :and x y) (list :or x y)))))
             :test #'equal)))))

(defun expression-size (e) (if (atom e) 1 (1+ (reduce #'+ (mapcar #'expression-size (rest e))))))

(deftest test-solution-26-6
  (check (eq (simplify-feature '(:not (:not :a))) :a))
  (check (equal (simplify-feature '(:and :a (:and :b :a))) '(:and :a :b)))
  (check (equal (simplify-feature '(:or :a (:and))) '(:and)))
  (check (equal (simplify-feature '(:and :a (:or))) '(:or)))
  (let* ((names '(:a :b)) (expressions (all-feature-expressions 2 names))
         (feature-sets '(() (:a) (:b) (:a :b))))
    (check (> (length expressions) 500))
    (check (every (lambda (e)
                    (let ((s (simplify-feature e)))
                      (and (<= (expression-size s) (expression-size e))
                           (every (lambda (fs) (eq (feature-true-p e fs) (feature-true-p s fs)))
                                  feature-sets))))
                  expressions))
    ;; and it is idempotent
    (check (every (lambda (e) (equal (simplify-feature e) (simplify-feature (simplify-feature e))))
                  expressions))))
```

**26.7** Each pass of `~{~^a~}` writes `a` and takes **no argument**, because `~^` only tests whether arguments remain. The list is never shorter, so by Proposition 2 the iteration never ends. A count ends it: `~3{~^a~}` runs three passes whatever the list holds. The subset detects the unbounded case by its own definition of progress and signals `mini-format-runtime-error`; with a count it does not, because the count bounds the loop.

```lisp
;;; [tested] solutions/ch26.lisp
;; 26.7 Why ~{~^a~} never ends, and what ends it.
(deftest test-solution-26-7
  ;; Each pass takes no argument, so the list is never shorter; ~^ only ends the iteration when
  ;; no arguments remain. A count limit ends it (SBCL), and the subset signals an error instead of
  ;; running for ever when nothing limits it.
  (check (string= (format nil "~3{~^a~}" '(1 2 3 4)) "aaa"))
  (check (string= (mini-format nil "~3{~^a~}" '(1 2 3 4)) "aaa"))
  (check (eq (handler-case (mini-format nil "~{~^a~}" '(1)) (mini-format-runtime-error () :stopped))
             :stopped)))
```

**26.8** *(no code)* `loop`: a **macro** if the new clause needs syntax, because the extension must be parsed and checked when the form is expanded; the realistic route is a macro that wraps `loop` or another iteration library, since the grammar is closed. `format`: a **function**, called through `~/name/`, at run time, plus `formatter` (a macro) if the control string is constant and you want compile-time errors. `#+`: a **reader macro** in a *local* readtable, in the read-time phase, or, if the choice can wait until expansion, a macro like `feature-case`, which must read every branch. In each case the phase of the extension is the phase of the language it extends, which is why the table of 26.16 comes first.

## Part II Capstone

None of these solutions is run code: they are decisions and sketches, and they say so where a claim would need a test.

**C.1** Adding `toggle` (a macro that negates a place) changes: `src/places.lisp` (the macro, written with `define-modify-macro` or `get-setf-expansion`, with a docstring that says what it evaluates and returns); `src/package.lisp` (one more export); `t/tests.lisp` (a test with a place whose subform has a side effect, to show it is evaluated once, and one with a hash-table place); `t/contract.lisp` (one more entry in `*documented-api*`); the contract table in the book; a mutant or two in `tools/mutants/kit.sexp`; the version, to **1.1.0**, because a name was added and nothing else changed.

**C.2** (a) `memoize` evicting entries: **minor** if it is optional (an option such as `:size`), **major** if it changes results people relied on, because a cached value can now be recomputed. (b) `compose` signalling an error for a non-function argument: the table says it returns a function; a call that used to fail later now fails earlier. That is arguably a **patch**, but a program that passed a symbol naming a function (which `funcall` accepts) would break, so treat it as **major** unless symbols are accepted. (c) Renaming `with-gensyms`: **major**. (d) `when-let` with several bindings, if the one-binding form still works: **minor**.

**C.3** Write `(defun f (it) (aif (find 3 '(1 2 3)) (list it) nil))`. Inside `aif`'s `then` branch the symbol `it` is the one **the macro binds**, not the function's parameter: the expansion's `let` shadows the parameter, so the body sees `3`, not what was passed. A reader who sees `it` as a parameter has no way to know. This is the argument for `if-let`, whose binding the caller names.

**C.4** Two mutants, run with `tools/kit-mutate.lisp` (the file and texts are the ones to type): in `features.lisp`, `(= (length expression) 2)` to `(>= (length expression) 2)`; in `conditions.lisp`, `(decf remaining)` to `(decf remaining 2)`. Before running, the reasoning is: the second changes how many retries happen, and the tests count calls, so it is detected; the first only matters for a `not` with *two* operands, and the original test used only the zero-operand `(not)`, so it should survive. **Both predictions were right when I ran them**: the first mutant survived (the real gap, closed by adding `(not a b)` to the malformed cases and the mutant to `tools/mutants/kit.sexp`), the second was killed.

**C.5** In SBCL one would guard the cache with a mutex from `sb-thread` (`sb-thread:with-mutex`), or use a hash table created with `:synchronized t`, an SBCL extension. That ties the kit to SBCL, so the portable way is a small compatibility layer chosen at read time with `#+sbcl` and a `#-sbcl` branch that either signals an error or documents the limit (the technique of Chapter 26), kept in one file, with a test for each branch that exists. None of this was written or run here.

## Chapter 27

**27.1** Move one unit at a time from b to a. Each pass is four instructions, then the final test and `:halt`: **4b + 2** steps.

```lisp
;;; [tested] solutions/ch27.lisp
(in-package :cs)

(deftest test-solution-27-1
  (dotimes (b 30)
    (multiple-value-bind (register steps)
        (ram-run '(top (:jump-zero b end) (:add a 1) (:sub b 1) (:jump top) end (:halt))
                 (list (cons 'a 5) (cons 'b b)))
      (check (= (funcall register 'a) (+ 5 b)))
      (check (= steps (+ (* 4 b) 2))))))
```

**27.2** If the output is NIL, KEY is not a member; otherwise the output is an integer i with 0 ≤ i < length and element i equal to KEY. Both directions matter: without the first clause, always returning NIL is "correct".

**27.3 and 27.4** The test `a < b` is not an instruction, but `b − a` under truncated subtraction is zero exactly when a ≥ b. So copy b into t, subtract a, and continue while t = 0. The invariant at `top` is q·b + a = A with a ≥ 0. Each pass subtracts b from a and adds 1 to q, preserving it; on exit a < b, so q = ⌊A/b⌋. With b = 0, t is always 0, so the loop never exits and only the fuel stops it: termination needed the precondition b > 0.

```lisp
;;; [tested] solutions/ch27.lisp
(defparameter *ram-divide*
  '((:set q 0)
    top (:set v b)
    (:sub v a)
    (:jump-zero v take)
    (:halt)
    take (:sub a b)
    (:add q 1)
    (:jump top)))

(deftest test-solution-27-3
  (dotimes (a 40)
    (loop for b from 1 to 9
          do (multiple-value-bind (register steps status)
                 (ram-run *ram-divide* (list (cons 'a a) (cons 'b b)))
               (declare (ignore steps))
               (check (eq status :halted))
               (check (= (funcall register 'q) (floor a b))))))
  (check (eq (nth-value 2 (ram-run *ram-divide* '((a . 3) (b . 0)) :fuel 500))
             :out-of-fuel)))
```

**27.5** The computable total functions are countable (each has a program), so they can be listed. The diagonal of that list differs from each, so it is not among them, hence **not computable**: the list exists mathematically but no program can produce it. The contradiction needed for uncountability would require d to be in the class, and it is not. Deciding which programs are total is the obstacle.

## Chapter 28

**28.1** Invariant: m is the maximum of v[0..i). Variant: n − i. The precondition n ≥ 1 makes initiation possible.

```lisp
;;; [tested] solutions/ch28.lisp
(in-package :cs)

(defun verified-maximum (v)
  (assert (plusp (length v)))
  (let ((m (aref v 0))
        (i 1))
    (verified-while (:invariant (= m (reduce #'max v :end i))
                     :variant (- (length v) i))
        (< i (length v))
      (setf m (max m (aref v i)))
      (incf i))
    m))

(deftest test-solution-28-1
  (let ((*check-invariants* t))
    (dolist (list (all-lists '(-1 0 7) 4))
      (when list
        (check (= (verified-maximum (coerce list 'vector)) (reduce #'max list)))))))
```

**28.2** Invariant: gcd(a, b) = gcd(a₀, b₀) with a, b ≥ 0, preserved because a common divisor of a and b is exactly a common divisor of b and a mod b. Exit: b = 0, so gcd(a, 0) = a. Variant: b, since 0 ≤ a mod b < b.

**28.3** The obligation fails at a state with s ≤ 55 and i < 10 whose successor has s + i + 1 > 55. Ordering states by i then s, the first is i = 0, s = 55, an unreachable state.

```lisp
;;; [tested] solutions/ch28.lisp
(deftest test-solution-28-3
  (multiple-value-bind (verdict state)
      (check-inductive
       :states (loop for i from 0 to 10 append (loop for s from 0 to 55 collect (cons i s)))
       :initial-p (lambda (x) (equal x '(0 . 0)))
       :guard (lambda (x) (< (car x) 10))
       :step (lambda (x) (cons (1+ (car x)) (+ (cdr x) (car x) 1)))
       :invariant (lambda (x) (<= (cdr x) 55))
       :post (constantly t))
    (check (eq verdict :preservation))
    (check (equal state '(0 . 55)))))
```

**28.4** `before` would be the *same* conses as `after`. After mutation both show the new value, so a decreasing variant looks unchanged and raises a false violation. Copying takes the snapshot.

**28.5** The initial states are reachable, and a successor of a reachable state is reachable, so both obligations hold by definition. But describing the reachable set in a form you can reason about is the whole difficulty; for unbounded programs no algorithm computes it in general.

## Chapter 29

**29.1** c = 4, n₀ = 10, since 3n + 10 ≤ 4n exactly when n ≥ 10.

**29.2** 2^{n+1} = 2·2ⁿ, so yes with c = 2. For 2^{2n} = 2ⁿ·2ⁿ, a bound c·2ⁿ would require 2ⁿ ≤ c for all large n, which is false. So no.

**29.3** The values are 1, 2, 4, …, 2^k ≤ n, so ⌊log₂ n⌋ + 1 passes for n ≥ 1, which is `(integer-length n)`, and that also gives 0 for n = 0.

```lisp
;;; [tested] solutions/ch29.lisp
(in-package :cs)

(deftest test-solution-29-3
  (loop for n from 0 to 3000
        do (check (= (loop for i = 1 then (* 2 i) while (<= i n) count t)
                     (integer-length n)))))
```

**29.4** The k-th append (k from 0) copies the k elements already there (`append` copies every argument but the last), so the total is 0 + 1 + … + (n−1) = n(n−1)/2 = Θ(n²). Consing onto the front and calling `nreverse` once is Θ(n).

**29.5** Upper: log₂(n!) = Σ log₂ i ≤ n log₂ n. Lower: the ⌈n/2⌉ terms with i ≥ n/2 are each at least log₂(n/2), so the sum is at least (n/2)·(log₂ n − 1), which is at least (n/4)·log₂ n once n ≥ 4.

## Chapter 30

**30.1** q·(n+1)/2 + (1−q)·n.

**30.2** Element i (from 0) updates the maximum exactly when it is the largest of the first i+1, with probability 1/(i+1); summing gives Hₙ.

```lisp
;;; [tested] solutions/ch30.lisp
(in-package :cs)

(defun maximum-updates (list)
  (let ((best nil)
        (count 0))
    (dolist (x list count)
      (when (or (null best) (> x best))
        (setf best x)
        (incf count)))))

(deftest test-solution-30-2
  (loop for n from 1 to 7
        do (check (= (nth-value 1 (cost-summary #'maximum-updates
                                                (all-orderings (iota-list n))))
                     (harmonic-number n)))))
```

**30.3** For example, the uniform distribution over arrays with at most n inversions, or simply the point distribution on the sorted input: the cost is inversions plus at most n − 1.

**30.4** Every level must have an extreme pivot: the first element of each remaining sublist is its minimum or maximum. With k ≥ 2 values left there are two choices, and the order among the rest is again free, giving 2^{n−1} orders.

```lisp
;;; [tested] solutions/ch30.lisp
(deftest test-solution-30-4
  (loop for n from 1 to 7
        do (check (= (count (binomial n 2) (all-orderings (iota-list n))
                            :key #'quicksort-comparisons)
                     (expt 2 (1- n))))))
```

## Chapter 31

**31.1** a = 4, b = 2: with d = 1, 4 > 2, so Θ(n²). With d = 3, 4 < 8, so Θ(n³).

**31.2** T(n) = 2(1 + … + n) = n(n+1).

```lisp
;;; [tested] solutions/ch31.lisp
(in-package :cs)

(deftest test-solution-31-2
  (let ((table (tabulate-recurrence 500 (lambda (table n)
                                          (+ (aref table (1- n)) (* 2 n))))))
    (loop for n from 0 to 500
          do (check (= (aref table n) (* n (1+ n)))))))
```

**31.3** Every full level sums to n. The shallowest leaf is at depth about log₃ n and the deepest about log_{3/2} n, so the total is between n·log₃ n and roughly n·log_{3/2} n: both Θ(n log n).

**31.4** Let L = ⌈log₂ n⌉ and F(n) = nL − 2^L + 1; F(1) = 0. For n ≥ 2 the halves p = ⌊n/2⌋ and q = ⌈n/2⌉ have ⌈log₂ q⌉ = L − 1. Either ⌈log₂ p⌉ = L − 1 too, or p = 2^{L−2} and q = p + 1. In the first case F(p) + F(q) + n − 1 = n(L−1) − 2^L + 2 + n − 1 = F(n). In the second, F(p) = p(L−2) − p + 1 = p(L−1) − 2p + 1, which equals p(L−1) − 2^{L−1} + 1 because 2p = 2^{L−1}, so it is the same expression as in the first case. ∎

## Chapter 32

**32.1** Charge 2 per push: one pays for the push, one stays on the item to pay for its removal. Pop-k then costs nothing further. Credit is never negative.

**32.2** Resizes happen when the size is 0, 8, 16, …, n − 8, moving that many: 8·(0 + 1 + … + (n/8 − 1)) = n(n−8)/16.

```lisp
;;; [tested] solutions/ch32.lisp
(in-package :cs)

(defun constant-growth-moves (n step)
  (let ((table (make-dtable)))
    (loop for i from 0 below n
          sum (let ((moved (if (= i (dtable-capacity table))
                               (dtable-resize table (+ i step))
                               0)))
                (setf (svref (dtable-store table) i) i)
                (incf (dtable-size table))
                moved))))

(deftest test-solution-32-2
  (loop for n from 8 to 800 by 8
        do (check (= (constant-growth-moves n 8) (/ (* n (- n 8)) 16)))))
```

**32.3** Φ = the number of 1 bits. An increment that clears t ones and sets one bit costs t+1 and changes Φ by 1 − t, so ĉ = 2. (If the counter overflows, ĉ = 0.)

**32.4** Count up to 2^{k−1} − 1 (binary 0111…1, with k bits), which costs fewer than 2^k flips. Then alternate increment and decrement: every operation flips k bits. Over a long alternation the average cost per operation approaches k, and k can be chosen as large as we like.

## Chapter 33

**33.1** n/k, by the geometric-trials rule with p = k/n (k > 0).

**33.2** 2^−k ≤ 10^−6 needs k = 20, since 2^20 = 1 048 576.

**33.3** Keep the i-th element (from 1) with probability 1/i. Element i survives with probability (1/i)·Π_{j=i+1}^{n} (j−1)/j = 1/n. The test below computes these probabilities exactly.

```lisp
;;; [tested] solutions/ch33.lisp
(in-package :cs)

(defun reservoir-one (list rng)
  (let ((chosen nil))
    (loop for x in list
          for i from 1
          when (zerop (random-below rng i)) do (setf chosen x))
    chosen))

(deftest test-solution-33-3
  (loop for n from 1 to 30
        do (loop for i from 1 to n
                 do (check (= (* (/ 1 i) (loop with p = 1
                                               for j from (1+ i) to n
                                               do (setf p (* p (/ (1- j) j)))
                                               finally (return p)))
                              (/ 1 n)))))
  (let ((rng (make-rng 5)))
    (dotimes (trial 50)
      (check (member (reservoir-one '(a b c) rng) '(a b c))))))
```

**33.4** Run it for at most 4T steps and give up otherwise. By Markov, Pr[time ≥ 4T] ≤ 1/4. Failure is detectable, so k independent attempts all fail with probability at most 4^−k.

## Chapter 34

**34.1** A ternary tree of height h has at most 3^h leaves, so h ≥ ⌈log₃ n⌉.

**34.2** Let the answer interleave: a₁ < b₁ < a₂ < b₂ < … . Each adjacent pair in the output comes from different lists, so it must be compared directly, or their order could be swapped without changing any other answer. There are 2n − 1 such pairs.

```lisp
;;; [tested] solutions/ch34.lisp
(in-package :cs)

(defun merge-count (a b)
  (let ((count 0))
    (loop while (and a b)
          do (incf count)
             (if (< (first a) (first b)) (pop a) (pop b)))
    count))

(deftest test-solution-34-2
  (loop for n from 1 to 100
        do (check (= (merge-count (loop for i below n collect (* 2 i))
                                  (loop for i below n collect (1+ (* 2 i))))
                     (1- (* 2 n))))))
```

**34.3** A binary tree with L leaves has average leaf depth at least log₂L, a consequence of the convexity of the logarithm. With L = n! the average is at least log₂ n!.

**34.4** Play a knockout tournament: n − 1 comparisons. The second largest lost only to the champion, who played at most ⌈log₂n⌉ matches; the maximum of those opponents takes ⌈log₂n⌉ − 1 more.

## Chapter 35

**35.1** (1 1 1 1 1000000): the median is 1 and the mean about 200 000.

**35.2** There is no fixed k: log T = n·log 2 is not linear in log n, so the slope depends on which sizes were measured and keeps rising.

**35.3** The answer approaches 3 from above, since C(2n,3)/C(n,3) exceeds 8 and tends to it.

```lisp
;;; [tested] solutions/ch35.lisp
(in-package :cs)

(defun doubling-exponent (cost n)
  (log (/ (funcall cost (* 2 n)) (float (funcall cost n) 1d0)) 2))

(deftest test-solution-35-3
  (check (< 3 (doubling-exponent #'count-triples 100) 31/10))
  (check (> (doubling-exponent #'count-triples 20) (doubling-exponent #'count-triples 100))))
```

## Chapter 36

**36.1** ⌈1000/8⌉ = 125.

**36.2** When block b is requested, the C blocks used since its last use are the other C blocks of the cycle, so b is exactly the one that was evicted.

```lisp
;;; [tested] solutions/ch36.lisp
(in-package :cs)

(deftest test-solution-36-2
  (let ((cycle (lambda (blocks)
                 (lambda (visit)
                   (dotimes (round 10)
                     (dotimes (b blocks) (funcall visit (* 8 b))))))))
    (check (= (cache-misses (funcall cycle 17)) 170))
    (check (= (cache-misses (funcall cycle 16)) 16))))
```

**36.3** Split the longer dimension in half until the piece is small. No parameter mentions L or C.

```lisp
;;; [tested] solutions/ch36.lisp
(defun oblivious-transpose-trace (n)
  (lambda (visit)
    (labels ((walk (top left height width)
               (cond ((and (<= height 2) (<= width 2))
                      (loop for i from top below (+ top height)
                            do (loop for j from left below (+ left width)
                                     do (funcall visit (+ (* i n) j))
                                        (funcall visit (+ (* n n) (* j n) i)))))
                     ((>= height width)
                      (let ((half (floor height 2)))
                        (walk top left half width)
                        (walk (+ top half) left (- height half) width)))
                     (t
                      (let ((half (floor width 2)))
                        (walk top left height half)
                        (walk top (+ left half) height (- width half)))))))
      (walk 0 0 n n))))

(deftest test-solution-36-3
  (check (= (cache-misses (oblivious-transpose-trace 64) :lines 32) 1024))
  (check (< (cache-misses (oblivious-transpose-trace 64))
            (cache-misses (transpose-trace 64 64)))))
```

## Part III Capstone

**A.1** Keep the previous value in a lexical variable that the macro introduces around the body, one per checkpoint, and call `variant-decreases-p` on each later visit. The difficulty is knowing when to reset it: a checkpoint in an inner loop starts afresh on every entry, and the macro cannot see that entry. `verified-while`, which owns its loop, avoids the problem and is the simpler design.

**A.2**

```lisp
;;; [tested] solutions/cap3.lisp
(in-package :cs)

(define-algorithm contract-sort (input)
  (:ensures (v) (and (ordered-p (coerce v 'list))
                     (permutation-of-p (coerce v 'list) input)))
  (:cost (binomial (length input) 2))
  (let ((v (coerce input 'vector)))
    (when (eq v input) (setf v (copy-seq v)))
    (loop for i from 1 below (length v)
          do (let ((x (aref v i))
                   (j i))
               (loop while (and (> j 0) (progn (tick) (> (aref v (1- j)) x)))
                     do (setf (aref v j) (aref v (1- j)))
                        (decf j))
               (setf (aref v j) x)))
    v))

(deftest test-solution-capstone
  (dolist (input (all-orderings (iota-list 6)))
    (multiple-value-bind (v cost) (contract-sort-traced input)
      (check (equal (coerce v 'list) (iota-list 6)))
      (check (= cost (insertion-sort-comparisons input))))))
```

## Chapter 37

**37.1** A new queue is empty. Removing from an empty queue reports emptiness. If a queue is empty, add x then remove yields x and an empty queue. If q is not empty, removing after adding x yields the same element as removing from q, and leaves what that removal leaves, with x added.

**37.2**

```lisp
;;; [tested] solutions/ch37.lisp
(in-package :cs)

(defun make-clearing-set-subject ()
  "Wrong: :REMOVE empties the whole set."
  (let ((items '()))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:add (pushnew x items) nil)
          (:remove (setf items '()) nil)
          (:member (and (member x items) t))
          (:size (length items)))))))

(deftest test-solution-37-2
  (flet ((fails-p (operations)
           (first-disagreement operations #'make-clearing-set-subject #'set-model-step '())))
    (let ((small (shrink-operations
                  (random-operations (make-rng 2) 300 '(:add :remove :member :size) 4)
                  #'fails-p)))
      (check (fails-p small))
      (check (= (length small) 3)))))
```

**37.3** A representation can behave correctly on every sequence up to length k and differ on the next, for example one that fails when it first holds k+1 elements. Equivalence over all sequences needs an argument such as induction.

## Chapter 38

**38.1** All 1000.

**38.2** Keep d of length n+1. Adding x to [i, j) is `d[i] += x`, `d[j] −= x`. The values are the running sums of d.

**38.3** Let best-ending-here be e_k = max(a_k, e_{k−1} + a_k): a block ending at k is either a_k alone or extends a block ending at k−1. The answer is the largest e_k.

```lisp
;;; [tested] solutions/ch38.lisp
(in-package :cs)

(defun max-block-sum (list)
  (loop for x in list
        for here = x then (max x (+ here x))
        maximize here))

(deftest test-solution-38-3
  (let ((rng (make-rng 41)))
    (dotimes (trial 200)
      (let ((list (loop repeat (1+ (random-below rng 12))
                        collect (- (random-below rng 21) 10))))
        (check (= (max-block-sum list)
                  (loop for tail on list
                        maximize (loop for x in tail
                                       sum x into s
                                       maximize s))))))))
```

## Chapter 39

**39.1** The predecessor's link must change and cannot be reached from the cell. For a non-last cell one can copy the successor into it; the last has none.

**39.2 and 39.3**

```lisp
;;; [tested] solutions/ch39.lisp
(in-package :cs)

(defun relink-merge (a b)
  (let* ((head (list nil))
         (tail head))
    (loop while (and a b)
          do (if (< (first b) (first a))          ; ties come from A: stable
                 (setf (cdr tail) b b (cdr b))
                 (setf (cdr tail) a a (cdr a)))
             (setf tail (cdr tail)))
    (setf (cdr tail) (or a b))
    (cdr head)))

(defun middle-tail (list)
  "The tail of LIST starting at index floor(n/2)."
  (loop with slow = list
        for fast = list then (cddr fast)
        while (and fast (cdr fast))
        do (setf slow (cdr slow))
        finally (return slow)))

(deftest test-solutions-39
  (check (equal (relink-merge (list 1 4 6) (list 2 3 7 8)) '(1 2 3 4 6 7 8)))
  (check (equal (relink-merge '() (list 1)) '(1)))
  (loop for n to 20
        do (let ((list (iota-list n)))
             (check (eq (middle-tail list) (nthcdr (floor n 2) list))))))
```

## Chapter 40

**40.1 and 40.2** Each entry of the minimum stack stores the minimum of itself and everything below it.

```lisp
;;; [tested] solutions/ch40.lisp
(in-package :cs)

(defun evaluate-postfix (tokens)
  (let ((stack '()))
    (dolist (token tokens)
      (if (numberp token)
          (push token stack)
          (let ((b (pop stack))
                (a (pop stack)))
            (assert (and a b))
            (push (ecase token (+ (+ a b)) (- (- a b)) (* (* a b))) stack))))
    (assert (= (length stack) 1))
    (first stack)))

(defun min-push (x stack)
  (cons (cons x (if stack (min x (cdr (first stack))) x)) stack))

(deftest test-solutions-40
  (check (= (evaluate-postfix '(2 3 4 * + 5 -)) 9))
  (check (handler-case (progn (evaluate-postfix '(1 +)) nil) (error () t)))
  (let ((stack '())
        (values '(5 7 3 9 1)))
    (loop for x in values
          for n from 1
          do (setf stack (min-push x stack))
             (check (= (cdr (first stack)) (reduce #'min (subseq values 0 n)))))
    (check (= (cdr (second stack)) 3))))
```

**40.3** Use the idea of 40.2 on both stacks: each entry records the maximum at or below it. The queue's maximum is the larger of the two tops. Transferring the in-stack to the out-stack recomputes the records, and each element is transferred once, so operations are O(1) amortized.

## Chapter 41

**41.1** All have home 2: slots 2, 3 and 4.

**41.2**

```lisp
;;; [tested] solutions/ch41.lisp
(in-package :cs)

(deftest test-solution-41-2
  (let ((table (make-probe-table :hash (constantly 0))))
    (probe-put table 'a 1)
    (probe-put table 'b 2)
    ;; The wrong way: just empty the home slot.
    (setf (svref (probe-table-slots table) 0) nil)
    (check (not (nth-value 1 (probe-get table 'b))))))

(defun birthday-threshold (m)
  "Least n for which n uniform keys in M slots collide with probability over 1/2."
  (loop with distinct = 1
        for n from 1
        do (setf distinct (* distinct (/ (- m (1- n)) m)))
        when (< distinct 1/2) return n))

(deftest test-solution-41-3
  (check (= (birthday-threshold 365) 23)))
```

**41.3** 23, by the second function above: it multiplies the exact probabilities of no collision.

## Chapter 42

**42.1, 42.2 and 42.3** For 42.2, `(logand (1- s) set)` steps down through the subsets. For 42.3, binary search the long vector for each element of the short one: O(m log n).

```lisp
;;; [tested] solutions/ch42.lisp
(in-package :cs)

(defun sorted-subset-p (a b)
  (null (sorted-difference a b)))

(defun all-subset-masks (set)
  (loop with out = '()
        for s = set then (logand (1- s) set)
        do (push s out)
        until (zerop s)
        finally (return out)))

(defun gallop-intersection (small large)
  (loop for x across small
        when (binary-search large x) collect x))

(deftest test-solutions-42
  (check (sorted-subset-p '(2 4) '(1 2 3 4)))
  (check (not (sorted-subset-p '(2 5) '(1 2 3 4))))
  (let ((masks (all-subset-masks #b10110)))
    (check (= (length masks) 8))
    (check (= (length (remove-duplicates masks)) 8))
    (check (every (lambda (m) (zerop (logandc2 m #b10110))) masks)))
  (check (equal (gallop-intersection (vector 3 500 999)
                                     (coerce (loop for i below 1000 by 3 collect i) 'vector))
                '(3 999))))
```

## Chapter 43

**43.1** Indices ⌊n/2⌋ to n−1.

**43.2 and 43.3** For the median keep the lower half in a max-heap and the upper in a min-heap, with sizes differing by at most one.

```lisp
;;; [tested] solutions/ch43.lisp
(in-package :cs)

(defun k-largest (list k)
  "The K largest elements, largest first."
  (let ((heap (make-bheap #'<)))
    (dolist (x list)
      (bheap-push heap x)
      (when (> (bheap-size heap) k)
        (bheap-pop heap)))
    (let ((out '()))
      (loop while (plusp (bheap-size heap))
            do (push (bheap-pop heap) out))
      out)))

(defun running-medians (list)
  "The lower median after each element."
  (let ((low (make-bheap #'>))
        (high (make-bheap #'<)))
    (loop for x in list
          do (if (or (zerop (bheap-size low)) (<= x (bheap-peek low)))
                 (bheap-push low x)
                 (bheap-push high x))
             (cond ((> (bheap-size low) (1+ (bheap-size high)))
                    (bheap-push high (bheap-pop low)))
                   ((> (bheap-size high) (bheap-size low))
                    (bheap-push low (bheap-pop high))))
          collect (bheap-peek low))))

(deftest test-solutions-43
  (let ((rng (make-rng 9)))
    (dotimes (trial 100)
      (let ((list (loop repeat (1+ (random-below rng 30)) collect (random-below rng 20))))
        (check (equal (k-largest list 4)
                      (subseq (sort (copy-list list) #'>) 0 (min 4 (length list)))))
        (check (equal (running-medians list)
                      (loop for n from 1 to (length list)
                            collect (let ((s (sort (subseq list 0 n) #'<)))
                                      (nth (floor (1- n) 2) s)))))))))
```

## Chapter 44

**44.1 to 44.3** For 44.3, every shape of an n-node binary tree arises, so the count is the Catalan number C(2n,n)/(n+1) (Chapter 8).

```lisp
;;; [tested] solutions/ch44.lisp
(in-package :cs)

(defun bst-predecessor (tree value)
  (let ((best nil))
    (loop while tree
          do (if (< (bnode-key tree) value)
                 (setf best (bnode-key tree)
                       tree (bnode-right tree))
                 (setf tree (bnode-left tree))))
    best))

(defun balanced-bst (v &optional (low 0) (high (length v)))
  (when (< low high)
    (let ((mid (floor (+ low high) 2)))
      (bnode (aref v mid) (balanced-bst v low mid) (balanced-bst v (1+ mid) high)))))

(defun bst-shape (tree)
  (and tree (cons (bst-shape (bnode-left tree)) (bst-shape (bnode-right tree)))))

(deftest test-solutions-44
  (let ((tree (bst-from-list '(5 2 8 1 9))))
    (check (eql (bst-predecessor tree 5) 2))
    (check (eql (bst-predecessor tree 100) 9))
    (check (null (bst-predecessor tree 1))))
  (loop for n to 40
        do (let ((tree (balanced-bst (coerce (iota-list n) 'vector))))
             (check (= (bst-height tree) (integer-length n)))
             (check (bst-valid-p tree))))
  (loop for n from 0 to 6
        do (check (= (length (remove-duplicates
                              (mapcar (lambda (o) (bst-shape (bst-from-list o)))
                                      (all-orderings (iota-list n)))
                              :test #'equal))
                     (/ (binomial (* 2 n) n) (1+ n))))))
```

## Chapter 45

**45.1** A double rotation (left on 1, then right on 3); the root becomes 2.

**45.2**

```lisp
;;; [tested] solutions/ch45.lisp
(in-package :cs)

(defun avl-thinnest (h &optional (offset 0))
  "A sparsest AVL tree of height H with keys starting after OFFSET."
  (cond ((<= h 0) (values nil offset))
        (t (multiple-value-bind (left used) (avl-thinnest (- h 1) offset)
             (multiple-value-bind (right used2) (avl-thinnest (- h 2) (1+ used))
               (values (avl-node (1+ used) left right) used2))))))

(deftest test-solution-45-2
  (loop for h to 10
        do (multiple-value-bind (tree size) (avl-thinnest h)
             (check (avl-valid-p tree))
             (check (= (avl-depth tree) h))
             (check (= size (length (avl-keys tree)) (avl-fewest-nodes h))))))
```

**45.3** After an insertion the rotated subtree has the height it had before, so no ancestor sees a change. A deletion rotation can leave the subtree one shorter, which may unbalance the parent.

## Chapter 46

**46.1** A black 2 with two black children: the red-red repair produces a red root, which is then blackened, and the children were painted black by the repair.

**46.2**

```lisp
;;; [tested] solutions/ch46.lisp
(in-package :cs)

(deftest test-solution-46
  (let ((tree (reduce #'rb-insert '(1 2 3) :initial-value nil)))
    (check (eq (rbn-color tree) :black))
    (check (eq (rbn-color (rbn-left tree)) :black))
    (check (eq (rbn-color (rbn-right tree)) :black)))
  (check (= (loop for order in (all-orderings (iota-list 7))
                  maximize (rb-height (reduce #'rb-insert order :initial-value nil)))
            4)))
```

The maximum found by the test is 4.

**46.3** By induction on height. An empty tree has b = 0 and 0 = 2⁰ − 1 nodes. A node's children have black height at least b − 1, so the tree has at least 2(2^{b−1} − 1) + 1 = 2^b − 1 nodes.

## Chapter 47

**47.1** h ≤ 1 + log₁₀₀(500000.5) ≈ 3.85, so at most 3 levels.

**47.2 and 47.3** Sorted insertion always splits the rightmost node and never returns to the left halves, so they stay at the minimum fill.

```lisp
;;; [tested] solutions/ch47.lisp
(in-package :cs)

(defun bt-node-sizes (tree)
  (cons (length (bt-keys tree))
        (mapcan #'bt-node-sizes (bt-children tree))))

(deftest test-solution-47
  (check (= (floor (+ 1 (log (/ 1000001 2) 100))) 3))
  (let* ((tree (bt-from-list (iota-list 1000) 2))
         (sizes (bt-node-sizes tree)))
    (check (<= (bt-levels tree 2) 9))
    ;; Most nodes hold the minimum, one key.
    (check (> (count 1 sizes) (* 9/10 (length sizes))))))
```

## Chapter 48

**48.1** Four: the empty prefix, "a", "ab", "abc".

**48.2 and 48.3**

```lisp
;;; [tested] solutions/ch48.lisp
(in-package :cs)

(defun trie-common-prefix (root)
  (let ((node root)
        (chars '()))
    (loop while (and (not (trie-terminal node))
                     (= (length (trie-children node)) 1))
          do (destructuring-bind (ch . child) (first (trie-children node))
               (push ch chars)
               (setf node child)))
    (coerce (nreverse chars) 'string)))

(defun trie-match (node pattern &optional (i 0) (so-far ""))
  (if (= i (length pattern))
      (if (trie-terminal node) (list so-far) '())
      (loop for (ch . child) in (trie-children node)
            when (member (char pattern i) (list ch #\?))
              append (trie-match child pattern (1+ i)
                                 (concatenate 'string so-far (string ch))))))

(deftest test-solutions-48
  (flet ((build (&rest words)
           (reduce #'trie-insert words :initial-value (empty-trie))))
    (check (string= (trie-common-prefix (build "inter" "into" "internal")) "int"))
    (check (string= (trie-common-prefix (build "ab" "abc")) "ab"))
    (check (equal (trie-match (build "cat" "cot" "cut" "cab" "ca") "c?t")
                  '("cat" "cot" "cut")))))
```

## Chapter 49

**49.1 to 49.3** n − 1. A cycle exists exactly when some edge joins two already-connected vertices. For 49.3, keep a maximum and update it with the new root's size.

```lisp
;;; [tested] solutions/ch49.lisp
(in-package :cs)

(defun undirected-cycle-p (n edges)
  (let ((d (make-dsu n)))
    (loop for (a b) in edges
          thereis (not (dsu-union d a b)))))

(defun largest-after-each-union (n pairs)
  (let ((d (make-dsu n))
        (largest (min n 1)))
    (loop for (a b) in pairs
          do (when (dsu-union d a b)
               (setf largest (max largest (svref (dsu-size d) (dsu-find d a)))))
          collect largest)))

(deftest test-solutions-49
  (check (not (undirected-cycle-p 4 '((0 1) (1 2) (2 3)))))
  (check (undirected-cycle-p 4 '((0 1) (1 2) (2 0))))
  (check (equal (largest-after-each-union 6 '((0 1) (2 3) (3 4) (0 1) (1 4)))
                '(2 2 3 3 5))))
```

## Chapter 50

**50.1** Cells 5, 6, 8 and 16.

**50.2 and 50.3** For 50.3 each node stores (total, best prefix, best suffix, best block). The combination is associative, which is all a segment tree needs. Empty blocks count, so the answer is at least 0.

```lisp
;;; [tested] solutions/ch50.lisp
(in-package :cs)

(defun count-inversions-fenwick (permutation)
  "PERMUTATION is a list of the integers 0..n-1."
  (let ((tree (make-fenwick (length permutation))))
    (loop for x in permutation
          for seen from 0
          sum (- seen (fenwick-prefix tree (1+ x)))
          do (fenwick-add tree x 1))))

(defun block-leaf (x)
  (let ((p (max x 0)))
    (list x p p p)))

(defun block-combine (a b)
  (destructuring-bind (ta pa sa ba) a
    (destructuring-bind (tb pb sb bb) b
      (list (+ ta tb) (max pa (+ ta pb)) (max sb (+ tb sa)) (max ba bb (+ sa pb))))))

(deftest test-solutions-50
  (dolist (p (all-orderings '(0 1 2 3 4 5)))
    (check (= (count-inversions-fenwick p)
              (loop for tail on p sum (count-if (lambda (y) (< y (car tail))) (cdr tail))))))
  (let* ((values (list 2 -5 3 4 -1 2 -9 1))
         (tree (make-segtree (mapcar #'block-leaf values) #'block-combine '(0 0 0 0))))
    (check (= (fourth (segtree-query tree 0 8)) 8))
    (segtree-set tree 1 (block-leaf 5))
    (check (= (fourth (segtree-query tree 0 8)) 15))))
```

## Chapter 51

**51.1** It is an ordinary sorted list: Θ(n) search.

**51.2** Find the predecessors of low, then walk level 0.

```lisp
;;; [tested] solutions/ch51.lisp
(in-package :cs)

(defun skip-range (s low high)
  (loop for x = (svref (skip-node-next (svref (skip-predecessors s low) 0)) 0)
          then (svref (skip-node-next x) 0)
        while (and x (<= (skip-node-key x) high))
        collect (skip-node-key x)))

(deftest test-solution-51
  (let ((s (make-skip-list (make-rng 1))))
    (dolist (k '(8 3 11 5 1)) (skip-insert s k))
    (check (equal (skip-range s 3 8) '(3 5 8)))
    (check (null (skip-range s 12 20)))))
```

**51.3** Store with every link the number of level-0 steps it spans, and descend by rank, updating the spans on insertion and deletion.

## Chapter 52

**52.1** The degree sum is even, so the odd degrees must occur an even number of times.

**52.2 and 52.3** Each triangle u < v < w is counted once, at its edge (u, v).

```lisp
;;; [tested] solutions/ch52.lisp
(in-package :cs)

(defun gr-csr (adjacency)
  "(values offsets targets): neighbours of u are targets[offsets[u], offsets[u+1])."
  (let ((offsets (make-array (1+ (length adjacency)) :initial-element 0)))
    (dotimes (u (length adjacency))
      (setf (svref offsets (1+ u)) (+ (svref offsets u) (length (svref adjacency u)))))
    (values offsets (coerce (loop for l across adjacency append l) 'vector))))

(defun count-triangles (adjacency)
  (let ((masks (map 'vector #'bitset adjacency)))
    (loop for (u v) in (gr-edges adjacency)
          sum (logcount (ash (logand (svref masks u) (svref masks v)) (- (1+ v)))))))

(deftest test-solutions-52
  (multiple-value-bind (offsets targets) (gr-csr (gr-from-edges 3 '((0 1) (0 2))))
    (check (equalp offsets #(0 2 3 4)))
    (check (equalp targets #(1 2 0 0))))
  (check (= (count-triangles (gr-from-edges 4 '((0 1) (0 2) (0 3) (1 2) (1 3) (2 3)))) 4))
  (check (= (count-triangles (gr-from-edges 4 '((0 1) (1 2) (2 3) (3 0)))) 0)))
```

## Chapter 53

**53.1** 10·ln 2 ≈ 6.93, so 7.

**53.2 and 53.3** OR-ing sets exactly the bits that some item of either set would set. For 53.3, a negative update on a colliding item pulls a shared counter below another item's true count.

```lisp
;;; [tested] solutions/ch53.lisp
(in-package :cs)

(deftest test-solutions-53
  (let ((a (make-bloom 512 3))
        (b (make-bloom 512 3))
        (both (make-bloom 512 3)))
    (dotimes (i 40) (bloom-add a i) (bloom-add both i))
    (loop for i from 30 below 90 do (bloom-add b i) (bloom-add both i))
    (check (equal (bit-ior (bloom-bits a) (bloom-bits b)) (bloom-bits both))))
  (let ((sketch (make-count-min 1 1)))        ; one counter: everything collides
    (cm-add sketch 1 5)
    (cm-add sketch 2 -3)
    (check (< (cm-estimate sketch 1) 5))))
```

## Chapter 54

**54.1** Bits 1 and 2 are set below index 4, so position 2.

**54.2 and 54.3** About log₃₂(10⁶) ≈ 4 vectors.

```lisp
;;; [tested] solutions/ch54.lisp
(in-package :cs)

(defun hnode-size (node)
  (cond ((null node) 0)
        ((hleaf-p node) (length (hleaf-entries node)))
        (t (loop for child across (hbranch-children node) sum (hnode-size child)))))

(deftest test-solutions-54
  (check (= (hamt-position #b10110 4) 2))
  (let ((map (make-hamt :hash (lambda (k) (mod k 50)))))
    (dotimes (i 200) (setf map (hamt-put map i i)))
    (check (= (hnode-size (hamt-root map)) 200))))
```

## Part IV Capstone

**B.1**

```lisp
;;; [tested] solutions/cap4.lisp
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
```

**B.2** Accept `(:operation (name args) form)` and generate a `defun` whose body passes the value of the form to `check-name` before returning it.

---

## Chapter 55

**55.1** Subtract the two ends of the equal range.

**55.2** The elements not greater than the last one form a suffix that begins at the minimum, so the predicate is monotone.

**55.3** "The next element is smaller" is false while rising and true from the peak on. The last index satisfies it by convention, so it needs no probe.

**55.4** Take i elements from `a` and k − i from `b`. The right i is the first with `a[i]` ≥ `b[k−i−1]`: that predicate is monotone because `a[i]` rises and `b[k−i−1]` falls as i grows. Just before it, `a[i−1]` < `b[k−i]`, so both halves of the split are no greater than what remains. The answer is the smaller of the two next elements.

```lisp
;;; [tested] solutions/ch55.lisp
(in-package :cs)

(defun count-sorted (vector item)
  (multiple-value-bind (start end) (equal-range vector item)
    (- end start)))

(defun rotated-minimum-index (vector)
  "VECTOR is non-empty: a rotation of a strictly increasing sequence of reals."
  (let ((last (1- (length vector))))
    (partition-point (lambda (i) (<= (aref vector i) (aref vector last))) 0 last)))

(defun peak-index (vector)
  "VECTOR is non-empty: strictly increasing, then strictly decreasing."
  (partition-point (lambda (i) (> (aref vector i) (aref vector (1+ i))))
                   0 (1- (length vector))))

(defun kth-of-two (a b k)
  "The element of rank K (from 0) in the union of the sorted vectors A and B."
  (let ((n (length a))
        (m (length b)))
    (assert (< -1 k (+ n m)))
    (let* ((i (partition-point (lambda (i) (>= (aref a i) (aref b (- k i 1))))
                               (max 0 (- k m))
                               (min k n)))
           (j (- k i)))
      (cond ((= i n) (aref b j))
            ((= j m) (aref a i))
            (t (min (aref a i) (aref b j)))))))

(deftest test-solutions-55
  (check (= (count-sorted #(1 2 2 2 5) 2) 3))
  (check (= (count-sorted #(1 2 2 2 5) 3) 0))
  (loop for n from 1 to 12
        do (let ((sorted (loop for i below n collect (* 3 i))))
             (loop for shift below n
                   do (let ((v (coerce (append (nthcdr shift sorted) (subseq sorted 0 shift))
                                       'vector)))
                        (check (= (aref v (rotated-minimum-index v)) 0))))
             (loop for top below n
                   do (let ((v (coerce (loop for i below n collect (- (abs (- i top))))
                                       'vector)))
                        (check (= (peak-index v) top))))))
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 8))
                   (ys (gen-list (gen-integer 0 9) :max-length 8)))
           (let ((a (coerce (sort (copy-list xs) #'<) 'vector))
                 (b (coerce (sort (copy-list ys) #'<) 'vector))
                 (all (sort (append (copy-list xs) (copy-list ys)) #'<)))
             (loop for k from 0
                   for expected in all
                   always (= (kth-of-two a b k) expected))))))
```

---

## Chapter 56

**56.1** Each step shifts the block before the minimum right by one. Comparisons are unchanged; moves become Θ(n²) in the worst case, giving up selection sort's one advantage.

**56.2** Detach one cell at a time and splice it into a growing sorted list, after any equal keys.

**56.3** First a lemma. Let lists X and Y be such that each yⱼ, for j = 1 … m, has a partner x₍ᵣ₊ⱼ₎ ≥ yⱼ, so that r elements of X have no partner. After sorting both, the j-th smallest y is at most the (r + j)-th smallest x. *Proof:* there are r + j elements of X no larger than that x; at most r of them lack a partner, so at least j have partners, and those partners are no larger still. So at least j elements of Y are no larger than it. ∎ Now take Y to be the positions p ≡ i (mod k) that have a position p + h, and X the positions congruent to i + h. Since the vector is h-sorted, a[p] ≤ a[p + h]. k-sorting sorts X and Y separately, and by the lemma the inequality between positions h apart survives. ∎

**56.4** The answer is n − c. Find each element's rank (its final position) by sorting a copy, then count the cycles of the rank permutation.

```lisp
;;; [tested] solutions/ch56.lisp
(in-package :cs)

(defun stable-selection-sort (vector less)
  (loop for i below (1- (length vector))
        do (let ((best i))
             (loop for j from (1+ i) below (length vector)
                   when (funcall less (aref vector j) (aref vector best))
                     do (setf best j))
             (let ((x (aref vector best)))
               (replace vector vector :start1 (1+ i) :start2 i :end2 best)
               (setf (aref vector i) x))))
  vector)

(defun insertion-sort-cells (list less &key (key #'identity))
  "Stable. Destroys LIST and returns the new head, built from the same conses."
  (let ((head (list nil)))
    (loop while list
          do (let ((cell list)
                   (previous head))
               (setf list (cdr list))
               (loop while (and (cdr previous)
                                (not (funcall less (funcall key (car cell))
                                              (funcall key (cadr previous)))))
                     do (setf previous (cdr previous)))
               (setf (cdr cell) (cdr previous)
                     (cdr previous) cell)))
    (cdr head)))

(defun minimum-exchanges (vector)
  "VECTOR holds distinct reals; it is not modified."
  (let ((sorted (sort (copy-seq vector) #'<)))
    (- (length vector)
       (cycle-count (map 'vector (lambda (x) (lower-bound sorted x)) vector)))))

(deftest test-solutions-56
  (check (for-all ((keys (gen-list (gen-integer 0 3) :max-length 10)))
           (let* ((items (loop for k in keys for tag from 0 collect (cons k tag)))
                  (expected (stable-sort (copy-list items) #'< :key #'car))
                  (less (lambda (a b) (< (car a) (car b)))))
             (and (equal (coerce (stable-selection-sort (coerce items 'vector) less) 'list)
                         expected)
                  (equal (insertion-sort-cells (copy-list items) #'< :key #'car)
                         expected)))))
  ;; The very same conses, relinked.
  (let* ((list (list 3 1 2))
         (cells (list list (cdr list) (cddr list)))
         (sorted (insertion-sort-cells list #'<)))
    (check (equal sorted '(1 2 3)))
    (check (every (lambda (cell) (member cell (list sorted (cdr sorted) (cddr sorted))))
                  cells)))
  (map-permutations
   (lambda (list)
     (let ((v (coerce list 'vector)))
       (check (= (minimum-exchanges v)
                 (nth-value 1 (selection-sort-vector (copy-seq v) #'<))))))
   '(10 20 30 40 50)))
```

---

## Chapter 57

**57.1** Sort a copy of a short range with the insertion sort of Chapter 56 and copy it back. Insertion sort is stable, so the whole remains stable.

**57.2** Slot k holds a sorted run of 2^k cells or nothing. Adding a cell carries upward like adding 1 in binary. The run in a slot is **older** than the carry, so it is passed first to `merge-lists` (Chapter 13).

**57.3** After sorting both halves, count before merging: for each left element, advance a second index through the right half. It never moves back, so counting is linear.

**57.4** Take the middle element of the longer run as a pivot and find where it splits the other run (lower or upper bound, chosen to keep stability). Rotating the middle block puts the pivot in its final place, leaving two smaller merges. A rotation is three reversals, using `reverse-range` from Chapter 38.

```lisp
;;; [tested] solutions/ch57.lisp
(in-package :cs)

(defun hybrid-merge-sort (vector less cutoff)
  (let ((buffer (make-array (floor (length vector) 2))))
    (labels ((walk (start end)
               (if (<= (- end start) (max 1 cutoff))
                   (replace vector (insertion-sort-vector (subseq vector start end) less)
                            :start1 start)
                   (let ((mid (floor (+ start end) 2)))
                     (walk start mid)
                     (walk mid end)
                     (merge-adjacent vector start mid end buffer less #'identity)))))
      (walk 0 (length vector))
      vector)))

(defun counter-merge-sort (list less)
  "Stable and destructive; never asks for the length."
  (let ((slots (make-array 64 :initial-element nil)))
    (loop while list
          do (let ((carry list))
               (setf list (cdr list)
                     (cdr carry) nil)
               (loop for k from 0
                     while (svref slots k)
                     do (setf carry (merge-lists (svref slots k) carry less)
                              (svref slots k) nil)
                     finally (setf (svref slots k) carry))))
    (let ((result nil))
      (loop for run across slots           ; higher slots hold older elements
            when run do (setf result (merge-lists run result less)))
      result)))

(defun count-double-inversions (sequence)
  "Pairs i < j with a[i] > 2 a[j], for reals."
  (let* ((vector (map 'vector #'identity sequence))
         (buffer (make-array (floor (length vector) 2))))
    (labels ((walk (start end)
               (if (< (- end start) 2)
                   0
                   (let* ((mid (floor (+ start end) 2))
                          (count (+ (walk start mid) (walk mid end)))
                          (j mid))
                     (loop for i from start below mid
                           do (loop while (and (< j end)
                                               (> (aref vector i) (* 2 (aref vector j))))
                                    do (incf j))
                              (incf count (- j mid)))
                     (merge-adjacent vector start mid end buffer #'< #'identity)
                     count))))
      (walk 0 (length vector)))))

(defun merge-in-place (vector start mid end less)
  (when (and (< start mid) (< mid end))
    (let (m1 m2 past)
      (if (>= (- mid start) (- end mid))
          (progn (setf m1 (floor (+ start mid) 2))
                 (setf m2 (partition-point
                           (lambda (i) (not (funcall less (aref vector i) (aref vector m1))))
                           mid end))
                 (setf past m2))
          (progn (setf m2 (floor (+ mid end) 2))
                 (setf m1 (partition-point
                           (lambda (i) (funcall less (aref vector m2) (aref vector i)))
                           start mid))
                 (setf past (1+ m2))))
      ;; Rotate [M1,PAST) so that the part from MID comes first.
      (reverse-range vector m1 mid)
      (reverse-range vector mid past)
      (reverse-range vector m1 past)
      (let ((pivot (+ m1 (- m2 mid))))
        (merge-in-place vector start m1 pivot less)
        (merge-in-place vector (1+ pivot) past end less))))
  vector)

(deftest test-solutions-57
  (check (for-all ((keys (gen-list (gen-integer 0 5) :max-length 40))
                   (cutoff (gen-integer 0 10))
                   (split (gen-integer 0 40)))
           (let* ((items (loop for k in keys for tag from 0 collect (cons k tag)))
                  (less (lambda (a b) (< (car a) (car b))))
                  (expected (stable-sort (copy-list items) less))
                  (mid (min split (length items)))
                  (runs (concatenate 'vector
                                     (stable-sort (subseq items 0 mid) less)
                                     (stable-sort (subseq items mid) less))))
             (and (equal (coerce (hybrid-merge-sort (coerce items 'vector) less cutoff) 'list)
                         expected)
                  (equal (counter-merge-sort (copy-list items) less) expected)
                  (equal (coerce (merge-in-place runs 0 mid (length runs) less) 'list)
                         expected)))))
  (check (for-all ((xs (gen-list (gen-integer -9 9) :max-length 30)))
           (= (count-double-inversions xs)
              (loop for tail on xs
                    sum (count-if (lambda (y) (> (car tail) (* 2 y))) (cdr tail)))))))
```

---

## Chapter 58

**58.1** It is stable, because each of the three lists keeps the order in which elements arrived. It uses Θ(n) new conses at every level.

**58.2** The range processed next is the smaller one, at most half the current range. So each pending range lies under one at least half the size of the one before, and no more than log₂n can wait at once.

**58.3** The adversary still forces quadratically many comparisons: a better rule changes the constant, not the fact.

**58.4** Partition the bolts around a random nut, which also finds its bolt. Then partition the nuts around that bolt. Both sides now correspond, so recurse. This is quicksort with its pivot borrowed from the other set.

```lisp
;;; [tested] solutions/ch58.lisp
(in-package :cs)

(defun list-quicksort (list less &key (key #'identity))
  (if (null (cdr list))
      list
      (let ((p (funcall key (nth (floor (length list) 2) list)))
            (small '()) (same '()) (large '()))
        (dolist (x list)
          (let ((k (funcall key x)))
            (cond ((funcall less k p) (push x small))
                  ((funcall less p k) (push x large))
                  (t (push x same)))))
        (append (list-quicksort (nreverse small) less :key key)
                (nreverse same)
                (list-quicksort (nreverse large) less :key key)))))

(defun stack-quicksort (vector less)
  "Returns (values VECTOR greatest-stack-size)."
  (let ((stack (list (cons 0 (length vector))))
        (size 1)
        (greatest 1))
    (loop while stack
          do (destructuring-bind (start . end) (pop stack)
               (decf size)
               (loop while (> (- end start) 1)
                     do (multiple-value-bind (left-end right-start)
                            (hoare-partition vector start end
                                             (floor (+ start end) 2) less #'identity)
                          (cond ((< (- left-end start) (- end right-start))
                                 (push (cons right-start end) stack)
                                 (setf end left-end))
                                (t (push (cons start left-end) stack)
                                   (setf start right-start)))
                          (setf greatest (max greatest (incf size)))))))
    (values vector greatest)))

(defun ninther-pivot (vector start end less key)
  (let ((step (floor (- end start) 8)))
    (flet ((median (i j k) (median-index vector i j k less key)))
      (if (zerop step)
          (median-of-three-pivot vector start end less key)
          (let ((mid (floor (+ start end) 2))
                (last (1- end)))
            (median (median start (+ start step) (+ start step step))
                    (median (- mid step) mid (+ mid step))
                    (median (- last step step) (- last step) last)))))))

(defun match-nuts-and-bolts (nuts bolts)
  "Sorts the vectors NUTS and BOLTS of reals, comparing only nut with bolt."
  (let ((rng (make-rng 11)))
    (labels ((split (vector start end size)
               ;; (SIZE element) is negative, zero or positive: below, fits, above.
               (let ((low start) (i start) (high end))
                 (loop while (< i high)
                       do (let ((sign (funcall size (aref vector i))))
                            (cond ((minusp sign)
                                   (rotatef (aref vector low) (aref vector i))
                                   (incf low) (incf i))
                                  ((plusp sign)
                                   (decf high)
                                   (rotatef (aref vector i) (aref vector high)))
                                  (t (incf i)))))
                 low))
             (walk (start end)
               (when (< start end)
                 (let* ((nut (aref nuts (+ start (random-below rng (- end start)))))
                        (m (split bolts start end (lambda (bolt) (signum (- bolt nut)))))
                        (bolt (aref bolts m)))
                   (split nuts start end (lambda (n) (signum (- n bolt))))
                   (walk start m)
                   (walk (1+ m) end)))))
      (walk 0 (length nuts))))
  (values nuts bolts))

(deftest test-solutions-58
  (check (for-all ((keys (gen-list (gen-integer 0 6) :max-length 40)))
           (let ((items (loop for k in keys for tag from 0 collect (cons k tag))))
             (and (equal (list-quicksort items #'< :key #'car)
                         (stable-sort (copy-list items) #'< :key #'car))
                  (multiple-value-bind (v greatest)
                      (stack-quicksort (coerce keys 'vector) #'<)
                    (and (equalp v (coerce (sort (copy-list keys) #'<) 'vector))
                         (<= greatest (max 1 (integer-length (length keys))))))))))
  (let ((sorter (quicksort-sorter #'hoare-partition #'ninther-pivot)))
    (check (equalp (funcall sorter (shuffled-vector 500 3) #'<)
                   (coerce (loop for i below 500 collect i) 'vector)))
    (check (> (nth-value 1 (antiquicksort sorter 1000)) 50000)))
  (loop for n from 0 to 40
        do (multiple-value-bind (nuts bolts)
               (match-nuts-and-bolts (shuffled-vector n 1) (shuffled-vector n 2))
             (let ((sorted (coerce (loop for i below n collect i) 'vector)))
               (check (equalp nuts sorted))
               (check (equalp bolts sorted))))))
```

---

## Chapter 59

**59.1** Reversing the order makes the largest-first routine find the smallest, at the back; reversing the vector brings them to the front.

**59.2** A node has d children, so a level costs d comparisons (d − 1 to find the largest, one against `x`) and there are log_d n levels. The product d / ln d is smallest near d = 3.

**59.3** Break ties by original position. This needs Θ(n) extra space, losing the main attraction.

**59.4** The next largest is always a child of one already taken. Keep those candidates in a priority queue (Chapter 43): each of k steps removes one and adds at most two.

```lisp
;;; [tested] solutions/ch59.lisp
(in-package :cs)

(defun sort-smallest (vector k less)
  (sort-largest vector k (lambda (a b) (funcall less b a)))
  (nreverse vector))

(defun d-ary-heapsort (vector less d)
  (check-type d (integer 2))
  (flet ((sift (i size)
           (let ((x (aref vector i)))
             (loop for first-child = (1+ (* d i))
                   while (< first-child size)
                   do (let ((best first-child))
                        (loop for c from (1+ first-child) below (min size (+ first-child d))
                              when (funcall less (aref vector best) (aref vector c))
                                do (setf best c))
                        (unless (funcall less x (aref vector best))
                          (return))
                        (setf (aref vector i) (aref vector best)
                              i best)))
             (setf (aref vector i) x))))
    (let ((n (length vector)))
      (loop for i from (floor (- n 2) d) downto 0
            do (when (> n 1) (sift i n)))
      (loop for size from (1- n) downto 1
            do (rotatef (aref vector 0) (aref vector size))
               (sift 0 size))))
  vector)

(defun stable-heapsort (vector less &key (key #'identity))
  (let ((tagged (coerce (loop for x across vector for i from 0 collect (cons i x))
                        'vector)))
    (heapsort-vector
     tagged
     (lambda (a b)
       (let ((ka (funcall key (cdr a)))
             (kb (funcall key (cdr b))))
         (cond ((funcall less ka kb) t)
               ((funcall less kb ka) nil)
               (t (< (car a) (car b)))))))
    (map-into vector #'cdr tagged)))

(defun heap-kth-largest (vector k)
  "The K-th largest (from 1) of a max-heap of reals, which is not modified."
  (check-type k (integer 1))
  (assert (<= k (length vector)))
  (let ((candidates (make-bheap (lambda (i j) (> (aref vector i) (aref vector j)))
                                '(0))))
    (loop repeat (1- k)
          do (let ((i (bheap-pop candidates)))
               (loop for child from (1+ (* 2 i)) to (+ 2 (* 2 i))
                     when (< child (length vector))
                       do (bheap-push candidates child))))
    (aref vector (bheap-peek candidates))))

(deftest test-solutions-59
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30))
                   (k (gen-integer 0 30))
                   (d (gen-integer 2 6)))
           (let* ((sorted (sort (copy-list xs) #'<))
                  (kept (min k (length xs)))
                  (items (loop for x in xs for tag from 0 collect (cons x tag))))
             (and (equal (coerce (subseq (sort-smallest (coerce xs 'vector) k #'<) 0 kept)
                                 'list)
                         (subseq sorted 0 kept))
                  (equal (coerce (d-ary-heapsort (coerce xs 'vector) #'< d) 'list) sorted)
                  (equalp (stable-heapsort (coerce items 'vector) #'< :key #'car)
                          (coerce (stable-sort (copy-list items) #'< :key #'car) 'vector))))))
  (check (for-all ((xs (gen-list (gen-integer 0 20) :max-length 30)))
           (let ((heap (heapsort-range (coerce xs 'vector) 0 (length xs) #'< #'identity
                                       :count 0)))
             (and (equalp heap (heapsort-range (copy-seq heap) 0 (length xs)
                                               #'< #'identity :count 0))
                  (loop for k from 1
                        for expected in (sort (copy-list xs) #'>)
                        always (= (heap-kth-largest heap k) expected)))))))
```

---

## Chapter 60

**60.1** Set a bit for each value seen, then list the set bits.

**60.2** The starting positions answer it: the number of values in [a, b] is start(b + 1) − start(a).

**60.3** Sort by the **minor** key first, then by the major key. The second pass is stable, so it keeps the day order within each month.

**60.4** Each worker counts its own chunk. Assign positions key by key and, within one key, chunk by chunk: earlier chunks get earlier positions, which preserves input order. Each worker can then place its elements without touching another's positions. The simulation below runs the workers in turn.

```lisp
;;; [tested] solutions/ch60.lisp
(in-package :cs)

(defun distinct-integers (vector k)
  (let ((seen (make-array k :element-type 'bit :initial-element 0)))
    (loop for x across vector
          do (setf (sbit seen x) 1))
    (loop for x below k
          when (= (sbit seen x) 1) collect x)))

(defun make-range-counter (vector k)
  "A function of A and B (0 <= A <= B < K) counting the elements in [A, B]."
  (let ((starts (count-starts vector #'identity 0 (1- k))))
    (lambda (a b)
      (- (aref starts (1+ b)) (aref starts a)))))

(defun sort-dates (dates)
  (counting-sort (counting-sort (coerce dates 'vector) :key #'cdr :low 1 :high 31)
                 :key #'car :low 1 :high 12))

(defun chunked-counting-sort (vector k p &key (key #'identity))
  "Stable sort by keys in [0, K), counting in P chunks."
  (let* ((n (length vector))
         (bounds (loop for w to p collect (floor (* w n) p)))
         (tables (loop repeat p collect (make-array k :initial-element 0)))
         (result (make-array n))
         (position 0))
    (loop for table in tables
          for (start end) on bounds
          do (loop for i from start below end
                   do (incf (aref table (funcall key (aref vector i))))))
    ;; Turn each count into that worker's first position for that key.
    (dotimes (j k)
      (dolist (table tables)
        (let ((count (aref table j)))
          (setf (aref table j) position)
          (incf position count))))
    (loop for table in tables
          for (start end) on bounds
          do (loop for i from start below end
                   do (let* ((x (aref vector i))
                             (j (funcall key x)))
                        (setf (aref result (aref table j)) x)
                        (incf (aref table j)))))
    result))

(deftest test-solutions-60
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30))
                   (a (gen-integer 0 9))
                   (width (gen-integer 0 9))
                   (p (gen-integer 1 6)))
           (let ((v (coerce xs 'vector))
                 (b (min 9 (+ a width)))
                 (items (coerce (loop for x in xs for tag from 0 collect (cons x tag))
                                'vector)))
             (and (equal (distinct-integers v 10)
                         (sort (remove-duplicates xs) #'<))
                  (= (funcall (make-range-counter v 10) a b)
                     (count-if (lambda (x) (<= a x b)) xs))
                  (equalp (chunked-counting-sort items 10 p :key #'car)
                          (counting-sort items :key #'car))))))
  (check (equalp (sort-dates '((3 . 9) (1 . 31) (3 . 1) (12 . 2) (1 . 4)))
                 #((1 . 4) (1 . 31) (3 . 1) (3 . 9) (12 . 2)))))
```

**60.5** Each key is two digits in radix n: two counting passes.

**60.6** Pass over the positions from last to first.

**60.7** Least significant field first; each range is small and known.

**60.8** This is `three-way-partition` from Chapter 58 with the digit as the key, repeated on three parts. Only the equal part moves to the next character, and not when that "character" is the end of the string.

```lisp
;;; [tested] solutions/ch60.lisp
(in-package :cs)

(defun sort-below-square (vector)
  (let ((n (length vector)))
    (counting-sort (counting-sort vector :key (lambda (x) (mod x n)) :low 0 :high (1- n))
                   :key (lambda (x) (floor x n)) :low 0 :high (1- n))))

(defun lsd-sort-fixed-strings (vector width)
  (let ((result vector))
    (loop for position from (1- width) downto 0
          do (setf result (counting-sort result
                                         :key (lambda (s) (char-code (char s position)))
                                         :low 0 :high 255)))
    result))

(defun sort-times (times)
  (let ((result (coerce times 'vector)))
    (loop for (field limit) in (list (list #'third 59) (list #'second 59) (list #'first 23))
          do (setf result (counting-sort result :key field :low 0 :high limit)))
    result))

(defun string-quicksort (vector)
  "Sort a vector of strings in place."
  (labels ((walk (start end position)
             (when (> (- end start) 1)
               (let ((digit (lambda (s) (string-digit s position)))
                     (middle (floor (+ start end) 2)))
                 (multiple-value-bind (low high)
                     (three-way-partition vector start end middle #'< digit)
                   ;; The equal part is [LOW, HIGH); it shares this digit.
                   (let ((pivot (funcall digit (aref vector low))))
                     (walk start low position)
                     (when (plusp pivot)
                       (walk low high (1+ position)))
                     (walk high end position)))))))
    (walk 0 (length vector) 0))
  vector)

(deftest test-solutions-60-radix
  (loop for n from 1 to 30
        for v = (random-keys n (* n n) n)
        do (check (equalp (sort-below-square v) (sort (copy-seq v) #'<))))
  (let ((words (vector "cab" "abc" "bca" "aab" "abc")))
    (check (equalp (lsd-sort-fixed-strings words 3) (sort (copy-seq words) #'string<))))
  (check (equalp (sort-times '((23 0 1) (0 59 59) (23 0 0) (1 0 0)))
                 #((0 59 59) (1 0 0) (23 0 0) (23 0 1))))
  (loop for seed from 1 to 60
        for words = (random-words (mod (* 11 seed) 70) seed)
        do (check (equalp (string-quicksort (copy-seq words))
                          (sort (copy-seq words) #'string<)))))
```

**60.9** If x = u² with u uniform, then √x is uniform, so choose the bucket by √x. Sorting inside a bucket still compares the original values.

```lisp
;;; [tested] solutions/ch60.lisp
(defun sort-squares-of-uniform (vector)
  (bucket-sort vector :spread #'sqrt))

(deftest test-solutions-60-bucket
  (let ((v (map 'vector (lambda (u) (expt (/ u 100000d0) 2)) (random-keys 2000 100000 4))))
    (flet ((comparisons (spread)
             (let ((count 0))
               (check (equalp (bucket-sort v :spread spread
                                             :less (lambda (a b) (incf count) (< a b)))
                              (sort (copy-seq v) #'<)))
               count)))
      (check (equalp (sort-squares-of-uniform v) (sort (copy-seq v) #'<)))
      (check (< (comparisons #'sqrt) 2000))
      (check (> (comparisons #'identity) (* 2 (comparisons #'sqrt)))))))
```

---

## Chapter 61

**61.1** If some neighbouring pair is never compared, the two can be given values that agree with every answer in either order, so the checker cannot know the answer.

**61.2** The i-th insertion searches i + 1 gaps. The sum of the rounded-up logarithms is at most n − 1 more than the sum of the exact ones, which is log₂ n!.

**61.3** Cut the positions into blocks of k + 1. Permuting inside every block moves nothing more than k places, giving at least (k+1)!^⌊n/(k+1)⌋ different inputs. Their logarithm is Ω(n log k).

**61.4** Compare two pairs, then the two smaller items, giving a chain a < c < d with b known to be above a. Insert e into the chain of three (two comparisons), then insert b among at most three elements above a (two more).

```lisp
;;; [tested] solutions/ch61.lisp
(in-package :cs)

(defun checked-sorted-p (vector less)
  (loop for i from 1 below (length vector)
        never (funcall less (aref vector i) (aref vector (1- i)))))

(defun insert-by-search (x chain less)
  "CHAIN is a sorted list; return a new one that includes X."
  (let ((place (partition-point (lambda (i) (funcall less x (nth i chain)))
                                0 (length chain))))
    (append (subseq chain 0 place) (list x) (nthcdr place chain))))

(defun sort-five (a b c d e less)
  "A list of the five values in order, with at most seven calls of LESS."
  (when (funcall less b a) (rotatef a b))
  (when (funcall less d c) (rotatef c d))
  (when (funcall less c a)
    (rotatef a c)
    (rotatef b d))
  (let ((chain (insert-by-search e (list a c d) less)))
    ;; B is above A, so search only what follows A.
    (let ((above (member a chain)))
      (append (ldiff chain above)
              (list a)
              (insert-by-search b (rest above) less)))))

(defun count-bounded-displacements (n k)
  "Orders of 0 .. N-1 in which nothing is more than K places from home."
  (count-if (lambda (order)
              (loop for x in order
                    for i from 0
                    always (<= (abs (- x i)) k)))
            (all-orderings (loop for i below n collect i))))

(deftest test-solutions-61
  (let ((comparisons 0))
    (check (checked-sorted-p #(1 2 2 5) (lambda (a b) (incf comparisons) (< a b))))
    (check (= comparisons 3)))
  (check (not (checked-sorted-p #(1 3 2) #'<)))
  (loop for n from 1 to 200
        do (check (<= (loop for i from 1 below n sum (integer-length i))
                      (+ (ceiling-log2 (factorial n)) (1- n)))))
  (loop for n from 1 to 7
        do (dotimes (k 4)
             (check (>= (count-bounded-displacements n k)
                        (expt (factorial (1+ k)) (floor n (1+ k)))))))
  (map-permutations
   (lambda (order)
     (let ((count 0))
       (destructuring-bind (a b c d e) order
         (check (equal (sort-five a b c d e (lambda (x y) (incf count) (< x y)))
                       '(0 1 2 3 4))))
       (check (<= count 7))))
   (loop for i below 5 collect i)))
```

---

## Chapter 62

**62.1** After selecting rank k − 1, the first k positions hold the k smallest.

**62.2** Count partitions inside a pivot rule, and change rules when the budget is spent. The wasted work is O(n log n) in the worst case. A tighter budget, one that requires the range to halve every few steps, keeps it linear.

**62.3** Select by value, carrying weights: partition around a random item, add up the weight below it and equal to it, and continue on the one side that contains the half-way point.

**62.4** With groups of seven, about 5n/14 elements are certainly on each side, so the fractions are 1/7 + 5/7 < 1: linear. With groups of three they are 1/3 + 2/3 = 1, and the recurrence gives O(n log n), not linear.

```lisp
;;; [tested] solutions/ch62.lisp
(in-package :cs)

(defun k-smallest-unordered (vector k)
  "Destructive on a copy: the K smallest reals of VECTOR, in no particular order."
  (let ((v (copy-seq vector)))
    (when (< 0 k (length v))
      (quickselect v (1- k) #'<))
    (subseq v 0 (min k (length v)))))

(defun introselect (vector k less)
  (let ((budget (* 2 (integer-length (length vector)))))
    (quickselect vector k less
                 :pivot (lambda (v start end less key)
                          (if (plusp budget)
                              (progn (decf budget)
                                     (median-of-three-pivot v start end less key))
                              (median-of-medians-pivot v start end less key))))))

(defun linear-weighted-median (items)
  (let ((v (coerce items 'vector))
        (half (/ (reduce #'+ items :key #'cdr) 2))
        (rule (random-pivot-rule 13))
        (start 0)
        (end (length items))
        (before 0))                     ; weight left of START
    (loop
      (multiple-value-bind (low high)
          (three-way-partition v start end (funcall rule v start end #'< #'car) #'< #'car)
        (let* ((below (loop for i from start below low sum (cdr (aref v i))))
               (same (loop for i from low below high sum (cdr (aref v i)))))
          (cond ((>= (+ before below) half) (setf end low))
                ((>= (+ before below same) half) (return (car (aref v low))))
                (t (incf before (+ below same))
                   (setf start high))))))))

(deftest test-solutions-62
  (check (for-all ((xs (gen-non-empty-list (gen-integer 0 20) 40))
                   (r (gen-integer 0 1000)))
           (let* ((v (coerce xs 'vector))
                  (k (mod r (length xs)))
                  (sorted (sort (copy-list xs) #'<))
                  (items (loop for x in xs for i from 0 collect (cons x (1+ (mod i 5))))))
             (and (equal (sort (coerce (k-smallest-unordered v k) 'list) #'<)
                         (subseq sorted 0 k))
                  (equalp v (coerce xs 'vector))
                  (= (introselect (copy-seq v) k #'<) (nth k sorted))
                  (= (linear-weighted-median items) (weighted-median items))))))
  ;; Against the adversary the fallback keeps the cost down.
  (let ((selector (lambda (vector less) (introselect vector 999 less))))
    (multiple-value-bind (input comparisons) (antiquicksort selector 2000)
      (check (= (comparisons-used selector input) comparisons))
      (check (< comparisons (* 60 2000))))))
```

## Chapter 63

**63.1** The preorder of the mirror is the **reverse of the postorder** of the original: pre(mirror t) = k · pre(mirror R) · pre(mirror L), and by induction each part is the reversed postorder of that subtree.

**63.2** Read the keys once. Each recursive call may take the next key only if it lies between the bounds inherited from its ancestors. A key that no call can take is left over.

**63.3** Run one cursor upwards and one downwards. If the two keys add to too little, advance the ascending one; if too much, the descending one; stop when they meet.

**63.4** Visit a node when its thread is **made** (before going left), not when it is removed. A node without a left child is visited as before.

```lisp
;;; [tested] solutions/ch63.lisp
(in-package :cs)

(defun mirror-tree (tree)
  (tree-fold (lambda (key left right) (bnode key right left)) nil tree))

(defun bst-from-preorder (keys)
  (let ((rest keys))
    (labels ((build (low high)
               (and rest
                    (or (null low) (< low (first rest)))
                    (or (null high) (< (first rest) high))
                    (let* ((key (pop rest))
                           (left (build low key)))
                      (bnode key left (build key high))))))
      (prog1 (build nil nil)
        (when rest
          (error 'traversal-mismatch :reason "not a search tree preorder"))))))

(defun bst-descending-cursor (tree)
  "Like BST-CURSOR, from the largest key down; NIL when exhausted."
  (let ((stack '()))
    (labels ((descend (node)
               (loop while node
                     do (push node stack)
                        (setf node (bnode-right node)))))
      (descend tree)
      (lambda ()
        (and stack
             (let ((node (pop stack)))
               (descend (bnode-left node))
               (bnode-key node)))))))

(defun bst-pair-with-sum (tree target)
  "Two different keys adding to TARGET, smaller first, or NIL."
  (let* ((up (bst-cursor tree))
         (down (bst-descending-cursor tree))
         (low (funcall up))
         (high (funcall down)))
    (loop while (and low high (< low high))
          do (let ((sum (+ low high)))
               (cond ((< sum target) (setf low (funcall up)))
                     ((> sum target) (setf high (funcall down)))
                     (t (return (list low high))))))))

(defun map-morris-preorder (function root)
  (let ((node root)
        (reporting t))
    (labels ((visit (x)
               (when reporting (funcall function (mnode-key x))))
             (run ()
               (loop while node
                     do (let ((current node)
                              (left (mnode-left node)))
                          (if (null left)
                              (progn (setf node (mnode-right current))
                                     (visit current))
                              (let ((p left))
                                (loop while (and (mnode-right p)
                                                 (not (eq (mnode-right p) current)))
                                      do (setf p (mnode-right p)))
                                (cond ((mnode-right p)
                                       (setf (mnode-right p) nil
                                             node (mnode-right current)))
                                      (t
                                       (setf (mnode-right p) current
                                             node left)
                                       (visit current)))))))))
      (unwind-protect (run)
        (setf reporting nil)
        (run))))
  nil)

(deftest test-solutions-63
  (dolist (tree (all-small-bsts 7))
    (let ((pre (traversal-model :pre tree))
          (keys (traversal-model :in tree)))
      (check (equal (traversal-model :pre (mirror-tree tree))
                    (reverse (traversal-model :post tree))))
      (check (equalp (bst-from-preorder pre) tree))
      (let ((copy (mutable-copy tree))
            (seen '()))
        (map-morris-preorder (lambda (k) (push k seen)) copy)
        (check (equal (reverse seen) pre))
        (check (equalp copy (mutable-copy tree))))
      (loop for target from 0 to 15
            do (let ((pair (bst-pair-with-sum tree target))
                     (exists (loop for x in keys
                                   thereis (loop for y in keys
                                                 thereis (and (< x y) (= (+ x y) target))))))
                 (check (if exists
                            (and pair
                                 (< (first pair) (second pair))
                                 (= (+ (first pair) (second pair)) target)
                                 (member (first pair) keys)
                                 (member (second pair) keys))
                            (null pair)))))))
  (check (equal (mismatch-reason (lambda () (bst-from-preorder '(2 3 1))))
                "not a search tree preorder"))
  ;; Early exit from the preorder walk restores the tree too.
  (let* ((tree (bst-from-list '(5 3 8 1 4 9)))
         (copy (mutable-copy tree)))
    (catch 'stop
      (map-morris-preorder (lambda (k) (when (= k 1) (throw 'stop nil))) copy))
    (check (equalp copy (mutable-copy tree)))))
```

## Chapter 64

**64.1** Scramble each element's hash, then **add** modulo 2⁶⁴. Addition is commutative, so order is ignored, and two equal elements do not cancel. With xor they do: {a, a} hashes like the empty set.

**64.2** There are 65,536 values, so expect a collision after about √(π·65536/2) ≈ 321 strings. The pigeonhole principle guarantees one within 65,537. The names `key0`, `key1`, … below need **1,203**, far more than random codes would typically need: on similar strings FNV is not a random function, and the birthday estimate is not a promise about it.

**64.3** Find which of the two slots holds the key and empty it. Nothing else has to move, because lookups never scan.

**64.4** Each node hashes its two children. Equal hashes let a whole subtree be skipped (up to a hash collision, and FNV gives no protection against a deliberate one). One difference among 2ᵏ blocks costs the root plus two children at each of k levels: **2k + 1** comparisons.

```lisp
;;; [tested] solutions/ch64.lisp
(in-package :cs)

(defun multiset-hash (strings)
  (ldb (byte 64 0) (loop for s in strings sum (string-hash64 s))))

(defun low-bits-collision (bits)
  "Two strings whose FNV-1a hashes agree in the low BITS bits, and the number tried."
  (let ((seen (make-hash-table)))
    (loop for i from 0
          for s = (format nil "key~D" i)
          for low = (ldb (byte bits 0) (fnv-1a (ascii-octets s)))
          do (let ((other (gethash low seen)))
               (when other
                 (return (values other s (1+ i))))
               (setf (gethash low seen) s)))))

(defun cuckoo-remove (table key)
  "Remove KEY. Returns true if it was present."
  (dotimes (side 2 nil)
    (let ((i (cuckoo-index table side key))
          (vector (cuckoo-vector table side)))
      (when (eql key (svref vector i))
        (setf (svref vector i) nil)
        (decf (cuckoo-count table))
        (return t)))))

(defun merkle-tree (blocks)
  "BLOCKS is a vector of ASCII strings whose length is a power of two. A node is
(HASH LEFT RIGHT); a leaf is (HASH INDEX)."
  (assert (= 1 (logcount (length blocks))))
  (labels ((build (start end)
             (if (= (- end start) 1)
                 (list (string-hash64 (aref blocks start)) start)
                 (let* ((mid (floor (+ start end) 2))
                        (left (build start mid))
                        (right (build mid end)))
                   (list (mix64 (first left) (first right)) left right)))))
    (build 0 (length blocks))))

(defun merkle-differences (a b)
  "Returns the indices of differing blocks and the number of hash comparisons."
  (let ((found '())
        (comparisons 0))
    (labels ((walk (x y)
               (incf comparisons)
               (unless (= (first x) (first y))
                 (if (rest (rest x))
                     (progn (walk (second x) (second y))
                            (walk (third x) (third y)))
                     (push (second x) found)))))
      (walk a b))
    (values (nreverse found) comparisons)))

(deftest test-solutions-64
  (check (= (multiset-hash '("a" "b" "a")) (multiset-hash '("b" "a" "a"))))
  (check (/= (multiset-hash '("a" "a")) (multiset-hash '())))
  (check (/= (multiset-hash '("a" "a" "b")) (multiset-hash '("a" "b" "b"))))
  (multiple-value-bind (x y tried) (low-bits-collision 16)
    (check (string/= x y))
    (check (= (ldb (byte 16 0) (fnv-1a (ascii-octets x)))
              (ldb (byte 16 0) (fnv-1a (ascii-octets y)))))
    (check (= tried 1203)))
  (let ((table (make-cuckoo)))
    (dotimes (k 30) (cuckoo-add table k))
    (loop for k below 30 by 2
          do (check (cuckoo-remove table k)))
    (check (not (cuckoo-remove table 0)))
    (check (cuckoo-valid-p table))
    (check (loop for k below 30
                 always (eq (cuckoo-member-p table k) (oddp k)))))
  (let* ((blocks (coerce (loop for i below 16 collect (format nil "block ~D" i)) 'vector))
         (tree (merkle-tree blocks)))
    (multiple-value-bind (found comparisons) (merkle-differences tree (merkle-tree blocks))
      (check (and (null found) (= comparisons 1))))
    (dotimes (i 16)
      (let ((changed (copy-seq blocks)))
        (setf (aref changed i) "corrupted")
        (multiple-value-bind (found comparisons)
            (merkle-differences tree (merkle-tree changed))
          (check (equal found (list i)))
          (check (= comparisons 9)))))
    (let ((changed (copy-seq blocks)))
      (setf (aref changed 3) "x" (aref changed 12) "y")
      (check (equal (merkle-differences tree (merkle-tree changed)) '(3 12))))))
```

## Chapter 65

**65.1** Three nested loops choose the start, the end and add up the run. Extending the previous sum instead of recomputing it removes one loop. With the empty run allowed, the answer is never negative.

**65.2** Six letters take distinct digits, so try the 10·9·8·7·6·5 = 151,200 assignments. There are **7** solutions, for example 734 + 734 = 1468. (The test that T is not zero is implied: F is not zero, so TWO is at least 500. It stays because it states the puzzle.)

**65.3** The i-th Gray code is `(logxor i (ash i -1))`. Consecutive codes differ in one bit, whose value says whether to add or subtract that item.

**65.4** Find the last position whose element is smaller than its successor; swap it with the smallest larger element to its right; reverse the tail. If there is no such position, the permutation was the last one.

```lisp
;;; [tested] solutions/ch65.lisp
(in-package :cs)

(defun best-run-sum (vector)
  "The largest sum of a contiguous run; the empty run counts as 0."
  (let ((best 0))
    (dotimes (start (length vector) best)
      (let ((sum 0))
        (loop for end from start below (length vector)
              do (incf sum (aref vector end))
                 (setf best (max best sum)))))))

(defun two-two-four ()
  "All (TWO FOUR) with distinct digits, no leading zero, TWO + TWO = FOUR."
  (let ((found '())
        (digits (loop for d below 10 collect d)))
    (map-combinations
     (lambda (chosen)
       (map-permutations
        (lambda (p)
          (destructuring-bind (tee w o f u r) p
            (unless (or (zerop tee) (zerop f))
              (let ((two (+ (* 100 tee) (* 10 w) o))
                    (four (+ (* 1000 f) (* 100 o) (* 10 u) r)))
                (when (= (* 2 two) four)
                  (push (list two four) found))))))
        chosen))
     digits 6)
    (sort found #'< :key #'first)))

(defun map-gray-sums (function items)
  "Call FUNCTION with each subset's bit mask and sum, in Gray code order."
  (let ((v (coerce items 'simple-vector))
        (sum 0)
        (code 0))
    (funcall function code sum)
    (loop for i from 1 below (ash 1 (length v))
          do (let* ((next (logxor i (ash i -1)))
                    (bit (1- (integer-length (logxor code next)))))
               (if (logbitp bit next)
                   (incf sum (svref v bit))
                   (decf sum (svref v bit)))
               (setf code next)
               (funcall function code sum)))))

(defun next-lex-permutation (v)
  "Change the vector of reals V into the next permutation in lexicographic order and
return V; return NIL, leaving V alone, if V is the last one."
  (let ((i (loop for i from (- (length v) 2) downto 0
                 when (< (aref v i) (aref v (1+ i))) return i)))
    (when i
      (let ((j (loop for j from (1- (length v)) downto (1+ i)
                     when (> (aref v j) (aref v i)) return j)))
        (rotatef (aref v i) (aref v j))
        (loop for a from (1+ i)
              for b downfrom (1- (length v))
              while (< a b)
              do (rotatef (aref v a) (aref v b)))
        v))))

(defun all-lex-permutations (items)
  (let ((v (sort (coerce items 'vector) #'<)))
    (cons (coerce v 'list)
          (loop while (next-lex-permutation v)
                collect (coerce v 'list)))))

(deftest test-solutions-65
  (check (= (best-run-sum #(-2 1 -3 4 -1 2 1 -5 4)) 6))
  (check (= (best-run-sum #(-3 -1)) 0))
  (check (= (best-run-sum #()) 0))
  (check (for-all ((xs (gen-list (gen-integer -9 9) :max-length 8)))
           (= (best-run-sum (coerce xs 'vector))
              (loop for i from 0 to (length xs)
                    maximize (loop for j from i to (length xs)
                                   maximize (reduce #'+ (subseq xs i j)))))))
  (let ((solutions (two-two-four)))
    (check (= (length solutions) 7))
    (check (member '(734 1468) solutions :test #'equal)))
  (let ((masks '())
        (items '(3 -1 4 10)))
    (map-gray-sums (lambda (mask sum)
                     (push mask masks)
                     (check (= sum (loop for x in items
                                         for i from 0
                                         when (logbitp i mask) sum x))))
                   items)
    (check (equal (sort masks #'<) (loop for i below 16 collect i))))
  (check (equal (all-lex-permutations '(2 1 3))
                '((1 2 3) (1 3 2) (2 1 3) (2 3 1) (3 1 2) (3 2 1))))
  (check (equal (all-lex-permutations '(1 2 1)) '((1 1 2) (1 2 1) (2 1 1))))
  (check (= (length (all-lex-permutations '(1 2 3 4 5))) 120))
  (let ((v (vector 3 2 1)))
    (check (null (next-lex-permutation v)))
    (check (equalp v #(3 2 1)))))
```

## Chapter 66

**66.1** A majority of the whole is a majority of at least one half. Find each half's candidate and count it in the whole range: Θ(n log n).

**66.2** A skyline is a list of (x, height) points where the height changes. Merge two of them as in merge sort, remembering the current height of each, and output the larger whenever it changes.

**66.3** Cut the board into four quadrants. Put one piece at the centre so that it covers one square in each of the three quadrants without the hole. Now every quadrant is a smaller board with one square missing.

**66.4** Pad with zeros to the next power of two and cut the result back. The side can nearly double, which multiplies the work by up to 7.

```lisp
;;; [tested] solutions/ch66.lisp
(in-package :cs)

(defun majority-element (vector)
  "The element occurring more than half the time and T; or NIL and NIL."
  (labels ((walk (start end)
             (cond ((= (- end start) 1) (values (aref vector start) t))
                   (t (let ((middle (floor (+ start end) 2)))
                        (multiple-value-bind (a found-a) (walk start middle)
                          (multiple-value-bind (b found-b) (walk middle end)
                            (cond ((and found-a (major-p a start end)) (values a t))
                                  ((and found-b (major-p b start end)) (values b t))
                                  (t (values nil nil)))))))))
           (major-p (x start end)
             (> (count x vector :start start :end end) (floor (- end start) 2))))
    (if (zerop (length vector))
        (values nil nil)
        (walk 0 (length vector)))))

(defun merge-skylines (a b)
  (let ((ha 0) (hb 0) (last 0) (out '()))
    (loop while (or a b)
          do (let ((x (cond ((null a) (car (first b)))
                            ((null b) (car (first a)))
                            (t (min (car (first a)) (car (first b)))))))
               (when (and a (= (car (first a)) x))
                 (setf ha (cdr (pop a))))
               (when (and b (= (car (first b)) x))
                 (setf hb (cdr (pop b))))
               (let ((h (max ha hb)))
                 (unless (= h last)
                   (push (cons x h) out)
                   (setf last h)))))
    (nreverse out)))

(defun skyline (buildings)
  "BUILDINGS are (LEFT RIGHT HEIGHT) with LEFT < RIGHT and HEIGHT > 0."
  (cond ((null buildings) '())
        ((null (rest buildings))
         (destructuring-bind (left right height) (first buildings)
           (list (cons left height) (cons right 0))))
        (t (let ((half (floor (length buildings) 2)))
             (merge-skylines (skyline (subseq buildings 0 half))
                             (skyline (nthcdr half buildings)))))))

(defun tile-board (k hole-row hole-column)
  "A 2^K board where the hole holds 0 and each L-shaped piece has its own number."
  (let* ((n (ash 1 k))
         (board (make-array (list n n) :initial-element nil))
         (piece 0))
    (labels ((walk (top left size hr hc)        ; (HR HC) is already occupied
               (when (> size 1)
                 (let ((h (floor size 2))
                       (id (incf piece))
                       (parts '()))
                   (dolist (dr (list 0 h))
                     (dolist (dc (list 0 h))
                       (let ((r (+ top dr))
                             (c (+ left dc)))
                         (if (and (< (1- r) hr (+ r h)) (< (1- c) hc (+ c h)))
                             (push (list r c hr hc) parts)
                             ;; the square of this quadrant nearest the centre
                             (let ((mr (+ top h (if (zerop dr) -1 0)))
                                   (mc (+ left h (if (zerop dc) -1 0))))
                               (setf (aref board mr mc) id)
                               (push (list r c mr mc) parts))))))
                   (loop for (r c row column) in parts
                         do (walk r c h row column))))))
      (setf (aref board hole-row hole-column) 0)
      (walk 0 0 n hole-row hole-column))
    board))

(defun l-piece-p (cells)
  "Three cells inside a 2x2 square."
  (and (= (length cells) 3)
       (let ((rows (mapcar #'car cells))
             (columns (mapcar #'cdr cells)))
         (and (= (- (reduce #'max rows) (reduce #'min rows)) 1)
              (= (- (reduce #'max columns) (reduce #'min columns)) 1)))))

(defun strassen-any (a b)
  "STRASSEN for square matrices of any positive side, by padding with zeros."
  (let* ((n (array-dimension a 0))
         (size (ash 1 (integer-length (1- n)))))
    (flet ((pad (m)
             (let ((p (make-array (list size size) :initial-element 0)))
               (dotimes (i n p)
                 (dotimes (j n)
                   (setf (aref p i j) (aref m i j)))))))
      (matrix-block (strassen (pad a) (pad b)) 0 0 n))))

(deftest test-solutions-66
  (check (for-all ((xs (gen-list (gen-integer 0 2) :max-length 11)))
           (multiple-value-bind (m found) (majority-element (coerce xs 'vector))
             (let ((true (find-if (lambda (x) (> (count x xs) (floor (length xs) 2))) xs)))
               (if true
                   (and found (= m true))
                   (not found))))))
  (check (equal (skyline '((1 5 3) (2 7 2) (6 8 4)))
                '((1 . 3) (5 . 2) (6 . 4) (8 . 0))))
  (let ((rng (make-rng 9)))
    (dotimes (trial 200)
      (let* ((buildings (loop repeat (random-below rng 8)
                              collect (let ((left (random-below rng 20)))
                                        (list left (+ left 1 (random-below rng 8))
                                              (+ 1 (random-below rng 5))))))
             (outline (skyline buildings)))
        (check (loop for x from 0 to 30
                     always (= (loop with h = 0
                                     for (px . ph) in outline
                                     while (<= px x)
                                     do (setf h ph)
                                     finally (return h))
                               (loop for (l r h) in buildings
                                     when (and (<= l x) (< x r)) maximize h into top
                                     finally (return (or top 0))))))
        (check (loop for (p q) on outline
                     while q
                     always (and (< (car p) (car q)) (/= (cdr p) (cdr q))))))))
  (loop for k from 0 to 3
        do (let ((n (ash 1 k)))
             (dotimes (hr n)
               (dotimes (hc n)
                 (let ((board (tile-board k hr hc))
                       (cells (make-hash-table)))
                   (dotimes (r n)
                     (dotimes (c n)
                       (push (cons r c) (gethash (aref board r c) cells))))
                   (check (equal (gethash 0 cells) (list (cons hr hc))))
                   (check (null (gethash nil cells)))
                   (check (= (hash-table-count cells) (1+ (floor (1- (* n n)) 3))))
                   (check (loop for id being the hash-keys of cells using (hash-value where)
                                always (or (eql id 0) (l-piece-p where)))))))))
  (let ((rng (make-rng 13)))
    (loop for n from 1 to 7
          do (let ((a (random-matrix n rng))
                   (b (random-matrix n rng)))
               (check (equalp (strassen-any a b) (naive-matrix-product a b))))))
  ;; A side that is already a power of two must not be padded.
  (let ((*multiplications* 0))
    (strassen-any (random-matrix 4 (make-rng 1)) (random-matrix 4 (make-rng 2)))
    (check (= *multiplications* 49))))
```

## Chapter 67

**67.1** Common factors of two can be taken out; a factor of two in only one number can be dropped; the difference of two odd numbers is even.

**67.2** Write n = 2ᵐ + l with l < 2ᵐ. Counting from 0, the survivor is 2l: a left rotation of the bits of n, minus one.

**67.3** One question eliminates one person: if a knows b, a is not the celebrity, otherwise b is not. After n − 1 questions one candidate is left; check it against everyone with at most 2(n − 1) more.

**67.4** Give every item a direction, at first leftward. An item is **mobile** if the neighbour it points at is smaller. Swap the largest mobile item with that neighbour, then reverse the direction of every larger item. Stop when nothing is mobile.

```lisp
;;; [tested] solutions/ch67.lisp
(in-package :cs)

(defun binary-gcd (a b)
  (check-type a (integer 0))
  (check-type b (integer 0))
  (cond ((zerop a) b)
        ((zerop b) a)
        ((and (evenp a) (evenp b)) (* 2 (binary-gcd (floor a 2) (floor b 2))))
        ((evenp a) (binary-gcd (floor a 2) b))
        ((evenp b) (binary-gcd a (floor b 2)))
        ((>= a b) (binary-gcd (floor (- a b) 2) b))
        (t (binary-gcd a (floor (- b a) 2)))))

(defun josephus-two (n)
  (check-type n (integer 1))
  (* 2 (- n (ash 1 (1- (integer-length n))))))

(defun find-celebrity (n knows)
  "The celebrity among 0 ... N-1, or NIL. KNOWS is a function of two people."
  (let ((candidate 0))
    (loop for other from 1 below n
          do (when (funcall knows candidate other)
               (setf candidate other)))
    (and (plusp n)
         (loop for other below n
               always (or (= other candidate)
                          (and (funcall knows other candidate)
                               (not (funcall knows candidate other)))))
         candidate)))

(defun map-adjacent-order (function n)
  "Call FUNCTION on a vector holding each permutation of 0 ... N-1 in turn, each one
adjacent swap from the last. The same vector is reused: copy it to keep it."
  (let ((v (make-array n))
        (direction (make-array n :initial-element -1)))
    (dotimes (i n) (setf (aref v i) i))
    (loop
      (funcall function v)
      (let ((from nil))                 ; position of the largest mobile item
        (dotimes (i n)
          (let* ((x (aref v i))
                 (j (+ i (aref direction x))))
            (when (and (< -1 j n)
                       (< (aref v j) x)
                       (or (null from) (> x (aref v from))))
              (setf from i))))
        (unless from (return))
        (let ((x (aref v from)))
          (rotatef (aref v from) (aref v (+ from (aref direction x))))
          (loop for y from (1+ x) below n
                do (setf (aref direction y) (- (aref direction y)))))))
    nil))

(deftest test-solutions-67
  (check (loop for a to 60
               always (loop for b to 60 always (= (binary-gcd a b) (gcd a b)))))
  (check (loop for n from 1 to 300 always (= (josephus-two n) (josephus n 2))))
  (let ((rng (make-rng 21)))
    (dotimes (trial 300)
      (let* ((n (+ 1 (random-below rng 8)))
             (star (random-below rng n))
             (plant (evenp trial))
             (graph (make-array (list n n)))
             (questions 0))
        (dotimes (i n)
          (dotimes (j n)
            (setf (aref graph i j) (zerop (random-below rng 2)))))
        (when plant
          (dotimes (i n)
            (unless (= i star)
              (setf (aref graph i star) t
                    (aref graph star i) nil))))
        (let ((found (find-celebrity n (lambda (a b) (incf questions) (aref graph a b))))
              (true (loop for c below n
                          when (loop for o below n
                                     always (or (= o c)
                                                (and (aref graph o c) (not (aref graph c o)))))
                            return c)))
          (check (eql found true))
          (check (<= questions (* 3 (1- n))))))))
  ;; The same order as the recursive definition of 67.8.
  (loop for n from 0 to 7
        do (let ((visited '()))
             (map-adjacent-order (lambda (v) (push (coerce v 'list) visited)) n)
             (check (equal (reverse visited)
                           (adjacent-order-permutations (loop for i below n collect i)))))))
```
