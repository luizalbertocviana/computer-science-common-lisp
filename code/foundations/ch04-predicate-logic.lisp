(in-package :cs)

(defstruct (model (:constructor make-model (domain relations)))
  "DOMAIN is a list of objects. RELATIONS is an alist (predicate . list-of-tuples)."
  domain relations)

(defun holds-p (model predicate &rest arguments)
  "True if ARGUMENTS (a tuple) is in the interpretation of PREDICATE."
  (let ((entry (assoc predicate (model-relations model))))
    (unless entry (error "Unknown predicate ~S" predicate))
    (and (member arguments (cdr entry) :test #'equal) t)))

(defun term-value (term environment)
  (cond ((or (numberp term) (keywordp term) (stringp term)) term)
        ((symbolp term)
         (let ((binding (assoc term environment)))
           (unless binding (error "Free variable ~S" term))
           (cdr binding)))
        (t (error "Not a term: ~S" term))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun quantifier-variables (spec)
    "The list of variables bound by a quantifier spec: X or (X Y ...)."
    (if (listp spec) spec (list spec))))

(defun evaluate-sentence (formula model &optional environment)
  "The truth value (exactly T or NIL) of FORMULA in MODEL under ENVIRONMENT."
  (cond
    ((null formula) nil)
    ((eq formula t) t)
    ((consp formula)
     (destructuring-bind (head &rest args) formula
       (labels ((value (f &optional (env environment))
                  (evaluate-sentence f model env))
                (quantify (kind variables body env)
                  (if (null variables)
                      (value body env)
                      (let ((results
                              (lambda (d)
                                (quantify kind (rest variables) body
                                          (acons (first variables) d env)))))
                        (ecase kind
                          (:all (every results (model-domain model)))
                          (:some (and (some results (model-domain model)) t)))))))
         (case head
           (not     (not (value (first args))))
           (and     (every #'value args))
           (or      (and (some #'value args) t))
           (implies (or (not (value (first args))) (value (second args))))
           (iff     (eq (value (first args)) (value (second args))))
           (=       (and (equal (term-value (first args) environment)
                                (term-value (second args) environment))
                         t))
           (forall  (quantify :all (quantifier-variables (first args)) (second args) environment))
           (exists  (quantify :some (quantifier-variables (first args)) (second args) environment))
           (t (apply #'holds-p model head
                     (mapcar (lambda (term) (term-value term environment)) args)))))))
    (t (error "Not a formula: ~S" formula))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun formula-free-variables (formula &optional bound)
    "Free variables of a predicate-logic FORMULA, in order of first appearance."
    (if (atom formula)
        '()
        (case (first formula)
          ((forall exists)
           (formula-free-variables
            (third formula)
            (append (quantifier-variables (second formula)) bound)))
          ((not and or implies iff)
           (remove-duplicates
            (loop for f in (rest formula) append (formula-free-variables f bound))
            :from-end t))
          (t (remove-duplicates
              (loop for term in (rest formula)
                    when (and (symbolp term) term (not (keywordp term))
                              (not (member term bound)))
                      collect term)
              :from-end t))))))

(defun subsets (list)
  "Every subset of LIST (a list of 2^n lists)."
  (if (null list)
      (list '())
      (let ((rest (subsets (rest list))))
        (append rest (mapcar (lambda (s) (cons (first list) s)) rest)))))

(defun tuples-of (domain arity)
  "Every list of length ARITY over DOMAIN."
  (if (zerop arity)
      (list '())
      (loop for d in domain
            append (mapcar (lambda (tuple) (cons d tuple))
                           (tuples-of domain (1- arity))))))

(defun all-relation-sets (domain signature)
  (if (null signature)
      (list '())
      (let ((tuples (tuples-of domain (cdr (first signature))))
            (rest (all-relation-sets domain (rest signature))))
        (loop for subset in (subsets tuples)
              append (loop for more in rest
                           collect (cons (cons (car (first signature)) subset) more))))))

(defun all-models (domain signature)
  "EVERY model over DOMAIN for SIGNATURE, an alist (predicate . arity)."
  (mapcar (lambda (relations) (make-model domain relations))
          (all-relation-sets domain signature)))

(defun models-of-size (n signature)
  (all-models (loop for i below n collect i) signature))

(defun valid-over-p (formula models)
  (every (lambda (m) (evaluate-sentence formula m)) models))

(defun find-countermodel (formula models)
  "A model in MODELS where FORMULA is false, or NIL."
  (find-if-not (lambda (m) (evaluate-sentence formula m)) models))

(defun equivalent-over-p (a b models)
  (every (lambda (m) (eq (evaluate-sentence a m) (evaluate-sentence b m))) models))
(defun unary-models (n) (models-of-size n '((p . 1) (q . 1))))
(defun binary-models (n) (models-of-size n '((r . 2))))

(deftest test-models-and-evaluation
  (let ((m (make-model '(1 2 3) '((less (1 2) (1 3) (2 3))))))
    (check (holds-p m 'less 1 2))
    (check (not (holds-p m 'less 2 1)))
    (check (not (evaluate-sentence '(forall x (exists y (less x y))) m)))   ; 3 has no successor
    (check (evaluate-sentence '(exists x (forall y (or (= x y) (less x y)))) m)) ; 1 is least
    (check (evaluate-sentence '(forall (x y) (implies (less x y) (not (less y x)))) m))
    (check (evaluate-sentence '(less 1 3) m))                               ; constants
    (check (handler-case (progn (evaluate-sentence '(less x 1) m) nil) (error () t))) ; free var
    (check (handler-case (progn (evaluate-sentence '(unknown 1) m) nil) (error () t)))
    (check (equal (formula-free-variables '(and (p x) (forall y (r x y z)))) '(x z))))
  ;; The empty domain: forall is vacuously true, exists is false.
  (let ((empty (make-model '() '((p)))))
    (check (evaluate-sentence '(forall x (p x)) empty))
    (check (not (evaluate-sentence '(exists x (p x)) empty)))))

(deftest test-model-counting
  (check (= (length (models-of-size 0 '((p . 1)))) 1))
  (check (= (length (models-of-size 2 '((p . 1) (r . 2)))) 64))        ; 2^2 * 2^4
  (check (= (length (models-of-size 3 '((p . 1) (r . 2)))) 4096))      ; 2^3 * 2^9
  (check (= (length (tuples-of '(a b c) 2)) 9)))

(deftest test-quantifier-laws
  (dolist (n '(1 2 3))
    (let ((u (unary-models n)) (b (binary-models n)))
      ;; duality
      (check (equivalent-over-p '(not (forall x (p x))) '(exists x (not (p x))) u))
      (check (equivalent-over-p '(not (exists x (p x))) '(forall x (not (p x))) u))
      ;; distribution
      (check (equivalent-over-p '(forall x (and (p x) (q x)))
                                '(and (forall x (p x)) (forall x (q x))) u))
      (check (equivalent-over-p '(exists x (or (p x) (q x)))
                                '(or (exists x (p x)) (exists x (q x))) u))
      ;; like quantifiers commute
      (check (equivalent-over-p '(forall x (forall y (r x y))) '(forall y (forall x (r x y))) b))
      (check (equivalent-over-p '(exists x (exists y (r x y))) '(exists y (exists x (r x y))) b))
      ;; exists-forall implies forall-exists
      (check (valid-over-p '(implies (exists x (forall y (r x y))) (forall y (exists x (r x y)))) b))
      ;; for nonempty domains, forall implies exists
      (check (valid-over-p '(implies (forall x (p x)) (exists x (p x))) u))))
  ;; ... but not for the empty domain:
  (check (not (valid-over-p '(implies (forall x (p x)) (exists x (p x))) (unary-models 0)))))

(deftest test-non-laws-have-countermodels
  (let ((u (unary-models 2)) (b (binary-models 2)))
    ;; forall does not distribute over or
    (check (find-countermodel '(iff (forall x (or (p x) (q x)))
                                    (or (forall x (p x)) (forall x (q x))))
                              u))
    ;; exists does not distribute over and
    (check (find-countermodel '(iff (exists x (and (p x) (q x)))
                                    (and (exists x (p x)) (exists x (q x))))
                              u))
    ;; the converse of exists-forall => forall-exists fails; one countermodel is the loop-only relation
    (let ((counter (find-countermodel
                    '(implies (forall y (exists x (r x y))) (exists x (forall y (r x y))))
                    b)))
      ;; Several relations qualify; the first one found must satisfy the premise and
      ;; falsify the conclusion, whichever it is:
      (check counter)
      (check (evaluate-sentence '(forall y (exists x (r x y))) counter))
      (check (not (evaluate-sentence '(exists x (forall y (r x y))) counter))))
    ;; The loop-only relation is one such countermodel:
    (let ((identity (make-model '(0 1) '((r (0 0) (1 1))))))
      (check (evaluate-sentence '(forall y (exists x (r x y))) identity))
      (check (not (evaluate-sentence '(exists x (forall y (r x y))) identity))))))

(deftest test-equality-expresses-size
  ;; "there are at least two objects" is true exactly in models of size >= 2.
  (loop for n from 0 to 3
        do (check (eq (evaluate-sentence '(exists (x y) (not (= x y))) (first (unary-models n)))
                      (>= n 2))))
  ;; "exactly one object" is true exactly in models of size 1.
  (loop for n from 0 to 3
        do (check (eq (evaluate-sentence '(exists x (forall y (= x y))) (first (unary-models n)))
                      (= n 1)))))

(deftest test-sentence-with-only-infinite-models
  ;; Irreflexive + transitive + every element has a successor.
  ;; Satisfiable over the naturals with <, but by NO finite model.
  (let ((infinite-only '(and (forall x (not (r x x)))
                             (forall (x y z) (implies (and (r x y) (r y z)) (r x z)))
                             (forall x (exists y (r x y))))))
    (check (not (find-if (lambda (m) (evaluate-sentence infinite-only m))
                         (append (binary-models 1) (binary-models 2) (binary-models 3)))))
    ;; Sanity: the same sentence IS true of < on a long initial segment, except that
    ;; the last element lacks a successor, which is exactly the obstruction.
    (let ((m (make-model '(0 1 2 3) `((r ,@(loop for i below 4 append
                                                 (loop for j from (1+ i) below 4
                                                       collect (list i j))))))))
      (check (not (evaluate-sentence infinite-only m)))
      (check (evaluate-sentence '(and (forall x (not (r x x)))
                                      (forall (x y z) (implies (and (r x y) (r y z)) (r x z))))
                                m)))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun check-sentence (name signature formula)
    "Signal an error unless FORMULA is a closed sentence that uses only the predicates
in SIGNATURE (an alist predicate . arity), with the right arities, and binds no constants."
    (let ((free (formula-free-variables formula)))
      (when free
        (error "~S: free variables ~S in ~S" name free formula)))
    (labels ((walk (f)
               (cond ((or (null f) (eq f t)))
                     ((atom f) (error "~S: not a formula: ~S" name f))
                     (t (destructuring-bind (head &rest args) f
                          (case head
                            ((not and or implies iff) (mapc #'walk args))
                            ((forall exists)
                             (dolist (v (quantifier-variables (first args)))
                               (when (or (not (symbolp v)) (constantp v) (keywordp v))
                                 (error "~S: ~S cannot be a bound variable" name v)))
                             (walk (second args)))
                            (=  (unless (= (length args) 2)
                                  (error "~S: = takes two arguments: ~S" name f)))
                            (t (let ((entry (assoc head signature)))
                                 (unless entry
                                   (error "~S: unknown predicate ~S" name head))
                                 (unless (= (cdr entry) (length args))
                                   (error "~S: ~S has arity ~D, used with ~D arguments"
                                          name head (cdr entry) (length args)))))))))))
      (walk formula)))

  (defun sentence-form (formula model)
    "Lisp code computing the truth of FORMULA in the model held by the variable MODEL."
    (cond
      ((null formula) nil)
      ((eq formula t) t)
      (t (destructuring-bind (head &rest args) formula
           (flet ((sub (f) (sentence-form f model)))
             (case head
               (not     `(not ,(sub (first args))))
               (and     `(and ,@(mapcar #'sub args)))
               (or      `(or ,@(mapcar #'sub args)))
               (implies `(or (not ,(sub (first args))) ,(sub (second args))))
               (iff     `(eq (not ,(sub (first args))) (not ,(sub (second args)))))
               (=       `(equal ,(first args) ,(second args)))
               ((forall exists)
                (let ((body (sub (second args))))
                  (dolist (v (reverse (quantifier-variables (first args))) body)
                    (setf body
                          `(,(if (eq head 'forall) 'every 'some)
                            (lambda (,v) (declare (ignorable ,v)) ,body)
                            (model-domain ,model))))))
               (t `(holds-p ,model ',head ,@args)))))))))

(defmacro define-sentence (name signature formula)
  "Define NAME as a compiled function of a model returning the truth of the sentence
FORMULA. Closedness, predicate arities and bound variables are checked at macroexpansion."
  (check-sentence name signature formula)
  (let ((model (gensym "MODEL")))
    `(defun ,name (,model)
       (not (not ,(sentence-form formula model))))))

(define-sentence serial-p ((r . 2)) (forall x (exists y (r x y))))
(define-sentence transitive-sentence-p ((r . 2))
  (forall (x y z) (implies (and (r x y) (r y z)) (r x z))))
(define-sentence has-least-element-p ((r . 2))
  (exists x (forall y (or (= x y) (r x y)))))
(define-sentence variable-named-model ((p . 1)) (forall model (p model)))   ; capture test
(define-sentence some-p-and-some-q ((p . 1) (q . 1)) (and (exists x (p x)) (exists x (q x))))

(deftest test-compiled-sentences
  (flet ((agree (function sentence models)
           (every (lambda (m)
                    (eq (funcall function m) (evaluate-sentence sentence m)))
                  models)))
    (dolist (n '(0 1 2 3))
      (let ((b (binary-models n)) (u (unary-models n)))
        (check (agree #'serial-p '(forall x (exists y (r x y))) b))
        (check (agree #'transitive-sentence-p
                      '(forall (x y z) (implies (and (r x y) (r y z)) (r x z))) b))
        (check (agree #'has-least-element-p '(exists x (forall y (or (= x y) (r x y)))) b))
        (check (agree #'some-p-and-some-q '(and (exists x (p x)) (exists x (q x))) u)))))
  ;; No capture: a user variable named MODEL still ranges over the domain.
  (check (funcall #'variable-named-model (make-model '(0 1) '((p (0) (1))))))
  (check (not (funcall #'variable-named-model (make-model '(0 1) '((p (0)))))))
  ;; Compile-time analysis
  (flet ((rejected (form) (handler-case (progn (macroexpand-1 form) nil) (error () t))))
    (check (rejected '(define-sentence bad ((p . 1)) (p x))))                  ; free variable
    (check (rejected '(define-sentence bad ((p . 1)) (forall x (q x)))))       ; unknown predicate
    (check (rejected '(define-sentence bad ((p . 1)) (forall x (p x x)))))     ; wrong arity
    (check (rejected '(define-sentence bad ((p . 1)) (forall pi (p pi)))))     ; binds a constant
    (check (not (rejected '(define-sentence fine ((p . 1)) (exists x (p x))))))))
(defun logic-variable-p (x)
  (and (symbolp x)
       (> (length (symbol-name x)) 1)
       (char= (char (symbol-name x) 0) #\?)))

(defun walk-binding (term bindings)
  "Follow variable-to-variable chains in BINDINGS."
  (loop while (and (logic-variable-p term) (assoc term bindings))
        do (setf term (cdr (assoc term bindings))))
  term)

(defun occurs-p (variable term bindings)
  (let ((term (walk-binding term bindings)))
    (cond ((eq term variable) t)
          ((consp term) (or (occurs-p variable (car term) bindings)
                            (occurs-p variable (cdr term) bindings)))
          (t nil))))

(defun unify (a b &optional (bindings '()))
  "A substitution (alist) extending BINDINGS that makes A and B equal, or :FAIL.
Performs the occurs check, so ?x does not unify with (f ?x)."
  (if (eq bindings :fail)
      :fail
      (let ((a (walk-binding a bindings))
            (b (walk-binding b bindings)))
        (cond ((and (atom a) (atom b) (equal a b)) bindings)
              ((logic-variable-p a)
               (if (occurs-p a b bindings) :fail (acons a b bindings)))
              ((logic-variable-p b)
               (if (occurs-p b a bindings) :fail (acons b a bindings)))
              ((and (consp a) (consp b))
               (unify (cdr a) (cdr b) (unify (car a) (car b) bindings)))
              (t :fail)))))

(defun resolve (term bindings)
  "TERM with every bound variable replaced, recursively."
  (let ((term (walk-binding term bindings)))
    (if (consp term)
        (cons (resolve (car term) bindings) (resolve (cdr term) bindings))
        term)))

(defun gen-term (&optional (depth 2))
  "A generator of random terms over constants a, b, variables ?x ?y ?z, f/1 and g/2."
  (lambda (rng)
    (labels ((term (d)
               (case (random-below rng (if (zerop d) 5 8))
                 (0 'a) (1 'b) (2 '?x) (3 '?y) (4 '?z)
                 (5 (list 'f (term (1- d))))
                 (6 (list 'g (term (1- d)) (term (1- d))))
                 (t (list 'g (term (1- d)) 'a)))))
      (term depth))))

(defun ground-substitutions ()
  "All 27 ways to map ?x ?y ?z to the ground terms a, b, (f a)."
  (let ((pool '(a b (f a))))
    (loop for x in pool
          append (loop for y in pool
                       append (loop for z in pool
                                    collect (list (cons '?x x) (cons '?y y) (cons '?z z)))))))

(deftest test-unification-examples
  (check (equal (resolve '(f ?x) (unify '(f ?x) '(f a))) '(f a)))
  (check (eq (unify '?x '(f ?x)) :fail))                                  ; occurs check
  (check (eq (unify '(f ?x ?x) '(f a b)) :fail))                          ; inconsistent
  (check (equal (resolve '(g ?x (f ?y)) (unify '(g ?x (f ?y)) '(g (f a) ?z)))
                '(g (f a) (f ?y))))
  (check (not (eq (unify 'a 'a) :fail)))
  (check (eq (unify 'a 'b) :fail))
  (check (eq (unify '(f a) '(g a)) :fail))
  ;; Chains: ?x = ?y, ?y = a  =>  ?x resolves to a
  (check (eq (resolve '?x (unify '?y 'a (unify '?x '?y))) 'a)))

(deftest test-unification-properties
  ;; Soundness: whenever UNIFY succeeds, the resolved terms are equal.
  (check (for-all ((s (gen-term 3)) (u (gen-term 3)))
           (let ((r (unify s u)))
             (or (eq r :fail) (equal (resolve s r) (resolve u r))))))
  ;; Symmetry: success does not depend on argument order.
  (check (for-all ((s (gen-term 3)) (u (gen-term 3)))
           (eq (eq (unify s u) :fail) (eq (unify u s) :fail))))
  ;; Completeness against a brute-force oracle: if UNIFY fails, then NO assignment of
  ;; ground terms to the variables makes the two terms equal.
  (check (for-all ((s (gen-term 3)) (u (gen-term 3)))
           (or (not (eq (unify s u) :fail))
               (notany (lambda (sigma) (equal (resolve s sigma) (resolve u sigma)))
                       (ground-substitutions))))))
