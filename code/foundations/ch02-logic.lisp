(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun formula-variables (formula)
    "The variables of FORMULA, in order of first appearance."
    (let ((variables '()))
      (labels ((walk (f)
                 (cond ((or (null f) (eq f t)) nil)
                       ((symbolp f) (pushnew f variables))
                       (t (mapc #'walk (rest f))))))
        (walk formula))
      (nreverse variables))))

(defun evaluate-formula (formula assignment)
  "The truth value (exactly T or NIL) of FORMULA under ASSIGNMENT, an alist
of (variable . boolean)."
  (cond ((null formula) nil)
        ((eq formula t) t)
        ((symbolp formula)
         (let ((binding (assoc formula assignment)))
           (unless binding (error "Unbound propositional variable ~S" formula))
           (not (not (cdr binding)))))
        ((consp formula)
         (destructuring-bind (operator &rest arguments) formula
           (flet ((value (f) (evaluate-formula f assignment)))
             (ecase operator
               (not     (not (value (first arguments))))
               (and     (every #'value arguments))
               (or      (some #'value arguments))
               (implies (or (not (value (first arguments))) (value (second arguments))))
               (iff     (eq (value (first arguments)) (value (second arguments))))
               (xor     (not (eq (value (first arguments)) (value (second arguments)))))))))
        (t (error "Not a formula: ~S" formula))))

(defun all-assignments (variables)
  "Every assignment of T/NIL to VARIABLES, first variable varying slowest, T before NIL."
  (if (null variables)
      (list '())
      (let ((rest (all-assignments (rest variables))))
        (append (mapcar (lambda (a) (acons (first variables) t a)) rest)
                (mapcar (lambda (a) (acons (first variables) nil a)) rest)))))

(defun truth-table (formula)
  "A list of (assignment . value), one row per assignment."
  (mapcar (lambda (assignment) (cons assignment (evaluate-formula formula assignment)))
          (all-assignments (formula-variables formula))))

(defun tautology-p (formula)
  (every #'cdr (truth-table formula)))

(defun satisfiable-p (formula)
  (and (some #'cdr (truth-table formula)) t))

(defun formula-equivalent-p (a b)
  (let ((variables (remove-duplicates
                    (append (formula-variables a) (formula-variables b))
                    :from-end t)))
    (every (lambda (assignment)
             (eq (evaluate-formula a assignment) (evaluate-formula b assignment)))
           (all-assignments variables))))

(defun desugar (formula)
  "Rewrite IMPLIES, IFF and XOR using NOT, AND and OR only."
  (if (atom formula)
      formula
      (destructuring-bind (operator &rest arguments) formula
        (let ((a (mapcar #'desugar arguments)))
          (ecase operator
            ((not and or) (cons operator a))
            (implies `(or (not ,(first a)) ,(second a)))
            (iff `(and (or (not ,(first a)) ,(second a))
                       (or (not ,(second a)) ,(first a))))
            (xor `(and (or ,(first a) ,(second a))
                       (not (and ,(first a) ,(second a))))))))))

(defun nnf (formula negated)
  (cond ((eq formula t) (not negated))
        ((null formula) (and negated t))
        ((symbolp formula) (if negated `(not ,formula) formula))
        (t (ecase (first formula)
             (not (nnf (second formula) (not negated)))
             (and (cons (if negated 'or 'and)
                        (mapcar (lambda (f) (nnf f negated)) (rest formula))))
             (or  (cons (if negated 'and 'or)
                        (mapcar (lambda (f) (nnf f negated)) (rest formula))))))))

(defun to-nnf (formula)
  (nnf (desugar formula) nil))

(defun nnf-p (formula)
  "True if FORMULA uses only AND/OR, with NOT applied directly to variables."
  (cond ((atom formula) t)
        ((eq (first formula) 'not) (and (symbolp (second formula)) (second formula) t))
        ((member (first formula) '(and or)) (every #'nnf-p (rest formula)))
        (t nil)))
(defun formulas-of-depth (depth variables)
  "Every formula over VARIABLES with nesting depth at most DEPTH, using
not, and, or, implies, iff and xor."
  (if (zerop depth)
      (copy-list variables)
      (let ((smaller (formulas-of-depth (1- depth) variables)))
        (append smaller
                (mapcar (lambda (f) `(not ,f)) smaller)
                (loop for operator in '(and or implies iff xor)
                      append (loop for a in smaller
                                   append (loop for b in smaller
                                                collect (list operator a b))))))))

(deftest test-truth-tables
  (check (equal (mapcar #'cdr (truth-table '(implies p q))) '(t nil t t)))
  (check (equal (mapcar #'cdr (truth-table '(xor p q))) '(nil t t nil)))
  (check (equal (mapcar #'car (truth-table '(and p q)))
                '(((p . t) (q . t)) ((p . t) (q . nil))
                  ((p . nil) (q . t)) ((p . nil) (q . nil)))))
  (check (tautology-p '(or p (not p))))
  (check (not (satisfiable-p '(and p (not p)))))
  (check (satisfiable-p '(implies p q)))
  (check (tautology-p t))                                    ; zero variables: one assignment
  (check (not (tautology-p nil)))
  (check (handler-case (progn (evaluate-formula 'p '()) nil) (error () t))))

(deftest test-classical-laws
  (check (formula-equivalent-p '(not (and p q)) '(or (not p) (not q))))        ; De Morgan
  (check (formula-equivalent-p '(not (or p q)) '(and (not p) (not q))))
  (check (formula-equivalent-p '(implies p q) '(implies (not q) (not p))))     ; contrapositive
  (check (tautology-p '(implies (and p (implies p q)) q)))                     ; modus ponens
  ;; A classic fallacy is NOT a tautology: affirming the consequent.
  (check (not (tautology-p '(implies (and q (implies p q)) p))))
  (check (equal (cdr (find '((p . nil) (q . t))
                           (truth-table '(implies (and q (implies p q)) p))
                           :key #'car :test #'equal))
                nil))                                                          ; the counterexample
  (check (formula-equivalent-p '(iff p q) '(not (xor p q)))))

(deftest test-exhaustive-nnf
  (let ((universe (formulas-of-depth 2 '(p q))))
    (check (= (length universe) 2928))
    ;; Desugaring preserves meaning and removes the sugar:
    (check (every (lambda (f) (formula-equivalent-p f (desugar f))) universe))
    ;; NNF preserves meaning and has the promised shape:
    (check (every (lambda (f) (formula-equivalent-p f (to-nnf f))) universe))
    (check (every (lambda (f) (nnf-p (to-nnf f))) universe))
    ;; Constants are part of the language too, so test a universe that includes them:
    (let ((with-constants (formulas-of-depth 1 '(p q t nil))))
      (check (every (lambda (f) (formula-equivalent-p f (to-nnf f))) with-constants))
      (check (every (lambda (f) (nnf-p (to-nnf f))) with-constants)))
    ;; Functional completeness, empirically: depth 2 realizes all 2^(2^2) = 16 functions.
    (check (= 16 (length (remove-duplicates
                          (mapcar (lambda (f) (mapcar #'cdr (truth-table-over f '(p q))))
                                  universe)
                          :test #'equal))))))
(defun truth-table-over (formula variables)
  "Like TRUTH-TABLE, but over the given VARIABLES even if FORMULA mentions fewer."
  (mapcar (lambda (assignment) (cons assignment (evaluate-formula formula assignment)))
          (all-assignments variables)))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun boolean-body-form (formula)
    "Code for FORMULA in which IMPLIES, IFF and XOR are available as local macros."
    `(macrolet ((implies (a b) `(or (not ,a) ,b))
                (iff (a b) `(eq (not ,a) (not ,b)))
                (xor (a b) `(not (eq (not ,a) (not ,b)))))
       ,formula)))

(defmacro define-boolean-function (name parameters formula)
  "Define NAME as a compiled boolean function of PARAMETERS computing FORMULA.
Unbound variables in FORMULA are an error at macroexpansion time."
  (let ((free (set-difference (formula-variables formula) parameters)))
    (when free
      (error "DEFINE-BOOLEAN-FUNCTION ~S: unbound variables ~S in ~S" name free formula)))
  `(defun ,name ,parameters
     (declare (ignorable ,@parameters))
     ,(boolean-body-form formula)))

(defun boolean-vectors (n)
  "All lists of N booleans."
  (if (zerop n)
      (list '())
      (let ((rest (boolean-vectors (1- n))))
        (append (mapcar (lambda (v) (cons t v)) rest)
                (mapcar (lambda (v) (cons nil v)) rest)))))

(defun function-tautology-p (function arity)
  (every (lambda (arguments) (apply function arguments)) (boolean-vectors arity)))

(defun function-equivalent-p (f g arity)
  (every (lambda (arguments)
           (eq (not (apply f arguments)) (not (apply g arguments))))
         (boolean-vectors arity)))

(define-boolean-function modus-ponens-law (p q) (implies (and p (implies p q)) q))
(define-boolean-function de-morgan-left (p q) (not (and p q)))
(define-boolean-function de-morgan-right (p q) (or (not p) (not q)))
(define-boolean-function affirm-consequent (p q) (implies (and q (implies p q)) p))

(defun compile-formula (formula variables)
  "Compile FORMULA at runtime into a function of VARIABLES (quietly)."
  (let ((*error-output* (make-broadcast-stream)))
    (compile nil `(lambda ,variables
                    (declare (ignorable ,@variables))
                    ,(boolean-body-form formula)))))

(deftest test-compiled-formulas
  (check (function-tautology-p #'modus-ponens-law 2))
  (check (function-equivalent-p #'de-morgan-left #'de-morgan-right 2))
  (check (not (function-tautology-p #'affirm-consequent 2)))
  ;; Single evaluation: each operand form of IFF and XOR runs exactly once.
  (let* ((count 0)
         (f (let ((*error-output* (make-broadcast-stream)))
              (compile nil `(lambda (counter)
                              ,(boolean-body-form
                                '(iff (funcall counter)
                                  (xor (funcall counter) (funcall counter)))))))))
    (funcall f (lambda () (incf count) t))
    (check (= count 3)))
  ;; The interpreter and the compiler agree on every depth-1 formula, every assignment:
  (let ((variables '(p q)))
    (dolist (formula (formulas-of-depth 1 variables))
      (let ((compiled (compile-formula formula variables)))
        (check (every (lambda (assignment)
                        (eq (evaluate-formula formula assignment)
                            (not (not (apply compiled (mapcar #'cdr assignment))))))
                      (all-assignments variables))))))
  ;; Compile-time analysis:
  (check (handler-case
             (progn (macroexpand-1 '(define-boolean-function broken (p) (and p z))) nil)
           (error () t))))
