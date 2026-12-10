(in-package :cs)
(defvar *ch14-level* :global
  "A special (dynamic) variable: the earmuffs are the convention that says so.")

(defun read-level ()
  *ch14-level*)

(defun call-with-dynamic-bindings (symbols values function)
  "Call FUNCTION with each of SYMBOLS dynamically bound to the corresponding one of VALUES.
Unlike LET, the symbols are chosen at RUN time. A symbol with no value is left unbound."
  (progv symbols values
    (funcall function)))
(deftest test-lexical-versus-dynamic
  ;; Lexical: a closure sees the binding of the place where it was WRITTEN
  (check (eql (let ((x 1))
                (flet ((peek () x))
                  (let ((x 2))
                    (declare (ignorable x))
                    (peek))))
              1))
  ;; Dynamic: a function sees the binding in force where it is CALLED
  (check (eq (let ((*ch14-level* :a))
               (flet ((peek () *ch14-level*))
                 (let ((*ch14-level* :b))
                   (peek))))
             :b))
  ;; a separately defined function reads the dynamic binding of its caller
  (check (eq (let ((*ch14-level* :caller)) (read-level)) :caller))
  (check (eq (read-level) :global))                          ; and it is undone on exit
  ;; assignment to a dynamically bound variable changes only the current binding
  (check (eq (progn (let ((*ch14-level* :a)) (setf *ch14-level* :changed)) (read-level)) :global))
  ;; the binding is undone on a non-local exit too
  (check (eq (progn (catch 'out (let ((*ch14-level* :a)) (throw 'out nil))) (read-level)) :global))
  ;; a lexical variable has no symbol-value; a SPECIAL declaration makes the binding dynamic
  (check (eq (let ((ch14-lex 7)) (declare (ignorable ch14-lex))
               (handler-case (symbol-value 'ch14-lex) (unbound-variable () :unbound)))
             :unbound))
  (check (eql (let ((ch14-dyn 7)) (declare (special ch14-dyn)) (symbol-value 'ch14-dyn)) 7))
  ;; the same name can be lexical in one place and special in another
  (check (eql (let ((ch14-dyn 1))
                (declare (special ch14-dyn))
                (let ((ch14-dyn 2))                           ; an inner binding: special too?
                  (declare (ignorable ch14-dyn))
                  (symbol-value 'ch14-dyn)))
              1)))

(deftest test-let-versus-let*
  ;; the initial forms of LET are evaluated left to right, but all in the OUTER scope
  (let ((trace '()))
    (check (equal (let ((a (progn (push :a trace) 1)) (b (progn (push :b trace) 2))) (list a b))
                  '(1 2)))
    (check (equal (reverse trace) '(:a :b))))
  (check (eql (let ((x 1)) (let ((x 2) (y x)) (declare (ignorable x)) y)) 1))      ; parallel
  (check (eql (let ((x 1)) (let* ((x 2) (y x)) (declare (ignorable x)) y)) 2))     ; sequential
  ;; shadowing: the inner binding hides the outer one, and the outer one is unharmed
  (check (equal (let ((x 1)) (list (let ((x 2)) x) x)) '(2 1)))
  ;; LET* can use an earlier variable in a later initial form; LET cannot see it
  (check (eql (let* ((a 3) (b (* a a))) b) 9))
  ;; (through SAFE-EVAL-OUTCOME, which silences the compiler's warning about the unbound A)
  (check (eq (first (safe-eval-outcome (lambda () (eval '(let ((a 3) (b (* a a))) b))))) :error)))

(deftest test-progv-and-dynamic-bindings-at-run-time
  (let ((a (make-symbol "A")) (b (make-symbol "B")))
    (check (eql (progv (list a b) (list 1 2) (+ (symbol-value a) (symbol-value b))) 3))
    (check (not (boundp a)))                                  ; undone afterwards
    ;; fewer values than symbols: the extra symbol is unbound inside
    (check (equal (progv (list a b) (list 1) (list (boundp a) (boundp b))) '(t nil)))
    ;; through a function: the symbol list is data
    (check (eql (call-with-dynamic-bindings (list a) (list 10) (lambda () (symbol-value a))) 10))
    (check (not (boundp a)))
    ;; and EVAL sees the binding, because it is dynamic (Chapter 12)
    (check (eql (call-with-dynamic-bindings (list a) (list 5) (lambda () (eval a))) 5))
    ;; restored on error
    (check (handler-case (call-with-dynamic-bindings (list a) (list 1) (lambda () (error "x")))
             (error () t)))
    (check (not (boundp a)))))
(deftest test-defvar-and-defparameter
  (with-scratch-package (p)
    (let ((v (intern "*V*" p)) (q (intern "*Q*" p)))
      ;; DEFVAR assigns only if the variable is unbound; DEFPARAMETER always assigns
      (eval `(defvar ,v 1))
      (eval `(defvar ,v 2))
      (check (eql (symbol-value v) 1))
      (eval `(defparameter ,v 3))
      (check (eql (symbol-value v) 3))
      ;; DEFVAR with no value proclaims the variable special and leaves it unbound
      (eval `(defvar ,q))
      (check (not (boundp q)))
      ;; after the proclamation, a LET of that name is a dynamic binding
      (check (eql (eval `(let ((,q 9)) (symbol-value ',q))) 9))))
  ;; without the proclamation, the same LET is lexical and invisible to SYMBOL-VALUE
  (with-scratch-package (p)
    (let ((plain (intern "PLAIN" p)))
      (check (handler-case (eval `(let ((,plain 9)) (symbol-value ',plain)))
               (unbound-variable () t))))))
(defun make-counter-pair ()
  "Two closures over ONE binding."
  (let ((n 0))
    (values (lambda () (incf n))
            (lambda () n))))

(defun make-counter ()
  (let ((n 0))
    (lambda () (incf n))))

(defun closures-from-dotimes ()
  (let ((functions '()))
    (dotimes (i 3) (push (lambda () i) functions))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-dotimes-with-fresh-binding ()
  (let ((functions '()))
    (dotimes (i 3)
      (let ((i i))                           ; the portable fix: a new binding per iteration
        (push (lambda () i) functions)))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-dolist ()
  (let ((functions '()))
    (dolist (x '(a b c)) (push (lambda () x) functions))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-do ()
  (let ((functions '()))
    (do ((i 0 (1+ i))) ((= i 3)) (push (lambda () i) functions))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-loop ()
  (let ((functions '()))
    (loop for i below 3 do (push (lambda () i) functions))
    (mapcar #'funcall (nreverse functions))))
(deftest test-closures-share-bindings
  ;; two closures over one binding see each other's changes
  (multiple-value-bind (increment peek) (make-counter-pair)
    (funcall increment) (funcall increment)
    (check (eql (funcall peek) 2)))
  ;; each CALL of the maker creates a NEW binding
  (let ((a (make-counter)) (b (make-counter)))
    (funcall a) (funcall a)
    (check (eql (funcall a) 3))
    (check (eql (funcall b) 1)))
  ;; the closure sees later assignments to the variable, because it holds the BINDING
  (let* ((x 1) (f (lambda () x)))
    (setf x 2)
    (check (eql (funcall f) 2)))
  ;; a closure outlives the form that made it (indefinite extent)
  (let ((f (let ((secret 42)) (lambda () secret))))
    (check (eql (funcall f) 42)))
  ;; FLET and LABELS functions are closures too; LABELS may call itself
  (check (eql (let ((base 10)) (labels ((f (n) (if (zerop n) base (+ 1 (f (1- n)))))) (f 3))) 13)))

(deftest test-loop-variable-binding-is-implementation-dependent
  ;; The standard lets DOTIMES, DO and LOOP either rebind the variable on every iteration or
  ;; assign to a single binding; DOLIST likewise. SBCL 2.2.9 shares one binding in DOTIMES,
  ;; DO and LOOP (the closures all see the final value) and makes a fresh one in DOLIST.
  ;; These two expectations are SBCL's, not the standard's:
  (check (equal (closures-from-dotimes) '(3 3 3)))
  (check (equal (closures-from-do) '(3 3 3)))
  (check (equal (closures-from-loop) '(3 3 3)))
  (check (equal (closures-from-dolist) '(a b c)))
  ;; the portable fix is guaranteed by the standard:
  (check (equal (closures-from-dotimes-with-fresh-binding) '(0 1 2))))
(defun union-in-order (&rest lists)
  "The elements of LISTS without duplicates (EQ), in order of first occurrence."
  (remove-duplicates (apply #'append lists) :from-end t))

(defun free-variables (form &optional bound)
  "The free variables of FORM, in the language of SPEC-EVAL (Chapter 12) extended with
LAMBDA expressions, SETQ and FUNCALL. A variable is free if it is referred to where no LET or
LAMBDA around it binds it. A symbol in the FUNCTION position of a call names a function,
not a variable, so it is not counted. BOUND lists the variables bound around FORM."
  (cond ((symbolp form)
         (if (or (null form) (eq form t) (keywordp form) (member form bound))
             '()
             (list form)))
        ((atom form) '())
        (t
         (case (car form)
           (quote '())
           (let (let ((inner (append (mapcar #'first (second form)) bound)))
                  (union-in-order
                   (loop for binding in (second form)
                         append (free-variables (second binding) bound))
                   (loop for body-form in (cddr form)
                         append (free-variables body-form inner)))))
           (lambda (let ((inner (append (second form) bound)))
                     (union-in-order
                      (loop for body-form in (cddr form)
                            append (free-variables body-form inner)))))
           (setq (union-in-order (free-variables (second form) bound)
                                 (free-variables (third form) bound)))
           (t (union-in-order
               (if (consp (car form)) (free-variables (car form) bound) '())
               (loop for argument in (cdr form)
                     append (free-variables argument bound))))))))

(defun alpha-rename (form &optional renaming)
  "Rename every variable bound inside FORM by LET or LAMBDA to a fresh uninterned symbol,
consistently with scope. Free variables, function names, and quoted data are untouched.
RENAMING is an alist (old . new) for the variables bound around FORM."
  (cond ((symbolp form)
         (let ((pair (assoc form renaming)))
           (if pair (cdr pair) form)))
        ((atom form) form)
        (t
         (case (car form)
           (quote form)
           (let (let* ((fresh (mapcar (lambda (binding)
                                        (cons (first binding) (gensym (symbol-name (first binding)))))
                                      (second form)))
                       (inner (append fresh renaming)))
                  `(let ,(mapcar (lambda (binding pair)
                                   (list (cdr pair) (alpha-rename (second binding) renaming)))
                                 (second form) fresh)
                     ,@(mapcar (lambda (body-form) (alpha-rename body-form inner)) (cddr form)))))
           (lambda (let* ((fresh (mapcar (lambda (parameter) (cons parameter (gensym (symbol-name parameter))))
                                         (second form)))
                          (inner (append fresh renaming)))
                     `(lambda ,(mapcar #'cdr fresh)
                        ,@(mapcar (lambda (body-form) (alpha-rename body-form inner)) (cddr form)))))
           (setq `(setq ,(alpha-rename (second form) renaming)
                        ,(alpha-rename (third form) renaming)))
           (t (cons (if (consp (car form)) (alpha-rename (car form) renaming) (car form))
                    (mapcar (lambda (argument) (alpha-rename argument renaming)) (cdr form))))))))

(defun bound-variables (form)
  "Every variable that some LET or LAMBDA inside FORM binds (with repetitions removed)."
  (cond ((atom form) '())
        (t (case (car form)
             (quote '())
             (let (union-in-order (mapcar #'first (second form))
                                  (loop for binding in (second form) append (bound-variables (second binding)))
                                  (loop for f in (cddr form) append (bound-variables f))))
             (lambda (union-in-order (second form)
                                     (loop for f in (cddr form) append (bound-variables f))))
             (t (union-in-order (loop for f in form append (bound-variables f))))))))
(deftest test-free-variables
  (check (equal (free-variables 'x) '(x)))
  (check (null (free-variables 5)))
  (check (null (free-variables :k)))
  (check (null (free-variables nil)))
  (check (equal (free-variables '(+ x y)) '(x y)))                       ; + is a function name
  (check (equal (free-variables '(+ x x y)) '(x y)))                     ; no repetitions
  (check (null (free-variables '(quote x))))
  (check (equal (free-variables '(let ((x 1)) (+ x y))) '(y)))
  (check (equal (free-variables '(let ((x y)) x)) '(y)))                 ; the INIT is outside
  (check (equal (free-variables '(let ((x 1)) (let ((y x)) (+ y z)))) '(z)))
  (check (equal (free-variables '(let ((x x)) x)) '(x)))                 ; init x is free
  (check (null (free-variables '(lambda (x) x))))
  (check (equal (free-variables '(lambda (x) (+ x y))) '(y)))
  (check (equal (free-variables '((lambda (x) (+ x y)) z)) '(y z)))
  (check (equal (free-variables '(setq x (+ y 1))) '(x y)))
  (check (equal (free-variables '(funcall f x)) '(f x)))
  (check (equal (free-variables '(if a (let ((a 1)) a) b)) '(a b)))      ; same name, two scopes
  (check (equal (free-variables '(+ x 1) '(x)) '())))

(deftest test-alpha-rename
  (let ((renamed (alpha-rename '(let ((x 1)) (+ x y)))))
    (check (eq (first renamed) 'let))
    (let ((new (first (first (second renamed)))))
      (check (null (symbol-package new)))                                 ; a fresh symbol
      (check (not (eq new 'x)))
      (check (equal (third renamed) (list '+ new 'y)))))                  ; consistent, y free
  ;; shadowing: the inner binding gets its own name
  (let* ((renamed (alpha-rename '(let ((x 1)) (let ((x 2)) x))))
         (outer (first (first (second renamed))))
         (inner-let (third renamed))
         (inner (first (first (second inner-let)))))
    (check (not (eq outer inner)))
    (check (eq (third inner-let) inner)))
  ;; quoted data and function names are untouched
  (let ((renamed (alpha-rename '(let ((list 1)) (list list (quote list))))))
    (check (eq (first (third renamed)) 'list))                           ; the FUNCTION
    (check (equal (third (third renamed)) '(quote list))))               ; the DATUM
  ;; SETQ: the assigned variable is renamed with the binder, and a free one is left alone
  (let* ((renamed (alpha-rename '(let ((x 1)) (setq x (+ x 1)))))
         (new (first (first (second renamed)))))
    (check (equal (third renamed) (list 'setq new (list '+ new 1)))))
  (check (equal (alpha-rename '(setq z 1)) '(setq z 1)))
  ;; the lambda case
  (let ((renamed (alpha-rename '(lambda (a) (+ a b)))))
    (check (null (symbol-package (first (second renamed)))))
    (check (equal (third renamed) (list '+ (first (second renamed)) 'b)))))

(deftest test-renaming-preserves-meaning
  ;; On random closed forms: renaming every bound variable to a fresh symbol changes
  ;; neither the outcome (same value, or both an error) nor the free variables, and leaves
  ;; no original bound name in place.
  (let ((*property-trials* 400))
    (check (for-all ((form (gen-closed-form 4)))
             (let ((renamed (alpha-rename form)))
               (and (equal (safe-eval-outcome (lambda () (spec-eval renamed)))
                           (safe-eval-outcome (lambda () (spec-eval form))))
                    (equal (free-variables renamed) (free-variables form))
                    (null (free-variables form))                           ; the forms are closed
                    (every (lambda (v) (null (symbol-package v))) (bound-variables renamed))))))))
(defstruct (closure (:constructor make-closure (parameters body environment)))
  "A function value: its parameters, its body forms, and the ENVIRONMENT it was created in."
  parameters body environment)

(defun clo-eval (form &optional environment)
  "Evaluate FORM with closures. ENVIRONMENT is an alist of (name . value) CELLS. LET and
function application push fresh cells; SETQ changes a cell in place, so two closures that
captured the same cell share the variable. Forms: constants, variables, QUOTE, IF, PROGN, LET,
LAMBDA, SETQ, (FUNCALL closure arg...), calls of global functions, and calls of lambda
expressions. Anything else is an error."
  (labels ((ev (f) (clo-eval f environment))
           (body (forms env)
             (let ((result nil))
               (dolist (f forms result) (setf result (clo-eval f env)))))
           (apply-closure (closure arguments)
             (unless (closure-p closure)
               (error "Not a function: ~S" closure))
             (unless (= (length arguments) (length (closure-parameters closure)))
               (error "Wrong number of arguments"))
             (body (closure-body closure)
                   (append (mapcar #'cons (closure-parameters closure) arguments)
                           (closure-environment closure)))))
    (cond
      ((symbolp form)
       (cond ((or (null form) (eq form t) (keywordp form)) form)
             (t (let ((cell (assoc form environment)))
                  (if cell (cdr cell) (error "Unbound variable ~S" form))))))
      ((atom form) form)
      (t
       (case (car form)
         (quote (second form))
         (if (if (ev (second form)) (ev (third form)) (ev (fourth form))))
         (progn (body (cdr form) environment))
         (let (body (cddr form)
                    (append (mapcar (lambda (binding) (cons (first binding) (ev (second binding))))
                                    (second form))
                            environment)))
         (lambda (make-closure (second form) (cddr form) environment))
         (setq (let ((cell (assoc (second form) environment)))
                 (unless cell (error "Unbound variable ~S" (second form)))
                 (setf (cdr cell) (ev (third form)))))
         (funcall (let* ((function (ev (second form)))
                         (arguments (mapcar #'ev (cddr form))))
                    (apply-closure function arguments)))
         (t (let ((head (car form)) (arguments (mapcar #'ev (cdr form))))
              (cond ((and (consp head) (eq (car head) 'lambda))
                     (apply-closure (ev head) arguments))
                    ((and (symbolp head) (fboundp head)
                          (not (special-operator-p head)) (not (macro-function head)))
                     (apply head arguments))
                    (t (error "Cannot evaluate ~S" form))))))))))
(deftest test-clo-eval
  (check (eql (clo-eval '(+ 1 2)) 3))
  (check (eql (clo-eval '(funcall (lambda (x y) (- x y)) 10 3)) 7))
  ;; a closure captures the variable it was created next to
  (check (eql (clo-eval '(let ((n 5)) (let ((f (lambda () n))) (let ((n 99)) (funcall f))))) 5))
  ;; and keeps it after the creating form has returned
  (check (eql (clo-eval '(funcall (let ((secret 42)) (lambda () secret)))) 42))
  ;; a counter: SETQ mutates the captured cell, so the state persists between calls
  (check (eql (clo-eval '(let ((n 0))
                           (let ((inc (lambda () (setq n (+ n 1)))))
                             (progn (funcall inc) (funcall inc) (funcall inc)))))
              3))
  ;; two closures SHARE the cell; two counters made by separate calls do not
  (check (eql (clo-eval '(let ((n 0))
                           (let ((inc (lambda () (setq n (+ n 1)))) (get (lambda () n)))
                             (progn (funcall inc) (funcall inc) (funcall get)))))
              2))
  (check (equal (clo-eval '(let ((make (lambda () (let ((n 0)) (lambda () (setq n (+ n 1)))))))
                             (let ((a (funcall make)) (b (funcall make)))
                               (progn (funcall a) (funcall a)
                                      (list (quote (a b)) (funcall a) (funcall b))))))
                '((a b) 3 1)))
  ;; a closure over a PARAMETER (currying), and closures as arguments
  (check (eql (clo-eval '(let ((adder (lambda (a) (lambda (b) (+ a b)))))
                           (funcall (funcall adder 3) 4)))
              7))
  (check (eql (clo-eval '(let ((twice (lambda (f x) (funcall f (funcall f x)))))
                           (funcall twice (lambda (n) (* n n)) 3)))
              81))
  ;; errors: unbound variable, a non-function, wrong arity, unsupported operator
  (check (handler-case (progn (clo-eval 'zzz) nil) (error () t)))
  (check (handler-case (progn (clo-eval '(funcall 5)) nil) (error () t)))
  (check (handler-case (progn (clo-eval '(funcall (lambda (x) x))) nil) (error () t)))      ; too few
  (check (handler-case (progn (clo-eval '(funcall (lambda (x) x) 1 2)) nil) (error () t))) ; too many
  (check (handler-case (progn (clo-eval '(when t 1)) nil) (error () t)))
  (check (handler-case (progn (clo-eval '(setq q 1)) nil) (error () t))))

(deftest test-clo-eval-agrees-with-eval
  ;; the same programs through the real evaluator; the closures come back as numbers
  (dolist (program '((let ((n 0)) (let ((inc (lambda () (setq n (+ n 1)))))
                                    (progn (funcall inc) (funcall inc) n)))
                     (let ((x 1)) (let ((f (lambda () x))) (progn (setq x 2) (funcall f))))
                     (funcall (funcall (lambda (a) (lambda (b) (* a b))) 6) 7)
                     (let ((x 1)) (let ((f (lambda (x) (+ x 10)))) (funcall f 5)))))
    (check (eql (clo-eval program) (eval program))))
  ;; and on random closed forms, including lambda calls, as in Chapter 12
  (let ((*property-trials* 300))
    (check (for-all ((form (gen-closed-form 4)))
             (equal (safe-eval-outcome (lambda () (clo-eval form)))
                    (safe-eval-outcome (lambda () (eval form))))))))
