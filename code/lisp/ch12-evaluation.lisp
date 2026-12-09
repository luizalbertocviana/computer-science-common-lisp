(in-package :cs)
(defun form-kind (form)
  "Which evaluation rule applies to FORM, in the null lexical environment.
Returns :SELF-EVALUATING, :CONSTANT, :SYMBOL-MACRO, :VARIABLE, :SPECIAL-FORM, :MACRO-FORM,
:LAMBDA-CALL, :FUNCTION-CALL or :INVALID."
  (cond ((symbolp form)
         (cond ((or (null form) (eq form t) (keywordp form)) :constant)
               ((nth-value 1 (macroexpand-1 form)) :symbol-macro)
               (t :variable)))
        ((atom form) :self-evaluating)
        ((symbolp (car form))
         (cond ((special-operator-p (car form)) :special-form)
               ((macro-function (car form)) :macro-form)
               (t :function-call)))
        ((and (consp (car form)) (eq (caar form) 'lambda)) :lambda-call)
        (t :invalid)))

(defparameter *standard-special-operators*
  '(block catch eval-when flet function go if labels let let* load-time-value locally macrolet
    multiple-value-call multiple-value-prog1 progn progv quote return-from setq
    symbol-macrolet tagbody the throw unwind-protect)
  "The 25 special operators of ANSI Common Lisp (CLHS figure 3-2).")

(defvar *ch12-special-variable* :global)
(defun safe-eval-outcome (thunk)
  "(:value v) or (:error). SBCL's EVAL compiles, and warns at compile time about forms that
cannot work (arithmetic on a keyword); those expected warnings are muffled and the compiler's
notes are discarded, so that a passing run prints nothing."
  (let ((*error-output* (make-broadcast-stream)))
    (handler-case (handler-bind ((warning #'muffle-warning))
                    (list :value (funcall thunk)))
      (error () (list :error)))))

(deftest test-evaluation-rules
  (check (eq (form-kind 42) :self-evaluating))
  (check (eq (form-kind "text") :self-evaluating))
  (check (eq (form-kind #\a) :self-evaluating))
  (check (eq (form-kind #(1 2 3)) :self-evaluating))
  (check (eq (form-kind :key) :constant))
  (check (eq (form-kind nil) :constant))
  (check (eq (form-kind t) :constant))
  (check (eq (form-kind 'some-variable) :variable))
  ;; a global symbol macro (made in a scratch package, which is deleted afterwards)
  (let ((package (make-package "CS-CH12-SYMBOL-MACRO" :use nil)))
    (unwind-protect
         (let ((s (intern "TWENTY-ONE" package)))
           (eval `(define-symbol-macro ,s (* 3 7)))
           (check (eq (form-kind s) :symbol-macro))
           (check (eql (eval s) 21)))
      (delete-package package)))
  (check (eq (form-kind '(quote x)) :special-form))
  (check (eq (form-kind '(if a b c)) :special-form))
  (check (eq (form-kind '(when a b)) :macro-form))
  (check (eq (form-kind '(loop)) :macro-form))
  (check (eq (form-kind '(car x)) :function-call))
  (check (eq (form-kind '(no-such-function 1)) :function-call))
  (check (eq (form-kind '((lambda (x) x) 1)) :lambda-call))
  (check (eq (form-kind '(1 2)) :invalid))
  (check (eq (form-kind '("f" 1)) :invalid))
  (check (eq (form-kind 'most-positive-fixnum) :variable))
  (check (= (length *standard-special-operators*) 25))
  (check (every #'special-operator-p *standard-special-operators*))
  (check (notany #'special-operator-p '(when unless cond and or case do dolist dotimes loop defun defmacro setf push)))
  (check (every #'macro-function '(when unless cond and or case do dolist dotimes loop defun defmacro setf push)))
  (check (not (some #'macro-function *standard-special-operators*)))
  ;; Arrays and strings evaluate to themselves (the same object, not a copy)
  (let ((v (vector 1 2)))
    (check (eq (eval v) v)))
  ;; A cons is NEVER self-evaluating
  (check (eq (first (safe-eval-outcome (lambda () (eval '(1 2 3))))) :error))
  ;; Constants cannot be assigned
  (check (eq (first (safe-eval-outcome (lambda () (eval '(setq t 1))))) :error))
  ;; Argument forms are evaluated left to right
  (let ((trace '()))
    (list (progn (push 1 trace) 1) (progn (push 2 trace) 2) (progn (push 3 trace) 3))
    (check (equal (reverse trace) '(1 2 3)))))

(deftest test-eval-has-no-lexical-environment
  (check (handler-case (let ((cs-zz 1)) (declare (ignorable cs-zz)) (eval 'cs-zz)) (unbound-variable () t)))
  (check (eql (let ((cs-zz 1)) (declare (special cs-zz)) (eval 'cs-zz)) 1))
  (check (eq (eval '*ch12-special-variable*) :global))
  (check (eq (let ((*ch12-special-variable* :bound)) (eval '*ch12-special-variable*)) :bound))
  (check (equal (eval ''(a b)) '(a b)))
  (check (eql (eval '(let ((x 2)) (* x x))) 4)))
(defun spec-eval (form &optional env)
  "A specification-grade evaluator for a subset of Lisp: constants, variables (an alist ENV),
QUOTE, IF, PROGN, LET, calls to global functions, and calls of lambda expressions.
Everything else is an error, so that nothing is silently mis-evaluated."
  (labels ((ev (f e) (spec-eval f e))
           (body (forms e) (let ((r nil)) (dolist (f forms r) (setf r (ev f e))))))
    (cond ((symbolp form)
           (cond ((or (null form) (eq form t) (keywordp form)) form)
                 (t (let ((cell (assoc form env)))
                      (if cell (cdr cell) (error "Unbound variable ~S" form))))))
          ((atom form) form)
          (t (case (car form)
               (quote (second form))
               (if (if (ev (second form) env) (ev (third form) env) (ev (fourth form) env)))
               (progn (body (cdr form) env))
               (let (body (cddr form)
                          (append (mapcar (lambda (b) (cons (first b) (ev (second b) env)))
                                          (second form))
                                  env)))
               (t (let ((args (mapcar (lambda (a) (ev a env)) (cdr form)))
                        (head (car form)))
                    (cond ((and (consp head) (eq (car head) 'lambda))
                           (body (cddr head)
                                 (append (mapcar #'cons (second head) args) env)))
                          ((and (symbolp head) (fboundp head)
                                (not (special-operator-p head)) (not (macro-function head)))
                           (apply head args))
                          (t (error "Cannot evaluate ~S" form))))))))))
(defun gen-closed-form (&optional (depth 4))
  "A generator of random closed forms over integers: the variables X and Y are bound by an
outer LET that this generator supplies."
  (lambda (rng)
    (labels ((pick (list) (nth (random-below rng (length list)) list))
             (expr (d)
               (if (zerop d)
                   (if (zerop (random-below rng 100))
                       :k                          ; a keyword: arithmetic on it is an error
                       (pick (list 'x 'y 'x 'y 0 1 -3 7 '(quote 5) 2)))
                   (case (random-below rng 8)
                     (0 (list (pick '(+ - * max min)) (expr (1- d)) (expr (1- d))))
                     (1 (list (pick '(+ * max min)) (expr (1- d)) (expr (1- d)) (expr (1- d))))
                     (2 `(if (< ,(expr (1- d)) ,(expr (1- d))) ,(expr (1- d)) ,(expr (1- d))))
                     (3 `(progn ,(expr (1- d)) ,(expr (1- d))))
                     (4 `(let ((x ,(expr (1- d)))) ,(expr (1- d))))
                     (5 `((lambda (x) ,(expr (1- d))) ,(expr (1- d))))
                     (6 `(let ((x ,(expr (1- d))) (y ,(expr (1- d)))) ,(expr (1- d))))
                     (t (expr 0))))))
      `(let ((x ,(- (random-below rng 21) 10)) (y ,(- (random-below rng 21) 10)))
         ,(expr depth)))))

(deftest test-spec-eval
  (check (eql (spec-eval '(+ 1 2)) 3))
  (check (eql (spec-eval '(let ((x 2)) (* x x))) 4))
  (check (eql (spec-eval '((lambda (a b) (- a b)) 10 3)) 7))
  (check (eql (spec-eval '(if nil 1 2)) 2))
  (check (null (spec-eval '(if nil 1))))
  (check (equal (spec-eval '(quote (a b))) '(a b)))
  (check (eq (spec-eval :k) :k))
  (check (eql (spec-eval 'x '((x . 9))) 9))
  ;; inner binding shadows; outer env untouched
  (check (eql (spec-eval '(let ((x 1)) (let ((x 2)) x)) nil) 2))
  (check (eql (spec-eval '(+ x (let ((x 10)) x)) '((x . 1))) 11))
  ;; LET evaluates all inits in the OUTER environment (parallel binding)
  (check (eql (spec-eval '(let ((x 1)) (let ((x 2) (y x)) y))) 1))
  ;; errors: unbound variable, unsupported operator, macro
  (check (handler-case (progn (spec-eval 'zzz) nil) (error () t)))
  (check (handler-case (progn (spec-eval '(when t 1)) nil) (error () t)))
  (check (handler-case (progn (spec-eval '(setq x 1) '((x . 0))) nil) (error () t))))

(deftest test-spec-eval-against-eval
  ;; The specification agrees with the real evaluator on 400 random closed forms, including
  ;; the cases that raise errors (MAX of a keyword, and so on): same value, or both error.
  (let ((*property-trials* 400) (compared 0) (errors 0))
    (check (for-all ((form (gen-closed-form 4)))
             (let ((mine (safe-eval-outcome (lambda () (spec-eval form))))
                   (real (safe-eval-outcome (lambda () (eval form)))))
               (incf compared)
               (when (eq (first real) :error) (incf errors))
               (equal mine real))))
    (check (= compared 400))
    ;; the generator must exercise both outcomes, or the comparison would be vacuous
    (check (> errors 5))
    (check (> (- compared errors) 100))))
(defun repl-session (inputs &key (package (find-package :cs)))
  "Run INPUTS (strings) through a REPL we wrote ourselves. Returns one entry per input:
a string of the printed values, or (:error TYPE) when evaluation signals an error. The
history variables are rebound, so the session cannot disturb the caller's."
  (let ((* nil) (** nil) (*** nil) (+ nil) (++ nil) (+++ nil) (/ nil) (// nil) (/// nil)
        (*package* package))
    (loop for text in inputs
          collect (handler-case
                      (let* ((form (read-from-string text))
                             (values (multiple-value-list (eval form))))
                        (setf +++ ++  ++ +  + form
                              /// //  // /  / values
                              *** **  ** *  * (first values))
                        (format nil "~{~S~^ ~}" values))
                    (error (condition) (list :error (type-of condition)))))))
(defun parse-real-repl-output (output)
  "Split the text a real REPL printed into one string per input form (the values of one form
joined by a space). Every prompt \"* \" starts a new entry, including a prompt printed
directly after another one, which is what a form returning no values leaves behind. The
last prompt, printed when the input ends, belongs to no form and is dropped. Valid for
scripts that print nothing themselves and whose values do not begin with \"* \"."
  (let ((entries '()) (current '()) (open nil))
    (with-input-from-string (in output)
      (loop for line = (read-line in nil nil)
            while line
            do (loop while (and (>= (length line) 2) (string= "* " line :end2 2))
                     do (when open (push (nreverse current) entries))
                        (setf open t current '() line (subseq line 2)))
               (when (and open (plusp (length line)))
                 (push line current))))
    (when open (push (nreverse current) entries))
    (mapcar (lambda (lines) (format nil "~{~A~^ ~}" lines))
            (butlast (nreverse entries)))))

(defun run-in-real-repl (inputs)
  "SBCL-SPECIFIC: feed INPUTS to a fresh SBCL process's own REPL and return its output."
  (with-output-to-string (out)
    (sb-ext:run-program sb-ext:*runtime-pathname*
                        (list "--core" (namestring sb-ext:*core-pathname*)
                              "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger")
                        :input (make-string-input-stream
                                (format nil "~{~A~%~}" inputs))
                        :output out :error nil :wait t)))
(deftest test-repl-history-variables
  (check (equal (repl-session '("(+ 1 2)" "*" "(list * **)" "(values 1 2)" "/"))
                '("3" "3" "(3 3)" "1 2" "(1 2)")))
  ;; + holds the PREVIOUS FORM: it is updated after the evaluation, not before
  (check (equal (repl-session '("(+ 1 2)" "+" "(list + ++)"))
                '("3" "(+ 1 2)" "(+ (+ 1 2))")))
  ;; three levels of history, shifting by one each time
  (check (equal (repl-session '("10" "20" "30" "(list * ** ***)"))
                '("10" "20" "30" "(30 20 10)")))
  ;; an error does not disturb the history
  (check (equal (repl-session '("5" "(car 1)" "*"))
                (list "5" (list :error 'type-error) "5")))
  ;; a form returning no values leaves * as NIL and / as the empty list
  (check (equal (repl-session '("5" "(values)" "(list * /)"))
                '("5" "" "(NIL NIL)")))
  ;; the session leaves the caller's variables alone
  (let ((before (list * ** +)))
    (repl-session '("1" "2" "3"))
    (check (equal before (list * ** +)))))

(deftest test-repl-against-the-real-repl
  ;; The strongest check available: the same script through SBCL's own REPL.
  (let ((script '("(+ 1 2)" "*" "(list + ++ * **)" "(values 1 2)" "/" "(list // /// *)"
                  ":keyword" "(* 6 7)" "(list *** ** *)" "(length '(a b c))"
                  "(values)" "(list * /)" "(floor 7 2)" "(list * /)")))
    (check (equal (repl-session script) (parse-real-repl-output (run-in-real-repl script))))))
(defvar *scratch-package-counter* 0)

(defun make-scratch-package (&key use)
  "A fresh package with a name no existing package has. USE defaults to nothing."
  (loop for name = (format nil "CS-SCRATCH-~D" (incf *scratch-package-counter*))
        unless (find-package name)
          return (make-package name :use use)))

(defmacro with-scratch-package ((variable &key use) &body body)
  "Bind VARIABLE to a fresh, empty package for the extent of BODY, and delete it afterwards,
however control leaves (return, throw, error)."
  `(let ((,variable (make-scratch-package :use ,use)))
     (unwind-protect (progn ,@body)
       (delete-package ,variable))))
(deftest test-with-scratch-package
  (let ((before (sort (mapcar #'package-name (list-all-packages)) #'string<)))
    ;; normal exit: the body's value is returned, and the package is gone afterwards
    (let ((remembered nil))
      (check (eql (with-scratch-package (p) (setf remembered p) (intern "X" p) 7) 7))
      (check (null (package-name remembered))))
    ;; error exit
    (let ((remembered nil))
      (check (handler-case (with-scratch-package (p) (setf remembered p) (error "boom"))
               (error () t)))
      (check (null (package-name remembered))))
    ;; non-local exits: return-from and throw
    (let ((remembered nil))
      (block escape
        (with-scratch-package (p) (setf remembered p) (return-from escape nil)))
      (check (null (package-name remembered))))
    (let ((remembered nil))
      (catch 'out (with-scratch-package (p) (setf remembered p) (throw 'out nil)))
      (check (null (package-name remembered))))
    ;; the body may already have deleted the package itself
    (check (eq (with-scratch-package (p) (delete-package p) :done) :done))
    ;; nesting: names differ, and the inner package goes first
    (with-scratch-package (outer)
      (with-scratch-package (inner :use (list outer))
        (check (not (string= (package-name outer) (package-name inner))))
        (check (member outer (package-use-list inner)))))
    ;; no package leaked by any of the above
    (check (equal before (sort (mapcar #'package-name (list-all-packages)) #'string<))))
  ;; the :USE form is evaluated exactly once, and before the body
  (let ((count 0) (order '()))
    (with-scratch-package (p :use (progn (incf count) (push :use order) nil))
      (push :body order))
    (check (= count 1))
    (check (equal (reverse order) '(:use :body))))
  ;; no capture: a user variable named like the macro's internals is untouched
  (let ((*scratch-package-counter* *scratch-package-counter*) (counter 5) (variable 6))
    (with-scratch-package (p)
      (check (and (= counter 5) (= variable 6) (packagep p))))
    (check (= counter 5)))
  ;; the scratch name never collides with an existing package
  (let ((squatter (make-package (format nil "CS-SCRATCH-~D" (1+ *scratch-package-counter*))
                                :use nil)))
    (unwind-protect
         (with-scratch-package (p)
           (check (not (eq p squatter))))
      (delete-package squatter))))
(defun symbol-anatomy (symbol)
  "The five things a symbol carries, as a plist."
  (list :name (symbol-name symbol)
        :package (let ((p (symbol-package symbol))) (and p (package-name p)))
        :value (if (boundp symbol) (list (symbol-value symbol)) :unbound)
        :function (if (fboundp symbol) :bound :unbound)
        :plist (copy-list (symbol-plist symbol))))
(deftest test-symbols-have-five-cells
  (with-scratch-package (p)
    (let ((s (intern "WIDGET" p)))
      (check (equal (symbol-anatomy s)
                    (list :name "WIDGET" :package (package-name p) :value :unbound
                          :function :unbound :plist '())))
      ;; the cells are independent: a value alone leaves the function cell empty
      (setf (symbol-value s) 42)
      (check (equal (getf (symbol-anatomy s) :function) :unbound))
      (check (equal (getf (symbol-anatomy s) :value) '(42)))
      (setf (symbol-function s) (lambda (x) (* 2 x))
            (get s 'color) :red)
      (check (equal (symbol-anatomy s)
                    (list :name "WIDGET" :package (package-name p) :value '(42)
                          :function :bound :plist '(color :red))))
      ;; Lisp-2: the SAME symbol is a variable AND a function, independently
      (check (eql (symbol-value s) 42))
      (check (eql (funcall s 21) 42))
      (check (eql (eval `(,s ,s)) 84))
      ;; the cells are independent
      (makunbound s)
      (check (not (boundp s)))
      (check (fboundp s))
      (fmakunbound s)
      (check (not (fboundp s)))
      (check (eq (get s 'color) :red))
      (remprop s 'color)
      (check (null (symbol-plist s)))))
  ;; the name is immutable text, the package is a back pointer
  (let ((list '(1 2 3)))
    (check (equal (list list) '((1 2 3)))))   ; variable LIST and function LIST in one form
  (check (eq (symbol-package :foo) (find-package :keyword)))
  (check (null (symbol-package (make-symbol "FOO"))))
  (check (null (symbol-package (gensym))))
  (check (string= (symbol-name 'cs::abc) "ABC"))
  (check (eq (symbol-value :foo) :foo))
  (check (handler-case (progn (set (read-from-string ":foo") 1) nil) (error () t)))
  (check (eq (symbol-value nil) nil))
  (check (eq (symbol-value t) t)))

(deftest test-symbol-identity
  (with-scratch-package (p)
    (check (eq (intern "A" p) (intern "A" p)))
    (check (not (eq (intern "A" p) (intern "a" p))))      ; case matters in names
    (check (not (eq (make-symbol "A") (make-symbol "A"))))
    (check (not (eq (gensym) (gensym))))
    ;; a symbol interned in two different packages is two different symbols
    (with-scratch-package (q)
      (check (not (eq (intern "A" p) (intern "A" q)))))
    ;; the reader upcases, so these are the same symbol; |a| is a different one
    (let ((*package* p))
      (check (eq (read-from-string "foo") (read-from-string "FOO")))
      (check (not (eq (read-from-string "foo") (read-from-string "|foo|"))))
      (check (string= (symbol-name (read-from-string "|foo|")) "foo")))))
(defun symbol-status (name package)
  "How NAME is accessible in PACKAGE: :INTERNAL, :EXTERNAL, :INHERITED, or NIL."
  (nth-value 1 (find-symbol name package)))
(deftest test-intern-and-find-symbol
  (with-scratch-package (p)
    ;; before: nothing
    (check (equal (multiple-value-list (find-symbol "X" p)) '(nil nil)))
    ;; INTERN creates and reports NIL for "was new", then :INTERNAL afterwards
    (multiple-value-bind (symbol status) (intern "X" p)
      (check (null status))
      (check (eq (symbol-package symbol) p))
      (check (eq (symbol-status "X" p) :internal))
      (multiple-value-bind (again status-again) (intern "X" p)
        (check (eq again symbol))
        (check (eq status-again :internal))))
    ;; EXPORT changes the status
    (export (find-symbol "X" p) p)
    (check (eq (symbol-status "X" p) :external))
    (unexport (find-symbol "X" p) p)
    (check (eq (symbol-status "X" p) :internal)))
  ;; from CS, CAR is inherited from COMMON-LISP; a keyword is external in KEYWORD
  (check (eq (symbol-status "CAR" :cs) :inherited))
  (check (eq (symbol-status "CAR" :common-lisp) :external))
  ;; the READER interns: a keyword nobody has written yet appears when it is first read
  (check (eq (symbol-status "CH12-NEVER-READ" :keyword) nil))
  (read-from-string ":ch12-never-read")
  (check (eq (symbol-status "CH12-NEVER-READ" :keyword) :external))
  (unintern (find-symbol "CH12-NEVER-READ" :keyword) :keyword)
  (intern "CH12-KEYWORD-STATUS" :keyword)
  (check (eq (symbol-status "CH12-KEYWORD-STATUS" :keyword) :external))
  (unintern (find-symbol "CH12-KEYWORD-STATUS" :keyword) :keyword))
(deftest test-use-import-export
  (with-scratch-package (a)
    (with-scratch-package (b)
      (let ((x (intern "X" a)) (y (intern "Y" a)))
        (export x a)
        ;; B does not see X until it uses A, and then only the exported one, as :inherited
        (check (null (find-symbol "X" b)))
        (use-package a b)
        (check (eq (find-symbol "X" b) x))
        (check (eq (symbol-status "X" b) :inherited))
        (check (null (find-symbol "Y" b)))              ; Y is internal to A
        (check (equal (package-use-list b) (list a)))
        (check (equal (package-used-by-list a) (list b)))
        (unuse-package a b)
        (check (null (find-symbol "X" b)))
        ;; IMPORT makes any symbol accessible, as INTERNAL; the home package does not change
        (import y b)
        (check (eq (find-symbol "Y" b) y))
        (check (eq (symbol-status "Y" b) :internal))
        (check (eq (symbol-package y) a))))))
(deftest test-name-conflicts-and-shadowing
  (with-scratch-package (a)
    (with-scratch-package (b)
      (export (intern "X" a) a)
      (let ((own (intern "X" b)))
        ;; B already has its own X: using A would make two different X accessible
        (check (handler-case (progn (use-package a b) nil) (package-error () t)))
        (check (null (package-use-list b)))            ; the failed USE-PACKAGE changed nothing
        (check (eq (find-symbol "X" b) own))
        ;; The documented resolutions: shadow (keep B's), or shadowing-import (take A's)
        (shadow "X" b)
        (check (eq (find-symbol "X" b) own))
        (check (member own (package-shadowing-symbols b)))
        (use-package a b)
        (check (eq (find-symbol "X" b) own))
        (check (not (eq (find-symbol "X" b) (find-symbol "X" a))))
        (shadowing-import (find-symbol "X" a) b)
        (check (eq (find-symbol "X" b) (find-symbol "X" a)))
        ;; the displaced symbol is no longer accessible in B
        (check (null (symbol-package own)))))))

(deftest test-shadow-creates-a-fresh-symbol-when-needed
  (with-scratch-package (b :use (list (find-package :common-lisp)))
    ;; CAR is inherited; SHADOW gives B its own CAR, a different symbol
    (check (eq (find-symbol "CAR" b) 'car))
    (shadow "CAR" b)
    (check (not (eq (find-symbol "CAR" b) 'car)))
    (check (eq (symbol-status "CAR" b) :internal))
    (check (eq (symbol-package (find-symbol "CAR" b)) b))
    ;; and the shadowing symbol is NOT the function CL:CAR
    (check (not (fboundp (find-symbol "CAR" b))))))
(deftest test-unintern-and-deletion
  (with-scratch-package (p)
    (let ((s (intern "GONE" p)))
      (check (unintern s p))
      (check (null (find-symbol "GONE" p)))
      (check (null (symbol-package s)))               ; the symbol survives, homeless
      (check (not (unintern s p)))))                  ; second time: nothing to remove
  (let ((name nil))
    (with-scratch-package (p)
      (setf name (package-name p))
      (check (find-package name)))
    (check (null (find-package name)))))
(deftest test-printing-depends-on-the-current-package
  (with-scratch-package (a)
    (with-scratch-package (b)
      (let ((internal (intern "HIDDEN" a))
            (external (intern "SHOWN" a)))
        (export external a)
        (with-standard-io-syntax
          (let ((*package* a))
            (check (string= (prin1-to-string internal) "HIDDEN"))
            (check (string= (prin1-to-string external) "SHOWN")))
          (let ((*package* b))
            (check (string= (prin1-to-string internal)
                            (format nil "~A::HIDDEN" (package-name a))))
            (check (string= (prin1-to-string external)
                            (format nil "~A:SHOWN" (package-name a)))))
          (check (string= (prin1-to-string :key) ":KEY"))
          (check (string= (prin1-to-string (make-symbol "G")) "#:G"))
          ;; *PRINT-READABLY* (true under standard syntax) overrides *PRINT-GENSYM*:
          (let ((*print-gensym* nil))
            (check (string= (prin1-to-string (make-symbol "G")) "#:G")))
          (let ((*print-gensym* nil) (*print-readably* nil))
            (check (string= (prin1-to-string (make-symbol "G")) "G"))))))))
(deftest test-package-lock-is-implementation-specific
  ;; SBCL: COMMON-LISP is locked. Interning a NEW symbol there is a PACKAGE-ERROR.
  ;; (The standard says the consequences are undefined; this is what SBCL does.)
  (check (handler-case (progn (intern "CS-CH12-NEW-SYMBOL" :common-lisp) nil)
           (package-error () t)))
  (check (null (find-symbol "CS-CH12-NEW-SYMBOL" :common-lisp)))
  ;; Redefining a standard function is refused as well:
  (check (handler-case (progn (eval '(defun car (x) x)) nil) (error () t)))
  (check (equal (car '(1 2)) 1)))
(deftest test-defpackage
  (let ((name "CS-CH12-DEFPACKAGE-DEMO"))
    (when (find-package name) (delete-package name))
    (unwind-protect
         (progn
           (eval `(defpackage ,name
                    (:use :common-lisp)
                    (:export "PUBLIC-ONE" "PUBLIC-TWO")
                    (:shadow "FIRST")
                    (:import-from :cs "FOR-ALL")))
           (let ((package (find-package name)))
             (check (eq (symbol-status "PUBLIC-ONE" package) :external))
             (check (eq (symbol-status "PUBLIC-TWO" package) :external))
             (check (eq (symbol-status "FIRST" package) :internal))
             (check (not (eq (find-symbol "FIRST" package) 'first)))
             (check (eq (find-symbol "FOR-ALL" package) 'for-all))
             (check (eq (symbol-status "FOR-ALL" package) :internal))
             (check (eq (symbol-status "CAR" package) :inherited))
             ;; DEFPACKAGE creates the exported symbols even though nothing defines them
             (check (equal (sort (mapcar #'symbol-name
                                         (let ((names '()))
                                           (do-external-symbols (s package names) (push s names))))
                                 #'string<)
                           '("PUBLIC-ONE" "PUBLIC-TWO")))))
      (when (find-package name) (delete-package name)))))
(deftest test-load-rebinds-package
  ;; LOAD binds *PACKAGE* (and *READTABLE*), so an IN-PACKAGE inside a file does not leak.
  (let ((file (format nil "/tmp/cs-ch12-load-~D.lisp" (random 1000000 (make-random-state t))))
        (name "CS-CH12-LOAD-DEMO"))
    (when (find-package name) (delete-package name))
    (make-package name :use '(:common-lisp))
    (unwind-protect
         (progn
           (with-open-file (out file :direction :output :if-exists :supersede)
             (format out "(in-package ~S)~%(defparameter cl-user::*ch12-seen-package* *package*)~%"
                     name))
           (let ((before *package*))
             (load file)
             (check (eq *package* before))
             (check (string= (package-name (symbol-value 'cl-user::*ch12-seen-package*)) name))))
      (ignore-errors (delete-file file))
      (makunbound 'cl-user::*ch12-seen-package*)
      (delete-package name))))

(deftest test-in-package-is-evaluated-at-all-three-times
  ;; The standard says IN-PACKAGE is (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE) ...).
  ;; The printed shape of the expansion is SBCL's; the head and situations are the claim.
  (let ((expansion (macroexpand-1 '(in-package :cs))))
    (check (eq (first expansion) 'eval-when))
    (check (equal (second expansion) '(:compile-toplevel :load-toplevel :execute)))))
(defparameter *name-characters*
  (coerce (list #\A #\B #\z #\a #\0 #\1 #\- #\_ #\Space #\: #\| #\\ #\( #\) #\' #\" #\; #\. #\#
                #\, #\` #\Tab #\Newline (code-char 233) (code-char 955))
          'simple-string)
  "Characters that stress the printer: case, digits, whitespace, every delimiter, a colon,
a bar, a backslash, a dot, and two non-ASCII letters.")

(defun gen-symbol-name (&optional (max-length 8))
  (lambda (rng)
    (let ((name (make-string (random-below rng (1+ max-length)))))
      (dotimes (i (length name) name)
        (setf (char name i)
              (char *name-characters* (random-below rng (length *name-characters*))))))))

(defun read-symbol-in (text package)
  "Read TEXT under standard syntax with *PACKAGE* bound to PACKAGE; one form."
  (with-standard-io-syntax
    (let ((*package* package))
      (values (read-from-string text)))))

(defun print-symbol-in (symbol package)
  (with-standard-io-syntax
    (let ((*package* package))
      (prin1-to-string symbol))))
(deftest test-package-properties-on-random-names
  (with-scratch-package (p)
    (with-scratch-package (q)
      (let ((*property-trials* 400))
        ;; 1. interning is idempotent, and the second call reports :INTERNAL
        (check (for-all ((name (gen-symbol-name)))
                 (let ((first (intern name p)))
                   (multiple-value-bind (again status) (intern name p)
                     (and (eq first again) (eq status :internal))))))
        ;; 2. FIND-SYMBOL agrees with INTERN, and the symbol keeps its exact name
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (and (eq symbol (find-symbol name p))
                        (string= (symbol-name symbol) name)
                        (eq (symbol-package symbol) p)))))
        ;; 3. the same name in two packages gives two symbols
        (check (for-all ((name (gen-symbol-name)))
                 (not (eq (intern name p) (intern name q)))))
        ;; 4. print then read finds the SAME symbol (Chapter 11's round trip, now for symbols)
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (eq symbol (read-symbol-in (print-symbol-in symbol p) p)))))
        ;; 5. ... also from another package, where the printer must qualify the name
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (eq symbol (read-symbol-in (print-symbol-in symbol q) q)))))
        ;; 5b. the text depends on the current package: unqualified at home, qualified elsewhere
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (string/= (print-symbol-in symbol p) (print-symbol-in symbol q)))))
        ;; 6. an external symbol, read back through a package that uses its home package.
        ;; A third, empty package R does the using, so no name can already be there.
        (with-scratch-package (r)
          (use-package p r)
          (check (for-all ((name (gen-symbol-name)))
                   (let ((symbol (intern name p)))
                     (export symbol p)
                     (and (eq symbol (find-symbol name r))
                          (eq (symbol-status name r) :inherited)
                          (eq symbol (read-symbol-in (print-symbol-in symbol r) r))))))
          (unuse-package p r))))))

(deftest test-the-name-generator
  ;; a property test is only as good as its generator: check that it covers what it claims
  (let ((rng (make-rng 99)) (lengths '()) (seen '()))
    (dotimes (i 2000)
      (let ((name (funcall (gen-symbol-name) rng)))
        (pushnew (length name) lengths)
        (loop for c across name do (pushnew c seen))))
    (check (equal (sort (copy-list lengths) #'<) '(0 1 2 3 4 5 6 7 8)))
    (check (every (lambda (c) (member c seen)) (coerce *name-characters* 'list)))))

(deftest test-reader-upcases-and-bars-preserve
  (with-scratch-package (p)
    (check (for-all ((name (gen-symbol-name 6)))
             ;; a token made of letters only reads as the UPCASED name
             (let ((letters (remove-if-not #'alpha-char-p (remove-if (lambda (c) (> (char-code c) 127)) name))))
               (or (zerop (length letters))
                   (string= (symbol-name (read-symbol-in letters p)) (string-upcase letters))))))
    ;; bars preserve the text exactly; the only characters needing a backslash inside are | and \
    (check (for-all ((name (gen-symbol-name 6)))
             (let ((escaped (with-output-to-string (out)
                              (write-char #\| out)
                              (loop for c across name
                                    do (when (find c "|\\") (write-char #\\ out))
                                       (write-char c out))
                              (write-char #\| out))))
               (string= (symbol-name (read-symbol-in escaped p)) name))))))
(defun defined-symbol-p (symbol)
  "Does SYMBOL name anything: a variable, a function or macro, or a class (which includes
structures and conditions)? DEFTYPE names and declaration identifiers cannot be detected
portably, so they are reported as undefined."
  (or (boundp symbol) (fboundp symbol) (and (find-class symbol nil) t)))

(defun undefined-exports (package)
  "The exported symbols of PACKAGE that name nothing. Run it AFTER the system is loaded:
a misspelled export is a typo that DEFPACKAGE accepts without complaint."
  (let ((missing '()))
    (do-external-symbols (symbol package (sort missing #'string< :key #'symbol-name))
      (unless (defined-symbol-p symbol)
        (push symbol missing)))))
(deftest test-undefined-exports
  (with-scratch-package (p)
    (let ((function-name (intern "GOOD-FUNCTION" p))
          (variable-name (intern "*GOOD-VARIABLE*" p))
          (class-name (intern "GOOD-CLASS" p))
          (typo (intern "GOOD-FUNCTON" p))
          (macro-name (intern "GOOD-MACRO" p)))
      (dolist (s (list function-name variable-name class-name typo macro-name))
        (export s p))
      (check (equal (undefined-exports p) (sort (list function-name variable-name class-name typo macro-name) #'string< :key #'symbol-name)))
      (setf (symbol-function function-name) #'identity)
      (setf (symbol-value variable-name) 1)
      (eval `(defclass ,class-name () ()))
      (eval `(defmacro ,macro-name () nil))
      (check (equal (undefined-exports p) (list typo)))))
  )

(deftest test-undefined-exports-limits
  ;; What the check CANNOT see: lambda-list keywords, declaration identifiers, optimization
  ;; qualities, and type names made by DEFTYPE or built in as pure type specifiers.
  (let ((missing (undefined-exports :common-lisp)))
    (check (every (lambda (name) (member name missing))
                  '(&rest &key optimize speed ignore declare boolean signed-byte keyword)))
    (check (notany (lambda (name) (member name missing)) '(car list *package* pi t nil integer)))))
