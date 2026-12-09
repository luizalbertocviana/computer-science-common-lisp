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
