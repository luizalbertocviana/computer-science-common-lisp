(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *operators*
    (list (cons '+ #'+) (cons '- #'-) (cons '* #'*) (cons '/ #'/) (cons 'expt #'expt))
    "The operator table: the only place where operator meaning is defined.")

  (defun evaluate (expression &optional environment)
    "The value of EXPRESSION; ENVIRONMENT is an alist of (variable . number)."
    (cond ((numberp expression) expression)
          ((symbolp expression)
           (let ((binding (assoc expression environment)))
             (unless binding (error "Unbound variable ~S" expression))
             (cdr binding)))
          ((consp expression)
           (let ((function (cdr (assoc (first expression) *operators*))))
             (unless function (error "Unknown operator ~S" (first expression)))
             (apply function
                    (mapcar (lambda (argument) (evaluate argument environment))
                            (rest expression)))))
          (t (error "Not an expression: ~S" expression))))

  (defun derivative (expression variable)
    "A NEW expression: the derivative of EXPRESSION with respect to VARIABLE.
Not simplified; see SIMPLIFY."
    (cond ((numberp expression) 0)
          ((symbolp expression) (if (eq expression variable) 1 0))
          (t
           (destructuring-bind (operator &rest arguments) expression
             (flet ((d (e) (derivative e variable)))
               (case operator
                 (+ `(+ ,@(mapcar #'d arguments)))
                 (- `(- ,@(mapcar #'d arguments)))
                 (* `(+ ,@(loop for i from 0 below (length arguments)
                                collect `(* ,@(loop for a in arguments
                                                    for j from 0
                                                    collect (if (= i j) (d a) a))))))
                 (expt
                  (destructuring-bind (base exponent) arguments
                    (unless (integerp exponent)
                      (error "DERIVATIVE: exponent ~S must be an integer literal" exponent))
                    (if (zerop exponent)
                        0
                        `(* ,exponent (expt ,base ,(1- exponent)) ,(d base)))))
                 (t (error "DERIVATIVE: no rule for operator ~S" operator))))))))

  (defun simplify-sum (arguments)
    (let ((constant (reduce #'+ (remove-if-not #'numberp arguments)))
          (terms (remove-if #'numberp arguments)))
      (cond ((null terms) constant)
            ((and (zerop constant) (null (rest terms))) (first terms))
            ((zerop constant) `(+ ,@terms))
            (t `(+ ,@terms ,constant)))))

  (defun simplify-product (arguments)
    (let ((constant (reduce #'* (remove-if-not #'numberp arguments)))
          (terms (remove-if #'numberp arguments)))
      (cond ((zerop constant) 0)
            ((null terms) constant)
            ((and (= constant 1) (null (rest terms))) (first terms))
            ((= constant 1) `(* ,@terms))
            (t `(* ,constant ,@terms)))))

  (defun simplify (expression)
    "A semantically equal expression with constants folded and 0/1 identities removed."
    (if (atom expression)
        expression
        (let ((operator (first expression))
              (arguments (mapcar #'simplify (rest expression))))
          (cond ((and arguments (every #'numberp arguments)
                      (member operator '(+ - * expt)))
                 (apply (cdr (assoc operator *operators*)) arguments))
                ((eq operator '+) (simplify-sum arguments))
                ((eq operator '*) (simplify-product arguments))
                ((eq operator 'expt)
                 (destructuring-bind (base exponent) arguments
                   (cond ((eql exponent 0) 1)
                         ((eql exponent 1) base)
                         (t `(expt ,base ,exponent)))))
                (t (cons operator arguments)))))))
(deftest test-evaluate
  (check (= (evaluate '(+ 1 (* 2 3))) 7))
  (check (= (evaluate '(+ (* 2 x) 1) '((x . 5))) 11))
  (check (= (evaluate '(/ 1 3)) 1/3))                       ; exact rationals
  (check (= (evaluate 42) 42))
  (check (handler-case (progn (evaluate 'y) nil) (error () t)))          ; unbound
  (check (handler-case (progn (evaluate '(sqrt 4)) nil) (error () t)))   ; unknown op
  (check (handler-case (progn (evaluate "text") nil) (error () t))))

(deftest test-derivative-and-simplify
  (check (equal (simplify '(+ (* 1 x) (* 0 y) (expt x 1) (+ 2 3))) '(+ x x 5)))
  (check (equal (simplify (derivative '(+ (expt x 3) (* 2 x)) 'x))
                '(+ (* 3 (expt x 2)) 2)))
  (check (equal (simplify (derivative 7 'x)) 0))
  (check (equal (simplify (derivative '(* x x) 'x)) '(+ x x)))
  (check (handler-case (progn (derivative '(/ x 2) 'x) nil) (error () t)))
  ;; Simplification preserves meaning, over a grid of environments:
  (let ((expression '(+ (* 1 x) (* 0 y) (expt x 1) (+ 2 3) (* 2 (* 3 y)))))
    (check (every (lambda (env)
                    (= (evaluate expression env)
                       (evaluate (simplify expression) env)))
                  (loop for x from -3 to 3
                        append (loop for y from -3 to 3
                                     collect `((x . ,x) (y . ,y))))))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun check-expression (name expression parameters)
    "Signal an error unless EXPRESSION uses only known operators and PARAMETERS."
    (labels ((walk (e)
               (cond ((numberp e) t)
                     ((symbolp e)
                      (unless (member e parameters)
                        (error "~S: unbound variable ~S in ~S" name e expression)))
                     ((consp e)
                      (unless (assoc (first e) *operators*)
                        (error "~S: unknown operator ~S in ~S" name (first e) expression))
                      (mapc #'walk (rest e)))
                     (t (error "~S: not an expression: ~S" name e)))))
      (walk expression))))

(defmacro define-expression-function (name parameters expression)
  "Define NAME as a compiled function computing EXPRESSION. The expression is
checked at macroexpansion time and remembered for later transformation."
  (check-expression name expression parameters)
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (get ',name 'expression) '(,parameters ,expression)))
     (defun ,name ,parameters
       (declare (ignorable ,@parameters))
       ,expression)))

(defmacro define-derivative (new-name old-name variable)
  "Define NEW-NAME as the derivative of the expression function OLD-NAME.
The symbolic differentiation happens when the macro expands, once."
  (destructuring-bind (parameters expression)
      (or (get old-name 'expression)
          (error "DEFINE-DERIVATIVE: ~S is not an expression function" old-name))
    `(define-expression-function ,new-name ,parameters
       ,(simplify (derivative expression variable)))))

(define-expression-function polynomial (x) (+ (expt x 3) (* 2 x)))
(define-derivative polynomial-slope polynomial x)

(deftest test-expression-macros
  (check (= (polynomial 2) 12))
  (check (= (polynomial-slope 2) 14))                         ; 3x^2 + 2 at x = 2
  ;; The derivative was computed at macroexpansion time:
  (check (equal (macroexpand-1 '(define-derivative polynomial-slope polynomial x))
                '(define-expression-function polynomial-slope (x)
                  (+ (* 3 (expt x 2)) 2))))
  ;; Compare against a central difference, exactly, in rational arithmetic:
  (let ((h 1/1000))
    (check (< (abs (- (polynomial-slope 2)
                      (/ (- (polynomial (+ 2 h)) (polynomial (- 2 h))) (* 2 h))))
              1/100000)))
  ;; Compile-time analysis of the object language:
  (check (handler-case
             (progn (macroexpand-1 '(define-expression-function f (x) (+ x y))) nil)
           (error () t)))                                     ; unbound variable
  (check (handler-case
             (progn (macroexpand-1 '(define-expression-function f (x) (sqrt x))) nil)
           (error () t)))                                     ; unknown operator
  (check (handler-case
             (progn (macroexpand-1 '(define-derivative d unknown-function x)) nil)
           (error () t))))
