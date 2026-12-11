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
