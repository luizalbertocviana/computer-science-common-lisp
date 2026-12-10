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
