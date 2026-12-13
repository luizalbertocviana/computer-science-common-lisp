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
;; 17.2
(deftest test-solution-17-2
  (let ((*gensym-counter* 40))
    (check (equal (list (symbol-name (gensym))
                        (symbol-name (gensym "A"))
                        (symbol-name (make-symbol "A"))
                        (symbol-name (gensym)))
                  '("G40" "A41" "A" "G42")))
    (check (= *gensym-counter* 43))))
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
(deftest test-solution-17-4
  (check (= (funcall (alambda (n) (if (<= n 1) 1 (* n (self (1- n))))) 5) 120))
  ;; the inner SELF hides the outer one, as the inner IT hid the outer IT
  (check (equal (funcall (alambda (n) (if (zerop n) (list :outer) (funcall (alambda (m) (if (zerop m) (list :inner) (self (1- m)))) n))) 3)
                '(:inner)))
  (check (equal (hygiene-report 'alambda '(n) '(self n)) '(:capture nil :duplicated nil))))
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
