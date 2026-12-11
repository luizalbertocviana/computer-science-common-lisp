(in-package :cs)
(defmacro my-when (test &body body)
  "Evaluate BODY if TEST is true; return its last value, or NIL."
  `(if ,test (progn ,@body)))

(defmacro my-unless (test &body body)
  "Evaluate BODY unless TEST is true."
  `(if ,test nil (progn ,@body)))

(defmacro form-symbol-p (form)
  "Expands to T if the FORM written as the argument is a symbol, else NIL. A demonstration
that a macro receives forms, not values: it can look at the text of its argument."
  (symbolp form))

(defmacro local-macro-p (name &environment environment)
  "Expands to T if NAME is a macro in the lexical environment of the call, else NIL."
  (and (macro-function name environment) t))

(defmacro whole-form (&whole form &rest arguments)
  "Expands to the quoted form of the call itself."
  (declare (ignore arguments))
  `',form)

(defmacro destructure-demo ((first &optional (second 0)) (&key (key :none)) &body body)
  "Nested lambda lists in a macro: the macro call's STRUCTURE is the syntax."
  `(list ',first ',second ',key ',body))
(deftest test-a-macro-is-a-function-from-forms-to-forms
  ;; the expansion is data, and equal to what we wrote in the backquote
  (check (equal (macroexpand-1 '(my-when a b c)) '(if a (progn b c))))
  (check (equal (macroexpand-1 '(my-unless a b)) '(if a nil (progn b))))
  ;; MACROEXPAND-1 returns a second value: was it a macro form?
  (check (equal (multiple-value-list (macroexpand-1 '(my-when a b))) '((if a (progn b)) t)))
  (check (equal (multiple-value-list (macroexpand-1 '(+ 1 2))) '((+ 1 2) nil)))
  (check (equal (multiple-value-list (macroexpand-1 'x)) '(x nil)))
  ;; a macro function takes the whole FORM and an environment, and returns the expansion
  (let ((expander (macro-function 'my-when)))
    (check (functionp expander))
    (check (equal (funcall expander '(my-when test body) nil) '(if test (progn body)))))
  (check (null (macro-function 'car)))                       ; a function
  (check (null (macro-function 'if)))                        ; a special operator
  ;; MACROEXPAND repeats until the head is not a macro; MACROEXPAND-1 does one step
  (check (equal (macroexpand '(my-unless a b)) '(if a nil (progn b))))
  (check (equal (macroexpand-1 '(my-unless a b)) '(if a nil (progn b))))
  ;; neither looks inside subforms: a macro call nested in a function call is not expanded
  (check (equal (macroexpand '(list (my-when a b))) '(list (my-when a b))))
  ;; the arguments are NOT evaluated: a body that would signal an error is never run
  (check (null (my-when nil (error "never evaluated"))))
  (check (eq (my-unless nil :ran) :ran))
  (check (eql (my-when t 1 2 3) 3))
  (check (null (my-when nil 1))))

(deftest test-macros-see-forms-not-values
  (let ((y 1))
    (declare (ignorable y))
    (check (eq (form-symbol-p y) t))                          ; the form Y is a symbol
    (check (eq (form-symbol-p 5) nil))
    (check (eq (form-symbol-p (+ 1 2)) nil))                  ; a list, though its value is 3
    (check (eq (form-symbol-p 'y) nil)))                      ; (quote y) is a list
  ;; the call has been replaced by the macro's answer, before the program runs
  (check (eq (macroexpand-1 '(form-symbol-p y)) t))
  (check (equal (whole-form a (b c) :d) '(whole-form a (b c) :d)))
  (check (equal (destructure-demo (a b) (:key k) x y) '(a b k (x y))))
  (check (equal (destructure-demo (a) () x) '(a 0 :none (x))))
  ;; a call that does not match the lambda list is an error at EXPANSION time
  (check (handler-case (progn (macroexpand-1 '(destructure-demo a () x)) nil) (error () t)))
  (check (handler-case (progn (macroexpand-1 '(destructure-demo (a b c) () x)) nil) (error () t))))

(deftest test-the-environment-argument
  (check (eq (local-macro-p anything) nil))                   ; not a macro anywhere
  (check (eq (local-macro-p when) t))                         ; a global macro
  (check (eq (macrolet ((local-one () 1)) (local-macro-p local-one)) t))
  (check (eq (macrolet ((local-one () 1)) (local-macro-p other)) nil))
  ;; SBCL's package lock refuses to define a local macro named like a COMMON-LISP macro
  (check (eq (first (safe-eval-outcome (lambda () (eval '(macrolet ((when () 1)) 1))))) :error)))
(deftest test-backquote
  (let ((x 1) (xs (list 2 3)) (y 'sym))
    ;; a template is quoted except for what is marked
    (check (equal `(a b c) '(a b c)))
    (check (equal `(a ,x b) '(a 1 b)))                        ; , inserts a VALUE
    (check (equal `(a ,xs b) '(a (2 3) b)))                   ; as ONE element
    (check (equal `(a ,@xs b) '(a 2 3 b)))                    ; ,@ splices the ELEMENTS
    (check (equal `(,@xs) '(2 3)))
    (check (equal `(,@xs ,@xs) '(2 3 2 3)))
    (check (equal `(a (b ,x) (c (d ,y))) '(a (b 1) (c (d sym)))))   ; nesting
    (check (equal `(a . ,x) '(a . 1)))                        ; in the cdr position
    (check (equal `(a ,@xs . ,x) '(a 2 3 . 1)))
    (check (equal `,x 1))
    (check (equal `(,x ,(+ x 1) ,(list x)) '(1 2 (1))))       ; any expression after a comma
    ;; the template is just a way to write LIST, CONS and APPEND calls
    (check (equal `(a ,x ,@xs) (append (list 'a x) xs)))
    (check (equal `(a ,x ,@xs b) (append (list 'a x) xs (list 'b)))))
  ;; ,@ needs a LIST; splicing NIL adds nothing
  (check (equal `(a ,@nil b) '(a b)))
  ;; (through SAFE-EVAL-OUTCOME: the compiler warns about the splice of a non-list)
  (check (eq (first (safe-eval-outcome (lambda () (eval '(let ((n 5)) `(a ,@n b)))))) :error))
  ;; the last ,@ may SHARE its list with the result (the standard permits it; SBCL does it)
  (let ((tail (list 8 9)))
    (check (eq (cdr `(a ,@tail)) tail))
    (check (not (eq (cdr `(a ,@tail b)) tail))))
  ;; ,. is the destructive splice: it may reuse the cells of a list nobody else holds
  (let ((fresh (list 1 2)))
    (check (equal `(a ,.fresh b) '(a 1 2 b))))
  ;; a COMMA outside a backquote is a reader error
  (check (handler-case (read-from-string "(a ,b)") (error () t))))
(defun equal-modulo-gensyms (a b)
  "True if forms A and B are EQUAL once their uninterned symbols are matched one to one: the
right comparison for the expansion of a macro that uses GENSYM, whose names differ per call."
  (let ((mapping '()))
    (labels ((same (x y)
               (cond ((and (consp x) (consp y))
                      (and (same (car x) (car y)) (same (cdr x) (cdr y))))
                     ((and (symbolp x) (symbolp y) (null (symbol-package x)) (null (symbol-package y)))
                      (let ((pair (assoc x mapping)))
                        (cond (pair (eq (cdr pair) y))
                              ((rassoc y mapping) nil)               ; Y already stands for another
                              (t (push (cons x y) mapping) t))))
                     (t (equal x y)))))
      (same a b))))
(deftest test-equal-modulo-gensyms
  (let ((g1 (gensym)) (g2 (gensym)) (g3 (gensym)))
    (check (equal-modulo-gensyms `(let ((,g1 1)) ,g1) `(let ((,g2 1)) ,g2)))
    (check (equal-modulo-gensyms '(a b (c d)) '(a b (c d))))
    (check (not (equal-modulo-gensyms `(let ((,g1 1)) ,g1) `(let ((,g2 1)) ,g3))))   ; not consistent
    (check (not (equal-modulo-gensyms `(,g1 ,g2) `(,g3 ,g3))))                      ; two names, one
    (check (not (equal-modulo-gensyms `(,g1 ,g1) `(,g2 ,g3))))                      ; one name, two
    (check (not (equal-modulo-gensyms `(let ((,g1 1)) ,g1) '(let ((x 1)) x))))      ; interned vs not
    (check (not (equal-modulo-gensyms '(a b) '(a c))))
    (check (not (equal-modulo-gensyms '(a b) '(a b c))))
    (check (equal-modulo-gensyms nil nil))))
(defmacro while (test &body body)
  "Repeat BODY while TEST is true; return NIL. (RETURN) leaves the loop."
  `(loop (unless ,test (return))
         ,@body))

(defmacro until (test &body body)
  "Repeat BODY until TEST is true; return NIL. TEST is checked before each pass."
  `(loop (when ,test (return))
         ,@body))

(defmacro my-or (&rest forms)
  "Return the first non-NIL value among FORMS, evaluating each at most once and stopping at the
first success. The last form is returned as it is (its values and tail position are kept)."
  (cond ((null forms) nil)
        ((null (rest forms)) (first forms))
        (t (let ((value (gensym "VALUE")))
             `(let ((,value ,(first forms)))
                (if ,value ,value (my-or ,@(rest forms))))))))

(defmacro my-and (&rest forms)
  (cond ((null forms) t)
        ((null (rest forms)) (first forms))
        (t `(if ,(first forms) (my-and ,@(rest forms)) nil))))

(defmacro my-cond (&rest clauses)
  (if (null clauses)
      nil
      (destructuring-bind ((test &rest body) &rest more) clauses
        (if body
            `(if ,test (progn ,@body) (my-cond ,@more))
            (let ((value (gensym "VALUE")))                      ; (test) alone returns TEST's value
              `(let ((,value ,test))
                 (if ,value ,value (my-cond ,@more))))))))

(defmacro naive-swap (a b)
  "WRONG: introduces a variable named TMP into the caller's code. Kept to be tested."
  `(let ((tmp ,a))
     (setf ,a ,b
           ,b tmp)))

(defmacro my-swap (a b)
  "Swap two VARIABLES. (For general places use ROTATEF: Chapter 23.)"
  (let ((tmp (gensym "TMP")))
    `(let ((,tmp ,a))
       (setf ,a ,b
             ,b ,tmp))))
(defvar *ch16-trace* '())

(defun trace-form (tag value)
  "A form that records TAG when evaluated and then yields VALUE."
  `(progn (push ,tag *ch16-trace*) ,value))

(deftest test-while-and-until
  (let ((n 0) (seen '()))
    (while (< n 3) (push n seen) (incf n))
    (check (equal seen '(2 1 0)))
    (check (null (while nil (error "not run")))))
  (let ((n 0))
    (until (>= n 3) (incf n))
    (check (= n 3)))
  (let ((n 0))
    (check (null (until t (incf n))))
    (check (= n 0)))                                             ; the test is first
  ;; (RETURN) works because the expansion is a LOOP, which establishes a NIL block
  (let ((n 0))
    (while t (incf n) (when (= n 5) (return)))
    (check (= n 5)))
  ;; the test form is evaluated again on every pass, not once
  (let ((tests 0) (n 0))
    (while (progn (incf tests) (< n 4)) (incf n))
    (check (= tests 5)))
  (check (equal-modulo-gensyms (macroexpand-1 '(while a b c)) '(loop (unless a (return)) b c))))

(deftest test-recursive-macros
  ;; the expansions
  (check (null (macroexpand-1 '(my-or))))
  (check (eq (macroexpand-1 '(my-or a)) 'a))
  (check (equal-modulo-gensyms (macroexpand-1 '(my-or a b c))
                               (let ((g (gensym)))
                                 `(let ((,g a)) (if ,g ,g (my-or b c))))))
  (check (eq (macroexpand-1 '(my-and)) t))
  (check (equal (macroexpand-1 '(my-and a b c)) '(if a (my-and b c) nil)))
  (check (null (macroexpand-1 '(my-cond))))
  (check (equal (macroexpand-1 '(my-cond (a b) (c d))) '(if a (progn b) (my-cond (c d)))))
  ;; the full expansion is a finite tree: the recursion stops at the base case
  (check (equal (macroexpand '(my-and a)) 'a))
  ;; behavior: values, short-circuiting, and single evaluation
  (check (eq (my-or nil nil :c) :c))
  (check (null (my-or)))
  (check (eql (my-or nil 7) 7))
  (check (eq (my-and) t))
  (check (eql (my-and 1 2 3) 3))
  (check (null (my-and 1 nil 3)))
  (check (eq (my-cond ((= 1 2) :a) (nil) (t :c)) :c))
  (check (eql (my-cond ((+ 1 2))) 3))                          ; a clause with only a test
  (check (null (my-cond (nil 1))))
  (let ((count 0))
    (my-or nil (progn (incf count) nil) (progn (incf count) :x) (progn (incf count) :y))
    (check (= count 2)))                                       ; the third form is never evaluated
  ;; the last form keeps its multiple values (tail position)
  (check (equal (multiple-value-list (my-or nil (values 1 2))) '(1 2)))
  (check (equal (multiple-value-list (my-and t (values 1 2))) '(1 2)))
  ;; an inner temporary does not capture a user variable named like it (it is a gensym)
  (check (eql (let ((value 5)) (my-or nil value)) 5)))

(deftest test-recursive-macros-against-the-standard-ones
  ;; the same random forms through MY-OR/OR, MY-AND/AND, MY-COND/COND: same value, same trace
  (let ((*property-trials* 300))
    (flet ((run (operator forms)
             (setf *ch16-trace* '())
             (let ((value (eval `(,operator ,@forms))))
               (list value (reverse *ch16-trace*)))))
      (check (for-all ((spec (lambda (rng)
                               (loop for i below (random-below rng 6)
                                     collect (list i (nth (random-below rng 4) '(nil 1 2 :k)))))))
               (let ((forms (mapcar (lambda (s) (trace-form (first s) (second s))) spec)))
                 (and (equal (run 'my-or forms) (run 'or forms))
                      (equal (run 'my-and forms) (run 'and forms))))))
      (check (for-all ((spec (lambda (rng)
                               (loop for i below (random-below rng 5)
                                     collect (list i (nth (random-below rng 3) '(nil 1 2))
                                                   (random-below rng 2))))))
               (let ((clauses (mapcar (lambda (s)
                                        (list (trace-form (first s) (second s))
                                              (if (zerop (third s)) :body `(quote ,(first s)))))
                                      spec)))
                 (equal (run 'my-cond clauses) (run 'cond clauses))))))))

(deftest test-variable-capture-and-the-fix
  ;; the naive swap introduces TMP into the user's code; a user variable called TMP is captured
  (check (equal (let ((tmp 1) (other 2)) (naive-swap tmp other) (list tmp other)) '(1 2)))   ; NOT swapped
  (check (equal (let ((a 1) (b 2)) (naive-swap a b) (list a b)) '(2 1)))                      ; works until then
  ;; the gensym version has no such problem
  (check (equal (let ((tmp 1) (other 2)) (my-swap tmp other) (list tmp other)) '(2 1)))
  (check (equal-modulo-gensyms (macroexpand-1 '(my-swap a b))
                               (let ((g (gensym))) `(let ((,g a)) (setf a b b ,g)))))
  ;; two expansions use two different temporaries
  (let ((e1 (macroexpand-1 '(my-swap a b))) (e2 (macroexpand-1 '(my-swap a b))))
    (check (not (eq (first (first (second e1))) (first (first (second e2))))))))
(defvar *phase-log* '()
  "Records, in order, what ran at which time in the files of the phase tests.")

(defvar *temporary-counter* 0)

(defun call-with-temporary-source (source function)
  "Write SOURCE (a string) to a temporary file and call FUNCTION with its pathname and the
pathname of a fasl beside it. Both files are deleted afterwards."
  (let* ((stem (format nil "/tmp/cs-ch16-~D-~D" (get-universal-time) (incf *temporary-counter*)))
         (source-file (concatenate 'string stem ".lisp"))
         (fasl-file (concatenate 'string stem ".fasl")))
    (with-open-file (out source-file :direction :output :if-exists :supersede)
      (write-string source out))
    (unwind-protect (funcall function source-file fasl-file)
      (ignore-errors (delete-file source-file))
      (ignore-errors (delete-file fasl-file)))))

(defun compile-file-quietly (source-file fasl-file)
  "COMPILE-FILE with all output discarded. Returns (values FAILURE-P WARNINGS-P)."
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (output warnings-p failure-p)
        (compile-file source-file :output-file fasl-file)
      (declare (ignore output))
      (values failure-p warnings-p))))

(defun load-quietly (file)
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (load file)))

(defparameter *phase-source*
  "(in-package :cs)
(eval-when (:compile-toplevel) (push :compile-time-form *phase-log*))
(eval-when (:load-toplevel) (push :load-time-form *phase-log*))
(eval-when (:execute) (push :execute-form *phase-log*))
(defmacro ch16-phase-macro () (push :macro-expanded *phase-log*) 42)
(defun ch16-phase-function () (ch16-phase-macro))
(push :plain-toplevel *phase-log*)
"
  "A file whose forms run at different times, and say so.")

(defun forget-phase-definitions ()
  (dolist (name '(ch16-phase-macro ch16-phase-function))
    (fmakunbound name)))
(deftest test-what-runs-when
  ;; COMPILE-FILE, then LOAD the fasl
  (forget-phase-definitions)
  (call-with-temporary-source
   *phase-source*
   (lambda (source fasl)
     (setf *phase-log* '())
     (multiple-value-bind (failure-p warnings-p) (compile-file-quietly source fasl)
       (check (not failure-p))
       (check (not warnings-p)))
     ;; compiling ran the :compile-toplevel form and EXPANDED the macro (inside the DEFUN);
     ;; it ran nothing else
     (check (equal (reverse *phase-log*) '(:compile-time-form :macro-expanded)))
     (setf *phase-log* '())
     (load-quietly fasl)
     ;; loading the fasl ran the :load-toplevel form and the plain top-level form; the macro
     ;; is NOT expanded again, because its expansion is already in the compiled code
     (check (equal (reverse *phase-log*) '(:load-time-form :plain-toplevel)))
     (check (eql (funcall 'ch16-phase-function) 42))
     (check (equal (reverse *phase-log*) '(:load-time-form :plain-toplevel))))) ; running: no expansion
  ;; LOAD of the SOURCE file: forms are evaluated one by one
  (forget-phase-definitions)
  (call-with-temporary-source
   *phase-source*
   (lambda (source fasl)
     (declare (ignore fasl))
     (setf *phase-log* '())
     (load-quietly source)
     (check (equal (reverse *phase-log*) '(:execute-form :macro-expanded :plain-toplevel)))
     (check (eql (funcall 'ch16-phase-function) 42))))
  (forget-phase-definitions))

(deftest test-temporary-files-are-removed
  (let ((paths nil))
    (call-with-temporary-source
     "(in-package :cs)"
     (lambda (source fasl)
       (compile-file-quietly source fasl)
       (setf paths (list source fasl))
       (check (probe-file source))
       (check (probe-file fasl))))
    (check (null (probe-file (first paths))))
    (check (null (probe-file (second paths)))))
  ;; also when the function signals an error
  (let ((path nil))
    (ignore-errors
     (call-with-temporary-source "x" (lambda (source fasl) (declare (ignore fasl))
                                       (setf path source) (error "boom"))))
    (check (and path (null (probe-file path))))))

(deftest test-a-helper-needs-eval-when-for-the-file-compiler
  (let ((without "(in-package :cs)
(defun ch16-helper (x) (list 'quote x))
(defmacro ch16-uses-helper (x) (ch16-helper x))
(defun ch16-caller () (ch16-uses-helper 5))
")
        (with "(in-package :cs)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ch16-helper (x) (list 'quote x)))
(defmacro ch16-uses-helper (x) (ch16-helper x))
(defun ch16-caller () (ch16-uses-helper 5))
"))
    (flet ((forget () (dolist (name '(ch16-helper ch16-uses-helper ch16-caller)) (fmakunbound name))))
      ;; WITHOUT eval-when: loading the SOURCE works (each form is evaluated in turn) ...
      (forget)
      (call-with-temporary-source
       without (lambda (source fasl)
                 (declare (ignore fasl))
                 (load-quietly source)
                 (check (eql (funcall 'ch16-caller) 5))))
      ;; ... but COMPILE-FILE fails: the helper does not exist at compile time, so the macro
      ;; cannot expand, and the call is replaced by a run-time error
      (forget)
      (call-with-temporary-source
       without (lambda (source fasl)
                 (check (compile-file-quietly source fasl))             ; failure-p is true
                 (load-quietly fasl)
                 (check (eq (first (safe-eval-outcome (lambda () (funcall 'ch16-caller)))) :error))))
      ;; WITH eval-when the file compiles cleanly and the fasl works
      (forget)
      (call-with-temporary-source
       with (lambda (source fasl)
              (check (not (compile-file-quietly source fasl)))
              (load-quietly fasl)
              (check (eql (funcall 'ch16-caller) 5))))
      (forget))))

(deftest test-a-macro-must-be-defined-before-its-use
  (let ((late "(in-package :cs)
(defun ch16-early () (ch16-late 1))
(defmacro ch16-late (x) `(+ ,x 100))
(defun ch16-after () (ch16-late 1))
"))
    (dolist (name '(ch16-early ch16-late ch16-after)) (fmakunbound name))
    (call-with-temporary-source
     late (lambda (source fasl)
            ;; the call to an undefined function is only a STYLE warning: SBCL counts it as
            ;; neither a failure nor a warning in the two values of COMPILE-FILE
            (multiple-value-bind (failure-p warnings-p) (compile-file-quietly source fasl)
              (check (not failure-p))
              (check (not warnings-p)))
            (load-quietly fasl)
            ;; the first function was compiled before the macro existed: a call to a function
            ;; that does not exist (the macro is not a function)
            (check (handler-case (progn (funcall 'ch16-early) nil) (undefined-function () t)))
            ;; the second was compiled after: the macro was expanded
            (check (eql (funcall 'ch16-after) 101))))
    (dolist (name '(ch16-early ch16-late ch16-after)) (fmakunbound name))))
