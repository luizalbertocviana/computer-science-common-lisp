(in-package :cs)
(defvar *ch17-trace* '() "Tags recorded by CH17-NOTE, most recent first.")

(defun ch17-note (tag value)
  "Record TAG in *CH17-TRACE* and return VALUE. Used as an argument form, it shows when
(and how often) the argument was evaluated."
  (push tag *ch17-trace*)
  value)

(defmacro naive-repeat (count &body body)
  "BUGGY (capture): introduces N and I into the caller's code."
  `(let ((n ,count))
     (dotimes (i n) ,@body)))

(defmacro naive-square (x)
  "BUGGY (multiple evaluation): X appears twice."
  `(* ,x ,x))

(defmacro naive-max2 (a b)
  "BUGGY (multiple evaluation): the winner's form is evaluated twice."
  `(if (> ,a ,b) ,a ,b))

(defmacro naive-between (low x high)
  "BUGGY (evaluation order): each form is evaluated once, but HIGH comes first."
  (with-gensyms (l v h)
    `(let* ((,h ,high) (,l ,low) (,v ,x))
       (<= ,l ,v ,h))))
(deftest test-three-bugs
  ;; 1. capture: the macro's I and N hide the caller's
  (let ((i 100) (n 7) (seen '()))
    (declare (ignorable i n))
    (naive-repeat 2 (push (list i n) seen))
    (check (equal (reverse seen) '((0 2) (1 2)))))      ; the caller wanted ((100 7) (100 7))
  ;; 2. multiple evaluation: the side effect happens twice, and the value is wrong too
  (let ((n 0))
    (check (equal (list (naive-square (incf n)) n) '(2 2))))   ; 1 * 2, and N is 2
  (let ((a 0))
    (check (equal (list (naive-max2 (incf a) 0) a) '(2 2))))   ; wanted (1 1)
  ;; 3. order: the forms are evaluated HIGH, LOW, X instead of LOW, X, HIGH
  (setf *ch17-trace* '())
  (naive-between (ch17-note :low 0) (ch17-note :x 5) (ch17-note :high 10))
  (check (equal (reverse *ch17-trace*) '(:high :low :x))))
(defmacro half-fixed-swap (a b)
  "BUGGY: the temporary is a gensym, but the template mentions the plain name TMP: a forgotten comma."
  (let ((tmp (gensym "TMP")))
    `(let ((,tmp ,a))
       (setf ,a ,b
             ,b tmp))))

(deftest test-forgotten-comma
  ;; the expansion mentions a variable nothing binds: TMP is free in it
  (check (member 'tmp (free-variables (macroexpand-1 '(half-fixed-swap a b)))))
  (check (equal (free-variables (macroexpand-1 '(my-swap a b))) '(a b)))
  ;; and running it fails (EVAL inside SAFE-EVAL-OUTCOME, so that the compiler's warning is muffled)
  (check (equal (safe-eval-outcome (lambda () (eval '(let ((a 1) (b 2)) (half-fixed-swap a b) (list a b)))))
                '(:error))))
(defun helper-double (x)
  "An ordinary global function that a macro expansion will call."
  (* 2 x))

(defmacro doubled (x)
  "Expands into a call of the GLOBAL function HELPER-DOUBLE. A caller's FLET can capture it."
  `(helper-double ,x))

(defmacro doubled-safely (x)
  "Calls HELPER-DOUBLE through its global function object, which no FLET can rebind."
  `(funcall (symbol-function 'helper-double) ,x))
(deftest test-capture-of-function-names
  (check (= (doubled 5) 10))
  ;; the caller rebinds HELPER-DOUBLE locally; the macro's expansion silently changes meaning
  (check (= (flet ((helper-double (x) (+ x 1000))) (doubled 5)) 1005))
  (check (= (flet ((helper-double (x) (+ x 1000))) (doubled-safely 5)) 10))
  ;; the same holds for a local macro
  (check (= (macrolet ((helper-double (x) `(- ,x))) (doubled 5)) -5))
  (check (= (macrolet ((helper-double (x) `(- ,x))) (doubled-safely 5)) 10)))
(deftest test-gensym
  (let ((*gensym-counter* 100))
    (check (string= (symbol-name (gensym)) "G100"))
    (check (= *gensym-counter* 101))
    (check (string= (symbol-name (gensym "TMP")) "TMP101"))     ; a string prefix, this call only
    (check (= *gensym-counter* 102))
    (check (string= (symbol-name (gensym)) "G102"))             ; the default prefix is unchanged
    (check (string= (symbol-name (gensym 7)) "G7"))             ; an integer replaces the counter...
    (check (= *gensym-counter* 103)))                           ; ...and the counter is untouched by it
  (let ((a (gensym "X")) (b (gensym "X")))
    (check (null (symbol-package a)))                           ; uninterned
    (check (not (eq a b)))
    (check (not (string= (symbol-name a) (symbol-name b))))))
(deftest test-make-symbol
  (let ((*gensym-counter* 5)
        (a (make-symbol "TMP"))
        (b (make-symbol "TMP")))
    (check (null (symbol-package a)))
    (check (string= (symbol-name a) "TMP"))                     ; exactly the name given
    (check (not (eq a b)))                                      ; yet distinct objects with the same name
    (check (string= (symbol-name a) (symbol-name b)))
    (check (= *gensym-counter* 5))))                            ; MAKE-SYMBOL never touches the counter
(deftest test-gentemp-interns
  (with-scratch-package (package :use '(:common-lisp))
    (let ((a (gentemp "FOO" package)) (b (gentemp "FOO" package)))
      (check (eq (symbol-package a) package))                   ; INTERNED, unlike a gensym
      (check (not (eq a b)))
      (check (eql (search "FOO" (symbol-name a)) 0))
      ;; anyone who later writes that name gets the very same symbol: no privacy
      (check (eq (intern (symbol-name a) package) a)))))
(deftest test-printing-uninterned-symbols
  (check (string= (let ((*print-gensym* t)) (prin1-to-string (make-symbol "X"))) "#:X"))
  (check (string= (let ((*print-gensym* nil)) (prin1-to-string (make-symbol "X"))) "X"))
  ;; Printing a form and reading it back: two occurrences of one gensym become two symbols...
  (let* ((g (gensym "G"))
         (form (list 'let (list (list g 1)) g)))
    (let ((plain (let ((*print-circle* nil)) (read-from-string (prin1-to-string form))))
          (shared (let ((*print-circle* t)) (read-from-string (prin1-to-string form)))))
      (check (not (eq (first (first (second plain))) (third plain))))
      ;; ...unless *PRINT-CIRCLE* labels them, which preserves the sharing
      (check (eq (first (first (second shared))) (third shared)))
      (check (eq (first (first (second shared))) (first (first (second shared))))))))
(defmacro once-only ((&rest names) &body body)
  "Each NAME is a variable (a parameter of the macro being written) whose value is a FORM.
BODY computes the macro's expansion with each NAME rebound to a fresh variable. The result
evaluates the original forms once, in the order of NAMES, binds them to those variables, and
then evaluates the expansion BODY built. This macro runs when the *user's* macro is expanded."
  (let ((outer (mapcar (lambda (name) (gensym (symbol-name name))) names)))
    `(let ,(mapcar (lambda (temp name) `(,temp (gensym ,(symbol-name name)))) outer names)
       (list 'let (list ,@(mapcar (lambda (temp name) `(list ,temp ,name)) outer names))
             (let ,(mapcar (lambda (name temp) `(,name ,temp)) names outer)
               ,@body)))))
(defmacro square-once (x)
  (once-only (x) `(* ,x ,x)))

(defmacro between-once (low x high)
  (once-only (low x high) `(<= ,low ,x ,high)))

(defmacro pair-reversed (a b)
  "A list of the values of B and A, but A's form is still evaluated first."
  (once-only (a b) `(list ,b ,a)))

(defmacro naive-pair-reversed (a b)
  `(list ,b ,a))

(defmacro discard-then (value &body body)
  "Evaluate VALUE once and discard it, then evaluate BODY. BODY may mention a caller variable
with any name, including the name of the macro parameter VALUE."
  (once-only (value) `(progn ,value ,@body)))

(defmacro repeat-times (count &body body)
  "Evaluate BODY COUNT times. COUNT is evaluated once (by DOTIMES); I is a gensym."
  (with-gensyms (i)
    `(dotimes (,i ,count) ,@body)))

(defun between-function (low x high)
  "The behaviour BETWEEN-ONCE must reproduce: a function evaluates its arguments left to right, once."
  (<= low x high))

(defun run-traced (operator forms)
  "Evaluate (OPERATOR . FORMS) and return (values result trace)."
  (setf *ch17-trace* '())
  (let ((result (eval (cons operator forms))))
    (values result (reverse *ch17-trace*))))
(deftest test-once-only
  ;; the expansion has the shape of the hand-written model
  (let ((l (gensym)) (v (gensym)) (h (gensym)))
    (check (equal-modulo-gensyms (macroexpand-1 '(between-once a b c))
                                 `(let ((,l a) (,v b) (,h c)) (<= ,l ,v ,h)))))
  ;; single evaluation
  (let ((n 0))
    (check (equal (list (square-once (incf n)) n) '(1 1))))
  ;; order of evaluation follows the order of the names, not the order in the body
  (let ((n 0))
    (check (equal (pair-reversed (incf n) (* n 10)) '(10 1))))
  (let ((n 0))
    (check (equal (naive-pair-reversed (incf n) (* n 10)) '(0 1))))          ; the bug
  ;; no capture: a temporary named like a caller variable would hide it from BODY
  (let ((value 10) (x 10))
    (check (= (discard-then (+ value 1) value) 10))
    (check (= (discard-then (+ x 1) x) 10)))
  ;; no capture: the caller's variables have the names the macros might have used
  (let ((low 1) (x 5) (high 9) (v 0) (l 0) (h 0))
    (declare (ignorable v l h))
    (check (between-once low x high)))
  (let ((i 100) (seen '()))
    (repeat-times 2 (push i seen))
    (check (equal seen '(100 100))))
  ;; the macro agrees with the function it models, on values AND on the trace
  (check (for-all ((spec (lambda (rng)
                           (list (random-below rng 10) (random-below rng 10) (random-below rng 10)))))
           (let ((forms (list `(ch17-note :low ,(first spec))
                              `(ch17-note :x ,(second spec))
                              `(ch17-note :high ,(third spec)))))
             (multiple-value-bind (macro-value macro-trace) (run-traced 'between-once forms)
               (multiple-value-bind (function-value function-trace) (run-traced 'between-function forms)
                 (and (eq macro-value function-value)
                      (equal macro-trace function-trace)
                      (equal macro-trace '(:low :x :high)))))))))
(defmacro once-only-nested ((&rest names) &body body)
  "The same macro written with nested backquotes, as it appears in many libraries."
  (let ((outer (mapcar (lambda (name) (gensym (symbol-name name))) names)))
    `(let ,(mapcar (lambda (temp name) `(,temp (gensym ,(symbol-name name)))) outer names)
       `(let (,,@(mapcar (lambda (temp name) ``(,,temp ,,name)) outer names))
          ,(let ,(mapcar (lambda (name temp) `(,name ,temp)) names outer)
             ,@body)))))

(defmacro between-nested (low x high)
  (once-only-nested (low x high) `(<= ,low ,x ,high)))
(deftest test-once-only-nested
  (check (equal-modulo-gensyms (macroexpand-1 '(between-nested a b c))
                               (macroexpand-1 '(between-once a b c))))
  (check (between-nested 1 2 3))
  (check (not (between-nested 1 5 3))))
(defmacro swap-places (a b &environment environment)
  "Exchange the values of two places, evaluating the subforms of A's place and then B's
place exactly once. Like ROTATEF, returns NIL. Handles places with ONE store variable."
  (multiple-value-bind (vars-a vals-a stores-a writer-a reader-a) (get-setf-expansion a environment)
    (multiple-value-bind (vars-b vals-b stores-b writer-b reader-b) (get-setf-expansion b environment)
      (unless (and (= (length stores-a) 1) (= (length stores-b) 1))
        (error "SWAP-PLACES: ~S and ~S: places with several store variables are not supported" a b))
      (with-gensyms (old)
        `(let* (,@(mapcar #'list vars-a vals-a)
                ,@(mapcar #'list vars-b vals-b)
                (,old ,reader-a))
           (let ((,(first stores-a) ,reader-b)) ,writer-a)
           (let ((,(first stores-b) ,old)) ,writer-b)
           nil)))))
(deftest test-swap-places
  ;; MY-SWAP (Chapter 16) evaluates (INCF I) twice, and the wrong elements move
  (let ((v (vector 1 2 3)) (i 0))
    (my-swap (aref v (incf i)) (aref v 0))
    (check (equalp v #(2 2 1)))
    (check (= i 2)))
  ;; ROTATEF and SWAP-PLACES do it right
  (let ((v (vector 1 2 3)) (i 0))
    (rotatef (aref v (incf i)) (aref v 0))
    (check (equalp v #(2 1 3)))
    (check (= i 1)))
  (let ((v (vector 1 2 3)) (i 0))
    (check (null (swap-places (aref v (incf i)) (aref v 0))))
    (check (equalp v #(2 1 3)))
    (check (= i 1)))
  ;; other kinds of place
  (let ((x 1) (table (make-hash-table)) (cell (list 'a 'b)))
    (setf (gethash :k table) 10)
    (swap-places x (gethash :k table))
    (check (and (= x 10) (= (gethash :k table) 1)))
    (swap-places (car cell) (cadr cell))
    (check (equal cell '(b a))))
  ;; one expansion-time error: a place with two store variables
  (check (handler-case (progn (macroexpand-1 '(swap-places (values a b) c)) nil)
           (error () t)))
  ;; a property: same final vector and same evaluation trace as ROTATEF
  (check (for-all ((spec (lambda (rng)
                           (list (coerce (loop repeat 4 collect (random-below rng 100)) 'vector)
                                 (random-below rng 4) (random-below rng 4)))))
           (destructuring-bind (contents i j) spec
             (flet ((run (operator)
                      (setf *ch17-trace* '())
                      (let ((result (eval `(let ((v (copy-seq ',contents)))
                                             (,operator (aref v (ch17-note :first ,i))
                                                        (aref v (ch17-note :second ,j)))
                                             v))))
                        (list result (reverse *ch17-trace*)))))
               (equalp (run 'swap-places) (run 'rotatef)))))))
(defmacro aif (test then &optional else)
  "Anaphoric IF: IT names the value of TEST in THEN and in ELSE."
  `(let ((it ,test))
     (declare (ignorable it))
     (if it ,then ,else)))

(defmacro awhen (test &body body)
  "Anaphoric WHEN: IT names the value of TEST in BODY."
  `(aif ,test (progn ,@body)))

(defmacro if-let ((variable test) then &optional else)
  "IF with a name chosen by the caller: nothing is captured, nothing is hidden."
  `(let ((,variable ,test))
     (if ,variable ,then ,else)))
(deftest test-anaphora
  (check (eql (aif (find 3 '(1 2 3)) (* it 2) :none) 6))
  (check (eq (aif (find 9 '(1 2 3)) (* it 2) :none) :none))
  (check (eql (awhen (position 2 '(1 2 3)) (1+ it)) 2))
  (check (equal (let ((seen '())) (awhen 5 (push it seen) (push (1+ it) seen)) seen) '(6 5)))   ; a body of two forms
  ;; nesting shadows: the inner IT hides the outer one, even in the ELSE branch
  (check (eql (aif 1 (aif 2 it nil) nil) 2))
  (check (null (aif 1 (aif nil 0 it) nil)))                      ; IT is the inner NIL, not 1
  ;; with explicit names both values stay reachable
  (check (equal (if-let (outer 1) (if-let (inner 2) (list outer inner) nil) nil) '(1 2)))
  (check (eql (if-let (found (find 3 '(1 2 3))) (* found 2) :none) 6)))
(deftest test-anaphor-and-packages
  ;; Code read in another package writes ITS own IT, which is not the macro's IT...
  (with-scratch-package (package :use '(:common-lisp))
    (let ((form (let ((*package* package)) (read-from-string "(cs::aif 5 (list it))"))))
      (check (not (eq (second (third form)) 'it)))
      (check (equal (safe-eval-outcome (lambda () (eval form))) '(:error)))))
  ;; ...unless that package imports the macro's symbol
  (with-scratch-package (package :use '(:common-lisp))
    (import 'it package)
    (let ((form (let ((*package* package)) (read-from-string "(cs::aif 5 (list it))"))))
      (check (eq (second (third form)) 'it))
      (check (equal (safe-eval-outcome (lambda () (eval form))) '(:value (5)))))))
(defun prefixed-symbol (prefix name &optional (package (symbol-package name)))
  "Intern PREFIX-NAME in PACKAGE (by default the package of NAME). A symbol without a package,
such as a gensym, has no home to intern into, so this signals an error for it."
  (unless package
    (error "PREFIXED-SYMBOL: ~S has no home package; give one explicitly" name))
  (values (intern (format nil "~A-~A" prefix (symbol-name name)) package)))
(deftest test-prefixed-symbol
  (with-scratch-package (package :use '(:common-lisp))
    (let ((name (intern "POINT" package)))
      (check (eq (symbol-package (prefixed-symbol 'make name)) package))        ; where the caller looks
      (check (eq (symbol-package (prefixed-symbol 'make name package)) package))
      (check (eq (symbol-package (prefixed-symbol 'make name (find-package :cs))) (find-package :cs)))
      (check (string= (symbol-name (prefixed-symbol 'make name)) "MAKE-POINT"))))
  (check (handler-case (progn (prefixed-symbol 'make (gensym "P")) nil)
           (error (condition) (and (search "no home package" (princ-to-string condition)) t))))
  ;; with an explicit package even a gensym's NAME can be used
  (with-scratch-package (package :use '(:common-lisp))
    (let ((symbol (prefixed-symbol 'make (make-symbol "P") package)))
      (check (eq (symbol-package symbol) package))
      (check (string= (symbol-name symbol) "MAKE-P")))))
(defmacro plus-alias (new old)
  "Define a macro NEW that expands (NEW args...) into (OLD args...). Written with nested backquotes."
  (with-gensyms (arguments)
    `(defmacro ,new (&rest ,arguments)
       `(,',old ,@,arguments))))

(plus-alias sum-of +)

(deftest test-macro-writing-macro
  (check (= (sum-of 1 2 3) 6))
  (check (equal (macroexpand-1 '(sum-of 1 2)) '(+ 1 2))))
(defun substitute-symbol (old new form)
  "Replace the symbol OLD by NEW everywhere in FORM except inside QUOTE forms. FORM must be a
proper list, as every form in the small language of Chapter 14 is."
  (cond ((eq form old) new)
        ((atom form) form)
        ((eq (car form) 'quote) form)
        (t (mapcar (lambda (sub) (substitute-symbol old new sub)) form))))

(defun introduced-binders (expansion arguments)
  "The variables that a LET or LAMBDA in EXPANSION binds and that no argument form binds: the
binders the MACRO introduced. Uninterned ones are left out, since nothing can collide with them.
Only LET and LAMBDA are understood (Chapter 14); DOTIMES, DO and LOOP are blind spots."
  (let ((from-arguments (loop for argument in arguments append (bound-variables argument))))
    (remove-if (lambda (variable)
                 (or (null (symbol-package variable)) (member variable from-arguments)))
               (bound-variables expansion))))
(defun capture-equivariant-p (expander arguments old new)
  "Is renaming the free variable OLD to NEW before expanding the same as renaming it afterwards?
Both sides are compared up to the names of bound variables. A macro whose binders cannot capture
passes; a macro with a binder named NEW fails, because only the first side keeps the binder and
the caller's variable apart."
  (flet ((rename-argument (argument) (substitute-symbol old new (alpha-rename argument))))
    (equal-modulo-gensyms
     (substitute-symbol old new (alpha-rename (apply expander arguments)))
     (alpha-rename (apply expander (mapcar #'rename-argument arguments))))))

(defun capture-violations (expander arguments)
  "A list of (VARIABLE . BINDER): VARIABLE occurs free in an argument, BINDER is a name the macro
binds, and a caller variable named BINDER would be captured, or already is when they are equal."
  (let* ((expansion (apply expander arguments))
         (binders (introduced-binders expansion arguments))
         (variables (remove-duplicates (loop for argument in arguments append (free-variables argument)))))
    (loop for binder in binders
          append (loop for variable in variables
                       unless (capture-equivariant-p expander arguments variable
                                                     (if (eq variable binder) (gensym "FRESH") binder))
                         collect (cons variable binder)))))
(defun duplicated-arguments (expansion arguments)
  "Argument forms (conses, compared with EQ) that occur more than once in EXPANSION, as a list of
(FORM . COUNT). An atom cannot be told from an unrelated occurrence of itself, and evaluating one
twice is harmless, so atoms are not reported."
  (let ((counts '()))
    (labels ((walk (form)
               (cond ((not (consp form)) nil)
                     ((member form arguments :test #'eq)
                      (let ((entry (assoc form counts :test #'eq)))
                        (if entry (incf (cdr entry)) (push (cons form 1) counts))))
                     (t (walk (car form)) (walk (cdr form))))))
      (walk expansion))
    (remove-if-not (lambda (entry) (> (cdr entry) 1)) counts)))

(defun hygiene-report (macro-name &rest arguments)
  "Expand (MACRO-NAME . ARGUMENTS) once and report (:CAPTURE violations :DUPLICATED forms)."
  (flet ((expander (&rest forms) (macroexpand-1 (cons macro-name forms))))
    (list :capture (capture-violations #'expander arguments)
          :duplicated (mapcar #'car (duplicated-arguments (apply #'expander arguments) arguments)))))
(deftest test-substitute-symbol
  (check (equal (substitute-symbol 'x 'y '(+ x (f x))) '(+ y (f y))))
  (check (equal (substitute-symbol 'x 'y '(list 'x x)) '(list 'x y)))
  (check (eq (substitute-symbol 'x 'y 'x) 'y))
  (check (equal (substitute-symbol 'x 'y '(let ((z x)) z)) '(let ((z y)) z))))

(defun sorted-pairs (pairs)
  (sort (copy-list pairs) #'string< :key (lambda (pair) (format nil "~A~A" (car pair) (cdr pair)))))

(deftest test-hygiene-report
  ;; the capture bug of Chapter 16, found without running the macro
  (let ((report (hygiene-report 'naive-swap 'a 'b)))
    (check (equal (sorted-pairs (getf report :capture)) '((a . tmp) (b . tmp))))
    (check (null (getf report :duplicated))))
  ;; the call that actually captures: the caller's own variable is called TMP
  (check (member '(tmp . tmp) (getf (hygiene-report 'naive-swap 'tmp 'other) :capture) :test #'equal))
  ;; the fixed macros are clean
  (check (null (getf (hygiene-report 'my-swap 'a 'b) :capture)))
  (check (equal (hygiene-report 'square-once '(incf n)) '(:capture nil :duplicated nil)))
  (check (equal (hygiene-report 'between-once '(f a) '(g b) '(h c)) '(:capture nil :duplicated nil)))
  ;; multiple evaluation: the argument form occurs twice in the expansion
  (let ((argument (list 'incf 'n)))
    (check (equal (getf (hygiene-report 'naive-square argument) :duplicated) (list argument))))
  ;; both forms occur twice in the TEXT of the expansion, though only one is evaluated twice
  (check (equal (length (getf (hygiene-report 'naive-max2 (list 'f 'a) (list 'g 'b)) :duplicated)) 2))
  ;; a binder the macro introduces with LET is found; DOTIMES is a blind spot of this checker
  (check (equal (sorted-pairs (getf (hygiene-report 'naive-repeat 3 '(push i seen)) :capture))
                '((i . n) (seen . n))))
  ;; intentional capture is reported too: that is the contract of AIF
  (check (equal (getf (hygiene-report 'aif '(find x y) '(list it) nil) :capture) '((it . it))))
  (check (null (getf (hygiene-report 'if-let '(found (find x y)) '(list found) nil) :capture))))
