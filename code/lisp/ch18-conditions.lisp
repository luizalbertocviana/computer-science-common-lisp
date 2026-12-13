(in-package :cs)
(define-condition import-failure (error)
  ((source :initarg :source :reader import-failure-source :initform "memory"))
  (:documentation "Base class of everything that can go wrong while importing rows."))

(define-condition malformed-row (import-failure)
  ((row-number :initarg :row-number :reader malformed-row-number)
   (text :initarg :text :reader malformed-row-text))
  (:report (lambda (condition stream)
             (format stream "Row ~D is malformed: ~S"
                     (malformed-row-number condition) (malformed-row-text condition)))))

(define-condition progress-notice (condition)
  ((percent :initarg :percent :reader notice-percent))
  (:documentation "Not an error: it reports progress, and nothing needs to handle it."))
(deftest test-condition-classes
  (let ((condition (make-condition 'malformed-row :row-number 3 :text "bad")))
    (check (typep condition 'import-failure))
    (check (typep condition 'error))
    (check (typep condition 'serious-condition))
    (check (string= (import-failure-source condition) "memory"))          ; the :initform
    (check (string= (princ-to-string condition) "Row 3 is malformed: \"bad\"")))
  (check (not (typep (make-condition 'progress-notice :percent 5) 'error)))
  (check (not (typep (make-condition 'progress-notice :percent 5) 'warning)))
  ;; the standard hierarchy, as the standard defines it
  (check (and (subtypep 'warning 'condition) (subtypep 'serious-condition 'condition)))
  (check (and (subtypep 'error 'serious-condition) (subtypep 'storage-condition 'serious-condition)))
  (check (not (subtypep 'storage-condition 'error)))                      ; serious, but not an ERROR
  (check (not (subtypep 'warning 'error)))
  (check (and (subtypep 'division-by-zero 'arithmetic-error) (subtypep 'arithmetic-error 'error)))
  (check (and (subtypep 'unbound-variable 'cell-error) (subtypep 'undefined-function 'cell-error)))
  (check (and (subtypep 'type-error 'error) (subtypep 'parse-error 'error)))
  (check (and (subtypep 'simple-error 'simple-condition) (subtypep 'simple-error 'error))))
(declaim (notinline ch18-opaque))
(defun ch18-opaque (x)
  "Return X, in a way the compiler cannot see through: it keeps it from proving a type error at
compile time in the tests that deliberately cause one."
  x)
(deftest test-standard-condition-data
  ;; The standard conditions carry data in slots, so handlers need not parse messages.
  (check (equal (handler-case (/ 1 (parse-integer "0"))
                  (division-by-zero (condition)
                    (list (arithmetic-error-operation condition)
                          (arithmetic-error-operands condition))))
                '(/ (1 0))))
  (check (handler-case (+ 1 (ch18-opaque "2"))
           (type-error (condition)
             (and (equal (type-error-datum condition) "2")
                  (not (typep (type-error-datum condition) (type-error-expected-type condition)))))))
  (let ((name (make-symbol "NOPE")))
    (check (handler-case (funcall name)
             (undefined-function (condition) (eq (cell-error-name condition) name))))
    (check (handler-case (symbol-value name)
             (unbound-variable (condition) (eq (cell-error-name condition) name)))))
  (check (equal (handler-case (error "bad value ~D" 5)
                  (simple-error (condition)
                    (list (simple-condition-format-control condition)
                          (simple-condition-format-arguments condition))))
                '("bad value ~D" (5))))
  (check (handler-case (parse-integer "x") (parse-error () t)))
  ;; ERROR given a condition type and initargs makes the condition itself
  (check (eql (handler-case (error 'malformed-row :row-number 7 :text "x")
                (malformed-row (condition) (malformed-row-number condition)))
              7)))
(defun long-job ()
  "Report progress as it goes. Nothing needs to be listening."
  (loop for percent in '(0 50 100)
        do (signal 'progress-notice :percent percent))
  :done)
(deftest test-signal-warn-error-cerror
  ;; SIGNAL with no handler returns NIL, and the job goes on
  (check (null (signal 'progress-notice :percent 1)))
  (check (eq (long-job) :done))
  ;; a handler that returns declines; the signaler continues
  (let ((seen '()))
    (handler-bind ((progress-notice (lambda (condition) (push (notice-percent condition) seen))))
      (check (eq (long-job) :done)))
    (check (equal (reverse seen) '(0 50 100))))
  ;; WARN prints (here: to a string) and returns NIL
  (let* ((out (make-string-output-stream))
         (value (let ((*error-output* out)) (warn "careful ~D" 7))))
    (check (null value))
    (check (search "careful 7" (get-output-stream-string out))))
  ;; a handler can silence a warning with the MUFFLE-WARNING restart
  (let* ((out (make-string-output-stream))
         (value (let ((*error-output* out))
                  (handler-bind ((warning #'muffle-warning)) (warn "silent")))))
    (check (null value))
    (check (string= (get-output-stream-string out) "")))
  ;; ERROR never returns normally: only a non-local exit leaves it
  (check (eq (block outer
               (handler-bind ((error (lambda (condition)
                                       (declare (ignore condition))
                                       (return-from outer :left))))
                 (error "boom")
                 :returned))
             :left))
  ;; CERROR is ERROR with a CONTINUE restart; when it is used, CERROR returns NIL
  (check (null (handler-bind ((error (lambda (condition)
                                       (declare (ignore condition))
                                       (invoke-restart 'continue))))
                 (cerror "Go on" "odd"))))
  ;; IGNORE-ERRORS returns NIL and the condition
  (multiple-value-bind (value condition) (ignore-errors (error "x"))
    (check (null value))
    (check (typep condition 'simple-error))))
(deftest test-handler-search-order
  ;; inner handlers run first; returning declines and the search goes outward
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :outer nil))))
    (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :inner nil))))
      (signal 'progress-notice :percent 0)))
  (check (equal (reverse *ch17-trace*) '(:inner :outer)))
  ;; inside ONE handler-bind, the bindings are tried from top to bottom
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :first nil)))
                 (condition (lambda (c) (declare (ignore c)) (ch17-note :second nil))))
    (signal 'progress-notice :percent 0))
  (check (equal (reverse *ch17-trace*) '(:first :second)))
  ;; a handler runs with only the OUTER handlers active: a condition signaled inside it
  ;; reaches the outer handler, never the handler that is running
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :outer nil))))
    (handler-bind ((progress-notice (lambda (c)
                                      (declare (ignore c))
                                      (ch17-note :inner-start nil)
                                      (signal 'progress-notice :percent 1)
                                      (ch17-note :inner-end nil))))
      (signal 'progress-notice :percent 0)))
  (check (equal (reverse *ch17-trace*) '(:inner-start :outer :inner-end :outer)))
  ;; ...and not to a sibling binding of the same HANDLER-BIND either
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c)
                                    (declare (ignore c))
                                    (ch17-note :a-start nil)
                                    (signal 'progress-notice :percent 1)   ; B is not active here
                                    (ch17-note :a-end nil)))
                 (progress-notice (lambda (c) (declare (ignore c)) (ch17-note :b nil))))
    (signal 'progress-notice :percent 0))
  (check (equal (reverse *ch17-trace*) '(:a-start :a-end :b))))
(defun signal-with-restart ()
  "Signal an error from a place that knows how to recover."
  (restart-case (error "x")
    (my-restart () :restarted)))

(deftest test-handler-case-versus-handler-bind
  ;; the order of events: handler (stack intact), cleanup (unwinding), clause (unwound)
  (setf *ch17-trace* '())
  (handler-case
      (handler-bind ((error (lambda (c) (declare (ignore c)) (ch17-note :handler nil))))
        (unwind-protect (error "boom")
          (ch17-note :cleanup nil)))
    (error () (ch17-note :clause nil)))
  (check (equal (reverse *ch17-trace*) '(:handler :cleanup :clause)))
  ;; a handler-bind handler can use a restart established below it...
  (check (eq (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'my-restart))))
               (signal-with-restart))
             :restarted))
  ;; ...and sees it with FIND-RESTART; a handler-case clause runs after the unwinding, and cannot
  (let ((seen-by-handler nil))
    (handler-case
        (handler-bind ((error (lambda (c)
                                (declare (ignore c))
                                (setf seen-by-handler (and (find-restart 'my-restart) t)))))
          (signal-with-restart))
      (error () nil))
    (check seen-by-handler))
  (check (null (handler-case (signal-with-restart) (error () (find-restart 'my-restart)))))
  ;; the first applicable clause, in the order written, is the one that runs
  (check (eq (handler-case (error 'malformed-row :row-number 1 :text "x")
               (error () :general)
               (malformed-row () :specific))
             :general))
  (check (eq (handler-case (error 'malformed-row :row-number 1 :text "x")
               (malformed-row () :specific)
               (error () :general))
             :specific))
  ;; :NO-ERROR runs, outside the handlers, when the form returns normally
  (check (eql (handler-case (+ 1 2) (error () :failed) (:no-error (value) (* value 10))) 30)))
(deftest test-restarts
  (check (null (find-restart 'my-restart)))                                ; none outside the extent
  (check (restart-case (typep (find-restart 'my-restart) 'restart) (my-restart () nil)))
  (check (eql (restart-case (invoke-restart 'twice 21) (twice (x) (* x 2))) 42))   ; arguments
  ;; the innermost restart of that name is found
  (check (eq (restart-case (restart-case (invoke-restart 'r) (r () :inner)) (r () :outer)) :inner))
  ;; COMPUTE-RESTARTS lists them innermost first
  (check (equal (restart-case
                    (restart-case
                        (loop for restart in (compute-restarts)
                              when (member (restart-name restart) '(ra rb))
                                collect (restart-name restart))
                      (ra () nil))
                  (rb () nil))
                '(ra rb)))
  ;; :REPORT describes the restart
  (check (search "skip it"
                 (restart-case (with-output-to-string (stream)
                                 (princ (find-restart 'skippable) stream))   ; inside its extent
                   (skippable () :report "skip it" nil))))
  ;; :TEST makes a restart applicable only to some conditions
  (restart-case
      (progn
        (check (find-restart 'only-malformed (make-condition 'malformed-row :row-number 1 :text "")))
        (check (null (find-restart 'only-malformed (make-condition 'progress-notice :percent 1)))))
    (only-malformed () :test (lambda (condition) (typep condition 'malformed-row)) nil))
  ;; WITH-SIMPLE-RESTART returns NIL and T when its restart is used
  (check (equal (multiple-value-list
                 (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'skip))))
                   (with-simple-restart (skip "Skip this") (error "boom"))))
                '(nil t))))
(defun parse-row (text number)
  "The two fields of the row TEXT, which must contain exactly one comma. A malformed row signals
MALFORMED-ROW and offers the restart USE-VALUE, which makes PARSE-ROW return a replacement."
  (let ((comma (position #\, text)))
    (if (and comma (= (count #\, text) 1))
        (list (subseq text 0 comma) (subseq text (1+ comma)))
        (restart-case (error 'malformed-row :row-number number :text text)
          (use-value (replacement) replacement)))))

(defun parse-rows (lines)
  "Parse every line. This is MECHANISM: it has no opinion on what to do about a bad row. It
offers the restart SKIP-ROW, around each row, because only it knows how to leave a row out."
  (loop for line in lines
        for number from 1
        for row = (restart-case (parse-row line number)
                    (skip-row () :skip))
        unless (eq row :skip)
          collect row))
(defun parse-rows-skipping (lines)
  "POLICY 1: leave bad rows out."
  (handler-bind ((malformed-row (lambda (condition)
                                  (declare (ignore condition))
                                  (invoke-restart 'skip-row))))
    (parse-rows lines)))

(defun parse-rows-substituting (lines replacement)
  "POLICY 2: replace each bad row by REPLACEMENT."
  (handler-bind ((malformed-row (lambda (condition)
                                  (declare (ignore condition))
                                  (invoke-restart 'use-value replacement))))
    (parse-rows lines)))

(defun parse-rows-strictly (lines)
  "POLICY 3: give up at the first bad row, reporting its number."
  (handler-case (parse-rows lines)
    (malformed-row (condition) (list :failed (malformed-row-number condition)))))
(deftest test-importer-and-policies
  (let ((lines '("a,b" "oops" "c,d" "e,f,g")))
    (check (equal (parse-rows-skipping lines) '(("a" "b") ("c" "d"))))
    (check (equal (parse-rows-substituting lines '("?" "?"))
                  '(("a" "b") ("?" "?") ("c" "d") ("?" "?"))))
    (check (equal (parse-rows-strictly lines) '(:failed 2)))
    (check (equal (parse-rows '("a,b" "c,d")) '(("a" "b") ("c" "d")))))   ; no bad rows: no policy needed
  (check (null (parse-rows '())))
  (check (null (parse-rows-skipping '("x" "y"))))
  (check (equal (handler-case (parse-row "bad" 9) (malformed-row (c) (malformed-row-number c))) 9))
  ;; inside a handler both restarts are visible, USE-VALUE (the innermost) first
  (check (equal (let ((names '()))
                  (handler-bind ((malformed-row
                                   (lambda (condition)
                                     (declare (ignore condition))
                                     (setf names (loop for restart in (compute-restarts)
                                                       when (member (restart-name restart)
                                                                    '(use-value skip-row))
                                                         collect (restart-name restart)))
                                     (invoke-restart 'skip-row))))
                    (parse-rows '("bad")))
                  names)
                '(use-value skip-row)))
  ;; the three policies agree with a model on random lines, with the library untouched
  (check (for-all ((lines (lambda (rng)
                            (loop repeat (random-below rng 7)
                                  collect (coerce (loop repeat (random-below rng 5)
                                                        collect (char "ab," (random-below rng 3)))
                                                  'string)))))
           (flet ((good-p (line) (= (count #\, line) 1))
                  (fields (line) (let ((p (position #\, line)))
                                   (list (subseq line 0 p) (subseq line (1+ p))))))
             (let* ((good (remove-if-not #'good-p lines))
                    (first-bad (position-if-not #'good-p lines)))
               (and (equal (parse-rows-skipping lines) (mapcar #'fields good))
                    (equal (parse-rows-substituting lines :bad)
                           (mapcar (lambda (line) (if (good-p line) (fields line) :bad)) lines))
                    (equal (parse-rows-strictly lines)
                           (if first-bad
                               (list :failed (1+ first-bad))
                               (mapcar #'fields good)))))))))
(deftest test-restart-names-are-symbols
  ;; A restart is found by the SYMBOL that names it. A handler written in another package says
  ;; SKIP-ROW with a different symbol, and there is no such restart.
  (with-scratch-package (package :use '(:common-lisp))
    (let ((handler (let ((*package* package))
                     (eval (read-from-string
                            "(lambda (c) (declare (ignore c)) (invoke-restart 'skip-row))")))))
      (declare (ignorable handler))
      (check (eq (handler-case (handler-bind ((malformed-row handler)) (parse-rows '("bad")))
                   (control-error () :no-such-restart))
                 :no-such-restart))
      ;; with the symbol of the library, the same handler works
      (let ((right (let ((*package* package))
                     (eval (read-from-string
                            "(lambda (c) (declare (ignore c)) (invoke-restart 'cs::skip-row))")))))
        (check (null (handler-bind ((malformed-row right)) (parse-rows '("bad")))))))))
(deftest test-standard-restarts
  ;; USE-VALUE as a function invokes the innermost USE-VALUE restart, and returns NIL if none
  (check (eql (handler-bind ((error (lambda (c) (declare (ignore c)) (use-value 9))))
                (restart-case (error "x") (use-value (v) v)))
              9))
  ;; with no such restart in scope they return NIL (a REPL may supply a CONTINUE restart, so ask first)
  (unless (find-restart 'use-value)
    (check (null (use-value 1))))
  ;; CHECK-TYPE offers STORE-VALUE; the replacement is checked again and the place is set
  (let ((x (ch18-opaque "five")))
    (check (eql (handler-bind ((type-error (lambda (c) (declare (ignore c)) (store-value 5))))
                  (check-type x integer)
                  x)
                5)))
  ;; ASSERT offers CONTINUE, which re-tests the assertion
  (let ((x (ch18-opaque -1)))
    (check (eql (handler-bind ((error (lambda (c) (declare (ignore c)) (setf x 5) (continue))))
                  (assert (plusp x))
                  x)
                5)))
  (unless (find-restart 'continue)
    (check (null (continue)))))
(defun call-with-retries (function &key (attempts 3) (on 'error))
  "Call FUNCTION. Whenever it signals a condition of type ON and fewer than ATTEMPTS calls
have been made, call it again. After the last attempt the condition is not handled here, so it
reaches the caller's handlers. A RETRY restart is offered to them while FUNCTION runs."
  (let ((remaining (1- attempts)))
    (loop
      (restart-case
          (return
            (handler-bind ((condition (lambda (condition)
                                        (when (and (typep condition on) (plusp remaining))
                                          (decf remaining)
                                          (invoke-restart 'retry)))))
              (funcall function)))
        (retry () nil)))))

(defmacro with-retries ((&key (attempts 3) (on ''error)) &body body)
  "Evaluate BODY, retrying as CALL-WITH-RETRIES does. The thin macro over the function."
  `(call-with-retries (lambda () ,@body) :attempts ,attempts :on ,on))
(defun flaky-function (failures)
  "A function that signals an error on its first FAILURES calls and then returns :OK.
Also returns, through its second value, how many calls were made."
  (let ((calls 0))
    (lambda ()
      (incf calls)
      (if (<= calls failures) (error "flaky call ~D" calls) (values :ok calls)))))

(deftest test-retries
  (check (equal (multiple-value-list (call-with-retries (flaky-function 0))) '(:ok 1)))
  (check (equal (multiple-value-list (call-with-retries (flaky-function 2))) '(:ok 3)))
  ;; the last failure reaches the caller
  (check (eq (handler-case (call-with-retries (flaky-function 5) :attempts 2) (error () :gave-up))
             :gave-up))
  ;; only the requested type of condition is retried
  (check (eq (handler-case (call-with-retries (flaky-function 1) :on 'malformed-row)
               (error () :not-retried))
             :not-retried))
  ;; the macro is a thin wrapper
  (check (equal (macroexpand-1 '(with-retries (:attempts 4) (f) (g)))
                '(call-with-retries (lambda () (f) (g)) :attempts 4 :on 'error)))
  (check (eql (let ((n 0)) (with-retries (:attempts 3) (incf n) (when (< n 3) (error "again")) n)) 3))
  ;; a property: it succeeds exactly when the failures are fewer than the attempts
  (check (for-all ((spec (lambda (rng) (list (random-below rng 6) (1+ (random-below rng 4))))))
           (destructuring-bind (failures attempts) spec
             (let ((outcome (handler-case (multiple-value-list
                                           (call-with-retries (flaky-function failures)
                                                              :attempts attempts))
                              (error () :error))))
               (if (< failures attempts)
                   (equal outcome (list :ok (1+ failures)))
                   (eq outcome :error)))))))
(defvar *context* '()
  "A stack of labels that say what the program is doing, innermost first.")

(defun call-in-context (label function)
  (let ((*context* (cons label *context*)))
    (funcall function)))

(defmacro in-context (label &body body)
  "Evaluate BODY with LABEL pushed on *CONTEXT*."
  `(call-in-context ,label (lambda () ,@body)))
(deftest test-state-at-signal-time
  (let ((seen-by-handler :unset) (seen-by-clause :unset))
    (handler-case
        (handler-bind ((error (lambda (c) (declare (ignore c)) (setf seen-by-handler *context*))))
          (in-context :outer
            (in-context :inner
              (error "boom"))))
      (error () (setf seen-by-clause *context*)))
    ;; HANDLER-BIND runs where the error was signaled, inside both bindings...
    (check (equal seen-by-handler '(:inner :outer)))
    ;; ...HANDLER-CASE runs after they have been undone
    (check (null seen-by-clause))))
(deftest test-broad-handlers-hide-bugs
  (flet ((add-one (line) (+ 1 line)))            ; a BUG: LINE is a string, not a number
    ;; a handler for ERROR swallows the bug together with the failure it meant to handle
    (check (eq (handler-case (add-one (ch18-opaque "1,2")) (error () :ignored)) :ignored))
    ;; a handler for the specific condition lets the bug through, where somebody can see it
    (check (eq (handler-case
                   (handler-case (add-one (ch18-opaque "1,2")) (malformed-row () :ignored))
                 (type-error () :bug-visible))
               :bug-visible))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-condition bad-literal (error)
    ((form :initarg :form :reader bad-literal-form))
    (:report (lambda (condition stream)
               (format stream "~S is not a positive number" (bad-literal-form condition))))))

(defmacro positive-literal (form)
  "Expand into FORM. When FORM is a literal that is not a positive number, signal BAD-LITERAL
while the macro expands, offering USE-VALUE to expand into a replacement instead."
  (if (and (atom form) (not (symbolp form)) (not (and (realp form) (plusp form))))
      (restart-case (error 'bad-literal :form form)
        (use-value (replacement) replacement))
      form))
(deftest test-conditions-at-expansion-time
  (check (eql (macroexpand-1 '(positive-literal 5)) 5))
  (check (eq (macroexpand-1 '(positive-literal x)) 'x))                     ; not a literal: not judged
  (check (equal (macroexpand-1 '(positive-literal (f))) '(f)))
  ;; the clause returns a marker: when nothing is signaled, MACROEXPAND-1 returns the literal
  ;; itself, and a clause that returned the literal too could not tell the two cases apart
  (check (equal (handler-case (macroexpand-1 '(positive-literal -3))
                  (bad-literal (condition) (list :signaled (bad-literal-form condition))))
                '(:signaled -3)))
  ;; any real number above zero is accepted (floats, ratios); anything else that is a literal is judged
  (check (eql (macroexpand-1 '(positive-literal 2.5)) 2.5))
  (check (eql (macroexpand-1 '(positive-literal 1/2)) 1/2))
  (check (equal (handler-case (macroexpand-1 '(positive-literal -1.5))
                  (bad-literal (condition) (list :signaled (bad-literal-form condition))))
                '(:signaled -1.5)))
  (check (equal (handler-case (macroexpand-1 '(positive-literal "x"))
                  (bad-literal (condition) (list :signaled (bad-literal-form condition))))
                '(:signaled "x")))
  ;; a caller chooses the policy: expand into a replacement
  (check (eql (handler-bind ((bad-literal (lambda (c) (declare (ignore c)) (use-value 1))))
                (macroexpand-1 '(positive-literal -3)))
              1))
  (check (eql (handler-bind ((bad-literal (lambda (c) (declare (ignore c)) (use-value 1))))
                (eval '(positive-literal 0)))
              1)))
(defparameter *bad-literal-source*
  "(in-package :cs)
(defun ch18-uses-bad-literal () (positive-literal -3))
"
  "A file whose only function contains a macro call that signals an error as it expands.")

(deftest test-expansion-error-during-compile-file
  (call-with-temporary-source
   *bad-literal-source*
   (lambda (source fasl)
     (let ((handler-ran nil))
       ;; Our handler is OUTSIDE COMPILE-FILE; the compiler has handlers of its own, inside.
       (multiple-value-bind (failure-p warnings-p)
           (handler-bind ((bad-literal (lambda (c) (declare (ignore c)) (setf handler-ran t))))
             (compile-file-quietly source fasl))
         (declare (ignore warnings-p))
         ;; the compile reports failure: SBCL turned the macro's error into a compile-time error
         (check failure-p)
         ;; and, in SBCL 2.2.9, did so before our outer handler was consulted
         (check (not handler-ran)))
       ;; loading the fasl succeeds; calling the function reports the error at run time
       (load-quietly fasl)
       (check (eq (handler-case (funcall 'ch18-uses-bad-literal) (error () :error-at-run-time))
                  :error-at-run-time)))))
  (fmakunbound 'ch18-uses-bad-literal))
(define-condition ch18-base (condition) ())
(define-condition ch18-mid (ch18-base) ())
(define-condition ch18-leaf (ch18-mid) ())
(define-condition ch18-other (condition) ())

(defun handler-stack-form (stack signaled)
  "STACK lists (ID KIND TYPE), outermost first. Build the form that nests the handlers and
signals a condition of type SIGNALED innermost. KIND is :BIND (log, then decline) or :CASE
(unwind, then log)."
  (if (null stack)
      `(signal ',signaled)
      (destructuring-bind (id kind type) (first stack)
        (ecase kind
          (:bind `(handler-bind ((,type (lambda (c) (declare (ignore c)) (ch17-note ,id nil))))
                    ,(handler-stack-form (rest stack) signaled)))
          (:case `(handler-case ,(handler-stack-form (rest stack) signaled)
                    (,type () (ch17-note ,id nil))))))))

(defun model-handler-trace (stack signaled)
  "The model: walk from the innermost handler outward; a :BIND handler whose type fits runs and
declines; the first :CASE handler whose type fits runs and ends the search."
  (let ((trace '()))
    (dolist (entry (reverse stack) (nreverse trace))
      (destructuring-bind (id kind type) entry
        (when (subtypep signaled type)
          (push id trace)
          (when (eq kind :case)
            (return (nreverse trace))))))))
(defun random-handler-stack (rng)
  (loop for id from 0 below (random-below rng 6)
        collect (list id
                      (if (zerop (random-below rng 2)) :bind :case)
                      (nth (random-below rng 5) '(ch18-base ch18-mid ch18-leaf ch18-other condition)))))

(deftest test-handler-search-against-a-model
  ;; one example by hand, then the model against the real thing on random stacks
  (check (equal (model-handler-trace '((0 :bind ch18-base) (1 :case ch18-mid) (2 :bind ch18-leaf))
                                     'ch18-leaf)
                '(2 1)))
  (check (equal (model-handler-trace '((0 :bind ch18-base) (1 :case ch18-leaf)) 'ch18-mid) '(0)))
  (check (for-all ((case-data (lambda (rng)
                                (list (random-handler-stack rng)
                                      (nth (random-below rng 4)
                                           '(ch18-base ch18-mid ch18-leaf ch18-other))))))
           (destructuring-bind (stack signaled) case-data
             (setf *ch17-trace* '())
             (safe-eval-outcome (lambda () (eval (handler-stack-form stack signaled))))
             (equal (reverse *ch17-trace*) (model-handler-trace stack signaled))))))

(deftest test-restart-search-against-a-model
  ;; COMPUTE-RESTARTS lists restarts innermost first; the model is the reversed stack
  (check (for-all ((names (lambda (rng)
                            (loop repeat (random-below rng 5)
                                  collect (nth (random-below rng 3) '(ch18-ra ch18-rb ch18-rc))))))
           (let ((form `(mapcar #'restart-name
                                (remove-if-not (lambda (r) (member (restart-name r)
                                                                   '(ch18-ra ch18-rb ch18-rc)))
                                               (compute-restarts)))))
             (dolist (name (reverse names))
               (setf form `(restart-case ,form (,name () nil))))
             (equal (second (safe-eval-outcome (lambda () (eval form)))) (reverse names))))))
