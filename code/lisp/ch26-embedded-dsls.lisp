(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (define-condition mini-loop-syntax-error (program-error)
    ((message :initarg :message :reader mini-loop-error-message)
     (context :initarg :context :reader mini-loop-error-context))
    (:report (lambda (condition stream)
               (format stream "mini-loop: ~A (near ~S)"
                       (mini-loop-error-message condition)
                       (mini-loop-error-context condition)))))

  (defun ml-fail (tokens control &rest arguments)
    "Signal a syntax error; the context is the first few tokens left."
    (error 'mini-loop-syntax-error
           :message (apply #'format nil control arguments)
           :context (loop repeat 4 for token in tokens collect token)))

  (defun ml-word-p (token &rest names)
    "True if TOKEN is a symbol whose NAME is one of NAMES. LOOP compares keywords by name, so
`for`, `FOR` and `:for` are all the same word, in any package."
    (and (symbolp token)
         (member (symbol-name token) names :test #'string=)
         t))

  (defun ml-take-form (tokens after)
    "The first token as a form, and the rest. It is an error if there is none."
    (when (null tokens)
      (ml-fail tokens "ran out of tokens where a form was expected after ~A" after))
    (values (first tokens) (rest tokens)))

  (defun ml-take-variable (tokens after)
    (multiple-value-bind (var rest) (ml-take-form tokens after)
      (unless (and (symbolp var) var (not (keywordp var)))
        (ml-fail tokens "~S is not a variable name (after ~A)" var after))
      (values var rest)))

  (defun ml-take-compound-forms (tokens after)
    "All the leading tokens that are conses (DO, INITIALLY and FINALLY take one or more)."
    (let ((forms (loop while (consp (first tokens)) collect (pop tokens))))
      (when (null forms)
        (ml-fail tokens "~A needs at least one compound form" after))
      (values forms tokens))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *ml-accumulation-words*
    '((:collect "COLLECT" "COLLECTING") (:sum "SUM" "SUMMING") (:count "COUNT" "COUNTING")
      (:maximize "MAXIMIZE" "MAXIMIZING") (:minimize "MINIMIZE" "MINIMIZING")))

  (defun ml-accumulation-kind (token)
    (car (find-if (lambda (entry) (apply #'ml-word-p token (rest entry)))
                  *ml-accumulation-words*)))

  (defparameter *ml-limit-words*
    '(("TO" . :to) ("UPTO" . :to) ("BELOW" . :below) ("DOWNTO" . :downto) ("ABOVE" . :above)))

  (defun ml-parse-for (tokens)
    "TOKENS start after FOR. Returns (values clause rest)."
    (multiple-value-bind (var tokens) (ml-take-variable tokens "FOR")
      (cond
        ((ml-word-p (first tokens) "IN")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "IN")
           (values (list :for-in var form (gensym "TAIL")) rest)))
        ((ml-word-p (first tokens) "=")
         (multiple-value-bind (init rest) (ml-take-form (rest tokens) "=")
           (if (ml-word-p (first rest) "THEN")
               (multiple-value-bind (then rest) (ml-take-form (rest rest) "THEN")
                 (values (list :for-then var init then) rest))
               (values (list :for-equals var init) rest))))
        (t
         ;; arithmetic: FROM / limit word / BY, each with one form, in any order
         (let ((parts '()) (limit nil))
           (loop
             (let ((word (first tokens)))
               (cond ((ml-word-p word "FROM")
                      (when (assoc :from parts) (ml-fail tokens "FROM twice in one FOR"))
                      (multiple-value-bind (form rest) (ml-take-form (rest tokens) "FROM")
                        (push (list :from form) parts)
                        (setf tokens rest)))
                     ((ml-word-p word "BY")
                      (when (assoc :by parts) (ml-fail tokens "BY twice in one FOR"))
                      (multiple-value-bind (form rest) (ml-take-form (rest tokens) "BY")
                        (push (list :by form) parts)
                        (setf tokens rest)))
                     ((and (symbolp word) (cdr (assoc (symbol-name word) *ml-limit-words*
                                                      :test #'string=)))
                      (when limit (ml-fail tokens "two limits in one FOR"))
                      (multiple-value-bind (form rest) (ml-take-form (rest tokens) word)
                        (setf limit (cdr (assoc (symbol-name word) *ml-limit-words*
                                                :test #'string=)))
                        (push (list :limit form) parts)
                        (setf tokens rest)))
                     (t (return)))))
           (when (null parts)
             (ml-fail tokens "~A is not a known keyword in a FOR clause" (first tokens)))
           (when (and (member limit '(:downto :above)) (not (assoc :from parts)))
             (ml-fail tokens "a downward FOR needs FROM"))
           (values (list :for-arith var (nreverse parts) limit) tokens)))))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun ml-parse-selectable (tokens)
    "One clause that may follow WHEN, UNLESS, AND or ELSE."
    (multiple-value-bind (clause rest) (ml-parse-clause tokens)
      (unless (member (first clause) '(:do :acc :return :cond))
        (ml-fail tokens "~S does not introduce a clause that can follow WHEN" (first tokens)))
      (values clause rest)))

  (defun ml-parse-selectables (tokens)
    "A clause followed by any number of AND clauses."
    (let ((clauses '()))
      (multiple-value-bind (clause rest) (ml-parse-selectable tokens)
        (push clause clauses)
        (setf tokens rest))
      (loop while (ml-word-p (first tokens) "AND")
            do (multiple-value-bind (clause rest) (ml-parse-selectable (rest tokens))
                 (push clause clauses)
                 (setf tokens rest)))
      (values (nreverse clauses) tokens)))

  (defun ml-parse-clause (tokens)
    "Parse one clause from the front of TOKENS. Returns (values clause rest)."
    (let ((word (first tokens)))
      (cond
        ((ml-word-p word "WITH")
         (multiple-value-bind (var rest) (ml-take-variable (rest tokens) "WITH")
           (when (ml-word-p (first rest) "AND")
             (ml-fail rest "WITH ... AND (parallel binding) is not supported by mini-loop"))
           (if (ml-word-p (first rest) "=")
               (multiple-value-bind (init rest) (ml-take-form (rest rest) "=")
                 (values (list :with var init) rest))
               (values (list :with var nil) rest))))
        ((ml-word-p word "FOR" "AS") (ml-parse-for (rest tokens)))
        ((ml-word-p word "REPEAT")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "REPEAT")
           (values (list :repeat form (gensym "COUNT")) rest)))
        ((ml-word-p word "DO" "DOING")
         (multiple-value-bind (forms rest) (ml-take-compound-forms (rest tokens) "DO")
           (values (list :do forms) rest)))
        ((ml-word-p word "INITIALLY")
         (multiple-value-bind (forms rest) (ml-take-compound-forms (rest tokens) "INITIALLY")
           (values (list :initially forms) rest)))
        ((ml-word-p word "FINALLY")
         (multiple-value-bind (forms rest) (ml-take-compound-forms (rest tokens) "FINALLY")
           (values (list :finally forms) rest)))
        ((ml-word-p word "WHILE")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "WHILE")
           (values (list :while form) rest)))
        ((ml-word-p word "UNTIL")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "UNTIL")
           (values (list :until form) rest)))
        ((ml-word-p word "ALWAYS")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "ALWAYS")
           (values (list :always form) rest)))
        ((ml-word-p word "NEVER")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "NEVER")
           (values (list :never form) rest)))
        ((ml-word-p word "THEREIS")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "THEREIS")
           (values (list :thereis form) rest)))
        ((ml-word-p word "RETURN")
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) "RETURN")
           (values (list :return form) rest)))
        ((ml-accumulation-kind word)
         (multiple-value-bind (form rest) (ml-take-form (rest tokens) word)
           (if (ml-word-p (first rest) "INTO")
               (multiple-value-bind (var rest) (ml-take-variable (rest rest) "INTO")
                 (values (list :acc (ml-accumulation-kind word) form var) rest))
               (values (list :acc (ml-accumulation-kind word) form nil) rest))))
        ((ml-word-p word "WHEN" "IF" "UNLESS")
         (multiple-value-bind (test rest) (ml-take-form (rest tokens) word)
           (multiple-value-bind (then rest) (ml-parse-selectables rest)
             (let ((else '()))
               (when (ml-word-p (first rest) "ELSE")
                 (multiple-value-setq (else rest) (ml-parse-selectables (rest rest))))
               (when (ml-word-p (first rest) "END")
                 (setf rest (rest rest)))
               (values (list :cond (if (ml-word-p word "UNLESS") :unless :when) test then else)
                       rest)))))
        ((ml-word-p word "NAMED")
         (ml-fail tokens "NAMED must be the first clause"))
        ((ml-word-p word "AND")
         (ml-fail tokens "AND is only allowed inside WHEN, UNLESS and ELSE in mini-loop"))
        ((consp word)
         (ml-fail tokens "a compound form ~S cannot follow loop keywords" word))
        (t (ml-fail tokens "unknown loop keyword ~S" word)))))

  (defun ml-parse (tokens)
    "Parse an extended loop. Returns (values block-name clauses)."
    (let ((name nil) (clauses '()))
      (when (ml-word-p (first tokens) "NAMED")
        (multiple-value-bind (var rest) (ml-take-variable (rest tokens) "NAMED")
          (setf name var tokens rest)))
      (loop while tokens
            do (multiple-value-bind (clause rest) (ml-parse-clause tokens)
                 (push clause clauses)
                 (setf tokens rest)))
      (values name (nreverse clauses)))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *ml-block* nil "The name of the block that RETURN, ALWAYS and NEVER leave.")
  (defvar *ml-end-tag* nil "The TAGBODY tag of the epilogue; WHILE and UNTIL jump to it.")
  (defvar *ml-accumulators* nil
    "While generating code: a list of (name kind variable tail seen). NAME is NIL for the
anonymous accumulator, whose value the loop returns.")
  (defvar *ml-arith-variables* nil
    "An alist (clause limit-variable . by-variable) for the arithmetic FOR clauses.")

  (defun ml-walk-clauses (function clauses)
    "Call FUNCTION on every clause, including those inside conditionals."
    (dolist (clause clauses)
      (funcall function clause)
      (when (eq (first clause) :cond)
        (ml-walk-clauses function (fourth clause))
        (ml-walk-clauses function (fifth clause)))))

  (defun ml-collect-accumulators (clauses)
    "One accumulator per INTO name, plus one anonymous. A name used with two kinds is an error."
    (let ((table '()))
      (ml-walk-clauses
       (lambda (clause)
         (when (eq (first clause) :acc)
           (destructuring-bind (kind form name) (rest clause)
             (declare (ignore form))
             (let ((entry (assoc name table)))
               (cond ((null entry)
                      (push (list name kind
                                  (or name (gensym "ACC"))
                                  (and (eq kind :collect) (gensym "TAIL"))
                                  (and (member kind '(:maximize :minimize)) (gensym "SEEN")))
                            table))
                     ((not (eq (second entry) kind))
                      (ml-fail (list kind)
                               "incompatible accumulation kinds ~A and ~A for ~:[the loop value~;~:*~A~]"
                               (second entry) kind name)))))))
       clauses)
      (nreverse table)))

  (defun ml-accumulation-form (kind form name)
    "The code that adds the value of FORM to the accumulator called NAME."
    (destructuring-bind (name-ignored kind-ignored variable tail seen)
        (assoc name *ml-accumulators*)
      (declare (ignore name-ignored kind-ignored))
      (with-gensyms (cell value)
        (ecase kind
          (:collect `(let ((,cell (list ,form)))
                       (if ,tail (setf (cdr ,tail) ,cell) (setq ,variable ,cell))
                       (setq ,tail ,cell)))
          (:sum `(setq ,variable (+ ,variable ,form)))
          (:count `(when ,form (setq ,variable (1+ ,variable))))
          ((:maximize :minimize)
           `(let ((,value ,form))
              (if ,seen
                  (when (,(if (eq kind :maximize) '> '<) ,value ,variable)
                    (setq ,variable ,value))
                  (setq ,variable ,value ,seen t))))))))

  (defun ml-clause-forms (clause)
    "The forms a main clause contributes to one iteration. They are always conses, because
they are placed in a TAGBODY, where an atom would be a tag."
    (ecase (first clause)
      (:do (copy-list (second clause)))
      (:while `((unless ,(second clause) (go ,*ml-end-tag*))))
      (:until `((when ,(second clause) (go ,*ml-end-tag*))))
      (:always `((unless ,(second clause) (return-from ,*ml-block* nil))))
      (:never `((when ,(second clause) (return-from ,*ml-block* nil))))
      (:thereis (with-gensyms (value)
                  `((let ((,value ,(second clause)))
                      (when ,value (return-from ,*ml-block* ,value))))))
      (:return `((return-from ,*ml-block* ,(second clause))))
      (:acc (destructuring-bind (kind form name) (rest clause)
              (list (ml-accumulation-form kind form name))))
      (:cond (destructuring-bind (sign test then else) (rest clause)
               (list `(if ,(if (eq sign :when) test `(not ,test))
                          (progn ,@(mapcan #'ml-clause-forms then) nil)
                          (progn ,@(mapcan #'ml-clause-forms else) nil))))))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun ml-limit-variable (clause) (second (assoc clause *ml-arith-variables*)))
  (defun ml-by-variable (clause) (cddr (assoc clause *ml-arith-variables*)))

  (defun ml-driver-bindings (clause)
    "The LET* bindings of a variable clause, in the order its forms must be evaluated."
    (ecase (first clause)
      (:with (list (list (second clause) (third clause))))
      (:repeat (list (list (third clause) (second clause))))
      (:for-in (destructuring-bind (var form tail) (rest clause)
                 (list (list var nil) (list tail form))))
      ((:for-equals :for-then) (list (list (second clause) nil)))
      (:for-arith
       ;; The variable is bound where FROM appears (first, when there is no FROM); LIMIT and BY
       ;; get a variable each, where they appear: textual order is evaluation order.
       (destructuring-bind (var parts limit) (rest clause)
         (declare (ignore limit))
         (let ((bindings (loop for part in parts
                               collect (ecase (first part)
                                         (:from (list var (second part)))
                                         (:limit (list (ml-limit-variable clause) (second part)))
                                         (:by (list (ml-by-variable clause) (second part)))))))
           (if (assoc :from parts)
               bindings
               (cons (list var 0) bindings)))))))

  (defun ml-driver-actions (clause)
    "(values first-iteration-form next-iteration-form) for a variable clause that steps."
    (ecase (first clause)
      (:repeat (let ((action `(progn (when (<= ,(third clause) 0) (go ,*ml-end-tag*))
                                     (decf ,(third clause)))))
                 (values action action)))
      (:for-in (destructuring-bind (var form tail) (rest clause)
                 (declare (ignore form))
                 (let ((action `(progn (when (endp ,tail) (go ,*ml-end-tag*))
                                       (setq ,var (car ,tail))
                                       (setq ,tail (cdr ,tail)))))
                   (values action action))))
      (:for-equals (let ((action `(setq ,(second clause) ,(third clause))))
                     (values action action)))
      (:for-then (destructuring-bind (var init then) (rest clause)
                   (values `(setq ,var ,init) `(setq ,var ,then))))
      (:for-arith
       (destructuring-bind (var parts limit) (rest clause)
         (let* ((bound (ml-limit-variable clause))
                (step (if (assoc :by parts) (ml-by-variable clause) 1))
                (down (member limit '(:downto :above)))
                (test (ecase limit
                        ((nil) nil)
                        (:to `(> ,var ,bound))
                        (:below `(>= ,var ,bound))
                        (:downto `(< ,var ,bound))
                        (:above `(<= ,var ,bound))))
                (check (when test `((when ,test (go ,*ml-end-tag*))))))
           (values (and check `(progn ,@check))
                   `(progn (setq ,var (,(if down '- '+) ,var ,step)) ,@check))))))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun ml-expand (tokens)
    "The expansion of (mini-loop . TOKENS)."
    (if (every #'consp tokens)
        ;; a "simple" loop: only compound forms. An endless loop in a NIL block.
        (let ((top (gensym "TOP")))
          `(block nil (tagbody ,top ,@tokens (go ,top))))
        (multiple-value-bind (name clauses) (ml-parse tokens)
          (let* ((*ml-block* name)
                 (*ml-end-tag* (gensym "END"))
                 (*ml-accumulators* (ml-collect-accumulators clauses))
                 (*ml-arith-variables*
                   (loop for clause in clauses
                         when (eq (first clause) :for-arith)
                           collect (list* clause (gensym "LIMIT") (gensym "BY"))))
                 (next (gensym "NEXT"))
                 (first-time (gensym "FIRST"))
                 (variable-clause-p (lambda (clause)
                                      (member (first clause)
                                              '(:with :repeat :for-in :for-equals :for-then
                                                :for-arith))))
                 (bindings (append
                            (loop for (nil kind variable tail seen) in *ml-accumulators*
                                  collect (list variable
                                                (if (eq kind :collect) nil 0))
                                  when tail collect (list tail nil)
                                  when seen collect (list seen nil))
                            (mapcan #'ml-driver-bindings
                                    (remove-if-not variable-clause-p clauses))))
                 (initially (loop for c in clauses
                                  when (eq (first c) :initially) append (copy-list (second c))))
                 (finally (loop for c in clauses
                                when (eq (first c) :finally) append (copy-list (second c))))
                 (body (loop for c in clauses
                             append (cond
                                      ((member (first c) '(:with :initially :finally))
                                       '())
                                      ((funcall variable-clause-p c)
                                       (multiple-value-bind (first-action next-action)
                                           (ml-driver-actions c)
                                         (cond ((and (null first-action) (null next-action)) '())
                                               ((equal first-action next-action)
                                                (list first-action))
                                               (t (list `(if ,first-time
                                                             ,first-action
                                                             ,next-action))))))
                                      (t (ml-clause-forms c)))))
                 (anonymous (assoc nil *ml-accumulators*))
                 (result (cond (anonymous (third anonymous))
                               ((find-if (lambda (c) (member (first c) '(:always :never)))
                                         clauses)
                                t)
                               (t nil))))
            `(block ,name
               (let* ,bindings
                 (declare (ignorable ,@(mapcar #'first bindings)))
                 ,@initially
                 (let ((,first-time t))
                   (declare (ignorable ,first-time))
                   (tagbody
                      ,next
                      ,@body
                      (setq ,first-time nil)
                      (go ,next)
                      ,*ml-end-tag*
                      ,@finally))
                 ,result)))))))

(defmacro mini-loop (&rest tokens)
  "A subset of LOOP written from scratch. The grammar is in section 26.4."
  (ml-expand tokens))
(defvar *ml-trace* '() "Tags recorded by ML-NOTE, in order.")

(defun ml-note (tag &optional (value 0))
  "Record TAG on the trace and return VALUE: a side effect that makes evaluation order visible."
  (push tag *ml-trace*)
  value)

(defmacro with-ml-trace (form)
  "Run FORM; return (list-of-its-values trace)."
  `(progn (setf *ml-trace* '())
          (let ((result (multiple-value-list ,form)))
            (list result (reverse *ml-trace*)))))

(defmacro both-loops ((&rest values) (&rest trace) &body tokens)
  "Check that LOOP and MINI-LOOP both return VALUES and leave TRACE, for the program TOKENS.
The expectations are written by hand: neither implementation is the oracle here."
  `(progn (check (equal (with-ml-trace (loop ,@tokens)) '(,values ,trace)))
          (check (equal (with-ml-trace (mini-loop ,@tokens)) '(,values ,trace)))))

(defun ml-expansion-outcome (form)
  "ACCEPTED if FORM macroexpands, REJECTED if the expansion signals an error."
  (handler-case (progn (macroexpand-1 form) :accepted)
    (error () :rejected)))

(deftest test-loop-values-agree-with-sbcl
  ;; the clauses of the subset, one value each; the empty cases are part of the language
  (both-loops ((1 4 9)) () for x in '(1 2 3) collect (* x x))
  (both-loops (6) () for x in '(1 2 3) sum x)
  (both-loops (2) () for x in '(1 2 3 4) count (evenp x))
  (both-loops (9) () for x in '(3 9 4) maximize x)
  (both-loops (3) () for x in '(5 3 4) minimize x)
  (both-loops (nil) () for x in nil collect x)
  (both-loops (0) () for x in nil sum x)
  (both-loops (0) () for x in nil count x)
  ;; Not specified by the standard, and a choice of SBCL: MAXIMIZE of nothing is 0.
  (both-loops (0) () for x in nil maximize x)
  (both-loops (t) () for x in nil always nil)
  (both-loops (nil) () for x in nil thereis x)
  (both-loops (nil) () for x in '(1 2) always (> x 5))
  (both-loops (t) () for x in '(1 2) never (> x 5))
  (both-loops (2) () for x in '(1 2 3) thereis (and (> x 1) x))
  ;; ranges: the three limit forms, both directions, BY, and the default start 0
  (both-loops ((1 2 3 4 5)) () for x from 1 to 5 collect x)
  (both-loops ((1 2 3)) () for x from 1 below 4 collect x)
  (both-loops ((5 3 1)) () for x from 5 downto 1 by 2 collect x)
  (both-loops ((5 4 3 2)) () for x from 5 above 1 collect x)
  (both-loops ((0 1 2 3)) () for x upto 3 collect x)
  (both-loops (nil) () for x from 1 to 0 collect x)
  (both-loops (nil) () repeat -2 collect 1)
  (both-loops ((1 2 4 8 16)) () for x = 1 then (* 2 x) repeat 5 collect x)
  ;; conditionals, INTO, and a named block
  (both-loops ((2 4)) () for x in '(1 2 3 4) when (evenp x) collect x)
  (both-loops ((1 3)) () for x in '(1 2 3 4) unless (evenp x) collect x)
  (both-loops (((1 2 3) 3)) () for x in '(1 2 3) collect x into l
              finally (return (list l (length l))))
  (both-loops (:out) () named outer for x in '(1 2)
              do (loop for y in '(1 2) do (return-from outer :out)))
  (both-loops (:early) () for x in '(1 2 3) when (= x 2) return :early))

(deftest test-loop-evaluation-order-agrees-with-sbcl
  ;; Every form is evaluated in the order it is written, and the right number of times.
  ;; FOR clauses after the first are stepped only if the earlier ones did not end the loop:
  (both-loops (((1 5) (2 6))) (:list :y-init :y-step)
              for x in (ml-note :list '(1 2))
              for y = (ml-note :y-init 5) then (ml-note :y-step 6)
              collect (list x y))
  (both-loops (nil) (:list)
              for x in (ml-note :list '())
              for y = (ml-note :y-init 5) then (ml-note :y-step 6)
              collect (list x y))
  ;; the list and the limits are evaluated once, in the order written, mixed with WITH
  (both-loops ((a)) (:l1 :l2 :body)
              for x in (ml-note :l1 '(1 2)) for y in (ml-note :l2 '(a))
              collect (ml-note :body y))
  (both-loops ((1 2 3)) (:w1 :from :to :by :w2 :body :body :body)
              with a = (ml-note :w1 1)
              for x from (ml-note :from 1) to (ml-note :to 3) by (ml-note :by 1)
              with b = (ml-note :w2 2)
              collect (ml-note :body x))
  (both-loops ((1 2 3)) (:from :by :to :body :body :body)
              for x from (ml-note :from 1) by (ml-note :by 1) to (ml-note :to 3)
              collect (ml-note :body x))
  ;; REPEAT is a test before each iteration, FOR = ... THEN is stepped in order with it
  (both-loops (nil) (:n :x :body :xs :body)
              repeat (ml-note :n 2) for x = (ml-note :x 1) then (ml-note :xs 2)
              do (ml-note :body))
  (both-loops (nil) (:n :x :body :xs :body :xs)
              for x = (ml-note :x 1) then (ml-note :xs 2) repeat (ml-note :n 2)
              do (ml-note :body))
  ;; INITIALLY runs after the WITH bindings; FINALLY after normal termination only
  (both-loops (nil) (:with :init :body :fin)
              initially (ml-note :init) with a = (ml-note :with)
              for x in '(1) do (ml-note :body) finally (ml-note :fin))
  (both-loops (t) (:alw :alw :fin)
              for x in '(1 2) always (ml-note :alw t) finally (ml-note :fin))
  (both-loops (nil) (:nv)
              for x in '(1 2) never (ml-note :nv t) finally (ml-note :fin))
  ;; WHILE ends the loop and runs FINALLY, and its position among the clauses matters
  (both-loops (nil) (:y :while :b :y :while :b :y :while :fin)
              for x in '(1 2 3) for y = (ml-note :y x)
              while (ml-note :while (< y 3)) do (ml-note :b) finally (ml-note :fin))
  (both-loops ((1 2)) (:w :w :w)
              while (ml-note :w t) for x in '(1 2) collect x)
  ;; a FOR ... IN variable is still NIL when a later WITH is evaluated; a FROM variable is not
  (both-loops ((nil nil)) ()
              for x in '(1 2) with y = x collect y)
  (both-loops ((1 1)) ()
              for x from 1 to 2 with y = x collect y)
  ;; a conditional clause with AND
  (both-loops (nil) (:test :body :body2 :test)
              for x in '(1 2) when (ml-note :test (oddp x))
              do (ml-note :body) and do (ml-note :body2)))

(deftest test-loop-keywords-are-compared-by-name
  ;; LOOP compares keywords by NAME, so uninterned symbols and keywords work, in both.
  (check (equal (loop #:for x #:in '(1 2) #:collect x) '(1 2)))
  (check (equal (mini-loop #:for x #:in '(1 2) #:collect x) '(1 2)))
  (check (equal (mini-loop :for x :in '(1 2) :collect x) '(1 2)))
  ;; a simple loop has only compound forms and an implicit NIL block
  (check (eql (let ((n 0)) (loop (incf n) (when (> n 2) (return n)))) 3))
  (check (eql (let ((n 0)) (mini-loop (incf n) (when (> n 2) (return n)))) 3)))

(defparameter *ill-formed-loops*
  '((for) (for x collect x) (for x in '(1) frobnicate x) (collect) (named) (named a named b return 1)
    (repeat) (with = 1 return 2) (for x in '(1 2) do) (for x in '(1 2) when collect x)
    (for x in '(1) finally return x)
    (for x in '(1 2) collect x into 5))
  "Programs that LOOP and MINI-LOOP both reject, with a different message.")

(defparameter *stricter-than-loop*
  '((for x in '(1 2) and y in '(a b) collect (list x y))
    (with a = 1 and b = 2 return (list a b))
    (for x in '(1 2) collect x append (list x))
    (for x upfrom 3 repeat 2 collect x)
    (for x across #(1 2 3) sum x)
    (for x on '(1 2 3) collect x)
    (for x being the elements of '(1 2) collect x)
    (for x from 1 to 3 below 5 collect x))
  "Programs that LOOP accepts and the subset deliberately does not.")

(deftest test-loop-syntax-errors
  (dolist (tokens *ill-formed-loops*)
    (check (eq (ml-expansion-outcome (cons 'loop tokens)) :rejected))
    (check (eq (ml-expansion-outcome (cons 'mini-loop tokens)) :rejected))
    (check (handler-case (progn (macroexpand-1 (cons 'mini-loop tokens)) nil)
             (mini-loop-syntax-error () t))))
  (dolist (tokens *stricter-than-loop*)
    (check (eq (ml-expansion-outcome (cons 'loop tokens)) :accepted))
    (check (eq (ml-expansion-outcome (cons 'mini-loop tokens)) :rejected)))
  ;; both conditions are program errors, and ours names what it found
  (check (typep (handler-case (macroexpand-1 '(loop for x in)) (error (c) c)) 'program-error))
  (let ((condition (handler-case (macroexpand-1 '(mini-loop for x in '(1) frobnicate x))
                     (mini-loop-syntax-error (c) c))))
    (check (typep condition 'program-error))
    (check (search "FROBNICATE" (princ-to-string condition)))
    (check (search "unknown loop keyword" (mini-loop-error-message condition))))
  ;; two accumulation kinds for the loop value, and for one INTO variable
  (check (eq (ml-expansion-outcome '(mini-loop for x in l collect x sum x)) :rejected))
  (check (eq (ml-expansion-outcome '(mini-loop for x in l collect x into a sum x into a)) :rejected))
  (check (eq (ml-expansion-outcome '(mini-loop for x in l collect x into a sum x into b)) :accepted)))

(defun ml-tree-contains (symbol tree)
  (cond ((eq symbol tree) t)
        ((consp tree) (or (ml-tree-contains symbol (car tree))
                          (ml-tree-contains symbol (cdr tree))))))

(deftest test-mini-loop-expansion
  (let ((expansion (macroexpand-1 '(mini-loop for x in l collect x))))
    (check (eq (first expansion) 'block))
    (check (null (second expansion)))                         ; the NIL block of an unnamed loop
    (check (not (ml-tree-contains 'loop expansion)))          ; built on TAGBODY, not on LOOP
    (check (ml-tree-contains 'tagbody expansion)))
  (check (eq (second (macroexpand-1 '(mini-loop named outer repeat 1))) 'outer))
  ;; a NAMED loop has no NIL block: RETURN in its body is a compile-time error (also in LOOP)
  (dolist (operator '(loop mini-loop))
    (check (eq (handler-case (funcall (compile-quietly-for-test
                                       `(lambda () (,operator named b repeat 1 do (return 1)))))
                 (error () :error))
               :error)))
  ;; hygiene: the user's variables may have the names the macro uses for its own temporaries
  (check (equal (mini-loop for x in '(1 2 3) collect x into cell finally (return cell)) '(1 2 3)))
  (check (equal (loop for x in '(1 2 3) collect x into cell finally (return cell)) '(1 2 3)))
  (check (eql (mini-loop for x in '(3 9 4) maximize x into value finally (return value)) 9))
  (check (equal (mini-loop for value in '(1 2 3) thereis (and (> value 1) (list value))) '(2)))
  (check (equal (mini-loop with next = 5 for first in '(1 2) collect (+ next first)) '(6 7))))
(defun gen-loop-program (rng)
  "A random program in the subset: a list of loop tokens. Every variable holds an integer and
every program terminates. Programs mention A and B (parameters) and TRACE (a list that
side-effecting forms push onto), so that the order and number of evaluations is observable.
A form evaluated before the first iteration only mentions variables that are bound by then:
the variable of a FOR ... IN, = or THEN clause is NIL at that point."
  (let ((tag 0) (counter 0)
        (vars (list 'a 'b))               ; visible to forms evaluated inside the iteration
        (prologue-vars (list 'a 'b))      ; visible to forms evaluated before it
        (with-vars '()))
    (labels ((pick (items) (nth (random-below rng (length items)) items))
             (chance (n) (zerop (random-below rng n)))
             (fresh (prefix) (intern (format nil "~A~D" prefix (incf counter)) :cs))
             (next-tag () (intern (format nil "T~D" (incf tag)) :keyword))
             (traced (form) (if (chance 6) `(progn (push ,(next-tag) trace) ,form) form))
             (expr (depth &optional (names vars))
               (traced
                (if (or (zerop depth) (chance 3))
                    (if (chance 3) (- (random-below rng 8) 2) (pick names))
                    (ecase (random-below rng 5)
                      (0 `(+ ,(expr (1- depth) names) ,(expr (1- depth) names)))
                      (1 `(- ,(expr (1- depth) names) ,(expr (1- depth) names)))
                      (2 `(* ,(expr (1- depth) names) ,(1+ (random-below rng 3))))
                      (3 `(mod ,(expr (1- depth) names) ,(1+ (random-below rng 4))))
                      (4 `(min ,(expr (1- depth) names) ,(expr (1- depth) names)))))))
             (pred (depth)
               (traced
                (if (or (zerop depth) (chance 2))
                    (ecase (random-below rng 5)
                      (0 `(oddp ,(expr 1)))
                      (1 `(evenp ,(expr 1)))
                      (2 `(< ,(expr 1) ,(expr 1)))
                      (3 `(> ,(expr 1) ,(expr 1)))
                      (4 `(= ,(expr 1) ,(expr 1))))
                    (ecase (random-below rng 2)
                      (0 `(and ,(pred (1- depth)) ,(pred (1- depth))))
                      (1 `(not ,(pred (1- depth))))))))
             (list-expr ()
               (traced
                (ecase (random-below rng 4)
                  (0 `',(loop repeat (random-below rng 6) collect (- (random-below rng 8) 2)))
                  (1 `(list ,(expr 1 prologue-vars) ,(expr 1 prologue-vars)))
                  (2 `(list ,(expr 1 prologue-vars) ,(expr 1 prologue-vars)
                            ,(expr 1 prologue-vars)))
                  (3 nil))))
             (bound () `(mod ,(expr 1 prologue-vars) 8))
             (step-form () `(1+ (mod ,(expr 1 prologue-vars) 3)))
             (driver (kind)
               (let ((var (fresh "V")))
                 (multiple-value-prog1
                     (ecase kind
                       (:with (push var with-vars)
                        `(with ,var = ,(expr 2 prologue-vars)))
                       (:in `(for ,var in ,(list-expr)))
                       (:repeat `(repeat ,(expr 1 prologue-vars)))
                       (:equals `(for ,var = ,(expr 2)))
                       (:then `(for ,var = ,(expr 1) then (+ ,var ,(expr 1))))
                       (:arith
                        (ecase (random-below rng 9)
                          (0 `(for ,var from ,(expr 1 prologue-vars) to ,(bound)))
                          (1 `(for ,var from ,(expr 1 prologue-vars) below ,(bound)))
                          (2 `(for ,var from ,(expr 1 prologue-vars) downto ,(bound)))
                          (3 `(for ,var from ,(expr 1 prologue-vars) above ,(bound)))
                          (4 `(for ,var to ,(bound)))
                          (5 `(for ,var below ,(bound)))
                          (6 `(for ,var from ,(expr 1 prologue-vars) to ,(bound)
                                   by ,(step-form)))
                          (7 `(for ,var from ,(expr 1 prologue-vars) by ,(step-form)
                                   upto ,(bound)))
                          (8 `(for ,var from ,(expr 1 prologue-vars) downto ,(bound)
                                   by ,(step-form)))))
                       (:unbounded `(for ,var from ,(expr 1 prologue-vars))))
                   (unless (eq kind :repeat)
                     (push var vars)
                     (when (member kind '(:with :arith :unbounded))
                       (push var prologue-vars))))))
             (state-form ()
               `(push (list ,(next-tag)
                            ,@(loop repeat (1+ (random-below rng 2)) collect (pick vars)))
                      trace)))
      (let* ((mode (pick '(:none :collect :sum :count :maximize :minimize
                           :always :never :thereis)))
             (accumulating (member mode '(:collect :sum :count :maximize :minimize)))
             (kinds (append (list (pick '(:in :arith :repeat)))      ; one bounded driver
                            (loop repeat (random-below rng 3)
                                  collect (pick '(:in :arith :repeat :equals :then :unbounded)))
                            (loop repeat (random-below rng 3) collect :with)))
             (ordered (let ((items (copy-list kinds)) (result '()))
                        (loop while items
                              do (let ((item (pick items)))
                                   (setf items (remove item items :count 1))
                                   (push item result)))
                        result))
             (header (append (when (chance 4) (list 'named (fresh "BLK")))
                             (when (chance 4) (list 'initially `(push :init trace)))
                             (loop for kind in ordered append (driver kind))))
             (final-vars (append (list 'a 'b) with-vars))
             (name (when (eq (first header) 'named) (second header))))
        (labels ((accumulation ()
                   (let ((into (when (chance 3) (pick '(s1 s2)))))
                     `(,(ecase mode
                          (:collect (pick '(collect collecting)))
                          (:sum (pick '(sum summing)))
                          (:count (pick '(count counting)))
                          (:maximize (pick '(maximize maximizing)))
                          (:minimize (pick '(minimize minimizing))))
                       ,(if (eq mode :count) (pred 1) (expr 2))
                       ,@(when into `(into ,into)))))
                 (selectable ()
                   (ecase (random-below rng (if accumulating 5 3))
                     (0 `(do ,(state-form)))
                     (1 `(do ,(state-form) ,(state-form)))
                     (2 `(return ,(expr 1)))
                     ((3 4) (accumulation)))))
          (let ((main '()))
            (loop repeat (random-below rng 5)
                  do (ecase (random-below rng 5)
                       (0 (push `(do ,(state-form)) main))
                       (1 (push `(while ,(pred 1)) main))
                       (2 (push `(until ,(pred 2)) main))
                       ((3 4)
                        (push `(,(pick '(when if unless)) ,(pred 1)
                                ,@(selectable)
                                ,@(when (chance 3) `(and do ,(state-form)))
                                ,@(when (chance 3) (cons 'else (selectable))))
                              main))))
            (when accumulating (push (accumulation) main))
            (case mode
              (:always (push `(always ,(pred 1)) main))
              (:never (push `(never ,(pred 1)) main))
              (:thereis (push `(thereis ,(expr 1)) main)))
            (setf main (nreverse main))
            (append header
                    (loop for clause in main append clause)
                    (when (chance 3)
                      `(finally (push (list :fin ,(pick final-vars) ,(pick final-vars)) trace)))
                    (when (chance 5)
                      `(finally (return-from ,name (list ,(pick final-vars) ,(pick final-vars))))))))))))

(defun ml-run-program (operator tokens a b)
  "Run (OPERATOR . TOKENS) with parameters A and B. Returns (value trace), or (:error type)
for an error that escapes the loop."
  (let ((function (compile-quietly-for-test
                   `(lambda (a b)
                      (declare (ignorable a b))
                      (let ((trace '()))
                        (let ((result (handler-case (,operator ,@tokens)
                                        (error (e) (list :error (type-of e))))))
                          (list result (reverse trace))))))))
    (funcall function a b)))

(defun ml-error-result-p (outcome)
  "Did the program, as run by ML-RUN-PROGRAM, end in an error?"
  (let ((value (first outcome)))
    (and (consp value) (eq (first value) :error))))

(deftest test-mini-loop-against-loop-on-random-programs
  ;; Value AND trace must agree, and no generated program may be rejected or fail: a program
  ;; that both implementations reject would agree trivially and test nothing.
  (let ((*property-trials* 400))
    (check (for-all ((program #'gen-loop-program)
                     (a (lambda (rng) (- (random-below rng 8) 2)))
                     (b (lambda (rng) (random-below rng 6))))
             (let ((real (ml-run-program 'loop program a b))
                   (mine (ml-run-program 'mini-loop program a b)))
               (and (equal real mine)
                    (not (ml-error-result-p real))))))))

(defun ml-words (tokens)
  "The names of the symbols in TOKENS, as a list of strings."
  (let ((names '()))
    (labels ((walk (x)
               (cond ((symbolp x) (push (symbol-name x) names))
                     ((consp x) (walk (car x)) (walk (cdr x))))))
      (walk tokens))
    names))

(deftest test-loop-generator-coverage
  ;; What the random programs contain, MEASURED: in 400 programs (seed 2024) every keyword of the
  ;; subset occurs in at least 17 of them, and the programs do real work.
  (let* ((rng (make-rng 2024)) (n 400) (counts (make-hash-table :test 'equal))
         (with-trace 0) (long-trace 0) (with-value 0))
    (dotimes (i n)
      (let* ((program (gen-loop-program rng))
             (outcome (ml-run-program 'loop program 3 2)))
        (dolist (word (remove-duplicates (ml-words program) :test #'string=))
          (incf (gethash word counts 0)))
        (when (second outcome) (incf with-trace))
        (when (> (length (second outcome)) 4) (incf long-trace))
        (when (first outcome) (incf with-value))))
    (dolist (word '("FOR" "IN" "FROM" "TO" "UPTO" "BELOW" "DOWNTO" "ABOVE" "BY" "THEN" "REPEAT"
                    "WITH" "WHEN" "IF" "UNLESS" "AND" "ELSE" "WHILE" "UNTIL" "ALWAYS" "NEVER"
                    "THEREIS" "COLLECT" "COLLECTING" "SUM" "SUMMING" "COUNT" "COUNTING"
                    "MAXIMIZE" "MAXIMIZING" "MINIMIZE" "MINIMIZING" "INTO" "NAMED" "INITIALLY"
                    "FINALLY" "RETURN" "DO"))
      (check (>= (gethash word counts 0) 10)))
    (check (>= with-trace 300))
    (check (>= long-trace 80))
    (check (>= with-value 150))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (define-condition mini-format-syntax-error (error)
    ((message :initarg :message :reader mini-format-error-message)
     (control :initarg :control :reader mini-format-error-control)
     (position :initarg :position :reader mini-format-error-position))
    (:report (lambda (condition stream)
               (format stream "mini-format: ~A, at position ~D of ~S"
                       (mini-format-error-message condition)
                       (mini-format-error-position condition)
                       (mini-format-error-control condition)))))

  (defvar *mf-control* "" "The control string being parsed, for error messages.")

  (defun mf-fail (position control &rest arguments)
    (error 'mini-format-syntax-error
           :message (apply #'format nil control arguments)
           :control *mf-control*
           :position position))

  ;; ---- step 1: the control string to a flat list of tokens ----------------------------

  (defun mf-tokenize (control)
    "A list of (:text string) and (:dir char params colon at position). A parameter is an
integer, a character, :ARG (written V) or NIL (omitted, as in ~,'0D)."
    (let ((tokens '()) (i 0) (n (length control)) (text (make-string-output-stream)))
      (flet ((flush ()
               (let ((s (get-output-stream-string text)))
                 (when (plusp (length s)) (push (list :text s) tokens)))))
        (loop while (< i n)
              do (let ((c (char control i)))
                   (if (char/= c #\~)
                       (progn (write-char c text) (incf i))
                       (let ((start i) (params '()) (colon nil) (at nil))
                         (flush)
                         (incf i)
                         ;; parameters, separated by commas
                         (loop
                           (let ((param :none))
                             (cond ((>= i n) (mf-fail start "the string ends inside a directive"))
                                   ((or (digit-char-p (char control i))
                                        (and (find (char control i) "+-") (< (1+ i) n)
                                             (digit-char-p (char control (1+ i)))))
                                    (let ((end (position-if-not
                                                (lambda (ch) (or (digit-char-p ch) (find ch "+-")))
                                                control :start i)))
                                      (setf param (parse-integer control :start i :end end)
                                            i (or end n))))
                                   ((char= (char control i) #\')
                                    (when (>= (1+ i) n)
                                      (mf-fail start "the string ends inside a directive"))
                                    (setf param (char control (1+ i)) i (+ i 2)))
                                   ((char-equal (char control i) #\v)
                                    (setf param :arg i (1+ i)))
                                   ((char= (char control i) #\#)
                                    (mf-fail start "the # parameter is not supported")))
                             (cond ((and (< i n) (char= (char control i) #\,))
                                    (push (if (eq param :none) nil param) params)
                                    (incf i))
                                   (t (unless (eq param :none) (push param params))
                                      (return)))))
                         ;; modifiers
                         (loop while (and (< i n) (find (char control i) ":@"))
                               do (if (char= (char control i) #\:) (setf colon t) (setf at t))
                                  (incf i))
                         (when (>= i n) (mf-fail start "the string ends inside a directive"))
                         (push (list :dir (char-upcase (char control i)) (nreverse params)
                                     colon at start)
                               tokens)
                         (incf i)))))
        (flush))
      (nreverse tokens)))

  ;; ---- step 2: tokens to a tree --------------------------------------------------------
  ;; node ::= string
  ;;        | (:simple char params colon at)         A S D % & ~ ^
  ;;        | (:iterate params at body)
  ;;        | (:select params colon clauses default-index)
  ;;        | (:case colon at body)

  (defun mf-check-simple (char params colon at position)
    "Reject what the subset does not support (and say so), whatever real FORMAT accepts."
    (flet ((limit (max what)
             (when (> (length params) max)
               (mf-fail position "~~~A takes at most ~D parameter~:P (~A)" char max what))))
      (ecase char
        ((#\A #\S) (limit 1 "mincol") (when colon (mf-fail position "~~:~A is not supported" char)))
        (#\D (limit 2 "mincol, padchar"))
        ((#\% #\& #\~) (limit 1 "count")
         (when (or colon at) (mf-fail position "~~~A takes no modifiers" char)))
        (#\^ (limit 0 "none")
         (when (or colon at) (mf-fail position "~~^ takes no modifiers"))))))

  (defun mf-build (tokens expected inside-case)
    "Build nodes from TOKENS until the closing directive EXPECTED (a character, or NIL at the
top level). Returns (values nodes remaining-tokens closing-token)."
    (let ((nodes '()))
      (loop
        (when (null tokens)
          (if expected
              (mf-fail (length *mf-control*) "no ~~~A to close the open directive" expected)
              (return (values (nreverse nodes) nil nil))))
        (let ((token (pop tokens)))
          (if (eq (first token) :text)
              (push (second token) nodes)
              (destructuring-bind (char params colon at position) (rest token)
                (case char
                  ((#\} #\] #\))
                   (unless (eql char expected)
                     (mf-fail position "~~~A has no matching opening directive" char))
                   (return (values (nreverse nodes) tokens token)))
                  (#\;
                   (unless (eql expected #\])
                     (mf-fail position "~~; is only allowed inside ~~[ ... ~~]"))
                   (return (values (nreverse nodes) tokens token)))
                  (#\{
                   (when (> (length params) 1) (mf-fail position "~~{ takes at most one parameter"))
                   (when colon (mf-fail position "~~:{ is not supported"))
                   (multiple-value-bind (body rest) (mf-build tokens #\} inside-case)
                     (push (list :iterate params at body) nodes)
                     (setf tokens rest)))
                  (#\(
                   (when params (mf-fail position "~~( takes no parameters"))
                   (multiple-value-bind (body rest) (mf-build tokens #\) t)
                     (push (list :case colon at body) nodes)
                     (setf tokens rest)))
                  (#\[
                   (when (> (length params) 1) (mf-fail position "~~[ takes at most one parameter"))
                   (when at (mf-fail position "~~@[ is not supported"))
                   (let ((clauses '()) (default nil))
                     (loop
                       (multiple-value-bind (body rest closer) (mf-build tokens #\] inside-case)
                         (push body clauses)
                         (setf tokens rest)
                         (when (and default (eql (second closer) #\;))
                           (mf-fail (sixth closer) "the clause after ~~:; must be the last one"))
                         (when (eql (second closer) #\]) (return))
                         (when (fourth closer)   ; ~:; the NEXT clause is the default one
                           (when default (mf-fail (sixth closer) "two default clauses"))
                           (setf default (length clauses)))))
                     (setf clauses (nreverse clauses))
                     (when (and colon (/= (length clauses) 2))
                       (mf-fail position "~~:[ needs exactly two clauses"))
                     (push (list :select params colon clauses default) nodes)))
                  ((#\A #\S #\D #\% #\& #\~ #\^)
                   (when (and (char= char #\^) inside-case)
                     (mf-fail position "~~^ inside ~~( is not supported"))
                   (mf-check-simple char params colon at position)
                   (push (list :simple char params colon at) nodes))
                  (t (mf-fail position "unknown directive ~~~A" char)))))))))

  (defun mf-parse (control)
    "The tree for CONTROL, or a MINI-FORMAT-SYNTAX-ERROR."
    (let ((*mf-control* control))
      (values (mf-build (mf-tokenize control) nil nil)))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  ;; ---- the output functions both back ends share ---------------------------------------

  (define-condition mini-format-runtime-error (error)
    ((message :initarg :message :reader mini-format-runtime-message))
    (:report (lambda (condition stream)
               (format stream "mini-format: ~A" (mini-format-runtime-message condition)))))

  (defun mf-runtime-fail (control &rest arguments)
    (error 'mini-format-runtime-error :message (apply #'format nil control arguments)))

  (defun mf-no-more-arguments ()
    (mf-runtime-fail "no more arguments"))

  (defun mf-write-padded (string stream mincol pad-char pad-left)
    (let ((padding (max 0 (- (or mincol 0) (length string)))))
      (when pad-left (dotimes (i padding) (write-char pad-char stream)))
      (write-string string stream)
      (unless pad-left (dotimes (i padding) (write-char pad-char stream)))))

  (defun mf-emit-a (stream arg mincol at)
    (if (and mincol (plusp mincol))
        (mf-write-padded (princ-to-string arg) stream mincol #\Space at)
        (princ arg stream)))

  (defun mf-emit-s (stream arg mincol at)
    (if (and mincol (plusp mincol))
        (mf-write-padded (prin1-to-string arg) stream mincol #\Space at)
        (prin1 arg stream)))

  (defun mf-group-digits (digits)
    "Insert a comma between groups of three digits, counting from the right."
    (let ((out '()) (count 0))
      (loop for i from (1- (length digits)) downto 0
            do (when (and (plusp count) (zerop (mod count 3))) (push #\, out))
               (push (char digits i) out)
               (incf count))
      (coerce out 'string)))

  (defun mf-emit-d (stream arg mincol pad-char colon at)
    (if (integerp arg)
        (let* ((digits (format nil "~D" (abs arg)))
               (body (if colon (mf-group-digits digits) digits))
               (sign (cond ((minusp arg) "-") (at "+") (t ""))))
          (mf-write-padded (concatenate 'string sign body) stream mincol (or pad-char #\Space) t))
        (princ arg stream)))

  (defun mf-emit-newlines (stream count)
    (dotimes (i (or count 1)) (terpri stream)))

  (defun mf-emit-fresh-lines (stream count)
    (let ((count (or count 1)))
      (when (plusp count)
        (fresh-line stream)
        (dotimes (i (1- count)) (terpri stream)))))

  (defun mf-emit-tildes (stream count)
    (dotimes (i (or count 1)) (write-char #\~ stream)))

  (defun mf-case-converter (colon at)
    "The function that ~( ~) applies to the text produced by its body."
    (cond ((and colon at) #'string-upcase)
          (colon #'string-capitalize)
          (at (lambda (string)
                (let ((lower (string-downcase string))
                      (first (position-if #'alphanumericp string)))
                  (when first (setf (char lower first) (char-upcase (char lower first))))
                  lower)))
          (t #'string-downcase)))

  (defun mf-no-progress ()
    (mf-runtime-fail "an iteration used no argument, so it would never end")))
(defstruct (mf-state (:constructor make-mf-state (args))) args)

(defun mf-pop (state)
  (if (null (mf-state-args state))
      (mf-no-more-arguments)
      (pop (mf-state-args state))))

(defun mf-param (parameter state)
  (if (eq parameter :arg) (mf-pop state) parameter))

(defun mf-run (nodes stream state)
  "Run NODES, writing to STREAM and taking arguments from STATE. Returns :EXIT if a ~^ ended
the enclosing iteration (or the whole control string), and NIL otherwise."
  (dolist (node nodes nil)
    (if (stringp node)
        (write-string node stream)
        (ecase (first node)
          (:simple
           (destructuring-bind (char params colon at) (rest node)
             (ecase char
               (#\A (let ((mincol (mf-param (first params) state)))
                      (mf-emit-a stream (mf-pop state) mincol at)))
               (#\S (let ((mincol (mf-param (first params) state)))
                      (mf-emit-s stream (mf-pop state) mincol at)))
               (#\D (let* ((mincol (mf-param (first params) state))
                           (pad (mf-param (second params) state)))
                      (mf-emit-d stream (mf-pop state) mincol pad colon at)))
               (#\% (mf-emit-newlines stream (mf-param (first params) state)))
               (#\& (mf-emit-fresh-lines stream (mf-param (first params) state)))
               (#\~ (mf-emit-tildes stream (mf-param (first params) state)))
               (#\^ (when (null (mf-state-args state))
                      (return :exit))))))
          (:iterate
           (destructuring-bind (params at body) (rest node)
             (let* ((limit (mf-param (first params) state))
                    (inner (if at state (make-mf-state (mf-list-argument (mf-pop state)))))
                    (count 0))
               (loop
                 (when (or (null (mf-state-args inner)) (and limit (>= count limit)))
                   (return))
                 (let ((before (mf-state-args inner)))
                   (when (eq (mf-run body stream inner) :exit)
                     (return))
                   (incf count)
                   ;; nothing bounds the iteration and this pass used no argument: it would never end
                   (when (and (null limit)
                              (eq before (mf-state-args inner))
                              (mf-state-args inner))
                     (mf-no-progress)))))))
          (:select
           (destructuring-bind (params colon clauses default) (rest node)
             (let* ((selector (if params (mf-param (first params) state) (mf-pop state)))
                    (chosen (cond (colon (if selector 1 0))
                                  ((not (integerp selector))
                                   (mf-runtime-fail "the argument of ~~[ is not an integer: ~S"
                                                    selector))
                                  ((< -1 selector (length clauses)) selector)
                                  (t default))))
               (when (and chosen (eq (mf-run (nth chosen clauses) stream state) :exit))
                 (return :exit)))))
          (:case
           (destructuring-bind (colon at body) (rest node)
             (let* ((exit nil)
                    (text (with-output-to-string (inner)
                            (setf exit (mf-run body inner state)))))
               (write-string (funcall (mf-case-converter colon at) text) stream)
               (when exit (return :exit)))))))))

(defun mf-list-argument (value)
  (if (listp value)
      value
      (mf-runtime-fail "the argument of ~~{ is not a list: ~S" value)))

(defun mini-format-interpret (control args)
  "Format ARGS by CONTROL and return the string. The control string is parsed on every call,
which is what FORMAT does with a string that is not a constant. Surplus arguments are ignored."
  (let ((tree (mf-parse control)))
    (with-output-to-string (stream)
      (mf-run tree stream (make-mf-state args)))))

(defmacro mf-pop-form (args)
  "In generated code: the next argument, taken from the variable ARGS."
  `(if ,args (pop ,args) (mf-no-more-arguments)))

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun mf-param-form (parameter args)
    (if (eq parameter :arg) `(mf-pop-form ,args) parameter))

  (defun mf-node-forms (nodes stream args exit)
    "Forms that do what MF-RUN does for NODES. The variables STREAM and ARGS are symbols; EXIT
names the block that a ~^ leaves."
    (loop for node in nodes
          collect
          (if (stringp node)
              `(write-string ,node ,stream)
              (ecase (first node)
                (:simple
                 (destructuring-bind (char params colon at) (rest node)
                   (ecase char
                     ((#\A #\S)
                      ;; the parameter is taken before the datum, as in the interpreter
                      (let ((mincol (gensym "MINCOL")))
                        `(let ((,mincol ,(mf-param-form (first params) args)))
                           (,(if (char= char #\A) 'mf-emit-a 'mf-emit-s)
                            ,stream (mf-pop-form ,args) ,mincol ,at))))
                     (#\D (let ((mincol (gensym "MINCOL")) (pad (gensym "PAD")))
                            `(let* ((,mincol ,(mf-param-form (first params) args))
                                    (,pad ,(mf-param-form (second params) args)))
                               (mf-emit-d ,stream (mf-pop-form ,args) ,mincol ,pad ,colon ,at))))
                     (#\% `(mf-emit-newlines ,stream ,(mf-param-form (first params) args)))
                     (#\& `(mf-emit-fresh-lines ,stream ,(mf-param-form (first params) args)))
                     (#\~ `(mf-emit-tildes ,stream ,(mf-param-form (first params) args)))
                     (#\^ `(when (null ,args) (return-from ,exit :exit))))))
                (:iterate
                 (destructuring-bind (params at body) (rest node)
                   (let ((loop-exit (gensym "ITERATION")) (limit (gensym "LIMIT"))
                         (count (gensym "COUNT")) (before (gensym "BEFORE")))
                     `(let ((,limit ,(mf-param-form (first params) args))
                            (,count 0)
                            ,@(unless at `((,args (mf-list-argument (mf-pop-form ,args))))))
                        (declare (ignorable ,limit))
                        (block ,loop-exit
                          (loop
                            (when (or (null ,args) (and ,limit (>= ,count ,limit)))
                              (return-from ,loop-exit nil))
                            (let ((,before ,args))
                              ,@(mf-node-forms body stream args loop-exit)
                              (incf ,count)
                              (when (and (null ,limit) (eq ,before ,args) ,args)
                                (mf-no-progress)))))))))
                (:select
                 (destructuring-bind (params colon clauses default) (rest node)
                   (let ((selector (gensym "SELECTOR")))
                     `(let ((,selector ,(if params
                                            (mf-param-form (first params) args)
                                            `(mf-pop-form ,args))))
                        (declare (ignorable ,selector))
                        ,(if colon
                             `(if ,selector
                                  (progn ,@(mf-node-forms (second clauses) stream args exit))
                                  (progn ,@(mf-node-forms (first clauses) stream args exit)))
                             `(progn
                                (unless (integerp ,selector)
                                  (mf-runtime-fail "the argument of ~~[ is not an integer: ~S"
                                                   ,selector))
                                (case ,selector
                                  ,@(loop for clause in clauses
                                          for index from 0
                                          unless (eql index default)
                                            collect `(,index ,@(mf-node-forms clause stream args exit)))
                                  (t ,@(when default
                                         (mf-node-forms (nth default clauses) stream args exit))))))))))
                (:case
                 (destructuring-bind (colon at body) (rest node)
                   (let ((inner (gensym "INNER")))
                     `(write-string
                       (funcall (mf-case-converter ,colon ,at)
                                (with-output-to-string (,inner)
                                  ,@(mf-node-forms body inner args exit)))
                       ,stream))))))))

  (defun mf-compile (control)
    "The lambda form for CONTROL: a function of a stream and the arguments that writes the text
and returns the arguments left over, as the function made by FORMATTER does."
    (let ((stream (gensym "STREAM")) (args (gensym "ARGS")) (exit (gensym "EXIT")))
      `(lambda (,stream &rest ,args)
         (block ,exit
           ,@(mf-node-forms (mf-parse control) stream args exit))
         ,args))))

(defmacro mini-formatter (control)
  "Like FORMATTER: CONTROL must be a string constant. It is parsed when the macro expands, so
a malformed control string is a compile-time error."
  (unless (stringp control)
    (error "MINI-FORMATTER needs a literal string, not ~S" control))
  `(function ,(mf-compile control)))

(defun mini-format (destination control &rest args)
  "A subset of FORMAT. DESTINATION is NIL (return a string), T or a stream."
  (cond ((null destination) (mini-format-interpret control args))
        (t (write-string (mini-format-interpret control args)
                         (if (eq destination t) *standard-output* destination))
           nil)))

(define-compiler-macro mini-format (&whole form destination control &rest args)
  "When CONTROL is a string constant and DESTINATION is NIL or T, compile the control string now
instead of interpreting it at every call. Any other call is left alone."
  (if (and (stringp control) (member destination '(nil t)))
      (let ((stream (gensym "STREAM")))
        (if (null destination)
            `(with-output-to-string (,stream)
               (funcall (mini-formatter ,control) ,stream ,@args))
            `(let ((,stream *standard-output*))
               (funcall (mini-formatter ,control) ,stream ,@args)
               nil)))
      form))
(defparameter *format-examples*
  '(("~A and ~S" ("x" "x") "x and \"x\"")
    ("~5D|~5@D|~:D|~@:D|~D" (42 42 1234567 1234567 -3) "   42|  +42|1,234,567|+1,234,567|-3")
    ("~10,'0D" (42) "0000000042")
    ("~v,'*D" (6 42) "****42")
    ("~5A|~5@A|~S" ("ab" "ab" |Mixed Case|) "ab   |   ab||Mixed Case|")
    ("~{~A~^, ~}" ((1 2 3)) "1, 2, 3")
    ("~{~A~^, ~}" (()) "")
    ("~2{~A~}" ((1 2 3 4)) "12")
    ("~@{~A~^-~}" (1 2 3) "1-2-3")
    ("~{~A=~A~^ ~}" ((a 1 b 2)) "A=1 B=2")
    ("~[zero~;one~;two~]" (1) "one")
    ("~[zero~;one~:;many~]" (5) "many")
    ("~[zero~;one~]" (-1) "")
    ("~:[no~;yes~]" (nil) "no")
    ("~:[no~;yes~]" (0) "yes")
    ("~(~A~)" ("HeLLo") "hello")
    ("~:(~A~)" ("heLLo wORLD") "Hello World")
    ("~@(~A~)" ("heLLo wORLD") "Hello world")
    ("~:@(~A~)" ("heLLo wORLD") "HELLO WORLD")
    ("~2%x~~" () "

x~")
    ("a~^b" () "a")
    ("~D items" (1) "1 items")))

(defun format-by-all-three (control args)
  "The string that FORMAT, the interpreter and the compiled formatter give, as a list."
  (list (apply #'format nil control args)
        (mini-format-interpret control args)
        (with-output-to-string (stream)
          (apply (compile-quietly-for-test (mf-compile control)) stream args))))

(defparameter *needs-one-argument* "~A" "A control string, in a variable so that the compiler cannot warn.")

(deftest test-mini-format-examples
  ;; the expected strings are written by hand, and FORMAT is held to them too
  (dolist (example *format-examples*)
    (destructuring-bind (control args expected) example
      (let ((results (format-by-all-three control args)))
        (check (every (lambda (result) (string= result expected)) results)))))
  ;; surplus arguments are ignored, as in FORMAT; a missing one is an error
  (check (string= (mini-format nil "~A" 1 2) "1"))
  (check (string= (format nil "~A" 1 2) "1"))
  (check (eq (handler-case (mini-format nil "~A") (mini-format-runtime-error () :error)) :error))
  (check (eq (handler-case (apply #'format nil *needs-one-argument* nil) (error () :error)) :error))
  ;; ~D of a non-integer prints like ~A, in SBCL and in the subset
  (check (string= (format nil "~D" "x") "x"))
  (check (string= (mini-format nil "~D" "x") "x"))
  ;; mini-format writes to NIL (a string), T (standard output) or a stream
  (check (string= (with-output-to-string (stream) (mini-format stream "~A" 7)) "7"))
  (check (string= (with-output-to-string (*standard-output*) (mini-format t "~A" 8)) "8")))

(deftest test-mini-format-parse-trees
  (check (equal (mf-parse "a~A")
                '("a" (:simple #\A nil nil nil))))
  (check (equal (mf-parse "~5,'0@D")
                '((:simple #\D (5 #\0) nil t))))
  (check (equal (mf-parse "~,3D")
                '((:simple #\D (nil 3) nil nil))))
  (check (equal (mf-parse "~VA")
                '((:simple #\A (:arg) nil nil))))
  (check (equal (mf-parse "~{~D~^,~}")
                '((:iterate nil nil ((:simple #\D nil nil nil) (:simple #\^ nil nil nil) ",")))))
  (check (equal (mf-parse "~[a~;b~:;c~]")
                '((:select nil nil (("a") ("b") ("c")) 2))))
  (check (equal (mf-parse "~:[no~;yes~]")
                '((:select nil t (("no") ("yes")) nil))))
  (check (equal (mf-parse "~:@(x~)")
                '((:case t t ("x")))))
  (check (equal (mf-parse "") '())))

(defparameter *invalid-controls*
  '("~Q" "ab~" "~{~A" "~}" "~;" "~)" "~(~A" "~[a~;b" "~:;" "~5" "~:[a~;b~;c~]"))

(defparameter *valid-in-format-not-in-subset*
  '(("~R" 5) ("~:A" nil) ("~*~A" 1 2) ("~@[x=~A~]" 5) ("~:{~A~}" ((1) (2))) ("~#D" 1 2)
    ("~P" 2) ("~F" 1.5) ("~<~A~>" 1) ("~?" "~A" (1)) ("~(~^~)" 1)))

(deftest test-mini-format-syntax-errors
  (dolist (control *invalid-controls*)
    (check (eq (handler-case (apply #'format nil control nil) (error () :error)) :error))
    (check (handler-case (progn (mf-parse control) nil) (mini-format-syntax-error () t))))
  ;; the position of the error is in the condition
  (let ((condition (handler-case (mf-parse "ab~Q") (mini-format-syntax-error (c) c))))
    (check (= (mini-format-error-position condition) 2))
    (check (string= (mini-format-error-control condition) "ab~Q"))
    (check (search "unknown directive ~Q" (mini-format-error-message condition))))
  (check (= (mini-format-error-position (handler-case (mf-parse "x~}") (mini-format-syntax-error (c) c)))
            1))
  ;; what the subset does not do is rejected, not guessed at, though FORMAT accepts it
  (dolist (entry *valid-in-format-not-in-subset*)
    (destructuring-bind (control &rest args) entry
      (check (stringp (apply #'format nil control args)))
      (check (handler-case (progn (mf-parse control) nil) (mini-format-syntax-error () t)))))
  ;; the clause after ~:; must be the last one
  (check (handler-case (progn (mf-parse "~[a~:;b~;c~]") nil) (mini-format-syntax-error () t))))

(deftest test-mini-format-runtime-errors
  (check (eq (handler-case (mini-format nil "~[a~;b~]" 'x) (mini-format-runtime-error () :error)) :error))
  (check (eq (handler-case (mini-format nil "~{~A~}" 5) (mini-format-runtime-error () :error)) :error))
  ;; ~{~^a~} takes no argument per pass: FORMAT in SBCL never returns (not tested, of course), the
  ;; subset detects it. With a count limit FORMAT ends, and so does the subset.
  (check (eq (handler-case (mini-format nil "~{x~}" '(1)) (mini-format-runtime-error () :loops)) :loops))
  (check (eq (handler-case (funcall (mini-formatter "~{x~}") (make-broadcast-stream) '(1))
               (mini-format-runtime-error () :loops))
             :loops))
  ;; the same through the interpreter itself: MINI-FORMAT with a constant string is compiled
  (check (eq (handler-case (mini-format-interpret "~{x~}" '((1))) (mini-format-runtime-error () :loops))
             :loops))
  (check (string= (mini-format-interpret "~3{~^a~}" '((1 2 3 4))) "aaa"))
  (check (string= (format nil "~1{~^a~}" '(1)) "a"))
  (check (string= (mini-format nil "~1{~^a~}" '(1)) "a"))
  ;; ~^ outside any iteration ends the whole control string
  (check (string= (format nil "a~^b") "a"))
  (check (string= (mini-format nil "a~^b") "a"))
  (check (string= (mini-format nil "a~^b" 1) "ab")))

(deftest test-mini-formatter-and-its-compiler-macro
  ;; like FORMATTER, the formatter function returns the arguments it did not use
  (check (equal (multiple-value-list (funcall (mini-formatter "~A") (make-broadcast-stream) 1 2 3))
                '((2 3))))
  (check (equal (multiple-value-list (funcall (formatter "~A") (make-broadcast-stream) 1 2 3))
                '((2 3))))
  (check (string= (with-output-to-string (stream) (funcall (mini-formatter "~A-~A") stream 1 2))
                  "1-2"))
  ;; a bad control string is a compile-time error: it happens when the macro expands, in both
  (check (handler-case (progn (macroexpand-1 '(mini-formatter "~Q")) nil)
           (mini-format-syntax-error () t)))
  (check (handler-case (progn (macroexpand-1 '(formatter "~Q")) nil) (error () t)))
  (check (handler-case (progn (macroexpand-1 '(mini-formatter (concatenate 'string "~" "A"))) nil)
           (error () t)))
  ;; the compiler macro: constant control string and destination NIL or T
  (let* ((cm (compiler-macro-function 'mini-format))
         (expansion (funcall cm '(mini-format nil "~A-~A" a b) nil)))
    (check (functionp cm))
    (check (not (ml-tree-contains 'mini-format-interpret expansion)))
    (check (ml-tree-contains 'mini-formatter expansion))
    (check (not (ml-tree-contains 'mf-parse expansion)))
    (check (eq (first expansion) 'with-output-to-string))
    ;; everything else is left alone: the call is returned unchanged (EQ)
    (let ((form '(mini-format nil control-variable a)))
      (check (eq (funcall cm form nil) form)))
    (let ((form '(mini-format stream "~A" a)))
      (check (eq (funcall cm form nil) form)))
    (let ((form '(mini-format destination-variable "~A" a)))
      (check (eq (funcall cm form nil) form))))
  ;; either way, the result is the same
  (let ((a 1) (b 2) (control "~A-~A"))
    (check (string= (mini-format nil "~A-~A" a b) "1-2"))          ; may be compiled
    (check (string= (mini-format nil control a b) "1-2"))          ; always interpreted
    (check (string= (eval (funcall (compiler-macro-function 'mini-format)
                                   '(mini-format nil "~A-~A" 1 2) nil))
                    "1-2"))))

(deftest test-pretty-printing-and-case-conversion
  ;; a pretty-printed list is broken into lines according to the column it starts at. FORMAT knows
  ;; the column; so does the subset, except inside ~( ~), where its body is written to a fresh
  ;; string that starts at column 0. A documented difference, found by the random comparison.
  (let ((*print-pretty* t)
        (prefix (make-string 70 :initial-element #\x))
        (items (list 1000 1001 1002 1003 1004)))
    (check (string= (format nil "~A~A" prefix items) (mini-format nil "~A~A" prefix items)))
    (check (find #\Newline (format nil "~A~A" prefix items)))
    (check (not (string= (format nil "~A~(~A~)" prefix items)
                         (mini-format nil "~A~(~A~)" prefix items))))))
(defun gen-format-case (rng)
  "Returns (values control-string argument-list), generated together so that every argument
the control string consumes is present with a suitable type. An *item* is a pair
(control . argument-function): the function returns a fresh list of the arguments the item
consumes, so that an iteration can supply as many passes as it likes."
  (labels ((pick (items) (nth (random-below rng (length items)) items))
           (chance (n) (zerop (random-below rng n)))
           (word ()
             (pick '("" "a" "xy" "Hello World" "mIxEd cAsE" "two  spaces" "it's" "3 items")))
           (datum (depth)
             (ecase (random-below rng (if (plusp depth) 6 4))
               (0 (- (random-below rng 200) 100))
               (1 (word))
               (2 (pick '(foo bar |Mixed Case| nil t :key)))
               (3 (random-below rng 100000000))
               ((4 5) (loop repeat (random-below rng 4) collect (datum 0)))))
           (text-item () (cons (word) (constantly '())))
           (a-item ()
             (let ((directive (pick '("A" "S"))) (at (if (chance 3) "@" "")))
               (case (random-below rng 3)
                 (0 (cons (format nil "~~~A~A" at directive) (lambda () (list (datum 1)))))
                 (1 (cons (format nil "~~~D~A~A" (random-below rng 8) at directive)
                          (lambda () (list (datum 1)))))
                 (2 (cons (format nil "~~V~A~A" at directive)
                          (lambda () (list (random-below rng 8) (datum 1))))))))
           (d-item ()
             (let ((colon (if (chance 3) ":" "")) (at (if (chance 3) "@" ""))
                   (pad (pick '("" "" ",'0" ",'*"))))
               (cons (format nil "~~~D~A~A~AD" (random-below rng 9) pad colon at)
                     (lambda () (list (if (chance 4)
                                          (- (random-below rng 4000000) 2000000)
                                          (- (random-below rng 300) 100)))))))
           (simple-item (in-case)
             (cons (pick (if in-case '("~%" "~~" "~2%" "~3~") '("~%" "~&" "~~" "~2%" "~3~" "~0&" "~2&")))
                   (constantly '())))
           (leaf (in-case)
             (ecase (random-below rng 4)
               (0 (text-item)) (1 (a-item)) (2 (d-item)) (3 (simple-item in-case))))
           (item (depth in-iteration)
             (if (or (zerop depth) (chance 2))
                 (leaf nil)
                 (ecase (random-below rng 4)
                   (0 (let ((body (body 0 nil t)))
                        (cons (format nil "~~~A(~A~~)" (pick '("" ":" "@" ":@")) (car body))
                              (cdr body))))
                   (1 (let* ((inner (body (1- depth) t nil))
                             (limit (when (chance 3) (1+ (random-below rng 3)))))
                        (cons (format nil "~~~@[~D~]{~A~~}" limit (car inner))
                              (lambda ()
                                (list (loop repeat (random-below rng 4)
                                            append (funcall (cdr inner))))))))
                   (2 (let* ((count (+ 2 (random-below rng 3)))
                             (bodies (loop repeat count
                                           collect (body (1- depth) in-iteration nil)))
                             ;; the default clause follows ~:; and must be the last clause
                             (default (when (chance 3) (1- count))))
                        (cons (with-output-to-string (out)
                                (write-string "~[" out)
                                (loop for b in bodies
                                      for index from 0
                                      do (when (plusp index)
                                           (write-string (if (eql index default) "~:;" "~;") out))
                                         (write-string (car b) out))
                                (write-string "~]" out))
                              (lambda ()
                                (let* ((selector (- (random-below rng (+ count 3)) 1))
                                       (chosen (if (< -1 selector count) selector default)))
                                  (cons selector
                                        (when chosen
                                          (funcall (cdr (nth chosen bodies))))))))))
                   (3 (let ((no (body (1- depth) in-iteration nil))
                            (yes (body (1- depth) in-iteration nil)))
                        (cons (format nil "~~:[~A~~;~A~~]" (car no) (car yes))
                              (lambda ()
                                (if (chance 2)
                                    (cons nil (funcall (cdr no)))
                                    (cons (pick '(t 1 "x" foo)) (funcall (cdr yes)))))))))))
           (body (depth in-iteration in-case)
             ;; a few items; an iteration body always consumes an argument, and may contain ~^
             (let ((items (loop repeat (1+ (random-below rng 3))
                                collect (if in-case (leaf t) (item depth in-iteration)))))
               (when in-iteration
                 (setf items (append items (list (a-item))))
                 (when (chance 2)
                   (setf items (let ((position (random-below rng (1+ (length items)))))
                                 (append (subseq items 0 position)
                                         (list (cons "~^" (constantly '())))
                                         (subseq items position))))))
               (cons (apply #'concatenate 'string (mapcar #'car items))
                     (lambda () (loop for it in items append (funcall (cdr it))))))))
    (let* ((top (body 2 nil nil))
           (args (funcall (cdr top))))
      (values (car top) (if (chance 4) (append args (list :surplus)) args)))))

(defun format-outcome (function)
  "The string FUNCTION returns, or :ERROR."
  (handler-case (funcall function)
    (error () :error)))

(defun format-case-features (control)
  "The features of CONTROL's parse tree, as a list of keywords, each at most once."
  (let ((features '()))
    (labels ((note (feature) (pushnew feature features))
             (walk (nodes depth)
               (when (>= depth 2) (note :nested))
               (dolist (node nodes)
                 (unless (stringp node)
                   (ecase (first node)
                     (:simple
                      (destructuring-bind (char params colon at) (rest node)
                        (note (intern (format nil "DIRECTIVE-~A" char) :keyword))
                        (when (member :arg params) (note :v-parameter))
                        (when (and (eql char #\D) colon) (note :d-colon))
                        (when (and (eql char #\D) at) (note :d-at))
                        (when (and (eql char #\D) (second params)) (note :d-padchar))
                        (when (and (member char '(#\A #\S)) at) (note :as-at))))
                     (:iterate (note :iterate)
                      (when (first (second node)) (note :iterate-limit))
                      (walk (fourth node) (1+ depth)))
                     (:select (note (if (third node) :select-boolean :select-number))
                      (when (fifth node) (note :select-default))
                      (dolist (clause (fourth node)) (walk clause (1+ depth))))
                     (:case (note :case) (note (if (and (second node) (third node)) :case-upper
                                                  (if (second node) :case-title
                                                      (if (third node) :case-first :case-lower))))
                      (walk (fourth node) (1+ depth))))))))
      (walk (mf-parse control) 0))
    features))

(deftest test-mini-format-against-format-on-random-controls
  ;; FORMAT, the interpreter and the compiled formatter must give the same string. Pretty
  ;; printing is off: see test-pretty-printing-and-case-conversion. FORMAT must accept every
  ;; generated case, or the comparison would test nothing.
  (let ((*property-trials* 400) (*print-pretty* nil))
    (check (for-all ((pair (lambda (rng) (multiple-value-list (gen-format-case rng)))))
             (destructuring-bind (control args) pair
               (let ((real (apply #'format nil control args)))
                 (and (string= real (mini-format-interpret control args))
                      (string= real
                               (with-output-to-string (stream)
                                 (apply (compile-quietly-for-test (mf-compile control))
                                        stream args))))))))))

(deftest test-format-generator-coverage
  ;; MEASURED on 500 cases (seed 2024): each feature below occurs in at least 5% of them.
  (let ((rng (make-rng 2024)) (n 500) (counts (make-hash-table)) (surplus 0))
    (dotimes (i n)
      (multiple-value-bind (control args) (gen-format-case rng)
        (dolist (feature (format-case-features control)) (incf (gethash feature counts 0)))
        (when (member :surplus args) (incf surplus))))
    (dolist (feature '(:directive-a :directive-s :directive-d :directive-% :directive-& :directive-~
                       :directive-^ :v-parameter :d-colon :d-at :d-padchar :as-at
                       :iterate :iterate-limit :select-number :select-boolean :select-default
                       :case :case-upper :case-title :case-first :case-lower :nested))
      (check (>= (gethash feature counts 0) 25)))
    (check (>= surplus 25))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun feature-true-p (expression features)
    "Is the feature expression EXPRESSION true when *FEATURES* is FEATURES? A symbol is true if it is
  in FEATURES; (:AND ...), (:OR ...) and (:NOT x) combine. The reader reads feature expressions in
  the KEYWORD package, so the operators are keywords. Anything else is an error."
    (cond ((symbolp expression) (and (member expression features) t))
          ((and (consp expression) (listp (cdr expression)))
           (case (first expression)
             (:and (every (lambda (sub) (feature-true-p sub features)) (rest expression)))
             (:or (some (lambda (sub) (feature-true-p sub features)) (rest expression)))
             (:not (unless (= (length expression) 2)
                     (error "(NOT ...) takes exactly one feature expression: ~S" expression))
              (not (feature-true-p (second expression) features)))
             (t (error "unknown feature operator ~S" (first expression)))))
          (t (error "malformed feature expression ~S" expression)))))

(defun read-conditional (stream sub-char argument)
  "The reader function for #+ and #-. Read the feature expression, then either read the next
object and return it, or read it with *READ-SUPPRESS* true (which interns nothing and ignores
unknown packages) and return NO values, so the reader carries on as if it was never there."
  (declare (ignore argument))
  (let* ((expression (let ((*package* (find-package :keyword)))
                       (read stream t nil t)))
         (wanted (char= sub-char #\+)))
    (if (eq wanted (feature-true-p expression *features*))
        (read stream t nil t)
        (progn (let ((*read-suppress* t)) (read stream t nil t))
               (values)))))

(defun make-conditional-readtable ()
  "A copy of the standard readtable whose #+ and #- are READ-CONDITIONAL."
  (let ((readtable (copy-readtable nil)))
    (set-dispatch-macro-character #\# #\+ #'read-conditional readtable)
    (set-dispatch-macro-character #\# #\- #'read-conditional readtable)
    readtable))

(defun read-text (text &key (readtable *readtable*) (features *features*))
  "Read one object from TEXT, in package CS, under READTABLE and FEATURES. Returns the object,
or (:error condition-type) if the reader signals an error."
  (handler-case (let ((*readtable* readtable) (*features* features) (*package* (find-package :cs)))
                  (read-from-string text))
    (error (condition) (list :error (type-of condition)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun keywordize (tree)
    "TREE with every symbol replaced by the keyword of the same name."
    (cond ((null tree) nil)
          ((symbolp tree) (intern (symbol-name tree) :keyword))
          ((consp tree) (cons (keywordize (car tree)) (keywordize (cdr tree))))
          (t tree))))

(defmacro feature-case (&body clauses)
  "Select a clause when the macro EXPANDS: each clause is (FEATURE-EXPRESSION FORM...), with T as
the catch-all. Unlike #+, every clause is READ, so each must be readable on every implementation."
  (loop for (expression . forms) in clauses
        when (or (eq expression t) (feature-true-p (keywordize expression) *features*))
          return `(progn ,@forms)))
(defun feature-outcome (text features)
  "What the standard reader and our conditional reader make of TEXT; used in pairs."
  (list (prin1-to-string (read-text text :features features))
        (prin1-to-string (read-text text :readtable (make-conditional-readtable)
                                         :features features))))

(deftest test-feature-expressions
  (let ((features '(:alpha :beta)))
    (check (feature-true-p :alpha features))
    (check (not (feature-true-p :gamma features)))
    (check (feature-true-p '(:and :alpha :beta) features))
    (check (not (feature-true-p '(:and :alpha :gamma) features)))
    (check (feature-true-p '(:or :gamma :beta) features))
    (check (feature-true-p '(:not :gamma) features))
    (check (feature-true-p '(:and) features))             ; the empty AND is true
    (check (not (feature-true-p '(:or) features))))       ; the empty OR is false
  ;; malformed expressions are errors, in SBCL's reader as in ours
  (dolist (text '("(a #+(:not) b c)" "(a #+(frobnicate :x) b c)" "(a #+(:and . :x) b c)"))
    (let ((standard (read-text text)))
      (check (and (consp standard) (eq (first standard) :error)))
      (check (and (consp (read-text text :readtable (make-conditional-readtable)))
                  (eq (first (read-text text :readtable (make-conditional-readtable))) :error)))))
  ;; the feature is read in the KEYWORD package: a symbol from another package is not a feature
  (check (equal (read-text "(a #+cl-user::sbcl b c)") '(a c)))
  (check (equal (read-text "(a #+sbcl b c)") '(a b c)))
  (check (equal (read-text "(a #-sbcl b c)") '(a c)))
  (check (equal (read-text "(a #+sbcl b c)" :features '()) '(a c)))
  ;; and the same through OUR #+ and #-, which must read the feature in the KEYWORD package
  (let ((ours (make-conditional-readtable)))
    (check (equal (read-text "(a #+sbcl b c)" :readtable ours) '(a b c)))
    (check (equal (read-text "(a #-sbcl b c)" :readtable ours) '(a c)))
    (check (equal (read-text "(a #+cl-user::sbcl b c)" :readtable ours) '(a c)))))

(deftest test-conditional-reader-agrees-with-the-standard-reader
  (let ((rng (make-rng 5)) (names '(:f1 :f2 :f3 :f4 :sbcl :none))
        (skipped '("b" "(b c)" "nopackage:sym" "#.(error \"boom\")" "#(1 2)" "\"str\""
                   "#\\Nonexistentchar" "(unbalanced" "#<bad>" "1/0")))
    (labels ((pick (items) (nth (random-below rng (length items)) items))
             (expression (depth)
               (if (or (zerop depth) (zerop (random-below rng 3)))
                   (pick names)
                   (ecase (random-below rng 4)
                     (0 `(:and ,@(loop repeat (random-below rng 4) collect (expression (1- depth)))))
                     (1 `(:or ,@(loop repeat (random-below rng 4) collect (expression (1- depth)))))
                     ((2 3) `(:not ,(expression (1- depth))))))))
      (let ((disagreements 0) (errors 0) (kept 0))
        (dotimes (i 600)
          (let* ((features (remove-if (lambda (x) (declare (ignore x)) (zerop (random-below rng 2)))
                                      '(:f1 :f2 :f3 :f4)))
                 (text (format nil "(a #~A~S ~A c)" (pick '("+" "-")) (expression 3) (pick skipped)))
                 (outcome (feature-outcome text features)))
            (unless (string= (first outcome) (second outcome)) (incf disagreements))
            (when (search "ERROR" (first outcome)) (incf errors))
            (when (search "(A B" (first outcome)) (incf kept))))
        (check (= disagreements 0))
        ;; the cases are not all trivial: some keep the form, some skip it, some are errors
        (check (> errors 30))
        (check (> kept 30))
        (check (< (+ errors kept) 570))))))

(defvar *rc-side-effects* 0)

(deftest test-skipped-forms-are-read-but-not-interpreted
  ;; SBCL reads a skipped form with *READ-SUPPRESS* true: no symbols are interned, a package that
  ;; does not exist is not an error, #. is not evaluated... but the form must still be BALANCED.
  (check (equal (read-text "(a #+nonexistent-feature nopackage:sym c)") '(a c)))
  (check (equal (read-text "(a #+nonexistent-feature #.(incf cs::*rc-side-effects*) c)") '(a c)))
  (check (= *rc-side-effects* 0))
  (check (equal (read-text "(a #-nonexistent-feature #.(incf cs::*rc-side-effects*) c)")
                '(a 1 c)))
  (check (= *rc-side-effects* 1))
  (check (eq (first (read-text "(a #+nonexistent-feature (unbalanced c)")) :error))
  (check (eq (first (read-text "(a #+nonexistent-feature #<bad> c)")) :error))
  (check (eq (first (read-text "(a #+nonexistent-feature)")) :error))
  (setf *rc-side-effects* 0))

(deftest test-feature-case-and-reader-conditionals-differ
  ;; the macro chooses when it EXPANDS, from *FEATURES* at that moment
  (check (equal (macroexpand-1 '(feature-case (:no-such-feature 1) (t 2))) '(progn 2)))
  (check (equal (let ((*features* (cons :a-new-feature *features*)))
                  (macroexpand-1 '(feature-case (:a-new-feature 1) (t 2))))
                '(progn 1)))
  (check (eq (feature-case ((and :sbcl (not :no-such-feature)) :found) (t :other)) :found))
  ;; but every clause has to be READ first, which #+ avoids: an unknown package in the branch
  ;; that is not chosen is a read error for the macro and nothing for #+
  (check (eq (first (read-text "(feature-case (:no-such-feature (nopackage:sym)) (t 1))")) :error))
  (check (equal (read-text "(progn #+no-such-feature (nopackage:sym) 1)") '(progn 1))))
