(in-package :cs)
;; 18.1
(deftest test-solution-18-1
  ;; (a) nothing handles it
  (check (null (signal 'progress-notice :percent 0)))
  (let ((out (make-string-output-stream)))
    (check (null (let ((*error-output* out)) (warn "w"))))                ; prints, returns NIL
    (check (search "w" (get-output-stream-string out))))
  ;; ERROR and CERROR would invoke the debugger, so each is shown leaving through a handler
  ;; (b) a handler that merely returns declines: SIGNAL and WARN go on and return NIL...
  (check (null (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) nil)))
                 (signal 'progress-notice :percent 0))))
  (let ((out (make-string-output-stream)))
    (check (null (let ((*error-output* out))
                   (handler-bind ((warning (lambda (c) (declare (ignore c)) nil))) (warn "w"))))))
  ;; ...but a declined ERROR goes outward to the next handler
  (check (eq (handler-case (handler-bind ((error (lambda (c) (declare (ignore c)) nil)))
                             (error "x"))
               (error () :outer-handler-got-it))
             :outer-handler-got-it))
  ;; CERROR returns NIL once its CONTINUE restart is used
  (check (null (handler-bind ((error (lambda (c) (declare (ignore c)) (continue)))) (cerror "go on" "x")))))
;; 18.2
(define-condition bad-quantity (error)
  ((text :initarg :text :reader bad-quantity-text)
   (reason :initarg :reason :reader bad-quantity-reason))
  (:report (lambda (condition stream)
             (format stream "Bad quantity ~S: ~A"
                     (bad-quantity-text condition) (bad-quantity-reason condition)))))

(defun parse-quantity (text)
  "A positive integer from TEXT. Signals BAD-QUANTITY otherwise, with the reason as data."
  (let ((n (handler-case (parse-integer text) (parse-error () nil))))
    (cond ((null n) (error 'bad-quantity :text text :reason "not a number"))
          ((<= n 0) (error 'bad-quantity :text text :reason "not positive"))
          (t n))))

(deftest test-solution-18-2
  (check (= (parse-quantity "12") 12))
  (check (equal (handler-case (parse-quantity "x")
                  (bad-quantity (c) (list (bad-quantity-text c) (bad-quantity-reason c))))
                '("x" "not a number")))
  (check (equal (handler-case (parse-quantity "0") (bad-quantity (c) (bad-quantity-reason c)))
                "not positive"))
  (check (equal (handler-case (parse-quantity "-4") (bad-quantity (c) (princ-to-string c)))
                "Bad quantity \"-4\": not positive"))
  (check (typep (handler-case (parse-quantity "1.5") (error (c) c)) 'bad-quantity)))
;; 18.3
(defun parse-rows-collecting (lines)
  "POLICY: skip bad rows. Returns the parsed rows and the numbers of the rows left out."
  (let ((bad '()))
    (let ((rows (handler-bind ((malformed-row (lambda (condition)
                                                (push (malformed-row-number condition) bad)
                                                (invoke-restart 'skip-row))))
                  (parse-rows lines))))
      (values rows (nreverse bad)))))

(deftest test-solution-18-3
  (check (equal (multiple-value-list (parse-rows-collecting '("a,b" "oops" "c,d" "x,y,z")))
                '((("a" "b") ("c" "d")) (2 4))))
  (check (equal (multiple-value-list (parse-rows-collecting '())) '(nil nil)))
  (check (equal (multiple-value-list (parse-rows-collecting '("p" "q"))) '(nil (1 2)))))
;; 18.4
(define-condition all-failed (error)
  ((conditions :initarg :conditions :reader all-failed-conditions))
  (:report (lambda (condition stream)
             (format stream "All ~D alternatives failed" (length (all-failed-conditions condition))))))

(defun first-successful (functions)
  "The value of the first of FUNCTIONS that does not signal an ERROR; ALL-FAILED if none."
  (let ((failures '()))
    (dolist (function functions (error 'all-failed :conditions (nreverse failures)))
      (handler-case (return (funcall function))
        (error (condition) (push condition failures))))))

(deftest test-solution-18-4
  (check (eql (first-successful (list (lambda () 1) (lambda () (error "no")))) 1))
  (check (eq (first-successful (list (lambda () (error "no")) (lambda () :second))) :second))
  (check (equal (multiple-value-list (first-successful (list (lambda () (values 1 2))))) '(1 2)))
  (let ((failure (handler-case (first-successful (list (lambda () (error "a"))
                                                       (lambda () (error 'malformed-row :row-number 1 :text ""))))
                   (all-failed (c) c))))
    (check (typep failure 'all-failed))
    (check (equal (mapcar #'type-of (all-failed-conditions failure)) '(simple-error malformed-row))))
  (check (null (all-failed-conditions (handler-case (first-successful '()) (all-failed (c) c))))))
;; 18.5
(defun call-with-notified-retries (function &key (attempts 3) (on 'error) (on-retry #'list))
  "Like CALL-WITH-RETRIES, and ON-RETRY is called with the attempt number and the condition
before each retry."
  (let ((attempt 1))
    (loop
      (restart-case
          (return
            (handler-bind ((condition (lambda (condition)
                                        (when (and (typep condition on) (< attempt attempts))
                                          (funcall on-retry attempt condition)
                                          (incf attempt)
                                          (invoke-restart 'retry)))))
              (funcall function)))
        (retry () nil)))))

(deftest test-solution-18-5
  (let ((log '()) (calls 0))
    (check (eq (call-with-notified-retries
                (lambda ()
                  (push :call log)
                  (when (< (incf calls) 3) (error "again"))
                  :ok)
                :attempts 3
                :on-retry (lambda (attempt condition)
                            (push (list :retry attempt (type-of condition)) log)))
               :ok))
    (check (equal (reverse log)
                  '(:call (:retry 1 simple-error) :call (:retry 2 simple-error) :call))))
  ;; no notification after the last attempt: the condition reaches the caller
  (let ((notified 0))
    (check (eq (handler-case (call-with-notified-retries (lambda () (error "always"))
                                                         :attempts 2
                                                         :on-retry (lambda (a c) (declare (ignore a c)) (incf notified)))
                 (error () :gave-up))
               :gave-up))
    (check (= notified 1))))
;; 18.6
(defmacro my-handler-case (form &rest clauses)
  "HANDLER-CASE without :NO-ERROR, from BLOCK, RETURN-FROM and HANDLER-BIND. Each clause is
(TYPE (VARIABLE) . BODY). The clause body runs after the unwinding."
  (with-gensyms (outer handler found condition)
    `(block ,outer
       (let ((,found
               (block ,handler
                 (handler-bind ,(loop for (type) in clauses
                                      for index from 0
                                      collect `(,type (lambda (,condition)
                                                        (return-from ,handler (cons ,index ,condition)))))
                   (return-from ,outer ,form)))))
         (case (car ,found)
           ,@(loop for (nil (variable) . body) in clauses
                   for index from 0
                   collect `(,index (let ,(when variable `((,variable (cdr ,found))))
                                      ,@(when variable `((declare (ignorable ,variable))))
                                      ,@body))))))))

(deftest test-solution-18-6
  (check (eq (my-handler-case (error "x") (error () :caught)) :caught))
  (check (eql (my-handler-case 5 (error () :caught)) 5))
  (check (equal (multiple-value-list (my-handler-case (values 1 2) (error () nil))) '(1 2)))
  (check (equal (my-handler-case (error 'malformed-row :row-number 3 :text "t")
                  (malformed-row (c) (malformed-row-number c)))
                3))
  ;; the first applicable clause, as for HANDLER-CASE
  (check (eq (my-handler-case (error 'malformed-row :row-number 1 :text "")
               (error () :general) (malformed-row () :specific))
             :general))
  ;; no capture of the caller's variables, whatever their names
  (check (equal (let ((found 1) (handler 2) (outer 3) (condition 4))
                  (my-handler-case (error "x") (error () (list found handler outer condition))))
                '(1 2 3 4)))
  ;; the form is evaluated once
  (let ((n 0))
    (my-handler-case (incf n) (error () nil))
    (check (= n 1)))
  ;; against the model: the random handler stacks of Section 18.19, with MY-HANDLER-CASE in place
  ;; of HANDLER-CASE, give the traces the model predicts
  (check (for-all ((case-data (lambda (rng)
                                (list (random-handler-stack rng)
                                      (nth (random-below rng 4)
                                           '(ch18-base ch18-mid ch18-leaf ch18-other))))))
           (destructuring-bind (stack signaled) case-data
             (setf *ch17-trace* '())
             (safe-eval-outcome (lambda ()
                                  (eval (subst 'my-handler-case 'handler-case
                                               (handler-stack-form stack signaled)))))
             (equal (reverse *ch17-trace*) (model-handler-trace stack signaled))))))
;; 18.7
(defun call-with-condition-observer (function observer)
  "Call FUNCTION. OBSERVER is called on every condition signaled during the call and then
declines, so nothing that would have happened is changed."
  (handler-bind ((condition (lambda (condition) (funcall observer condition))))
    (funcall function)))

(deftest test-solution-18-7
  (flet ((observed (thunk-maker)
           (let ((seen '()))
             (funcall thunk-maker (lambda (c) (push (type-of c) seen)))
             (reverse seen))))
    ;; the observer sees a condition that nobody handles
    (check (equal (observed (lambda (observer)
                              (call-with-condition-observer
                               (lambda () (signal 'progress-notice :percent 1)) observer)))
                  '(progress-notice)))
    ;; OUTSIDE a HANDLER-CASE that handles the error: not seen (the clause took control first)
    (check (equal (observed (lambda (observer)
                              (call-with-condition-observer
                               (lambda () (handler-case (error "x") (error () :recovered)))
                               observer)))
                  '()))
    ;; INSIDE the HANDLER-CASE: seen, because the observer is nearer to the signal
    (check (equal (observed (lambda (observer)
                              (handler-case (call-with-condition-observer
                                             (lambda () (error "x")) observer)
                                (error () :recovered))))
                  '(simple-error)))
    ;; an inner HANDLER-BIND that declines does not hide the condition from the observer...
    (check (equal (observed (lambda (observer)
                              (handler-case
                                  (call-with-condition-observer
                                   (lambda ()
                                     (handler-bind ((error (lambda (c) (declare (ignore c)) nil)))
                                       (error "x")))
                                   observer)
                                (error () :recovered))))
                  '(simple-error)))
    ;; ...but one that transfers control does: it never lets the search reach the observer
    (check (equal (observed (lambda (observer)
                              (block escape
                                (call-with-condition-observer
                                 (lambda ()
                                   (handler-bind ((error (lambda (c)
                                                           (declare (ignore c))
                                                           (return-from escape :left))))
                                     (error "x")))
                                 observer))))
                  '()))))
;; 18.8
(defun parse-rows-in-context (lines)
  "PARSE-ROWS with the row number in *CONTEXT* while each row is parsed."
  (loop for line in lines
        for number from 1
        for row = (restart-case (in-context (list :row number) (parse-row line number))
                    (skip-row () :skip))
        unless (eq row :skip)
          collect row))

(defun parse-rows-reporting-contexts (lines)
  "POLICY with HANDLER-BIND: skip bad rows, and report the context at the moment each one failed."
  (let ((contexts '()))
    (let ((rows (handler-bind ((malformed-row (lambda (condition)
                                                (declare (ignore condition))
                                                (push *context* contexts)
                                                (invoke-restart 'skip-row))))
                  (parse-rows-in-context lines))))
      (values rows (nreverse contexts)))))

(deftest test-solution-18-8
  (check (equal (multiple-value-list (parse-rows-reporting-contexts '("a,b" "bad" "c,d" "worse")))
                '((("a" "b") ("c" "d")) (((:row 2)) ((:row 4))))))
  ;; the HANDLER-CASE version runs after the unwinding: the binding of *CONTEXT* is gone
  (check (null (handler-case (parse-rows-in-context '("a,b" "bad"))
                 (malformed-row () *context*))))
  ;; so it must be told by the condition, whose slots the signaler filled in
  (check (eql (handler-case (parse-rows-in-context '("a,b" "bad"))
                (malformed-row (condition) (malformed-row-number condition)))
              2)))
