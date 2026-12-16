(defpackage :cs
  (:use :common-lisp))
(in-package :cs)

(defmacro with-gensyms ((&rest names) &body body)
  "Bind each symbol in NAMES to a fresh uninterned symbol named after it."
  `(let ,(mapcar (lambda (name) `(,name (gensym ,(string name)))) names)
     ,@body))

(defvar *tests* '() "Registered test function names, in definition order.")
(defvar *current-test* nil)
(defvar *checks* 0)
(defvar *failures* 0)

(defmacro deftest (name &body body)
  "Define a test function NAME and register it. The body runs with *PACKAGE* bound to CS, the
package the tests are written in: the test runner itself starts in CL-USER, and symbols
written in a test would otherwise print and read as different symbols (Chapter 11)."
  `(progn
     (setf *tests* (append (remove ',name *tests*) (list ',name)))
     (defun ,name ()
       (let ((*current-test* ',name)
             (*package* (find-package :cs)))
         ,@body))
     ',name))

(defmacro check (form)
  "Evaluate FORM once; record a failure unless it returns true.
An ERROR inside FORM counts as a failure and is reported."
  (with-gensyms (result)
    `(let ((,result
             (handler-case ,form
               (error (e)
                 (format t "~&  ERROR in ~A, ~S:~%    ~A~%" *current-test* ',form e)
                 nil))))
       (incf *checks*)
       (unless ,result
         (incf *failures*)
         (format t "~&  FAIL in ~A: ~S~%" *current-test* ',form))
       ,result)))

(defvar *test-time-limit* 120
  "How many seconds one test may run. It is enforced only in SBCL; NIL means no limit.")

(defun call-with-time-limit (seconds function)
  "Call FUNCTION. If it runs longer than SECONDS, interrupt it and return :TIMED-OUT instead;
otherwise return what FUNCTION returned. SBCL-SPECIFIC (it uses SB-EXT:WITH-TIMEOUT); in other
implementations, and when SECONDS is NIL, there is no limit."
  (if (null seconds)
      (funcall function)
      #+sbcl (handler-case (sb-ext:with-timeout seconds (funcall function))
               (sb-ext:timeout () :timed-out))
      #-sbcl (funcall function)))

(defun run-one-test (name)
  "Run the test NAME. An ERROR that escapes the test body (not one inside a CHECK, which CHECK
handles), or a time-out, counts as a failure and is reported by name, and the run goes on: a
test that crashes or hangs must not take the other tests down with it."
  (handler-case
      (when (eq (call-with-time-limit *test-time-limit* (lambda () (funcall name) :finished))
                :timed-out)
        (incf *failures*)
        (format t "~&  TIMEOUT in ~A: it ran for more than ~D seconds~%" name *test-time-limit*))
    (error (e)
      (incf *failures*)
      (format t "~&  ERROR escaped from ~A:~%    ~A~%" name e))))

(defun run-tests ()
  "Run every registered test. Returns true when there are no failures."
  (setf *checks* 0 *failures* 0)
  (dolist (name *tests*)
    (run-one-test name))
  (format t "~&~D tests, ~D checks, ~D failures~%"
          (length *tests*) *checks* *failures*)
  (zerop *failures*))
(deftest test-the-runner-survives-bad-tests
  (let ((escaped (make-symbol "ESCAPES")))
    (setf (symbol-function escaped) (lambda () (error "an error outside any check")))
    ;; an escaped error is one failure, and the call returns
    (let ((*failures* 0) (*standard-output* (make-broadcast-stream)))
      (run-one-test escaped)
      (check (eql *failures* 1))))
  (check (eql (call-with-time-limit 5 (lambda () 42)) 42))
  (check (eql (call-with-time-limit nil (lambda () 7)) 7))
  #+sbcl
  (progn
    (check (eq (call-with-time-limit 1 (lambda () (loop))) :timed-out))
    (let ((forever (make-symbol "FOREVER")))
      (setf (symbol-function forever) (lambda () (loop)))
      (let ((*failures* 0) (*standard-output* (make-broadcast-stream)) (*test-time-limit* 1))
        (run-one-test forever)
        (check (eql *failures* 1))))))
