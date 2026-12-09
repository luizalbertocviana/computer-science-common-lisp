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

(defun run-tests ()
  "Run every registered test. Returns true when there are no failures."
  (setf *checks* 0 *failures* 0)
  (dolist (name *tests*)
    (funcall name))
  (format t "~&~D tests, ~D checks, ~D failures~%"
          (length *tests*) *checks* *failures*)
  (zerop *failures*))
