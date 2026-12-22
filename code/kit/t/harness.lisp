;;;; harness.lisp --- a minimal test harness: the library depends on nothing but itself.

(defpackage #:csbook-kit-tests
  (:use #:common-lisp #:csbook-kit)
  (:shadowing-import-from #:csbook-kit #:while #:until)
  (:export #:run #:deftest #:check))

(in-package #:csbook-kit-tests)

(defvar *tests* '() "Names of the registered tests, in definition order.")
(defvar *checks* 0)
(defvar *failures* 0)

(defmacro deftest (name &body body)
  "Define a test function NAME and register it."
  `(progn (setf *tests* (append (remove ',name *tests*) (list ',name)))
          (defun ,name () ,@body)
          ',name))

(defmacro check (form)
  "Evaluate FORM once. Record a failure unless it returns true; an error is a failure too."
  (with-gensyms (result)
    `(let ((,result (handler-case ,form
                      (error (e)
                        (format t "~&  ERROR in ~S:~%    ~A~%" ',form e)
                        nil))))
       (incf *checks*)
       (unless ,result
         (incf *failures*)
         (format t "~&  FAIL: ~S~%" ',form))
       ,result)))

(defun run ()
  "Run every registered test. True if no check failed."
  (setf *checks* 0 *failures* 0)
  (dolist (name *tests*) (funcall name))
  (format t "~&csbook-kit: ~D tests, ~D checks, ~D failures~%"
          (length *tests*) *checks* *failures*)
  (zerop *failures*))

;;; A deterministic pseudo-random source, so that every run of the tests is the same run.
(defvar *seed* 12345)

(defun random-below (limit)
  "An integer in [0, LIMIT), from a linear congruential generator."
  (setf *seed* (mod (+ (* *seed* 1103515245) 12345) 2147483648))
  (mod (floor *seed* 65536) limit))

(defmacro for-random ((count) &body body)
  "Evaluate BODY COUNT times; true if every evaluation returned true."
  `(loop repeat ,count always (progn ,@body)))
