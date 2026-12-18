;;;; mutate.lisp --- mutation-test the extracted code with the functions of Chapter 21.
;;;; Usage (from the project root, after tools/build.sh):
;;;;   sbcl --script tools/mutate.lisp tools/mutants/ch21.sexp
;;;; The file holds a list of (FILE OLD NEW); FILE is a path in code/MANIFEST.sexp, and OLD must
;;;; occur exactly once in it. Each mutant runs the WHOLE suite (load mode) in a fresh SBCL.
;;;; Run one instance at a time: some tests create files under /tmp.

(defparameter *root* (merge-pathnames "../code/" (directory-namestring *load-truename*)))
(defparameter *manifest*
  (with-open-file (in (merge-pathnames "MANIFEST.sexp" *root*)) (read in)))

(dolist (file *manifest*)
  (load (merge-pathnames file *root*)))

(in-package :cs)

(defun driver-source (target mutant-path)
  (format nil "(dolist (f '~S) (load f))~%(write-line ~S)~%~
               (setf (symbol-value (intern \"*TEST-TIME-LIMIT*\" :cs)) 60)~%~
               (funcall (intern \"RUN-TESTS\" :cs))~%"
          (mapcar (lambda (file)
                    (if (string= file target)
                        mutant-path
                        (namestring (merge-pathnames file cl-user::*root*))))
                  cl-user::*manifest*)
          *loaded-marker*))

(defun project-mutant (file old new)
  (handler-case
      (let ((mutant (mutate-source (read-file-string (merge-pathnames file cl-user::*root*))
                                   old new)))
        (call-with-temporary-file
         (lambda (mutant-path)
           (write-file-string mutant-path mutant)
           (call-with-temporary-file
            (lambda (driver)
              (write-file-string driver (driver-source file mutant-path))
              (multiple-value-bind (output timed-out) (run-lisp-script driver :timeout 120)
                (values (classify-run output timed-out) output)))
            :type "driver.lisp"))
         :type "mutant.lisp"))
    (invalid-mutant () (values :invalid ""))))

(let ((mutants (with-open-file (in (second sb-ext:*posix-argv*)) (read in)))
      (tally '()))
  (loop for (file old new) in mutants
        for i from 0
        do (multiple-value-bind (verdict output) (project-mutant file old new)
             (incf (getf tally verdict 0))
             (format t "~&~2D ~9A ~A: ~S -> ~S~%" i verdict file old new)
             (let ((failing (search "FAIL in " output)))
               (when failing
                 (format t "     ~A~%" (subseq output failing
                                              (position #\Newline output :start failing)))))
             (force-output)))
  (format t "~&~{~A ~D~^, ~}~%" tally))
