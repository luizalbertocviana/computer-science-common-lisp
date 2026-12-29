;;;; check-duplicates.lisp --- fail if two DIFFERENT code files define the same name.
;;;; A later definition silently replaces an earlier one, and can break an earlier chapter's
;;;; tests (this happened in chapter 16: COMPILE-QUIETLY). Definitions repeated inside ONE file
;;;; are not reported: the temporary files that some tests write contain definitions at the
;;;; start of a line inside a string.
;;;;
;;;; Usage: sbcl --script tools/check-duplicates.lisp   (run from the project root)

(defparameter *definers*
  '("(defun " "(defmacro " "(defstruct " "(defgeneric " "(defvar " "(defparameter "
    "(define-condition " "(defclass "))

(defun definition-name (line)
  "The name defined by LINE if it starts a definition, else NIL. A name in a list
\(as in (DEFSTRUCT (NAME ...))) is taken from inside the list."
  (dolist (definer *definers*)
    (when (and (>= (length line) (length definer))
               (string= definer line :end2 (length definer)))
      (let* ((start (length definer))
             (start (if (and (< start (length line)) (char= (char line start) #\()) (1+ start) start))
             ;; (DEFUN (SETF NAME) ...) defines "setf NAME", not "setf"
             (name-start (if (eql (search "setf " line :start2 start) start) (+ start 5) start))
             (end (position-if (lambda (c) (member c '(#\Space #\( #\) #\Tab)))
                               line :start name-start)))
        (return (string-downcase (subseq line start (or end (length line)))))))))

(defun code-files ()
  (let ((files '()))
    (dolist (directory '("code/lisp/*.lisp" "code/solutions/*.lisp" "code/analysis/*.lisp" "code/structures/*.lisp" "code/foundations/*.lisp" "code/algorithms/*.lisp"))
      (setf files (append files (directory directory))))
    files))

(let ((table (make-hash-table :test 'equal)) (duplicates 0))
  (dolist (file (code-files))
    (let ((seen-in-file '()))
      (with-open-file (in file :external-format :utf-8)
        (loop for line = (read-line in nil nil)
              while line
              do (let ((name (definition-name line)))
                   (when (and name (not (member name seen-in-file :test #'string=)))
                     (push name seen-in-file)
                     (push (file-namestring file) (gethash name table))))))))
  (maphash (lambda (name files)
             (when (rest files)
               (incf duplicates)
               (format t "DUPLICATE: ~A is defined in ~{~A~^, ~}~%" name (reverse files))))
           table)
  (format t "check-duplicates: ~D duplicate names across files~%" duplicates)
  (sb-ext:exit :code (if (zerop duplicates) 0 1)))
