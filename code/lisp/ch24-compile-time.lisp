(in-package :cs)

(defparameter *lab-preamble*
  "(defvar cl-user::*lab-directory* ~S)
(defvar cl-user::*log* '())
(defvar cl-user::*n* 0)
(defun cl-user::next () (incf cl-user::*n*))
(defun cl-user::emit (value)
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*print-pretty* nil))
      (format t \"~~&RESULT ~~S~~%\" value)
      (finish-output))))
(defun cl-user::lab-compile (name &optional (output name))
  \"Compile NAME.lisp into OUTPUT.fasl. Returns (warnings-p failure-p).\"
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (fasl warnings failure)
        (compile-file (format nil \"~~A~~A.lisp\" cl-user::*lab-directory* name)
                      :output-file (format nil \"~~A~~A.fasl\" cl-user::*lab-directory* output))
      (declare (ignore fasl))
      (list (and warnings t) (and failure t)))))
(defun cl-user::lab-load (name)
  (let ((*standard-output* (make-broadcast-stream)))
    (load (format nil \"~~A~~A.fasl\" cl-user::*lab-directory* name))
    t))
(defun cl-user::lab-load-source (name)
  (let ((*standard-output* (make-broadcast-stream)))
    (load (format nil \"~~A~~A.lisp\" cl-user::*lab-directory* name))
    t))
"
  "Loaded before each experiment. The ~S is the project directory.")

#+sbcl
(defun call-with-lab (files function)
  "Write FILES (see CALL-WITH-TEMPORARY-PROJECT) and call FUNCTION with the directory."
  (call-with-temporary-project (append files '(("other/keep" . ""))) function))

#+sbcl
(defun lab-run (directory forms &key (timeout 30))
  "Run FORMS (a string) after the preamble in a fresh SBCL; return the emitted values."
  (let ((script (concatenate 'string directory "lab-script.lisp")))
    (write-file-string script (format nil "~?~%~A~%" *lab-preamble* (list directory) forms))
    (multiple-value-bind (output timed-out) (run-lisp-script script :timeout timeout)
      (when timed-out (error "The experiment did not finish."))
      (result-lines output))))

(defun lines (&rest strings)
  "STRINGS joined, one per line."
  (format nil "~{~A~%~}" strings))
#+sbcl
(deftest test-24-the-laboratory-reports-problems
  (call-with-lab
   (list (cons "good.lisp" (lines "(defun fine () 1)"))
         (cons "warns.lisp" (lines "(defun bad () (+ 1 \"a\"))")))
   (lambda (directory)
     (check (equal (lab-run directory "(emit (lab-compile \"good\")) (emit (lab-compile \"warns\"))")
                   '((nil nil) (t t))))
     (check (signals simple-error (lab-run directory "(loop)" :timeout 2))))))

(deftest test-24-lines
  (check (string= (lines "a" "b") (format nil "a~%b~%")))
  (check (string= (lines) "")))
(defparameter *definers-source*
  (lines
   "(defmacro note-now (tag &rest forms)"
   "  `(eval-when (:compile-toplevel) (push (list ,tag ,@forms) cl-user::*log*)))"
   "(defun f1 () 1)                  (note-now :defun (fboundp 'f1))"
   "(defmacro m1 () 1)               (note-now :defmacro (and (macro-function 'm1) t))"
   "(defvar *v1* 5)                  (note-now :defvar (boundp '*v1*))"
   "(defparameter *p1* 5)            (note-now :defparameter (boundp '*p1*))"
   "(defconstant +c1+ 7)             (note-now :defconstant (boundp '+c1+) (constantp '+c1+))"
   "(defstruct s1 a)                 (note-now :defstruct (and (find-class 's1 nil) t)"
   "                                            (fboundp 'make-s1) (fboundp 's1-a))"
   "(deftype ty1 () 'integer)        (note-now :deftype (typep 1 'ty1))"
   "(defclass c1 () ())              (note-now :defclass (and (find-class 'c1 nil) t)"
   "                                            (and (ignore-errors (make-instance 'c1)) t))"
   "(define-condition e1 (error) ()) (note-now :define-condition (and (find-class 'e1 nil) t))"
   "(define-compiler-macro f1 () 2)  (note-now :compiler-macro (and (compiler-macro-function 'f1) t))"
   "(declaim (inline f2))            (defun f2 () 1) (note-now :inline (fboundp 'f2))"
   "(defpackage :pk1 (:use :cl))     (note-now :defpackage (and (find-package :pk1) t))"
   "(defgeneric gf1 (x))             (note-now :defgeneric (fboundp 'gf1))"
   "(defmethod gf1 ((x integer)) 1)  (note-now :defmethod (fboundp 'gf1))"
   "(define-symbol-macro sm1 (+ 1 2)) (note-now :symbol-macro (macroexpand 'sm1))"
   "(defsetf acc1 set-acc1)          (note-now :defsetf (and (get-setf-expansion '(acc1 x)) t))"
   "(defun g () (eval-when (:compile-toplevel) (push :inside-defun cl-user::*log*)) 1)"
   "(eval-when (:compile-toplevel) (push :last cl-user::*log*))"))

#+sbcl
(deftest test-24-what-definers-do-at-compile-time
  (call-with-lab
   (list (cons "defs.lisp" *definers-source*))
   (lambda (directory)
     (let ((results (lab-run directory "(emit (lab-compile \"defs\")) (emit (reverse cl-user::*log*))")))
       (check (equal (first results) '(nil nil)))
       (check (equal (second results)
                     '((:defun nil)
                       (:defmacro t)
                       (:defvar nil)
                       (:defparameter nil)
                       (:defconstant t t)
                       (:defstruct t nil nil)
                       (:deftype t)
                       (:defclass nil nil)
                       (:define-condition t)
                       (:compiler-macro t)
                       (:inline nil)
                       (:defpackage t)
                       (:defgeneric nil)
                       (:defmethod nil)
                       (:symbol-macro (+ 1 2))
                       (:defsetf t)
                       :last)))))))
(defparameter *top-level-source*
  (lines
   "(in-package :cl-user)"
   "(eval-when (:compile-toplevel) (push (list :before (package-name *package*)) cl-user::*log*))"
   "(defpackage :pk2 (:use :cl))"
   "(in-package :pk2)"
   "(eval-when (:compile-toplevel) (push (list :after (package-name *package*)) cl-user::*log*))"
   "(in-package :cl-user)"
   "(let () (eval-when (:compile-toplevel) (push :in-let cl-user::*log*)))"
   "(progn (eval-when (:compile-toplevel) (push :in-progn cl-user::*log*)))"
   "(let () (defmacro m2 () 2))"
   "(defun via-let () (m2))"
   "(progn (defmacro m3 () 3))"
   "(defun via-progn () (m3))"
   "(locally (defmacro m4 () 4))"
   "(defun via-locally () (m4))"
   "(macrolet () (defmacro m5 () 5))"
   "(defun via-macrolet () (m5))"))

#+sbcl
(deftest test-24-top-level-forms
  (call-with-lab
   (list (cons "top.lisp" *top-level-source*))
   (lambda (directory)
     (let ((results (lab-run directory
                             (lines "(emit (lab-compile \"top\"))"
                                    "(emit (reverse cl-user::*log*))"
                                    "(lab-load \"top\")"
                                    "(emit (mapcar (lambda (f)"
                                    "               (handler-case (funcall f)"
                                    "                 (undefined-function () :undefined-function)))"
                                    "             '(via-let via-progn via-locally via-macrolet)))"))))
       ;; no warning at all for the call of a macro that is not one
       (check (equal (first results) '(nil nil)))
       ;; IN-PACKAGE at top level changes *PACKAGE* while the file is compiled; the form
       ;; inside LET did not run, the one inside PROGN did
       (check (equal (second results)
                     '((:before "COMMON-LISP-USER") (:after "PK2") :in-progn)))
       ;; the macro defined inside LET was never defined for the rest of the file, so
       ;; (M2) was compiled as a call of a function
       (check (equal (third results) '(:undefined-function 3 4 5)))))))
(defparameter *times-source*
  (lines
   "(defun from-read () #.(next))"
   "(defun from-load () (load-time-value (next)))"
   "(defun from-call () (next))"
   "(defparameter *table* (load-time-value (loop repeat 3 collect (next))))"))

#+sbcl
(deftest test-24-three-times
  (call-with-lab
   (list (cons "times.lisp" *times-source*))
   (lambda (directory)
     (let ((results
             (lab-run directory
                      (lines "(lab-compile \"times\")"
                             "(emit (list :after-compile cl-user::*n*))"
                             "(lab-load \"times\")"
                             "(let ((n cl-user::*n*))"
                             "  (emit (list :first-load n (from-read) (from-load) (from-call)"
                             "              *table* cl-user::*n*)))"
                             "(lab-load \"times\")"
                             "(let ((n cl-user::*n*))"
                             "  (emit (list :second-load n (from-read) (from-load) (from-call)"
                             "              *table* cl-user::*n*)))"
                             ";; the same file loaded as SOURCE, with the counter reset"
                             "(setf cl-user::*n* 100)"
                             "(lab-load-source \"times\")"
                             "(let ((n cl-user::*n*))"
                             "  (emit (list :source n (from-read) (from-load) (from-call)"
                             "              *table* cl-user::*n*)))"
                             ";; COMPILE and EVAL"
                             "(setf cl-user::*n* 200)"
                             "(let ((f (compile nil '(lambda () (load-time-value (next))))))"
                             "  (emit (list :compile cl-user::*n* (funcall f) (funcall f))))"
                             "(emit (list :eval (eval '(load-time-value (next))) cl-user::*n*))"))))
       ;; reading ran #. once, while the file was compiled; LOAD-TIME-VALUE did not run
       (check (equal (first results) '(:after-compile 1)))
       ;; each load runs it again for the table and the one in FROM-LOAD (count 1 + 4 = 5);
       ;; FROM-READ is a constant from the fasl; FROM-CALL runs at every call
       (check (equal (second results) '(:first-load 5 1 2 6 (3 4 5) 6)))
       (check (equal (third results) '(:second-load 10 1 7 11 (8 9 10) 11)))
       ;; a source file: everything happens while it is loaded, in order
       (check (equal (fourth results) '(:source 105 101 102 106 (103 104 105) 106)))
       ;; COMPILE evaluates the form once, at compile time
       (check (equal (fifth results) '(:compile 201 201 201)))
       (check (equal (sixth results) '(:eval 202 202)))))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *crc-entries-computed* 0 "How many table entries have been computed.")

  (defun crc-entry (n)
    "The CRC-32 table entry for the byte N: eight steps of division by the polynomial."
    (incf *crc-entries-computed*)
    (let ((c n))
      (dotimes (step 8 c)
        (declare (ignorable step))
        (setf c (if (logbitp 0 c)
                    (logxor #xEDB88320 (ash c -1))
                    (ash c -1)))))))

(defmacro crc-table ()
  "A literal vector of the 256 table entries, computed when the macro is expanded."
  (make-array 256 :element-type '(unsigned-byte 32)
                  :initial-contents (loop for n below 256 collect (crc-entry n))))

(defun crc32 (octets)
  "The CRC-32 of a sequence of bytes."
  (let ((table (crc-table))
        (crc #xFFFFFFFF))
    (declare (type (simple-array (unsigned-byte 32) (256)) table)
             (type (unsigned-byte 32) crc))
    (map nil (lambda (byte)
               (setf crc (logxor (aref table (logand (logxor crc byte) 255))
                                 (ash crc -8))))
         octets)
    (logxor crc #xFFFFFFFF)))

(defun crc32-string (string)
  (crc32 (map 'vector #'char-code string)))

(deftest test-24-crc32
  ;; the published check value of CRC-32, and the first and last table entries
  (check (eql (crc32-string "123456789") #xCBF43926))
  (check (eql (crc32 #()) 0))
  (check (eql (aref (crc-table) 1) #x77073096))
  (check (eql (aref (crc-table) 255) #x2D02EF8D))
  (check (eql (crc32 (vector 0)) #xD202EF8D))
  (check (equalp (crc-table) (map 'vector #'crc-entry (loop for n below 256 collect n))))
  ;; a one-bit change in the input changes the checksum
  (check (/= (crc32-string "abc") (crc32-string "abd"))))
(defparameter *table-source*
  (lines
   "(eval-when (:compile-toplevel :load-toplevel :execute)"
   "  (defun entry (n) (next) (let ((c n)) (dotimes (k 8 c) (setf c (if (logbitp 0 c) (logxor #xEDB88320 (ash c -1)) (ash c -1)))))))"
   "(defmacro table ()"
   "  (make-array 256 :element-type '(unsigned-byte 32)"
   "                  :initial-contents (loop for n below 256 collect (entry n))))"
   "(defun first-entries () (subseq (table) 0 3))"))

#+sbcl
(deftest test-24-table-computed-once
  (call-with-lab
   (list (cons "table.lisp" *table-source*))
   (lambda (directory)
     (let ((results (lab-run directory
                             (lines "(lab-compile \"table\")"
                                    "(emit (list :compiled cl-user::*n*))"
                                    "(lab-load \"table\")"
                                    "(emit (list :loaded cl-user::*n* (coerce (first-entries) 'list)))"))))
       (check (equal (first results) '(:compiled 256)))
       ;; loading the fasl computed nothing: the vector came out of the file
       (check (equal (second results) '(:loaded 256 (0 #x77073096 #xEE0E612C))))))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *compiler-macro-log* '() "The calls a compiler macro was asked about."))

(defun raise (x n)
  "X to the integer power N."
  (expt x n))

(define-compiler-macro raise (&whole form x n)
  (push form *compiler-macro-log*)
  (if (and (integerp n) (<= 1 n 4))
      (let ((value (gensym "X")))
        `(let ((,value ,x))                 ; X is evaluated once, before the product
           (* ,@(loop repeat n collect value))))
      form))                                ; decline: return the call itself
(defun compile-quietly-for-test (lambda-form)
  (let ((*error-output* (make-broadcast-stream))
        (*standard-output* (make-broadcast-stream)))
    (compile nil lambda-form)))

(defun compiler-macro-calls-for (lambda-form)
  "Compile LAMBDA-FORM; return the calls the compiler macro of RAISE was asked about."
  (setf *compiler-macro-log* '())
  (compile-quietly-for-test lambda-form)
  (reverse *compiler-macro-log*))

(deftest test-24-compiler-macro-use
  (let ((expected '((raise y 3))))
    ;; a direct call is offered to the compiler macro
    #+sbcl (check (equal (compiler-macro-calls-for '(lambda (y) (raise y 3))) expected))
    ;; so is a call through FUNCALL of a function name; the macro receives the whole FUNCALL form
    #+sbcl (check (equal (compiler-macro-calls-for '(lambda (y) (funcall #'raise y 3)))
                         '((funcall #'raise y 3))))
    ;; declined for an exponent that is not a literal: offered, and returned unchanged
    #+sbcl (check (equal (compiler-macro-calls-for '(lambda (y n) (raise y n))) '((raise y n))))
    ;; a NOTINLINE declaration, APPLY, and a function object are NOT offered
    (check (null (compiler-macro-calls-for '(lambda (y) (declare (notinline raise)) (raise y 3)))))
    (check (null (compiler-macro-calls-for '(lambda (y) (apply #'raise (list y 3))))))
    (check (null (compiler-macro-calls-for '(lambda (y) (funcall (symbol-function 'raise) y 3)))))
    (let ((expander (compiler-macro-function 'raise)))
      ;; the expansion for a literal exponent is not the call
      (check (not (equal (funcall expander '(raise y 3) nil) '(raise y 3))))
      ;; and a declined call is returned EQ to the original
      (let ((call '(raise y n)))
        (check (eq (funcall expander call nil) call)))
      (let ((call '(raise y 9)))
        (check (eq (funcall expander call nil) call)))
      (let ((call '(raise y 0)))
        (check (eq (funcall expander call nil) call))))))
(defun compiled-raise (exponent)
  "A compiled function of X whose body is (RAISE X EXPONENT), with the exponent a literal."
  (compile-quietly-for-test `(lambda (x) (raise x ,exponent))))

(defun gen-exact-number ()
  (lambda (rng)
    (if (zerop (random-below rng 2))
        (- (random-below rng 2001) 1000)
        (/ (- (random-below rng 201) 100) (1+ (random-below rng 50))))))

(defun gen-double ()
  (lambda (rng) (/ (random-below rng 1000000) 99991d0)))

(defun evaluations-of-argument (function-form)
  "How many times (CH17-NOTE :ARG 2) runs when FUNCTION-FORM, a lambda form, is applied to nothing."
  (setf *ch17-trace* '())
  (funcall (compile-quietly-for-test function-form))
  (length *ch17-trace*))

(deftest test-24-compiler-macro-promises
  ;; 1. the same value, for exact numbers, for every exponent
  (dolist (exponent '(0 1 2 3 4 5 9))
    (let ((compiled (compiled-raise exponent)))
      (check (for-all ((x (gen-exact-number)))
               (eql (funcall compiled x) (raise x exponent))))))
  ;; 2. the argument is evaluated once, whether or not the call was rewritten
  (dolist (exponent '(1 3 4 7))
    (check (eql (evaluations-of-argument
                 `(lambda () (raise (ch17-note :arg 2) ,exponent)))
                1)))
  ;;    (and the generator does produce both integers and ratios)
  (check (> (coverage-count (gen-exact-number) #'integerp) 50))
  (check (> (coverage-count (gen-exact-number) (lambda (x) (typep x 'ratio))) 20))
  (check (> (coverage-count (gen-double) (lambda (x) (/= x (ftruncate x)))) 150))
  ;; 3. for double floats it is NOT the same value: x*x*x rounds twice, EXPT roughly once.
  ;;    Some of 200 random numbers differ in the last bit.
  (let ((compiled (compiled-raise 3))
        (rng (make-rng 24))
        (generator (gen-double))
        (different 0))
    (dotimes (i 200)
      (let ((x (funcall generator rng)))
        ;; the plain function, called through its function object so that the compiler
        ;; macro is not applied to the call
        (unless (= (funcall compiled x) (funcall (symbol-function 'raise) x 3))
          (incf different))))
    (check (> different 10))
    (check (< different 200))))
(defun cube-badly (x) (* x x x))

(define-compiler-macro cube-badly (&whole form x)
  (declare (ignore form))
  `(* ,x ,x ,x))                             ; BUG: X is evaluated three times

(deftest test-24-a-broken-compiler-macro-is-found-by-comparison
  ;; the function called through its function object evaluates the argument once ...
  (setf *ch17-trace* '())
  (funcall (compile-quietly-for-test
            '(lambda () (apply #'cube-badly (list (ch17-note :arg 2))))))
  (check (eql (length *ch17-trace*) 1))
  ;; ... the compiled call evaluates it three times
  #+sbcl (check (eql (evaluations-of-argument '(lambda () (cube-badly (ch17-note :arg 2)))) 3))
  ;; with the argument a variable, nobody can tell
  (check (eql (funcall (compile-quietly-for-test '(lambda (x) (cube-badly x))) 3) 27)))
(defun define-constant-source (form)
  (lines (format nil "(defconstant +c+ ~A)" form)))

(defmacro define-constant (name value &optional documentation)
  "Like DEFCONSTANT, but a second evaluation keeps the value the constant already has."
  `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)
     ,@(when documentation (list documentation))))

#+sbcl
(deftest test-24-defconstant
  (call-with-lab
   (list (cons "plain.lisp" (define-constant-source "(list 1 2)"))
         (cons "number.lisp" (define-constant-source "42"))
         (cons "safe.lisp" (lines "(defmacro define-constant (name value)"
                                  "  `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)))"
                                  "(define-constant +c+ (list 1 2))"
                                  "(defun c () +c+)")))
   (lambda (directory)
     (flet ((attempt (name)
              (lab-run directory
                       (format nil "(emit (lab-compile ~S))
(emit (handler-case (progn (lab-load ~S) :loaded)
        (error (e) (symbol-name (type-of e)))))" name name))))
       ;; a list: compiled and loaded in ONE image, the second evaluation is a different list
       (check (equal (second (attempt "plain")) "DEFCONSTANT-UNEQL"))
       ;; a number is eql to itself
       (check (equal (second (attempt "number")) :loaded))
       ;; the same fasl loaded in a FRESH image: no error, because nothing was defined before
       (check (equal (lab-run directory "(emit (progn (lab-load \"plain\") :loaded))") '(:loaded)))
       ;; the idiom: the second evaluation keeps the first value
       (check (equal (second (attempt "safe")) :loaded)))))
  ;; the macro in this image: evaluated twice, the same object
  (eval '(define-constant +ch24-list+ (list 1 2)))
  (let ((first-value (symbol-value '+ch24-list+)))
    (eval '(define-constant +ch24-list+ (list 1 2)))
    (check (eq first-value (symbol-value '+ch24-list+)))))
(defparameter *where-source*
  (lines
   "(defparameter *at-read* #.(directory-namestring (or *compile-file-truename* *load-truename*)))"
   "(defparameter *at-load* (directory-namestring *load-truename*))"
   "(defparameter *compile-name-at-load* *compile-file-truename*)"))

#+sbcl
(deftest test-24-where-am-i
  (call-with-lab
   (list (cons "where.lisp" *where-source*))
   (lambda (directory)
     (let ((results (lab-run directory
                             (lines "(lab-compile \"where\" \"other/where\")"
                                    "(lab-load \"other/where\")"
                                    "(emit (list (string= *at-read* cl-user::*lab-directory*)"
                                    "            (string= *at-load*"
                                    "                     (concatenate 'string cl-user::*lab-directory* \"other/\"))"
                                    "            *compile-name-at-load*))"))))
       ;; compiled in DIRECTORY, loaded from DIRECTORY/other/
       (check (equal (first results) '(t t nil)))))))
#+sbcl
(deftest test-24-declaim-does-not-leak
  (call-with-lab
   (list (cons "unsafe.lisp" (lines "(declaim (optimize (safety 0)))"))
         (cons "typed.lisp" (lines "(defun typed (x) (declare (fixnum x)) 1)")))
   (lambda (directory)
     (let ((results
             (lab-run directory
                      (lines "(lab-compile \"unsafe\")"
                             "(lab-compile \"typed\")"
                             "(lab-load \"typed\")"
                             "(emit (handler-case (typed \"not a number\") (type-error () :checked)))"
                             "(lab-load-source \"unsafe\")"
                             "(lab-compile \"typed\")"
                             "(lab-load \"typed\")"
                             "(emit (handler-case (typed \"not a number\") (type-error () :checked)))"))))
       (check (equal results '(:checked :checked)))))))
(defparameter *literals-source*
  (lines "(defun one () '(1 2))"
         "(defun two () '(1 2))"
         "(defun three () (list 1 2))"
         "(defun four () (list 1 2))"))

#+sbcl
(deftest test-24-literals
  (call-with-lab
   (list (cons "lits.lisp" *literals-source*))
   (lambda (directory)
     (let ((results (lab-run directory
                             (lines "(lab-compile \"lits\")"
                                    "(lab-load \"lits\")"
                                    "(emit (list (eq (one) (two)) (eq (three) (four))))"
                                    "(lab-load-source \"lits\")"
                                    "(emit (list (eq (one) (two)) (eq (three) (four))))"))))
       ;; after COMPILE-FILE the two equal literals are one object; calls to LIST always make new lists
       (check (equal results '((t nil) (nil nil))))))))
