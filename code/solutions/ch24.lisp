(in-package :cs)

;; 24.1
(deftest test-solution-24-1
  (eval '(define-constant +ch24-keep+ (list :first)))
  (eval '(define-constant +ch24-keep+ (list :second)))
  (check (equal (symbol-value '+ch24-keep+) '(:first)))
  (check (eql (eval '(define-constant +ch24-number+ 1 "documented")) '+ch24-number+))
  (check (equal (documentation '+ch24-number+ 'variable) "documented")))
;; 24.2
(defmacro compile-time-value (form)
  (let ((value (eval form)))
    (if (or (consp value) (symbolp value))
        `',value
        value)))

(deftest test-solution-24-2
  (check (eql (macroexpand-1 '(compile-time-value (* 6 7))) 42))
  (check (equal (macroexpand-1 '(compile-time-value (list 1 2))) ''(1 2)))
  (check (equal (compile-time-value (list 1 2)) '(1 2)))
  (check (eq (compile-time-value 'sym) 'sym))
  (check (equal (compile-time-value (format nil "~D" 12)) "12"))
  (check (signals unbound-variable (macroexpand-1 '(compile-time-value ch24-no-such-variable)))))
;; 24.3
(defun starts-with (string prefix)
  (let ((n (length prefix)))
    (and (>= (length string) n)
         (string= string prefix :end1 n))))

(define-compiler-macro starts-with (&whole form string prefix)
  (if (stringp prefix)
      (let ((s (gensym "S"))
            (n (length prefix)))
        `(let ((,s ,string))
           (and (>= (length ,s) ,n)
                (string= ,s ,prefix :end1 ,n))))
      form))

(defun gen-ab-string ()
  (lambda (rng)
    (coerce (loop repeat (random-below rng 6)
                  collect (if (zerop (random-below rng 2)) #\a #\b))
            'string)))

(deftest test-solution-24-3
  (dolist (prefix '("" "a" "ab" "aba"))
    (let ((compiled (compile-quietly-for-test `(lambda (s) (starts-with s ,prefix)))))
      (check (for-all ((s (gen-ab-string)))
               (eq (and (funcall compiled s) t)
                   (and (funcall (symbol-function 'starts-with) s prefix) t))))))
  (check (not (equal (funcall (compiler-macro-function 'starts-with) '(starts-with s "ab") nil)
                     '(starts-with s "ab"))))
  ;; the string form is evaluated once, whether or not the call is rewritten
  (check (eql (evaluations-of-argument '(lambda () (starts-with (ch17-note :arg "abc") "ab"))) 1))
  (check (eql (evaluations-of-argument '(lambda () (starts-with (ch17-note :arg "abc")
                                                                 (ch17-note :prefix "ab"))))
              2)))
;; 24.4
(defun plain-function-without-compiler-macro () 1)

(defun compiler-macro-declines-p (call &optional environment)
  (let ((expander (compiler-macro-function (first call) environment)))
    (or (null expander)
        (eq (funcall expander call environment) call))))

(deftest test-solution-24-4
  (check (not (compiler-macro-declines-p '(raise y 3))))
  (check (compiler-macro-declines-p '(raise y n)))
  (check (compiler-macro-declines-p '(raise y 5)))
  (check (compiler-macro-declines-p '(plain-function-without-compiler-macro)))
  (check (not (compiler-macro-declines-p '(starts-with s "ab"))))
  (check (compiler-macro-declines-p '(starts-with s prefix))))
;; 24.5
(defmacro embed-file (path)
  (or (read-file-string path)
      (error "EMBED-FILE: there is no file ~A" path)))

(deftest test-solution-24-5
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "hello")
     (check (equal (macroexpand-1 `(embed-file ,path)) "hello"))
     (check (equal (funcall (compile-quietly-for-test `(lambda () (embed-file ,path)))) "hello"))))
  (check (signals error (macroexpand-1 '(embed-file "/tmp/cs-no-such-file-ch24"))))
  (check (search "cs-no-such-file-ch24"
                 (princ-to-string (condition-signaled 'error
                                                      (lambda () (macroexpand-1 '(embed-file "/tmp/cs-no-such-file-ch24")))))))
  #+sbcl
  (call-with-lab
   (list (cons "data.txt" "old")
         (cons "embed.lisp"
               (lines "(defmacro embed-file (path)"
                      "  (with-open-file (s path)"
                      "    (let ((text (make-string (file-length s))))"
                      "      (subseq text 0 (read-sequence text s)))))"
                      "(defun contents () (embed-file #.(concatenate 'string cl-user::*lab-directory* \"data.txt\")))")))
   (lambda (directory)
     (check (equal (lab-run directory
                            (lines "(lab-compile \"embed\")"
                                   "(with-open-file (out (concatenate 'string cl-user::*lab-directory* \"data.txt\")"
                                   "                     :direction :output :if-exists :supersede)"
                                   "  (write-string \"new\" out))"
                                   "(lab-load \"embed\")"
                                   "(emit (contents))"))
                   '("old"))))))
;; 24.6
#+sbcl
(deftest test-solution-24-6
  (call-with-lab
   (list (cons "dyn.lisp"
               (lines "(defvar *dyn* 0)"
                      "(defun read-dyn () *dyn*)"
                      "(defun bind-dyn () (let ((*dyn* 5)) (read-dyn)))"
                      "(let () (defvar *dyn2* 0))"
                      "(defun read-dyn2 () *dyn2*)"
                      "(defun bind-dyn2 () (let ((*dyn2* 5)) (read-dyn2)))")))
   (lambda (directory)
     (check (equal (lab-run directory
                            (lines "(lab-compile \"dyn\")"
                                   "(lab-load \"dyn\")"
                                   "(emit (list (bind-dyn) (bind-dyn2)))"))
                   '((5 0)))))))
;; 24.7
(defun fold-constants (form)
  (cond ((atom form) form)
        ((member (first form) '(+ - *))
         (let ((arguments (mapcar #'fold-constants (rest form))))
           (if (every #'numberp arguments)
               (handler-case (apply (first form) arguments)
                 (error () (cons (first form) arguments)))
               (cons (first form) arguments))))
        (t form)))

(defun gen-arithmetic-tree (&optional (depth 3))
  (labels ((tree (rng depth)
             (if (or (zerop depth) (< (random-below rng 4) 1))
                 (if (zerop (random-below rng 3)) 'x (random-below rng 10))
                 (list (nth (random-below rng 3) '(+ - *))
                       (tree rng (1- depth))
                       (tree rng (1- depth))
                       (tree rng (1- depth))))))
    (lambda (rng) (tree rng depth))))

(defun value-of-tree (tree x)
  (eval `(let ((x ,x)) ,tree)))

(deftest test-solution-24-7
  (check (eql (fold-constants '(+ 1 (* 2 3))) 7))
  (check (equal (fold-constants '(+ x (* 2 3))) '(+ x 6)))
  (check (equal (fold-constants '(/ 1 0)) '(/ 1 0)))
  (check (equal (fold-constants '(+ 1 (/ 1 0))) '(+ 1 (/ 1 0))))
  (check (equal (fold-constants '(* 1.0d300 1.0d300)) '(* 1.0d300 1.0d300)))
  (check (equal (fold-constants ''(+ 1 2)) ''(+ 1 2)))
  (check (for-all ((tree (gen-arithmetic-tree)))
           (let ((folded (fold-constants tree)))
             (loop for x in '(0 1 7 -3)
                   always (eql (value-of-tree tree x) (value-of-tree folded x))))))
  ;; folding does something: some trees collapse to a number
  (check (> (coverage-count (gen-arithmetic-tree) (lambda (tree) (numberp (fold-constants tree))))
            20)))
;; 24.8
#+sbcl
(deftest test-solution-24-8
  (call-with-lab
   (list (cons "strings.lisp"
               (lines "(defun s1 () \"abc\")"
                      "(defun s2 () \"abc\")"
                      "(defun pair () (list \"abc\" \"abc\"))")))
   (lambda (directory)
     (check (equal (lab-run directory
                            (lines "(lab-compile \"strings\")"
                                   "(lab-load \"strings\")"
                                   "(emit (list (eq (s1) (s2)) (eq (first (pair)) (second (pair)))))"
                                   "(lab-load-source \"strings\")"
                                   "(emit (list (eq (s1) (s2)) (eq (first (pair)) (second (pair)))))"
                                   "(let ((f (compile nil '(lambda () (list \"abc\" \"abc\"))))"
                                   "      (g (compile nil '(lambda () \"abc\")))"
                                   "      (h (compile nil '(lambda () \"abc\"))))"
                                   "  (emit (list (eq (first (funcall f)) (second (funcall f)))"
                                   "              (eq (funcall g) (funcall h))"
                                   "              (eq (funcall g) (funcall g)))))"))
                   '((t t) (nil nil) (nil nil t)))))))
