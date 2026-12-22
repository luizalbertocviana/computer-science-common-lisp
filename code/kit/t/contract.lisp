;;;; contract.lisp --- tests of the public API itself: what is exported, documented, safe to import.

(in-package #:csbook-kit-tests)

(defparameter *documented-api*
  '((:macro with-gensyms) (:macro once-only)
    (:macro if-let) (:macro when-let) (:macro while) (:macro until)
    (:macro aif) (:macro awhen) (:anaphor it)
    (:macro swap-places) (:macro update-place)
    (:function compose) (:function curry) (:function rcurry) (:function flip) (:function juxt)
    (:function memoize)
    (:function call-with-retries) (:macro with-retries) (:restart retry)
    (:macro feature-case))
  "Every exported name, with its kind. The book's contract table lists the same names.")

(defun exported-symbols ()
  (let ((symbols '()))
    (do-external-symbols (symbol '#:csbook-kit) (push symbol symbols))
    symbols))

(deftest test-the-export-list-is-the-documented-api
  (let ((exported (mapcar #'symbol-name (exported-symbols)))
        (documented (mapcar (lambda (entry) (symbol-name (second entry))) *documented-api*)))
    (check (null (set-difference exported documented :test #'string=)))     ; nothing undocumented
    (check (null (set-difference documented exported :test #'string=)))     ; nothing missing
    (check (= (length documented) (length (remove-duplicates documented :test #'string=))))))

(deftest test-kinds-and-documentation
  (dolist (entry *documented-api*)
    (destructuring-bind (kind name) entry
      (let ((symbol (find-symbol (symbol-name name) '#:csbook-kit)))
        (ecase kind
          (:macro (check (macro-function symbol))
                  (check (stringp (documentation symbol 'function)))
                  (check (> (length (documentation symbol 'function)) 40)))
          (:function (check (and (fboundp symbol) (not (macro-function symbol))))
                     (check (stringp (documentation symbol 'function)))
                     (check (> (length (documentation symbol 'function)) 40)))
          (:restart (check (not (fboundp symbol)))
                    ;; a restart name is part of the interface: callers invoke it by name
                    (check (search "CSBOOK-KIT:RETRY" (documentation 'call-with-retries 'function))))
          (:anaphor (check (not (fboundp symbol)))
                    ;; the capture contract must be written in the documentation of its users
                    (check (search "CAPTURES" (documentation 'aif 'function)))
                    (check (search "CAPTURES" (documentation 'awhen 'function)))))))))

(deftest test-no-symbol-of-common-lisp-is-exported-or-redefined
  (dolist (symbol (exported-symbols))
    ;; every exported symbol belongs to the library's package ...
    (check (eq (symbol-package symbol) (find-package '#:csbook-kit)))
    ;; ... and none has the name of a symbol of COMMON-LISP (those cannot be redefined)
    (check (null (nth-value 1 (find-symbol (symbol-name symbol) '#:common-lisp))))))

(deftest test-internal-names-stay-internal
  (dolist (name '("%FEATURE-TRUE-P" "%KEYWORDIZE"))
    (let ((symbol (find-symbol name '#:csbook-kit)))
      (check symbol)
      (check (eq (nth-value 1 (find-symbol name '#:csbook-kit)) :internal)))))

(deftest test-the-system-is-versioned
  (check (string= (asdf:component-version (asdf:find-system "csbook-kit")) "1.0.0")))

;;; A consumer: another package that uses the library, as a user of it would.
(deftest test-a-consumer-package
  (let ((package (make-package '#:csbook-kit-consumer :use '(#:common-lisp #:csbook-kit))))
    (unwind-protect
         (flet ((evaluate (text)
                  (let ((*package* package)) (eval (read-from-string text)))))
           ;; IT, imported by :USE, is the library's symbol: the anaphor works
           (check (eql (evaluate "(aif (find 3 '(1 2 3)) (* it 2) :none)") 6))
           (check (eql (evaluate "(let ((n 0)) (while (< n 3) (incf n)) n)") 3))
           (check (equal (evaluate "(funcall (compose #'1+ #'abs) -5)") 6))
           (check (eql (search "A" (evaluate "(with-gensyms (a) (symbol-name a))")) 0))
           (check (equal (evaluate "(let ((a 1) (b 2)) (swap-places a b) (list a b))") '(2 1))))
      (delete-package package)))
  ;; two packages that export the same name cannot both be :USEd: a name conflict. WHILE and
  ;; UNTIL are the likeliest to collide, which is why the book says so in the README.
  (let* ((other (make-package '#:csbook-kit-other :use '(#:common-lisp)))
         (user (make-package '#:csbook-kit-user :use '(#:common-lisp))))
    (unwind-protect
         (progn
           (export (intern "WHILE" other) other)
           (use-package other user)
           (check (handler-case (progn (use-package '#:csbook-kit user) nil)
                    (package-error () t))))
      (delete-package user)
      (delete-package other))))
