;;;; features.lisp --- choosing code by implementation, when the macro expands.

(in-package #:csbook-kit)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun %keywordize (tree)
    "TREE with every symbol replaced by the keyword of the same name."
    (cond ((null tree) nil)
          ((symbolp tree) (intern (symbol-name tree) :keyword))
          ((consp tree) (cons (%keywordize (car tree)) (%keywordize (cdr tree))))
          (t tree)))

  (defun %feature-true-p (expression)
    "Is the feature expression EXPRESSION (keywords, :AND, :OR, :NOT) true for *FEATURES*?"
    (cond ((symbolp expression) (and (member expression *features*) t))
          ((and (consp expression) (listp (cdr expression)))
           (case (first expression)
             (:and (every #'%feature-true-p (rest expression)))
             (:or (some #'%feature-true-p (rest expression)))
             (:not (unless (= (length expression) 2)
                     (error "FEATURE-CASE: (NOT ...) takes one feature expression: ~S"
                            expression))
              (not (%feature-true-p (second expression))))
             (t (error "FEATURE-CASE: unknown feature operator ~S" (first expression)))))
          (t (error "FEATURE-CASE: malformed feature expression ~S" expression)))))

(defmacro feature-case (&body clauses)
  "Each clause is (FEATURE-EXPRESSION FORM...), with T as the catch-all. When the macro EXPANDS,
the first clause whose expression is true for *FEATURES* is chosen and its forms are evaluated,
as by PROGN; if none is, the value is NIL. Unlike #+, every clause is READ on every
implementation. Feature expressions may be written without colons: (and sbcl (not ccl))."
  (loop for (expression . forms) in clauses
        when (or (eq expression t) (%feature-true-p (%keywordize expression)))
          return `(progn ,@forms)))
