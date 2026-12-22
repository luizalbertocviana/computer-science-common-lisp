;;;; macros.lisp --- tools for writing macros.

(in-package #:csbook-kit)

(defmacro with-gensyms ((&rest names) &body body)
  "Bind each symbol in NAMES to a fresh uninterned symbol whose name is that symbol's name, and
evaluate BODY. Use it when you WRITE a macro, for the temporaries the expansion introduces.
Evaluates nothing but BODY; returns BODY's values."
  `(let ,(mapcar (lambda (name) `(,name (gensym ,(symbol-name name)))) names)
     ,@body))

(defmacro once-only ((&rest names) &body body)
  "Use it when you WRITE a macro, around the backquoted expansion. Each NAME is a parameter of
your macro whose value is a FORM. In BODY each NAME stands for a fresh variable; the result
evaluates the original forms once, in the order of NAMES, binds them to those variables and then
evaluates the expansion that BODY built. Runs when your macro is expanded."
  (let ((outer (mapcar (lambda (name) (gensym (symbol-name name))) names)))
    `(let ,(mapcar (lambda (temp name) `(,temp (gensym ,(symbol-name name)))) outer names)
       (list 'let (list ,@(mapcar (lambda (temp name) `(list ,temp ,name)) outer names))
             (let ,(mapcar (lambda (name temp) `(,name ,temp)) names outer)
               ,@body)))))
