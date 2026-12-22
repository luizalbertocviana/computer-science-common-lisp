;;;; binding.lisp --- binding, looping and the documented anaphors.

(in-package #:csbook-kit)

(defmacro if-let ((variable test) then &optional else)
  "Bind VARIABLE to the value of TEST; evaluate THEN if it is true, otherwise ELSE. VARIABLE is
visible in both branches (it is NIL in ELSE). TEST is evaluated once."
  `(let ((,variable ,test))
     (if ,variable ,then ,else)))

(defmacro when-let ((variable test) &body body)
  "Bind VARIABLE to the value of TEST; evaluate BODY if it is true. Returns BODY's values, or NIL."
  `(let ((,variable ,test))
     (when ,variable ,@body)))

(defmacro while (test &body body)
  "Repeat BODY while TEST is true; return NIL. TEST is evaluated before each pass. Establishes
a NIL block, so (RETURN) leaves this loop."
  `(loop (unless ,test (return))
         ,@body))

(defmacro until (test &body body)
  "Repeat BODY until TEST is true; return NIL. TEST is evaluated before each pass. Establishes
a NIL block, so (RETURN) leaves this loop."
  `(loop (when ,test (return))
         ,@body))

(defmacro aif (test then &optional else)
  "Anaphoric IF. CAPTURES the symbol CSBOOK-KIT:IT, bound to the value of TEST in THEN and in
ELSE. Import IT to use it from another package. An inner AIF hides an outer IT."
  `(let ((it ,test))
     (declare (ignorable it))
     (if it ,then ,else)))

(defmacro awhen (test &body body)
  "Anaphoric WHEN. CAPTURES CSBOOK-KIT:IT, bound to the value of TEST in BODY."
  `(aif ,test (progn ,@body)))
