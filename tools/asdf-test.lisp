;;;; asdf-test.lisp --- build code/cs-book.asd from an EMPTY fasl directory and run its tests.
;;;; Usage (from the project root): sbcl --script tools/asdf-test.lisp

(require :asdf)

(defparameter *fasl* "/tmp/cs-asdf-fasl/")
(when (probe-file *fasl*)
  (uiop:delete-directory-tree (pathname *fasl*) :validate t))
(asdf:initialize-output-translations
 `(:output-translations (t (,*fasl* :**/ :*.*.*)) :ignore-inherited-configuration))

(asdf:load-asd (merge-pathnames "../code/cs-book.asd" (directory-namestring *load-truename*)))

(handler-case (progn (asdf:test-system "cs-book")
                     (format t "~&mode: asdf, passed~%")
                     (sb-ext:exit :code 0))
  (error (e)
    (format t "~&mode: asdf, FAILED: ~A~%" e)
    (sb-ext:exit :code 1)))
