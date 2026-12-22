;;;; kit-test.lisp --- test the library code/kit in a FRESH image, with nothing from the book loaded.
;;;; Usage (from the project root):
;;;;   sbcl --script tools/kit-test.lisp asdf  [DIRECTORY]   ; asdf:test-system: compile-file, load fasl
;;;;   sbcl --script tools/kit-test.lisp source [DIRECTORY]  ; LOAD each source file, then run the tests
;;;; DIRECTORY defaults to code/kit/. The exit code is 0 if the tests passed.

(require :asdf)

(let* ((mode (or (second sb-ext:*posix-argv*) "asdf"))
       (root (if (third sb-ext:*posix-argv*)
                 (pathname (concatenate 'string (string-right-trim "/" (third sb-ext:*posix-argv*)) "/"))
                 (merge-pathnames "../code/kit/" (directory-namestring *load-truename*))))
       (fasl (format nil "/tmp/csbook-kit-fasl-~D/" (sb-unix:unix-getpid))))
  (asdf:initialize-output-translations
   `(:output-translations (t (,fasl :**/ :*.*.*)) :ignore-inherited-configuration))
  (asdf:load-asd (merge-pathnames "csbook-kit.asd" root))
  (flet ((finish (ok)
           (when (probe-file fasl) (uiop:delete-directory-tree (pathname fasl) :validate t))
           (format t "~&mode: kit-~A, ~:[FAILED~;passed~]~%" mode ok)
           (sb-ext:exit :code (if ok 0 1) :abort t)))
    (handler-case
        (cond ((string= mode "asdf")
               (asdf:test-system "csbook-kit")
               (finish t))
              ((string= mode "source")
               (dolist (name '("csbook-kit" "csbook-kit/tests"))
                 (dolist (component (asdf:component-children (asdf:find-system name)))
                   (load (asdf:component-pathname component))))
               (finish (uiop:symbol-call "CSBOOK-KIT-TESTS" "RUN")))
              (t (error "unknown mode ~S" mode)))
      (error (e) (format t "~&~A~%" e) (finish nil)))))
