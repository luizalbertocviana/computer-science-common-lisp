;;;; run.lisp --- load the extracted code and run every test.
;;;; usage: sbcl --script tools/run.lisp [load|compile]
;;;;   load    : LOAD each source file (the REPL experience)
;;;;   compile : COMPILE-FILE each file, then LOAD the fasl (catches missing EVAL-WHEN)

(let* ((mode (or (second sb-ext:*posix-argv*) "load"))
       (root (merge-pathnames "../code/" (directory-namestring *load-truename*)))
       (manifest (with-open-file (in (merge-pathnames "MANIFEST.sexp" root)) (read in))))
  (dolist (file manifest)
    (let ((path (merge-pathnames file root)))
      (if (string= mode "compile")
          (let ((fasl (compile-file path :output-file
                                    (format nil "/tmp/cs-~A.fasl" (substitute #\- #\/ file)))))
            (unless fasl (format t "COMPILATION FAILED: ~A~%" file) (sb-ext:exit :code 2))
            (load fasl))
          (load path))))
  (format t "~&mode: ~A, files: ~D~%" mode (length manifest))
  (sb-ext:exit :code (if (funcall (intern "RUN-TESTS" "CS")) 0 1)))
