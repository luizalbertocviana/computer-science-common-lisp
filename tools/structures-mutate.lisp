;;;; Mutation test for code/structures/. usage: sbcl --script tools/structures-mutate.lisp [ch37 ch38 ...]
;;;; Run sh tools/build.sh first (it extracts the code).
(let* ((root (merge-pathnames "../" (directory-namestring *load-truename*)))
       (code (merge-pathnames "code/" root))
       (manifest (with-open-file (in (merge-pathnames "MANIFEST.sexp" code)) (read in)))
       (mine (remove-if-not (lambda (f) (or (search "structures/" f)
                                            (some (lambda (n) (search n f))
                                                  '("solutions/ch37" "solutions/ch38" "solutions/ch39" "solutions/ch40" "solutions/ch41" "solutions/ch42"
                                                    "solutions/ch43" "solutions/ch44" "solutions/ch45" "solutions/ch46"
                                                    "solutions/ch47" "solutions/ch48" "solutions/ch49" "solutions/ch50"
                                                    "solutions/ch51" "solutions/ch52" "solutions/ch53"
                                                    "solutions/ch54" "solutions/cap4"))))
                            manifest)))
  (flet ((quietly (thunk)
           (let ((*standard-output* (make-broadcast-stream))
                 (*error-output* (make-broadcast-stream)))
             (funcall thunk))))
    (quietly (lambda () (dolist (f manifest)
                          (unless (member f mine :test #'string=) (load (merge-pathnames f code))))))
    (let ((tests (find-symbol "*TESTS*" "CS"))
          (originals (lambda () (dolist (f mine) (load (merge-pathnames f code)))))
          (survivors '())
          (total 0))
      (setf (symbol-value tests) '())
      (quietly originals)
      (unless (quietly (lambda () (funcall (intern "RUN-TESTS" "CS"))))
        (format t "baseline fails~%") (sb-ext:exit :code 2))
      (setf (symbol-value (find-symbol "*TEST-TIME-LIMIT*" "CS")) 10)
      (dolist (m (remove-if-not (lambda (m) (or (null (rest sb-ext:*posix-argv*))
                                               (member (first m) (cons "noop" (rest sb-ext:*posix-argv*))
                                                       :test #'string=)))
                                   (with-open-file (in (merge-pathnames "tools/mutants/structures.sexp" root)) (read in))))
        (destructuring-bind (chapter old new) m
          (if (string= chapter "noop")
              (format t "control: ~:[REPORTED KILLED (bad harness)~;survived, as it should~]~%"
                      (quietly (lambda () (funcall originals) (funcall (intern "RUN-TESTS" "CS")))))
              (let* ((file (find-if (lambda (f) (and (search "structures/" f) (search chapter f))) mine))
                     (text (with-open-file (in (merge-pathnames file code) :external-format :utf-8)
                             (let ((s (make-string (file-length in))))
                               (subseq s 0 (read-sequence s in)))))
                     (at (search old text))
                     (temp "/tmp/structures-mutant.lisp"))
                (incf total)
                (cond ((null at) (format t "PATTERN NOT FOUND: ~A~%" old) (push old survivors))
                      (t (with-open-file (out temp :direction :output :if-exists :supersede
                                                   :external-format :utf-8)
                           (write-string (concatenate 'string (subseq text 0 at) new
                                                      (subseq text (+ at (length old))))
                                         out))
                         (when (handler-case
                                   (quietly (lambda ()
                                              (funcall originals)
                                              (load temp)
                                              (funcall (intern "RUN-TESTS" "CS"))))
                                 (error () nil))
                           (push old survivors)
                           (format t "SURVIVED (~A): ~A -> ~A~%" chapter old new))))))))
      (format t "~D mutants, ~D survived~%" total (length survivors)))))
