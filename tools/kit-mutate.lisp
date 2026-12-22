;;;; kit-mutate.lisp --- mutation testing for code/kit. Usage:
;;;;   sbcl --script tools/kit-mutate.lisp tools/mutants/kit.sexp [FROM TO]
;;;; Each entry is (FILE OLD NEW), FILE relative to code/kit/. OLD must occur exactly once. The kit
;;;; is copied, mutated, and tested in a fresh image (tools/kit-test.lisp, ASDF mode), with a time
;;;; limit: a mutant that makes the tests loop is detected by the timeout.

(require :asdf)

(defun read-file (path)
  (with-open-file (in path :external-format :utf-8)
    (let ((text (make-string (file-length in))))
      (subseq text 0 (read-sequence text in)))))

(defun write-file (path text)
  (with-open-file (out path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string text out)))

(defun count-occurrences (text pattern)
  (loop with start = 0 for p = (search pattern text :start2 start)
        while p count t do (setf start (1+ p))))

(let* ((here (directory-namestring *load-truename*))
       (kit (merge-pathnames "../code/kit/" here))
       (mutants (with-open-file (in (second sb-ext:*posix-argv*)) (read in)))
       (from (if (third sb-ext:*posix-argv*) (parse-integer (third sb-ext:*posix-argv*)) 0))
       (to (if (fourth sb-ext:*posix-argv*) (parse-integer (fourth sb-ext:*posix-argv*)) (length mutants)))
       (killed 0) (survived 0) (invalid 0) (tmp "/tmp/csbook-kit-mutant/"))
  (loop for index from from below (min to (length mutants))
        for (file old new) = (nth index mutants)
        do (when (probe-file tmp) (uiop:delete-directory-tree (pathname tmp) :validate t))
           (uiop:run-program (list "cp" "-r" (string-right-trim "/" (namestring kit))
                                   (string-right-trim "/" tmp)))
           (let* ((path (merge-pathnames file tmp))
                  (text (read-file path)))
             (if (/= (count-occurrences text old) 1)
                 (progn (incf invalid) (format t "~3D INVALID   ~A: ~S~%" index file old))
                 (let ((position (search old text)))
                   (write-file path (concatenate 'string (subseq text 0 position) new
                                                 (subseq text (+ position (length old)))))
                   (multiple-value-bind (output error-output status)
                       (uiop:run-program
                        (list "timeout" "40" "sbcl" "--script"
                              (namestring (merge-pathnames "kit-test.lisp" here)) "asdf" tmp)
                        :ignore-error-status t :output :string :error-output :string)
                     (declare (ignore output error-output))
                     (if (zerop status)
                         (progn (incf survived) (format t "~3D SURVIVED  ~A: ~S~%" index file old))
                         (progn (incf killed)
                                (format t "~3D KILLED~:[~;(timeout)~]  ~A: ~S~%"
                                        index (= status 124) file old))))))))
  (when (probe-file tmp) (uiop:delete-directory-tree (pathname tmp) :validate t))
  (format t "~&killed ~D, survived ~D, invalid ~D~%" killed survived invalid)
  (sb-ext:exit :code (if (and (zerop survived) (zerop invalid)) 0 1)))
