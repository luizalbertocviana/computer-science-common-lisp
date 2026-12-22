;;;; extract.lisp --- turn the book into a code repository.
;;;; A block whose first line is ";;; [tested] PATH" is appended to code/PATH.
;;;; Blocks are written in document order; the order of first appearance of each
;;;; PATH is recorded in code/MANIFEST.sexp, which tools/run.lisp loads in order.

(defun marker-path (line)
  (let ((prefix ";;; [tested] "))
    (when (and (> (length line) (length prefix))
               (string= prefix line :end2 (length prefix)))
      (string-trim " " (subseq line (length prefix))))))

(defun extract-book (markdown-paths code-directory)
  "Extract tested blocks from MARKDOWN-PATHS under CODE-DIRECTORY.
Returns (values number-of-blocks list-of-files)."
  (let ((seen '()) (count 0))
    (dolist (md markdown-paths)
      (with-open-file (in md :external-format :utf-8)
        (let ((state :outside) (target nil))
          (loop for line = (read-line in nil nil)
                while line
                do (ecase state
                     (:outside (when (string= line "```lisp") (setf state :first)))
                     (:first (setf target (marker-path line))
                      (if target
                          (setf state :copying count (1+ count))
                          (setf state :skipping)))
                     (:skipping (when (string= line "```") (setf state :outside)))
                     (:copying
                      (if (string= line "```")
                          (setf state :outside)
                          (let ((file (merge-pathnames target code-directory)))
                            (ensure-directories-exist file)
                            (with-open-file (out file :direction :output
                                                      :if-exists (if (member target seen :test #'string=)
                                                                     :append :supersede)
                                                      :if-does-not-exist :create
                                                      :external-format :utf-8)
                              (pushnew target seen :test #'string=)
                              (write-line line out))))))))))
    (setf seen (nreverse seen))
    ;; The library under kit/ is tested on its own, in a fresh image (tools/kit-test.lisp): it is
    ;; written to the repository but is not part of the book's own system, package CS.
    (setf seen (remove-if (lambda (path) (and (> (length path) 4) (string= "kit/" path :end2 4)))
                          seen))
    (with-open-file (out (merge-pathnames "MANIFEST.sexp" code-directory)
                         :direction :output :if-exists :supersede)
      (prin1 seen out))
    (values count seen)))
