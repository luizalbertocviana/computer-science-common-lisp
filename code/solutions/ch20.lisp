(in-package :cs)
;; 20.1
(deftest test-solution-20-1
  (flet ((real-lines (string) (stream-lines (make-string-input-stream string))))
    (dolist (case-data `((,(format nil "a~%b~%") (("a" . nil) ("b" . nil)))
                         (,(format nil "a~%b") (("a" . nil) ("b" . t)))
                         (,(format nil "~%~%") (("" . nil) ("" . nil)))
                         (,(format nil "a~%~%b") (("a" . nil) ("" . nil) ("b" . t)))
                         ("   " (("   " . t)))))
      (destructuring-bind (string expected) case-data
        (check (equal (model-lines string) expected))
        (check (equal (real-lines string) expected))))))
;; 20.2
(defun count-lines (pathname)
  "The number of lines in the file PATHNAME, as READ-LINE counts them."
  (let ((count 0))
    (do-lines (line pathname)
      (declare (ignorable line))
      (incf count))
    count))

(deftest test-solution-20-2
  (call-with-temporary-file
   (lambda (path)
     (dolist (case-data `(("" 0) ("a" 1) (,(format nil "a~%") 1) (,(format nil "a~%~%") 2) (,(format nil "~%") 1)))
       (destructuring-bind (text expected) case-data
         (write-file-string path text)
         (check (eql (count-lines path) expected))))))
  (check (for-all ((text #'random-text))
           (call-with-temporary-file
            (lambda (path)
              (write-file-string path text)
              (= (count-lines path) (length (model-lines text))))))))
;; 20.3
(defun copy-file (from to &key (chunk 4096))
  "Copy the file FROM to TO, byte for byte, CHUNK bytes at a time. Returns TO. If FROM does not
exist, TO is not created."
  (with-open-file (in from :element-type '(unsigned-byte 8))
    (call-with-open-file to
                         (lambda (out)
                           (let ((buffer (make-array chunk :element-type '(unsigned-byte 8))))
                             (loop for count = (read-sequence buffer in)
                                   while (plusp count)
                                   do (write-sequence buffer out :end count))))
                         :direction :output :if-exists :supersede :element-type '(unsigned-byte 8)))
  to)

(deftest test-solution-20-3
  (call-with-temporary-file
   (lambda (source)
     (call-with-temporary-file
      (lambda (target)
        ;; sizes on both sides of the chunk size (here 4), including none
        (dolist (size '(0 1 3 4 5 8 9 100))
          (let ((bytes (coerce (loop for i below size collect (mod (* i 37) 256)) 'vector)))
            (write-bytes bytes source)
            (copy-file source target :chunk 4)
            (check (equalp (read-bytes target) bytes))))
        ;; the default chunk size, on more than one chunk
        (let ((bytes (coerce (loop for i below 10000 collect (mod (* i 7) 256)) 'vector)))
          (write-bytes bytes source)
          (copy-file source target)
          (check (equalp (read-bytes target) bytes)))))
     :type "bin"))
  ;; a missing source is a FILE-ERROR, and nothing is created
  (call-with-temporary-file
   (lambda (missing)
     (call-with-temporary-file
      (lambda (target)
        (check (eq (handler-case (copy-file missing target) (file-error () :no-source)) :no-source))
        (check (null (probe-file target))))))))
;; 20.4
(defun tail-lines (pathname n)
  "The last N lines of the file PATHNAME (all of them if there are fewer), reading it once and
keeping only N lines at a time, in a ring buffer."
  (if (zerop n)
      '()
      (let ((ring (make-array n :initial-element nil))
            (count 0))
        (map-lines (lambda (line)
                     (setf (aref ring (mod count n)) line)
                     (incf count))
                   pathname)
        (loop for i from (- count (min count n)) below count
              collect (aref ring (mod i n))))))

(deftest test-solution-20-4
  (call-with-temporary-file
   (lambda (path)
     (write-lines '("a" "b" "c" "d" "e") path)
     (check (equal (tail-lines path 2) '("d" "e")))
     (check (equal (tail-lines path 5) '("a" "b" "c" "d" "e")))
     (check (equal (tail-lines path 9) '("a" "b" "c" "d" "e")))      ; fewer lines than asked
     (check (null (tail-lines path 0)))
     (write-file-string path "")
     (check (null (tail-lines path 3)))))
  (check (for-all ((case-data (lambda (rng) (list (random-text rng) (random-below rng 5)))))
           (destructuring-bind (text n) case-data
             (call-with-temporary-file
              (lambda (path)
                (write-file-string path text)
                (let ((lines (mapcar #'car (model-lines text))))
                  (equal (tail-lines path n) (last lines n)))))))))
;; 20.5
(defun lines-of-output (function)
  "The lines that FUNCTION writes to *STANDARD-OUTPUT*, as READ-LINE would read them."
  (with-input-from-string (in (capture-output function))
    (loop for line = (read-line in nil nil)
          while line collect line)))

(deftest test-solution-20-5
  (check (equal (lines-of-output (lambda () (write-string "a") (terpri) (write-string "b"))) '("a" "b")))
  (check (equal (lines-of-output (lambda () (write-line "x"))) '("x")))                 ; no empty line after it
  (check (equal (lines-of-output (lambda () nil)) '()))
  (check (equal (lines-of-output (lambda () (terpri) (terpri))) '("" "")))
  (check (equal (lines-of-output (lambda () (format t "~D~%~D" 1 2))) '("1" "2"))))
;; 20.6
(defun import-file (pathname &key (policy :skip))
  "Import the rows of the file PATHNAME with the importer of Chapter 18. POLICY is :SKIP (leave
out bad rows) or :STRICT (give up at the first). A missing file is a FILE-ERROR, which is a
different thing from a malformed row and is not handled here."
  (let ((lines (read-lines pathname)))
    (ecase policy
      (:skip (parse-rows-skipping lines))
      (:strict (parse-rows-strictly lines)))))

(deftest test-solution-20-6
  (call-with-temporary-file
   (lambda (path)
     (write-lines '("a,b" "oops" "c,d") path)
     (check (equal (import-file path) '(("a" "b") ("c" "d"))))
     (check (equal (import-file path :policy :skip) '(("a" "b") ("c" "d"))))
     (check (equal (import-file path :policy :strict) '(:failed 2)))
     (write-lines '("a,b") path)
     (check (equal (import-file path :policy :strict) '(("a" "b"))))))
  (call-with-temporary-file
   (lambda (path)
     (check (eq (handler-case (import-file path) (file-error () :no-file) (malformed-row () :bad-row))
                :no-file)))))
;; 20.7
(deftest test-solution-20-7
  ;; (a) an infinity prints with #., so READ needs *READ-EVAL* (SBCL-SPECIFIC constant)
  (let ((text (prin1-to-string sb-ext:double-float-positive-infinity)))
    (check (eql (search "#." text) 0))
    (check (eq (handler-case (let ((*read-eval* nil)) (read-from-string text)) (reader-error () :refused))
               :refused))
    (check (eql (let ((*read-eval* t)) (read-from-string text)) sb-ext:double-float-positive-infinity)))
  ;; (b) a symbol printed under one *PACKAGE* and read under another is a different symbol
  (with-scratch-package (package :use '(:common-lisp))
    (let* ((symbol (intern "FOO" package))
           (text (let ((*package* package)) (prin1-to-string symbol)))
           (back (let ((*package* (find-package :cs))) (read-from-string text))))
      (check (string= text "FOO"))
      (check (not (eq back symbol)))
      (check (eq (symbol-package back) (find-package :cs)))))
  ;; (c) not a failure: the printer escapes what the reader needs, so odd symbols come back
  (with-scratch-package (package :use '(:common-lisp))
    (let* ((odd (intern "foo bar" package))
           (text (let ((*package* package)) (prin1-to-string odd))))
      (check (string= text "|foo bar|"))
      (check (eq (let ((*package* package)) (read-from-string text)) odd))))
  ;; (d) not a failure: *PRINT-CASE* changes how a symbol looks, not what it is
  (check (eq (let ((*print-case* :downcase) (*package* (find-package :cs)))
               (read-from-string (prin1-to-string 'alpha)))
             'alpha)))
;; 20.8
(defun read-in-chunks (stream sizes)
  "Read STREAM with READ-SEQUENCE, one chunk for each size in SIZES. Returns the list of the
strings read (each as long as the count READ-SEQUENCE returned)."
  (loop for size in sizes
        collect (let* ((buffer (make-string size))
                       (count (read-sequence buffer stream)))
                  (subseq buffer 0 count))))

(defun model-chunks (text sizes)
  "The model: successive pieces of TEXT of the given sizes, the last ones shorter or empty."
  (let ((position 0))
    (loop for size in sizes
          collect (let ((end (min (length text) (+ position size))))
                    (prog1 (subseq text position end)
                      (setf position end))))))

(deftest test-solution-20-8
  (check (equal (read-in-chunks (make-string-input-stream "abcdefg") '(3 3 3)) '("abc" "def" "g")))
  (check (equal (read-in-chunks (make-string-input-stream "abc") '(3 3)) '("abc" "")))
  (check (equal (read-in-chunks (make-string-input-stream "") '(2)) '("")))
  (check (equal (model-chunks "abcdefg" '(3 3 3)) '("abc" "def" "g")))
  (check (for-all ((case-data (lambda (rng)
                                (list (random-text rng)
                                      (loop repeat (random-below rng 5) collect (random-below rng 5))))))
           (destructuring-bind (text sizes) case-data
             (equal (read-in-chunks (make-string-input-stream text) sizes) (model-chunks text sizes))))))
