(in-package :cs)
(defun capture-output (function)
  "Call FUNCTION with *STANDARD-OUTPUT* bound to a string stream, and return what it wrote."
  (with-output-to-string (stream)
    (let ((*standard-output* stream))
      (funcall function))))
(deftest test-standard-streams-and-string-streams
  ;; rebinding *STANDARD-OUTPUT* captures everything written without a stream argument
  (check (string= (capture-output (lambda () (princ "hi") (terpri) (format t "~D" 5) (write-string "!")))
                  (format nil "hi~%5!")))
  ;; PRINT writes a newline first and a space after; PRIN1 is the readable form, PRINC the plain one
  (check (string= (capture-output (lambda () (print "a"))) (format nil "~%\"a\" ")))
  (check (and (string= (prin1-to-string "a") "\"a\"") (string= (princ-to-string "a") "a")))
  ;; FRESH-LINE writes a newline only when the stream is not at the start of a line
  (check (string= (with-output-to-string (s)
                    (write-string "a" s) (fresh-line s) (fresh-line s) (write-string "b" s))
                  (format nil "a~%b")))
  (check (string= (with-output-to-string (s) (terpri s) (fresh-line s) (write-char #\a s) (fresh-line s))
                  (format nil "~%a~%")))
  ;; the error output is a different stream; WARN writes there
  (let ((out (make-string-output-stream)) (err (make-string-output-stream)))
    (let ((*standard-output* out) (*error-output* err))
      (write-string "to out")
      (write-string "to err" *error-output*)
      (warn "careful"))
    (let ((err-text (get-output-stream-string err)))
      (check (string= (get-output-stream-string out) "to out"))
      (check (and (search "to err" err-text) (search "careful" err-text) t))))
  ;; string streams: :START and :END, the :INDEX variable, and GET-OUTPUT-STREAM-STRING clearing
  (check (string= (with-output-to-string (s) (write-string "abcdef" s :start 1 :end 3)) "bc"))
  (check (equal (with-input-from-string (s "abcdefgh" :start 2 :end 5)
                  (loop for c = (read-char s nil) while c collect c))
                '(#\c #\d #\e)))
  (check (eql (let (index) (with-input-from-string (s "abcdef" :index index) (read-char s) (read-char s)) index)
              2))
  (let ((out (make-string-output-stream)))
    (write-string "ab" out)
    (check (string= (get-output-stream-string out) "ab"))
    (write-string "c" out)
    (check (string= (get-output-stream-string out) "c")))
  ;; PEEK-CHAR looks without consuming: NIL is the next character, T skips white space first,
  ;; and a character skips everything before it
  (let ((s (make-string-input-stream "  x,y")))
    (check (eql (peek-char nil s) #\Space))
    (check (eql (peek-char t s) #\x))
    (check (eql (read-char s) #\x))
    (check (eql (peek-char #\y s) #\y))
    (check (eql (read-char s) #\y)))
  (let ((s (make-string-input-stream "ab")))
    (let ((c (read-char s)))
      (unread-char c s)
      (check (equal (list (read-char s) (read-char s)) '(#\a #\b)))))
  ;; READ-SEQUENCE into a longer string returns how many characters it read, and leaves the rest
  (let ((buffer (make-string 5 :initial-element #\-)))
    (check (eql (read-sequence buffer (make-string-input-stream "xyz")) 3))
    (check (string= buffer "xyz--"))))
(defun model-lines (string)
  "What a loop of READ-LINE sees in STRING, as a list of (LINE . MISSING-NEWLINE-P). A line ends
at a newline; text after the last newline is a final line, flagged as missing its newline; an
empty string has no lines, and a string that ends in a newline has no empty line after it."
  (let ((lines '()) (start 0) (n (length string)))
    (loop while (< start n)
          do (let ((end (position #\Newline string :start start)))
               (cond (end (push (cons (subseq string start end) nil) lines)
                          (setf start (1+ end)))
                     (t (push (cons (subseq string start) t) lines)
                        (setf start n)))))
    (nreverse lines)))

(defun stream-lines (stream)
  "The lines a loop of READ-LINE reads from STREAM until the end, as (LINE . MISSING-NEWLINE-P)."
  (loop for (line missing) = (multiple-value-list (read-line stream nil nil))
        while line
        collect (cons line missing)))

(defun random-text (rng)
  "A string of up to eight characters, each a, b or a newline."
  (coerce (loop repeat (random-below rng 9)
                collect (nth (random-below rng 3) '(#\a #\b #\Newline)))
          'string))
(deftest test-line-reading-against-a-model
  ;; the cases that are easy to get wrong, by hand, in the model and in the real streams
  (flet ((lines-of (string) (stream-lines (make-string-input-stream string))))
    (dolist (case-data `(("" nil)
                         ("a" (("a" . t)))
                         (,(format nil "a~%") (("a" . nil)))
                         (,(format nil "~%") (("" . nil)))
                         (,(format nil "~%~%") (("" . nil) ("" . nil)))
                         (,(format nil "a~%~%b") (("a" . nil) ("" . nil) ("b" . t)))
                         (,(format nil "a~Cb~%" #\Return) ((,(format nil "a~Cb" #\Return) . nil)))))
      (destructuring-bind (string expected) case-data
        (check (equal (model-lines string) expected))
        (check (equal (lines-of string) expected)))))
  ;; the generator must produce the awkward cases, or the properties below would not test them
  (let ((rng (make-rng *property-seed*)) (empty 0) (ends-in-newline 0) (no-newline 0) (blank-line 0))
    (dotimes (i 200)
      (let ((text (random-text rng)))
        (when (zerop (length text)) (incf empty))
        (when (and (plusp (length text)) (char= (char text (1- (length text))) #\Newline)) (incf ends-in-newline))
        (when (and (plusp (length text)) (not (find #\Newline text))) (incf no-newline))
        (when (search (format nil "~%~%") text) (incf blank-line))))
    (check (> empty 5))
    (check (> ends-in-newline 20))
    (check (> no-newline 20))
    (check (> blank-line 5)))
  ;; the model against a string stream, on random text
  (check (for-all ((text #'random-text))
           (equal (stream-lines (make-string-input-stream text)) (model-lines text))))
  ;; Lines are NOT a homomorphism for concatenation: the lines of (s1 s2) are the lines of s1
  ;; followed by the lines of s2 exactly when s1 is empty or ends in a newline, or s2 is empty;
  ;; otherwise the last line of s1 and the first line of s2 are joined
  (check (for-all ((pair (lambda (rng) (list (random-text rng) (random-text rng)))))
           (destructuring-bind (s1 s2) pair
             (eq (and (equal (model-lines (concatenate 'string s1 s2))
                             (append (model-lines s1) (model-lines s2)))
                      t)
                 (and (or (zerop (length s1))
                          (zerop (length s2))
                          (char= (char s1 (1- (length s1))) #\Newline))
                      t)))))
  ;; WRITE-LINE then READ-LINE: lines without newlines come back, even empty ones
  (check (for-all ((lines (lambda (rng)
                            (loop repeat (random-below rng 5)
                                  collect (coerce (loop repeat (random-below rng 4)
                                                        collect (nth (random-below rng 3) '(#\a #\b #\Space)))
                                                  'string)))))
           (let ((text (with-output-to-string (out) (dolist (line lines) (write-line line out)))))
             (equal (mapcar #'car (stream-lines (make-string-input-stream text))) lines)))))
(defvar *ch20-temporary-counter* 0)

(defun call-with-temporary-file (function &key (type "txt"))
  "Call FUNCTION with the name of a temporary file that does not exist yet; delete the file
afterwards, if there is one, however control leaves."
  (let ((path (format nil "/tmp/cs-ch20-~D-~D.~A" (get-universal-time) (incf *ch20-temporary-counter*) type)))
    (unwind-protect (funcall function path)
      (when (probe-file path)
        (delete-file path)))))

(defun read-file-string (path)
  "The whole contents of PATH as a string (UTF-8), or NIL when there is no such file."
  (with-open-file (stream path :if-does-not-exist nil :external-format :utf-8)
    (when stream
      (let* ((buffer (make-string (file-length stream)))
             (count (read-sequence buffer stream)))
        (subseq buffer 0 count)))))

(defun write-file-string (path string)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string string stream))
  path)

(defun call-with-open-file (pathname function &rest open-arguments)
  "WITH-OPEN-FILE as a function: open PATHNAME with OPEN-ARGUMENTS and call FUNCTION with the
stream (or with NIL, when :IF-DOES-NOT-EXIST NIL found no file). Control leaves normally: the
stream is closed. Control leaves any other way: it is closed with :ABORT T, which discards
what was written, as the standard says WITH-OPEN-FILE does."
  (let ((stream (apply #'open pathname open-arguments))
        (abort t))
    (if (null stream)
        (funcall function nil)
        (unwind-protect (multiple-value-prog1 (funcall function stream)
                          (setf abort nil))
          (close stream :abort abort)))))

(defun naive-call-with-open-file (pathname function &rest open-arguments)
  "BUGGY: always closes normally, so what was written before an error is kept."
  (let ((stream (apply #'open pathname open-arguments)))
    (unwind-protect (funcall function stream)
      (when stream (close stream)))))

(defun write-file-atomically (pathname writer)
  "Call WRITER with a stream on a temporary file next to PATHNAME, and rename the file over
PATHNAME only when WRITER has returned. If WRITER fails, PATHNAME is not touched."
  (let ((temporary (format nil "~A.tmp~D" (namestring pathname) (incf *ch20-temporary-counter*)))
        (complete nil))
    (unwind-protect
         (progn (call-with-open-file temporary writer
                                     :direction :output :if-exists :supersede :external-format :utf-8)
                (rename-file temporary pathname)
                (setf complete t))
      (when (and (not complete) (probe-file temporary))
        (delete-file temporary)))
    pathname))
(defun standard-open-file (path function &key direction if-exists)
  "The standard WITH-OPEN-FILE, with the same calling convention as CALL-WITH-OPEN-FILE."
  (with-open-file (stream path :direction direction :if-exists if-exists)
    (funcall function stream)))

(defun after-failure (opener path initial if-exists)
  "The contents of PATH (a string, or NIL when there is no file) after OPENER opened it for
output, wrote \"new\", and then signaled an error. INITIAL is what the file held before, or NIL
for no file."
  (when initial (write-file-string path initial))
  (handler-case (funcall opener path
                         (lambda (stream) (write-string "new" stream) (error "boom"))
                         :direction :output :if-exists if-exists)
    (error () nil))
  (read-file-string path))

(deftest test-files-and-closing
  ;; the temporary file is deleted afterwards, whether the function returns or fails
  (let ((saved nil))
    (call-with-temporary-file (lambda (path) (write-file-string path "x") (setf saved path)))
    (check (and saved (null (probe-file saved))))
    (ignore-errors (call-with-temporary-file (lambda (path) (write-file-string path "x") (setf saved path) (error "boom"))))
    (check (null (probe-file saved))))
  (call-with-temporary-file
   (lambda (path)
     ;; write, read back; a file that does not exist reads as NIL
     (check (null (read-file-string path)))
     (write-file-string path (format nil "one~%two~%"))
     (check (string= (read-file-string path) (format nil "one~%two~%")))
     ;; FILE-LENGTH counts bytes, so for UTF-8 text it can exceed the number of characters
     (let ((text (coerce (list #\h (code-char 233) #\l #\l #\o) 'string)))
       (write-file-string path text)
       (check (string= (read-file-string path) text))
       (check (eql (length text) 5))
       (check (eql (with-open-file (in path :external-format :utf-8) (file-length in)) 6)))
     (write-file-string path (format nil "one~%two~%"))
     ;; :IF-EXISTS :APPEND, :SUPERSEDE and :ERROR
     (with-open-file (out path :direction :output :if-exists :append) (write-string "three" out))
     (check (string= (read-file-string path) (format nil "one~%two~%three")))
     (write-file-string path "fresh")
     (check (string= (read-file-string path) "fresh"))
     (check (eq (handler-case (open path :direction :output :if-exists :error) (file-error () :exists))
                :exists))
     (check (string= (read-file-string path) "fresh"))))                ; the failed OPEN changed nothing
  ;; a missing file: an error by default, NIL on request, and the error knows the pathname
  (call-with-temporary-file
   (lambda (path)
     (check (null (open path :if-does-not-exist nil)))
     (check (eq (handler-case (open path) (file-error (condition)
                                            (and (equal (namestring (file-error-pathname condition)) path) :right-file)))
                :right-file))))
  ;; the stream is closed however control leaves WITH-OPEN-FILE, and a closed stream is unusable
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "x")
     (let ((captured nil))
       (with-open-file (in path) (setf captured in) (check (open-stream-p in)))
       (check (not (open-stream-p captured)))
       (check (eq (handler-case (read-char captured) (stream-error () :closed)) :closed)))
     (let ((captured nil))
       (ignore-errors (with-open-file (in path) (setf captured in) (error "boom")))
       (check (not (open-stream-p captured))))
     (let ((captured nil))
       (block escape (with-open-file (in path) (setf captured in) (return-from escape nil)))
       (check (not (open-stream-p captured))))))
  ;; CALL-WITH-OPEN-FILE closes in the same ways, and returns the values of FUNCTION
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "xyz")
     (check (equal (multiple-value-list
                    (call-with-open-file path (lambda (in) (values (read-char in) (open-stream-p in)))))
                   '(#\x t)))
     (let ((captured nil))
       (ignore-errors (call-with-open-file path (lambda (in) (setf captured in) (error "boom"))))
       (check (not (open-stream-p captured))))
     ;; with :IF-DOES-NOT-EXIST NIL and no such file, FUNCTION is called with NIL instead
     (delete-file path)
     (check (equal (call-with-open-file path (lambda (in) (list :called-with in)) :if-does-not-exist nil)
                   '(:called-with nil)))))
  ;; What is left behind when the body fails after writing. In SBCL 2.2.9, aborting a new file
  ;; leaves no file, aborting :SUPERSEDE leaves NO FILE AT ALL (the old contents are lost), and
  ;; aborting :APPEND leaves the old contents. The function does what WITH-OPEN-FILE does.
  (call-with-temporary-file
   (lambda (path)
     (flet ((outcomes (opener)
              (list (after-failure opener path nil :supersede)
                    (progn (when (probe-file path) (delete-file path))
                           (after-failure opener path "old" :supersede))
                    (progn (when (probe-file path) (delete-file path))
                           (after-failure opener path "old" :append)))))
       (check (equal (outcomes #'standard-open-file) '(nil nil "old")))
       (check (equal (outcomes #'call-with-open-file) '(nil nil "old")))
       ;; the naive version keeps what was written before the error
       (check (equal (outcomes #'naive-call-with-open-file) '("new" "new" "oldnew")))))))
(deftest test-writing-a-file-atomically
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "old")
     ;; a writer that fails leaves the old file exactly as it was, and no temporary file
     (check (eq (handler-case (write-file-atomically path (lambda (s) (write-string "new" s) (error "boom")))
                  (error () :failed))
                :failed))
     (check (string= (read-file-string path) "old"))
     (check (null (directory (format nil "~A.tmp*" path))))
     ;; a writer that succeeds replaces it
     (write-file-atomically path (lambda (s) (write-string "new" s)))
     (check (string= (read-file-string path) "new"))
     (check (null (directory (format nil "~A.tmp*" path)))))))
(defun read-lines (pathname)
  "The lines of the UTF-8 file PATHNAME, as a list of strings."
  (call-with-open-file pathname
                       (lambda (stream)
                         (loop for line = (read-line stream nil nil)
                               while line collect line))
                       :external-format :utf-8))

(defun write-lines (lines pathname)
  "Write LINES, one per line, to the UTF-8 file PATHNAME, replacing it. Returns PATHNAME."
  (call-with-open-file pathname
                       (lambda (stream)
                         (dolist (line lines) (write-line line stream)))
                       :direction :output :if-exists :supersede :external-format :utf-8)
  pathname)

(defun map-lines (function pathname)
  "Call FUNCTION on each line of the UTF-8 file PATHNAME, closing the file however control leaves."
  (call-with-open-file pathname
                       (lambda (stream)
                         (loop for line = (read-line stream nil nil)
                               while line do (funcall function line)))
                       :external-format :utf-8))

(defmacro do-lines ((line pathname) &body body)
  "Evaluate BODY with LINE bound to each line of the file PATHNAME (evaluated once). (RETURN)
leaves the loop, and the file is closed."
  `(block nil
     (map-lines (lambda (,line) ,@body) ,pathname)))
(deftest test-reading-and-writing-lines
  (call-with-temporary-file
   (lambda (path)
     (write-lines '("alpha" "" "beta") path)
     (check (string= (read-file-string path) (format nil "alpha~%~%beta~%")))
     (check (equal (read-lines path) '("alpha" "" "beta")))
     ;; non-ASCII text survives a round trip (built with CODE-CHAR: a Lisp string has no \u escape)
     (let ((lines (list (coerce (list #\h (code-char 233) #\l #\l #\o) 'string)
                        (coerce (list (code-char 955) #\x) 'string))))
       (write-lines lines path)
       (check (equal (read-lines path) lines)))
     ;; DO-LINES: the lines in order, an early (RETURN) that closes the file, no capture
     (write-lines '("a" "b" "c" "d") path)
     (let ((seen '()))
       (do-lines (line path) (push line seen))
       (check (equal (reverse seen) '("a" "b" "c" "d"))))
     (check (equal (do-lines (line path) (when (string= line "c") (return (list :found line)))) '(:found "c")))
     (let ((stream "mine") (pathname "also mine") (seen '()))
       (do-lines (line path) (push (list line stream pathname) seen))
       (check (equal (first seen) '("d" "mine" "also mine"))))
     ;; the pathname form is evaluated once
     (let ((evaluations 0))
       (do-lines (line (progn (incf evaluations) path)) line)
       (check (= evaluations 1)))))
  ;; a missing file is a FILE-ERROR, not an empty file
  (call-with-temporary-file
   (lambda (path)
     (check (eq (handler-case (read-lines path) (file-error () :no-such-file)) :no-such-file))))
  ;; the files of random lines read back as the model says
  (check (for-all ((text #'random-text))
           (call-with-temporary-file
            (lambda (path)
              (write-file-string path text)
              (equal (mapcar #'car (model-lines text)) (read-lines path)))))))
(defun write-bytes (bytes pathname)
  "Write the vector of integers BYTES (each 0-255) to PATHNAME."
  (with-open-file (stream pathname :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
    (write-sequence bytes stream))
  pathname)

(defun read-bytes (pathname)
  "The contents of PATHNAME as a vector of (UNSIGNED-BYTE 8)."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))
(deftest test-binary-files
  (call-with-temporary-file
   (lambda (path)
     (write-bytes #(1 2 3 4 5 6 7 8 9 10) path)
     (check (equalp (read-bytes path) #(1 2 3 4 5 6 7 8 9 10)))
     ;; the result really is a vector of bytes, not a general vector that happens to hold them
     (check (typep (read-bytes path) '(vector (unsigned-byte 8))))
     ;; writing again replaces the file (:SUPERSEDE), it does not append
     (write-bytes #(9 9) path)
     (check (equalp (read-bytes path) #(9 9)))
     (write-bytes #(1 2 3 4 5 6 7 8 9 10) path)
     (with-open-file (stream path :element-type '(unsigned-byte 8))
       (check (eql (file-length stream) 10))
       (check (equal (stream-element-type stream) '(unsigned-byte 8)))
       ;; FILE-POSITION counts bytes, and can be set
       (check (eql (file-position stream) 0))
       (check (file-position stream 4))
       (check (eql (read-byte stream) 5))
       (check (eql (file-position stream) 5))
       ;; READ-SEQUENCE returns the position of the first element it did not fill
       (let ((buffer (make-array 20 :initial-element 0)))
         (check (eql (read-sequence buffer stream) 5))
         (check (equalp (subseq buffer 0 6) #(6 7 8 9 10 0))))
       ;; at the end: an error, or the value you asked for
       (check (eq (handler-case (read-byte stream) (end-of-file () :end)) :end))
       (check (eq (read-byte stream nil :none) :none)))
     ;; the same characters as bytes: UTF-8 uses two bytes for e-acute
     (write-lines (list (coerce (list #\h (code-char 233) #\l #\l #\o) 'string)) path)
     (check (equalp (read-bytes path) #(104 195 169 108 108 111 10)))
     ;; a character operation on a binary stream, and the reverse, are errors
     (check (eq (handler-case (with-open-file (s path :element-type '(unsigned-byte 8)) (read-char s))
                  (error () :wrong-kind))
                :wrong-kind))
     (check (eq (handler-case (with-output-to-string (s) (write-byte 65 s)) (error () :wrong-kind))
                :wrong-kind))))
  ;; any sequence of bytes, including none, comes back unchanged
  (check (for-all ((bytes (lambda (rng)
                            (coerce (loop repeat (random-below rng 20) collect (random-below rng 256))
                                    'vector))))
           (call-with-temporary-file
            (lambda (path)
              (write-bytes bytes path)
              (equalp (read-bytes path) bytes))
            :type "bin"))))
(defvar *ch20-target* nil
  "The stream that a synonym stream made on this variable stands for.")
(deftest test-composite-streams
  ;; BROADCAST: everything written goes to every component; with none, it is discarded
  (let ((a (make-string-output-stream)) (b (make-string-output-stream)))
    (let ((tee (make-broadcast-stream a b)))
      (write-string "ab" tee) (write-char #\c tee) (format tee "~D" 7))
    (check (string= (get-output-stream-string a) "abc7"))
    (check (string= (get-output-stream-string b) "abc7")))
  (check (string= (write-string "x" (make-broadcast-stream)) "x"))
  ;; ECHO: what is read from the input is also written to the output
  (let* ((out (make-string-output-stream))
         (echo (make-echo-stream (make-string-input-stream "abcdef") out)))
    (read-char echo) (read-char echo) (read-char echo)
    (check (string= (get-output-stream-string out) "abc")))
  ;; TWO-WAY: reads come from one stream and writes go to the other
  (let* ((out (make-string-output-stream))
         (two-way (make-two-way-stream (make-string-input-stream "in") out)))
    (write-string "out" two-way)
    (check (eql (read-char two-way) #\i))
    (check (string= (get-output-stream-string out) "out")))
  ;; SYNONYM: it stands for whatever stream the variable holds at each operation
  (let ((a (make-string-output-stream)) (b (make-string-output-stream)))
    (let ((synonym (make-synonym-stream '*ch20-target*)))
      (let ((*ch20-target* a)) (write-string "x" synonym))
      (let ((*ch20-target* b)) (write-string "y" synonym))
      (let ((*ch20-target* a)) (write-string "z" synonym)))
    (check (string= (get-output-stream-string a) "xz"))
    (check (string= (get-output-stream-string b) "y")))
  ;; CONCATENATED: a line may span two components, and the last component ends the stream
  (let ((joined (make-concatenated-stream (make-string-input-stream "a")
                                          (make-string-input-stream (format nil "b~%c")))))
    (check (equal (stream-lines joined) '(("ab" . nil) ("c" . t)))))
  ;; the model: the lines of a concatenation are the lines of the concatenated text
  (check (for-all ((pieces (lambda (rng) (loop repeat (random-below rng 4) collect (random-text rng)))))
           (equal (stream-lines (apply #'make-concatenated-stream (mapcar #'make-string-input-stream pieces)))
                  (model-lines (apply #'concatenate 'string pieces)))))
  ;; when every piece ends in a newline, the lines of the whole are the lines of the pieces in turn
  (check (for-all ((pieces (lambda (rng) (loop repeat (random-below rng 4)
                                               collect (concatenate 'string (random-text rng) (string #\Newline))))))
           (equal (stream-lines (apply #'make-concatenated-stream (mapcar #'make-string-input-stream pieces)))
                  (apply #'append (mapcar (lambda (piece) (stream-lines (make-string-input-stream piece))) pieces)))))
  ;; the model: a broadcast stream gives each component everything that was written
  (check (for-all ((pieces (lambda (rng) (loop repeat (random-below rng 5) collect (random-text rng)))))
           (let* ((a (make-string-output-stream)) (b (make-string-output-stream)) (c (make-string-output-stream))
                  (tee (make-broadcast-stream a b c))
                  (expected (apply #'concatenate 'string pieces)))
             (dolist (piece pieces) (write-string piece tee))
             (and (string= (get-output-stream-string a) expected)
                  (string= (get-output-stream-string b) expected)
                  (string= (get-output-stream-string c) expected))))))
(defun random-datum (rng depth)
  "A random Lisp datum that the printer can print readably: numbers, strings (with quotes,
backslashes and newlines), characters, symbols, keywords, lists, dotted pairs and vectors."
  (let ((kind (random-below rng (if (plusp depth) 12 8))))
    (case kind
      (0 (- (random-below rng 2001) 1000))
      (1 (* (if (zerop (random-below rng 2)) 1 -1) (expt 10 (random-below rng 25))))
      (2 (/ (- (random-below rng 2001) 1000) (1+ (random-below rng 9))))
      (3 (float (/ (- (random-below rng 2001) 1000) 8) 1.0f0))
      (4 (float (/ (- (random-below rng 2001) 1000) 8) 1.0d0))
      (5 (coerce (loop repeat (random-below rng 6)
                       collect (nth (random-below rng 6) '(#\a #\b #\Space #\" #\\ #\Newline)))
                 'string))
      (6 (nth (random-below rng 6) '(#\a #\Space #\Newline #\" #\\ #\LATIN_SMALL_LETTER_E_WITH_ACUTE)))
      (7 (nth (random-below rng 6) '(alpha beta nil t :key :other)))
      (8 (loop repeat (random-below rng 4) collect (random-datum rng (1- depth))))
      (9 (cons (random-datum rng (1- depth)) (random-datum rng (1- depth))))
      (t (coerce (loop repeat (random-below rng 4) collect (random-datum rng (1- depth))) 'vector)))))

(defun same-datum-p (a b)
  "Are A and B the same datum: numbers and characters by EQL (so a single float is not a
double), strings by their characters, vectors and conses by their parts? EQUALP would not do:
it ignores case."
  (cond ((and (stringp a) (stringp b)) (string= a b))
        ((and (consp a) (consp b)) (and (same-datum-p (car a) (car b)) (same-datum-p (cdr a) (cdr b))))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'same-datum-p a b)))
        (t (eql a b))))

(defun read-back (datum)
  "Print DATUM with PRIN1 and read it back, with the settings that make this a fair test."
  (let ((*package* (find-package :cs)) (*print-pretty* nil) (*print-readably* nil)
        (*print-circle* nil) (*read-default-float-format* 'single-float))
    (values (read-from-string (prin1-to-string datum)))))
(deftest test-printer-and-reader
  ;; PRIN1 then READ gives back the datum, for random data
  (check (for-all ((datum (lambda (rng) (random-datum rng 3))))
           (same-datum-p (read-back datum) datum)))
  ;; the generator makes every kind of datum (counted over 300 draws)
  (let ((rng (make-rng *property-seed*)) (strings 0) (floats 0) (doubles 0) (ratios 0) (lists 0) (vectors 0) (dotted 0))
    (dotimes (i 300)
      (let ((d (random-datum rng 3)))
        (typecase d
          (string (incf strings)) (single-float (incf floats)) (double-float (incf doubles))
          (ratio (incf ratios)) (cons (if (and (consp d) (cdr (last d))) (incf dotted) (incf lists)))
          (vector (incf vectors)))))
    (check (every (lambda (n) (> n 5)) (list strings floats doubles ratios lists vectors dotted))))
  ;; and it nests, for each kind of container separately (with the seed: 15 of 27 lists, 24 of 52
  ;; vectors and 7 of 18 dotted pairs have a container inside them)
  (let ((rng (make-rng *property-seed*)) (in-list 0) (in-vector 0) (in-pair 0))
    (flet ((container-p (x) (or (consp x) (and (vectorp x) (not (stringp x))))))
      (dotimes (i 300)
        (let ((d (random-datum rng 3)))
          (cond ((and (consp d) (null (cdr (last d))))
                 (when (some #'container-p d) (incf in-list)))
                ((consp d)
                 (when (container-p (car d)) (incf in-pair)))
                ((and (vectorp d) (not (stringp d)))
                 (when (some #'container-p d) (incf in-vector)))))))
    (check (> in-list 5))
    (check (> in-vector 5))
    (check (> in-pair 2)))
  ;; the comparison itself: case matters, a single float is not a double, parts are compared
  (check (and (same-datum-p "a" "a") (not (same-datum-p "a" "A"))))
  (check (not (same-datum-p 1.0f0 1.0d0)))
  (check (and (same-datum-p #(1 "x" (2 . 3)) #(1 "x" (2 . 3))) (not (same-datum-p #(1 "x") #(1 "y")))))
  (check (and (not (same-datum-p '(1 2) '(1 2 3))) (not (same-datum-p 'alpha 'beta))))
  ;; the generator makes the strings that are hard to print: with a quote, a backslash, a newline
  (let ((rng (make-rng *property-seed*)) (quote-count 0) (backslash-count 0) (newline-count 0))
    (dotimes (i 300)
      (let ((d (random-datum rng 3)))
        (when (stringp d)
          (when (find #\" d) (incf quote-count))
          (when (find #\\ d) (incf backslash-count))
          (when (find #\Newline d) (incf newline-count)))))
    (check (and (> quote-count 2) (> backslash-count 2) (> newline-count 2))))
  ;; PRIN1 escapes, PRINC does not
  (check (equal (list (write-to-string "a\"b" :escape nil) (write-to-string "a\"b" :escape t))
                (list "a\"b" "\"a\\\"b\"")))
  ;; READ-FROM-STRING returns the datum and the position after it
  (check (equal (multiple-value-list (let ((*package* (find-package :cs))) (read-from-string "alpha beta")))
                '(alpha 6)))
  (check (equal (multiple-value-list (read-from-string "a b" t nil :start 1)) (list (intern "B") 3)))
  ;; where the round trip is NOT the identity:
  ;; (1) a float printed under one default format and read under another changes type
  (check (and (string= (let ((*read-default-float-format* 'double-float)) (prin1-to-string 1.5d0)) "1.5")
              (typep (read-from-string "1.5") 'single-float)))
  ;; (2) an uninterned symbol comes back as another uninterned symbol
  (let ((g (make-symbol "X")))
    (let ((back (read-back g)))
      (check (and (string= (symbol-name back) "X") (not (eq back g)) (null (symbol-package back))))))
  ;; (3) *PRINT-READABLY* refuses what cannot be read back, in SBCL a function, a stream, a package
  (check (equal (mapcar (lambda (object)
                          (handler-case (let ((*print-readably* t)) (prin1-to-string object))
                            (print-not-readable () :refused)))
                        (list #'car (make-string-output-stream) (find-package :cl)))
                '(:refused :refused :refused)))
  ;; (4) a circular list needs *PRINT-CIRCLE* to print at all, and reads back circular
  (let* ((x (list 1 2)))
    (setf (cddr x) x)
    (let* ((text (let ((*print-circle* t)) (prin1-to-string x)))
           (back (let ((*read-eval* nil)) (read-from-string text))))
      (check (string= text "#1=(1 2 . #1#)"))
      (check (eq (cddr back) back))))
  ;; READ evaluates #. unless *READ-EVAL* is false: never read untrusted text with it true
  (check (eql (let ((*read-eval* t)) (read-from-string "#.(+ 1 2)")) 3))
  (check (eq (handler-case (let ((*read-eval* nil)) (read-from-string "#.(+ 1 2)")) (reader-error () :refused))
             :refused)))
(deftest test-end-of-file-and-stream-errors
  (let ((s (make-string-input-stream "")))
    ;; at the end of a stream READ-CHAR signals END-OF-FILE, which knows its stream...
    (check (equal (handler-case (read-char s) (end-of-file (c) (list :eof (eq (stream-error-stream c) s))))
                  '(:eof t)))
    ;; ...unless you say what to return instead
    (check (eq (read-char s nil :none) :none))
    (check (eq (read-line s nil :none) :none))
    (check (eq (peek-char nil s nil :none) :none)))
  ;; READ on text that stops in the middle of a form, or on no text at all
  (check (eq (handler-case (read-from-string "(1 2") (end-of-file () :incomplete)) :incomplete))
  (check (eq (handler-case (read-from-string "") (end-of-file () :empty)) :empty))
  (check (eq (read-from-string "" nil :nothing) :nothing))
  ;; a closed stream is a STREAM-ERROR
  (let ((s (make-string-input-stream "a")))
    (close s)
    (check (eq (handler-case (read-line s) (stream-error () :closed)) :closed))
    (check (not (open-stream-p s))))
  ;; the directions of a stream
  (check (and (input-stream-p (make-string-input-stream "")) (not (output-stream-p (make-string-input-stream "")))))
  (check (and (output-stream-p (make-string-output-stream)) (not (input-stream-p (make-string-output-stream)))))
  (check (eq (stream-element-type (make-string-input-stream "a")) 'character)))
