(in-package :cs)

(defun sexp-equal (a b)
  "Structural equality: EQL on atoms, STRING= on strings, elementwise on conses and vectors."
  (cond ((and (consp a) (consp b))
         (and (sexp-equal (car a) (car b)) (sexp-equal (cdr a) (cdr b))))
        ((and (stringp a) (stringp b)) (string= a b))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'sexp-equal a b)))
        (t (eql a b))))

(defun round-trip (object)
  "Print OBJECT readably and read it back, under standard syntax, in package CS."
  (with-standard-io-syntax
    (let ((*package* (find-package :cs)))
      (read-from-string (prin1-to-string object)))))

(defparameter *symbol-pool*
  (list 'foo 'bar 'baz :key :other nil t
        (intern "Mixed Case" :cs) (intern "with space" :cs) (intern "1" :cs)
        (intern "a;b" :cs) (intern "" :cs) (intern "x(y)" :cs) (intern "dot." :cs))
  "Symbols that exercise the printer's escaping: case, spaces, numbers, delimiters.")

(defparameter *string-pool*
  (list "" "a" "hello world" "quote\"inside" "back\\slash" (format nil "line~%break")
        "(parens)" "; not a comment" (coerce (list #\a (code-char 252) (code-char 955)) 'string)))

(defparameter *character-pool*
  (list #\a #\Space #\Newline #\( #\" #\\ (code-char 955)))

(defparameter *float-pool*
  (list 0d0 -0d0 0f0 -0f0 1.5d0 -2.25d0 0.125f0 3f0 1d10 1d-10 1f20 (/ 1d0 3) (float 1/3 1f0)
        (expt 2d0 -1000)))

(defun gen-atom ()
  (lambda (rng)
    (flet ((pick (list) (nth (random-below rng (length list)) list)))
      (case (random-below rng 8)
        (0 (- (random-below rng 2001) 1000))
        (1 (pick (list (expt 10 30) (- (expt 2 70)) 0 1 -1)))
        (2 (/ (- (random-below rng 41) 20) 8))                   ; ratios and integers
        (3 (pick *float-pool*))
        (4 (pick *string-pool*))
        (5 (pick *character-pool*))
        (t (pick *symbol-pool*))))))

(defun gen-sexp (&optional (depth 3))
  "A generator of random S-expressions: atoms, proper lists, dotted pairs, vectors."
  (lambda (rng)
    (labels ((sexp (d)
               (if (zerop d)
                   (funcall (gen-atom) rng)
                   (case (random-below rng 6)
                     ((0 5) (funcall (gen-atom) rng))
                     ((1 2) (loop repeat (random-below rng 5) collect (sexp (1- d))))
                     (3 (cons (sexp (1- d)) (funcall (gen-atom) rng)))
                     (t (coerce (loop repeat (random-below rng 4) collect (sexp (1- d)))
                                'simple-vector))))))
      (sexp depth))))

(deftest test-sexp-equal
  (check (sexp-equal '(a (b "c") #(1 2) . d) '(a (b "c") #(1 2) . d)))
  (check (not (sexp-equal '(a b) '(a b c))))
  (check (not (sexp-equal 1 1.0)))
  (check (not (sexp-equal 0.0 -0.0)))
  (check (not (sexp-equal "ab" #(#\a #\b))))
  (check (sexp-equal "" ""))
  ;; vectors of different length are different (EVERY alone would stop at the shorter one)
  (check (not (sexp-equal #(1 2) #(1 2 3))))
  (check (not (sexp-equal #(1 2 3) #(1 2))))
  (check (sexp-equal #() #()))
  (check (not (sexp-equal #() #(1)))))

(deftest test-the-round-trip-property
  ;; 300 random S-expressions survive print then read, EVEN with pretty printing
  ;; that inserts line breaks at a narrow right margin: whitespace is not significant.
  (let ((*property-trials* 300))
    (check (for-all ((x (gen-sexp 3)))
             (sexp-equal x (round-trip x))))
    (check (for-all ((x (gen-sexp 3)))
             (sexp-equal x (with-standard-io-syntax
                             (let ((*package* (find-package :cs))
                                   (*print-pretty* t)
                                   (*print-right-margin* 20))
                               (read-from-string (prin1-to-string x))))))))
  ;; The notation is canonical on the way out: the printer chooses the shortest form
  (check (equal (with-standard-io-syntax (prin1-to-string (read-from-string "(a . (b . (c)))")))
                "(A B C)"))
  (check (equal (read-from-string "(a . (b . (c)))") '(a b c)))
  ;; and many texts read to the same object (print o read is not the identity on text)
  (check (equal (read-from-string "(  A   b ; comment
                                      c )")
                (read-from-string "(a b c)")))
  (check (equal (read-from-string "'x") '(quote x)))
  (check (equal (read-from-string "#'car") '(function car))))
(deftest test-trap-princ-is-not-readable
  ;; PRINC prints for people (no escapes). PRIN1 prints for the reader.
  (let ((string "a\"b") (symbol (intern "x y" :cs)))
    (check (string= (princ-to-string string) "a\"b"))
    (check (not (sexp-equal string (read-from-string (princ-to-string string)))))
    (check (string= (prin1-to-string string) "\"a\\\"b\""))
    (check (sexp-equal string (read-from-string (prin1-to-string string))))
    (check (not (eq symbol (read-from-string (princ-to-string symbol)))))
    (check (eq symbol (read-from-string (prin1-to-string symbol))))))

(deftest test-trap-package
  ;; A symbol printed WITHOUT a package prefix is read into whatever package is current.
  (let ((other (make-package "CH11-OTHER" :use '(:common-lisp))))
    (unwind-protect
         (let ((text (let ((*package* (find-package :cs))) (prin1-to-string 'foo))))
           (check (string= text "FOO"))
           (check (eq (let ((*package* (find-package :cs))) (read-from-string text)) 'foo))
           (check (not (eq (let ((*package* other)) (read-from-string text)) 'foo)))
           ;; Fix: print with the KEYWORD package current, so every symbol is qualified
           (let ((qualified (let ((*package* (find-package :keyword))) (prin1-to-string 'foo))))
             (check (string= qualified "CS::FOO"))
             (check (eq (let ((*package* other)) (read-from-string qualified)) 'foo))))
      (delete-package other))))

(deftest test-trap-float-format
  ;; A double-float printed under one default float format and read under another
  ;; becomes a different number of a different type.
  (let ((text (let ((*read-default-float-format* 'double-float)) (prin1-to-string 0.1d0))))
    (check (string= text "0.1"))
    (check (eql (let ((*read-default-float-format* 'double-float)) (read-from-string text)) 0.1d0))
    (check (eql (let ((*read-default-float-format* 'single-float)) (read-from-string text)) 0.1f0))
    (check (not (eql 0.1f0 0.1d0))))
  ;; Under standard syntax the exponent marker is always printed, so the text is unambiguous
  (check (string= (with-standard-io-syntax (prin1-to-string 0.1d0)) "0.1d0")))

(deftest test-trap-numeric-bases
  (check (string= (let ((*print-base* 16)) (prin1-to-string 255)) "FF"))
  (check (symbolp (read-from-string "FF")))                                ; text FF is a SYMBOL...
  (check (= (let ((*read-base* 16)) (read-from-string "FF")) 255))         ; ...unless the base matches
  (check (string= (let ((*print-base* 16) (*print-radix* t)) (prin1-to-string 255)) "#xFF"))
  (check (= (read-from-string "#xFF") 255)))

(deftest test-trap-case
  ;; Printing in lower case is harmless: the reader folds to upper case again...
  (check (eq (read-from-string (let ((*print-case* :downcase)) (prin1-to-string 'foo))) 'foo))
  (check (string= (let ((*print-case* :downcase)) (prin1-to-string 'foo)) "foo"))
  ;; ...but a mixed-case symbol needs bars, which PRIN1 supplies
  (check (string= (prin1-to-string (intern "Mixed" :cs)) "|Mixed|")))

(deftest test-trap-identity-and-sharing
  ;; Uninterned symbols: the text names no particular object, so each reading is a NEW symbol.
  (let* ((g (gensym "G")) (x (list g g)))
    (let ((y (read-from-string (let ((*print-circle* nil)) (prin1-to-string x)))))
      (check (string= (symbol-name (first y)) (symbol-name g)))
      (check (not (eq (first y) (second y)))))                  ; sharing was lost
    ;; *PRINT-CIRCLE* writes #1= labels, so sharing survives (within ONE reading)
    (let* ((text (let ((*print-circle* t)) (prin1-to-string x)))
           (y (read-from-string text)))
      (check (search "#1=" text))
      (check (eq (first y) (second y)))
      (check (not (eq (first y) g)))))
  ;; Circular structure needs *PRINT-CIRCLE* too, and comes back circular
  (let ((cycle (list 1 2)))
    (setf (cddr cycle) cycle)
    (let ((y (read-from-string (let ((*print-circle* t)) (prin1-to-string cycle)))))
      (check (eq (cddr y) y))
      (check (equal (list (first y) (second y) (third y)) '(1 2 1))))))

(defclass unreadable-demo () ()
  (:documentation "An object with no readable printed representation."))

(deftest test-trap-unreadable-objects
  ;; With *PRINT-READABLY* the printer refuses objects that cannot be read back. The value of
  ;; the printing call is RETURNED, never discarded: the compiler knows PRIN1-TO-STRING has no
  ;; side effects and DELETES a call whose result is unused, so the error would never happen.
  (flet ((refused-p (object)
           (eq :refused (handler-case (let ((*print-readably* t)) (prin1-to-string object))
                          (print-not-readable () :refused)))))
    (check (refused-p #'car))
    (check (refused-p (make-instance 'unreadable-demo)))
    (check (refused-p *standard-output*))
    (check (not (refused-p 42))))
  ;; Without it, the output is a text no reader can accept
  (check (search "#<" (prin1-to-string #'car)))
  (check (handler-case (progn (read-from-string "#<FUNCTION CAR>") nil) (error () t)))
  ;; IMPLEMENTATION-SPECIFIC (observed on SBCL 2.2.9): a hash table is printed readably as
  ;; #.(MAKE-HASH-TABLE), an extension that only reads back when *READ-EVAL* is true, which
  ;; is exactly the setting the untrusted reader of the next section turns off.
  (let ((text (let ((*print-readably* t)) (prin1-to-string (make-hash-table)))))
    (check (search "#." text))
    (check (hash-table-p (let ((*read-eval* t)) (read-from-string text))))
    (check (handler-case (let ((*read-eval* nil)) (read-from-string text) nil) (error () t)))))
(defvar *untrusted-max-length* 100000 "Longest input text accepted, in characters.")
(defvar *untrusted-node-budget* 100000 "Most conses, atoms and vector elements visited.")
(defvar *untrusted-max-depth* 200 "Deepest nesting accepted.")
(defvar *untrusted-max-vector-length* 1000 "Largest numeric argument of #( and #*.")

(defun make-untrusted-readtable ()
  "A copy of the STANDARD readtable that refuses package markers (colons) and #S, and caps the
numeric argument of #( and #* so that the reader cannot be made to allocate on demand."
  (let ((readtable (copy-readtable nil)))
    ;; A TERMINATING macro character ends a token even in the middle of one, so a:b and a::b
    ;; stop at the colon, and a leading colon (a keyword) is refused as well.
    (set-macro-character #\: (lambda (stream char)
                               (declare (ignore stream char))
                               (error "Package markers (colons) are not allowed in untrusted input"))
                         nil readtable)
    (set-dispatch-macro-character #\# #\S
                                  (lambda (stream sub-char argument)
                                    (declare (ignore stream sub-char argument))
                                    (error "#S is not allowed in untrusted input"))
                                  readtable)
    (dolist (sub-char '(#\( #\*))
      (let ((original (get-dispatch-macro-character #\# sub-char readtable))
            (sub-char sub-char))
        (set-dispatch-macro-character
         #\# sub-char
         (lambda (stream sub argument)
           (when (and argument (> argument *untrusted-max-vector-length*))
             (error "The numeric argument ~D of #~A exceeds the limit of ~D"
                    argument sub-char *untrusted-max-vector-length*))
           (funcall original stream sub argument))
         readtable)))
    readtable))

(defmacro with-untrusted-reader ((package-variable) &body body)
  "Run BODY with standard syntax, the restricted readtable, *READ-EVAL* off, and *PACKAGE* bound
to a fresh scratch package (also bound to PACKAGE-VARIABLE) that is DELETED afterwards, even if
BODY exits by error."
  `(let ((,package-variable
           (make-package (symbol-name (gensym "UNTRUSTED")) :use '(:common-lisp))))
     (declare (ignorable ,package-variable))
     (unwind-protect
          (with-standard-io-syntax
            (let ((*read-eval* nil)
                  (*readtable* (make-untrusted-readtable))
                  (*package* ,package-variable))
              ,@body))
       (delete-package ,package-variable))))

(defun sanitize-data (object &key (budget *untrusted-node-budget*) (max-depth *untrusted-max-depth*))
  "A copy of OBJECT in which every symbol except NIL and T is replaced by its name, a string.
Signals an error if more than BUDGET nodes are visited (circular or exponentially shared
structure) or the nesting exceeds MAX-DEPTH, or if OBJECT contains anything but conses,
simple vectors, numbers, characters, strings and symbols."
  (let ((visited 0))
    (labels ((tick ()
               (when (> (incf visited) budget)
                 (error "Untrusted data exceeds the node budget: circular or enormous")))
             (walk (x depth)
               (tick)
               (when (> depth max-depth)
                 (error "Untrusted data nests deeper than ~D" max-depth))
               (cond ((consp x)
                      (let ((items '()) (tail x))
                        (loop while (consp tail)
                              do (push (walk (car tail) (1+ depth)) items)
                                 (setf tail (cdr tail))
                                 (tick))
                        (nreconc items (if (null tail) nil (walk tail (1+ depth))))))
                     ((null x) nil)
                     ((eq x t) t)
                     ((symbolp x) (symbol-name x))
                     ((stringp x) (copy-seq x))
                     ((or (numberp x) (characterp x)) x)
                     ((simple-vector-p x)
                      (map 'simple-vector (lambda (e) (walk e (1+ depth))) x))
                     (t (error "Unsupported datum in untrusted input: ~S" x)))))
      (walk object 0))))

(defun read-untrusted-data (string &key (max-length *untrusted-max-length*))
  "Read EXACTLY ONE S-expression from STRING as plain data. Symbols other than NIL and T come
back as strings. No code is run, no symbol is interned in a lasting package, no large object is
allocated on request, and the size is bounded."
  (when (> (length string) max-length)
    (error "Input of ~D characters exceeds the limit of ~D" (length string) max-length))
  (with-untrusted-reader (scratch)
    (multiple-value-bind (object end) (read-from-string string)
      (let ((marker (list :end)))
        (unless (eq marker (read-from-string string nil marker :start end))
          (error "Untrusted input contains more than one form")))
      (sanitize-data object))))

(defun scratch-packages-p ()
  "True if any scratch package left by WITH-UNTRUSTED-READER still exists."
  (some (lambda (p) (let ((name (package-name p)))
                      (and (>= (length name) 9) (string= "UNTRUSTED" name :end2 9))))
        (list-all-packages)))

(deftest test-reading-untrusted-input
  ;; Ordinary data comes through as plain data
  (check (equal (read-untrusted-data "(1 2.5 \"s\" (nested foo) . bar)")
                '(1 2.5 "s" ("NESTED" "FOO") . "BAR")))
  (check (equalp (read-untrusted-data "#(1 foo \"x\")") #(1 "FOO" "x")))
  (check (equal (read-untrusted-data "(t nil car)") '(t nil "CAR")))
  (check (null (read-untrusted-data "()")))
  (check (equal (read-untrusted-data "  (a ; comment
                                         b)  ") '("A" "B")))
  (check (equal (read-untrusted-data "(#:uninterned 1)") '("UNINTERNED" 1)))
  (check (equal (read-untrusted-data "\"a:b\"") "a:b"))               ; colons inside strings are fine
  ;; (1) #. is refused, and the form is NOT evaluated
  (check (handler-case (progn (read-untrusted-data "#.(setf cs::*untrusted-max-depth* 1)") nil)
           (error () t)))
  (check (= *untrusted-max-depth* 200))
  ;; (2) Interning: plain symbols vanish with the scratch package ...
  (read-untrusted-data "(zz-unique-leak-symbol-11 1)")
  (check (null (find-symbol "ZZ-UNIQUE-LEAK-SYMBOL-11" :cs)))
  (check (not (scratch-packages-p)))
  ;; ... and keywords and package-qualified names are REFUSED before anything is interned.
  ;; (An earlier version of this reader let both through; see the Verification Record.)
  (check (handler-case (progn (read-untrusted-data "(:zz-keyword-leak 1)") nil) (error () t)))
  (check (null (find-symbol "ZZ-KEYWORD-LEAK" :keyword)))
  (check (handler-case (progn (read-untrusted-data "(cs::zz-qualified-leak 1)") nil) (error () t)))
  (check (handler-case (progn (read-untrusted-data "(a cs:zz-qualified-leak)") nil) (error () t)))
  (check (null (find-symbol "ZZ-QUALIFIED-LEAK" :cs)))
  (check (handler-case (progn (read-untrusted-data "zz:b") nil) (error () t)))   ; trailing colon form
  (check (not (scratch-packages-p)))
  ;; ... even when reading FAILS part-way
  (check (handler-case (read-untrusted-data "(unterminated zz-unique-leak-symbol-12") (error () t)))
  (check (null (find-symbol "ZZ-UNIQUE-LEAK-SYMBOL-12" :cs)))
  (check (not (scratch-packages-p)))
  ;; The caller's reader state is untouched
  (check *read-eval*)
  (check (null (get-macro-character #\:)))                            ; the standard colon is not a macro
  ;; (3) Circular structure and sharing bombs are rejected, not walked forever
  (check (handler-case (progn (read-untrusted-data "#1=(a . #1#)") nil) (error () t)))      ; cdr cycle
  (check (handler-case (progn (read-untrusted-data "#1=(a #1#)") nil) (error () t)))        ; car cycle
  (check (handler-case
             (progn (read-untrusted-data
                     (format nil "(#0=(a a) ~{#~D=(#~D# #~D#)~^ ~})"
                             (loop for k from 1 to 24
                                   append (list k (1- k) (1- k)))))
                    nil)
           (error () t)))                                                     ; 2^24 leaves
  ;; (4) Allocation on request: refused BEFORE the vector is built
  (check (search "numeric argument"
                 (handler-case (read-untrusted-data "#1000000000(0)") (error (e) (princ-to-string e)))))
  (check (search "numeric argument"
                 (handler-case (read-untrusted-data "#1000000000*1") (error (e) (princ-to-string e)))))
  (check (equalp (read-untrusted-data "#3(a)") #("A" "A" "A")))     ; small arguments are fine
  (check (equalp (read-untrusted-data "#()") #()))
  ;; (5) Constructor syntax
  ;; (the message must be OUR refusal: the standard #S also fails on an unknown structure
  ;; name, with a message that happens to quote the text "#S")
  (check (search "not allowed in untrusted input"
                 (handler-case (read-untrusted-data "#S(foo)") (error (e) (princ-to-string e)))))
  (check (search "not allowed in untrusted input"
                 (handler-case (read-untrusted-data "(a #s(foo 1))") (error (e) (princ-to-string e)))))
  ;; Length, nesting and form-count limits
  (check (handler-case (progn (read-untrusted-data (make-string 100001 :initial-element #\a)) nil)
           (error () t)))
  (check (handler-case
             (progn (read-untrusted-data (concatenate 'string
                                                      (make-string 300 :initial-element #\()
                                                      (make-string 300 :initial-element #\))))
                    nil)
           (error () t)))
  (check (equal (read-untrusted-data "(((a)))") '((("A")))))
  (check (handler-case (progn (read-untrusted-data "a b") nil) (error () t)))      ; two forms
  (check (handler-case (progn (read-untrusted-data "") nil) (error () t)))
  ;; Unsupported objects (here, a pathname from #P syntax) are refused
  (check (handler-case (progn (read-untrusted-data "#P\"/etc/passwd\"") nil) (error () t))))
(defun read-alist-literal (stream char)
  "Reader macro function for {key value key value ...}: returns ((key . value) ...)."
  (declare (ignore char))
  (let ((items (read-delimited-list #\} stream t)))
    (unless (evenp (length items))
      (error "Odd number of items in an alist literal: ~S" items))
    (loop for (key value) on items by #'cddr
          collect (cons key value))))

(defun make-alist-readtable ()
  "A copy of the STANDARD readtable in which { introduces an alist literal."
  (let ((readtable (copy-readtable nil)))
    (set-macro-character #\{ #'read-alist-literal nil readtable)
    ;; } must end a token and signal an error if it appears alone, exactly like )
    (set-macro-character #\} (get-macro-character #\) nil) nil readtable)
    readtable))

(defun read-with-alist-literals (string)
  (let ((*readtable* (make-alist-readtable)))
    (read-from-string string)))

(deftest test-a-local-readtable
  (check (equal (read-with-alist-literals "{:a 1 :b 2}") '((:a . 1) (:b . 2))))
  (check (null (read-with-alist-literals "{}")))
  (check (equal (read-with-alist-literals "{:a {:b 1} :c (1 2)}") '((:a . ((:b . 1))) (:c . (1 2)))))
  (check (equal (read-with-alist-literals "(x {:k 1} y)") '(x ((:k . 1)) y)))
  (check (handler-case (progn (read-with-alist-literals "{:a 1 :b}") nil) (error () t)))
  (check (handler-case (progn (read-with-alist-literals "}") nil) (error () t)))
  ;; The standard readtable is untouched: { is an ordinary constituent character there
  (check (null (get-macro-character #\{ nil)))
  (let ((symbol (read-from-string "{a")))
    (check (symbolp symbol))
    (check (string= (symbol-name symbol) "{A")))
  (check (null (get-macro-character #\{)))                          ; the CURRENT readtable too
  ;; Printing is not the inverse: the printer knows nothing of the literal
  (check (string= (let ((*print-pretty* nil)) (prin1-to-string (read-with-alist-literals "{:a 1}")))
                  "((:A . 1))")))
(define-condition sexp-syntax-error (error)
  ((position :initarg :position :reader sexp-error-position)
   (reason :initarg :reason :reader sexp-error-reason))
  (:report (lambda (condition stream)
             (format stream "S-expression syntax error at character ~D: ~A"
                     (sexp-error-position condition) (sexp-error-reason condition)))))

(defun parse-sexp (string &key (package *package*))
  "Parse exactly one S-expression from STRING in the subset of section 11.4: integers, symbols
(case-folded to upper case and interned in PACKAGE), strings, lists, dotted pairs, 'x, and
; comments. Signals SEXP-SYNTAX-ERROR on anything else, including trailing input."
  (let ((i 0) (n (length string)))
    (labels ((fail (reason) (error 'sexp-syntax-error :position i :reason reason))
             (whitespace-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
             (delimiter-p (c) (or (whitespace-p c) (member c '(#\( #\) #\" #\; #\'))))
             (skip ()
               (loop while (< i n)
                     do (let ((c (char string i)))
                          (cond ((whitespace-p c) (incf i))
                                ((char= c #\;)
                                 (loop while (and (< i n) (char/= (char string i) #\Newline))
                                       do (incf i)))
                                (t (return))))))
             (token ()
               (let ((start i))
                 (loop while (and (< i n) (not (delimiter-p (char string i)))) do (incf i))
                 (subseq string start i)))
             (atom-for (token)
               (when (or (char= (char token 0) #\#) (find #\| token) (find #\\ token))
                 (fail (format nil "unsupported syntax in token ~S" token)))
               (handler-case (parse-integer token)
                 (error () (intern (string-upcase token) package))))
             (read-string ()
               (incf i)                                   ; the opening quote
               (let ((out (make-string-output-stream)))
                 (loop
                   (when (>= i n) (fail "unterminated string"))
                   (let ((c (char string i)))
                     (incf i)
                     (cond ((char= c #\") (return (get-output-stream-string out)))
                           ((char= c #\\)
                            (when (>= i n) (fail "unterminated string"))
                            (write-char (char string i) out)
                            (incf i))
                           (t (write-char c out)))))))
             (dot-here-p ()
               (and (< i n) (char= (char string i) #\.)
                    (or (= (1+ i) n) (delimiter-p (char string (1+ i))))))
             (read-list ()
               (incf i)                                   ; the opening paren
               (let ((items '()))
                 (loop
                   (skip)
                   (when (>= i n) (fail "unterminated list"))
                   (cond ((char= (char string i) #\))
                          (incf i)
                          (return (nreverse items)))
                         ((dot-here-p)
                          (when (null items) (fail "a dot needs a form before it"))
                          (incf i)
                          (let ((tail (read-form)))
                            (skip)
                            (unless (and (< i n) (char= (char string i) #\)))
                              (fail "expected ) after the form following a dot"))
                            (incf i)
                            (return (nreconc items tail))))
                         (t (push (read-form) items))))))
             (read-form ()
               (skip)
               (when (>= i n) (fail "unexpected end of input"))
               (let ((c (char string i)))
                 (cond ((char= c #\() (read-list))
                       ((char= c #\)) (fail "unexpected )"))
                       ((char= c #\') (incf i) (list 'quote (read-form)))
                       ((char= c #\") (read-string))
                       (t (atom-for (token)))))))
      (let ((form (read-form)))
        (skip)
        (when (< i n) (fail "unexpected input after the first form"))
        form))))

(defun gen-simple-sexp (&optional (depth 3))
  "A generator of S-expressions within the parser's subset."
  (let ((symbols '(foo bar-baz a1 x* +op 1+ nil t))
        (strings (list "" "a" "hello world" "quote\"inside" "back\\slash" "(parens)")))
    (lambda (rng)
      (labels ((pick (list) (nth (random-below rng (length list)) list))
               (atom* ()
                 (case (random-below rng 3)
                   (0 (- (random-below rng 201) 100))
                   (1 (pick symbols))
                   (t (pick strings))))
               (sexp (d)
                 (if (zerop d)
                     (atom*)
                     (case (random-below rng 5)
                       (0 (atom*))
                       ((1 2) (loop repeat (random-below rng 5) collect (sexp (1- d))))
                       (3 (list 'quote (sexp (1- d))))
                       (t (cons (sexp (1- d)) (let ((tail (atom*))) tail)))))))
        (sexp depth)))))

(defun parse-outcome (string)
  "(:value x) or (:error position) for PARSE-SEXP on STRING, in package CS."
  (handler-case (list :value (parse-sexp string :package (find-package :cs)))
    (sexp-syntax-error (condition) (list :error (sexp-error-position condition)))))

(deftest test-our-reader-against-the-real-one
  ;; Hand-written inputs: whitespace, comments, quote, dotted pairs, escapes
  (dolist (text '("42" "-7" "+5" "foo" "FOO" "(a b c)" "(a . b)" "(a . (b . (c)))" "()" "( )"
                  "'x" "''x" "'(a b)" "(a 'b)" "\"hello\"" "\"a\\\"b\"" "\"back\\\\slash\""
                  "  (a   b ; a comment
                        c)  " "; leading comment
                        (x)" "(1+ x*)" "(a (b (c (d))))" "(a . ())" "(a .b)" "(a . .b)"))
    (let ((ours (parse-outcome text))
          (theirs (with-standard-io-syntax (let ((*package* (find-package :cs)))
                                             (read-from-string text)))))
      (check (eq (first ours) :value))
      (check (sexp-equal (second ours) theirs))))
  ;; Random inputs: print with the real printer, parse with ours, compare with the original
  (let ((*property-trials* 300))
    (check (for-all ((x (gen-simple-sexp 3)))
             (let ((text (with-standard-io-syntax
                           (let ((*package* (find-package :cs))) (prin1-to-string x)))))
               (sexp-equal x (second (parse-outcome text))))))
    ;; ... and with pretty printing, which adds newlines and indentation
    (check (for-all ((x (gen-simple-sexp 3)))
             (let ((text (with-standard-io-syntax
                           (let ((*package* (find-package :cs))
                                 (*print-pretty* t) (*print-right-margin* 15))
                             (prin1-to-string x)))))
               (sexp-equal x (second (parse-outcome text))))))))

(deftest test-our-reader-errors
  ;; Each malformed input is rejected with the character position where it went wrong
  (check (equal (parse-outcome "") '(:error 0)))
  (check (equal (parse-outcome "(a b") '(:error 4)))
  (check (equal (parse-outcome ")") '(:error 0)))
  (check (equal (parse-outcome "(a . )") '(:error 5)))
  (check (equal (parse-outcome "(. a)") '(:error 1)))
  (check (equal (parse-outcome "(a . b c)") '(:error 7)))
  (check (equal (parse-outcome "\"abc") '(:error 4)))
  (check (equal (parse-outcome "a b") '(:error 2)))
  (check (equal (parse-outcome "'") '(:error 1)))
  (check (eq (first (parse-outcome "#x10")) :error))                     ; unsupported syntax
  (check (eq (first (parse-outcome "|a b|")) :error))
  (check (eq (first (parse-outcome "a\\ b")) :error))
  ;; The real reader ALSO rejects the unbalanced ones (it signals END-OF-FILE or READER-ERROR)
  (dolist (text '("(a b" ")" "(a . )" "\"abc" "'"))
    (check (handler-case (progn (read-from-string text) nil) (error () t))))
  ;; The condition carries data, not just a message
  (let ((condition (handler-case (parse-sexp "(a b") (sexp-syntax-error (c) c))))
    (check (= (sexp-error-position condition) 4))
    (check (search "unterminated" (sexp-error-reason condition)))
    (check (search "character 4" (princ-to-string condition)))))
(defun read-all-forms (string)
  "Every form in STRING, read with the standard reader, in order."
  (with-standard-io-syntax
    (let ((*package* (find-package :cs)) (*read-eval* nil) (end (list :end)))
      (with-input-from-string (stream string)
        (loop for form = (read stream nil end)
              until (eq form end)
              collect form)))))

(deftest test-reading-many-forms
  (check (equal (read-all-forms "(a) b ; comment
                                  \"c\" 42") '((a) b "c" 42)))
  (check (null (read-all-forms "")))
  (check (null (read-all-forms "; only a comment")))
  ;; the second value of READ-FROM-STRING is the position where reading stopped
  (multiple-value-bind (form position) (read-from-string "(a b) (c d)")
    (check (equal form '(a b)))
    ;; Whether the single whitespace character after the form is consumed is up to the
    ;; implementation: SBCL reports 6, an implementation that leaves it would report 5.
    (check (<= 5 position 6))
    (check (equal (read-from-string "(a b) (c d)" t nil :start position) '(c d))))
  ;; The standard reader reads only the FIRST form; PARSE-SEXP insists on exactly one
  (check (equal (read-from-string "a b") 'a))
  (check (eq (first (parse-outcome "a b")) :error))
  ;; End of input is an error unless you ask for a value instead
  (check (handler-case (progn (read-from-string "") nil) (end-of-file () t)))
  (check (eq (read-from-string "" nil :nothing) :nothing))
  ;; Whitespace handling: READ-PRESERVING-WHITESPACE leaves the delimiter in the stream
  (with-input-from-string (stream "abc def")
    (check (eq (read-preserving-whitespace stream) 'abc))
    (check (eql (read-char stream) #\Space))))
