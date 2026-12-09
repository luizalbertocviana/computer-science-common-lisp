(in-package :cs)

;; 11.3: decimal floats for PARSE-SEXP (hook: try PARSE-DECIMAL-TOKEN before PARSE-INTEGER
;; in ATOM-FOR). The conversion is exact: a rational, rounded once by FLOAT.
(defun parse-decimal-token (token)
  "The single-float denoted by TOKEN, of the exact shape [+-]digits.digits, or NIL."
  (let* ((start (if (and (plusp (length token)) (find (char token 0) "+-")) 1 0))
         (dot (position #\. token)))
    (when (and dot
               (> dot start)
               (< (1+ dot) (length token))
               (every #'digit-char-p (subseq token start dot))
               (every #'digit-char-p (subseq token (1+ dot))))
      (let* ((integer-part (parse-integer token :start start :end dot))
             (fraction (parse-integer token :start (1+ dot)))
             (digits (- (length token) dot 1))
             (value (float (+ integer-part (/ fraction (expt 10 digits))) 1f0)))
        (if (char= (char token 0) #\-) (- value) value)))))

(defun gen-decimal-token ()
  (lambda (rng)
    (let ((int-width (1+ (random-below rng 5)))
          (frac-width (1+ (random-below rng 6))))
      (format nil "~A~V,'0D.~V,'0D"
              (nth (random-below rng 3) '("" "+" "-"))
              int-width (random-below rng (expt 10 int-width))
              frac-width (random-below rng (expt 10 frac-width))))))

;; 11.4: the alist literal, usable inside code. Only the OUTERMOST literal is quoted: a literal
;; nested inside another is read while *INSIDE-ALIST-LITERAL* is true and stays plain data.
;; (A first version quoted every level, so {:a {:b 1}} contained a (quote ...) form.)
(defvar *inside-alist-literal* nil)

(defun read-quoted-alist-literal (stream char)
  (if *inside-alist-literal*
      (read-alist-literal stream char)
      (let ((*inside-alist-literal* t))
        (list 'quote (read-alist-literal stream char)))))

(defun read-with-quoted-alist-literals (string)
  (let ((readtable (copy-readtable nil)))
    (set-macro-character #\{ #'read-quoted-alist-literal nil readtable)
    (set-macro-character #\} (get-macro-character #\) nil) nil readtable)
    (let ((*readtable* readtable))
      (read-from-string string))))

;; 11.5: size and depth
(defun sexp-size (x)
  "Nodes in X: every cons, every vector, every atom (including the NIL ending a list)."
  (cond ((consp x) (+ 1 (sexp-size (car x)) (sexp-size (cdr x))))
        ((and (vectorp x) (not (stringp x))) (+ 1 (reduce #'+ (map 'list #'sexp-size x))))
        (t 1)))

(defun sexp-depth (x)
  (cond ((consp x) (1+ (max (sexp-depth (car x)) (sexp-depth (cdr x)))))
        ((and (vectorp x) (not (stringp x)))
         (1+ (reduce #'max (map 'list #'sexp-depth x) :initial-value 0)))
        (t 0)))

;; 11.6: cycle detection by depth-first search; nodes already FINISHED are skipped, so shared
;; (non-circular) structure is visited once and the search is linear in the number of distinct nodes
(defun acyclic-p (object)
  (let ((on-path (make-hash-table :test 'eq))
        (finished (make-hash-table :test 'eq)))
    (labels ((walk (x)
               (when (or (consp x) (and (vectorp x) (not (stringp x))))
                 (cond ((gethash x finished) nil)
                       ((gethash x on-path) (return-from acyclic-p nil))
                       (t (setf (gethash x on-path) t)
                          (if (consp x)
                              (progn (walk (car x)) (walk (cdr x)))
                              (map nil #'walk x))
                          (remhash x on-path)
                          (setf (gethash x finished) t))))))
      (walk object)
      t)))

;; 11.7: a printer for the parser's subset
(defun print-sexp (object)
  (with-output-to-string (out)
    (labels ((emit (x)
               (cond ((consp x) (write-char #\( out) (emit-list x) (write-char #\) out))
                     ((null x) (write-string "NIL" out))
                     ((integerp x) (format out "~D" x))
                     ((symbolp x) (write-string (symbol-name x) out))
                     ((stringp x)
                      (write-char #\" out)
                      (loop for c across x
                            do (when (find c "\"\\") (write-char #\\ out))
                               (write-char c out))
                      (write-char #\" out))
                     (t (error "Cannot print ~S" x))))
             (emit-list (x)
               (emit (car x))
               (let ((tail (cdr x)))
                 (cond ((null tail))
                       ((consp tail) (write-char #\Space out) (emit-list tail))
                       (t (write-string " . " out) (emit tail))))))
      (emit object))))

(deftest test-solutions-ch11
  ;; 11.1
  (check (eql (read-from-string "1/2") 1/2))
  (check (eql (read-from-string "1.0e3") 1000.0))
  (check (eql (read-from-string "#xFF") 255))
  (check (string= (symbol-name (read-from-string "|a b|")) "a b"))
  (check (equal (read-from-string "'(a . (b))") '(quote (a b))))
  ;; 11.2
  (check (eq (let ((*print-base* 16)) (read-from-string (prin1-to-string 255))) (read-from-string "FF")))
  (check (eql (let ((*print-base* 16) (*print-radix* t)) (read-from-string (prin1-to-string 255))) 255))
  ;; 11.3: against the real reader on 300 random decimal tokens, and on tokens that must not match
  (let ((*property-trials* 300))
    (check (for-all ((token (gen-decimal-token)))
             (eql (parse-decimal-token token)
                  (with-standard-io-syntax (read-from-string token))))))
  (check (eql (parse-decimal-token "1.5") 1.5))
  (check (eql (parse-decimal-token "-0.0") -0.0))
  (check (eql (parse-decimal-token "+2.25") 2.25))
  (check (every #'null (mapcar #'parse-decimal-token
                               '("" "5" "1." ".5" "1.2.3" "a.b" "-" "+." "1.5x" "--1.5" "1,5"))))
  ;; 11.4: usable inside code; the form it produces evaluates to the alist
  (check (equal (read-with-quoted-alist-literals "(identity {:a 1})")
                '(identity (quote ((:a . 1))))))
  (check (equal (read-with-quoted-alist-literals "(identity {:a 1 :b {:c 2}})")
                '(identity (quote ((:a . 1) (:b . ((:c . 2))))))))        ; ONE quote, at the top
  (check (equal (eval (read-with-quoted-alist-literals "(identity {:a 1 :b {:c 2}})"))
                '((:a . 1) (:b . ((:c . 2))))))
  (check (null *inside-alist-literal*))                                    ; the binding is undone
  ;; 11.5: depth < size for every random S-expression, and exact values on small cases
  (check (= (sexp-size '(a b c)) 7))                      ; 3 conses, 3 atoms, the final NIL
  (check (= (sexp-depth '(a b c)) 3))
  (check (and (= (sexp-size 'a) 1) (= (sexp-depth 'a) 0)))
  (check (= (sexp-size #(1 2)) 3))
  (let ((*property-trials* 300))
    ;; With vectors only depth <= size holds: the property test found #(#()), where they are equal
    (check (for-all ((x (gen-sexp 3)))
             (and (>= (sexp-size x) 1) (<= (sexp-depth x) (sexp-size x)))))
    ;; Built from conses and atoms alone, the inequality is strict
    (check (for-all ((x (gen-simple-sexp 3)))
             (< (sexp-depth x) (sexp-size x)))))
  (check (= (sexp-depth #(#())) (sexp-size #(#())) 2))
  ;; 11.6
  (check (let ((*property-trials* 300)) (for-all ((x (gen-sexp 3))) (acyclic-p x))))
  (check (not (acyclic-p (let ((l (list 'a))) (setf (cdr l) l) l))))            ; cdr cycle
  (check (not (acyclic-p (let ((l (list 'a))) (setf (car l) l) l))))            ; car cycle
  (check (not (acyclic-p (let ((v (vector 1 nil))) (setf (aref v 1) v) v))))    ; through a vector
  (check (not (acyclic-p (with-standard-io-syntax (read-from-string "#1=(a b . #1#)")))))
  (check (acyclic-p (let ((x (list 1 2))) (list x x x))))                      ; sharing is not a cycle
  (check (acyclic-p (let ((x (list 'leaf)))                                    ; 2^60 paths, linear work
                      (dotimes (i 60 x) (setf x (list x x))))))
  ;; 11.7: our printer agrees with PRIN1 on the subset, and PARSE-SEXP inverts it
  (let ((*property-trials* 300))
    (check (for-all ((x (gen-simple-sexp 3)))
             (string= (print-sexp x)
                      (with-standard-io-syntax (let ((*package* (find-package :cs))) (prin1-to-string x))))))
    (check (for-all ((x (gen-simple-sexp 3)))
             (sexp-equal x (second (parse-outcome (print-sexp x)))))))
  ;; 11.8: PLAIN read-from-string interns keywords and package-qualified names PERMANENTLY
  (let ((scratch (make-package "CH11-SCRATCH" :use '(:common-lisp))))
    (unwind-protect
         (progn
           (check (null (find-symbol "ZZ-SOL8-KEYWORD" :keyword)))
           (check (null (find-symbol "ZZ-SOL8-QUALIFIED" :cs)))
           (let ((*package* scratch))
             (read-from-string ":zz-sol8-keyword")
             (read-from-string "cs::zz-sol8-qualified"))
           (check (find-symbol "ZZ-SOL8-KEYWORD" :keyword))
           (check (find-symbol "ZZ-SOL8-QUALIFIED" :cs)))
      (delete-package scratch)
      (let ((k (find-symbol "ZZ-SOL8-KEYWORD" :keyword))) (when k (unintern k :keyword)))
      (let ((q (find-symbol "ZZ-SOL8-QUALIFIED" :cs))) (when q (unintern q :cs)))))
  ;; ... and the restricted reader refuses both, leaving nothing behind
  (check (handler-case (progn (read-untrusted-data ":zz-sol8-keyword") nil) (error () t)))
  (check (handler-case (progn (read-untrusted-data "(cs::zz-sol8-qualified)") nil) (error () t)))
  (check (null (find-symbol "ZZ-SOL8-KEYWORD" :keyword)))
  (check (null (find-symbol "ZZ-SOL8-QUALIFIED" :cs))))
