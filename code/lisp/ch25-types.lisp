(in-package :cs)

(defun bound<= (a b)
  "Order on integers extended with :-INF and :+INF."
  (cond ((eq a :-inf) t)
        ((eq b :+inf) t)
        ((eq a :+inf) nil)
        ((eq b :-inf) nil)
        (t (<= a b))))

(defun bound< (a b) (and (bound<= a b) (not (bound<= b a))))
(defun bound-max (a b) (if (bound<= a b) b a))
(defun bound-successor (b) (if (integerp b) (1+ b) b))
(defun bound-predecessor (b) (if (integerp b) (1- b) b))

(defparameter *all-integers* '((:-inf . :+inf)))

(defun normalize-intervals (intervals)
  "The canonical list for the union of INTERVALS: no empty interval, sorted, with overlapping
or adjacent ones merged. The argument is not modified (SORT works on a copy)."
  (let ((sorted (sort (remove-if-not (lambda (i) (bound<= (car i) (cdr i))) intervals)
                      #'bound< :key #'car))
        (result '()))
    (dolist (interval sorted (nreverse result))
      (let ((previous (first result)))
        (if (and previous (bound<= (car interval) (bound-successor (cdr previous))))
            (setf (cdr previous) (bound-max (cdr previous) (cdr interval)))
            (push (cons (car interval) (cdr interval)) result))))))

(defun complement-intervals (intervals)
  "The integers not in INTERVALS, which must be canonical."
  (let ((result '())
        (next :-inf))
    (dolist (interval intervals)
      (when (bound< next (car interval))
        (push (cons next (bound-predecessor (car interval))) result))
      (setf next (bound-successor (cdr interval))))
    (unless (and intervals (eq (cdr (car (last intervals))) :+inf))
      (push (cons next :+inf) result))
    (nreverse result)))

(defun union-intervals (a b)
  (normalize-intervals (append a b)))

(defun intersect-intervals (a b)
  (complement-intervals
   (union-intervals (complement-intervals a) (complement-intervals b))))

(defun interval-member-p (n intervals)
  (and (some (lambda (i) (and (bound<= (car i) n) (bound<= n (cdr i)))) intervals) t))

(defun spec-bound (x default)
  (if (or (null x) (eq x '*)) default x))

(defun type-intervals (spec)
  "The canonical intervals of the integers in the type SPEC, in the fragment described above."
  (cond ((eq spec 'integer) *all-integers*)
        ((eq spec 't) *all-integers*)
        ((eq spec 'bit) (list (cons 0 1)))
        ((eq spec 'unsigned-byte) (list (cons 0 :+inf)))
        ((null spec) '())
        ((atom spec) (error "TYPE-INTERVALS: unknown type ~S" spec))
        (t (destructuring-bind (operator &rest arguments) spec
             (ecase operator
               (integer (normalize-intervals
                         (list (cons (spec-bound (first arguments) :-inf)
                                     (spec-bound (second arguments) :+inf)))))
               (mod (normalize-intervals (list (cons 0 (1- (first arguments))))))
               (member (normalize-intervals
                        (loop for x in arguments when (integerp x) collect (cons x x))))
               (eql (type-intervals `(member ,(first arguments))))
               (or (reduce #'union-intervals (mapcar #'type-intervals arguments)
                           :initial-value '()))
               (and (reduce #'intersect-intervals (mapcar #'type-intervals arguments)
                            :initial-value *all-integers*))
               (not (complement-intervals (type-intervals (first arguments)))))))))

(defun integer-type-subtype-p (a b)
  "A is a subtype of B: A and not B is empty (Section 25.5)."
  (null (type-intervals `(and ,a (not ,b)))))

(defun integer-types-equivalent-p (a b)
  (equal (type-intervals a) (type-intervals b)))
(defun gen-integer-type-spec (&optional (depth 3))
  "A random type specifier of the fragment: ranges, MEMBER, BIT, MOD, combined by OR, AND, NOT."
  (labels ((leaf (rng)
             (let ((lo (- (random-below rng 13) 6))
                   (width (random-below rng 8)))
               (ecase (random-below rng 7)
                 (0 `(integer ,lo ,(+ lo width)))
                 (1 `(integer * ,(+ lo width)))
                 (2 `(integer ,lo *))
                 (3 `(member ,lo ,(+ lo width) ,(- lo)))
                 (4 'bit)
                 (5 `(mod ,(1+ width)))
                 (6 `(eql ,lo)))))
           (spec (rng depth)
             (if (or (zerop depth) (zerop (random-below rng 3)))
                 (leaf rng)
                 (ecase (random-below rng 3)
                   (0 `(or ,(spec rng (1- depth)) ,(spec rng (1- depth))))
                   (1 `(and ,(spec rng (1- depth)) ,(spec rng (1- depth))))
                   (2 `(not ,(spec rng (1- depth))))))))
    (lambda (rng) (spec rng depth))))

(defun integer-only (spec) `(and integer ,spec))

(defun gen-type-pair ()
  "Two specifiers; one time in three the second is a rewriting of the first that means the same."
  (let ((generator (gen-integer-type-spec)))
    (lambda (rng)
      (let ((a (funcall generator rng)))
        (list a
              (case (random-below rng 3)
                (0 `(not (not ,a)))
                (1 `(not (or (not ,a) (not ,a))))
                (t (funcall generator rng))))))))

(deftest test-25-interval-operations
  (check (equal (normalize-intervals '((5 . 7) (1 . 3) (4 . 4))) '((1 . 7))))
  (check (equal (normalize-intervals '((1 . 2) (5 . 6))) '((1 . 2) (5 . 6))))
  (check (null (normalize-intervals '((3 . 1)))))
  (check (equal (normalize-intervals '((:-inf . 2) (0 . :+inf))) *all-integers*))
  (check (equal (complement-intervals '((1 . 3))) '((:-inf . 0) (4 . :+inf))))
  (check (equal (complement-intervals '()) *all-integers*))
  (check (null (complement-intervals *all-integers*)))
  (check (equal (complement-intervals '((:-inf . 2) (5 . :+inf))) '((3 . 4))))
  (check (equal (intersect-intervals '((1 . 5)) '((3 . 9))) '((3 . 5))))
  ;; the atoms and the forms the random generator does not produce
  (check (equal (type-intervals 'unsigned-byte) '((0 . :+inf))))
  (check (equal (type-intervals 'integer) *all-integers*))
  (check (equal (type-intervals 't) *all-integers*))
  (check (null (type-intervals nil)))
  (check (equal (type-intervals '(integer)) *all-integers*))
  (check (equal (type-intervals '(eql 4)) '((4 . 4))))
  (check (equal (type-intervals '(mod 3)) '((0 . 2))))
  (check (equal (type-intervals '(member 1 :a 2.5 3)) '((1 . 1) (3 . 3))))   ; only integers count
  (check (equal (type-intervals '(not (member 1 :a))) '((:-inf . 0) (2 . :+inf))))
  (check (signals error (type-intervals 'string)))
  (check (null (intersect-intervals '((1 . 2)) '((4 . 5)))))
  (let ((input (list (cons 5 7) (cons 1 3))))
    (normalize-intervals input)
    (check (equal input '((5 . 7) (1 . 3)))))              ; the argument is not modified
  (check (for-all ((spec (gen-integer-type-spec)))
           (let ((intervals (type-intervals spec)))
             (equal (complement-intervals (complement-intervals intervals)) intervals)))))

(deftest test-25-model-agrees-with-the-language
  ;; membership: the intervals contain exactly the integers that TYPEP accepts
  (check (for-all ((spec (gen-integer-type-spec)))
           (let ((intervals (type-intervals spec))
                 (wrapped (integer-only spec)))
             (loop for n from -12 to 12
                   always (eq (interval-member-p n intervals) (and (typep n wrapped) t))))))
  ;; inclusion: SUBTYPEP answers, with certainty, what the model computes
  (check (for-all ((pair (gen-type-pair)))
           (destructuring-bind (a b) pair
             (multiple-value-bind (answer certain)
                 (subtypep (integer-only a) (integer-only b))
               (and certain
                    (eq (and answer t) (integer-type-subtype-p a b)))))))
  ;; equivalence: equal canonical lists exactly when the types are subtypes of each other
  (check (for-all ((pair (gen-type-pair)))
           (destructuring-bind (a b) pair
             (eq (integer-types-equivalent-p a b)
                 (and (subtypep (integer-only a) (integer-only b))
                      (subtypep (integer-only b) (integer-only a))
                      t)))))
  ;; the pairs are not all alike
  (flet ((count-of (predicate) (coverage-count (gen-type-pair) predicate :trials 300)))
    (check (> (count-of (lambda (p) (integer-types-equivalent-p (first p) (second p)))) 60))
    (check (> (count-of (lambda (p) (and (integer-type-subtype-p (first p) (second p))
                                         (not (integer-types-equivalent-p (first p) (second p)))))) 15))
    (check (> (count-of (lambda (p) (not (integer-type-subtype-p (first p) (second p))))) 60))
    (check (> (count-of (lambda (p) (null (type-intervals (first p))))) 5)))
  ;; every construct of the fragment occurs in the random types
  (dolist (word '(member eql mod bit * or and not))
    (check (> (coverage-count (gen-integer-type-spec)
                              (lambda (spec) (plusp (count-in-tree word spec)))
                              :trials 300)
              30))))
(defun subtype-answer (a b)
  "The two values of (SUBTYPEP A B) as a list."
  (multiple-value-list (subtypep a b)))

(deftest test-25-subtypep-answers
  (check (equal (subtype-answer '(integer 1 5) '(integer 0 10)) '(t t)))
  (check (equal (subtype-answer 'integer 'fixnum) '(nil t)))              ; a certain NO
  (check (equal (subtype-answer '(satisfies evenp) 'integer) '(nil nil))) ; "cannot tell"
  (check (equal (subtype-answer 'list '(or cons null)) '(t t)))
  (check (equal (subtype-answer '(and integer (not fixnum)) 'bignum) '(t t)))
  (check (equal (subtype-answer nil 'fixnum) '(t t)))                     ; the empty type
  (check (equal (subtype-answer 'fixnum t) '(t t)))
  (check (equal (subtype-answer '(and) t) '(t t)))                        ; (AND) is T
  (check (equal (subtype-answer '(or) nil) '(t t)))                       ; (OR) is NIL
  (check (equal (subtype-answer '(member 1 2) '(integer 0 5)) '(t t)))
  (check (equal (subtype-answer '(eql 5) '(integer 5 5)) '(t t)))
  (check (equal (subtype-answer '(cons integer) '(cons number)) '(t t)))
  (check (equal (subtype-answer 'keyword 'symbol) '(t t)))
  (check (equal (subtype-answer 'null 'list) '(t t)))
  (check (equal (subtype-answer 'boolean '(member t nil)) '(t t)))
  (check (equal (subtype-answer '(integer 0 10) '(not (integer 11 *))) '(t t)))
  ;; SBCL recognizes some predicates (this is an observation, not a promise of the standard)
  #+sbcl (check (equal (subtype-answer 'integer '(satisfies integerp)) '(t t)))
  ;; a MEMBER compares with EQL: 5 and 5.0 are different objects, and so are 0.0 and -0.0
  (check (typep 5 '(eql 5)))
  (check (not (typep 5.0 '(member 5))))
  (check (not (typep -0.0 '(member 0.0))))
  ;; a type is also a type of nothing at all, and of everything
  (check (not (typep 1 nil)))
  (check (typep 1 '(and)))
  (check (typep nil 'boolean))
  (check (and (typep nil 'list) (typep nil 'symbol) (typep nil 'atom))))
(deftest test-25-type-of-is-not-a-test
  (dolist (object (list 1 10 1000 1.5 1.5d0 "a" nil 'a :k #\a '(1) #(1) 1/2))
    (check (typep object (type-of object)))
    (check (typep object t)))
  #+sbcl (check (not (eq (type-of 10) 'fixnum)))
  #+sbcl (check (eq (type-of 1) 'bit))
  (check (subtypep (type-of 10) 'integer)))
(deftype ch25-small (&optional (limit 10))
  "Integers from 0 to LIMIT."
  `(integer 0 ,limit))

(defun list-of-integers-p (object)
  (and (listp object) (every #'integerp object)))

(deftype ch25-integer-list ()
  '(satisfies list-of-integers-p))

(deftest test-25-deftype
  (check (typep 5 'ch25-small))
  (check (not (typep 11 'ch25-small)))
  (check (typep 11 '(ch25-small 20)))
  (check (equal (subtype-answer '(ch25-small 3) '(ch25-small)) '(t t)))
  #+sbcl (check (equal (sb-ext:typexpand-1 '(ch25-small 7)) '(integer 0 7)))
  ;; SATISFIES: it works for TYPEP ...
  (check (typep '(1 2 3) 'ch25-integer-list))
  (check (not (typep '(1 "a") 'ch25-integer-list)))
  ;; ... but the compiler cannot reason about it: the answer is "cannot tell"
  (check (equal (subtype-answer 'ch25-integer-list 'list) '(nil nil)))
  ;; a SATISFIES type must name a global function, not a lambda
  (check (signals error
           (let ((*error-output* (make-broadcast-stream)))
             (eval '(typep 1 '(satisfies (lambda (x) t))))))))
(defun compiled (lambda-form)
  (compile-quietly-for-test lambda-form))

(defun compile-flags (lambda-form)
  "Whether compiling LAMBDA-FORM gave a warning, and whether it counted as a failure."
  (let ((*error-output* (make-broadcast-stream))
        (*standard-output* (make-broadcast-stream)))
    (multiple-value-bind (function warnings failure) (compile nil lambda-form)
      (declare (ignore function))
      (list (and warnings t) (and failure t)))))

(deftest test-25-declarations
  ;; checked at the default safety level
  #+sbcl
  (check (signals type-error
           (funcall (compiled '(lambda (x) (declare (fixnum x)) 1)) (ch18-opaque "s"))))
  ;; at safety 0 the promise is believed: no check (the argument is not used, so nothing breaks)
  #+sbcl
  (check (eql (funcall (compiled '(lambda (x) (declare (fixnum x) (optimize (safety 0))) 1))
                       (ch18-opaque "s"))
              1))
  ;; declaring FIXNUM does not make arithmetic wrap around: the sum is an integer
  (check (eql (funcall (compiled '(lambda (x) (declare (fixnum x)) (+ x 1))) most-positive-fixnum)
              (1+ most-positive-fixnum)))
  ;; THE is a promise about a value, checked here at the default level
  #+sbcl
  (check (signals type-error
           (funcall (compiled '(lambda (x) (declare (fixnum x)) (the fixnum (+ x 1))))
                    most-positive-fixnum)))
  (check (eql (funcall (compiled '(lambda (x) (declare (fixnum x)) (the fixnum (+ x 1)))) 41) 42)))
(declaim (ftype (function (fixnum) fixnum) ch25-add-one))
(defun ch25-add-one (x) (1+ x))

(deftest test-25-compile-time-findings
  ;; the declared type of X conflicts with the use of X as a sequence
  #+sbcl (check (equal (compile-flags '(lambda (x) (declare (fixnum x)) (length x))) '(t t)))
  (check (equal (compile-flags '(lambda (x) (declare (fixnum x)) (+ x 1))) '(nil nil)))
  ;; a constant of the wrong type for a declared function
  #+sbcl (check (equal (compile-flags '(lambda () (ch25-add-one "a"))) '(t t)))
  (check (equal (compile-flags '(lambda () (ch25-add-one 1))) '(nil nil)))
  ;; the compiler is not a prover: a test that can never be true is a mere note
  #+sbcl (check (equal (compile-flags '(lambda (x) (declare (type (integer 0 5) x))
                                         (if (> x 10) :big :small)))
                       '(nil nil)))
  ;; a value it cannot see is only caught when the program runs
  (check (signals type-error (ch25-add-one (ch18-opaque "a")))))
(defmacro define-typed-function (name (&rest typed-parameters) result-type &body body)
  "DEFUN with (VARIABLE TYPE) parameters and a RESULT-TYPE. Generates an FTYPE declaration, a
TYPE declaration and a CHECK-TYPE for each parameter, and a CHECK-TYPE of the (first) value
BODY returns."
  (let ((variables (mapcar #'first typed-parameters))
        (types (mapcar #'second typed-parameters))
        (result (gensym "RESULT")))
    `(progn
       (declaim (ftype (function ,types ,result-type) ,name))
       (defun ,name ,variables
         (declare ,@(mapcar (lambda (variable type) `(type ,type ,variable))
                            variables types))
         ,@(mapcar (lambda (variable type) `(check-type ,variable ,type))
                   variables types)
         (let ((,result (progn ,@body)))
           (check-type ,result ,result-type)
           ,result)))))

(define-typed-function ch25-double ((n fixnum)) integer
  (* 2 n))

(define-typed-function ch25-wrong-result ((n fixnum)) string
  (ch18-opaque (* 2 n)))                    ; an integer, not a string

(defun count-in-tree (symbol tree)
  "How many times SYMBOL occurs anywhere in the tree TREE."
  (cond ((eq tree symbol) 1)
        ((consp tree) (+ (count-in-tree symbol (car tree)) (count-in-tree symbol (cdr tree))))
        (t 0)))

(deftest test-25-define-typed-function
  (check (eql (ch25-double (ch18-opaque 21)) 42))
  (let ((condition (condition-signaled 'type-error (lambda () (ch25-double (ch18-opaque "s"))))))
    (check (typep condition 'type-error))
    (check (equal (type-error-datum condition) "s"))
    (check (equal (type-error-expected-type condition) 'fixnum)))
  ;; the result is checked too, and the datum is the result
  (let ((condition (condition-signaled 'type-error (lambda () (ch25-wrong-result (ch18-opaque 4))))))
    (check (typep condition 'type-error))
    (check (eql (type-error-datum condition) 8))
    (check (equal (type-error-expected-type condition) 'string)))
  ;; a call with a constant of the wrong type is found while compiling
  #+sbcl (check (equal (compile-flags '(lambda () (ch25-double "s"))) '(t t)))
  ;; the expansion states the types once and uses them in four places
  (let ((expansion (macroexpand-1 '(define-typed-function f ((a integer) (b string)) list a))))
    (check (eq (first expansion) 'progn))
    (check (equal (second expansion) '(declaim (ftype (function (integer string) list) f))))
    (check (equal (fourth (third expansion))
                  '(declare (type integer a) (type string b))))
    (check (= (count-in-tree 'check-type expansion) 3))))
(deftest test-25-specialized-arrays
  ;; what is guaranteed: the upgraded type contains the requested one
  (dolist (type '((unsigned-byte 5) (integer -1 1) bit character single-float fixnum
                  (integer 0 300) integer symbol))
    (check (subtypep type (upgraded-array-element-type type))))
  (let ((bytes (make-array 3 :element-type '(unsigned-byte 8))))
    (check (typep bytes '(simple-array (unsigned-byte 8) (*))))
    (check (not (typep (make-array 3) '(simple-array (unsigned-byte 8) (*)))))
    (check (equal (array-element-type bytes) '(unsigned-byte 8)))
    ;; a value outside the element type is an error, not a silent wrap-around
    #+sbcl (check (signals type-error (setf (aref bytes 0) (ch18-opaque 256)))))
  (check (signals error (make-array 2 :element-type '(unsigned-byte 8)
                                      :initial-element (ch18-opaque -1))))
  ;; SBCL's choices: 5 bits become 7, a byte stays a byte, INTEGER and SYMBOL become T
  #+sbcl (check (equal (upgraded-array-element-type '(unsigned-byte 5)) '(unsigned-byte 7)))
  #+sbcl (check (equal (upgraded-array-element-type '(integer -1 1)) '(signed-byte 8)))
  #+sbcl (check (eq (upgraded-array-element-type 'integer) t))
  #+sbcl (check (equal (array-element-type (make-array 3 :element-type '(integer 0 3)))
                       '(unsigned-byte 2)))
  ;; the memory: a thousand bytes, a thousand pointers, a thousand bits (SBCL's function)
  #+sbcl
  (let ((bytes (sb-ext:primitive-object-size (make-array 1000 :element-type '(unsigned-byte 8))))
        (pointers (sb-ext:primitive-object-size (make-array 1000)))
        (bits (sb-ext:primitive-object-size (make-array 1000 :element-type 'bit))))
    (check (< (* 6 bytes) pointers))
    (check (< (* 6 bits) bytes))))
(defstruct ch25-point (x 0 :type fixnum))
(defclass ch25-cell () ((x :initarg :x :type fixnum)))
(defvar *ch25-counter* 0)
(declaim (type fixnum *ch25-counter*))

(defun set-ch25-counter (value)
  (setf *ch25-counter* value))

(deftest test-25-slot-and-variable-types
  ;; a structure slot type is checked in SBCL, on construction and on assignment
  #+sbcl (check (signals type-error (make-ch25-point :x (ch18-opaque "a"))))
  #+sbcl (check (signals type-error
                         (setf (ch25-point-x (make-ch25-point)) (ch18-opaque "a"))))
  (check (eql (ch25-point-x (make-ch25-point :x 5)) 5))
  ;; a class slot type is NOT checked in SBCL: the declaration is only documentation here
  #+sbcl (check (equal (slot-value (make-instance 'ch25-cell :x (ch18-opaque "a")) 'x) "a"))
  ;; a global type declaration is checked on assignment, and the old value stays
  #+sbcl (check (signals type-error (set-ch25-counter (ch18-opaque "s"))))
  (check (eql *ch25-counter* 0))
  (check (eql (set-ch25-counter 7) 7)))
(defun coerce-outcome (value type)
  "The result of (COERCE VALUE TYPE), or :ERROR."
  (handler-case (coerce value type)
    (error () :error)))

(deftest test-25-coerce
  (check (eql (coerce-outcome 1 'float) 1.0))
  (check (eql (coerce-outcome 1 'double-float) 1.0d0))
  (check (equal (coerce-outcome "ab" 'list) '(#\a #\b)))
  (check (equal (coerce-outcome '(#\a #\b) 'string) "ab"))
  (check (equalp (coerce-outcome '(1 2) 'vector) #(1 2)))
  (check (equal (coerce-outcome #(1 2) 'list) '(1 2)))
  (check (equal (coerce-outcome "a" 'character) #\a))
  (check (eql (coerce-outcome 1 'rational) 1))
  (check (eq (coerce-outcome 1 'string) :error))
  (check (eq (coerce-outcome 1.5 'integer) :error))        ; no rounding: use ROUND
  (check (eq (coerce-outcome 2.0 'integer) :error))        ; even when it is exact
  (check (eql (round 2.5) 2))
  (check (eq (coerce-outcome '(1 300) '(vector (unsigned-byte 8))) :error))
  (check (equalp (coerce-outcome '(1 2) '(vector (unsigned-byte 8))) #(1 2)))
  (check (functionp (coerce-outcome 'car 'function)))
  (check (eql (funcall (coerce-outcome '(lambda (x) (* 2 x)) 'function) 4) 8))
  ;; an object that already has the type is returned itself, not a copy
  (let ((list (list 1 2))
        (vector (vector 1 2)))
    (check (eq (coerce list 'list) list))
    (check (eq (coerce vector 'vector) vector))
    (check (eq (coerce list 'sequence) list))))
(defun size-class (n)
  (typecase n
    ((integer 0 10) :small)
    (integer :integer)
    (t :other)))

(defun size-class-misordered (n)
  (typecase n
    (integer :integer)
    ((integer 0 10) :small)               ; never reached
    (t :other)))

(deftest test-25-typecase
  (check (equal (mapcar #'size-class '(5 50 -1 "s")) '(:small :integer :integer :other)))
  (check (equal (mapcar #'size-class-misordered '(5 50)) '(:integer :integer)))
  (let ((condition (condition-signaled 'type-error
                                       (lambda () (etypecase (ch18-opaque 'a) (integer 1))))))
    (check (typep condition 'type-error))
    (check (eq (type-error-datum condition) 'a))
    (check (subtypep (type-error-expected-type condition) 'integer))))
(deftest test-25-fixnums
  (check (typep most-positive-fixnum 'fixnum))
  (check (not (typep (1+ most-positive-fixnum) 'fixnum)))
  (check (typep (1+ most-positive-fixnum) 'bignum))
  (check (for-all ((n (gen-integer -1000 1000)))
           (and (typep n 'fixnum) (not (typep n 'bignum)))))
  (check (eq (and (typep (expt 10 30) 'integer) t) t))
  (check (not (eql (1+ most-positive-fixnum) most-negative-fixnum)))   ; no wrap-around
  (check (equal (subtype-answer '(and fixnum bignum) nil) '(t t)))       ; disjoint
  #+sbcl (check (eql (integer-length most-positive-fixnum) 62)))
