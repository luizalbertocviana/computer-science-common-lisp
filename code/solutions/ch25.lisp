(in-package :cs)

;; 25.1
(defun type-relation (a b)
  (flet ((sub (x y)
           (multiple-value-bind (answer certain) (subtypep x y)
             (cond ((not certain) :unknown)
                   (answer t)
                   (t nil)))))
    (let ((ab (sub a b))
          (ba (sub b a)))
      (cond ((and (eq ab t) (eq ba t)) :equivalent)
            ((eq ab t) :subtype)
            ((eq ba t) :supertype)
            ((or (eq ab :unknown) (eq ba :unknown)) :unknown)
            (t (let ((meet (sub `(and ,a ,b) nil)))
                 (cond ((eq meet t) :disjoint)
                       ((eq meet :unknown) :unknown)
                       (t :overlapping))))))))

(deftest test-solution-25-1
  (check (eq (type-relation 'integer 'fixnum) :supertype))
  (check (eq (type-relation 'fixnum 'integer) :subtype))
  (check (eq (type-relation '(integer 0 5) '(mod 6)) :equivalent))
  (check (eq (type-relation '(integer 0 5) '(integer 6 9)) :disjoint))
  (check (eq (type-relation '(integer 0 5) '(integer 3 9)) :overlapping))
  (check (eq (type-relation 'integer 'string) :disjoint))
  (check (eq (type-relation '(satisfies evenp) 'integer) :unknown))
  (check (eq (type-relation 'string 'symbol) :disjoint)))
;; 25.2
(defun unreachable-clauses (types)
  (loop for type in types
        for i from 0
        when (multiple-value-bind (answer certain)
                 (subtypep type `(or ,@(subseq types 0 i)))
               (and answer certain))
          collect i))

(defun unreachable-clauses-by-model (types)
  (loop for type in types
        for i from 0
        when (null (type-intervals `(and ,type (not (or ,@(subseq types 0 i))))))
          collect i))

(deftest test-solution-25-2
  (check (equal (unreachable-clauses '(integer (integer 0 5) string (or integer string))) '(1 3)))
  (check (equal (unreachable-clauses '(integer t string)) '(2)))
  (check (equal (unreachable-clauses '(nil integer)) '(0)))
  (check (null (unreachable-clauses '(integer string symbol))))
  (let ((generator (gen-list (gen-integer-type-spec) :max-length 4)))
    (check (for-all ((specs generator))
             (equal (unreachable-clauses (mapcar #'integer-only specs))
                    (unreachable-clauses-by-model specs))))
    (check (> (coverage-count generator (lambda (specs) (unreachable-clauses-by-model specs)))
              60))))
;; 25.3
(defun list-of-p (object element-type)
  (loop for tail = object then (cdr tail)
        while (consp tail)
        always (typep (car tail) element-type)
        finally (return (null tail))))

(deftest test-solution-25-3
  (check (list-of-p '(1 2 3) 'integer))
  (check (list-of-p '() 'integer))
  (check (not (list-of-p '(1 "a") 'integer)))
  (check (not (list-of-p '(1 2 . 3) 'integer)))
  (check (not (list-of-p 5 'integer)))
  (check (list-of-p '(1 :a) '(or integer keyword))))
;; 25.4
(defmacro check-types (&rest specifications)
  `(progn
     ,@(loop for (variable type) in specifications
             collect `(check-type ,variable ,type))
     nil))

(deftest test-solution-25-4
  (check (equal (macroexpand-1 '(check-types (x integer) (y string)))
                '(progn (check-type x integer) (check-type y string) nil)))
  (let ((x 1) (y "a"))
    (check (null (check-types (x integer) (y string)))))
  (let ((x 1) (y (ch18-opaque 5)))
    (check (eql (type-error-datum (condition-signaled 'type-error
                                                      (lambda () (check-types (x integer) (y string)))))
                5))))
;; 25.5
(defun gen-for-type (spec)
  (cond ((eq spec 'bit) (gen-integer 0 1))
        ((eq spec 'integer) (gen-integer -1000 1000))
        ((atom spec) (error "GEN-FOR-TYPE: unsupported type ~S" spec))
        (t (ecase (first spec)
             (integer (gen-integer (if (integerp (second spec)) (second spec) -1000)
                                   (if (integerp (third spec)) (third spec) 1000)))
             (member (let ((items (rest spec)))
                       (lambda (rng) (nth (random-below rng (length items)) items))))
             (or (let ((generators (mapcar #'gen-for-type (rest spec))))
                   (lambda (rng)
                     (funcall (nth (random-below rng (length generators)) generators) rng))))))))

(deftest test-solution-25-5
  (dolist (spec '((integer 3 7) (member :a :b :c) bit (integer * 10)
                  (or (integer 0 3) (member :a)) (or (integer 0 3) (integer 10 12))))
    (let ((generator (gen-for-type spec))
          (rng (make-rng 5)))
      (check (loop repeat 200 always (typep (funcall generator rng) spec)))))
  ;; every branch of an OR occurs
  (let ((generator (gen-for-type '(or (integer 0 3) (member :a) (integer 10 12)))))
    (check (> (coverage-count generator #'keywordp) 20))
    (check (> (coverage-count generator (lambda (x) (and (integerp x) (<= x 3)))) 20))
    (check (> (coverage-count generator (lambda (x) (and (integerp x) (>= x 10)))) 20))))
;; 25.6
(defun smallest-unsigned-byte (maximum)
  (assert (>= maximum 0))
  `(unsigned-byte ,(max 1 (integer-length maximum))))

(deftest test-solution-25-6
  (check (equal (mapcar #'smallest-unsigned-byte '(0 1 2 3 4 255 256 65535))
                '((unsigned-byte 1) (unsigned-byte 1) (unsigned-byte 2) (unsigned-byte 2)
                  (unsigned-byte 3) (unsigned-byte 8) (unsigned-byte 9) (unsigned-byte 16))))
  (check (for-all ((n (gen-integer 0 100000)))
           (let ((type (smallest-unsigned-byte n)))
             (and (typep n type)
                  (or (= n 0) (not (typep n `(unsigned-byte ,(1- (second type))))))
                  (subtypep type (upgraded-array-element-type type))))))
  #+sbcl (check (equal (upgraded-array-element-type (smallest-unsigned-byte 255)) '(unsigned-byte 8)))
  #+sbcl (check (equal (upgraded-array-element-type (smallest-unsigned-byte 31)) '(unsigned-byte 7))))
;; 25.7
(defun boolean-algebra-laws-hold-p (a b c)
  (flet ((u (x y) (union-intervals x y))
         (i (x y) (intersect-intervals x y))
         (n (x) (complement-intervals x)))
    (and (equal (u a b) (u b a))
         (equal (i a b) (i b a))
         (equal (u a (u b c)) (u (u a b) c))
         (equal (i a (i b c)) (i (i a b) c))
         (equal (i a (u b c)) (u (i a b) (i a c)))
         (equal (u a (i b c)) (i (u a b) (u a c)))
         (equal (n (u a b)) (i (n a) (n b)))
         (equal (n (i a b)) (u (n a) (n b)))
         (equal (u a (n a)) *all-integers*)
         (null (i a (n a)))
         (equal (u a a) a)
         (equal (i a a) a)
         (equal (u a nil) a)
         (equal (i a *all-integers*) a))))

(deftest test-solution-25-7
  (let ((generator (gen-integer-type-spec)))
    (check (for-all ((x generator) (y generator) (z generator))
             (boolean-algebra-laws-hold-p (type-intervals x) (type-intervals y) (type-intervals z)))))
  ;; the laws assume canonical lists: an unsorted list is detected
  (check (not (boolean-algebra-laws-hold-p '((5 . 6) (1 . 2) (3 . 4)) nil nil))))
;; 25.8
(defun ch25-never-true (object)
  (declare (ignore object))
  nil)

(deftest test-solution-25-8
  ;; a predicate that is never true, yet "(satisfies p)" is a subtype of itself
  #+sbcl (check (equal (subtype-answer '(satisfies ch25-never-true) '(satisfies ch25-never-true))
                       '(t t)))
  (check (not (typep 1 '(satisfies ch25-never-true))))
  ;; the question that matters, "is it empty?", cannot be answered
  (check (equal (subtype-answer '(satisfies ch25-never-true) nil) '(nil nil))))
