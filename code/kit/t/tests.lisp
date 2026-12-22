;;;; tests.lisp --- behavior: normal inputs, edge cases, evaluation counts, capture, expansions.

(in-package #:csbook-kit-tests)
;;; ---- helpers for testing macros ----------------------------------------------------------

(defun equal-modulo-gensyms (a b)
  "True if A and B are EQUAL once uninterned symbols are matched one to one."
  (let ((mapping '()))
    (labels ((walk (x y)
               (cond ((and (consp x) (consp y)) (and (walk (car x) (car y)) (walk (cdr x) (cdr y))))
                     ((and (symbolp x) (symbolp y) (null (symbol-package x)) (null (symbol-package y)))
                      (let ((pair (assoc x mapping)))
                        (cond (pair (eq (cdr pair) y))
                              ((rassoc y mapping) nil)
                              (t (push (cons x y) mapping) t))))
                     (t (equal x y)))))
      (walk a b))))

(defvar *trace* '())
(defun note (tag &optional value) (push tag *trace*) value)
;;; ---- macro-writing tools -----------------------------------------------------------------

(defmacro square-once (x) (once-only (x) `(* ,x ,x)))
(defmacro between (low x high) (once-only (low x high) `(<= ,low ,x ,high)))
(defmacro first-of-two (a b) (with-gensyms (first) `(let ((,first ,a)) ,b ,first)))

(deftest test-with-gensyms
  (with-gensyms (a b)
    (check (and (symbolp a) (null (symbol-package a))))
    (check (eql (search "A" (symbol-name a)) 0))              ; the name starts as given
    (check (not (eq a b))))
  (check (equal (with-gensyms () :empty) :empty))
  ;; each expansion gets new symbols
  (check (not (eq (first (first (second (macroexpand-1 '(first-of-two 1 2)))))
                  (first (first (second (macroexpand-1 '(first-of-two 1 2))))))))
  ;; the user's variable has the name the macro uses: no capture
  (check (eql (let ((first 10)) (first-of-two 1 first)) 1)))

(deftest test-once-only
  (check (eql (square-once 7) 49))
  (setf *trace* '())
  (check (eql (square-once (note :arg 3)) 9))
  (check (equal *trace* '(:arg)))                              ; evaluated once
  (setf *trace* '())
  (check (between (note :low 1) (note :x 5) (note :high 9)))
  (check (equal (reverse *trace*) '(:low :x :high)))           ; in the order written
  (check (not (between 1 10 9)))
  ;; the user's variables are not captured
  (check (eql (let ((x 4)) (square-once x)) 16))
  (check (equal-modulo-gensyms (macroexpand-1 '(square-once a))
                               (let ((g (gensym))) `(let ((,g a)) (* ,g ,g))))))
;;; ---- binding and looping -----------------------------------------------------------------

(deftest test-if-let-and-when-let
  (check (eql (if-let (found (find 3 '(1 2 3))) (* found 2) :none) 6))
  (check (eq (if-let (found (find 9 '(1 2 3))) found :none) :none))
  (check (null (if-let (x nil) :then)))                        ; no ELSE: NIL
  (check (equal (if-let (a 1) (if-let (b 2) (list a b))) '(1 2)))
  (setf *trace* '())
  (if-let (x (note :test 5)) x nil)
  (check (equal *trace* '(:test)))
  (check (eql (when-let (x (position 2 '(1 2 3))) (1+ x)) 2))
  (check (null (when-let (x (position 9 '(1 2 3))) (1+ x))))
  (check (equal (multiple-value-list (when-let (x 1) (values x 2))) '(1 2)))
  ;; a body of two forms, and an empty body
  (check (equal (let ((seen '())) (when-let (x 5) (push x seen) (push (1+ x) seen)) seen) '(6 5)))
  (check (null (when-let (x 1)))))

(deftest test-while-and-until
  (let ((n 0) (seen '()))
    (check (null (while (< n 3) (push n seen) (incf n))))
    (check (equal seen '(2 1 0))))
  (let ((n 5)) (while (< n 3) (incf n)) (check (= n 5)))     ; the test is checked first
  (let ((n 0)) (until (>= n 3) (incf n)) (check (= n 3)))
  (let ((n 10)) (until t (incf n)) (check (= n 10)))
  (let ((n 0)) (while t (incf n) (when (= n 4) (return))) (check (= n 4)))
  (setf *trace* '())
  (let ((n 0)) (while (note :test (< n 2)) (incf n)))
  (check (equal *trace* '(:test :test :test))))                ; once per pass, and once to stop

(deftest test-anaphora
  (check (eql (aif (find 3 '(1 2 3)) (* it 2) :none) 6))
  (check (eq (aif (find 9 '(1 2 3)) (* it 2) :none) :none))
  (check (eql (awhen (position 2 '(1 2 3)) (1+ it)) 2))
  (check (null (awhen nil :never)))
  (check (equal (let ((seen '())) (awhen 5 (push it seen) (push (1+ it) seen)) seen) '(6 5)))  ; a body of two forms
  ;; the inner IT hides the outer one
  (check (eql (aif 1 (aif 2 it nil) nil) 2))
  ;; IT is the exported symbol, so a user in another package must import it
  (check (eq (find-symbol "IT" '#:csbook-kit) 'it))
  (check (eq (nth-value 1 (find-symbol "IT" '#:csbook-kit)) :external)))
;;; ---- places ------------------------------------------------------------------------------

(deftest test-swap-places
  (let ((a 1) (b 2)) (check (null (swap-places a b))) (check (equal (list a b) '(2 1))))
  (let ((v (vector 1 2 3)) (n 0))
    (swap-places (aref v (incf n)) (aref v 0))                 ; INCF runs once
    (check (equalp v #(2 1 3)))
    (check (= n 1)))
  (let ((table (make-hash-table)) (x 5))
    (setf (gethash :k table) 10)
    (swap-places x (gethash :k table))
    (check (and (= x 10) (= (gethash :k table) 5))))
  (let ((tmp 1) (other 2))                                      ; the macro's own name for a temporary
    (swap-places tmp other)
    (check (equal (list tmp other) '(2 1))))
  (check (handler-case (progn (macroexpand-1 '(swap-places (values a b) c)) nil) (error () t))))

(deftest test-update-place-errors
  (check (handler-case (progn (macroexpand-1 '(update-place (values a b) #'+ 1)) nil)
           (error () t))))

(deftest test-update-place
  (let ((v (vector 10 20 30)) (i 0))
    (check (eql (update-place (aref v (progn (incf i) 1)) #'+ 5) 25))   ; returns the new value
    (check (equalp v #(10 25 30)))
    (check (= i 1)))
  (let ((x 3)) (update-place x #'* 4) (check (= x 12)))
  (let ((list (list 1 2 3))) (update-place (cdr list) (lambda (old new) (cons new old)) 0) (check (equal list '(1 0 2 3))))
  (setf *trace* '())
  (let ((x 1)) (update-place x (note :function #'+) (note :argument 5)) (check (= x 6)))
  (check (equal (reverse *trace*) '(:function :argument))))
;;; ---- functions ---------------------------------------------------------------------------

(defparameter *unary-functions*
  (list #'1+ #'1- #'abs (lambda (x) (* 2 x)) (lambda (x) (- x)) (lambda (x) (mod x 7)) #'identity))

(defun some-unary () (nth (random-below (length *unary-functions*)) *unary-functions*))

(deftest test-compose
  (check (= (funcall (compose #'1+ #'abs) -5) 6))             ; abs first
  (check (= (funcall (compose) 7) 7))
  (check (= (funcall (compose #'1+ #'+) 1 2 3) 7))            ; the rightmost takes all the arguments
  ;; laws: identity, and associativity, on random functions and arguments
  (check (for-random (200)
           (let ((f (some-unary)) (g (some-unary)) (h (some-unary)) (x (- (random-below 100) 50)))
             (and (= (funcall (compose f (compose)) x) (funcall f x))
                  (= (funcall (compose (compose) f) x) (funcall f x))
                  (= (funcall (compose (compose f g) h) x)
                     (funcall (compose f (compose g h)) x)))))))

(deftest test-curry-flip-juxt
  (check (= (funcall (curry #'+ 10) 5) 15))
  (check (equal (funcall (curry #'list) 5) '(5)))
  (check (= (funcall (rcurry #'- 1) 10) 9))
  (check (= (funcall (flip #'-) 1 10) 9))
  (check (equal (mapcar (curry #'* 2) '(1 2 3)) '(2 4 6)))
  (check (equal (funcall (juxt #'1+ #'1- #'list) 5) '(6 4 (5))))
  (check (equal (funcall (juxt)) '()))
  (check (equal (funcall (juxt #'+ #'- #'list) 10 3) '(13 7 (10 3))))      ; several arguments
  (check (for-random (100)
           (let ((a (random-below 50)) (b (random-below 50)))
             (and (= (funcall (curry #'- a) b) (- a b))
                  (= (funcall (rcurry #'- a) b) (- b a))
                  (= (funcall (flip (flip #'-)) a b) (- a b)))))))

(deftest test-memoize
  (let* ((calls 0) (square (memoize (lambda (x) (incf calls) (* x x)))))
    (check (= (funcall square 9) 81))
    (check (= (funcall square 9) 81))
    (check (= calls 1))
    (check (= (funcall square 3) 9))
    (check (= calls 2)))
  ;; a result of NIL is cached too
  (let* ((calls 0) (f (memoize (lambda (x) (declare (ignore x)) (incf calls) nil))))
    (funcall f 1) (funcall f 1)
    (check (= calls 1)))
  ;; the test argument decides what is "the same" argument
  (let* ((calls 0) (f (memoize (lambda (s) (incf calls) s) :test 'equalp)))
    (funcall f "ab") (funcall f "AB")
    (check (= calls 1)))
  ;; only the first value is kept
  (check (equal (multiple-value-list (funcall (memoize (lambda () (values 1 2))))) '(1))))
;;; ---- conditions --------------------------------------------------------------------------

(defun flaky (failures)
  "A function that signals an error on its first FAILURES calls and then returns :OK."
  (let ((calls 0))
    (lambda () (incf calls) (if (<= calls failures) (error "flaky ~D" calls) (values :ok calls)))))

(deftest test-retries
  (check (equal (multiple-value-list (call-with-retries (flaky 0))) '(:ok 1)))
  (check (equal (multiple-value-list (call-with-retries (flaky 2) :attempts 3)) '(:ok 3)))
  ;; after the last attempt the error reaches the caller
  (check (eq (handler-case (call-with-retries (flaky 3) :attempts 3) (error () :gave-up)) :gave-up))
  (check (eq (handler-case (call-with-retries (flaky 1) :attempts 1) (error () :gave-up)) :gave-up))
  ;; only the conditions of type ON are retried
  (let ((calls 0))
    (check (eq (handler-case (call-with-retries (lambda () (incf calls) (error "x"))
                                                :on 'type-error :attempts 5)
                 (error () :not-retried))
               :not-retried))
    (check (= calls 1)))
  ;; the arguments are validated
  (check (handler-case (progn (call-with-retries (flaky 0) :attempts 0) nil) (type-error () t)))
  (check (handler-case (progn (call-with-retries (flaky 0) :attempts 2.5) nil) (type-error () t)))
  ;; the macro evaluates ATTEMPTS and ON once, and returns the body's values
  (let ((calls 0))
    (check (equal (multiple-value-list
                   (with-retries (:attempts (+ 1 1))
                     (incf calls)
                     (when (< calls 2) (error "once"))
                     (values :a :b)))
                  '(:a :b))))
  ;; ATTEMPTS counts the calls, also through the macro
  (let ((calls 0))
    (check (eq (handler-case (with-retries (:attempts 2) (incf calls) (error "always"))
                 (error () :gave-up))
               :gave-up))
    (check (= calls 2)))
  (let ((calls 0))
    (check (eq (handler-case (with-retries (:attempts 3 :on 'type-error) (incf calls) (error "x"))
                 (error () :not-retried))
               :not-retried))
    (check (= calls 1)))
  ;; a RETRY restart is offered to the caller's handlers
  (check (eq (let ((offered nil))
               (handler-bind ((error (lambda (c) (declare (ignore c))
                                       (setf offered (and (find-restart 'retry) t))
                                       (invoke-restart 'retry))))
                 (let ((calls 0))
                   (call-with-retries (lambda () (incf calls) (if (< calls 2) (error "x") offered))
                                      :attempts 1))))
             t)))
;;; ---- features ----------------------------------------------------------------------------

(deftest test-feature-case
  (check (eq (feature-case (:no-such-feature :a) (t :b)) :b))
  (check (eq (feature-case (sbcl :sbcl) (t :other)) :sbcl))      ; no colon needed
  (check (eq (feature-case ((and sbcl (not no-such-feature)) :yes) (t :no)) :yes))
  (check (eq (feature-case ((or no-such-feature also-missing) :a) (t :z)) :z))
  ;; mixed operands tell AND from OR; the empty ones are the identities
  (check (eq (feature-case ((and sbcl no-such-feature) :yes) (t :no)) :no))
  (check (eq (feature-case ((or sbcl no-such-feature) :yes) (t :no)) :yes))
  (check (eq (feature-case ((and) :yes) (t :no)) :yes))
  (check (eq (feature-case ((or) :yes) (t :no)) :no))
  (check (null (feature-case (:no-such-feature :a))))            ; no clause: NIL
  (check (eql (feature-case (t 1 2 3)) 3))                       ; forms as by PROGN
  ;; the choice is made when the macro EXPANDS, from *FEATURES* at that moment
  (check (equal (macroexpand-1 '(feature-case (:no-such-feature 1) (t 2))) '(progn 2)))
  (check (equal (let ((*features* (cons :a-new-feature *features*)))
                  (macroexpand-1 '(feature-case (:a-new-feature 1) (t 2))))
                '(progn 1)))
  ;; malformed expressions are errors at expansion
  (dolist (form '((feature-case ((not) 1)) (feature-case ((not a b) 1)) (feature-case ((frobnicate x) 1))
                  (feature-case ((and . x) 1))))
    (check (handler-case (progn (macroexpand-1 form) nil) (error () t)))))
