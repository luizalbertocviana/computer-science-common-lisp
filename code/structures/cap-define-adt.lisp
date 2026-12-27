(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun adt-symbol (home &rest parts)
    "Intern the concatenation of PARTS in the package of the symbol HOME."
    (intern (apply #'concatenate 'string (mapcar #'string parts))
            (symbol-package home)))

  (defun parse-adt (name fields clauses)
    "(values invariant generator laws), after checking the declaration."
    (let ((invariant t) (generator nil) (laws '())
          (names (mapcar #'first fields)))
      (unless (= (length names) (length (remove-duplicates names)))
        (error "DEFINE-ADT ~S: duplicate field" name))
      (dolist (clause clauses)
        (case (first clause)
          (:invariant (destructuring-bind (form) (rest clause)
                        (setf invariant form)))
          (:generator (destructuring-bind ((rng) form) (rest clause)
                        (setf generator (list rng form))))
          (:law (destructuring-bind (law variables form) (rest clause)
                  (push (list law variables form) laws)))
          (t (error "DEFINE-ADT ~S: unknown clause ~S" name (first clause)))))
      (when (and laws (not generator))
        (error "DEFINE-ADT ~S: laws need a :GENERATOR" name))
      (values invariant generator (nreverse laws)))))

(defun run-laws (laws make-instance trials seed)
  "LAWS is a list of (name arity function). Returns NIL, or (values law instances)
for the first failure. A law that signals an error has failed."
  (let ((rng (make-rng seed)))
    (loop for (law arity function) in laws
          do (dotimes (trial trials)
               (let ((instances (loop repeat arity
                                      collect (funcall make-instance rng))))
                 (unless (handler-case (apply function instances)
                           (error () nil))
                   (return-from run-laws (values law instances))))))
    nil))

(defmacro define-adt (name fields &body clauses)
  (multiple-value-bind (invariant generator laws) (parse-adt name fields clauses)
    (let* ((names (mapcar #'first fields))
           (build (adt-symbol name "%MAKE-" (symbol-name name)))
           (make (adt-symbol name "MAKE-" (symbol-name name)))
           (check (adt-symbol name "CHECK-" (symbol-name name)))
           (test (adt-symbol name "TEST-" (symbol-name name) "-LAWS")))
      (with-gensyms (object trials seed)
        `(progn
           (defstruct (,name (:constructor ,build ,names) (:copier nil))
             ,@(loop for (field) in fields
                     collect `(,field nil :read-only t)))
           (defun ,check (,object)
             "Return the object if its types and invariant hold; otherwise signal."
             (check-type ,object ,name)
             (let ,(loop for field in names
                         collect `(,field (,(adt-symbol name (symbol-name name) "-"
                                                        (symbol-name field))
                                           ,object)))
               (declare (ignorable ,@names))
               ,@(loop for (field . options) in fields
                       for type = (getf options :type t)
                       collect `(demand (typep ,field ',type) ',name :type
                                        '(,field ,type)))
               (demand ,invariant ',name :invariant ',invariant))
             ,object)
           (defun ,make ,names
             (,check (,build ,@names)))
           ,@(when generator
               (destructuring-bind (rng form) generator
                 `((defun ,test (&key ((:trials ,trials) 100) ((:seed ,seed) 1))
                     (run-laws
                      (list ,@(loop for (law variables body) in laws
                                    collect `(list ',law ,(length variables)
                                                   (lambda ,variables
                                                     (declare (ignorable ,@variables))
                                                     ,body))))
                      (lambda (,rng)
                        (declare (ignorable ,rng))
                        (apply #',make ,form))
                      ,trials ,seed)))))
           ',name)))))
(defun span-hull (a b)
  "The smallest span covering both."
  (make-span (min (span-low a) (span-low b))
             (max (span-high a) (span-high b))))

(define-adt span
  ((low :type integer) (high :type integer))
  (:invariant (<= low high))
  (:generator (rng)
    (let ((low (random-below rng 20)))
      (list low (+ low (random-below rng 5)))))
  (:law hull-commutes (a b)
    (equalp (span-hull a b) (span-hull b a)))
  (:law hull-associates (a b c)
    (equalp (span-hull (span-hull a b) c) (span-hull a (span-hull b c))))
  (:law hull-idempotent (a)
    (equalp (span-hull a a) a)))

;; A false law, to see the hook report it.
(define-adt tick-mark
  ((value :type (integer 0)))
  (:generator (rng) (list (random-below rng 100)))
  (:law always-small (m) (< (tick-mark-value m) 90)))

(deftest test-define-adt
  (check (span-p (make-span 1 4)))
  (check (not (span-p 7)))
  (check (= (span-low (make-span 1 4)) 1))
  (check (eq (violation-kind (lambda () (make-span 4 1))) :invariant))
  (check (eq (violation-kind (lambda () (make-span 1 "4"))) :type))
  (check (handler-case (progn (check-span 7) nil) (type-error () t)))
  (check (null (test-span-laws :trials 300)))
  (multiple-value-bind (law instances) (test-tick-mark-laws)
    (check (eq law 'always-small))
    (check (>= (tick-mark-value (first instances)) 90))))

(deftest test-law-that-signals-fails
  (check (eq (run-laws (list (list 'boom 0 (lambda () (error "boom")))) #'identity 1 1)
             'boom)))

(deftest test-define-adt-rejects-bad-declarations
  (flet ((rejected (form)
           (handler-case (progn (macroexpand-1 form) nil)
             (error () t))))
    (check (rejected '(define-adt a ((x) (x)))))
    (check (rejected '(define-adt a ((x)) (:invarient t))))
    (check (rejected '(define-adt a ((x)) (:law l (y) t))))
    (check (not (rejected '(define-adt a ((x))))))))
