(in-package :cs)
(defstruct (vec2 (:constructor make-vec2 (x y)))
  "A two-dimensional vector, an immutable value: its slots are read-only."
  (x 0 :type real :read-only t)
  (y 0 :type real :read-only t))

(defstruct employee
  (name "" :type string)
  (salary 0 :type integer)
  (skills '()))

(defstruct (manager (:include employee))
  (reports '()))
(deftest test-structures
  (let ((v (make-vec2 1 2)))
    (check (vec2-p v))
    (check (not (vec2-p 5)))
    (check (and (= (vec2-x v) 1) (= (vec2-y v) 2)))
    (check (typep v 'structure-object))
    (check (string= (prin1-to-string v) "#S(VEC2 :X 1 :Y 2)"))
    ;; EQUAL compares structures with EQ; EQUALP looks inside them
    (check (not (equal v (make-vec2 1 2))))
    (check (equalp v (make-vec2 1 2)))
    (check (and (not (eq (copy-vec2 v) v)) (equalp (copy-vec2 v) v)))
    ;; a read-only slot has no SETF accessor
    (check (equal (safe-eval-outcome (lambda () (eval '(let ((v (make-vec2 1 2))) (setf (vec2-x v) 5) v))))
                  '(:error))))
  ;; in SBCL the accessors of a structure are ordinary functions, not generic functions
  (check (not (typep #'vec2-x 'generic-function)))
  ;; :INCLUDE: a manager is an employee, and the accessors are inherited
  (let ((m (make-manager :name "Ann" :salary 10 :reports (list "Bob"))))
    (check (and (manager-p m) (employee-p m)))
    (check (not (manager-p (make-employee :name "Cy"))))
    (check (string= (employee-name m) "Ann"))
    (check (eq (type-of m) 'manager))
    (check (typep m 'employee))
    ;; the copier is shallow: the copy shares the list
    (let ((copy (copy-manager m)))
      (check (not (eq copy m)))
      (check (eq (manager-reports copy) (manager-reports m)))))
  ;; Slot types are checked by SBCL at its default safety; the standard does not require it
  (check (eq (handler-case (make-employee :salary (ch18-opaque "x")) (type-error () :rejected))
             :rejected)))
(defclass account ()
  ((owner :initarg :owner :reader account-owner
          :initform (error "An account needs an owner"))
   (balance :initarg :balance :accessor account-balance :initform 0)))

(defclass savings-account (account)
  ((rate :initarg :rate :accessor savings-rate :initform 1/100)))

(defclass checking-account (account) ())

(defmethod print-object ((account account) stream)
  (print-unreadable-object (account stream :type t)
    (format stream "~A ~A" (account-owner account) (account-balance account))))

(defgeneric monthly-fee (account)
  (:documentation "The fee, in whole currency units, charged to ACCOUNT each month."))

(defmethod monthly-fee ((account account)) 5)
(defmethod monthly-fee ((account savings-account)) 0)
(defmethod monthly-fee ((account checking-account))
  (if (< (account-balance account) 1000)
      12
      (call-next-method)))                    ; the ACCOUNT method: 5

(defclass lazy-record ()
  ((cached :accessor lazy-cached)))           ; no :initform: the slot starts unbound
(deftest test-classes-and-slots
  (let ((s (make-instance 'savings-account :owner "Ann" :balance 10))
        (c (make-instance 'checking-account :owner "Bob" :balance 50))
        (rich (make-instance 'checking-account :owner "Cy" :balance 5000)))
    (check (and (string= (account-owner s) "Ann") (= (account-balance s) 10) (= (savings-rate s) 1/100)))
    (check (typep s 'account))
    (check (eq (class-of s) (find-class 'savings-account)))
    (check (= (monthly-fee s) 0))
    (check (= (monthly-fee c) 12))
    (check (= (monthly-fee rich) 5))                                 ; CALL-NEXT-METHOD reached ACCOUNT
    ;; the threshold is "below 1000": 999 pays the fee, 1000 does not
    (check (= (monthly-fee (make-instance 'checking-account :owner "d" :balance 999)) 12))
    (check (= (monthly-fee (make-instance 'checking-account :owner "d" :balance 1000)) 5))
    (check (string= (princ-to-string s) "#<SAVINGS-ACCOUNT Ann 10>"))
    (setf (account-balance s) 99)
    (check (= (slot-value s 'balance) 99))
    ;; SLOT-VALUE reaches any slot, even one with no accessor
    (check (eql (slot-value s 'rate) 1/100))
    ;; the accessors of a class are generic functions, the reader and the writer separately
    (check (typep #'account-balance 'generic-function))
    (check (typep #'(setf account-balance) 'generic-function)))
  ;; the initform of OWNER is evaluated only when no :OWNER is given
  (check (eq (handler-case (make-instance 'account) (error () :rejected)) :rejected))
  ;; an unbound slot signals UNBOUND-SLOT, with the slot name and the instance as data
  (let ((record (make-instance 'lazy-record)))
    (check (not (slot-boundp record 'cached)))
    (check (equal (handler-case (lazy-cached record)
                    (unbound-slot (condition)
                      (list (cell-error-name condition) (eq (unbound-slot-instance condition) record))))
                  '(cached t)))
    (setf (lazy-cached record) :now)
    (check (slot-boundp record 'cached)))
  ;; a slot that does not exist
  (check (eq (handler-case (slot-value (make-instance 'checking-account :owner "x") 'nope)
               (error () :no-such-slot))
             :no-such-slot))
  ;; an initarg nobody accepts is an error
  (check (eq (handler-case (make-instance 'checking-account :owner "x" :colour :red)
               (error () :rejected))
             :rejected)))
(defclass counted ()
  ((instances :allocation :class :initform 0 :accessor counted-instances)))

(defmethod initialize-instance :after ((object counted) &key)
  (incf (counted-instances object)))
(deftest test-class-allocation-and-slot-macros
  (let ((first (make-instance 'counted)))
    (make-instance 'counted)
    (make-instance 'counted)
    ;; one slot shared by every instance
    (check (= (counted-instances first) 3)))
  ;; WITH-SLOTS and WITH-ACCESSORS make slots look like variables, and SETF works through them
  (let ((a (make-instance 'savings-account :owner "Ann" :balance 10)))
    (with-slots (balance rate) a
      (incf balance 5)
      (check (= rate 1/100)))
    (check (= (account-balance a) 15))
    (with-accessors ((b account-balance)) a
      (setf b 99))
    (check (= (account-balance a) 99))))
(defun random-supers (rng limit)
  "One to three distinct integers below LIMIT. Three times out of four they are listed from the
largest to the smallest, an order that can never contradict another class's (every constraint
then points from a larger id to a smaller one). Otherwise the order is random, and may
contradict: those are the inconsistent hierarchies."
  (let ((pool (loop for i below limit collect i))
        (count (1+ (random-below rng (min limit 3))))
        (result '()))
    (dotimes (k count)
      (let ((pick (nth (random-below rng (length pool)) pool)))
        (push pick result)
        (setf pool (remove pick pool))))
    (if (< (random-below rng 4) 3)
        (sort result #'>)
        (nreverse result))))

(defun random-hierarchy (rng)
  "A list of (ID . SUPER-IDS) of up to seven classes. Class 0 has no superclass; each later class
has one to three earlier classes, so class 0 is an ancestor of all of them."
  (let ((n (1+ (random-below rng 7))))
    (loop for id below n
          collect (cons id (when (> id 0) (random-supers rng id))))))

(defun model-cpl (start hierarchy)
  "The class precedence list of class START by the rule of the standard (HyperSpec 4.3.5.1):
each class must precede its direct superclasses, and they must keep the order in which they
were written; among the classes that may come next, choose the one with a direct subclass
farthest to the right in the list built so far. Returns ids, or :INCONSISTENT when no order
satisfies the constraints."
  (flet ((supers (id) (cdr (assoc id hierarchy))))
    (let* ((all (let ((seen '()))
                  (labels ((walk (id)
                             (unless (member id seen)
                               (push id seen)
                               (mapc #'walk (supers id)))))
                    (walk start))
                  (reverse seen)))
           (constraints (loop for id in all
                              append (loop for (before after) on (cons id (supers id))
                                           while after
                                           collect (cons before after))))
           (result '())
           (remaining all))
      (loop while remaining
            do (let ((candidates
                       (remove-if (lambda (x)
                                    (find-if (lambda (pair)
                                               (and (eql (cdr pair) x)
                                                    (member (car pair) remaining)))
                                             constraints))
                                  remaining)))
                 (when (null candidates)
                   (return-from model-cpl :inconsistent))
                 (let ((chosen (or (and (null (rest candidates)) (first candidates))
                                   (loop for placed in result            ; rightmost first
                                         for hit = (find-if (lambda (s) (member s candidates))
                                                            (supers placed))
                                         when hit return hit)
                                   ;; Unreachable: a candidate's direct subclasses are all placed,
                                   ;; because each precedes it, so some placed class has it as a
                                   ;; direct superclass. The tests would reveal it if this ran.
                                   (error "MODEL-CPL: no candidate has a placed direct subclass"))))
                   (unless (member chosen candidates)
                     (error "MODEL-CPL: ~S is not one of the candidates ~S" chosen candidates))
                   (push chosen result)
                   (setf remaining (remove chosen remaining)))))
      (nreverse result))))

(defun call-with-hierarchy (hierarchy function)
  "Define a real class for each entry of HIERARCHY (uninterned names, so nothing leaks into any
package), call FUNCTION with an alist (ID . CLASS-NAME), then forget the classes."
  (let ((names (loop for (id) in hierarchy
                     collect (cons id (make-symbol (format nil "K~D" id))))))
    (unwind-protect
         (let ((*error-output* (make-broadcast-stream)))
           (loop for (id . supers) in hierarchy
                 do (eval `(defclass ,(cdr (assoc id names))
                               ,(mapcar (lambda (s) (cdr (assoc s names))) supers)
                             ())))
           (funcall function names))
      (dolist (entry names)
        (setf (find-class (cdr entry)) nil)))))

(defun class-precedence-names (class)
  "The names of the classes in CLASS's precedence list. SBCL-SPECIFIC: it uses the Metaobject
Protocol (package SB-MOP), which is not part of ANSI Common Lisp."
  #+sbcl (progn (sb-mop:finalize-inheritance class)
                (mapcar #'class-name (sb-mop:class-precedence-list class)))
  #-sbcl (error "CLASS-PRECEDENCE-NAMES needs the MOP of this implementation"))

(defun hierarchy-consistent-p (hierarchy)
  "True when the model finds a class precedence list for every class of HIERARCHY."
  (every (lambda (entry) (not (eq (model-cpl (car entry) hierarchy) :inconsistent)))
         hierarchy))

(defun real-cpl (start hierarchy)
  "The ids of START's class precedence list in the real system. SBCL computes it when the class
is DEFINED, so one inconsistent class anywhere in HIERARCHY makes the definitions fail: then
the result is :INCONSISTENT."
  (handler-case
      (call-with-hierarchy
       hierarchy
       (lambda (names)
         (loop for name in (class-precedence-names (find-class (cdr (assoc start names))))
               for entry = (rassoc name names)
               when entry collect (car entry))))
    (error () :inconsistent)))
(deftest test-class-precedence-list-against-a-model
  ;; the diamond: D inherits from B and C, which inherit from A
  (check (equal (model-cpl 3 '((0) (1 0) (2 0) (3 1 2))) '(3 1 2 0)))
  (check (equal (real-cpl 3 '((0) (1 0) (2 0) (3 1 2))) '(3 1 2 0)))
  (check (equal (model-cpl 3 '((0) (1 0) (2 0) (3 2 1))) '(3 2 1 0)))     ; the written order decides
  ;; D wants B before C, E wants C before B, and F inherits from both: no order exists
  (let ((impossible '((0) (1 0) (2 0) (3 1 2) (4 2 1) (5 3 4))))
    (check (eq (model-cpl 5 impossible) :inconsistent))
    (check (eq (real-cpl 5 impossible) :inconsistent))
    ;; the failure is in the DEFINITION: the callback below does nothing with the classes
    (check (eq (handler-case (call-with-hierarchy impossible (lambda (names) names))
                 (error () :failed-while-defining))
               :failed-while-defining)))
  ;; two classes are ready at once (after 5 and 3, both 1 and 4), but here any sensible choice
  ;; gives the same list: this case has a tie that does not matter
  (check (equal (model-cpl 5 '((0) (1 0) (2 0) (3 1) (4 2) (5 3 4))) '(5 3 1 4 2 0)))
  (check (equal (real-cpl 5 '((0) (1 0) (2 0) (3 1) (4 2) (5 3 4))) '(5 3 1 4 2 0)))
  ;; a tie that DOES matter: after 5, 4 and 3 are placed, classes 1 and 2 are both ready. Class 3
  ;; is the placed class farthest to the right, and 1 is its superclass, so 1 comes first. (Taking
  ;; the first ready class in discovery order would give 2 first.) SBCL agrees with the rule.
  (check (equal (model-cpl 5 '((0) (1 0) (2 0) (3 1 0) (4 2 0) (5 4 3 2))) '(5 4 3 1 2 0)))
  (check (equal (real-cpl 5 '((0) (1 0) (2 0) (3 1 0) (4 2 0) (5 4 3 2))) '(5 4 3 1 2 0)))
  ;; the other half of the rule: after 5, 4 and 3, classes 1 and 2 tie again, but the placed
  ;; class farthest to the right, 3, has no ready superclass (its only superclass, 0, must wait
  ;; for 1 and 2), so the search goes on to the class before it, 4, whose superclass 1 is ready
  (check (equal (model-cpl 5 '((0) (1 0) (2 0) (3 0) (4 3 1 0) (5 4 2) (6 4 3 2))) '(5 4 3 1 2 0)))
  (check (equal (real-cpl 5 '((0) (1 0) (2 0) (3 0) (4 3 1 0) (5 4 2) (6 4 3 2))) '(5 4 3 1 2 0)))
  ;; the real list also holds STANDARD-OBJECT, an implementation class, and T, in that order
  (let ((names (class-precedence-names (find-class 'savings-account))))
    (check (equal (subseq names 0 2) '(savings-account account)))
    (check (member 'standard-object names))
    (check (eq (car (last names)) t)))
  ;; a class that is inconsistent makes the whole definition fail, even if the class we ask
  ;; about is not one of its ancestors
  (check (eq (real-cpl 1 '((0) (1 0) (2 0 1))) :inconsistent))
  (check (eq (model-cpl 2 '((0) (1 0) (2 0 1))) :inconsistent))
  (check (equal (model-cpl 1 '((0) (1 0) (2 0 1))) '(1 0)))
  ;; the generator must produce all the kinds of hierarchy the property needs, or the property
  ;; below would pass without testing them: consistent ones, inconsistent ones, and ones with
  ;; a class that has several superclasses (measured with this seed: 158, 42 and 122 of 200)
  (let ((rng (make-rng *property-seed*)) (consistent 0) (inconsistent 0) (multiple 0))
    (dotimes (i 200)
      (let ((hierarchy (random-hierarchy rng)))
        (if (hierarchy-consistent-p hierarchy) (incf consistent) (incf inconsistent))
        (when (some (lambda (entry) (rest (cdr entry))) hierarchy) (incf multiple))))
    (check (> consistent 100))
    (check (> inconsistent 10))
    (check (> multiple 40)))
  ;; the model against the real system on random hierarchies of up to seven classes: the
  ;; definitions fail exactly when some class is inconsistent, and otherwise the lists agree
  (check (let ((*property-trials* 80))
           (for-all ((case-data (lambda (rng)
                                  (let ((hierarchy (random-hierarchy rng)))
                                    (list hierarchy (random-below rng (length hierarchy)))))))
             (destructuring-bind (hierarchy start) case-data
               (if (hierarchy-consistent-p hierarchy)
                   (equal (model-cpl start hierarchy) (real-cpl start hierarchy))
                   (eq (real-cpl start hierarchy) :inconsistent)))))))
(defgeneric describe-quantity (x))
(defmethod describe-quantity ((x integer)) :integer)
(defmethod describe-quantity ((x (eql 0))) :zero)
(defmethod describe-quantity ((x real)) :real)

(defgeneric only-for-integers (x))
(defmethod only-for-integers ((x integer))
  (call-next-method))                          ; there is no next method
(deftest test-generic-functions
  ;; the most specific applicable method wins; an EQL specializer beats its class
  (check (eq (describe-quantity 0) :zero))
  (check (eq (describe-quantity 5) :integer))
  (check (eq (describe-quantity 2.5) :real))
  ;; no applicable method, and no next method, are errors
  (check (eq (handler-case (describe-quantity "x") (error () :no-method)) :no-method))
  (check (eq (handler-case (only-for-integers 1) (error () :no-next-method)) :no-next-method))
  ;; an :AROUND method decides whether the rest runs: without CALL-NEXT-METHOD nothing else does
  (defgeneric ch19-guarded (x))
  (defmethod ch19-guarded ((x integer)) :primary-ran)
  (defmethod ch19-guarded :around ((x integer)) (if (minusp x) :blocked (call-next-method)))
  (check (eq (ch19-guarded 5) :primary-ran))
  (check (eq (ch19-guarded -5) :blocked))
  ;; the form of an EQL specializer is EVALUATED: (EQL :RED) is fine, (EQL RED) looks for a variable
  (check (equal (safe-eval-outcome (lambda () (eval '(progn (defgeneric ch19-colour (x))
                                                           (defmethod ch19-colour ((x (eql :red))) :it-is-red)
                                                           (ch19-colour :red)))))
                '(:value :it-is-red)))
  (check (equal (safe-eval-outcome (lambda () (eval '(defmethod ch19-colour ((x (eql red))) :never)))) '(:error)))
  ;; a method with a different number of required arguments is not congruent
  (check (equal (safe-eval-outcome (lambda () (eval '(defmethod describe-quantity ((x integer) (y integer)) 1))))
                '(:error)))
  ;; defining a method with the same specializers and qualifiers replaces it
  (defgeneric ch19-replaceable (x))
  (defmethod ch19-replaceable ((x integer)) :first)
  (defmethod ch19-replaceable ((x integer)) :second)
  (check (eq (ch19-replaceable 1) :second))
  ;; FIND-METHOD and REMOVE-METHOD
  (defgeneric ch19-removable (x))
  (defmethod ch19-removable ((x integer)) :integer-method)
  (defmethod ch19-removable ((x number)) :number-method)
  (let ((method (find-method #'ch19-removable '() (list (find-class 'integer)))))
    (check (typep method 'method))
    (check (eq (ch19-removable 1) :integer-method))
    (remove-method #'ch19-removable method)
    (check (eq (ch19-removable 1) :number-method))))
(defparameter *qualifiers* '(:around :before :primary :after))

(defun random-method-table (rng hierarchy)
  "For each class id, the list of qualifiers it has a method for. Class 0 always has a primary
method, and every class inherits from it, so some primary method is always applicable."
  (loop for (id) in hierarchy
        collect (cons id (remove-if-not (lambda (qualifier)
                                          (or (and (= id 0) (eq qualifier :primary))
                                              (zerop (random-below rng 3))))
                                        *qualifiers*))))

(defun model-method-trace (cpl table)
  "The standard method combination: AROUND methods, most specific first; then BEFORE methods,
most specific first; then the PRIMARY methods in the chain of CALL-NEXT-METHOD; then AFTER
methods, most specific LAST. Every method records itself when it starts."
  (flet ((having (qualifier)
           (loop for id in cpl
                 when (member qualifier (cdr (assoc id table)))
                   collect id)))
    (append (mapcar (lambda (id) (list :around id)) (having :around))
            (mapcar (lambda (id) (list :before id)) (having :before))
            (mapcar (lambda (id) (list :primary id)) (having :primary))
            (mapcar (lambda (id) (list :after id)) (reverse (having :after))))))

(defun method-definition-form (generic class-name id qualifier)
  (let ((note `(ch17-note '(,qualifier ,id) nil)))
    (ecase qualifier
      (:around `(defmethod ,generic :around ((x ,class-name)) ,note (call-next-method)))
      (:before `(defmethod ,generic :before ((x ,class-name)) ,note))
      (:after `(defmethod ,generic :after ((x ,class-name)) ,note))
      (:primary `(defmethod ,generic ((x ,class-name))
                   ,note
                   (when (next-method-p) (call-next-method)))))))

(defun real-method-trace (hierarchy table start)
  "Define the classes and the methods of TABLE on a fresh generic function, call it on an
instance of START, and return the trace of the methods that ran."
  (call-with-hierarchy
   hierarchy
   (lambda (names)
     (let ((generic (make-symbol "GENERIC")))
       (eval `(defgeneric ,generic (x)))
       (loop for (id . qualifiers) in table
             do (dolist (qualifier qualifiers)
                  (eval (method-definition-form generic (cdr (assoc id names)) id qualifier))))
       (setf *ch17-trace* '())
       (funcall generic (make-instance (cdr (assoc start names))))
       (prog1 (reverse *ch17-trace*)
         (fmakunbound generic))))))
(deftest test-method-combination-against-a-model
  ;; one case by hand: the diamond, with a method of each kind on some classes
  (let ((table '((0 :primary :after) (1 :around :before :primary) (2 :before :after) (3 :around :primary))))
    (check (equal (model-method-trace '(3 1 2 0) table)
                  '((:around 3) (:around 1) (:before 1) (:before 2)
                    (:primary 3) (:primary 1) (:primary 0)
                    (:after 0) (:after 2))))
    (check (equal (real-method-trace '((0) (1 0) (2 0) (3 1 2)) table 3)
                  (model-method-trace '(3 1 2 0) table))))
  ;; the model against the real system on random hierarchies, tables and instances
  (check (let ((*property-trials* 40))
           (for-all ((case-data (lambda (rng)
                                  (let ((hierarchy (random-hierarchy rng)))
                                    (list hierarchy
                                          (random-method-table rng hierarchy)
                                          (random-below rng (length hierarchy)))))))
             (destructuring-bind (hierarchy table start) case-data
               (or (not (hierarchy-consistent-p hierarchy))
                   (equal (real-method-trace hierarchy table start)
                          (model-method-trace (model-cpl start hierarchy) table))))))))
(defun model-dispatch-trace (cpl1 cpl2 methods order)
  "METHODS lists (ID1 ID2), the classes each method is specialized on. A method is applicable
when its specializers are in the precedence lists of the two arguments. Methods are ordered by
the position of their specializer in the precedence list, comparing the first argument first
(ORDER :LEFT-TO-RIGHT) or the second argument first (:RIGHT-TO-LEFT)."
  (flet ((key (method)
           (let ((a (position (first method) cpl1)) (b (position (second method) cpl2)))
             (if (eq order :left-to-right) (list a b) (list b a)))))
    (let ((applicable (remove-if-not (lambda (method)
                                       (and (member (first method) cpl1)
                                            (member (second method) cpl2)))
                                     methods)))
      (mapcar (lambda (method) (list :method (first method) (second method)))
              (sort (copy-list applicable)
                    (lambda (m1 m2)
                      (destructuring-bind (a1 b1) (key m1)
                        (destructuring-bind (a2 b2) (key m2)
                          (or (< a1 a2) (and (= a1 a2) (< b1 b2)))))))))))

(defun real-dispatch-trace (hierarchy methods start1 start2 order)
  (call-with-hierarchy
   hierarchy
   (lambda (names)
     (let ((generic (make-symbol "GENERIC")))
       (eval `(defgeneric ,generic (x y)
                ,@(when (eq order :right-to-left) '((:argument-precedence-order y x)))))
       (loop for (id1 id2) in methods
             do (eval `(defmethod ,generic ((x ,(cdr (assoc id1 names))) (y ,(cdr (assoc id2 names))))
                         (ch17-note '(:method ,id1 ,id2) nil)
                         (when (next-method-p) (call-next-method)))))
       (setf *ch17-trace* '())
       (funcall generic
                (make-instance (cdr (assoc start1 names)))
                (make-instance (cdr (assoc start2 names))))
       (prog1 (reverse *ch17-trace*)
         (fmakunbound generic))))))
(deftest test-multiple-dispatch-against-a-model
  ;; by hand: with the first argument more significant, (1 0) runs before (0 1)
  (let ((methods '((0 0) (1 0) (0 1))) (cpl '(1 0)))
    (check (equal (model-dispatch-trace cpl cpl methods :left-to-right)
                  '((:method 1 0) (:method 0 1) (:method 0 0))))
    (check (equal (model-dispatch-trace cpl cpl methods :right-to-left)
                  '((:method 0 1) (:method 1 0) (:method 0 0)))))
  ;; the model against the real system, for both argument precedence orders
  (check (let ((*property-trials* 40))
           (for-all ((case-data (lambda (rng)
                                  (let* ((hierarchy (random-hierarchy rng))
                                         (n (length hierarchy))
                                         (pairs (remove-duplicates
                                                 (cons '(0 0)
                                                       (loop repeat (random-below rng 6)
                                                             collect (list (random-below rng n)
                                                                           (random-below rng n))))
                                                 :test #'equal)))
                                    (list hierarchy pairs
                                          (random-below rng n) (random-below rng n)
                                          (if (zerop (random-below rng 2))
                                              :left-to-right
                                              :right-to-left))))))
             (destructuring-bind (hierarchy pairs start1 start2 order) case-data
               (or (not (hierarchy-consistent-p hierarchy))
                   (equal (real-dispatch-trace hierarchy pairs start1 start2 order)
                          (model-dispatch-trace (model-cpl start1 hierarchy)
                                                (model-cpl start2 hierarchy)
                                                pairs order))))))))
(defclass tagged-base () ())
(defclass tagged-mid (tagged-base) ())
(defclass tagged-leaf (tagged-mid) ())

(defgeneric tags-of (x) (:method-combination list))
(defmethod tags-of list ((x tagged-base)) :base)
(defmethod tags-of list ((x tagged-mid)) :mid)
(defmethod tags-of list ((x tagged-leaf)) :leaf)

(defgeneric tags-of-reversed (x) (:method-combination list :most-specific-last))
(defmethod tags-of-reversed list ((x tagged-base)) :base)
(defmethod tags-of-reversed list ((x tagged-leaf)) :leaf)

(defgeneric total-cost (x) (:method-combination +))
(defmethod total-cost + ((x tagged-base)) 1)
(defmethod total-cost + ((x tagged-mid)) 10)
(defmethod total-cost + ((x tagged-leaf)) 100)

(defun slash-join (&rest parts)
  (format nil "~{~A~^/~}" parts))

;; A new combination from an operator: the short form of DEFINE-METHOD-COMBINATION.
(define-method-combination slash-join)

(defgeneric path-of (x) (:method-combination slash-join))
(defmethod path-of slash-join ((x tagged-base)) "base")
(defmethod path-of slash-join ((x tagged-mid)) "mid")
(defmethod path-of slash-join ((x tagged-leaf)) "leaf")
(deftest test-method-combinations
  (let ((leaf (make-instance 'tagged-leaf)) (mid (make-instance 'tagged-mid)))
    (check (equal (tags-of leaf) '(:leaf :mid :base)))                 ; most specific first
    (check (equal (tags-of mid) '(:mid :base)))
    (check (equal (tags-of-reversed leaf) '(:base :leaf)))             ; :MOST-SPECIFIC-LAST
    (check (= (total-cost leaf) 111))                                  ; all applicable methods, summed
    (check (= (total-cost mid) 11))
    (check (string= (path-of leaf) "leaf/mid/base"))
    (check (string= (path-of (make-instance 'tagged-base)) "base")))
  ;; with an operator combination, a method with no qualifier is an error
  (check (equal (safe-eval-outcome
                 (lambda ()
                   (eval '(progn (defgeneric ch19-plain (x) (:method-combination +))
                                 (defmethod ch19-plain ((x integer)) 1)
                                 (ch19-plain 1)))))
                '(:error))))
(defclass audited ()
  ((id :initarg :id :reader audited-id :initform 0)))

(defmethod initialize-instance :before ((object audited) &key)
  (ch17-note :init-before nil))
(defmethod initialize-instance :after ((object audited) &key)
  (ch17-note :init-after nil))
(defmethod shared-initialize :before ((object audited) slot-names &key)
  (declare (ignore slot-names))
  (ch17-note :shared-before nil))
(defmethod shared-initialize :after ((object audited) slot-names &key)
  (declare (ignore slot-names))
  (ch17-note :shared-after nil))
(defmethod reinitialize-instance :after ((object audited) &key)
  (ch17-note :reinit-after nil))
(deftest test-initialization-protocol
  (setf *ch17-trace* '())
  (let ((object (make-instance 'audited :id 7)))
    ;; MAKE-INSTANCE calls INITIALIZE-INSTANCE, whose primary method calls SHARED-INITIALIZE
    (check (equal (reverse *ch17-trace*) '(:init-before :shared-before :shared-after :init-after)))
    (check (= (audited-id object) 7))
    (setf *ch17-trace* '())
    (reinitialize-instance object :id 8)
    (check (equal (reverse *ch17-trace*) '(:shared-before :shared-after :reinit-after)))
    (check (= (audited-id object) 8)))
  ;; a method on INITIALIZE-INSTANCE must accept keyword arguments, because it is called with
  ;; the initargs; without &KEY it is not congruent with the generic function
  (check (equal (safe-eval-outcome (lambda () (eval '(defmethod initialize-instance :after ((object audited)) nil))))
                '(:error))))
(deftest test-class-redefinition-and-change-class
  ;; the classes are defined with EVAL, and removed afterwards, so that the test can be run again
  (unwind-protect
       (let ((*error-output* (make-broadcast-stream)))
         (eval '(defclass ch19-evolving () ((a :initarg :a))))
         (eval '(defclass ch19-other () ((a :initarg :a) (c :initform :fresh))))
         (eval '(defmethod update-instance-for-redefined-class :after
                    ((object ch19-evolving) added discarded plist &key)
                  (ch17-note (list :redefined added discarded plist) nil)))
         (eval '(defmethod update-instance-for-different-class :after
                    ((old ch19-evolving) (new ch19-other) &key)
                  (ch17-note :changed nil)))
         (let ((object (make-instance 'ch19-evolving :a 1)))
           ;; redefine the class: add a slot, drop none
           (eval '(defclass ch19-evolving () ((a :initarg :a) (b :initform 7))))
           (setf *ch17-trace* '())
           ;; the instance is updated when it is next used, not when the class changes
           (check (eql (slot-value object 'b) 7))
           (check (eql (slot-value object 'a) 1))
           (check (equal (reverse *ch17-trace*) '((:redefined (b) () ()))))
           ;; CHANGE-CLASS keeps the slots with the same name and initializes the new ones
           (setf *ch17-trace* '())
           (change-class object 'ch19-other)
           (check (eq (class-of object) (find-class 'ch19-other)))
           (check (eql (slot-value object 'a) 1))
           (check (eq (slot-value object 'c) :fresh))
           (check (equal (reverse *ch17-trace*) '(:changed)))))
    (setf (find-class 'ch19-evolving) nil
          (find-class 'ch19-other) nil)))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun accessor-name (class-name slot-name)
    "NAME-SLOT, interned in the package of CLASS-NAME, where whoever wrote the name will look."
    (let ((package (symbol-package class-name)))
      (unless package
        (error "ACCESSOR-NAME: ~S has no home package" class-name))
      (values (intern (format nil "~A-~A" class-name slot-name) package)))))

(defgeneric value= (a b)
  (:documentation "True when A and B are instances of the same value class with EQUALP slots."))

(defmethod value= (a b)
  (declare (ignore a b))
  nil)

(defmacro define-value-class (name &body slot-specs)
  "Define the class NAME with the slots (SLOT DEFAULT), the accessors NAME-SLOT, a PRINT-OBJECT
method, and a VALUE= method. The names the expansion introduces are gensyms."
  (let ((slots (mapcar #'first slot-specs)))
    (when (/= (length slots) (length (remove-duplicates slots)))
      (error "DEFINE-VALUE-CLASS ~S: duplicate slot names in ~S" name slots))
    (with-gensyms (object stream a b)
      `(progn
         (defclass ,name ()
           ,(mapcar (lambda (spec)
                      (destructuring-bind (slot default) spec
                        `(,slot :initarg ,(intern (symbol-name slot) :keyword)
                                :initform ,default
                                :accessor ,(accessor-name name slot))))
                    slot-specs))
         (defmethod print-object ((,object ,name) ,stream)
           (print-unreadable-object (,object ,stream :type t)
             (format ,stream "~{~S ~S~^ ~}"
                     (list ,@(loop for slot in slots
                                   append (list (intern (symbol-name slot) :keyword)
                                                `(slot-value ,object ',slot)))))))
         (defmethod value= ((,a ,name) (,b ,name))
           (and ,@(mapcar (lambda (slot)
                            `(equalp (slot-value ,a ',slot) (slot-value ,b ',slot)))
                          slots)))
         ',name))))

(define-value-class pixel (x 0) (y 0))

;; slots named like the macro's own variables, to show that nothing is captured
(define-value-class weird-record (a 1) (b 2) (object 3) (stream 4))
(deftest test-define-value-class
  (let ((p (make-instance 'pixel :x 1 :y 2)))
    (check (and (= (pixel-x p) 1) (= (pixel-y p) 2)))
    (check (= (pixel-x (make-instance 'pixel)) 0))                   ; the default
    (check (string= (princ-to-string p) "#<PIXEL :X 1 :Y 2>"))
    (check (value= p (make-instance 'pixel :x 1 :y 2)))
    (check (not (value= p (make-instance 'pixel :x 1 :y 3))))
    (setf (pixel-y p) 5)
    (check (= (pixel-y p) 5)))
  ;; instances of different classes are never equal, whatever their slots hold
  (check (not (value= (make-instance 'pixel) (make-instance 'weird-record))))
  ;; the slots called A, B, OBJECT, STREAM work, and print
  (let ((w (make-instance 'weird-record :a 10 :object 30)))
    (check (equal (list (weird-record-a w) (weird-record-b w) (weird-record-object w) (weird-record-stream w))
                  '(10 2 30 4)))
    (check (string= (princ-to-string w) "#<WEIRD-RECORD :A 10 :B 2 :OBJECT 30 :STREAM 4>"))
    (check (value= w (make-instance 'weird-record :a 10 :object 30))))
  ;; the slots are compared with EQUALP, so equal strings that are different objects are equal
  (check (value= (make-instance 'weird-record :a (copy-seq "text"))
                 (make-instance 'weird-record :a (copy-seq "text"))))
  (check (not (value= (make-instance 'weird-record :a "text")
                      (make-instance 'weird-record :a "other"))))
  ;; the expansion is checked: a duplicate slot is an error while the macro expands
  (check (eq (handler-case (progn (macroexpand-1 '(define-value-class dup (a 1) (a 2))) :accepted)
               (error () :rejected))
             :rejected))
  (check (eq (first (macroexpand-1 '(define-value-class tiny (z 0)))) 'progn))
  ;; the accessor is interned in the package of the CLASS NAME, not in the current package
  (with-scratch-package (package :use '(:common-lisp))
    (let ((name (intern "THING" package)))
      (check (eq (symbol-package (accessor-name name 'size)) package))
      (check (string= (symbol-name (accessor-name name 'size)) "THING-SIZE"))))
  ;; a class name without a package has nowhere to put its accessors
  (check (eq (handler-case (progn (accessor-name (make-symbol "NOPKG") 'x) :accepted)
                (error () :rejected))
             :rejected)))
