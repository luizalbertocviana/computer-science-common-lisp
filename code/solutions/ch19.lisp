(in-package :cs)
;; 19.1
(defstruct (temperature (:constructor make-temperature (degrees &optional notes)))
  (degrees 0 :type real :read-only t)
  (notes '()))

(deftest test-solution-19-1
  (let ((a (make-temperature 20)) (b (make-temperature 20)))
    (check (not (equal a b)))                         ; EQUAL compares structures with EQ
    (check (equalp a b)))                             ; EQUALP looks inside
  (check (not (equalp (make-temperature 20) (make-temperature 21))))
  ;; a read-only slot has no SETF accessor
  (check (equal (safe-eval-outcome (lambda () (eval '(let ((x (make-temperature 1))) (setf (temperature-degrees x) 2) x))))
                '(:error)))
  ;; the copier is shallow: the copy shares the list, so changing the list through one changes both...
  (let* ((original (make-temperature 5 (list :outdoor)))
         (copy (copy-temperature original)))
    (check (eq (temperature-notes copy) (temperature-notes original)))
    (setf (car (temperature-notes copy)) :changed)
    (check (equal (temperature-notes original) '(:changed)))
    ;; ...but replacing the slot of the copy leaves the original alone
    (push :windy (temperature-notes copy))
    (check (equal (temperature-notes original) '(:changed)))
    (check (equal (temperature-notes copy) '(:windy :changed)))))
;; 19.2
(defclass animal () ())
(defclass dog (animal) ())
(defclass cat (animal) ())

(defgeneric speak (animal))
(defmethod speak :before ((animal animal)) (ch17-note :an-animal-is-about-to-speak nil))
(defmethod speak ((animal dog)) (ch17-note :dog nil) "Woof")
(defmethod speak ((animal cat)) (ch17-note :cat nil) "Meow")

(deftest test-solution-19-2
  (setf *ch17-trace* '())
  (check (string= (speak (make-instance 'dog)) "Woof"))
  (check (equal (reverse *ch17-trace*) '(:an-animal-is-about-to-speak :dog)))   ; the before method first
  (setf *ch17-trace* '())
  (check (string= (speak (make-instance 'cat)) "Meow"))
  (check (equal (reverse *ch17-trace*) '(:an-animal-is-about-to-speak :cat))))
;; 19.3
(deftest test-solution-19-3
  (let ((first '((0) (1 0) (2 0) (3 1) (4 2) (5 3 4)))
        (second '((0) (1 0) (2 1) (3 1) (4 3 2))))
    (check (equal (model-cpl 5 first) '(5 3 1 4 2 0)))
    (check (equal (real-cpl 5 first) '(5 3 1 4 2 0)))
    (check (equal (model-cpl 4 second) '(4 3 2 1 0)))
    (check (equal (real-cpl 4 second) '(4 3 2 1 0)))))
;; 19.4
(defun applicable-method-descriptions (generic &rest arguments)
  "The applicable methods of GENERIC for ARGUMENTS, most specific first, as
(QUALIFIERS SPECIALIZER-NAMES). COMPUTE-APPLICABLE-METHODS and METHOD-QUALIFIERS are standard;
METHOD-SPECIALIZERS is part of the MOP, so this is SBCL-SPECIFIC (package SB-MOP)."
  (mapcar (lambda (method)
            (list (method-qualifiers method)
                  (mapcar (lambda (specializer)
                            (if (typep specializer 'class) (class-name specializer) specializer))
                          #+sbcl (sb-mop:method-specializers method)
                          #-sbcl (error "needs the MOP of this implementation"))))
          (compute-applicable-methods generic arguments)))

(deftest test-solution-19-4
  (check (equal (applicable-method-descriptions #'monthly-fee (make-instance 'checking-account :owner "x"))
                '((nil (checking-account)) (nil (account)))))
  (check (equal (applicable-method-descriptions #'monthly-fee (make-instance 'savings-account :owner "x"))
                '((nil (savings-account)) (nil (account)))))
  (check (equal (applicable-method-descriptions #'tags-of (make-instance 'tagged-leaf))
                '(((list) (tagged-leaf)) ((list) (tagged-mid)) ((list) (tagged-base)))))
  (check (null (applicable-method-descriptions #'tags-of 5))))
;; 19.5
(defgeneric ex19-monthly-fee (account)
  (:documentation "A copy of MONTHLY-FEE with a trace in each method, so the test can see what runs."))
(defmethod ex19-monthly-fee ((account account)) (ch17-note :account-method nil) 5)
(defmethod ex19-monthly-fee ((account savings-account)) (ch17-note :savings-method nil) 0)
(defmethod ex19-monthly-fee :around ((account account))
  (if (equal (account-owner account) "staff")
      (progn (ch17-note :staff-around nil) 0)         ; no CALL-NEXT-METHOD: nothing else runs
      (call-next-method)))

(deftest test-solution-19-5
  (setf *ch17-trace* '())
  (check (= (ex19-monthly-fee (make-instance 'savings-account :owner "staff")) 0))
  (check (equal (reverse *ch17-trace*) '(:staff-around)))                 ; neither method ran
  (setf *ch17-trace* '())
  (check (= (ex19-monthly-fee (make-instance 'account :owner "Ann")) 5))
  (check (equal (reverse *ch17-trace*) '(:account-method)))
  (setf *ch17-trace* '())
  (check (= (ex19-monthly-fee (make-instance 'savings-account :owner "Ann")) 0))
  (check (equal (reverse *ch17-trace*) '(:savings-method))))
;; 19.6
(defun longest-string (&rest strings)
  "The first of STRINGS among the longest. The method combination passes the values most
specific first, so a tie goes to the most specific method."
  (reduce (lambda (best candidate) (if (> (length candidate) (length best)) candidate best))
          strings))

(define-method-combination longest-string)

(defgeneric longest-label (x) (:method-combination longest-string))
(defmethod longest-label longest-string ((x tagged-base)) "base")
(defmethod longest-label longest-string ((x tagged-mid)) "middle!")
(defmethod longest-label longest-string ((x tagged-leaf)) "leaf")

(defgeneric tied-label (x) (:method-combination longest-string))
(defmethod tied-label longest-string ((x tagged-base)) "abcd")
(defmethod tied-label longest-string ((x tagged-leaf)) "wxyz")

(deftest test-solution-19-6
  (check (string= (longest-label (make-instance 'tagged-leaf)) "middle!"))
  (check (string= (longest-label (make-instance 'tagged-base)) "base"))
  ;; the operator receives the values most specific first, so a tie is won by the most specific
  (check (string= (tied-label (make-instance 'tagged-leaf)) "wxyz")))
;; 19.7
(defmacro define-record (name &body slot-specs)
  "Define the class NAME with slots (SLOT DEFAULT &KEY READ-ONLY REQUIRED)."
  (let ((slots (mapcar #'first slot-specs)))
    (when (/= (length slots) (length (remove-duplicates slots)))
      (error "DEFINE-RECORD ~S: duplicate slot names in ~S" name slots))
    (dolist (spec slot-specs)
      (destructuring-bind (slot default &key read-only required) spec
        (declare (ignore read-only))
        (when (and required default)
          (error "DEFINE-RECORD ~S: slot ~S is required, so it cannot have the default ~S"
                 name slot default))))
    `(progn
       (defclass ,name ()
         ,(mapcar (lambda (spec)
                    (destructuring-bind (slot default &key read-only required) spec
                      `(,slot :initarg ,(intern (symbol-name slot) :keyword)
                              :initform ,(if required
                                             `(error "The slot ~S of ~S is required"
                                                     ',slot ',name)
                                             default)
                              ,(if read-only :reader :accessor) ,(accessor-name name slot))))
                  slot-specs))
       ',name)))

(define-record ex19-person
  (name nil :required t)
  (age 0)
  (id 7 :read-only t))

(deftest test-solution-19-7
  (let ((p (make-instance 'ex19-person :name "Ann")))
    (check (string= (ex19-person-name p) "Ann"))
    (check (= (ex19-person-age p) 0))
    (setf (ex19-person-age p) 41)
    (check (= (ex19-person-age p) 41))
    (check (= (ex19-person-id p) 7))
    ;; a read-only slot has a reader and no writer
    (check (fboundp 'ex19-person-id))
    (check (not (fboundp '(setf ex19-person-id)))))
  (check (eq (handler-case (make-instance 'ex19-person) (error () :rejected)) :rejected))   ; NAME is required
  (check (eq (handler-case (progn (macroexpand-1 '(define-record bad (x 1 :required t))) :accepted)
               (error () :rejected))
             :rejected))
  (check (eq (handler-case (progn (macroexpand-1 '(define-record dup (x 1) (x 2))) :accepted)
               (error () :rejected))
             :rejected))
  (check (eq (first (macroexpand-1 '(define-record fine (x nil :required t)))) 'progn)))
;; 19.8
(defun random-stop-table (rng hierarchy)
  "Like RANDOM-METHOD-TABLE, but each entry is (QUALIFIER . STOP), and an :AROUND or primary
method stops, that is does not call the next method, one time in four."
  (loop for (id . qualifiers) in (random-method-table rng hierarchy)
        collect (cons id (mapcar (lambda (qualifier)
                                   (cons qualifier
                                         (and (member qualifier '(:around :primary))
                                              (zerop (random-below rng 4)))))
                                 qualifiers))))

(defun model-trace-with-stops (cpl table)
  "An :AROUND method that stops ends everything. A primary method that stops ends the primary
chain, but the :AFTER methods still run."
  (let ((trace '()))
    (labels ((having (qualifier)
               (loop for id in cpl
                     for entry = (assoc qualifier (cdr (assoc id table)))
                     when entry collect (cons id (cdr entry))))
             (note (qualifier id) (push (list qualifier id) trace)))
      (dolist (method (having :around))
        (note :around (car method))
        (when (cdr method) (return-from model-trace-with-stops (nreverse trace))))
      (dolist (method (having :before)) (note :before (car method)))
      (dolist (method (having :primary))
        (note :primary (car method))
        (when (cdr method) (return)))
      (dolist (method (reverse (having :after))) (note :after (car method)))
      (nreverse trace))))

(defun stop-method-form (generic class-name id qualifier stop)
  (let ((note `(ch17-note '(,qualifier ,id) nil)))
    (ecase qualifier
      (:around `(defmethod ,generic :around ((x ,class-name)) ,note ,@(unless stop '((call-next-method)))))
      (:before `(defmethod ,generic :before ((x ,class-name)) ,note))
      (:after `(defmethod ,generic :after ((x ,class-name)) ,note))
      (:primary `(defmethod ,generic ((x ,class-name))
                   ,note
                   ,@(unless stop '((when (next-method-p) (call-next-method)))))))))

(defun real-trace-with-stops (hierarchy table start)
  (call-with-hierarchy
   hierarchy
   (lambda (names)
     (let ((generic (make-symbol "GENERIC")))
       (eval `(defgeneric ,generic (x)))
       (loop for (id . entries) in table
             do (loop for (qualifier . stop) in entries
                      do (eval (stop-method-form generic (cdr (assoc id names)) id qualifier stop))))
       (setf *ch17-trace* '())
       (funcall generic (make-instance (cdr (assoc start names))))
       (prog1 (reverse *ch17-trace*)
         (fmakunbound generic))))))

(deftest test-solution-19-8
  (let ((hierarchy '((0) (1 0))) (cpl '(1 0)))
    ;; a primary method that stops: the other primary does not run, the :after methods do
    (let ((table '((0 (:primary) (:after)) (1 (:primary . t) (:after)))))
      (check (equal (model-trace-with-stops cpl table) '((:primary 1) (:after 0) (:after 1))))
      (check (equal (real-trace-with-stops hierarchy table 1) '((:primary 1) (:after 0) (:after 1)))))
    ;; an :around method that stops: nothing else runs, not even the :before and :after methods
    (let ((table '((0 (:primary) (:before) (:after)) (1 (:around . t) (:before) (:after)))))
      (check (equal (model-trace-with-stops cpl table) '((:around 1))))
      (check (equal (real-trace-with-stops hierarchy table 1) '((:around 1))))))
  (check (let ((*property-trials* 40))
           (for-all ((case-data (lambda (rng)
                                  (let ((hierarchy (random-hierarchy rng)))
                                    (list hierarchy
                                          (random-stop-table rng hierarchy)
                                          (random-below rng (length hierarchy)))))))
             (destructuring-bind (hierarchy table start) case-data
               (or (not (hierarchy-consistent-p hierarchy))
                   (equal (real-trace-with-stops hierarchy table start)
                          (model-trace-with-stops (model-cpl start hierarchy) table))))))))
