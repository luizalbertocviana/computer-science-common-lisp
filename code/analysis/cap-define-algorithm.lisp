(in-package :cs)

(define-condition contract-violation (error)
  ((algorithm :initarg :algorithm :reader contract-violation-algorithm)
   (kind :initarg :kind :reader contract-violation-kind)
   (form :initarg :form :reader contract-violation-form))
  (:report (lambda (c stream)
             (format stream "~S: ~(~A~) failed: ~S"
                     (contract-violation-algorithm c)
                     (contract-violation-kind c)
                     (contract-violation-form c)))))

(defstruct algorithm-record
  name parameters requires ensures invariants cost traced-name)

(defvar *algorithms* (make-hash-table))

(defun find-algorithm (name)
  (values (gethash name *algorithms*)))

(defun demand (ok algorithm kind form)
  (unless ok
    (error 'contract-violation :algorithm algorithm :kind kind :form form)))

(defun snapshot (value)
  (if (vectorp value) (copy-seq value) value))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun parse-algorithm (forms)
    "Split FORMS into (values requires result-variable ensures cost declarations body)."
    (let ((requires t) (result (gensym "RESULT")) (ensures t) (cost nil) (seen '()))
      (loop while (and (consp (first forms))
                       (member (first (first forms)) '(:requires :ensures :cost)))
            do (destructuring-bind (key &rest arguments) (pop forms)
                 (when (member key seen)
                   (error "DEFINE-ALGORITHM: ~S given twice" key))
                 (push key seen)
                 (ecase key
                   (:requires (destructuring-bind (form) arguments (setf requires form)))
                   (:cost (destructuring-bind (form) arguments (setf cost form)))
                   (:ensures (destructuring-bind ((variable) form) arguments
                               (setf result variable ensures form))))))
      (when (and (consp (first forms)) (keywordp (first (first forms))))
        (error "DEFINE-ALGORITHM: unknown clause ~S" (first (first forms))))
      (values requires result ensures cost forms)))

  (defun checkpoint-invariants (form)
    "The invariants of the CHECKPOINT forms written literally in FORM. A plain tree
search: it does not see checkpoints produced by other macros."
    (cond ((atom form) '())
          ((eq (first form) 'quote) '())
          ((eq (first form) 'checkpoint) (list (second form)))
          (t (loop for tail on form
                   append (checkpoint-invariants (car tail))
                   while (listp (cdr tail))))))

  (defun lambda-list-arguments (lambda-list)
    (dolist (item lambda-list lambda-list)
      (unless (and (symbolp item) (not (member item lambda-list-keywords)))
        (error "DEFINE-ALGORITHM: only required parameters are supported, not ~S" item)))))

(defmacro define-algorithm (name lambda-list &body forms)
  (lambda-list-arguments lambda-list)
  (multiple-value-bind (requires result ensures cost body) (parse-algorithm forms)
    (let ((traced (intern (format nil "~A-TRACED" (symbol-name name))
                          (symbol-package name))))
      (with-gensyms (units trace)
        `(progn
           (defun ,name ,lambda-list
             (demand ,requires ',name :requires ',requires)
             (let ((,result
                     (macrolet ((tick () nil)
                                (checkpoint (invariant &rest variables)
                                  (declare (ignore variables))
                                  `(when *check-invariants*
                                     (demand ,invariant ',',name :invariant ',invariant))))
                       (block ,name ,@body))))
               (when *check-invariants*
                 (demand ,ensures ',name :ensures ',ensures))
               ,result))
           (defun ,traced ,lambda-list
             (demand ,requires ',name :requires ',requires)
             (let ((,units 0)
                   (,trace '()))
               (let ((,result
                       (macrolet ((tick () '(incf ,units))
                                  (checkpoint (invariant &rest variables)
                                    `(progn
                                       (demand ,invariant ',',name :invariant ',invariant)
                                       (push (list ,@(loop for v in variables
                                                           collect `(cons ',v (snapshot ,v))))
                                             ,',trace))))
                         (block ,name ,@body))))
                 (demand ,ensures ',name :ensures ',ensures)
                 ,@(when cost
                     `((demand (<= ,units ,cost) ',name :cost ',cost)))
                 (values ,result ,units (nreverse ,trace)))))
           (setf (gethash ',name *algorithms*)
                 (make-algorithm-record :name ',name :parameters ',lambda-list
                                        :requires ',requires :ensures ',ensures
                                        :invariants ',(checkpoint-invariants body)
                                        :cost ',cost :traced-name ',traced))
           ',name)))))
(define-algorithm contract-search (v key)
  (:requires (ordered-p (coerce v 'list)))
  (:ensures (index) (if index (= (aref v index) key) (not (find key v))))
  (:cost (integer-length (length v)))
  (let ((low 0) (high (length v)))
    (loop while (< low high)
          do (checkpoint (or (not (find key v)) (find key v :start low :end high))
                         low high)
             (tick)
             (let ((mid (floor (+ low high) 2)))
               (cond ((= (aref v mid) key) (return-from contract-search mid))
                     ((< (aref v mid) key) (setf low (1+ mid)))
                     (t (setf high mid)))))
    nil))

;; The trace must hold a copy: V changes after the checkpoint.
(define-algorithm zero-first (v)
  (checkpoint t v)
  (setf (aref v 0) 0)
  v)

;; A wrong cost claim: linear search does not run in logarithmic time.
(define-algorithm overclaimed-search (v key)
  (:cost (integer-length (length v)))
  (dotimes (i (length v))
    (tick)
    (when (eql (aref v i) key) (return-from overclaimed-search i))))

;; A wrong postcondition on some inputs, and a user variable named UNITS.
(define-algorithm careless-maximum (numbers)
  (:requires (consp numbers))
  (:ensures (m) (= m (reduce #'max numbers)))
  (let ((units 0))
    (dolist (x numbers units)
      (tick)
      (setf units (max units x)))))

(defun violation-kind (thunk)
  (handler-case (progn (funcall thunk) nil)
    (contract-violation (c) (contract-violation-kind c))))

(deftest test-capstone-search
  (let ((*check-invariants* t))
    (dolist (list (all-lists '(1 3 5 7) 5))
      (when (ordered-p list)
        (let ((v (coerce list 'vector)))
          (loop for key from 0 to 8
                do (multiple-value-bind (index cost trace) (contract-search-traced v key)
                     (check (eql index (contract-search v key)))
                     (check (<= cost (integer-length (length v))))
                     (check (= cost (length trace))))))))
    (multiple-value-bind (index cost trace) (contract-search-traced #(1 3 5 7 9) 9)
      (check (= index 4))
      (check (= cost 2))
      (check (equal trace '(((low . 0) (high . 5)) ((low . 3) (high . 5))))))))

(deftest test-capstone-violations
  (check (equalp (third (multiple-value-list (zero-first-traced (vector 5 6))))
                 (list (list (cons 'v (vector 5 6))))))
  (check (handler-case
             (progn (macroexpand-1 '(define-algorithm f (x) (:cost 1) (:cost 2) x)) nil)
           (error () t)))
  (let ((*check-invariants* t))
    (check (eq (violation-kind (lambda () (contract-search #(3 1) 1))) :requires))
    (check (eq (violation-kind (lambda () (overclaimed-search-traced #(1 2 3 4 5 6 7 8) 8)))
               :cost))
    ;; The plain version makes no cost claim at run time.
    (check (= (overclaimed-search #(1 2 3 4 5 6 7 8) 8) 7))
    (check (= (careless-maximum '(2 9 4)) 9))
    (check (= (nth-value 1 (careless-maximum-traced '(2 9 4))) 3))
    (check (eq (violation-kind (lambda () (careless-maximum '(-5 -2)))) :ensures)))
  (check (algorithm-record-cost (find-algorithm 'contract-search)))
  (check (equal (algorithm-record-invariants (find-algorithm 'contract-search))
                '((or (not (find key v)) (find key v :start low :end high)))))
  (check (eq (algorithm-record-traced-name (find-algorithm 'contract-search))
             'contract-search-traced))
  (check (handler-case
             (progn (macroexpand-1 '(define-algorithm f (x) (:ensure (r) t) x)) nil)
           (error () t)))
  (check (handler-case
             (progn (macroexpand-1 '(define-algorithm f (&optional x) x)) nil)
           (error () t))))
