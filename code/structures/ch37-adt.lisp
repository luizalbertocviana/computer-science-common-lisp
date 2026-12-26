(in-package :cs)

(defun first-disagreement (operations make-subject model-step initial-model)
  "MAKE-SUBJECT returns a fresh function from an operation to an observation.
MODEL-STEP takes (model operation) and returns (values new-model observation).
Returns the index of the first operation whose observations differ, or NIL."
  (let ((subject (funcall make-subject))
        (state initial-model))
    (loop for operation in operations
          for index from 0
          do (multiple-value-bind (next expected) (funcall model-step state operation)
               (unless (equal expected
                              (handler-case (funcall subject operation)
                                (error () :signalled)))
                 (return index))
               (setf state next)))))

(defun shrink-operations (operations fails-p)
  "Delete single operations while (FAILS-P list) stays true."
  (loop
    (let ((smaller (loop for i below (length operations)
                         for candidate = (append (subseq operations 0 i)
                                                 (nthcdr (1+ i) operations))
                         when (funcall fails-p candidate) return (list candidate))))
      (if smaller
          (setf operations (first smaller))
          (return operations)))))

(defun random-operations (rng count names limit)
  "COUNT operations of the form (NAME ARGUMENT) with 0 <= ARGUMENT < LIMIT."
  (loop repeat count
        collect (list (nth (random-below rng (length names)) names)
                      (random-below rng limit))))
(defun set-model-step (items operation)
  (destructuring-bind (name x) operation
    (ecase name
      (:add (values (adjoin x items) nil))
      (:remove (values (remove x items) nil))
      (:member (values items (and (member x items) t)))
      (:size (values items (length items))))))

(defun sorted-insert (x list)
  "Insert X into a strictly increasing list, without duplicating it."
  (cond ((or (null list) (< x (first list))) (cons x list))
        ((= x (first list)) list)
        (t (cons (first list) (sorted-insert x (rest list))))))

(defun strictly-increasing-p (list)
  "Representation invariant of the sorted-list set."
  (loop for (a b) on list
        always (or (null b) (< a b))))

(defun make-sorted-set-subject ()
  (let ((items '()))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (prog1 (ecase name
                 (:add (setf items (sorted-insert x items)) nil)
                 (:remove (setf items (remove x items)) nil)
                 (:member (and (member x items) t))
                 (:size (length items)))
          (assert (strictly-increasing-p items)))))))

(defun make-bit-set-subject ()
  "A set of integers 0..63 as a bit vector."
  (let ((bits (make-array 64 :element-type 'bit :initial-element 0)))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:add (setf (bit bits x) 1) nil)
          (:remove (setf (bit bits x) 0) nil)
          (:member (= (bit bits x) 1))
          (:size (count 1 bits)))))))

(defun make-duplicating-set-subject ()
  "Deliberately wrong: :ADD stores duplicates, so :SIZE lies."
  (let ((items '()))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:add (push x items) nil)
          (:remove (setf items (remove x items)) nil)
          (:member (and (member x items) t))
          (:size (length items)))))))

(deftest test-set-invariant
  (check (strictly-increasing-p '(1 2 5)))
  (check (not (strictly-increasing-p '(1 1 2))))
  (check (not (strictly-increasing-p '(2 1)))))

(deftest test-set-representations
  (let ((rng (make-rng 37)))
    (dotimes (trial 100)
      (let ((operations (random-operations rng 60 '(:add :remove :member :size) 8)))
        (dolist (make (list #'make-sorted-set-subject #'make-bit-set-subject))
          (check (not (first-disagreement operations make #'set-model-step '()))))))))

(deftest test-shrinking-finds-the-bug
  (flet ((fails-p (operations)
           (first-disagreement operations #'make-duplicating-set-subject
                               #'set-model-step '())))
    (let ((operations (random-operations (make-rng 1) 200 '(:add :remove :member :size) 4)))
      (check (fails-p operations))
      (let ((small (shrink-operations operations #'fails-p)))
        (check (= (length small) 3))
        (check (equal (mapcar #'first small) '(:add :add :size)))
        (check (= (second (first small)) (second (second small))))))))
(defgeneric stk-push (item stack))
(defgeneric stk-pop (stack) (:documentation "Remove and return the top, or :EMPTY."))
(defgeneric stk-size (stack))

(defclass list-stack () ((items :initform '())))
(defclass vector-stack ()
  ((items :initform (make-array 2 :adjustable t :fill-pointer 0))))

(defmethod stk-push (item (s list-stack)) (push item (slot-value s 'items)))
(defmethod stk-pop ((s list-stack))
  (if (slot-value s 'items) (pop (slot-value s 'items)) :empty))
(defmethod stk-size ((s list-stack)) (length (slot-value s 'items)))

(defmethod stk-push (item (s vector-stack))
  (vector-push-extend item (slot-value s 'items)))
(defmethod stk-pop ((s vector-stack))
  (with-slots (items) s
    (if (zerop (fill-pointer items)) :empty (vector-pop items))))
(defmethod stk-size ((s vector-stack)) (fill-pointer (slot-value s 'items)))

(defun stack-subject (class)
  (lambda ()
    (let ((s (make-instance class)))
      (lambda (operation)
        (destructuring-bind (name x) operation
          (ecase name
            (:push (stk-push x s) nil)
            (:pop (stk-pop s))
            (:size (stk-size s))))))))

(defun stack-model-step (items operation)
  (destructuring-bind (name x) operation
    (ecase name
      (:push (values (cons x items) nil))
      (:pop (if items
                (values (rest items) (first items))
                (values items :empty)))
      (:size (values items (length items))))))

(deftest test-stack-representations
  (let ((rng (make-rng 38)))
    (dotimes (trial 100)
      (let ((operations (random-operations rng 50 '(:push :pop :size) 5)))
        (dolist (class '(list-stack vector-stack))
          (check (not (first-disagreement operations (stack-subject class)
                                          #'stack-model-step '()))))))))
