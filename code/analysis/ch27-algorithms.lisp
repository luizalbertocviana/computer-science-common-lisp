(in-package :cs)

(defun ram-check-program (program)
  "Signal an error unless every instruction of PROGRAM is well formed and every label exists."
  (dolist (instruction program program)
    (unless (symbolp instruction)
      (destructuring-bind (operator &optional a b) instruction
        (ecase operator
          ((:set :add :sub) (assert (and a (symbolp a) (typep b '(or symbol (integer 0))))))
          (:half (assert (and a (symbolp a))))
          (:jump (assert (member a program)))
          ((:jump-zero :jump-odd) (assert (member b program)))
          (:halt))))))

(defun ram-run (program inputs &key (fuel 100000))
  "Run PROGRAM with registers initialised from the alist INPUTS; unset registers are 0.
Returns (values register-reader steps status); STATUS is :HALTED or :OUT-OF-FUEL."
  (ram-check-program program)
  (let ((registers (make-hash-table))
        (pc program)
        (steps 0))
    (loop for (name . value) in inputs do (setf (gethash name registers) value))
    (flet ((ref (x) (if (integerp x) x (gethash x registers 0)))
           (done (status)
             (return-from ram-run
               (values (lambda (name) (gethash name registers 0)) steps status))))
      (loop
        (loop while (and pc (symbolp (first pc))) do (pop pc))   ; labels are free
        (unless pc (done :halted))
        (when (>= steps fuel) (done :out-of-fuel))
        (destructuring-bind (operator &optional a b) (pop pc)
          (incf steps)
          (ecase operator
            (:set (setf (gethash a registers) (ref b)))
            (:add (setf (gethash a registers) (+ (ref a) (ref b))))
            (:sub (setf (gethash a registers) (max 0 (- (ref a) (ref b)))))
            (:half (setf (gethash a registers) (floor (ref a) 2)))
            (:jump (setf pc (member a program)))
            (:jump-zero (when (zerop (ref a)) (setf pc (member b program))))
            (:jump-odd (when (oddp (ref a)) (setf pc (member b program))))
            (:halt (done :halted))))))))

(defparameter *ram-multiply-by-addition*
  '((:set r 0)
    top (:jump-zero b end)
    (:add r a)
    (:sub b 1)
    (:jump top)
    end (:halt)))

(defparameter *ram-multiply-by-halving*
  '((:set r 0)
    top (:jump-zero b end)
    (:jump-odd b add)
    (:jump double)
    add (:add r a)
    double (:add a a)
    (:half b)
    (:jump top)
    end (:halt)))

(defun ram-multiply (program a b)
  "(values product steps) for one of the two multiplication programs."
  (multiple-value-bind (register steps status)
      (ram-run program (list (cons 'a a) (cons 'b b)))
    (assert (eq status :halted))
    (values (funcall register 'r) steps)))

(deftest test-ram-multiplication
  (dotimes (a 20)
    (dotimes (b 40)
      (multiple-value-bind (product steps) (ram-multiply *ram-multiply-by-addition* a b)
        (check (= product (* a b)))
        (check (= steps (+ (* 4 b) 3))))
      (multiple-value-bind (product steps) (ram-multiply *ram-multiply-by-halving* a b)
        (check (= product (* a b)))
        (check (= steps (+ (* 6 (integer-length b)) 3)))))))

(deftest test-ram-limits
  (multiple-value-bind (register steps status) (ram-run '(top (:jump top)) '() :fuel 50)
    (declare (ignore register))
    (check (= steps 50))
    (check (eq status :out-of-fuel)))
  (check (handler-case (progn (ram-run '((:halt) (:jump nowhere)) '()) nil)
           (error () t)))
  (check (handler-case (progn (ram-run '((:frobnicate x)) '()) nil)
           (error () t))))
(defun all-lists (elements max-length)
  "Every list over ELEMENTS of length 0..MAX-LENGTH, shortest first."
  (loop with layer = (list '())
        for length from 0 to max-length
        append layer
        do (setf layer (loop for tail in layer
                             append (loop for e in elements collect (cons e tail))))))

(defun find-counterexample (algorithm instances postcondition &key (precondition (constantly t)))
  "The first instance satisfying PRECONDITION on which ALGORITHM signals an error or
returns an output rejected by POSTCONDITION. Returns (values instance found-p)."
  (dolist (x instances (values nil nil))
    (when (funcall precondition x)
      (unless (handler-case (funcall postcondition x (funcall algorithm x))
                (error () nil))
        (return (values x t))))))

(defun ordered-p (list)
  (loop for (a b) on list
        always (or (null b) (<= a b))))

(defun permutation-of-p (a b)
  "True when lists A and B hold the same elements with the same multiplicities."
  (and (= (length a) (length b))
       (every (lambda (x) (= (count x a) (count x b))) a)))

(defun weak-sorting-postcondition (input output)
  (declare (ignore input))
  (ordered-p output))

(defun sorting-postcondition (input output)
  (and (ordered-p output) (permutation-of-p input output)))

(deftest test-specifications
  (let ((instances (all-lists '(0 1 2) 4)))
    (check (= (length instances) (+ 1 3 9 27 81)))
    ;; A "sorting algorithm" that returns nothing satisfies the weak specification.
    (check (not (nth-value 1 (find-counterexample (constantly '()) instances
                                                  #'weak-sorting-postcondition))))
    (check (nth-value 1 (find-counterexample (constantly '()) instances
                                             #'sorting-postcondition)))
    ;; Removing duplicates while sorting is a subtler bug; the smallest witness has length 2.
    (multiple-value-bind (witness found)
        (find-counterexample (lambda (x) (sort (copy-list (remove-duplicates x)) #'<))
                             instances #'sorting-postcondition)
      (check found)
      (check (equal witness '(0 0))))
    (check (not (nth-value 1 (find-counterexample (lambda (x) (sort (copy-list x) #'<))
                                                  instances #'sorting-postcondition))))))

(deftest test-specification-edges
  ;; A crash counts as a counterexample.
  (check (nth-value 1 (find-counterexample (lambda (x) (declare (ignore x)) (error "boom"))
                                           '(()) (constantly t))))
  ;; Same elements, different multiplicities.
  (check (not (permutation-of-p '(0 0 1) '(0 1 1)))))

(defun diagonal-function (functions)
  "A 0/1 function that differs from the Ith of FUNCTIONS (each 0/1 valued) at I."
  (lambda (i)
    (if (< i (length functions))
        (- 1 (funcall (nth i functions) i))
        0)))

(deftest test-diagonal
  (let* ((functions (list (constantly 0) (constantly 1)
                          (lambda (n) (mod n 2)) (lambda (n) (if (< n 2) 1 0))))
         (d (diagonal-function functions)))
    (loop for f in functions
          for i from 0
          do (check (/= (funcall d i) (funcall f i))))))
(defun repeated-square (x k)
  (dotimes (i k x) (setf x (* x x))))

(deftest test-unit-cost-hides-size
  (loop for k from 0 to 16
        do (check (= (integer-length (repeated-square 2 k)) (1+ (expt 2 k))))))
