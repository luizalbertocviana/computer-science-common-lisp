(in-package :cs)

(defun increment-counter (bits)
  "Increment the little-endian bit vector BITS in place; return the number of flips."
  (let ((flips 0))
    (dotimes (i (length bits) flips)
      (incf flips)
      (cond ((= (bit bits i) 1) (setf (bit bits i) 0))
            (t (setf (bit bits i) 1) (return flips))))))

(defstruct (dtable (:constructor make-dtable ()))
  (store (vector))
  (size 0))

(defun dtable-capacity (table)
  (length (dtable-store table)))

(defun dtable-resize (table capacity)
  "Move the elements into a fresh store; return how many were moved."
  (let ((new (make-array capacity :initial-element nil)))
    (replace new (dtable-store table) :end2 (dtable-size table))
    (setf (dtable-store table) new)
    (dtable-size table)))

(defun dtable-push (table item)
  (let ((moved (if (= (dtable-size table) (dtable-capacity table))
                   (dtable-resize table (max 1 (* 2 (dtable-capacity table))))
                   0)))
    (setf (svref (dtable-store table) (dtable-size table)) item)
    (incf (dtable-size table))
    (1+ moved)))

(defun dtable-pop (table &key (shrink-divisor 4))
  "Remove the last element; return (values cost element)."
  (assert (plusp (dtable-size table)))
  (let ((item (svref (dtable-store table) (decf (dtable-size table)))))
    (setf (svref (dtable-store table) (dtable-size table)) nil)
    (values (if (<= (* shrink-divisor (dtable-size table)) (dtable-capacity table))
                (1+ (dtable-resize table (floor (dtable-capacity table) 2)))
                1)
            item)))

(defun dtable-potential (table)
  (let ((size (dtable-size table))
        (capacity (dtable-capacity table)))
    (if (>= (* 2 size) capacity)
        (- (* 2 size) capacity)
        (- (/ capacity 2) size))))

(deftest test-binary-counter
  (let ((bits (make-array 16 :element-type 'bit :initial-element 0))
        (total 0))
    (loop for n from 1 to 3000
          do (incf total (increment-counter bits))
             (check (= total (- (* 2 n) (logcount n)))))))

(deftest test-doubling-cost
  (let ((table (make-dtable))
        (total 0))
    (loop for n from 1 to 3000
          do (incf total (dtable-push table n))
             ;; n writes plus 1 + 2 + 4 + ... moves
             (check (= total (+ n (1- (expt 2 (integer-length (1- n))))))))))
(defun random-table-run (seed operations)
  "Random pushes and pops. Returns (values worst-amortized worst-actual lowest-potential
contents-agree-p)."
  (let ((rng (make-rng seed))
        (table (make-dtable))
        (model '())
        (worst-amortized 0)
        (worst-actual 0)
        (lowest 0)
        (agree t)
        (push-bias 7))
    (dotimes (i operations)
      (when (zerop (mod i 200))                ; alternate growing and shrinking phases
        (setf push-bias (- 10 push-bias)))
      (let* ((before (dtable-potential table))
             (cost (if (or (null model) (< (random-below rng 10) push-bias))
                       (progn (push i model) (dtable-push table i))
                       (multiple-value-bind (cost item) (dtable-pop table)
                         (unless (eql item (pop model)) (setf agree nil))
                         cost)))
             (after (dtable-potential table)))
        (setf worst-amortized (max worst-amortized (+ cost (- after before)))
              worst-actual (max worst-actual cost)
              lowest (min lowest after))
        (unless (and (= (dtable-size table) (length model))
                     (<= (dtable-size table) (dtable-capacity table)))
          (setf agree nil))))
    (values worst-amortized worst-actual lowest agree)))

(deftest test-potential-method
  (loop for seed from 1 to 20
        do (multiple-value-bind (amortized actual lowest agree)
               (random-table-run seed 2000)
             (check (<= amortized 3))
             (check (> actual 30))             ; expensive operations did happen
             (check (= lowest 0))
             (check agree))))
(defun alternating-cost (shrink-divisor)
  "Fill 1024 slots, push one more, then pop and push 100 times."
  (let ((table (make-dtable)))
    (dotimes (i 1025) (dtable-push table i))
    (loop repeat 100
          sum (+ (dtable-pop table :shrink-divisor shrink-divisor)
                 (dtable-push table 0)))))

(deftest test-thrashing
  (check (= (alternating-cost 4) 200))
  (check (> (alternating-cost 2) 100000)))
(defstruct (batch-queue (:constructor make-batch-queue ()))
  (front '())
  (back '()))

(defun batch-queue-add (queue item)
  (push item (batch-queue-back queue))
  1)

(defun batch-queue-remove (queue)
  "Return (values cost item); the queue must not be empty."
  (let ((cost 1))
    (unless (batch-queue-front queue)
      (incf cost (length (batch-queue-back queue)))
      (setf (batch-queue-front queue) (reverse (batch-queue-back queue))
            (batch-queue-back queue) '()))
    (assert (batch-queue-front queue))
    (values cost (pop (batch-queue-front queue)))))

(deftest test-batch-queue
  (let ((queue (make-batch-queue))
        (rng (make-rng 32))
        (model '())
        (total 0)
        (added 0))
    (dotimes (i 3000)
      (if (or (null model) (< (random-below rng 2) 1))
          (progn (incf total (batch-queue-add queue i))
                 (incf added)
                 (setf model (append model (list i))))
          (multiple-value-bind (cost item) (batch-queue-remove queue)
            (incf total cost)
            (check (eql item (pop model)))))
      ;; at most 3 units per element ever added
      (check (<= total (* 3 added))))))
