(in-package :cs)

(defun counting-sort-integers (vector high)
  "A new vector: the integers of VECTOR, each in [0, HIGH], in order."
  (let ((counts (make-array (1+ high) :initial-element 0))
        (result (make-array (length vector)))
        (out 0))
    (loop for x across vector
          do (incf (aref counts x)))
    (loop for value from 0 to high
          do (loop repeat (aref counts value)
                   do (setf (aref result out) value)
                      (incf out)))
    result))
(defun count-starts (vector key low high)
  "A vector S of length HIGH-LOW+2: S[j] counts the elements whose key is below LOW+j."
  (let ((starts (make-array (+ (- high low) 2) :initial-element 0)))
    (loop for x across vector
          do (let ((k (funcall key x)))
               (unless (and (integerp k) (<= low k high))
                 (error "Key ~S is not an integer in [~D, ~D]." k low high))
               (incf (aref starts (1+ (- k low))))))
    (loop for j from 1 below (length starts)
          do (incf (aref starts j) (aref starts (1- j))))
    starts))

(defun counting-sort (vector &key (key #'identity) low high)
  "A new vector holding the elements of VECTOR in order of their integer keys. Stable.
LOW and HIGH default to the least and greatest key present. VECTOR is not modified."
  (if (zerop (length vector))
      (vector)
      (let* ((low (or low (loop for x across vector minimize (funcall key x))))
             (high (or high (loop for x across vector maximize (funcall key x))))
             (next (count-starts vector key low high))
             (result (make-array (length vector))))
        (loop for x across vector
              do (let ((j (- (funcall key x) low)))
                   (setf (aref result (aref next j)) x)
                   (incf (aref next j))))
        result)))
(defun counting-sorter (vector less &key (key #'identity))
  "COUNTING-SORT with the argument list of the comparison sorts; LESS is ignored."
  (declare (ignore less))
  (counting-sort vector :key key))

(deftest test-counting-sort
  (check (equalp (count-starts #(3 1 3 0 1) #'identity 0 3) #(0 1 3 3 5)))
  (check (equalp (counting-sort #()) #()))
  (check (equalp (counting-sort-integers #() 5) #()))
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30)))
           (let ((expected (coerce (sort (copy-list xs) #'<) 'vector))
                 (input (coerce xs 'vector)))
             (and (equalp (counting-sort-integers input 9) expected)
                  (equalp (counting-sort input) expected)
                  (equalp (counting-sort input :low -3 :high 12) expected)
                  (equalp input (coerce xs 'vector))))))       ; untouched
  ;; Stability, with negative keys.
  (check (for-all ((keys (gen-list (gen-integer -4 4) :max-length 30)))
           (sorts-like-stable-sort-p
            #'counting-sorter (loop for k in keys for tag from 0 collect (cons k tag)))))
  ;; Keys outside the stated range, or not integers, are refused BY OUR CHECK:
  ;; SIMPLE-ERROR, not whatever an out-of-bounds array access would signal.
  (dolist (bad (list (lambda () (counting-sort #(1 5) :low 0 :high 4))
                     (lambda () (counting-sort #(-1 2) :low 0 :high 4))
                     (lambda () (counting-sort #(1 3/2 2)))))
    (check (handler-case (progn (funcall bad) nil) (simple-error () t)))))
(defun american-flag-sort (vector low high &key (key #'identity))
  "Sort VECTOR in place by integer keys in [LOW, HIGH]. Not stable.
Returns (values VECTOR exchanges)."
  (let* ((starts (count-starts vector key low high))
         (next (copy-seq starts))
         (exchanges 0))
    (loop for block from 0 to (- high low)
          do (loop while (< (aref next block) (aref starts (1+ block)))
                   do (let* ((here (aref next block))
                             (home (- (funcall key (aref vector here)) low)))
                        (cond ((= home block)
                               (incf (aref next block)))
                              (t
                               (rotatef (aref vector here) (aref vector (aref next home)))
                               (incf (aref next home))
                               (incf exchanges))))))
    (values vector exchanges)))

(deftest test-american-flag-sort
  (check (for-all ((keys (gen-list (gen-integer -3 6) :max-length 30)))
           (let ((items (coerce (loop for k in keys for tag from 0 collect (cons k tag))
                                'vector)))
             (multiple-value-bind (v exchanges)
                 (american-flag-sort (copy-seq items) -3 6 :key #'car)
               (and (equal (map 'list #'car v) (sort (copy-list keys) #'<))
                    ;; The same records, none lost or duplicated.
                    (equalp (counting-sort v :key #'cdr) items)
                    (<= exchanges (length keys)))))))
  ;; Nothing to move, and one pair to swap.
  (check (= (nth-value 1 (american-flag-sort (vector 0 0 1 2) 0 2)) 0))
  (check (= (nth-value 1 (american-flag-sort (vector 1 0) 0 1)) 1))
  (check (not (for-all ((keys (gen-list (gen-integer 0 2) :max-length 8)))
                (sorts-like-stable-sort-p
                 (lambda (v less &key key)
                   (declare (ignore less))
                   (values (american-flag-sort v 0 2 :key key)))
                 (loop for k in keys for tag from 0 collect (cons k tag)))))))
(defun adjacency-rows (vertex-count edges)
  "EDGES is a list of (from . to). Returns (values STARTS TARGETS): the successors of V
are TARGETS from (AREF STARTS V) below (AREF STARTS (1+ V)), in the order given."
  (let ((edges (coerce edges 'vector)))
    (values (count-starts edges #'car 0 (1- vertex-count))
            (map 'vector #'cdr
                 (counting-sort edges :key #'car :low 0 :high (1- vertex-count))))))

(deftest test-adjacency-rows
  (multiple-value-bind (starts targets)
      (adjacency-rows 4 '((2 . 0) (0 . 1) (2 . 3) (0 . 2)))
    (check (equalp starts #(0 2 2 4 4)))
    (check (equalp targets #(1 2 0 3))))
  (multiple-value-bind (starts targets) (adjacency-rows 3 '())
    (check (equalp starts #(0 0 0 0)))
    (check (equalp targets #()))))
