(in-package :cs)

(defun optimal-sort-comparisons (n)
  "Minimum worst-case comparisons needed to sort N distinct values (practical for N <= 5)."
  (let* ((orders (coerce (all-orderings (iota-list n)) 'vector))
         (masks (loop for i from 1 to n
                      append (loop for j from (1+ i) to n
                                   collect (loop for order across orders
                                                 for bit from 0
                                                 when (< (position i order) (position j order))
                                                   sum (ash 1 bit)))))
         (memo (make-hash-table)))
    (labels ((solve (state)
               (if (<= (logcount state) 1)
                   0
                   (or (gethash state memo)
                       (setf (gethash state memo)
                             (loop for mask in masks
                                   for yes = (logand state mask)
                                   for no = (logandc2 state mask)
                                   unless (or (zerop yes) (zerop no))
                                     minimize (1+ (max (solve yes) (solve no)))))))))
      (solve (1- (ash 1 (length orders)))))))

(defun ceiling-log2 (n)
  (integer-length (1- n)))

(deftest test-optimal-sorting
  (let ((merge (merge-comparisons-table 5)))
    (loop for n from 1 to 5
          for best = (optimal-sort-comparisons n)
          do (check (= best (ceiling-log2 (factorial n))))
             (check (<= best (aref merge n))))
    (check (equal (loop for n from 1 to 5 collect (optimal-sort-comparisons n))
                  '(0 1 3 5 7)))
    ;; Merge sort is optimal up to n = 4 but uses 8 at n = 5.
    (check (= (aref merge 4) 5))
    (check (= (aref merge 5) 8))))
(defun min-and-max (list)
  "(values minimum maximum comparisons) for a non-empty list of reals."
  (let ((count 0)
        (low '())
        (high '()))
    (loop for rest on list by #'cddr
          do (if (cdr rest)
                 (destructuring-bind (a b &rest more) rest
                   (declare (ignore more))
                   (incf count)
                   (if (< a b)
                       (progn (push a low) (push b high))
                       (progn (push b low) (push a high))))
                 (progn (push (car rest) low) (push (car rest) high))))
    (flet ((scan (items better)
             (reduce (lambda (x y) (incf count) (if (funcall better y x) y x)) items)))
      (let ((minimum (scan low #'<))
            (maximum (scan high #'>)))
        (values minimum maximum count)))))

(deftest test-min-and-max
  (loop for n from 1 to 7
        do (dolist (input (all-orderings (iota-list n)))
             (multiple-value-bind (low high count) (min-and-max input)
               (check (= low 1))
               (check (= high n))
               (check (= count (if (= n 1) 0 (- (ceiling (* 3 n) 2) 2))))))))
(defun make-search-adversary (n)
  "Returns a probe function for positions 0..N-1. It answers :LOW (the key is to the
right), :HIGH (to the left) or :FOUND, always keeping the larger side possible."
  (let ((low 0)
        (high n))
    (lambda (i)
      (let ((left (max 0 (- (min i high) low)))
            (right (max 0 (- high (max (1+ i) low)))))
        (cond ((or (< i low) (>= i high)) (if (< i low) :low :high))
              ((= (- high low) 1) :found)
              ((>= right left) (setf low (1+ i)) :low)
              (t (setf high i) :high))))))

(defun probes-used (n choose)
  "Probes made before :FOUND by a searcher that picks positions with (CHOOSE low high)."
  (let ((probe (make-search-adversary n))
        (low 0)
        (high n))
    (loop for count from 1
          do (let ((i (funcall choose low high)))
               (ecase (funcall probe i)
                 (:found (return count))
                 (:low (setf low (1+ i)))
                 (:high (setf high i)))))))

(deftest test-search-adversary
  (loop for n from 1 to 300
        for bound = (integer-length n)
        do (check (= (probes-used n (lambda (low high) (floor (+ low high) 2))) bound))
           ;; Other strategies can only do as badly or worse.
           (check (>= (probes-used n (lambda (low high) (floor (+ low low high) 3))) bound))
           (check (= (probes-used n (lambda (low high) (declare (ignore high)) low)) n))))
