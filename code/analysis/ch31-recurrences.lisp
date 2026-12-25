(in-package :cs)

(defun master-solve (a b d &optional (k 0))
  "Solve T(n) = A T(n/B) + n^D (log n)^K. Returns (case exponent log-power);
the exponent is D, or the list (:LOG B A) standing for log base B of A."
  (check-type a (integer 1))
  (check-type b (integer 2))
  (check-type d (integer 0))
  (check-type k (integer 0))
  (let ((critical (expt b d)))
    (cond ((> a critical) (list 1 (list :log b a) 0))
          ((= a critical) (list 2 d (1+ k)))
          (t (list 3 d k)))))

(defun recurrence-on-powers (a b m f &optional (t1 1))
  "T(b^M) for T(n) = A T(n/B) + F(n, j), where n = b^j, and T(1) = T1."
  (let ((value t1))
    (loop for j from 1 to m
          do (setf value (+ (* a value) (funcall f (expt b j) j))))
    value))

(defun master-ratio (a b d k m)
  "T(b^M) divided by the theorem's predicted growth at b^M, exactly."
  (let ((value (recurrence-on-powers a b m (lambda (n j) (* (expt n d) (expt j k))))))
    (destructuring-bind (case exponent log-power) (master-solve a b d k)
      (declare (ignore exponent))
      (/ value
         (if (= case 1)
             (expt a m)                       ; n^(log_b a) = a^m
             (* (expt b (* m d)) (expt m log-power)))))))

(deftest test-master-cases
  (check (equal (master-solve 7 2 2) '(1 (:log 2 7) 0)))     ; Strassen's recurrence
  (check (equal (master-solve 2 2 1) '(2 1 1)))              ; merge sort
  (check (equal (master-solve 1 2 0) '(2 0 1)))              ; binary search
  (check (equal (master-solve 3 2 2) '(3 2 0)))
  (check (equal (master-solve 4 2 2 1) '(2 2 2))))

(deftest test-master-ratios-stay-bounded
  ;; Constants from the proof would do; [1/8, 8] is enough for these parameters.
  (loop for (a b d k) in '((7 2 2 0) (8 2 2 1) (2 2 1 0) (1 2 0 0) (4 2 2 1)
                           (9 3 2 2) (3 2 2 0) (2 3 1 1) (1 2 1 0))
        do (loop for m from 4 to 60
                 do (check (<= 1/8 (master-ratio a b d k m) 8)))))
(deftest test-gap-recurrence
  (loop for m from 1 to 60
        do (check (= (recurrence-on-powers 2 2 m (lambda (n j) (/ n j)))
                     (* (expt 2 m) (+ 1 (harmonic-number m)))))))
(defun tabulate-recurrence (limit step)
  "A vector T with T[0] = 0 and T[n] = (funcall STEP table n) for 1 <= n <= LIMIT."
  (let ((table (make-array (1+ limit) :initial-element 0)))
    (loop for n from 1 to limit
          do (setf (aref table n) (funcall step table n)))
    table))

(defun merge-comparisons-table (limit)
  "Worst-case merge sort comparisons."
  (tabulate-recurrence
   limit (lambda (table n)
           (if (= n 1)
               0
               (+ (aref table (floor n 2)) (aref table (ceiling n 2)) (1- n))))))

(defun selection-shape-table (limit)
  "T(n) = T(n/5) + T(7n/10) + n, with floors."
  (tabulate-recurrence
   limit (lambda (table n)
           (+ (aref table (floor n 5)) (aref table (floor (* 7 n) 10)) n))))

(deftest test-uneven-recurrences
  (let ((merge (merge-comparisons-table 3000))
        (select (selection-shape-table 3000)))
    (loop for n from 1 to 3000
          for ceiling-log = (integer-length (1- n))
          do (check (= (aref merge n) (1+ (- (* n ceiling-log) (expt 2 ceiling-log)))))
             (check (<= n (aref select n) (* 10 n))))))
