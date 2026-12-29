(in-package :cs)

(defun linear-position (item sequence &key (test #'eql) (key #'identity))
  "The index of the first element E of SEQUENCE with (TEST ITEM (KEY E)), or NIL."
  (if (listp sequence)
      (loop for element in sequence
            for i from 0
            when (funcall test item (funcall key element))
              return i)
      (loop for i below (length sequence)
            when (funcall test item (funcall key (elt sequence i)))
              return i)))

(defun sentinel-position (item vector)
  "Like (POSITION ITEM VECTOR) for a simple vector. DESTRUCTIVE while it runs: the last
slot is overwritten and then restored. Do not use on literal or shared vectors."
  (declare (type simple-vector vector))
  (let ((n (length vector)))
    (if (zerop n)
        nil
        (let ((last (svref vector (1- n))))
          (unwind-protect
               (progn
                 (setf (svref vector (1- n)) item)
                 (let ((i 0))
                   (loop until (eql (svref vector i) item)
                         do (incf i))
                   (cond ((< i (1- n)) i)
                         ((eql last item) i)
                         (t nil))))
            (setf (svref vector (1- n)) last))))))

(deftest test-linear-search
  (check (= (linear-position 3 '(1 2 3 3)) 2))
  (check (= (linear-position 3 #(1 2 3 3)) 2))
  (check (null (linear-position 9 '())))
  (check (null (linear-position 9 (vector))))
  (check (= (linear-position "b" '(("a" . 1) ("b" . 2)) :key #'car :test #'string=) 1))
  ;; The argument order of TEST is (item element), as in the standard.
  (check (= (linear-position 2 '(1 2 3) :test #'<) 2))
  (check (null (sentinel-position 1 (vector))))
  (check (for-all ((xs (gen-list (gen-integer 0 5) :max-length 8))
                   (x (gen-integer 0 6)))
           (let ((v (coerce xs 'simple-vector)))
             (and (eql (sentinel-position x v) (position x xs))
                  (eql (linear-position x xs) (position x xs))
                  (equalp v (coerce xs 'vector)))))))   ; restored
(defun partition-point (predicate low high)
  "The least integer I in [LOW, HIGH) satisfying the monotone PREDICATE, else HIGH."
  (assert (<= low high))
  (loop while (< low high)
        do (let ((mid (floor (+ low high) 2)))
             (if (funcall predicate mid)
                 (setf high mid)
                 (setf low (1+ mid)))))
  low)

(defun lower-bound (vector item &key (less #'<) (key #'identity))
  "The first index whose key is not less than ITEM; (LENGTH VECTOR) if none."
  (partition-point (lambda (i) (not (funcall less (funcall key (aref vector i)) item)))
                   0 (length vector)))

(defun upper-bound (vector item &key (less #'<) (key #'identity))
  "The first index whose key is greater than ITEM; (LENGTH VECTOR) if none."
  (partition-point (lambda (i) (funcall less item (funcall key (aref vector i))))
                   0 (length vector)))

(defun equal-range (vector item &key (less #'<) (key #'identity))
  "(values START END): the elements equivalent to ITEM are those in [START, END)."
  (values (lower-bound vector item :less less :key key)
          (upper-bound vector item :less less :key key)))

(defun sorted-position (vector item &key (less #'<) (key #'identity))
  "The first index of an element equivalent to ITEM in the sorted VECTOR, or NIL."
  (let ((i (lower-bound vector item :less less :key key)))
    (and (< i (length vector))
         (not (funcall less item (funcall key (aref vector i))))
         i)))

(deftest test-partition-point
  ;; Every size to 64 and every possible boundary: the answer and the probe bound.
  (loop for n from 0 to 64
        for worst = 0
        do (loop for boundary from 0 to n
                 do (let ((probes 0))
                      (check (= (partition-point (lambda (i) (incf probes) (>= i boundary))
                                                 0 n)
                                boundary))
                      (setf worst (max worst probes))))
           (check (= worst (integer-length n))))
  ;; A range that does not start at zero, including negative integers.
  (check (= (partition-point (lambda (i) (>= i -3)) -10 10) -3)))

(deftest test-bounds-against-counting
  (check (for-all ((xs (gen-list (gen-integer 0 6) :max-length 12))
                   (x (gen-integer -1 7)))
           (let ((v (coerce (sort (copy-list xs) #'<) 'vector)))
             (multiple-value-bind (start end) (equal-range v x)
               (and (= start (count-if (lambda (e) (< e x)) v))
                    (= end (count-if (lambda (e) (<= e x)) v))
                    (eql (sorted-position v x) (position x v)))))))
  ;; A different order and a key.
  (let ((v #(("pear" . 9) ("fig" . 4) ("plum" . 4) ("date" . 1))))
    (check (equal (multiple-value-list (equal-range v 4 :less #'> :key #'cdr)) '(1 3)))
    (check (= (sorted-position v 1 :less #'> :key #'cdr) 3))
    (check (null (sorted-position v 5 :less #'> :key #'cdr))))
  ;; The precondition is not checked: unsorted input gives a silent wrong answer.
  (check (null (sorted-position #(5 1 3) 5))))
(defun days-needed (weights capacity)
  "Days to ship WEIGHTS in order. CAPACITY must be at least the largest weight."
  (let ((days 0)
        (room 0))
    (dolist (w weights days)
      (when (> w room)
        (incf days)
        (setf room capacity))
      (decf room w))))

(defun minimum-capacity (weights days)
  "The least capacity that ships the positive integers WEIGHTS, in order, within DAYS >= 1."
  (check-type days (integer 1))
  (if (null weights)
      0
      (partition-point (lambda (c) (<= (days-needed weights c) days))
                       (reduce #'max weights)
                       (reduce #'+ weights))))

(defun floor-sqrt (n)
  "The integer square root of the natural number N, by search. (ISQRT is the standard one.)"
  (1- (partition-point (lambda (r) (> (* r r) n)) 0 (+ n 2))))

(deftest test-search-over-answers
  (check (= (minimum-capacity '(1 2 3 4 5 6 7 8 9 10) 5) 15))
  (check (= (minimum-capacity '() 3) 0))
  (check (= (minimum-capacity '(7) 1) 7))
  (check (for-all ((weights (gen-list (gen-integer 1 9) :max-length 8))
                   (days (gen-integer 1 5)))
           (= (minimum-capacity weights days)
              (if (null weights)
                  0
                  (loop for c from (reduce #'max weights)
                        when (<= (days-needed weights c) days) return c)))))
  (loop for n from 0 to 2000
        do (check (= (floor-sqrt n) (isqrt n))))
  (let ((big (expt 10 40)))
    (check (= (floor-sqrt big) (expt 10 20)))
    (check (= (floor-sqrt (1- big)) (1- (expt 10 20))))))
(defun gallop-point (predicate &optional limit)
  "The partition point of PREDICATE on [0, LIMIT). With no LIMIT, PREDICATE must become
true somewhere. Costs probes logarithmic in the ANSWER, not in LIMIT."
  (let ((low 0)
        (probe 0))
    (loop
      (when (and limit (>= probe limit))
        (return (partition-point predicate low limit)))
      (when (funcall predicate probe)
        (return (partition-point predicate low probe)))
      (setf low (1+ probe)
            probe (1+ (* 2 probe))))))

(deftest test-gallop
  (loop for answer from 0 to 300
        do (dolist (limit (list nil answer (+ answer 1) (+ answer 100)))
             (let ((probes 0))
               (check (= (gallop-point (lambda (i)
                                         (assert (or (null limit) (< i limit)))
                                         (incf probes)
                                         (>= i answer))
                                       limit)
                         answer))
               (check (<= probes (max 1 (* 2 (integer-length answer)))))))))
(defun bisect-root (function low high)
  "For doubles LOW < HIGH with (FUNCTION LOW) <= 0 < (FUNCTION HIGH), return two adjacent
(or equal-midpoint) doubles with the same property. HIGH - LOW must not overflow."
  (check-type low double-float)
  (check-type high double-float)
  (assert (< low high))
  (assert (and (<= (funcall function low) 0) (> (funcall function high) 0)))
  (loop
    (let ((mid (+ low (/ (- high low) 2))))
      (unless (< low mid high)
        (return (values low high)))
      (if (> (funcall function mid) 0)
          (setf high mid)
          (setf low mid)))))

(deftest test-bisect-root
  (flet ((f (x) (- (* x x) 2)))
    (multiple-value-bind (low high) (bisect-root #'f 0d0 2d0)
      (check (<= (f low) 0))
      (check (> (f high) 0))
      (check (< (- high low) 1d-15))
      (check (< (abs (- low (sqrt 2d0))) 1d-15))))
  (check (handler-case (progn (bisect-root #'identity 1d0 2d0) nil)
           (error () t))))
(defun interpolation-search (vector key)
  "For a sorted vector of integers: (values index-or-NIL probes)."
  (let ((low 0)
        (high (1- (length vector)))
        (probes 0))
    (loop
      (unless (and (<= low high)
                   (<= (aref vector low) key (aref vector high)))
        (return (values nil probes)))
      (let* ((a (aref vector low))
             (b (aref vector high))
             (mid (if (= a b)
                      low
                      (+ low (floor (* (- key a) (- high low)) (- b a))))))
        (incf probes)
        (let ((value (aref vector mid)))
          (cond ((= value key) (return (values mid probes)))
                ((< value key) (setf low (1+ mid)))
                (t (setf high (1- mid)))))))))

(deftest test-interpolation-search
  ;; Every set of keys drawn from 0..10 (all 2048, with all their gap patterns), every key.
  (check (loop for bits below (expt 2 11)
               for v = (coerce (loop for i below 11 when (logbitp i bits) collect i) 'vector)
               always (loop for x from -1 to 11
                            always (eql (interpolation-search v x) (position x v)))))
  ;; Duplicates: any occurrence will do.
  (check (for-all ((xs (gen-list (gen-integer 0 20) :max-length 12))
                   (x (gen-integer -1 21)))
           (let* ((v (coerce (sort (copy-list xs) #'<) 'vector))
                  (i (interpolation-search v x)))
             (if (find x v)
                 (and i (= (aref v i) x))
                 (null i)))))
  ;; Evenly spaced keys: the first guess is exact.
  (let ((even (coerce (loop for i below 1000 collect (* 7 i)) 'vector)))
    (check (equal (multiple-value-list (interpolation-search even (* 7 613))) '(613 1))))
  ;; Exponentially spaced keys: it crawls one position at a time.
  (let ((skewed (coerce (loop for i below 60 collect (expt 2 i)) 'vector)))
    (multiple-value-bind (index probes) (interpolation-search skewed (expt 2 50))
      (check (= index 50))
      (check (= probes 51)))
    (check (= (integer-length (length skewed)) 6))))
