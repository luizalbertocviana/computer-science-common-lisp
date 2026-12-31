(in-package :cs)

(defun gen-non-empty-list (element max-length)
  "Like GEN-LIST, with at least one element."
  (let ((rest (gen-list element :max-length (1- max-length))))
    (lambda (rng)
      (cons (funcall element rng) (funcall rest rng)))))

(defun quickselect (vector k less &key (key #'identity)
                                       (pivot #'median-of-three-pivot)
                                       (partition #'three-way-partition)
                                       (start 0) (end (length vector)))
  "Return the element of VECTOR that sorting [START,END) would put at index K.
DESTRUCTIVE: rearranges the range; afterwards nothing left of K is greater than it and
nothing right of K is smaller."
  (assert (and (<= start k) (< k end)))
  (loop while (> (- end start) 1)
        do (multiple-value-bind (left-end right-start)
               (funcall partition vector start end
                        (funcall pivot vector start end less key) less key)
             (cond ((< k left-end) (setf end left-end))
                   ((>= k right-start) (setf start right-start))
                   (t (return)))))
  (aref vector k))

(defun partitioned-at-p (vector k less)
  (let ((x (aref vector k)))
    (and (loop for i below k never (funcall less x (aref vector i)))
         (loop for i from (1+ k) below (length vector)
               never (funcall less (aref vector i) x)))))

(deftest test-quickselect
  (check (for-all ((xs (gen-non-empty-list (gen-integer 0 9) 40))
                   (r (gen-integer 0 1000)))
           (let ((k (mod r (length xs)))
                 (sorted (sort (copy-list xs) #'<)))
             (loop for partition in (list #'lomuto-partition #'hoare-partition
                                          #'three-way-partition)
                   always (let* ((v (coerce xs 'vector))
                                 (x (quickselect v k #'< :partition partition)))
                            (and (= x (nth k sorted))
                                 (partitioned-at-p v k #'<)
                                 (equal (sort (coerce v 'list) #'<) sorted)))))))
  (check (handler-case (progn (quickselect (vector 1 2) 2 #'<) nil) (simple-error () t))))
(defun quickselect-average (n k)
  "Knuth's expected comparisons to select rank K (from 1) of N."
  (* 2 (+ (* (1+ n) (harmonic-number n))
          (- (* (- (+ n 3) k) (harmonic-number (- (1+ n) k))))
          (- (* (+ k 2) (harmonic-number k)))
          n 3)))

(deftest test-quickselect-average
  (loop for n from 1 to 7
        do (loop for k from 1 to n
                 do (let ((total 0)
                          (orders 0))
                      (map-permutations
                       (lambda (list)
                         (incf orders)
                         (incf total
                               (comparisons-used
                                (lambda (v less)
                                  (quickselect v (1- k) less :partition #'lomuto-partition
                                                             :pivot #'last-pivot))
                                (coerce list 'vector))))
                       (loop for i below n collect i))
                      (check (= (/ total orders) (quickselect-average n k)))))))
(defun median-of-medians-pivot (vector start end less key)
  "A pivot rule. Moves the group medians to the front of the range and returns the
index of their lower median."
  (let ((medians 0))
    (loop for group from start below end by 5
          do (let ((size (min 5 (- end group))))
               (insertion-sort-vector
                (make-array size :element-type (array-element-type vector)
                                 :displaced-to vector :displaced-index-offset group)
                less :key key)
               (rotatef (aref vector (+ start medians))
                        (aref vector (+ group (floor (1- size) 2))))
               (incf medians)))
    (let ((target (+ start (floor (1- medians) 2))))
      (quickselect vector target less :key key :pivot #'median-of-medians-pivot
                                      :start start :end (+ start medians))
      target)))

(defun deterministic-select (vector k less &key (key #'identity))
  "QUICKSELECT with a worst case linear in the length. Destructive."
  (quickselect vector k less :key key :pivot #'median-of-medians-pivot))
(defun larger-side-after-pivot (vector rule)
  "Choose a pivot by RULE, partition a copy of VECTOR, and return the larger side."
  (let* ((v (copy-seq vector))
         (n (length v)))
    (multiple-value-bind (left-end right-start)
        (three-way-partition v 0 n (funcall rule v 0 n #'< #'identity) #'< #'identity)
      (max left-end (- n right-start)))))

(deftest test-median-of-medians
  (check (for-all ((xs (gen-non-empty-list (gen-integer 0 30) 80))
                   (r (gen-integer 0 1000)))
           (let ((k (mod r (length xs))))
             (= (deterministic-select (coerce xs 'vector) k #'<)
                (nth k (sort (copy-list xs) #'<))))))
  ;; The guarantee: neither side exceeds 7n/10 + 2.
  (loop for n from 1 to 600
        do (dolist (input (list (shuffled-vector n n)
                                (coerce (loop for i below n collect i) 'vector)
                                (coerce (loop for i from n downto 1 collect i) 'vector)))
             (check (<= (larger-side-after-pivot input #'median-of-medians-pivot)
                        (+ (floor (* 7 n) 10) 2))))))
(defun median-selector (pivot)
  "A function of (VECTOR LESS) that finds the lower median using the PIVOT rule."
  (lambda (vector less)
    (quickselect vector (floor (1- (length vector)) 2) less :pivot pivot)))

(defun selection-costs (input)
  (list (comparisons-used #'merge-sort-vector input)
        (comparisons-used (median-selector #'median-of-three-pivot) input)
        (comparisons-used (median-selector #'median-of-medians-pivot) input)))

(deftest test-selection-costs
  (check (equal (selection-costs (shuffled-vector 1001 1)) '(8671 5637 4908)))
  ;; An adversary (Chapter 58) against each rule.
  (multiple-value-bind (input cheap)
      (antiquicksort (median-selector #'median-of-three-pivot) 2000)
    (declare (ignore input))
    (check (> cheap (* 100 2000))))
  (multiple-value-bind (input guaranteed)
      (antiquicksort (median-selector #'median-of-medians-pivot) 2000)
    (check (= (comparisons-used (median-selector #'median-of-medians-pivot) input)
              guaranteed))
    (check (< guaranteed (* 30 2000))))
  ;; The same promise, through the function callers use.
  (check (< (nth-value 1 (antiquicksort
                          (lambda (vector less) (deterministic-select vector 999 less))
                          2000))
            (* 30 2000))))
(defun second-largest (vector less)
  "The second largest of at least two elements, by knockout tournament."
  (assert (>= (length vector) 2))
  ;; A player is (value . values-it-has-beaten).
  (let ((players (map 'list #'list vector)))
    (loop while (rest players)
          do (setf players
                   (loop for (a b) on players by #'cddr
                         collect (cond ((null b) a)
                                       ((funcall less (car a) (car b))
                                        (push (car a) (cdr b))
                                        b)
                                       (t (push (car b) (cdr a))
                                          a)))))
    ;; The runner-up lost to the champion, so it is among those it beat.
    (let ((beaten (cdr (first players))))
      (reduce (lambda (x y) (if (funcall less x y) y x)) beaten))))

(deftest test-second-largest
  (loop for n from 2 to 200
        do (let ((input (shuffled-vector n n))
                 (comparisons 0))
             (check (= (second-largest input (lambda (a b) (incf comparisons) (< a b)))
                       (- n 2)))
             (check (<= comparisons (+ n (ceiling-log2 n) -2)))))
  (check (= (second-largest #(5 5 1) #'<) 5)))
(defun weighted-median (items)
  "ITEMS is a non-empty list of (value . positive-weight). By sorting: O(n log n)."
  (let ((half (/ (reduce #'+ items :key #'cdr) 2))
        (sum 0))
    (loop for (value . weight) in (sort (copy-list items) #'< :key #'car)
          do (incf sum weight)
          when (>= sum half)
            return value)))

(deftest test-weighted-median
  (check (= (weighted-median '((10 . 1) (20 . 1) (30 . 5))) 30))
  (check (= (weighted-median '((3 . 1) (1 . 1))) 1))
  ;; With unit weights it is the lower median.
  (check (for-all ((xs (gen-non-empty-list (gen-integer 0 20) 30)))
           (= (weighted-median (mapcar (lambda (x) (cons x 1)) xs))
              (nth (floor (1- (length xs)) 2) (sort (copy-list xs) #'<))))))
