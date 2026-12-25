(in-package :cs)

(defun cost-summary (cost inputs)
  "(values best average worst) of the function COST over the non-empty list INPUTS,
all inputs weighted equally. The average is an exact rational if the costs are."
  (assert inputs)
  (let ((costs (mapcar cost inputs)))
    (values (reduce #'min costs)
            (/ (reduce #'+ costs) (length costs))
            (reduce #'max costs))))

(defun iota-list (n)
  (loop for i from 1 to n collect i))

(defun all-orderings (list)
  (let ((result '()))
    (map-permutations (lambda (p) (push p result)) list)
    (nreverse result)))

(defun linear-search-comparisons (key list)
  (let ((count 0))
    (dolist (x list count)
      (incf count)
      (when (eql x key) (return count)))))

(defun insertion-sort-comparisons (list)
  (let ((v (coerce list 'vector))
        (count 0))
    (loop for i from 1 below (length v)
          for x = (aref v i)
          do (let ((j i))
               (loop while (and (> j 0)
                                (progn (incf count) (> (aref v (1- j)) x)))
                     do (setf (aref v j) (aref v (1- j)))
                        (decf j))
               (setf (aref v j) x)))
    count))

(defun quicksort-comparisons (list)
  "Comparisons made by first-element-pivot quicksort, one per non-pivot element."
  (if (null list)
      0
      (let ((pivot (first list)))
        (+ (length (rest list))
           (quicksort-comparisons (remove-if-not (lambda (x) (< x pivot)) (rest list)))
           (quicksort-comparisons (remove-if (lambda (x) (< x pivot)) (rest list)))))))

(defun quicksort-average-formula (n)
  (- (* 2 (1+ n) (harmonic-number n)) (* 4 n)))

(deftest test-linear-search-cases
  (loop for n from 1 to 30
        for list = (iota-list n)
        do (multiple-value-bind (best average worst)
               (cost-summary (lambda (key) (linear-search-comparisons key list)) list)
             (check (= best 1))
             (check (= average (/ (1+ n) 2)))
             (check (= worst n)))
           (check (= (linear-search-comparisons 0 list) n))))

(deftest test-sorting-cases
  (loop for n from 1 to 7
        for inputs = (all-orderings (iota-list n))
        do (multiple-value-bind (best average worst)
               (cost-summary #'insertion-sort-comparisons inputs)
             (check (= best (1- n)))
             (check (= worst (binomial n 2)))
             (check (= average (- (+ (/ (* n (1- n)) 4) n) (harmonic-number n)))))
           (multiple-value-bind (best average worst)
               (cost-summary #'quicksort-comparisons inputs)
             (check (<= best average worst))
             (check (= worst (binomial n 2)))
             (check (= average (quicksort-average-formula n))))
           ;; The sorted input is a worst case for this pivot rule.
           (check (= (quicksort-comparisons (iota-list n)) (binomial n 2)))))
(defun expected-search-cost (probabilities)
  "Expected comparisons when the Ith list element is requested with the Ith probability."
  (assert (= 1 (reduce #'+ probabilities)))
  (loop for p in probabilities
        for i from 1
        sum (* i p)))

(deftest test-distribution-matters
  (let* ((probabilities '(1/20 2/5 1/20 3/10 1/5))
         (costs (mapcar #'expected-search-cost (all-orderings probabilities)))
         (descending (sort (copy-list probabilities) #'>)))
    (check (= (expected-search-cost '(1/5 1/5 1/5 1/5 1/5)) 3))
    (check (= (expected-search-cost descending) (reduce #'min costs)))
    (check (< (expected-search-cost descending) 3 (reduce #'max costs))))
  ;; Weights that do not sum to 1 are rejected.
  (check (handler-case (progn (expected-search-cost '(1/2 1/4)) nil)
           (error () t))))
