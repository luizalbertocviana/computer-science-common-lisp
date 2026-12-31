(in-package :cs)

(defun k-smallest-unordered (vector k)
  "Destructive on a copy: the K smallest reals of VECTOR, in no particular order."
  (let ((v (copy-seq vector)))
    (when (< 0 k (length v))
      (quickselect v (1- k) #'<))
    (subseq v 0 (min k (length v)))))

(defun introselect (vector k less)
  (let ((budget (* 2 (integer-length (length vector)))))
    (quickselect vector k less
                 :pivot (lambda (v start end less key)
                          (if (plusp budget)
                              (progn (decf budget)
                                     (median-of-three-pivot v start end less key))
                              (median-of-medians-pivot v start end less key))))))

(defun linear-weighted-median (items)
  (let ((v (coerce items 'vector))
        (half (/ (reduce #'+ items :key #'cdr) 2))
        (rule (random-pivot-rule 13))
        (start 0)
        (end (length items))
        (before 0))                     ; weight left of START
    (loop
      (multiple-value-bind (low high)
          (three-way-partition v start end (funcall rule v start end #'< #'car) #'< #'car)
        (let* ((below (loop for i from start below low sum (cdr (aref v i))))
               (same (loop for i from low below high sum (cdr (aref v i)))))
          (cond ((>= (+ before below) half) (setf end low))
                ((>= (+ before below same) half) (return (car (aref v low))))
                (t (incf before (+ below same))
                   (setf start high))))))))

(deftest test-solutions-62
  (check (for-all ((xs (gen-non-empty-list (gen-integer 0 20) 40))
                   (r (gen-integer 0 1000)))
           (let* ((v (coerce xs 'vector))
                  (k (mod r (length xs)))
                  (sorted (sort (copy-list xs) #'<))
                  (items (loop for x in xs for i from 0 collect (cons x (1+ (mod i 5))))))
             (and (equal (sort (coerce (k-smallest-unordered v k) 'list) #'<)
                         (subseq sorted 0 k))
                  (equalp v (coerce xs 'vector))
                  (= (introselect (copy-seq v) k #'<) (nth k sorted))
                  (= (linear-weighted-median items) (weighted-median items))))))
  ;; Against the adversary the fallback keeps the cost down.
  (let ((selector (lambda (vector less) (introselect vector 999 less))))
    (multiple-value-bind (input comparisons) (antiquicksort selector 2000)
      (check (= (comparisons-used selector input) comparisons))
      (check (< comparisons (* 60 2000))))))
