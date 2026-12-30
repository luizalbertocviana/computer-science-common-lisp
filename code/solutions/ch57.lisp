(in-package :cs)

(defun hybrid-merge-sort (vector less cutoff)
  (let ((buffer (make-array (floor (length vector) 2))))
    (labels ((walk (start end)
               (if (<= (- end start) (max 1 cutoff))
                   (replace vector (insertion-sort-vector (subseq vector start end) less)
                            :start1 start)
                   (let ((mid (floor (+ start end) 2)))
                     (walk start mid)
                     (walk mid end)
                     (merge-adjacent vector start mid end buffer less #'identity)))))
      (walk 0 (length vector))
      vector)))

(defun counter-merge-sort (list less)
  "Stable and destructive; never asks for the length."
  (let ((slots (make-array 64 :initial-element nil)))
    (loop while list
          do (let ((carry list))
               (setf list (cdr list)
                     (cdr carry) nil)
               (loop for k from 0
                     while (svref slots k)
                     do (setf carry (merge-lists (svref slots k) carry less)
                              (svref slots k) nil)
                     finally (setf (svref slots k) carry))))
    (let ((result nil))
      (loop for run across slots           ; higher slots hold older elements
            when run do (setf result (merge-lists run result less)))
      result)))

(defun count-double-inversions (sequence)
  "Pairs i < j with a[i] > 2 a[j], for reals."
  (let* ((vector (map 'vector #'identity sequence))
         (buffer (make-array (floor (length vector) 2))))
    (labels ((walk (start end)
               (if (< (- end start) 2)
                   0
                   (let* ((mid (floor (+ start end) 2))
                          (count (+ (walk start mid) (walk mid end)))
                          (j mid))
                     (loop for i from start below mid
                           do (loop while (and (< j end)
                                               (> (aref vector i) (* 2 (aref vector j))))
                                    do (incf j))
                              (incf count (- j mid)))
                     (merge-adjacent vector start mid end buffer #'< #'identity)
                     count))))
      (walk 0 (length vector)))))

(defun merge-in-place (vector start mid end less)
  (when (and (< start mid) (< mid end))
    (let (m1 m2 past)
      (if (>= (- mid start) (- end mid))
          (progn (setf m1 (floor (+ start mid) 2))
                 (setf m2 (partition-point
                           (lambda (i) (not (funcall less (aref vector i) (aref vector m1))))
                           mid end))
                 (setf past m2))
          (progn (setf m2 (floor (+ mid end) 2))
                 (setf m1 (partition-point
                           (lambda (i) (funcall less (aref vector m2) (aref vector i)))
                           start mid))
                 (setf past (1+ m2))))
      ;; Rotate [M1,PAST) so that the part from MID comes first.
      (reverse-range vector m1 mid)
      (reverse-range vector mid past)
      (reverse-range vector m1 past)
      (let ((pivot (+ m1 (- m2 mid))))
        (merge-in-place vector start m1 pivot less)
        (merge-in-place vector (1+ pivot) past end less))))
  vector)

(deftest test-solutions-57
  (check (for-all ((keys (gen-list (gen-integer 0 5) :max-length 40))
                   (cutoff (gen-integer 0 10))
                   (split (gen-integer 0 40)))
           (let* ((items (loop for k in keys for tag from 0 collect (cons k tag)))
                  (less (lambda (a b) (< (car a) (car b))))
                  (expected (stable-sort (copy-list items) less))
                  (mid (min split (length items)))
                  (runs (concatenate 'vector
                                     (stable-sort (subseq items 0 mid) less)
                                     (stable-sort (subseq items mid) less))))
             (and (equal (coerce (hybrid-merge-sort (coerce items 'vector) less cutoff) 'list)
                         expected)
                  (equal (counter-merge-sort (copy-list items) less) expected)
                  (equal (coerce (merge-in-place runs 0 mid (length runs) less) 'list)
                         expected)))))
  (check (for-all ((xs (gen-list (gen-integer -9 9) :max-length 30)))
           (= (count-double-inversions xs)
              (loop for tail on xs
                    sum (count-if (lambda (y) (> (car tail) (* 2 y))) (cdr tail)))))))
