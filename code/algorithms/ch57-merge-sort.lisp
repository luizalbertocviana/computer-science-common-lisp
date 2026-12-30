(in-package :cs)

(defun merge-adjacent (vector start mid end buffer less key)
  "Stably merge the sorted runs [START,MID) and [MID,END) of VECTOR. BUFFER needs room for
MID - START elements. Returns the number of pairs inverted between the two runs."
  (replace buffer vector :start2 start :end2 mid)
  (let ((i 0)                  ; next unused element of BUFFER
        (left (- mid start))
        (j mid)                ; next unused element of the right run
        (out start)
        (inversions 0))
    (loop while (and (< i left) (< j end))
          do (if (funcall less (funcall key (aref vector j)) (funcall key (aref buffer i)))
                 (progn (setf (aref vector out) (aref vector j))
                        (incf j)
                        (incf inversions (- left i)))
                 (progn (setf (aref vector out) (aref buffer i))
                        (incf i)))
             (incf out))
    ;; Left-overs of the left run go at the end; those of the right are already there.
    (replace vector buffer :start1 out :start2 i :end2 left)
    inversions))
(defun merge-sort-vector (vector less &key (key #'identity) skip-sorted)
  "Sort VECTOR in place, stably. Returns (values VECTOR inversions). With SKIP-SORTED, two
runs already in order are not merged."
  (let ((buffer (make-array (floor (length vector) 2))))
    (labels ((walk (start end)
               (if (< (- end start) 2)
                   0
                   (let* ((mid (floor (+ start end) 2))
                          (below (+ (walk start mid) (walk mid end))))
                     (if (and skip-sorted
                              (not (funcall less (funcall key (aref vector mid))
                                            (funcall key (aref vector (1- mid))))))
                         below
                         (+ below (merge-adjacent vector start mid end buffer less key)))))))
      (values vector (walk 0 (length vector))))))
(defun bottom-up-merge-sort (vector less &key (key #'identity))
  "Merge runs of width 1, 2, 4, ... No recursion. Stable."
  (let ((n (length vector)))
    (loop with buffer = (make-array n)
          for width = 1 then (* 2 width)
          while (< width n)
          do (loop for start from 0 below (- n width) by (* 2 width)
                   do (merge-adjacent vector start (+ start width)
                                      (min n (+ start width width)) buffer less key)))
    vector))

(defun run-boundaries (vector less &key (key #'identity))
  "The starts of the maximal sorted runs of VECTOR, followed by its length."
  (let ((n (length vector)))
    (if (zerop n)
        (list 0)
        (cons 0 (loop for i from 1 to n
                      when (or (= i n)
                               (funcall less (funcall key (aref vector i))
                                        (funcall key (aref vector (1- i)))))
                        collect i)))))

(defun natural-merge-sort (vector less &key (key #'identity))
  "Merge the runs already present, neighbour with neighbour, until one is left. Stable."
  (let ((bounds (run-boundaries vector less :key key))
        (buffer (make-array (length vector))))
    (loop while (cddr bounds)          ; at least two runs
          do (setf bounds
                   (loop for tail = bounds then (cddr tail)
                         collect (first tail) into kept
                         while (cddr tail)
                         do (merge-adjacent vector (first tail) (second tail) (third tail)
                                            buffer less key)
                         finally (return
                                   ;; An odd run is left over: keep the final boundary.
                                   (if (rest tail)
                                       (append kept (list (second tail)))
                                       kept)))))
    vector))
(defun skipping-merge-sort (vector less &key (key #'identity))
  (merge-sort-vector vector less :key key :skip-sorted t))

(deftest test-merge-sorts
  (check (equal (run-boundaries #(1 4 2 3 0) #'<) '(0 2 4 5)))
  (check (equal (run-boundaries #(1 1 1) #'<) '(0 3)))
  (check (equal (run-boundaries #() #'<) '(0)))
  (check (for-all ((keys (gen-list (gen-integer 0 6) :max-length 40)))
           (let ((items (loop for k in keys for tag from 0 collect (cons k tag))))
             (loop for sorter in (list #'merge-sort-vector #'skipping-merge-sort
                                       #'bottom-up-merge-sort #'natural-merge-sort)
                   always (sorts-like-stable-sort-p sorter items)))))
  ;; Inversions, against the direct quadratic definition.
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30))
                   (skip (gen-integer 0 1)))
           (= (nth-value 1 (merge-sort-vector (coerce xs 'vector) #'<
                                              :skip-sorted (= skip 1)))
              (inversion-count xs #'<)))))
(defun merge-worst-formula (n)
  (let ((k (integer-length (1- n))))            ; the ceiling of log2 n
    (1+ (- (* n k) (expt 2 k)))))

(defun merge-worst-input (n)
  "A permutation of 0 .. N-1 that forces every merge to its maximum."
  (labels ((unmerge (values)
             (let ((size (length values)))
               (if (< size 2)
                   values
                   ;; Deal alternately, so both runs hold one of the two largest.
                   (concatenate 'vector
                                (unmerge (coerce (loop for i from 1 below size by 2
                                                       collect (svref values i))
                                                 'simple-vector))
                                (unmerge (coerce (loop for i from 0 below size by 2
                                                       collect (svref values i))
                                                 'simple-vector)))))))
    (unmerge (coerce (loop for i below n collect i) 'simple-vector))))

(deftest test-merge-comparison-theorems
  (let ((table (merge-comparisons-table 300)))
    (loop for n from 1 to 300
          do (check (= (aref table n) (merge-worst-formula n)))
             (check (= (comparisons-used #'merge-sort-vector (merge-worst-input n))
                       (merge-worst-formula n)))
             (check (= (comparisons-used #'merge-sort-vector
                                         (coerce (loop for i below n collect i) 'vector))
                       (loop for i below n sum (logcount i))))))
  ;; No permutation of up to 7 elements costs more than the formula.
  (loop for n from 1 to 7
        do (let ((worst 0))
             (map-permutations
              (lambda (list)
                (setf worst (max worst (comparisons-used #'merge-sort-vector
                                                         (coerce list 'vector)))))
              (loop for i below n collect i))
             (check (= worst (merge-worst-formula n)))))
  ;; Already sorted: the shortcuts need only n-1 comparisons.
  (let ((sorted (coerce (loop for i below 1000 collect i) 'vector)))
    (check (= (comparisons-used #'skipping-merge-sort sorted) 999))
    (check (= (comparisons-used #'natural-merge-sort sorted) 999)))
  ;; Natural merge sort with r runs: one scan, then at most ceiling(log2 r) rounds.
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 40)))
           (let* ((v (coerce xs 'vector))
                  (runs (1- (length (run-boundaries v #'<)))))
             (<= (comparisons-used #'natural-merge-sort v)
                 (+ (max 0 (1- (length v)))
                    (* (length v) (integer-length (max 0 (1- runs))))))))))

(deftest test-merge-comparison-table
  (let ((v (shuffled-vector 1000 1)))
    (check (equal (list (comparisons-used #'merge-sort-vector v)
                        (comparisons-used #'skipping-merge-sort v)
                        (comparisons-used #'bottom-up-merge-sort v)
                        (comparisons-used #'natural-merge-sort v))
                  '(8723 9409 8719 9247)))))
(defun external-merge-sort (numbers memory fan-in)
  "Simulate sorting reals with room for MEMORY of them, merging FAN-IN runs at a time.
Returns (values sorted passes); a pass reads and writes all the data once."
  (check-type memory (integer 1))
  (check-type fan-in (integer 2))
  (let ((runs (loop with rest = numbers
                    while rest
                    collect (sort (loop repeat memory
                                        while rest
                                        collect (pop rest))
                                  #'<)))
        (passes (if numbers 1 0)))
    (loop while (rest runs)
          do (incf passes)
             (setf runs (loop while runs
                              collect (merge-many (loop repeat fan-in
                                                        while runs
                                                        collect (pop runs))))))
    (values (first runs) passes)))

(deftest test-external-merge-sort
  (check (for-all ((xs (gen-list (gen-integer 0 99) :max-length 60))
                   (memory (gen-integer 1 8))
                   (fan-in (gen-integer 2 5)))
           (multiple-value-bind (sorted passes) (external-merge-sort xs memory fan-in)
             (let ((initial (ceiling (length xs) memory)))
               (and (equal sorted (sort (copy-list xs) #'<))
                    (= passes (if (null xs)
                                  0
                                  (1+ (loop for p from 0
                                            when (>= (expt fan-in p) initial)
                                              return p))))))))))
