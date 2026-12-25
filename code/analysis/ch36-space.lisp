(in-package :cs)

(defun cache-misses (trace &key (lines 16) (line-size 8) (ways lines))
  "Misses of an LRU cache with LINES lines in sets of WAYS, over the addresses of TRACE."
  (assert (zerop (mod lines ways)))
  (let* ((set-count (/ lines ways))
         (sets (make-array set-count :initial-element '()))
         (misses 0))
    (funcall trace
             (lambda (address)
               (let* ((block-number (floor address line-size))
                      (index (mod block-number set-count))
                      (entries (aref sets index)))
                 (if (member block-number entries)
                     (setf entries (remove block-number entries))
                     (progn (incf misses)
                            (when (= (length entries) ways)
                              (setf entries (butlast entries)))))
                 (setf (aref sets index) (cons block-number entries)))))
    misses))

(defun row-scan (n)
  (lambda (visit)
    (dotimes (i n)
      (dotimes (j n)
        (funcall visit (+ (* i n) j))))))

(defun column-scan (n)
  (lambda (visit)
    (dotimes (j n)
      (dotimes (i n)
        (funcall visit (+ (* i n) j))))))

(defun transpose-trace (n tile)
  "Read A[i][j], write B[j][i] in TILE by TILE pieces; B starts right after A."
  (lambda (visit)
    (loop for top below n by tile
          do (loop for left below n by tile
                   do (loop for i from top below (min n (+ top tile))
                            do (loop for j from left below (min n (+ left tile))
                                     do (funcall visit (+ (* i n) j))
                                        (funcall visit (+ (* n n) (* j n) i))))))))

(deftest test-traversal-order
  (check (= (cache-misses (row-scan 64)) 512))
  (check (= (cache-misses (column-scan 64)) 4096))
  ;; With room for a whole column of lines, the order stops mattering.
  (check (= (cache-misses (column-scan 64) :lines 64) 512)))

(deftest test-blocked-transpose
  (check (= (cache-misses (transpose-trace 64 8)) 1024))          ; 2 n^2 / L
  (check (> (cache-misses (transpose-trace 64 64)) 4000)))

(deftest test-conflict-misses
  ;; Two scans 128 elements apart collide in a direct-mapped cache of 128 elements.
  (let ((trace (lambda (visit)
                 (dotimes (i 64)
                   (funcall visit i)
                   (funcall visit (+ 128 i))))))
    (check (= (cache-misses trace :ways 1) 128))
    (check (= (cache-misses trace :ways 2) 16)))
  ;; Neighbouring blocks go to different sets, so they do not evict each other.
  (check (= (cache-misses (lambda (visit)
                            (dotimes (i 8)
                              (funcall visit i)
                              (funcall visit (+ 8 i))))
                          :ways 1)
            2)))
(defun sort-with-depth (input &key smaller-first)
  "Quicksort a copy of INPUT (reals); return (values vector deepest-recursion)."
  (let ((v (map 'vector #'identity input))
        (deepest 0))
    (labels ((split (low high)
               (let ((pivot (aref v high))
                     (store low))
                 (loop for i from low below high
                       when (< (aref v i) pivot)
                         do (rotatef (aref v i) (aref v store))
                            (incf store))
                 (rotatef (aref v store) (aref v high))
                 store))
             (qs (low high depth)
               (setf deepest (max deepest depth))
               (if smaller-first
                   (loop while (< low high)
                         do (let ((p (split low high)))
                              (if (< (- p low) (- high p))
                                  (progn (qs low (1- p) (1+ depth)) (setf low (1+ p)))
                                  (progn (qs (1+ p) high (1+ depth)) (setf high (1- p))))))
                   (when (< low high)
                     (let ((p (split low high)))
                       (qs low (1- p) (1+ depth))
                       (qs (1+ p) high (1+ depth)))))))
      (qs 0 (1- (length v)) 1))
    (values v deepest)))

(deftest test-stack-depth
  (loop for n from 1 to 200
        for input = (iota-list n)
        do (multiple-value-bind (sorted depth) (sort-with-depth input :smaller-first t)
             (check (equal (coerce sorted 'list) input))
             (check (<= depth (integer-length n)))))
  (check (>= (nth-value 1 (sort-with-depth (iota-list 200))) 200))
  (dolist (input (all-orderings (iota-list 6)))
    (check (equal (coerce (sort-with-depth input :smaller-first t) 'list) (iota-list 6)))))
