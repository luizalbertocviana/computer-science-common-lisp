(in-package :cs)

(defun distinct-integers (vector k)
  (let ((seen (make-array k :element-type 'bit :initial-element 0)))
    (loop for x across vector
          do (setf (sbit seen x) 1))
    (loop for x below k
          when (= (sbit seen x) 1) collect x)))

(defun make-range-counter (vector k)
  "A function of A and B (0 <= A <= B < K) counting the elements in [A, B]."
  (let ((starts (count-starts vector #'identity 0 (1- k))))
    (lambda (a b)
      (- (aref starts (1+ b)) (aref starts a)))))

(defun sort-dates (dates)
  (counting-sort (counting-sort (coerce dates 'vector) :key #'cdr :low 1 :high 31)
                 :key #'car :low 1 :high 12))

(defun chunked-counting-sort (vector k p &key (key #'identity))
  "Stable sort by keys in [0, K), counting in P chunks."
  (let* ((n (length vector))
         (bounds (loop for w to p collect (floor (* w n) p)))
         (tables (loop repeat p collect (make-array k :initial-element 0)))
         (result (make-array n))
         (position 0))
    (loop for table in tables
          for (start end) on bounds
          do (loop for i from start below end
                   do (incf (aref table (funcall key (aref vector i))))))
    ;; Turn each count into that worker's first position for that key.
    (dotimes (j k)
      (dolist (table tables)
        (let ((count (aref table j)))
          (setf (aref table j) position)
          (incf position count))))
    (loop for table in tables
          for (start end) on bounds
          do (loop for i from start below end
                   do (let* ((x (aref vector i))
                             (j (funcall key x)))
                        (setf (aref result (aref table j)) x)
                        (incf (aref table j)))))
    result))

(deftest test-solutions-60
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 30))
                   (a (gen-integer 0 9))
                   (width (gen-integer 0 9))
                   (p (gen-integer 1 6)))
           (let ((v (coerce xs 'vector))
                 (b (min 9 (+ a width)))
                 (items (coerce (loop for x in xs for tag from 0 collect (cons x tag))
                                'vector)))
             (and (equal (distinct-integers v 10)
                         (sort (remove-duplicates xs) #'<))
                  (= (funcall (make-range-counter v 10) a b)
                     (count-if (lambda (x) (<= a x b)) xs))
                  (equalp (chunked-counting-sort items 10 p :key #'car)
                          (counting-sort items :key #'car))))))
  (check (equalp (sort-dates '((3 . 9) (1 . 31) (3 . 1) (12 . 2) (1 . 4)))
                 #((1 . 4) (1 . 31) (3 . 1) (3 . 9) (12 . 2)))))
