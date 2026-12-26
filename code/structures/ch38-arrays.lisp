(in-package :cs)

(defun row-major-offset (dimensions subscripts)
  (assert (= (length dimensions) (length subscripts)))
  (let ((offset 0))
    (loop for d in dimensions
          for i in subscripts
          do (assert (< -1 i d))
             (setf offset (+ (* offset d) i)))
    offset))

(deftest test-row-major-offset
  (let ((array (make-array '(3 4 5))))
    (dotimes (i 3)
      (dotimes (j 4)
        (dotimes (k 5)
          (check (= (row-major-offset '(3 4 5) (list i j k))
                    (array-row-major-index array i j k)))))))
  (check (= (row-major-offset '() '()) 0))
  (check (handler-case (progn (row-major-offset '(3 4) '(1 4)) nil)
           (error () t))))

(defun vector-insert-at (vector index item)
  "Insert ITEM into an adjustable VECTOR with a fill pointer; return the number of
elements shifted."
  (assert (<= 0 index (length vector)))
  (vector-push-extend item vector)
  (replace vector vector :start1 (1+ index) :start2 index :end2 (1- (length vector)))
  (setf (aref vector index) item)
  (- (length vector) 1 index))

(defun vector-remove-at (vector index)
  "Remove the element at INDEX; return (values element shifted-count)."
  (assert (< -1 index (length vector)))
  (let ((item (aref vector index)))
    (replace vector vector :start1 index :start2 (1+ index))
    (vector-pop vector)
    (values item (- (length vector) index))))

(defun make-array-list-subject ()
  (let ((v (make-array 1 :adjustable t :fill-pointer 0)))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:insert (vector-insert-at v (mod x (1+ (length v))) x) nil)
          (:remove (if (zerop (length v))
                       :empty
                       (values (vector-remove-at v (mod x (length v))))))
          (:contents (coerce v 'list)))))))

(defun array-list-model-step (items operation)
  (destructuring-bind (name x) operation
    (ecase name
      (:insert (let ((i (mod x (1+ (length items)))))
                 (values (append (subseq items 0 i) (list x) (nthcdr i items)) nil)))
      (:remove (if items
                   (let ((i (mod x (length items))))
                     (values (append (subseq items 0 i) (nthcdr (1+ i) items))
                             (nth i items)))
                   (values items :empty)))
      (:contents (values items items)))))

(deftest test-insert-and-remove
  (let ((rng (make-rng 39)))
    (dotimes (trial 100)
      (check (not (first-disagreement
                   (random-operations rng 60 '(:insert :remove :contents) 100)
                   #'make-array-list-subject #'array-list-model-step '())))))
  (let ((v (make-array 4 :adjustable t :fill-pointer 4 :initial-contents '(a b c d))))
    (check (= (vector-insert-at v 1 'x) 3))
    (check (= (nth-value 1 (vector-remove-at v 0)) 4))
    (check (= (nth-value 1 (vector-remove-at v 2)) 1))))
(defun reverse-range (v start end)
  "Reverse V[START, END) in place."
  (loop for i from start
        for j downfrom (1- end)
        while (< i j)
        do (rotatef (aref v i) (aref v j)))
  v)

(defun vector-rotate-left (v k)
  "Rotate V left by K places in place, using O(1) extra space."
  (let ((n (length v)))
    (when (plusp n)
      (setf k (mod k n))
      (reverse-range v 0 k)
      (reverse-range v k n)
      (reverse-range v 0 n))
    v))

(deftest test-rotation
  (loop for n from 0 to 12
        do (loop for k from -15 to 15
                 do (let ((list (loop for i below n collect i)))
                      (check (equal (coerce (vector-rotate-left (coerce list 'vector) k) 'list)
                                    (if (zerop n)
                                        '()
                                        (let ((s (mod k n)))
                                          (append (nthcdr s list) (subseq list 0 s))))))))))
(defun make-prefix-sums (v)
  (let ((p (make-array (1+ (length v)) :initial-element 0)))
    (dotimes (i (length v) p)
      (setf (aref p (1+ i)) (+ (aref p i) (aref v i))))))

(defun range-sum (prefix start end)
  "Sum of the elements in [START, END)."
  (- (aref prefix end) (aref prefix start)))

(defun make-prefix-table (grid)
  (destructuring-bind (rows columns) (array-dimensions grid)
    (let ((table (make-array (list (1+ rows) (1+ columns)) :initial-element 0)))
      (dotimes (r rows table)
        (dotimes (c columns)
          (setf (aref table (1+ r) (1+ c))
                (- (+ (aref grid r c) (aref table r (1+ c)) (aref table (1+ r) c))
                   (aref table r c))))))))

(defun rectangle-sum (table top left bottom right)
  "Sum over rows [TOP, BOTTOM) and columns [LEFT, RIGHT)."
  (+ (- (aref table bottom right) (aref table top right) (aref table bottom left))
     (aref table top left)))

(deftest test-prefix-sums
  (let* ((rng (make-rng 40))
         (v (coerce (loop repeat 40 collect (- (random-below rng 21) 10)) 'vector))
         (p (make-prefix-sums v))
         (grid (make-array '(6 7))))
    (loop for i from 0 to 40
          do (loop for j from i to 40
                   do (check (= (range-sum p i j) (reduce #'+ (subseq v i j))))))
    (dotimes (i 42) (setf (row-major-aref grid i) (- (random-below rng 21) 10)))
    (let ((table (make-prefix-table grid)))
      (loop for top to 6 do
        (loop for bottom from top to 6 do
          (loop for left to 7 do
            (loop for right from left to 7
                  do (check (= (rectangle-sum table top left bottom right)
                               (loop for r from top below bottom
                                     sum (loop for c from left below right
                                               sum (aref grid r c))))))))))))
