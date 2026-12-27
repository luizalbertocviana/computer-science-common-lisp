(in-package :cs)

(defstruct (dsu (:constructor %make-dsu (parent size blocks)))
  parent size blocks)

(defun make-dsu (n)
  (%make-dsu (coerce (loop for i below n collect i) 'vector)
             (make-array n :initial-element 1)
             n))

(defun dsu-find (d x)
  (let ((parent (dsu-parent d)))
    (loop until (= (svref parent x) x)
          do (setf (svref parent x) (svref parent (svref parent x))
                   x (svref parent x)))
    x))

(defun dsu-union (d x y)
  "Merge the blocks of X and Y; return true if they were different."
  (let ((a (dsu-find d x))
        (b (dsu-find d y)))
    (unless (= a b)
      (when (< (svref (dsu-size d) a) (svref (dsu-size d) b))
        (rotatef a b))
      (setf (svref (dsu-parent d) b) a)
      (incf (svref (dsu-size d) a) (svref (dsu-size d) b))
      (decf (dsu-blocks d))
      t)))

(defun dsu-depth (d x)
  "Links from X to its root, without compressing."
  (loop for i = x then (svref (dsu-parent d) i)
        until (= (svref (dsu-parent d) i) i)
        count t))

(deftest test-dsu-against-labels
  (let ((rng (make-rng 49)))
    (dotimes (trial 200)
      (let ((d (make-dsu 12))
            (label (coerce (loop for i below 12 collect i) 'vector)))
        (dotimes (step 20)
          (let* ((x (random-below rng 12))
                 (y (random-below rng 12))
                 (lx (svref label x))
                 (ly (svref label y)))
            (check (eq (dsu-union d x y) (/= lx ly)))
            (setf label (substitute lx ly label))
            (check (= (dsu-blocks d) (length (remove-duplicates label))))
            (dotimes (i 12)
              (dotimes (j 12)
                (check (eq (= (dsu-find d i) (dsu-find d j))
                           (= (svref label i) (svref label j))))))))))))

(deftest test-dsu-union-by-size
  ;; Always passing the new singleton first builds a chain unless sizes are compared.
  (let ((d (make-dsu 100)))
    (dotimes (i 99)
      (dsu-union d (1+ i) i))
    (check (= (loop for i below 100 maximize (dsu-depth d i)) 1))))

(deftest test-dsu-depth
  (let ((d (make-dsu 1024)))
    ;; Merge equal-sized blocks: the worst case for depth.
    (loop for width = 1 then (* 2 width)
          while (< width 1024)
          do (loop for start below 1024 by (* 2 width)
                   do (dsu-union d start (+ start width))))
    (let ((deepest (loop for i below 1024 maximize (dsu-depth d i))))
      (check (<= deepest 10))
      (check (> deepest 1))
      (dotimes (i 1024) (dsu-find d i))
      (check (< (loop for i below 1024 sum (dsu-depth d i))
                (* 2 1024))))))
