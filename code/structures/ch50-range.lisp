(in-package :cs)

(defstruct (segtree (:constructor %make-segtree (n combine identity nodes)))
  n combine identity nodes)

(defun make-segtree (values combine identity)
  (let* ((n (length values))
         (nodes (make-array (max 1 (* 2 n)) :initial-element identity)))
    (replace nodes (coerce values 'vector) :start1 n)
    (loop for i from (1- n) downto 1
          do (setf (svref nodes i)
                   (funcall combine (svref nodes (* 2 i)) (svref nodes (1+ (* 2 i))))))
    (%make-segtree n combine identity nodes)))

(defun segtree-set (tree index value)
  (assert (< -1 index (segtree-n tree)))
  (let ((nodes (segtree-nodes tree))
        (i (+ index (segtree-n tree))))
    (setf (svref nodes i) value)
    (loop while (> i 1)
          do (setf i (floor i 2))
             (setf (svref nodes i)
                   (funcall (segtree-combine tree)
                            (svref nodes (* 2 i)) (svref nodes (1+ (* 2 i))))))))

(defun segtree-query (tree start end)
  "Combination of the elements in [START, END), in order."
  (assert (<= 0 start end (segtree-n tree)))
  (let ((f (segtree-combine tree))
        (nodes (segtree-nodes tree))
        (left (segtree-identity tree))
        (right (segtree-identity tree)))
    (loop for l = (+ start (segtree-n tree)) then (floor l 2)
          for r = (+ end (segtree-n tree)) then (floor r 2)
          while (< l r)
          do (when (oddp l)
               (setf left (funcall f left (svref nodes l)))
               (incf l))
             (when (oddp r)
               (decf r)
               (setf right (funcall f (svref nodes r) right))))
    (funcall f left right)))

(defun lowbit (i) (logand i (- i)))

(defun make-fenwick (n)
  (make-array (1+ n) :initial-element 0))

(defun fenwick-add (tree index delta)
  "Add DELTA to the element at INDEX (from 0)."
  (assert (< -1 index (1- (length tree))))
  (loop for i = (1+ index) then (+ i (lowbit i))
        while (< i (length tree))
        do (incf (svref tree i) delta)))

(defun fenwick-prefix (tree end)
  "Sum of the elements in [0, END)."
  (loop for i = end then (- i (lowbit i))
        while (plusp i)
        sum (svref tree i)))

(defun fenwick-search (tree target)
  "With non-negative elements and TARGET >= 1, the smallest index whose inclusive
prefix sum reaches TARGET, or the length if none does."
  (let ((position 0)
        (remaining target))
    (loop for step = (ash 1 (1- (integer-length (1- (length tree))))) then (floor step 2)
          while (plusp step)
          do (let ((next (+ position step)))
               (when (and (< next (length tree)) (< (svref tree next) remaining))
                 (setf position next)
                 (decf remaining (svref tree next)))))
    position))
(deftest test-segtree-noncommutative
  (flet ((join (a b) (concatenate 'string a b)))
    (let ((rng (make-rng 50)))
      (loop for n from 0 to 13
            do (let* ((model (make-array n :initial-element "a"))
                      (tree (make-segtree model #'join "")))
                 (dotimes (step 30)
                   (when (plusp n)
                     (let ((i (random-below rng n))
                           (s (string (code-char (+ 97 (random-below rng 26))))))
                       (setf (aref model i) s)
                       (segtree-set tree i s)))
                   (loop for a to n
                         do (loop for b from a to n
                                  do (check (string= (segtree-query tree a b)
                                                     (reduce #'join (subseq model a b)
                                                             :initial-value "")))))))))))

(deftest test-fenwick
  (let ((rng (make-rng 51)))
    (loop for n from 1 to 20
          do (let ((tree (make-fenwick n))
                   (model (make-array n :initial-element 0)))
               (dotimes (step 60)
                 (let* ((i (random-below rng n))
                        (new (random-below rng 4)))
                   (fenwick-add tree i (- new (aref model i)))
                   (setf (aref model i) new))
                 (loop for end to n
                       do (check (= (fenwick-prefix tree end)
                                    (reduce #'+ model :end end))))
                 (let ((target (1+ (random-below rng 40))))
                   (check (= (fenwick-search tree target)
                             (or (loop for x across model
                                       for i from 0
                                       sum x into s
                                       when (>= s target) return i)
                                 n)))))))))
