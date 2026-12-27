(in-package :cs)

(defun gr-from-edges (n edges &key directed)
  "Adjacency lists, each sorted and without duplicates."
  (let ((adjacency (make-array n :initial-element '())))
    (loop for (u v) in edges
          do (assert (and (< -1 u n) (< -1 v n) (/= u v)))
             (pushnew v (svref adjacency u))
             (unless directed
               (pushnew u (svref adjacency v))))
    (dotimes (i n adjacency)
      (setf (svref adjacency i) (sort (svref adjacency i) #'<)))))

(defun gr-edges (adjacency &key directed)
  "Each edge once, in lexicographic order; undirected edges as (u v) with u < v."
  (loop for u below (length adjacency)
        nconc (loop for v in (svref adjacency u)
                    when (or directed (< u v)) collect (list u v))))

(defun gr-matrix (adjacency)
  (let* ((n (length adjacency))
         (m (make-array (list n n) :element-type 'bit :initial-element 0)))
    (dotimes (u n m)
      (dolist (v (svref adjacency u))
        (setf (bit m u v) 1)))))

(defun gr-from-matrix (m)
  (let* ((n (array-dimension m 0))
         (adjacency (make-array n :initial-element '())))
    (dotimes (u n adjacency)
      (setf (svref adjacency u)
            (loop for v below n when (= (bit m u v) 1) collect v)))))

(defun gr-transpose (adjacency)
  "Reverse every edge of a digraph, in O(V + E)."
  (let ((result (make-array (length adjacency) :initial-element '())))
    (loop for u from (1- (length adjacency)) downto 0
          do (dolist (v (svref adjacency u))
               (push u (svref result v))))
    result))

(defun random-edges (rng n count)
  (if (< n 2)
      '()
      (loop repeat count
            for u = (random-below rng n)
            for v = (mod (+ u 1 (random-below rng (1- n))) n)
            collect (list u v))))

(deftest test-graph-representations
  (let ((rng (make-rng 520)))
    (dotimes (trial 300)
      (let* ((n (random-below rng 9))
             (edges (random-edges rng n (random-below rng 15))))
        (dolist (directed '(nil t))
          (let* ((a (gr-from-edges n edges :directed directed))
                 (listed (gr-edges a :directed directed))
                 (matrix (gr-matrix a)))
            (check (equalp (gr-from-edges n listed :directed directed) a))
            (check (equalp (gr-from-matrix matrix) a))
            (dolist (edge edges)
              (check (= (bit matrix (first edge) (second edge)) 1)))
            (if directed
                (progn
                  (check (equalp (gr-transpose (gr-transpose a)) a))
                  (check (equalp (gr-transpose a)
                                 (gr-from-edges n (mapcar #'reverse listed) :directed t))))
                (progn
                  (check (equalp (gr-transpose a) a))
                  (check (= (loop for l across a sum (length l))
                            (* 2 (length listed)))))))))))
  (check (equal (gr-edges (gr-from-edges 3 '((2 0) (0 2) (1 0)))) '((0 1) (0 2)))))
