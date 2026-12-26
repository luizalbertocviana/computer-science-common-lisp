(in-package :cs)

(defstruct (chain-table (:constructor make-chain-table (&key (hash #'sxhash))))
  hash
  (buckets (make-array 4 :initial-element '()))
  (count 0))

(defun chain-index (table key)
  (mod (funcall (chain-table-hash table) key) (length (chain-table-buckets table))))

(defun chain-get (table key)
  (let ((entry (assoc key (svref (chain-table-buckets table) (chain-index table key))
                      :test #'equal)))
    (if entry (values (cdr entry) t) (values nil nil))))

(defun chain-grow (table)
  (let ((old (chain-table-buckets table)))
    (setf (chain-table-buckets table)
          (make-array (* 2 (length old)) :initial-element '()))
    (loop for bucket across old
          do (dolist (entry bucket)
               (push entry (svref (chain-table-buckets table)
                                  (chain-index table (car entry))))))))

(defun chain-put (table key value)
  (let* ((i (chain-index table key))
         (entry (assoc key (svref (chain-table-buckets table) i) :test #'equal)))
    (cond (entry (setf (cdr entry) value))
          (t (push (cons key value) (svref (chain-table-buckets table) i))
             (when (> (incf (chain-table-count table))
                      (length (chain-table-buckets table)))
               (chain-grow table)))))
  value)

(defun chain-remove (table key)
  (let ((i (chain-index table key)))
    (when (nth-value 1 (chain-get table key))
      (setf (svref (chain-table-buckets table) i)
            (remove key (svref (chain-table-buckets table) i) :key #'car :test #'equal))
      (decf (chain-table-count table))
      t)))
(defstruct (probe-table (:constructor make-probe-table (&key (hash #'sxhash))))
  hash
  (slots (make-array 8 :initial-element nil))    ; each NIL or (key . value)
  (count 0))

(defun probe-home (table key)
  (mod (funcall (probe-table-hash table) key) (length (probe-table-slots table))))

(defun probe-find (table key)
  "The slot holding KEY, or else the empty slot where it would go."
  (let ((slots (probe-table-slots table)))
    (loop for i = (probe-home table key) then (mod (1+ i) (length slots))
          for entry = (svref slots i)
          when (or (null entry) (equal (car entry) key)) return i)))

(defun probe-get (table key)
  (let ((entry (svref (probe-table-slots table) (probe-find table key))))
    (if entry (values (cdr entry) t) (values nil nil))))

(defun probe-put (table key value)
  (let* ((i (probe-find table key))
         (entry (svref (probe-table-slots table) i)))
    (cond (entry (setf (cdr entry) value))
          (t (setf (svref (probe-table-slots table) i) (cons key value))
             ;; Keep the load at most 1/2, so an empty slot always exists.
             (when (> (* 2 (incf (probe-table-count table)))
                      (length (probe-table-slots table)))
               (let ((old (probe-table-slots table)))
                 (setf (probe-table-slots table)
                       (make-array (* 2 (length old)) :initial-element nil))
                 (loop for e across old
                       when e do (setf (svref (probe-table-slots table)
                                              (probe-find table (car e)))
                                       e)))))))
  value)

(defun cyclically-after-p (i k j)
  "True when K lies in the cyclic range (I, J]."
  (if (<= i j)
      (and (< i k) (<= k j))
      (or (< i k) (<= k j))))

(defun probe-remove (table key)
  (let* ((slots (probe-table-slots table))
         (m (length slots))
         (hole (probe-find table key)))
    (when (svref slots hole)
      (decf (probe-table-count table))
      (loop for j = (mod (1+ hole) m) then (mod (1+ j) m)
            for entry = (svref slots j)
            while entry
            unless (cyclically-after-p hole (probe-home table (car entry)) j)
              do (setf (svref slots hole) entry
                       hole j))
      (setf (svref slots hole) nil)
      t)))
(defun table-subject (make get put remove)
  (lambda ()
    (let ((table (funcall make)))
      (lambda (operation)
        (destructuring-bind (name x) operation
          (ecase name
            (:put (funcall put table x (* 2 x)) nil)
            (:get (multiple-value-list (funcall get table x)))
            (:remove (funcall remove table x))))))))

(defun table-model-step (alist operation)
  (destructuring-bind (name x) operation
    (let ((hit (assoc x alist)))
      (ecase name
        (:put (values (acons x (* 2 x) (remove x alist :key #'car)) nil))
        (:get (values alist (list (cdr hit) (and hit t))))
        (:remove (values (remove x alist :key #'car) (and hit t)))))))

(deftest test-hash-tables
  (let ((rng (make-rng 41)))
    (dolist (hash (list #'sxhash #'identity (constantly 0) (lambda (k) (- 7 (mod k 3)))))
      (let ((subjects
              (list (table-subject (lambda () (make-chain-table :hash hash))
                                   #'chain-get #'chain-put #'chain-remove)
                    (table-subject (lambda () (make-probe-table :hash hash))
                                   #'probe-get #'probe-put #'probe-remove))))
        (dotimes (trial 100)
          (let ((operations (random-operations rng 120 '(:put :put :get :remove) 20)))
            (dolist (subject subjects)
              (check (not (first-disagreement operations subject
                                              #'table-model-step '()))))))))))
(defun total-displacement (homes m)
  "Insert keys with the given home slots by linear probing; return the sum of the
distances from home."
  (assert (<= (length homes) m))
  (let ((used (make-array m :initial-element nil)))
    (loop for home in homes
          sum (loop for d from 0
                    for i = (mod (+ home d) m)
                    unless (svref used i)
                      do (setf (svref used i) t)
                         (return d)))))

(defun universal-collision-probability (x y p m)
  (/ (loop for a from 1 below p
           sum (loop for b below p
                     count (= (mod (mod (+ (* a x) b) p) m)
                              (mod (mod (+ (* a y) b) p) m))))
     (* (1- p) p)))

(deftest test-table-bookkeeping
  (let ((chain (make-chain-table))
        (probe (make-probe-table)))
    (loop for k below 100
          do (chain-put chain k k)
             (probe-put probe k k)
             (check (= (chain-table-count chain) (probe-table-count probe) (1+ k)))
             ;; Load at most 1 when chaining, at most 1/2 when probing.
             (check (<= (chain-table-count chain) (length (chain-table-buckets chain))))
             (check (<= (* 2 (probe-table-count probe)) (length (probe-table-slots probe)))))
    (loop for k below 100
          do (check (chain-remove chain k))
             (check (probe-remove probe k)))
    (check (= (chain-table-count chain) (probe-table-count probe) 0))))

(deftest test-cyclic-range
  ;; Against the definition: walk from I up to J and see whether K is passed.
  (dotimes (i 8)
    (dotimes (j 8)
      (dotimes (k 8)
        (check (eq (cyclically-after-p i k j)
                   (and (loop for d from 1 to (mod (- j i) 8)
                              thereis (= k (mod (+ i d) 8)))
                        t)))))))

(deftest test-probing-order-does-not-change-total
  (check (= (total-displacement '(0 0 0) 8) 3))
  (check (= (total-displacement '(7 7) 8) 1))
  (let ((homes '(0 0 1 5 0 6 7)))
    (check (= (length (remove-duplicates
                       (mapcar (lambda (order) (total-displacement order 8))
                               (all-orderings homes))))
              1))))

(deftest test-universal-family
  (dolist (m '(2 3 5 8))
    (loop for x below 17
          do (loop for y from (1+ x) below 17
                   do (check (<= (universal-collision-probability x y 17 m) (/ 1 m)))))))
