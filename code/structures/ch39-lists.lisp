(in-package :cs)

(defun relink-reverse (list)
  "Reverse LIST by reusing its conses. LIST itself must not be used afterwards."
  (let ((done '())
        (rest list)
        (original (when *check-invariants* (copy-list list))))
    (verified-while (:invariant (equal (revappend done rest) original)
                     :variant (length rest)
                     :label "relink-reverse")
        rest
      (let ((next (cdr rest)))
        (setf (cdr rest) done
              done rest
              rest next)))
    done))

(deftest test-relink-reverse
  (let ((*check-invariants* t))
    (loop for n from 0 to 20
          do (let* ((list (iota-list n))
                    (cells (loop for c on list collect c))
                    (result (relink-reverse list)))
               (check (equal result (nreverse (iota-list n))))
               ;; The very same conses, in the opposite order: nothing was allocated.
               (check (every #'eq (loop for c on result collect c) (reverse cells)))))))
(defstruct (tlist (:constructor make-tlist ()))
  (head '())
  (tail '()))

(defun tlist-append (tlist item)
  "Add ITEM at the end in constant time."
  (let ((cell (list item)))
    (if (tlist-head tlist)
        (setf (cdr (tlist-tail tlist)) cell)
        (setf (tlist-head tlist) cell))
    (setf (tlist-tail tlist) cell)
    tlist))

(defun tlist-join (a b)
  "Move all of B onto the end of A in constant time, leaving B empty."
  (assert (not (eq a b)))
  (when (tlist-head b)
    (if (tlist-head a)
        (setf (cdr (tlist-tail a)) (tlist-head b))
        (setf (tlist-head a) (tlist-head b)))
    (setf (tlist-tail a) (tlist-tail b))
    (setf (tlist-head b) '()
          (tlist-tail b) '()))
  a)

(deftest test-tail-pointer
  (loop for n to 5 do
    (loop for m to 5
          do (let ((a (make-tlist))
                   (b (make-tlist)))
               (dotimes (i n) (tlist-append a i))
               (dotimes (i m) (tlist-append b (+ 100 i)))
               (tlist-join a b)
               (tlist-append a :end)
               (check (equal (tlist-head a)
                             (append (loop for i below n collect i)
                                     (loop for i below m collect (+ 100 i))
                                     '(:end))))
               (check (null (tlist-head b)))))))
(defun floyd-cycle (next start)
  "(values tail-length cycle-length) of START, NEXT(START), ...; NEXT must map a
finite set into itself."
  (let ((slow (funcall next start))
        (fast (funcall next (funcall next start))))
    (loop until (eql slow fast)
          do (setf slow (funcall next slow)
                   fast (funcall next (funcall next fast))))
    (let ((tail 0)
          (cycle 1))
      (setf slow start)
      (loop until (eql slow fast)
            do (setf slow (funcall next slow)
                     fast (funcall next fast))
               (incf tail))
      (setf fast (funcall next slow))
      (loop until (eql slow fast)
            do (setf fast (funcall next fast))
               (incf cycle))
      (values tail cycle))))

(defun cycle-by-memory (next start)
  "The obvious method, remembering every value: the reference for testing."
  (let ((seen (make-hash-table)))
    (loop for x = start then (funcall next x)
          for i from 0
          do (let ((first (gethash x seen)))
               (when first (return (values first (- i first))))
               (setf (gethash x seen) i)))))

(deftest test-floyd
  ;; Every function on {0,...,4}, from every start.
  (dotimes (code (expt 5 5))
    (flet ((next (x) (mod (floor code (expt 5 x)) 5)))
      (dotimes (start 5)
        (check (equal (multiple-value-list (floyd-cycle #'next start))
                      (multiple-value-list (cycle-by-memory #'next start))))))))
(defstruct (dnode (:constructor %make-dnode (key value)))
  key value prev next)

(defmethod print-object ((node dnode) stream)
  ;; The default printer would follow the links round the circle.
  (print-unreadable-object (node stream :type t)
    (format stream "~S ~S" (dnode-key node) (dnode-value node))))

(defun make-sentinel ()
  (let ((s (%make-dnode nil nil)))
    (setf (dnode-prev s) s
          (dnode-next s) s)))

(defun dnode-unlink (node)
  (setf (dnode-next (dnode-prev node)) (dnode-next node)
        (dnode-prev (dnode-next node)) (dnode-prev node))
  node)

(defun dnode-insert-after (anchor node)
  (setf (dnode-prev node) anchor
        (dnode-next node) (dnode-next anchor)
        (dnode-prev (dnode-next anchor)) node
        (dnode-next anchor) node)
  node)

(defstruct (lru (:constructor %make-lru (capacity)))
  capacity
  (table (make-hash-table :test 'equal))
  (sentinel (make-sentinel)))

(defun make-lru (capacity)
  (check-type capacity (integer 1))
  (%make-lru capacity))

(defun lru-touch (cache node)
  (dnode-insert-after (lru-sentinel cache) (dnode-unlink node)))

(defun lru-get (cache key)
  "(values value present-p); a hit makes KEY the most recently used."
  (let ((node (gethash key (lru-table cache))))
    (cond (node (lru-touch cache node)
                (values (dnode-value node) t))
          (t (values nil nil)))))

(defun lru-put (cache key value)
  (let ((node (gethash key (lru-table cache))))
    (cond (node (setf (dnode-value node) value)
                (lru-touch cache node))
          (t (when (= (hash-table-count (lru-table cache)) (lru-capacity cache))
               (let ((oldest (dnode-prev (lru-sentinel cache))))
                 (remhash (dnode-key oldest) (lru-table cache))
                 (dnode-unlink oldest)))
             (setf (gethash key (lru-table cache))
                   (dnode-insert-after (lru-sentinel cache) (%make-dnode key value))))))
  value)

(defun make-lru-subject ()
  (let ((cache (make-lru 3)))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:get (values (lru-get cache x)))
          (:put (lru-put cache x (* 10 x)) nil)
          (:update (lru-put cache x (- x)) nil))))))

(defun lru-model-step (entries operation)
  "ENTRIES is an alist, most recently used first, with at most 3 entries."
  (destructuring-bind (name x) operation
    (flet ((store (value)
             (let ((others (remove x entries :key #'car)))
               (cons (cons x value) (subseq others 0 (min 2 (length others)))))))
      (ecase name
        (:get (let ((hit (assoc x entries)))
                (if hit
                    (values (cons hit (remove x entries :key #'car)) (cdr hit))
                    (values entries nil))))
        (:put (values (store (* 10 x)) nil))
        (:update (values (store (- x)) nil))))))

(deftest test-lru
  (let ((rng (make-rng 42)))
    (dotimes (trial 300)
      (check (not (first-disagreement (random-operations rng 80 '(:get :put :update) 6)
                                      #'make-lru-subject #'lru-model-step '()))))))
