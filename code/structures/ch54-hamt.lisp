(in-package :cs)

(defstruct (hleaf (:constructor hleaf (hash entries)))
  (hash 0 :read-only t)
  (entries '() :read-only t))              ; alist of all keys with this hash

(defstruct (hbranch (:constructor hbranch (bitmap children)))
  (bitmap 0 :read-only t)
  (children #() :read-only t))

(defstruct (hamt (:constructor %make-hamt (hash root)))
  (hash #'sxhash :read-only t)
  (root nil :read-only t))

(defun make-hamt (&key (hash #'sxhash))
  (%make-hamt hash nil))

(defun hamt-position (bitmap index)
  (logcount (ldb (byte index 0) bitmap)))

(defun vector-with (v i x)
  (let ((new (copy-seq v)))
    (setf (svref new i) x)
    new))

(defun vector-adding (v i x)
  (concatenate 'simple-vector (subseq v 0 i) (vector x) (subseq v i)))

(defun vector-dropping (v i)
  (concatenate 'simple-vector (subseq v 0 i) (subseq v (1+ i))))

(defun hnode-put (node h shift key value)
  (cond ((null node) (hleaf h (list (cons key value))))
        ((hleaf-p node)
         (if (= h (hleaf-hash node))
             (hleaf h (acons key value (remove key (hleaf-entries node)
                                               :key #'car :test #'equal)))
             ;; Push the old leaf one level down, then add beside or below it.
             (hnode-put (hbranch (ash 1 (ldb (byte 5 shift) (hleaf-hash node)))
                                 (vector node))
                        h shift key value)))
        (t (let* ((index (ldb (byte 5 shift) h))
                  (bitmap (hbranch-bitmap node))
                  (children (hbranch-children node))
                  (at (hamt-position bitmap index)))
             (if (logbitp index bitmap)
                 (hbranch bitmap
                          (vector-with children at
                                       (hnode-put (svref children at) h (+ shift 5) key value)))
                 (hbranch (logior bitmap (ash 1 index))
                          (vector-adding children at
                                         (hleaf h (list (cons key value))))))))))

(defun hnode-remove (node h shift key)
  "The node without KEY, which must be present."
  (if (hleaf-p node)
      (let ((rest (remove key (hleaf-entries node) :key #'car :test #'equal)))
        (and rest (hleaf h rest)))
      (let* ((index (ldb (byte 5 shift) h))
             (bitmap (hbranch-bitmap node))
             (children (hbranch-children node))
             (at (hamt-position bitmap index))
             (child (hnode-remove (svref children at) h (+ shift 5) key))
             (new-bitmap (if child bitmap (logandc2 bitmap (ash 1 index))))
             (new (if child
                      (vector-with children at child)
                      (vector-dropping children at))))
        (cond ((zerop (length new)) nil)
              ;; A branch over a single leaf is redundant.
              ((and (= (length new) 1) (hleaf-p (svref new 0))) (svref new 0))
              (t (hbranch new-bitmap new))))))

(defun hamt-get (map key)
  (let ((h (funcall (hamt-hash map) key))
        (node (hamt-root map)))
    (loop for shift from 0 by 5
          do (cond ((null node) (return (values nil nil)))
                   ((hleaf-p node)
                    (let ((entry (and (= h (hleaf-hash node))
                                      (assoc key (hleaf-entries node) :test #'equal))))
                      (return (if entry (values (cdr entry) t) (values nil nil)))))
                   (t (let ((index (ldb (byte 5 shift) h)))
                        (setf node
                              (and (logbitp index (hbranch-bitmap node))
                                   (svref (hbranch-children node)
                                          (hamt-position (hbranch-bitmap node) index))))))))))

(defun hamt-put (map key value)
  (%make-hamt (hamt-hash map)
              (hnode-put (hamt-root map) (funcall (hamt-hash map) key) 0 key value)))

(defun hamt-remove (map key)
  (if (nth-value 1 (hamt-get map key))
      (%make-hamt (hamt-hash map)
                  (hnode-remove (hamt-root map) (funcall (hamt-hash map) key) 0 key))
      map))

(defun hnode-valid-p (node shift prefix)
  "PREFIX is the value the low SHIFT bits of every hash below NODE must have."
  (cond ((null node) (zerop shift))
        ((hleaf-p node)
         (and (hleaf-entries node)
              (let ((keys (mapcar #'car (hleaf-entries node))))
                (= (length keys) (length (remove-duplicates keys :test #'equal))))
              (= (ldb (byte shift 0) (hleaf-hash node)) prefix)))
        (t (let ((bitmap (hbranch-bitmap node))
                 (children (hbranch-children node)))
             (and (= (logcount bitmap) (length children))
                  (plusp (length children))
                  (not (and (= (length children) 1) (hleaf-p (svref children 0))))
                  (loop for index below 32
                        always (or (not (logbitp index bitmap))
                                   (hnode-valid-p (svref children (hamt-position bitmap index))
                                                  (+ shift 5)
                                                  (logior prefix (ash index shift))))))))))

(defun hamt-valid-p (map)
  (hnode-valid-p (hamt-root map) 0 0))
(deftest test-hamt
  (let ((rng (make-rng 54)))
    (dolist (hash (list #'mix64
                        #'identity
                        (lambda (k) (mod k 3))           ; many full collisions
                        (lambda (k) (ash (mod k 8) 20)))) ; long shared prefixes
      (dotimes (trial 40)
        (let ((map (make-hamt :hash hash))
              (model '())
              (history '()))
          (dotimes (step 80)
            (let ((key (random-below rng 30)))
              (if (< (random-below rng 3) 2)
                  (setf map (hamt-put map key step)
                        model (acons key step (remove key model :key #'car)))
                  (setf map (hamt-remove map key)
                        model (remove key model :key #'car)))
              (check (hamt-valid-p map))
              (push (cons map model) history)))
          (loop for (old . expected) in history
                do (check (loop for key below 30
                                always (let ((hit (assoc key expected)))
                                         (multiple-value-bind (value found) (hamt-get old key)
                                           (if hit
                                               (and found (eql value (cdr hit)))
                                               (not found))))))))))))

(deftest test-hamt-empties-and-rejects
  (let ((map (make-hamt :hash #'mix64)))
    (dotimes (i 500) (setf map (hamt-put map i i)))
    (dotimes (i 500) (setf map (hamt-remove map i)))
    (check (null (hamt-root map)))
    (check (eq (hamt-remove map 1) map)))
  (check (not (hnode-valid-p (hbranch 1 (vector (hleaf 0 '((a . 1))))) 0 0)))
  (check (not (hnode-valid-p (hleaf 1 '((a . 1))) 5 2)))
  (check (not (hnode-valid-p (hleaf 0 '((a . 1) (a . 2))) 0 0)))
  (check (not (hnode-valid-p (hbranch 3 (vector (hleaf 0 '((a . 1))))) 0 0))))
