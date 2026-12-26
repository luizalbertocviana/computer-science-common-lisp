(in-package :cs)

(defstruct (bheap (:constructor %make-bheap (before items)))
  before                                  ; (before a b): a must leave first
  items)

(defun make-bheap (before &optional contents)
  "A heap ordered by the strict weak order BEFORE, holding CONTENTS; built in O(n)."
  (let* ((items (make-array (max 1 (length contents)) :adjustable t :fill-pointer 0))
         (heap (%make-bheap before items)))
    (map nil (lambda (x) (vector-push-extend x items)) contents)
    (loop for i from (1- (floor (length items) 2)) downto 0
          do (bheap-sift-down heap i))
    heap))

(defun bheap-size (heap)
  (length (bheap-items heap)))

(defun bheap-sift-up (heap i)
  (let ((v (bheap-items heap)))
    (loop while (plusp i)
          do (let ((parent (floor (1- i) 2)))
               (unless (funcall (bheap-before heap) (aref v i) (aref v parent))
                 (return))
               (rotatef (aref v i) (aref v parent))
               (setf i parent)))))

(defun bheap-sift-down (heap i)
  (let* ((v (bheap-items heap))
         (n (length v))
         (before (bheap-before heap)))
    (loop for child = (1+ (* 2 i))
          while (< child n)
          do (when (and (< (1+ child) n)
                        (funcall before (aref v (1+ child)) (aref v child)))
               (incf child))
             (unless (funcall before (aref v child) (aref v i))
               (return))
             (rotatef (aref v i) (aref v child))
             (setf i child))))

(defun bheap-push (heap x)
  (vector-push-extend x (bheap-items heap))
  (bheap-sift-up heap (1- (bheap-size heap)))
  x)

(defun bheap-peek (heap)
  (assert (plusp (bheap-size heap)))
  (aref (bheap-items heap) 0))

(defun bheap-pop (heap)
  (let ((top (bheap-peek heap))
        (last (vector-pop (bheap-items heap))))
    (when (plusp (bheap-size heap))
      (setf (aref (bheap-items heap) 0) last)
      (bheap-sift-down heap 0))
    top))

(defun bheap-valid-p (heap)
  (let ((v (bheap-items heap)))
    (loop for i from 1 below (length v)
          never (funcall (bheap-before heap) (aref v i) (aref v (floor (1- i) 2))))))
(defun make-bheap-subject ()
  (let ((heap (make-bheap #'<)))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (prog1 (ecase name
                 (:push (bheap-push heap x) nil)
                 (:pop (if (zerop (bheap-size heap)) :empty (bheap-pop heap)))
                 (:size (bheap-size heap)))
          (assert (bheap-valid-p heap)))))))

(defun bheap-model-step (sorted operation)
  (destructuring-bind (name x) operation
    (ecase name
      (:push (values (merge 'list (list x) (copy-list sorted) #'<) nil))
      (:pop (if sorted
                (values (rest sorted) (first sorted))
                (values sorted :empty)))
      (:size (values sorted (length sorted))))))

(deftest test-heap-validator-rejects
  (let ((heap (make-bheap #'< '(1 2 3))))
    (setf (aref (bheap-items heap) 0) 9)
    (check (not (bheap-valid-p heap)))))

(deftest test-heap
  (let ((rng (make-rng 43)))
    (dotimes (trial 200)
      (check (not (first-disagreement
                   (random-operations rng 80 '(:push :push :pop :size) 10)
                   #'make-bheap-subject #'bheap-model-step '()))))))

(deftest test-build-heap-is-linear
  (let ((rng (make-rng 7)))
    (dolist (n '(0 1 2 3 10 100 1000 5000))
      (dolist (contents (list (iota-list n)
                              (reverse (iota-list n))
                              (loop repeat n collect (random-below rng 50))))
        (let* ((comparisons 0)
               (heap (make-bheap (lambda (a b) (incf comparisons) (> a b)) contents)))
          (check (<= comparisons (* 2 n)))
          (check (bheap-valid-p heap)))))))
(defun merge-many (lists)
  "Merge sorted lists of reals. With k lists and n elements this is O(n log k)."
  (let ((heap (make-bheap (lambda (a b) (< (first a) (first b)))
                          (remove nil lists)))
        (out '()))
    (loop while (plusp (bheap-size heap))
          do (let ((list (bheap-pop heap)))
               (push (first list) out)
               (when (rest list)
                 (bheap-push heap (rest list)))))
    (nreverse out)))

(deftest test-merge-many
  (let ((rng (make-rng 8)))
    (dotimes (trial 200)
      (let ((lists (loop repeat (random-below rng 8)
                         collect (sort (loop repeat (random-below rng 8)
                                             collect (random-below rng 100))
                                       #'<))))
        (check (equal (merge-many lists)
                      (sort (reduce #'append lists :from-end t :initial-value '()) #'<)))))))
