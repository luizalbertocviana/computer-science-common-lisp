(in-package :cs)

(defun multiset-hash (strings)
  (ldb (byte 64 0) (loop for s in strings sum (string-hash64 s))))

(defun low-bits-collision (bits)
  "Two strings whose FNV-1a hashes agree in the low BITS bits, and the number tried."
  (let ((seen (make-hash-table)))
    (loop for i from 0
          for s = (format nil "key~D" i)
          for low = (ldb (byte bits 0) (fnv-1a (ascii-octets s)))
          do (let ((other (gethash low seen)))
               (when other
                 (return (values other s (1+ i))))
               (setf (gethash low seen) s)))))

(defun cuckoo-remove (table key)
  "Remove KEY. Returns true if it was present."
  (dotimes (side 2 nil)
    (let ((i (cuckoo-index table side key))
          (vector (cuckoo-vector table side)))
      (when (eql key (svref vector i))
        (setf (svref vector i) nil)
        (decf (cuckoo-count table))
        (return t)))))

(defun merkle-tree (blocks)
  "BLOCKS is a vector of ASCII strings whose length is a power of two. A node is
(HASH LEFT RIGHT); a leaf is (HASH INDEX)."
  (assert (= 1 (logcount (length blocks))))
  (labels ((build (start end)
             (if (= (- end start) 1)
                 (list (string-hash64 (aref blocks start)) start)
                 (let* ((mid (floor (+ start end) 2))
                        (left (build start mid))
                        (right (build mid end)))
                   (list (mix64 (first left) (first right)) left right)))))
    (build 0 (length blocks))))

(defun merkle-differences (a b)
  "Returns the indices of differing blocks and the number of hash comparisons."
  (let ((found '())
        (comparisons 0))
    (labels ((walk (x y)
               (incf comparisons)
               (unless (= (first x) (first y))
                 (if (rest (rest x))
                     (progn (walk (second x) (second y))
                            (walk (third x) (third y)))
                     (push (second x) found)))))
      (walk a b))
    (values (nreverse found) comparisons)))

(deftest test-solutions-64
  (check (= (multiset-hash '("a" "b" "a")) (multiset-hash '("b" "a" "a"))))
  (check (/= (multiset-hash '("a" "a")) (multiset-hash '())))
  (check (/= (multiset-hash '("a" "a" "b")) (multiset-hash '("a" "b" "b"))))
  (multiple-value-bind (x y tried) (low-bits-collision 16)
    (check (string/= x y))
    (check (= (ldb (byte 16 0) (fnv-1a (ascii-octets x)))
              (ldb (byte 16 0) (fnv-1a (ascii-octets y)))))
    (check (= tried 1203)))
  (let ((table (make-cuckoo)))
    (dotimes (k 30) (cuckoo-add table k))
    (loop for k below 30 by 2
          do (check (cuckoo-remove table k)))
    (check (not (cuckoo-remove table 0)))
    (check (cuckoo-valid-p table))
    (check (loop for k below 30
                 always (eq (cuckoo-member-p table k) (oddp k)))))
  (let* ((blocks (coerce (loop for i below 16 collect (format nil "block ~D" i)) 'vector))
         (tree (merkle-tree blocks)))
    (multiple-value-bind (found comparisons) (merkle-differences tree (merkle-tree blocks))
      (check (and (null found) (= comparisons 1))))
    (dotimes (i 16)
      (let ((changed (copy-seq blocks)))
        (setf (aref changed i) "corrupted")
        (multiple-value-bind (found comparisons)
            (merkle-differences tree (merkle-tree changed))
          (check (equal found (list i)))
          (check (= comparisons 9)))))
    (let ((changed (copy-seq blocks)))
      (setf (aref changed 3) "x" (aref changed 12) "y")
      (check (equal (merkle-differences tree (merkle-tree changed)) '(3 12))))))
