(in-package :cs)

(defun relink-merge (a b)
  (let* ((head (list nil))
         (tail head))
    (loop while (and a b)
          do (if (< (first b) (first a))          ; ties come from A: stable
                 (setf (cdr tail) b b (cdr b))
                 (setf (cdr tail) a a (cdr a)))
             (setf tail (cdr tail)))
    (setf (cdr tail) (or a b))
    (cdr head)))

(defun middle-tail (list)
  "The tail of LIST starting at index floor(n/2)."
  (loop with slow = list
        for fast = list then (cddr fast)
        while (and fast (cdr fast))
        do (setf slow (cdr slow))
        finally (return slow)))

(deftest test-solutions-39
  (check (equal (relink-merge (list 1 4 6) (list 2 3 7 8)) '(1 2 3 4 6 7 8)))
  (check (equal (relink-merge '() (list 1)) '(1)))
  (loop for n to 20
        do (let ((list (iota-list n)))
             (check (eq (middle-tail list) (nthcdr (floor n 2) list))))))
