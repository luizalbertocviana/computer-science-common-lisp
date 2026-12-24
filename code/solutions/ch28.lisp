(in-package :cs)

(defun verified-maximum (v)
  (assert (plusp (length v)))
  (let ((m (aref v 0))
        (i 1))
    (verified-while (:invariant (= m (reduce #'max v :end i))
                     :variant (- (length v) i))
        (< i (length v))
      (setf m (max m (aref v i)))
      (incf i))
    m))

(deftest test-solution-28-1
  (let ((*check-invariants* t))
    (dolist (list (all-lists '(-1 0 7) 4))
      (when list
        (check (= (verified-maximum (coerce list 'vector)) (reduce #'max list)))))))
(deftest test-solution-28-3
  (multiple-value-bind (verdict state)
      (check-inductive
       :states (loop for i from 0 to 10 append (loop for s from 0 to 55 collect (cons i s)))
       :initial-p (lambda (x) (equal x '(0 . 0)))
       :guard (lambda (x) (< (car x) 10))
       :step (lambda (x) (cons (1+ (car x)) (+ (cdr x) (car x) 1)))
       :invariant (lambda (x) (<= (cdr x) 55))
       :post (constantly t))
    (check (eq verdict :preservation))
    (check (equal state '(0 . 55)))))
