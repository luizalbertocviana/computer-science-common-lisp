(in-package :cs)

(defun binary-gcd (a b)
  (check-type a (integer 0))
  (check-type b (integer 0))
  (cond ((zerop a) b)
        ((zerop b) a)
        ((and (evenp a) (evenp b)) (* 2 (binary-gcd (floor a 2) (floor b 2))))
        ((evenp a) (binary-gcd (floor a 2) b))
        ((evenp b) (binary-gcd a (floor b 2)))
        ((>= a b) (binary-gcd (floor (- a b) 2) b))
        (t (binary-gcd a (floor (- b a) 2)))))

(defun josephus-two (n)
  (check-type n (integer 1))
  (* 2 (- n (ash 1 (1- (integer-length n))))))

(defun find-celebrity (n knows)
  "The celebrity among 0 ... N-1, or NIL. KNOWS is a function of two people."
  (let ((candidate 0))
    (loop for other from 1 below n
          do (when (funcall knows candidate other)
               (setf candidate other)))
    (and (plusp n)
         (loop for other below n
               always (or (= other candidate)
                          (and (funcall knows other candidate)
                               (not (funcall knows candidate other)))))
         candidate)))

(defun map-adjacent-order (function n)
  "Call FUNCTION on a vector holding each permutation of 0 ... N-1 in turn, each one
adjacent swap from the last. The same vector is reused: copy it to keep it."
  (let ((v (make-array n))
        (direction (make-array n :initial-element -1)))
    (dotimes (i n) (setf (aref v i) i))
    (loop
      (funcall function v)
      (let ((from nil))                 ; position of the largest mobile item
        (dotimes (i n)
          (let* ((x (aref v i))
                 (j (+ i (aref direction x))))
            (when (and (< -1 j n)
                       (< (aref v j) x)
                       (or (null from) (> x (aref v from))))
              (setf from i))))
        (unless from (return))
        (let ((x (aref v from)))
          (rotatef (aref v from) (aref v (+ from (aref direction x))))
          (loop for y from (1+ x) below n
                do (setf (aref direction y) (- (aref direction y)))))))
    nil))

(deftest test-solutions-67
  (check (loop for a to 60
               always (loop for b to 60 always (= (binary-gcd a b) (gcd a b)))))
  (check (loop for n from 1 to 300 always (= (josephus-two n) (josephus n 2))))
  (let ((rng (make-rng 21)))
    (dotimes (trial 300)
      (let* ((n (+ 1 (random-below rng 8)))
             (star (random-below rng n))
             (plant (evenp trial))
             (graph (make-array (list n n)))
             (questions 0))
        (dotimes (i n)
          (dotimes (j n)
            (setf (aref graph i j) (zerop (random-below rng 2)))))
        (when plant
          (dotimes (i n)
            (unless (= i star)
              (setf (aref graph i star) t
                    (aref graph star i) nil))))
        (let ((found (find-celebrity n (lambda (a b) (incf questions) (aref graph a b))))
              (true (loop for c below n
                          when (loop for o below n
                                     always (or (= o c)
                                                (and (aref graph o c) (not (aref graph c o)))))
                            return c)))
          (check (eql found true))
          (check (<= questions (* 3 (1- n))))))))
  ;; The same order as the recursive definition of 67.8.
  (loop for n from 0 to 7
        do (let ((visited '()))
             (map-adjacent-order (lambda (v) (push (coerce v 'list) visited)) n)
             (check (equal (reverse visited)
                           (adjacent-order-permutations (loop for i below n collect i)))))))
