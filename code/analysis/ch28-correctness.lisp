(in-package :cs)

(define-condition variant-violation (error)
  ((label :initarg :label :reader variant-violation-label)
   (before :initarg :before :reader variant-violation-before)
   (after :initarg :after :reader variant-violation-after))
  (:report (lambda (c stream)
             (format stream "Variant of ~A did not decrease: ~S then ~S"
                     (variant-violation-label c)
                     (variant-violation-before c)
                     (variant-violation-after c)))))

(defun natural-tuple-p (x)
  (or (typep x '(integer 0))
      (and (consp x) (every (lambda (n) (typep n '(integer 0))) x))))

(defun variant-decreases-p (before after)
  "True when AFTER is strictly below BEFORE: naturals, or equal-length lists of
naturals in lexicographic order."
  (and (natural-tuple-p before)
       (natural-tuple-p after)
       (if (integerp before)
           (and (integerp after) (< after before))
           (and (consp after)
                (= (length before) (length after))
                (loop for b in before
                      for a in after
                      unless (= a b) return (< a b)
                      finally (return nil))))))

(defmacro verified-while ((&key (invariant t) variant (label "loop")) test &body body)
  "Like WHILE-INVARIANT, and also require VARIANT (if supplied) to decrease on every
pass that runs to the end of BODY. Passes left with RETURN are not checked."
  (with-gensyms (before after start stop)
    `(let ((,before nil))
       (flet ((,start ()
                (when *check-invariants*
                  (setf ,before ,(if variant `(copy-tree ,variant) nil))))
              (,stop ()
                ,(when variant
                   `(when *check-invariants*
                      (let ((,after ,variant))
                        (unless (variant-decreases-p ,before ,after)
                          (error 'variant-violation
                                 :label ,label :before ,before :after ,after)))))))
         (while-invariant (,invariant :label ,label)
             ,test
           (,start)
           ,@body
           (,stop))))))
(defun binary-search (vector key)
  "An index of KEY in the sorted VECTOR of reals, or NIL."
  (let ((low 0) (high (length vector)))
    (verified-while (:invariant (or (not (find key vector))
                                    (find key vector :start low :end high))
                     :variant (- high low)
                     :label "binary search")
        (< low high)
      (let ((mid (floor (+ low high) 2)))
        (cond ((= (aref vector mid) key) (return-from binary-search mid))
              ((< (aref vector mid) key) (setf low (1+ mid)))
              (t (setf high mid)))))
    nil))

(defun binary-search-stuck (vector key)
  "Deliberately wrong: LOW <- MID can leave the interval unchanged."
  (let ((low 0) (high (length vector)))
    (verified-while (:variant (- high low) :label "stuck search")
        (< low high)
      (let ((mid (floor (+ low high) 2)))
        (cond ((= (aref vector mid) key) (return-from binary-search-stuck mid))
              ((< (aref vector mid) key) (setf low mid))
              (t (setf high mid)))))
    nil))

(deftest test-binary-search
  (let ((*check-invariants* t))
    (dolist (list (all-lists '(1 3 5) 5))
      (when (ordered-p list)
        (let ((v (coerce list 'vector)))
          (loop for key from 0 to 6
                for index = (binary-search v key)
                do (check (if (find key v)
                              (and index (= (aref v index) key))
                              (null index)))))))
    (check (handler-case (progn (binary-search-stuck (vector 1 3) 5) nil)
             (variant-violation () t)))))
(defun insertion-sort (input)
  "A sorted copy of the sequence INPUT of reals, as a vector."
  (let* ((v (map 'vector #'identity input))
         (n (length v))
         (i 1))
    (verified-while (:invariant (ordered-p (coerce (subseq v 0 (min i n)) 'list))
                     :variant (max 0 (- n i))
                     :label "insertion sort")
        (< i n)
      (let ((x (aref v i))
            (j i))
        (verified-while (:variant j :label "insert")
            (and (> j 0) (> (aref v (1- j)) x))
          (setf (aref v j) (aref v (1- j)))
          (decf j))
        (setf (aref v j) x))
      (incf i))
    v))

(defun dutch-flag (input)
  "Rearrange a copy of INPUT (elements 0, 1, 2) into sorted order in one pass."
  (let* ((v (map 'vector #'identity input))
         (low 0)
         (mid 0)
         (high (length v)))
    (verified-while (:invariant (and (every (lambda (x) (= x 0)) (subseq v 0 low))
                                     (every (lambda (x) (= x 1)) (subseq v low mid))
                                     (every (lambda (x) (= x 2)) (subseq v high)))
                     :variant (- high mid)
                     :label "Dutch flag")
        (< mid high)
      (ecase (aref v mid)
        (0 (rotatef (aref v low) (aref v mid)) (incf low) (incf mid))
        (1 (incf mid))
        (2 (decf high) (rotatef (aref v mid) (aref v high)))))
    v))

(deftest test-verified-sorts
  (let ((*check-invariants* t))
    (dolist (list (all-lists '(0 1 2) 6))
      (let ((expected (sort (copy-list list) #'<)))
        (check (equal (coerce (insertion-sort list) 'list) expected))
        (check (equal (coerce (dutch-flag list) 'list) expected))))))
(defun drain (a b refill)
  "Count the passes needed to empty the counters A and B; REFILL maps A to a new B."
  (let ((passes 0))
    (verified-while (:variant (list a b) :label "drain")
        (or (> a 0) (> b 0))
      (if (> b 0)
          (decf b)
          (progn (decf a) (setf b (funcall refill a))))
      (incf passes))
    passes))

(deftest test-lexicographic-variant
  (let ((*check-invariants* t))
    (check (= (drain 0 0 (constantly 9)) 0))
    (check (= (drain 3 2 (constantly 5)) (+ 2 (* 3 6))))
    (check (= (drain 3 0 (lambda (a) (* 100 a))) (+ 3 200 100 0))))
  (check (variant-decreases-p '(1 0) '(0 1000)))
  (check (not (variant-decreases-p '(1 0) '(1 0))))
  (check (not (variant-decreases-p 0 -1))))
(defun check-inductive (&key states initial-p guard step invariant post)
  "Check the three loop obligations over the finite list STATES.
Returns :PROVED, or (values :INITIATION state), (values :PRESERVATION state next)
or (values :EXIT state) for the first failure."
  (dolist (s states)
    (when (and (funcall initial-p s) (not (funcall invariant s)))
      (return-from check-inductive (values :initiation s))))
  (dolist (s states)
    (when (and (funcall invariant s) (funcall guard s))
      (let ((next (funcall step s)))
        (unless (funcall invariant next)
          (return-from check-inductive (values :preservation s next))))))
  (dolist (s states :proved)
    (when (and (funcall invariant s) (not (funcall guard s)) (not (funcall post s)))
      (return-from check-inductive (values :exit s)))))

(deftest test-initiation-failure
  (multiple-value-bind (verdict state) (check-inductive :states '(0 1)
                                                        :initial-p #'zerop
                                                        :guard (constantly nil)
                                                        :step #'identity
                                                        :invariant #'plusp
                                                        :post (constantly t))
    (check (eq verdict :initiation))
    (check (eql state 0))))

(defun check-step-by-two (invariant)
  "The loop x := (x + 2) mod 10 from x = 0, with the claim that x is never 7."
  (check-inductive :states (loop for x below 10 collect x)
                   :initial-p #'zerop
                   :guard (constantly t)
                   :step (lambda (x) (mod (+ x 2) 10))
                   :invariant invariant
                   :post (constantly t)))

(deftest test-inductive-invariants
  ;; "x /= 7" is true in every reachable state, yet it is not inductive: 5 -> 7.
  (multiple-value-bind (verdict state next) (check-step-by-two (lambda (x) (/= x 7)))
    (check (eq verdict :preservation))
    (check (= state 5))
    (check (= next 7)))
  ;; Strengthening it to "x is even" gives an inductive invariant that implies it.
  (check (eq (check-step-by-two #'evenp) :proved))
  ;; Summing 1..10: the state is (i . s).
  (let ((states (loop for i from 0 to 10
                      append (loop for s from 0 to 55 collect (cons i s)))))
    (flet ((verdict (invariant)
             (check-inductive
              :states states
              :initial-p (lambda (x) (equal x '(0 . 0)))
              :guard (lambda (x) (< (car x) 10))
              :step (lambda (x) (cons (1+ (car x)) (+ (cdr x) (car x) 1)))
              :invariant invariant
              :post (lambda (x) (= (cdr x) 55)))))
      (check (eq (verdict (lambda (x) (= (* 2 (cdr x)) (* (car x) (1+ (car x))))))
                 :proved))
      ;; Too weak to give the postcondition:
      (check (eq (verdict (constantly t)) :exit)))))
