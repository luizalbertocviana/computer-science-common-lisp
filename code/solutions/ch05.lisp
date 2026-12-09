(in-package :cs)

(defun reflexive-closure (relation domain)
  (union-of relation (mapcar (lambda (a) (list a a)) domain)))

(defun symmetric-closure (relation)
  (union-of relation (mapcar #'reverse relation)))

(defun equivalence-closure (relation domain)
  (transitive-closure (symmetric-closure (reflexive-closure relation domain))))

(defun warshall-closure (relation n)
  "Warshall's algorithm on an n x n bit matrix; elements are 0..n-1."
  (let ((m (make-array (list n n) :element-type 'bit :initial-element 0)))
    (dolist (p relation) (setf (aref m (first p) (second p)) 1))
    (dotimes (k n)
      (dotimes (i n)
        (dotimes (j n)
          (when (and (= 1 (aref m i k)) (= 1 (aref m k j)))
            (setf (aref m i j) 1)))))
    (loop for i below n
          append (loop for j below n
                       when (= 1 (aref m i j)) collect (list i j)))))

(defun idempotent-function-p (f)
  (every (lambda (pair)
           (equal (cdr (assoc (cdr pair) f :test #'equal)) (cdr pair)))
         f))

(deftest test-solutions-ch5
  ;; 5.2
  (check (= 9 (length (transitive-closure '((1 2) (2 3) (3 1))))))
  ;; 5.3: the equivalence closure is an equivalence relation, contains R, and is
  ;; contained in every equivalence relation containing R. All 512 relations on 3 points.
  (let* ((domain '(0 1 2))
         (all (subsets (cartesian-product domain domain)))
         (equivalences (remove-if-not (lambda (r) (equivalence-relation-p r domain)) all)))
    (dolist (r all)
      (let ((c (equivalence-closure r domain)))
        (check (equivalence-relation-p c domain))
        (check (subsetp r c :test #'equal))
        (check (every (lambda (e) (or (not (subsetp r e :test #'equal))
                                      (subsetp c e :test #'equal)))
                      equivalences)))
      ;; 5.7: Warshall agrees with the fixed-point closure
      (check (set-equal-p (warshall-closure r 3) (transitive-closure r)))))
  ;; 5.4: labeled preorders: 1, 4, 29, 355
  (check (equal (loop for n from 1 to 4
                      collect (count-relations-satisfying
                               n (lambda (r d) (and (relation-reflexive-p r d)
                                                    (relation-transitive-p r)))))
                '(1 4 29 355)))
  ;; 5.5: idempotent maps of a 3-set: 10
  (check (= 10 (count-if #'idempotent-function-p (all-functions '(0 1 2) '(0 1 2)))))
  ;; 5.6: "same image" is an equivalence relation whose classes are the nonempty
  ;; preimages, so there are as many classes as distinct values.
  (dolist (f (all-functions '(0 1 2) '(a b c)))
    (let* ((domain '(0 1 2))
           (same (loop for a in domain
                       append (loop for b in domain
                                    when (eq (cdr (assoc a f)) (cdr (assoc b f)))
                                      collect (list a b)))))
      (check (equivalence-relation-p same domain))
      (check (= (length (equivalence-classes same domain))
                (length (remove-duplicates (mapcar #'cdr f))))))))
