(in-package :cs)

(defun find-candidate (enumerate predicate)
  "The first candidate satisfying PREDICATE and T; or NIL and NIL."
  (funcall enumerate (lambda (c)
                       (when (funcall predicate c)
                         (return-from find-candidate (values c t)))))
  (values nil nil))

(defun count-candidates (enumerate predicate)
  (let ((n 0))
    (funcall enumerate (lambda (c) (when (funcall predicate c) (incf n))))
    n))

(defun best-candidate (enumerate cost)
  "The candidate of least COST and that cost. COST returns NIL for an infeasible
candidate. The first of several equal candidates wins."
  (let ((best nil)
        (best-cost nil))
    (funcall enumerate (lambda (c)
                         (let ((k (funcall cost c)))
                           (when (and k (or (null best-cost) (< k best-cost)))
                             (setf best c best-cost k)))))
    (values best best-cost)))

(defun map-words (function alphabet length)
  "Call FUNCTION on every list of LENGTH letters of ALPHABET, in odometer order."
  (labels ((walk (n prefix-reversed)
             (if (zerop n)
                 (funcall function (reverse prefix-reversed))
                 (dolist (letter alphabet)
                   (walk (1- n) (cons letter prefix-reversed))))))
    (walk length '()))
  nil)

(deftest test-policies
  (let ((words (lambda (f) (map-words f '(0 1 2) 2))))
    (check (= (count-candidates words (constantly t)) 9))
    (check (equal (multiple-value-list (find-candidate words (lambda (w) (equal w '(1 2)))))
                  '((1 2) t)))
    (check (equal (multiple-value-list (find-candidate words (constantly nil))) '(nil nil)))
    (check (equal (multiple-value-list
                   (best-candidate words (lambda (w) (and (/= (first w) (second w))
                                                          (reduce #'+ w)))))
                  '((0 1) 1))))
  (let ((all '()))
    (map-words (lambda (w) (push w all)) '(a b) 2)
    (check (equal (reverse all) '((a a) (a b) (b a) (b b)))))
  (check (= (count-candidates (lambda (f) (map-words f '(a b) 0)) (constantly t)) 1))
  ;; Early exit really stops the enumeration.
  (let ((seen 0))
    (find-candidate (lambda (f) (map-words f '(0 1 2 3 4 5 6 7 8 9) 3))
                    (lambda (w) (incf seen) (equal w '(0 4 2))))
    (check (= seen 43))))
(defun subset-sum (items target)
  "A subset of ITEMS (by position) adding to TARGET and T; or NIL and NIL."
  (find-candidate (lambda (f) (map-subsets f items))
                  (lambda (s) (= (reduce #'+ s) target))))
(defun subset-sum-halves (items target)
  (let ((middle (floor (length items) 2))
        (sums (make-hash-table)))
    (map-subsets (lambda (s) (setf (gethash (reduce #'+ s) sums) s))
                 (subseq items 0 middle))
    (map-subsets (lambda (s)
                   (multiple-value-bind (left found)
                       (gethash (- target (reduce #'+ s)) sums)
                     (when found
                       (return-from subset-sum-halves (values (append left s) t)))))
                 (nthcdr middle items))
    (values nil nil)))

(defun sub-multiset-p (a b)
  (every (lambda (x) (<= (count x a) (count x b))) a))

(deftest test-subset-sum
  (check (equal (multiple-value-list (subset-sum '(3 34 4 12 5 2) 9)) '((4 5) t)))
  (check (equal (multiple-value-list (subset-sum '() 0)) '(nil t)))
  (check (equal (multiple-value-list (subset-sum-halves '() 0)) '(nil t)))
  (check (equal (multiple-value-list (subset-sum-halves '(2 4) 5)) '(nil nil)))
  (check (for-all ((items (gen-list (gen-integer -10 10) :max-length 9))
                   (target (gen-integer -25 25)))
           (multiple-value-bind (a found-a) (subset-sum items target)
             (multiple-value-bind (b found-b) (subset-sum-halves items target)
               (and (eq found-a found-b)
                    (or (not found-a)
                        (and (= (reduce #'+ a) target) (sub-multiset-p a items)
                             (= (reduce #'+ b) target) (sub-multiset-p b items)))))))))
(defun tour-length (distances tour)
  "The length of the closed TOUR, a non-empty list of cities."
  (loop for (a . rest) on tour
        sum (aref distances a (if rest (first rest) (first tour)))))

(defun shortest-tour (distances)
  "A shortest tour starting at city 0 and its length, by trying every order."
  (let ((others (loop for i from 1 below (array-dimension distances 0) collect i)))
    (best-candidate (lambda (f)
                      (map-permutations (lambda (p) (funcall f (cons 0 p))) others))
                    (lambda (tour) (tour-length distances tour)))))

(defun manhattan-matrix (points)
  (let* ((n (length points))
         (matrix (make-array (list n n))))
    (loop for (x1 y1) in points
          for i from 0
          do (loop for (x2 y2) in points
                   for j from 0
                   do (setf (aref matrix i j) (+ (abs (- x1 x2)) (abs (- y1 y2))))))
    matrix))

(deftest test-shortest-tour
  (multiple-value-bind (tour len)
      (shortest-tour (manhattan-matrix '((0 0) (1 1) (1 0) (0 1))))
    (check (= len 4))
    (check (equal tour '(0 2 1 3))))
  (check (equal (multiple-value-list (shortest-tour (manhattan-matrix '((5 5))))) '((0) 0)))
  ;; Fixing the start loses nothing: compare with all n! orders, asymmetric costs.
  (let ((rng (make-rng 7)))
    (dotimes (trial 20)
      (let ((d (make-array '(5 5) :initial-element 0))
            (shortest nil))
        (dotimes (i 5)
          (dotimes (j 5)
            (unless (= i j) (setf (aref d i j) (random-below rng 100)))))
        (map-permutations (lambda (p)
                            (let ((len (tour-length d p)))
                              (when (or (null shortest) (< len shortest))
                                (setf shortest len))))
                          '(0 1 2 3 4))
        (check (= (nth-value 1 (shortest-tour d)) shortest))))))
(defun diagonals-safe-p (columns)
  "No two of the queens, one per row in these COLUMNS, share a diagonal."
  (loop for (a . rest) on columns
        always (loop for b in rest
                     for rows from 1
                     never (= (abs (- a b)) rows))))

(defun count-queens (n)
  (count-candidates (lambda (f)
                      (map-permutations f (loop for i below n collect i)))
                    #'diagonals-safe-p))

(defun count-queens-by-words (n)
  "The same count over the larger space of one queen per row."
  (count-candidates (lambda (f)
                      (map-words f (loop for i below n collect i) n))
                    (lambda (columns)
                      (and (= (length (remove-duplicates columns)) n)
                           (diagonals-safe-p columns)))))

(deftest test-queens
  (check (equal (loop for n from 1 to 8 collect (count-queens n))
                '(1 0 0 2 10 4 40 92)))
  (check (loop for n from 1 to 6
               always (= (count-queens n) (count-queens-by-words n))))
  ;; The three spaces of 65.5.
  (check (= (binomial 64 8) 4426165368))
  (check (= (expt 8 8) 16777216))
  (check (= (factorial 8) 40320)))
(defun map-payments (function coins amount)
  "Call FUNCTION on every multiset of COINS (distinct positive integers) worth AMOUNT."
  (labels ((walk (coins rest chosen)
             (cond ((zerop rest) (funcall function chosen))
                   (coins
                    (let ((coin (first coins)))
                      (loop for k from 0 to (floor rest coin)
                            for picked = chosen then (cons coin picked)
                            do (walk (rest coins) (- rest (* k coin)) picked)))))))
    (walk coins amount '())
    nil))

(defun fewest-coins (coins amount)
  "A smallest payment and its size; NIL and NIL if AMOUNT cannot be paid."
  (best-candidate (lambda (f) (map-payments f coins amount)) #'length))

(defun greedy-coins (coins amount)
  "Largest coin first. Returns the payment and T, or NIL and NIL if it gets stuck."
  (let ((payment '()))
    (dolist (coin (sort (copy-list coins) #'>))
      (loop while (>= amount coin)
            do (push coin payment)
               (decf amount coin)))
    (if (zerop amount)
        (values payment t)
        (values nil nil))))

(defun greedy-counterexample (coins limit)
  "The least amount up to LIMIT for which greedy is not optimal, or NIL. COINS
must contain 1, so that greedy never gets stuck."
  (assert (member 1 coins))
  (loop for amount from 1 to limit
        when (> (length (greedy-coins coins amount))
                (nth-value 1 (fewest-coins coins amount)))
          return amount))

(deftest test-coins
  (check (eql (greedy-counterexample '(1 3 4) 100) 6))
  (check (= (length (greedy-coins '(1 3 4) 6)) 3))
  (check (equal (fewest-coins '(1 3 4) 6) '(3 3)))
  (check (null (greedy-counterexample '(1 5 10 25) 100)))
  (check (equal (multiple-value-list (fewest-coins '(4 6) 7)) '(nil nil)))
  (check (equal (multiple-value-list (greedy-coins '(3 4) 6)) '(nil nil)))
  (check (equal (multiple-value-list (fewest-coins '(3 4) 0)) '(nil 0))))
(deftest test-counterexamples-are-small
  (check (loop for a from 2 to 14
               always (loop for b from (1+ a) to 15
                            always (let ((long (greedy-counterexample (list 1 a b) 60)))
                                     (or (null long) (< long (+ a b))))))))
(defmacro do-choices (bindings &body body)
  "Run BODY for every combination of (VARIABLE LIST-FORM) BINDINGS. A later LIST-FORM
may use earlier variables. (RETURN value) leaves the whole form, which otherwise
returns NIL. Declarations in BODY apply to the last variable."
  (labels ((nest (bindings)
             (destructuring-bind ((variable form) &rest more) bindings
               `(mapc (lambda (,variable)
                        ,@(if more (list (nest more)) body))
                      ,form))))
    `(block nil
       ,@(if bindings (list (nest bindings)) body)
       nil)))

(deftest test-do-choices
  (let ((triples '()))
    (do-choices ((a (loop for i from 1 to 20 collect i))
                 (b (loop for i from a to 20 collect i))
                 (c (loop for i from b to 20 collect i)))
      (when (= (+ (* a a) (* b b)) (* c c))
        (push (list a b c) triples)))
    (check (equal (reverse triples)
                  '((3 4 5) (5 12 13) (6 8 10) (8 15 17) (9 12 15) (12 16 20)))))
  (let ((visits 0))
    (check (equal (do-choices ((x '(1 2 3)) (y '(1 2 3)))
                    (incf visits)
                    (when (= (+ x y) 4) (return (list x y))))
                  '(1 3)))
    (check (= visits 3)))
  (check (null (do-choices ((x '())) (return x))))
  (check (eql (do-choices () (return 5)) 5)))
