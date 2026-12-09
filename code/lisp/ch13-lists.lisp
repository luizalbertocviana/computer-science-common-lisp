(in-package :cs)
(defun list-conses (list)
  "The conses of LIST in order, as a fresh list. Stops at the first non-cons, so it is safe
on dotted lists and NOT safe on circular ones."
  (loop for tail = list then (cdr tail)
        while (consp tail)
        collect tail))

(defun non-circular-shape (object)
  (let ((count 0) (tail object))
    (loop while (consp tail) do (incf count) (setf tail (cdr tail)))
    (values (if (null tail) :proper :dotted) count 0)))

(defun list-shape (object)
  "Floyd's tortoise and hare. Returns (values SHAPE MU LAMBDA): SHAPE is :PROPER, :DOTTED or
:CIRCULAR; MU is the number of conses before the cycle starts (all of them when there is no
cycle); LAMBDA is the length of the cycle (0 when there is none). Constant extra space."
  (let ((slow object) (fast object))
    (loop
      (dotimes (i 2)
        (declare (ignorable i))
        (if (consp fast)
            (setf fast (cdr fast))
            (return-from list-shape (non-circular-shape object))))
      (setf slow (cdr slow))
      (when (eq slow fast) (return)))
    ;; SLOW and FAST are now both inside the cycle. Walking one from the start and the
    ;; other from the meeting point, one step at a time, they meet at the cycle's first cons.
    (let ((mu 0) (start object))
      (loop until (eq start fast)
            do (setf start (cdr start) fast (cdr fast))
               (incf mu))
      (let ((cycle-length 1))
        (loop for tail = (cdr start) then (cdr tail)
              until (eq tail start)
              do (incf cycle-length))
        (values :circular mu cycle-length)))))

(defun list-shape-oracle (object)
  "The same answer by brute force: remember every cons visited (linear space)."
  (let ((seen (make-hash-table :test 'eq)) (index 0) (x object))
    (loop
      (cond ((not (consp x))
             (return (values (if (null x) :proper :dotted) index 0)))
            ((gethash x seen)
             (return (values :circular (gethash x seen) (- index (gethash x seen)))))
            (t (setf (gethash x seen) index)
               (incf index)
               (setf x (cdr x)))))))

(defun make-shaped-list (n tail)
  "N fresh conses whose cars are 0..N-1. TAIL is NIL (proper), any atom (dotted), or
(:CYCLE K), which links the last cdr to the cons number K."
  (let ((cells (loop for i below n collect (cons i nil))))
    (loop for (cell next) on cells
          do (setf (cdr cell) next))
    (when cells
      (let ((last (car (last cells))))
        (cond ((and (consp tail) (eq (first tail) :cycle))
               (setf (cdr last) (nth (second tail) cells)))
              (t (setf (cdr last) tail)))))
    (if cells (first cells) tail)))

(defun gen-shaped-list ()
  (lambda (rng)
    (let ((n (random-below rng 9)))
      (make-shaped-list
       n
       (case (random-below rng 3)
         (0 nil)
         (1 :end)
         (t (if (zerop n) nil (list :cycle (random-below rng n)))))))))
(deftest test-list-shape
  (check (equal (multiple-value-list (list-shape nil)) '(:proper 0 0)))
  (check (equal (multiple-value-list (list-shape '(1 2 3))) '(:proper 3 0)))
  (check (equal (multiple-value-list (list-shape '(1 2 . 3))) '(:dotted 2 0)))
  (check (equal (multiple-value-list (list-shape 5)) '(:dotted 0 0)))
  (let ((one (list 1)))
    (setf (cdr one) one)
    (check (equal (multiple-value-list (list-shape one)) '(:circular 0 1))))
  (let ((l (list 1 2 3 4 5)))
    (setf (cdr (last l)) (cdddr l))          ; the last cdr points back to the 4th cons
    (check (equal (multiple-value-list (list-shape l)) '(:circular 3 2))))
  (check (equal (multiple-value-list (list-shape (make-shaped-list 4 '(:cycle 0))))
                '(:circular 0 4))))

(deftest test-list-shape-against-the-oracle
  (let ((*property-trials* 500) (kinds '()) (deep-cycles 0) (long-cycles 0))
    (check (for-all ((x (gen-shaped-list)))
             (let ((mine (multiple-value-list (list-shape x)))
                   (reference (multiple-value-list (list-shape-oracle x))))
               (pushnew (first mine) kinds)
               (when (and (eq (first mine) :circular) (> (second mine) 0)) (incf deep-cycles))
               (when (and (eq (first mine) :circular) (> (third mine) 1)) (incf long-cycles))
               (equal mine reference))))
    ;; the generator must reach all three shapes, cycles that start AFTER the head (mu > 0),
    ;; and cycles longer than one cell, or the comparison would miss whole classes of error
    (check (= (length kinds) 3))
    (check (> deep-cycles 20))
    (check (> long-cycles 20))))
(defun common-tail (a b)
  "The first tail of proper list A that is EQ to a tail of proper list B, or NIL."
  (let ((la (length a)) (lb (length b)))
    (let ((a (nthcdr (max 0 (- la lb)) a))
          (b (nthcdr (max 0 (- lb la)) b)))
      ;; both lists now have the same length, so if they never become EQ they reach NIL
      ;; together, and A is then NIL: the answer is A in every case
      (loop until (or (eq a b) (null a))
            do (setf a (cdr a) b (cdr b)))
      a)))

(defun list-set-nth (list n value)
  "A NEW list equal to LIST with element N replaced by VALUE. LIST is not modified; the
cons cells after position N are SHARED with LIST, the ones up to N are fresh."
  (cond ((atom list) (error "Index out of range"))
        ((zerop n) (cons value (cdr list)))
        (t (cons (car list) (list-set-nth (cdr list) (1- n) value)))))
(defun random-int-list (rng &optional (max-length 8) (range 5))
  (loop repeat (random-below rng (1+ max-length))
        collect (random-below rng (1+ range))))
(deftest test-structure-sharing
  ;; CONS never copies its arguments
  (let* ((old (list 2 3)) (new (cons 1 old)))
    (check (eq (cdr new) old))
    (check (equal new '(1 2 3))))
  ;; common-tail finds the shared part and ignores equal-but-separate structure
  (let* ((shared (list 3 4)) (a (cons 1 (cons 2 shared))) (b (cons 9 shared)))
    (check (eq (common-tail a b) shared))
    (check (null (common-tail (list 1 2) (list 1 2))))
    (check (eq (common-tail a a) a))
    (check (null (common-tail nil b))))
  ;; APPEND copies every list but the last, and SHARES the last
  (let* ((a (list 1 2)) (b (list 3 4)) (r (append a b)))
    (check (equal r '(1 2 3 4)))
    (check (eq (nthcdr 2 r) b))                      ; the last argument is shared
    (check (not (eq r a)))
    (check (not (eq (cdr r) (cdr a))))               ; the first argument is copied
    (check (equal a '(1 2))))
  ;; COPY-LIST copies the spine, not the elements; COPY-TREE copies every cons
  (let* ((inner (list 'x)) (l (list inner 2)))
    (check (eq (first (copy-list l)) inner))
    (check (not (eq (cdr (copy-list l)) (cdr l))))
    (check (not (eq (first (copy-tree l)) inner)))
    (check (equal (copy-tree l) l)))
  ;; a persistent update
  (let* ((old (list 1 2 3 4)) (new (list-set-nth old 1 :b)))
    (check (equal old '(1 2 3 4)))
    (check (equal new '(1 :b 3 4)))
    (check (eq (nthcdr 2 new) (nthcdr 2 old)))       ; the tail after the change is shared
    (check (not (eq (cdr new) (cdr old))))
    (check (not (eq new old))))
  (check (handler-case (progn (list-set-nth (list 1 2) 5 :x) nil) (error () t))))

(deftest test-persistent-update-property
  (check (for-all ((l (lambda (rng) (loop repeat (1+ (random-below rng 7)) collect (random-below rng 9))))
                   (n (gen-integer 0 6))
                   (v (gen-integer 10 19)))
           (or (>= n (length l))
               (let* ((before (copy-list l))
                      (new (list-set-nth l n v))
                      (model (let ((c (copy-list l))) (setf (nth n c) v) c)))
                 (and (equal new model)
                      (equal l before)                                   ; input untouched
                      (eq (nthcdr (1+ n) new) (nthcdr (1+ n) l))         ; tail shared
                      (loop for i from 0 to n                             ; prefix fresh
                            never (eq (nthcdr i new) (nthcdr i l)))))))))
(deftest test-destructive-operations
  ;; NCONC links the LAST cdr of every list but the last: the arguments change
  (let* ((a (list 1 2)) (b (list 3)))
    (check (eq (nconc a b) a))
    (check (equal a '(1 2 3)))
    (check (eq (cddr a) b)))
  (check (null (nconc)))
  (check (equal (nconc nil (list 1) nil (list 2)) '(1 2)))
  ;; NCONC on a list and itself makes a circle
  (let ((l (list 1 2)))
    (nconc l l)
    (check (equal (multiple-value-list (list-shape l)) '(:circular 0 2))))
  ;; RPLACA and RPLACD return the cons, and modify it in place
  (let ((c (cons 1 2)))
    (check (eq (rplaca c :a) c))
    (check (eq (rplacd c :d) c))
    (check (equal c '(:a . :d))))
  ;; REMOVE never changes its argument; DELETE may
  (let* ((l (list 1 2 3)) (r (remove 2 l)))
    (check (equal l '(1 2 3)))
    (check (equal r '(1 3))))
  (let* ((l (list 1 2 3)) (r (delete 2 l)))
    (check (equal r '(1 3)))
    ;; SBCL (typical, not guaranteed by the standard): the old variable sees the splice
    (check (equal l '(1 3))))
  (let* ((l (list 1 2 3)) (r (delete 1 l)))
    (check (equal r '(2 3)))
    ;; deleting the FIRST element: the result is the old tail, and L still looks complete.
    ;; This is why the idiom is (setf l (delete ... l)) and never a bare (delete ... l).
    (check (equal l '(1 2 3))))
  ;; NREVERSE: the result is the new head; the old variable now points to what was the first
  ;; cons, which is the LAST of the result (SBCL's behavior; the standard says nothing)
  (let* ((l (list 1 2 3)) (r (nreverse l)))
    (check (equal r '(3 2 1)))
    (check (equal l '(1)))
    (check (eq l (last r))))
  ;; SORT on a list returns the sorted list; the old variable is NOT the sorted list
  (let* ((l (list 3 1 2)) (r (sort l #'<)))
    (check (equal r '(1 2 3))))
  ;; the safe pattern: copy first
  (let* ((l (list 3 1 2)) (r (sort (copy-list l) #'<)))
    (check (equal l '(3 1 2)))
    (check (equal r '(1 2 3)))))
(deftest test-destructive-operations-reuse-cells
  ;; NREVERSE and DELETE allocate no new conses on SBCL: the result is made of the same cells
  (check (for-all ((l (lambda (rng) (random-int-list rng 8 9))))
           (let* ((original (copy-list l))
                  (cells (list-conses original))
                  (result (nreverse original)))
             (and (equal result (reverse l))
                  (every (lambda (c) (member c cells :test #'eq)) (list-conses result))
                  (= (length cells) (length (list-conses result)))))))
  (check (for-all ((l (lambda (rng) (random-int-list rng 8 3))))
           (let* ((original (copy-list l))
                  (cells (list-conses original))
                  (result (delete 1 original)))
             (and (equal result (remove 1 l))
                  (every (lambda (c) (member c cells :test #'eq)) (list-conses result)))))))
(deftest test-association-and-property-lists
  ;; ACONS conses a pair on the FRONT, so a newer pair shadows an older one; the older one
  ;; is still there, and dropping the newer pair uncovers it
  (let ((a (acons :x 1 (acons :x 2 (acons :y 3 nil)))))
    (check (equal (assoc :x a) '(:x . 1)))
    (check (equal (assoc :x (cdr a)) '(:x . 2)))
    (check (equal (assoc :y a) '(:y . 3)))
    (check (null (assoc :z a)))
    (check (equal (rassoc 3 a) '(:y . 3)))
    (check (= (length a) 3)))
  ;; the default test is EQL: strings are not found, unless a :TEST says so
  ;; (the strings are built at run time: identical string LITERALS in one file may be merged
  ;; by COMPILE-FILE into a single object, which would make them EQL: see section 13.10)
  (check (null (assoc (copy-seq "a") (list (cons (copy-seq "a") 1)))))
  (check (equal (assoc (copy-seq "a") (list (cons (copy-seq "a") 1)) :test #'string=) '("a" . 1)))
  ;; COPY-ALIST copies the pairs too, so changing a pair in the copy leaves the original alone
  (let* ((a (list (cons :k 1))) (c (copy-alist a)))
    (setf (cdr (first c)) 99)
    (check (equal a '((:k . 1))))
    (check (equal c '((:k . 99)))))
  ;; a plist is a flat list of alternating keys and values
  (let ((p (list :a 1 :b 2)))
    (check (eql (getf p :b) 2))
    (check (eq (getf p :z :missing) :missing))
    (setf (getf p :c) 3)                     ; a NEW key goes on the FRONT
    (check (equal p '(:c 3 :a 1 :b 2)))
    (setf (getf p :a) 10)                    ; an existing key is changed in place
    (check (equal p '(:c 3 :a 10 :b 2)))
    (check (remf p :a))
    (check (equal p '(:c 3 :b 2)))
    (check (not (remf p :nothing))))
  ;; ASSOC skips NIL elements of an alist, but a plist cannot hold a NIL key safely:
  (check (equal (assoc :a (list nil (cons :a 1))) '(:a . 1))))
(deftest test-list-functions-against-a-model
  (check (for-all ((a (lambda (rng) (random-int-list rng)))
                    (b (lambda (rng) (random-int-list rng))))
           (let ((a0 (copy-list a)) (b0 (copy-list b)))
             (and (equal (append a b) (concatenate 'list a b))
                  (equal (reverse a) (let ((out '())) (dolist (x a out) (push x out))))
                  (eq (nthcdr (length a) (append a b)) b)              ; the last is shared
                  (equal a a0) (equal b b0)                            ; inputs untouched
                  (= (length (append a b)) (+ (length a) (length b)))
                  (equal (reverse (reverse a)) a)
                  (equal (reverse (append a b)) (append (reverse b) (reverse a)))))))
  (check (for-all ((l (lambda (rng) (random-int-list rng 8 4)))
                    (k (gen-integer 0 9)))
           (let ((before (copy-list l)))
             (and (equal (remove k l) (loop for x in l unless (eql x k) collect x))
                  (equal l before)
                  (<= (length (remove k l)) (length l))
                  (not (member k (remove k l)))))))
  (check (for-all ((l (lambda (rng) (random-int-list rng)))
                    (k (gen-integer 0 9)))
           (let ((tail (nthcdr k l)))
             (and (tailp tail l)
                  (equal (ldiff l tail) (subseq l 0 (min k (length l))))
                  (equal (append (ldiff l tail) tail) l)
                  (or (null l) (equal (append (butlast l) (last l)) l))
                  (equal (length (last l 2)) (min 2 (length l)))))))
  ;; sorting: a permutation, in order, and stable
  (check (for-all ((l (lambda (rng) (random-int-list rng 10 6))))
           (let* ((pairs (loop for x in l for i from 0 collect (cons x i)))
                  (sorted (stable-sort (copy-list pairs) #'< :key #'car)))
             (and (equal (sort (copy-list (mapcar #'car pairs)) #'<) (mapcar #'car sorted))
                  (equal (sort (copy-list sorted) #'< :key #'cdr) pairs)     ; a permutation
                  (loop for (x y) on sorted
                        while y
                        always (or (< (car x) (car y))
                                   (and (= (car x) (car y)) (< (cdr x) (cdr y)))))))))
  ;; the copies: EQUAL but not EQ
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (or (null l)
               (let ((c (copy-list l)))
                 (and (equal c l) (not (eq c l))
                      (or (null (cdr l)) (not (eq (cdr c) (cdr l))))      ; (cdr of a 1-list is NIL)
                      (tree-equal c l)))))))
(defvar *list-sink* nil)

(defun bytes-per-cons (&optional (n 200000))
  "SBCL-SPECIFIC: bytes allocated per cons, measured by consing a fresh N-element list.
The list is stored in *LIST-SINK* so the compiler cannot discard it."
  (let ((before (sb-ext:get-bytes-consed)))
    (setf *list-sink* (make-list n))
    (let ((after (sb-ext:get-bytes-consed)))
      (setf *list-sink* nil)
      (/ (- after before) n))))
(deftest test-a-cons-costs-two-words
  ;; two 8-byte words on a 64-bit SBCL: 16 bytes. The counter is slightly coarse (a
  ;; measurement of 200,000 conses gave 15.93), so the check allows 15 to 17; it is a
  ;; statement about SBCL on x86-64 only.
  (check (= (integer-length most-positive-fixnum) 62))       ; 64-bit words
  (let ((measured (bytes-per-cons)))
    (check (<= 15 measured 17))))
(defun map-conses (function list)
  "Call FUNCTION on each cons of LIST, in order. A dotted tail is ignored (as in LOOP ... ON);
a CIRCULAR list is refused with an error (checked first, in one pass of constant space)."
  (when (eq (list-shape list) :circular)
    (error "MAP-CONSES: the list is circular"))
  (loop for tail = list then (cdr tail)
        while (consp tail)
        do (funcall function tail))
  nil)

(defmacro do-conses ((variable list &optional result) &body body)
  "Iterate VARIABLE over the conses of LIST (not the elements); (RETURN) exits early."
  `(block nil
     (map-conses (lambda (,variable) ,@body) ,list)
     ,result))
(deftest test-do-conses
  (let ((l (list 1 2 3)))
    (check (equal (let ((out '())) (do-conses (c l) (push (car c) out)) (nreverse out)) '(1 2 3)))
    ;; the variable is the CONS, so it can be modified in place
    (do-conses (c l) (setf (car c) (* 10 (car c))))
    (check (equal l '(10 20 30)))
    (check (equal (let ((out '())) (do-conses (c l) (push (length c) out)) (nreverse out)) '(3 2 1))))
  ;; result form, early return, dotted list, empty list
  (check (eq (do-conses (c (list 1) :done) (declare (ignorable c))) :done))
  (check (eql (do-conses (c (list 1 2 3)) (when (= (car c) 2) (return (car c)))) 2))
  (check (equal (let ((out '())) (do-conses (c '(1 2 . 3)) (push (car c) out)) out) '(2 1)))
  (check (null (let ((out '())) (do-conses (c nil) (push c out)) out)))
  ;; same visits as LOOP ... ON
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (equal (let ((out '())) (do-conses (c l) (push c out)) (nreverse out))
                  (loop for tail on l collect tail))))
  ;; a circular list is an error, not an endless loop
  (check (handler-case (progn (do-conses (c (make-shaped-list 3 '(:cycle 1)))
                                (declare (ignorable c)))
                              nil)
           (error () t)))
  ;; the list form is evaluated exactly once, and a user variable named like the internals is safe
  (let ((count 0) (tail 7))
    (do-conses (c (progn (incf count) (list 1 2))) (declare (ignorable c)))
    (check (= count 1))
    (check (= tail 7))))
