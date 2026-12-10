(in-package :cs)

;; 15.1
(deftest test-solution-15-1
  (check (equal (optional-demo 5) '(5 50 55 nil)))
  (check (equal (key-demo :y 0) '(1 0 t 3)))
  (check (equal (key-demo :zed 4 :x 2) '(2 4 nil 4)))
  (check (equal (rest-key-demo :a 1) '(1 (:a 1))))
  (check (equal (aux-demo 2) '(4 8)))
  (check (equal (multiple-value-list (floor -7 2)) '(-4 1))))

;; 15.2: two results from one pass
(defun min-max (list)
  "(values minimum maximum) of a list of numbers, in one pass; (values nil nil) for NIL."
  (if (null list)
      (values nil nil)
      (let ((low (first list)) (high (first list)))
        (dolist (x (rest list) (values low high))
          (cond ((< x low) (setf low x))
                ((> x high) (setf high x)))))))

(deftest test-solution-15-2
  (check (equal (multiple-value-list (min-max nil)) '(nil nil)))
  (check (equal (multiple-value-list (min-max '(3))) '(3 3)))
  (check (equal (multiple-value-list (min-max '(3 1 4 1 5))) '(1 5)))
  (check (equal (list (min-max '(3 1 4))) '(1)))                ; LIST keeps only the first value
  (check (for-all ((l (lambda (rng) (random-int-list rng 9 9))))
           (or (null l)
               (multiple-value-bind (low high) (min-max l)
                 (and (= low (reduce #'min l)) (= high (reduce #'max l)) (member low l) (member high l)))))))

;; 15.3: a safe MAPCAN
(defun safe-mapcan (function list)
  "Like MAPCAN, but the lists FUNCTION returns are copied, not destroyed."
  (apply #'append (mapcar function list)))

(deftest test-solution-15-3
  (let ((a (list 1)) (b (list 2)))
    (check (equal (safe-mapcan (lambda (x) (if (eq x :a) a b)) '(:a :b)) '(1 2)))
    (check (equal a '(1))))                                     ; A is intact
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (equal (safe-mapcan (lambda (x) (list x (* 2 x))) l)
                  (mapcan (lambda (x) (list x (* 2 x))) l)))))

;; 15.4: a COMPOSE that keeps all the values of the leftmost function
(defun compose-values (&rest functions)
  (if (null functions)
      #'values
      (reduce (lambda (f g)
                (lambda (&rest arguments)
                  (funcall f (apply g arguments))))        ; the call to F is in tail position
              functions)))

(deftest test-solution-15-4
  (check (equal (multiple-value-list (funcall (compose #'floor #'1+) 6)) '(7)))          ; the chapter's
  (check (equal (multiple-value-list (funcall (compose-values #'floor #'1+) 6)) '(7 0)))
  (check (equal (multiple-value-list (funcall (compose-values #'floor #'1+ #'abs) -7)) '(8 0)))
  (check (equal (multiple-value-list (funcall (compose-values) 1 2)) '(1 2)))
  (check (for-all ((f (gen-unary-function)) (g (gen-unary-function)) (x (gen-integer -20 20)))
           (eql (funcall (compose-values f g) x) (funcall (compose f g) x)))))

;; 15.5: a cache with a size limit
(defun memoize-bounded (function limit &key (test 'equal))
  "Memoize FUNCTION, keeping at most LIMIT results; the oldest entry is evicted first.
Returns (values MEMOIZED SIZE-FUNCTION)."
  (let ((cache (make-hash-table :test test)) (order '()) (size 0))
    (values (lambda (&rest arguments)
              (multiple-value-bind (value found) (gethash arguments cache)
                (if found
                    value
                    (let ((result (apply function arguments)))
                      (when (>= size limit)
                        (let ((oldest (car (last order))))
                          (remhash oldest cache)
                          (setf order (butlast order))
                          (decf size)))
                      (setf (gethash arguments cache) result)
                      (push arguments order)
                      (incf size)
                      result))))
            (lambda () size))))

(deftest test-solution-15-5
  (let ((calls 0))
    (multiple-value-bind (f size) (memoize-bounded (lambda (x) (incf calls) (* x x)) 2)
      (funcall f 1) (funcall f 2)
      (check (= calls 2))
      (funcall f 1)                                     ; a hit
      (check (= calls 2))
      (funcall f 3)                                     ; evicts 1, the oldest
      (check (= (funcall size) 2))
      (funcall f 1)                                     ; recomputed
      (check (= calls 4))))
  (check (for-all ((l (lambda (rng) (random-int-list rng 12 5))))
           (multiple-value-bind (f size) (memoize-bounded (lambda (x) (* 10 x)) 3)
             (and (equal (mapcar f l) (mapcar (lambda (x) (* 10 x)) l))
                  (<= (funcall size) 3))))))

;; 15.6: more streams
(defun lazy-zip-with (function a b)
  (when (and a b)
    (lazy-cons (funcall function (lazy-car a) (lazy-car b))
               (lazy-zip-with function (lazy-cdr a) (lazy-cdr b)))))

(defun lazy-iterate (function seed)
  "SEED, F(SEED), F(F(SEED)), ..."
  (lazy-cons seed (lazy-iterate function (funcall function seed))))

(declaim (special *fibonacci-stream*))   ; so the compiler knows the name inside its own definition
(defparameter *fibonacci-stream*
  (lazy-cons 0 (lazy-cons 1 (lazy-zip-with #'+ *fibonacci-stream* (lazy-cdr *fibonacci-stream*))))
  "Defined in terms of ITSELF: the delayed tail refers to the variable when it is forced.")

(deftest test-solution-15-6
  (check (equal (lazy-take 12 *fibonacci-stream*) '(0 1 1 2 3 5 8 13 21 34 55 89)))
  (check (equal (lazy-take 6 (lazy-iterate (lambda (x) (* 2 x)) 1)) '(1 2 4 8 16 32)))
  (check (equal (lazy-take 3 (lazy-zip-with #'list (lazy-from 1) (lazy-from 10))) '((1 10) (2 11) (3 12))))
  (check (for-all ((n (gen-integer 0 20)))
           (let ((fibs (loop with a = 0 and b = 1 repeat n collect a do (psetf a b b (+ a b)))))
             (equal (lazy-take n *fibonacci-stream*) fibs)))))

;; 15.7: automatic currying
(defun curry-n (function arity &rest collected)
  "A function that gathers arguments, any number at a time, until ARITY have arrived, then calls
FUNCTION once with all of them."
  (lambda (&rest arguments)
    (let ((all (append collected arguments)))
      (if (>= (length all) arity)
          (apply function all)
          (apply #'curry-n function arity all)))))

(deftest test-solution-15-7
  (let ((add3 (curry-n #'+ 3)) (list3 (curry-n #'list 3)))
    (check (eql (funcall add3 1 2 3) 6))
    (check (eql (funcall (funcall (funcall add3 1) 2) 3) 6))
    (check (eql (funcall (funcall add3 1 2) 3) 6))
    (check (eql (funcall (funcall add3 1) 2 3) 6))
    (check (equal (funcall (funcall (funcall list3 :a) :b) :c) '(:a :b :c))))
  ;; every way of splitting three arguments into calls gives the same result
  (check (for-all ((a (gen-integer -9 9)) (b (gen-integer -9 9)) (c (gen-integer -9 9)))
           (let ((f (curry-n #'list 3)))
             (and (equal (funcall f a b c) (list a b c))
                  (equal (funcall (funcall f a) b c) (list a b c))
                  (equal (funcall (funcall f a b) c) (list a b c))
                  (equal (funcall (funcall (funcall f a) b) c) (list a b c)))))))

;; 15.8: a trampoline
(defstruct (bounce (:constructor bounce (thunk))) thunk)

(defun trampoline (result)
  "Keep calling the thunks of BOUNCE results until a non-bounce value comes back."
  (loop while (bounce-p result)
        do (setf result (funcall (bounce-thunk result))))
  result)

(defun even-t (n) (if (zerop n) t (bounce (lambda () (odd-t (1- n))))))
(defun odd-t (n) (if (zerop n) nil (bounce (lambda () (even-t (1- n))))))

(deftest test-solution-15-8
  (check (eq (trampoline (even-t 10)) t))
  (check (eq (trampoline (even-t 7)) nil))
  (check (eq (trampoline (odd-t 7)) t))
  ;; a depth that would exhaust the stack if the calls nested: here each step returns first
  (check (eq (trampoline (even-t 1000000)) t))
  (check (eq (trampoline (odd-t 999999)) t))
  (check (eql (trampoline 5) 5)))
