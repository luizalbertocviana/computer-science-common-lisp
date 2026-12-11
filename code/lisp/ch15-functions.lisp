(in-package :cs)
(defvar *default-evaluations* 0
  "Counts how many times the default form of COUNTED-DEFAULT has been evaluated.")

(defun optional-demo (a &optional (b (* a 10)) (c (+ a b) c-supplied-p))
  "B defaults to 10*A; C defaults to A+B (it can see the earlier parameters)."
  (list a b c c-supplied-p))

(defun key-demo (&key (x 1) (y (* x 2) y-supplied-p) ((:zed z) 3))
  "Keyword parameters: Y's default uses X; the variable Z is read from the keyword :ZED."
  (list x y y-supplied-p z))

(defun rest-key-demo (&rest arguments &key a &allow-other-keys)
  (list a arguments))

(defun aux-demo (n &aux (square (* n n)) (cube (* n square)))
  (list square cube))

(defun counted-default (&optional (x (incf *default-evaluations*)))
  x)

(defun call-with-list (function &rest arguments)
  "APPLY with an argument list built at run time, so that the compiler cannot see (and warn
about) a deliberately wrong call."
  (apply function (copy-list arguments)))
(deftest test-lambda-lists
  ;; &optional: defaults are evaluated at CALL time, left to right, and see earlier parameters
  (check (equal (optional-demo 1) '(1 10 11 nil)))
  (check (equal (optional-demo 1 2) '(1 2 3 nil)))
  (check (equal (optional-demo 1 2 3) '(1 2 3 t)))
  (check (equal (optional-demo 1 2 nil) '(1 2 nil t)))          ; SUPPLIED-P distinguishes NIL from absent
  (setf *default-evaluations* 0)
  (counted-default) (counted-default)
  (check (= *default-evaluations* 2))                           ; evaluated per call, not once
  (check (eql (counted-default 99) 99))
  (check (= *default-evaluations* 2))                           ; not evaluated when supplied
  ;; &key
  (check (equal (key-demo) '(1 2 nil 3)))
  (check (equal (key-demo :x 5) '(5 10 nil 3)))
  (check (equal (key-demo :y 7) '(1 7 t 3)))
  (check (equal (key-demo :zed 9) '(1 2 nil 9)))
  (check (equal (key-demo :y nil) '(1 nil t 3)))
  (check (equal (key-demo :x 1 :x 2) '(1 2 nil 3)))             ; the FIRST of a repeated key wins
  (check (equal (key-demo :y 1 :x 5) '(5 1 t 3)))               ; order of keys is free
  ;; &rest and &key together: the list keeps the keywords
  (check (equal (rest-key-demo :a 1 :b 2) '(1 (:a 1 :b 2))))
  (check (equal (rest-key-demo) '(nil nil)))
  ;; &aux: local variables with initial forms, left to right
  (check (equal (aux-demo 3) '(9 27))))

(deftest test-argument-count-errors
  (flet ((signals-program-error (function &rest arguments)
           (handler-case (progn (apply #'call-with-list function arguments) nil)
             (program-error () t))))
    (check (signals-program-error #'optional-demo))                       ; too few
    (check (signals-program-error #'optional-demo 1 2 3 4))               ; too many
    (check (signals-program-error #'key-demo :x))                         ; odd keyword list
    (check (signals-program-error #'key-demo :bogus 1))                   ; unknown key
    (check (not (signals-program-error #'key-demo :bogus 1 :allow-other-keys t)))
    (check (not (signals-program-error #'rest-key-demo :anything 1)))     ; &allow-other-keys
    (check (signals-program-error #'aux-demo))                            ; &aux takes no argument
    (check (signals-program-error #'aux-demo 1 2))))
(defun naive-wrapper (function log)
  "Wraps FUNCTION and logs, but returns only the FIRST value."
  (lambda (&rest arguments)
    (let ((result (apply function arguments)))
      (funcall log arguments (list result))
      result)))

(defun value-preserving-wrapper (function log)
  "Wraps FUNCTION and logs the argument list and ALL the values, and returns all of them."
  (lambda (&rest arguments)
    (let ((results (multiple-value-list (apply function arguments))))
      (funcall log arguments results)
      (values-list results))))
(deftest test-multiple-values
  (check (equal (multiple-value-list (values 1 2 3)) '(1 2 3)))
  (check (equal (multiple-value-list (values)) '()))
  (check (equal (multiple-value-list (floor 7 2)) '(3 1)))
  ;; MULTIPLE-VALUE-BIND: missing values are NIL, extra values are dropped
  (check (equal (multiple-value-bind (a b c) (values 1 2) (list a b c)) '(1 2 nil)))
  (check (equal (multiple-value-bind (a) (values 1 2 3) (list a)) '(1)))
  (check (eql (nth-value 1 (floor 7 2)) 1))
  (check (null (nth-value 5 (floor 7 2))))
  ;; where only the first value survives
  (check (equal (list (floor 7 2)) '(3)))
  (check (eql (let ((x (floor 7 2))) x) 3))
  (check (equal (multiple-value-list (prog1 (values 1 2) 3)) '(1)))      ; PROG1 returns one value
  (check (equal (multiple-value-list (multiple-value-prog1 (values 1 2) 3)) '(1 2)))
  (check (equal (multiple-value-list (or (values 1 2) 3)) '(1)))         ; a non-last form of OR
  (check (equal (multiple-value-list (or nil (values 1 2))) '(1 2)))     ; the LAST form passes all
  (check (equal (multiple-value-list (if t (values 1 2) 3)) '(1 2)))
  (check (equal (multiple-value-list (progn 0 (values 1 2))) '(1 2)))
  (check (equal (multiple-value-list (funcall #'floor 7 2)) '(3 1)))
  (check (equal (multiple-value-call #'list (values 1 2) (values 3 4)) '(1 2 3 4)))
  ;; the limits are implementation-dependent but have standard minimums
  (check (>= multiple-values-limit 20))
  (check (>= call-arguments-limit 50))
  ;; a wrapper that forgets the secondary values breaks callers; the other one does not
  (let ((log '()))
    (flet ((record (arguments results) (push (list arguments results) log)))
      (let ((naive (naive-wrapper #'floor #'record))
            (good (value-preserving-wrapper #'floor #'record)))
        (check (equal (multiple-value-list (funcall naive 7 2)) '(3)))
        (check (equal (multiple-value-list (funcall good 7 2)) '(3 1)))
        (check (equal (multiple-value-list (funcall (value-preserving-wrapper #'values #'record)))
                      '()))                                              ; zero values survive too
        (check (equal (first (reverse log)) '((7 2) (3))))
        (check (equal (second (reverse log)) '((7 2) (3 1))))))))
(deftest test-functions-are-objects
  (check (functionp #'car))
  (check (functionp (lambda (x) x)))
  (check (not (functionp 'car)))                       ; a SYMBOL is not a function...
  (check (eql (funcall 'car '(1 2)) 1))                ; ...but FUNCALL accepts one
  (check (eq (symbol-function 'car) #'car))
  (check (eq (fdefinition 'car) #'car))
  (check (functionp (fdefinition '(setf car))))        ; SETF functions have names too
  (check (eq #'car #'car))
  (check (not (eq (lambda (x) x) (lambda (x) x))))     ; two separate closures
  (check (equal (mapcar #'funcall (list #'1+ #'1- #'abs) '(1 1 -5)) '(2 0 5)))
  ;; changing a global function changes the callers that go through its name
  (with-scratch-package (p)
    (let ((name (intern "F" p)))
      (setf (fdefinition name) (lambda () :old))
      (let ((caller (compile nil `(lambda () (,name)))))
        (check (eq (funcall caller) :old))
        (setf (fdefinition name) (lambda () :new))
        (check (eq (funcall caller) :new))
        (fmakunbound name)
        (check (handler-case (progn (funcall caller) nil) (undefined-function () t)))))))
(defun call-counting (function)
  "Returns (values WRAPPED COUNTER): WRAPPED calls FUNCTION; (funcall COUNTER) says how often."
  (let ((count 0))
    (values (lambda (&rest arguments) (incf count) (apply function arguments))
            (lambda () count))))

(defun fold-left (function initial list)
  "A model of REDUCE: ((initial f x1) f x2) ... written as a loop."
  (let ((accumulator initial))
    (dolist (x list accumulator)
      (setf accumulator (funcall function accumulator x)))))

(defun fold-right (function initial list)
  "A model of REDUCE :FROM-END T: x1 f (x2 f (... (xn f initial)))."
  (if (null list)
      initial
      (funcall function (first list) (fold-right function initial (rest list)))))
(deftest test-the-mapping-and-reducing-functions
  ;; the shortest list decides
  (check (equal (mapcar #'+ '(1 2 3) '(10 20)) '(11 22)))
  (check (equal (mapcar #'list '(1 2) '(a b) '(x y)) '((1 a x) (2 b y))))
  ;; MAPC returns its FIRST list argument; MAPLIST walks the conses
  (check (let ((seen '())) (equal (mapc (lambda (x) (push x seen)) '(1 2)) '(1 2))))
  (check (equal (maplist #'length '(a b c)) '(3 2 1)))
  ;; MAPCAN splices the results with NCONC, so it DESTROYS the lists the function returns
  (let ((a (list 1)) (b (list 2)))
    (check (equal (mapcan (lambda (x) (if (eq x :a) a b)) '(:a :b)) '(1 2)))
    (check (equal a '(1 2))))                          ; A was modified
  (check (equal (mapcan (lambda (x) (list x x)) '(1 2)) '(1 1 2 2)))   ; fresh lists are fine
  ;; REDUCE: what is called, and in which order
  (check (equal (reduce #'list '(1 2 3)) '((1 2) 3)))
  (check (equal (reduce #'list '(1 2 3) :from-end t) '(1 (2 3))))
  (check (equal (reduce #'list '(1 2 3) :initial-value 0) '(((0 1) 2) 3)))
  (check (equal (reduce #'list '(1 2 3) :initial-value 0 :from-end t) '(1 (2 (3 0)))))
  (check (eql (reduce #'list '(7)) 7))                 ; ONE element: the function is NOT called
  (check (eql (reduce #'+ nil) 0))                     ; EMPTY: called with no arguments
  (check (handler-case (progn (call-with-list #'reduce #'- nil) nil) (error () t)))   ; (-) is an error
  (check (eql (reduce #'+ '((1) (2) (3)) :key #'car) 6))
  ;; the short-circuiting predicates stop at the first decisive element
  (multiple-value-bind (counted counter) (call-counting #'evenp)
    (check (some counted '(1 3 4 5 6 7)))
    (check (= (funcall counter) 3)))
  (multiple-value-bind (counted counter) (call-counting #'oddp)
    (check (not (every counted '(1 3 4 5 7))))
    (check (= (funcall counter) 3)))
  (check (eq (every #'evenp nil) t))
  (check (null (some #'evenp nil))))

(deftest test-sequence-functions-against-models
  (check (for-all ((l (lambda (rng) (random-int-list rng 9 9))))
           (and (equal (mapcar #'1+ l) (loop for x in l collect (1+ x)))
                (equal (remove-if #'evenp l) (loop for x in l unless (evenp x) collect x))
                (equal (remove-if-not #'evenp l) (loop for x in l when (evenp x) collect x))
                (eql (count-if #'evenp l) (loop for x in l count (evenp x)))
                (eql (find-if #'evenp l) (loop for x in l when (evenp x) return x))
                (eql (position-if #'evenp l) (loop for x in l for i from 0 when (evenp x) return i))
                (eq (and (some #'evenp l) t) (and (loop for x in l thereis (evenp x)) t))
                (eq (every #'evenp l) (loop for x in l always (evenp x)))
                (eql (reduce #'+ l) (loop for x in l sum x)))))
  ;; REDUCE against the two models, with a function that is NOT associative
  (check (for-all ((l (lambda (rng) (random-int-list rng 7 9)))
                    (init (gen-integer 0 9)))
           (let ((f (lambda (a b) (list a b))))
             (and (equal (reduce f l :initial-value init) (fold-left f init l))
                  (equal (reduce f l :initial-value init :from-end t) (fold-right f init l))
                  (or (null l) (equal (reduce f l) (fold-left f (first l) (rest l))))
                  (or (null l) (equal (reduce f l :from-end t)
                                      (let ((r (reverse l)))
                                        (fold-right f (first r) (reverse (rest r))))))))))
  ;; with an associative function the direction does not matter
  (check (for-all ((l (lambda (rng) (random-int-list rng 9 9))))
           (equal (reduce #'+ l) (reduce #'+ l :from-end t))))
  ;; mapcar and mapc visit the same elements in the same order
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (let ((a '()) (b '()))
             (mapcar (lambda (x) (push x a) x) l)
             (mapc (lambda (x) (push x b)) l)
             (equal a b)))))
(defun compose (&rest functions)
  "A function applying FUNCTIONS right to left: (compose f g) is x -> f(g(x)). The rightmost
function may take any arguments; every other function receives the one value before it.
(compose) is the identity function."
  (if (null functions)
      #'identity
      (let ((reversed (reverse functions)))
        (lambda (&rest arguments)
          (let ((result (apply (first reversed) arguments)))
            (dolist (function (rest reversed) result)
              (setf result (funcall function result))))))))

(defun curry (function &rest leading)
  "Fix the first arguments of FUNCTION."
  (lambda (&rest more) (apply function (append leading more))))

(defun rcurry (function &rest trailing)
  "Fix the last arguments of FUNCTION."
  (lambda (&rest more) (apply function (append more trailing))))

(defun flip (function)
  "Swap the two arguments of a binary FUNCTION."
  (lambda (a b) (funcall function b a)))

(defun juxt (&rest functions)
  "A function returning the list of every function's result on the same arguments."
  (lambda (&rest arguments)
    (mapcar (lambda (function) (apply function arguments)) functions)))

(defparameter *unary-pool*
  (list #'1+ #'1- #'abs (lambda (x) (* 2 x)) (lambda (x) (- x)) (lambda (x) (mod x 7)) #'identity)
  "Total unary functions on integers, for law tests.")

(defun gen-unary-function ()
  (lambda (rng) (nth (random-below rng (length *unary-pool*)) *unary-pool*)))
(deftest test-composition-and-partial-application
  (check (eql (funcall (compose #'1+ #'abs) -5) 6))               ; right to left
  (check (eql (funcall (compose #'abs #'1+) -5) 4))
  (check (eql (funcall (compose) 7) 7))
  (check (eql (funcall (compose #'1+ #'+) 1 2 3) 7))              ; the rightmost takes all arguments
  (check (eql (funcall (curry #'+ 10) 5) 15))
  (check (eql (funcall (curry #'- 10) 3) 7))
  (check (eql (funcall (rcurry #'- 10) 3) -7))
  (check (eql (funcall (flip #'-) 1 10) 9))
  (check (equal (funcall (juxt #'1+ #'1- #'list) 5) '(6 4 (5))))
  (check (equal (funcall (curry #'list 1 2)) '(1 2)))
  ;; the laws, on random functions and inputs
  (check (for-all ((f (gen-unary-function)) (g (gen-unary-function)) (h (gen-unary-function))
                   (x (gen-integer -20 20)))
           (and (eql (funcall (compose f (compose g h)) x)
                     (funcall (compose (compose f g) h) x))        ; associativity
                (eql (funcall (compose f #'identity) x) (funcall f x))   ; right identity
                (eql (funcall (compose #'identity f) x) (funcall f x))   ; left identity
                (eql (funcall (compose f g h) x) (funcall f (funcall g (funcall h x))))
                (eql (funcall (compose f) x) (funcall f x)))))
  (check (for-all ((a (gen-integer -9 9)) (b (gen-integer -9 9)) (c (gen-integer -9 9)))
           (and (eql (funcall (curry #'- a) b) (- a b))
                (eql (funcall (rcurry #'- a) b) (- b a))
                (eql (funcall (flip (flip #'-)) a b) (- a b))      ; flip is an involution
                (eql (funcall (flip #'-) a b) (- b a))
                (equal (funcall (curry #'list a b) c) (list a b c))
                (equal (funcall (juxt #'+ #'-) a b) (list (+ a b) (- a b)))))))
(defvar *ch15-fib-calls* 0)

(defun naive-fib (n)
  (incf *ch15-fib-calls*)
  (if (< n 2) n (+ (naive-fib (- n 1)) (naive-fib (- n 2)))))

(defun memoize (function &key (test 'equal))
  "A caching version of FUNCTION, keyed on the argument list. Valid only for functions
whose result depends on nothing but their arguments; only the FIRST value is cached."
  (let ((cache (make-hash-table :test test)))
    (lambda (&rest arguments)
      (multiple-value-bind (value found) (gethash arguments cache)
        (if found
            value
            (setf (gethash arguments cache) (apply function arguments)))))))

(defun memoize-open (step &key (test 'equal))
  "Memoize a function written in OPEN-RECURSION style: STEP takes the function to recurse
through as its FIRST argument. The recursive calls go through the cache because the memoized
function is what is passed in, whatever the compiler does with self-calls."
  (let ((cache (make-hash-table :test test)) (memoized nil))
    (setf memoized
          (lambda (&rest arguments)
            (multiple-value-bind (value found) (gethash arguments cache)
              (if found
                  value
                  (setf (gethash arguments cache)
                        (apply step memoized arguments))))))
    memoized))

(defun fib-step (self n)
  (incf *ch15-fib-calls*)
  (if (< n 2) n (+ (funcall self (- n 1)) (funcall self (- n 2)))))
(deftest test-memoization
  ;; the plain wrapper caches repeated calls
  (let* ((calls 0) (f (memoize (lambda (x) (incf calls) (* x x)))))
    (funcall f 9) (funcall f 9) (funcall f 3)
    (check (= calls 2)))
  ;; the unmemoized recursion makes 21891 calls for fib(20): calls(n) = 2*fib(n+1) - 1
  (setf *ch15-fib-calls* 0)
  (check (= (naive-fib 20) 6765))
  (check (= *ch15-fib-calls* 21891))
  ;; a recursive function that is LOCAL (LABELS) cannot be memoized from outside: the inner
  ;; calls refer to the local function, never to the wrapper. This is guaranteed.
  (let ((calls 0))
    (labels ((fib (n) (incf calls) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))
      (let ((wrapped (memoize #'fib)))
        (check (= (funcall wrapped 20) 6765))
        (check (= calls 21891)))))
  ;; Replacing a GLOBAL function's definition does reach the inner calls on SBCL, because
  ;; SBCL compiles a self-call in DEFUN as a call through the name. The standard allows a
  ;; compiler to optimize such self-calls (HyperSpec 3.2.2.3), so this is SBCL's behavior.
  (let ((original (fdefinition 'naive-fib)))
    (unwind-protect
         (progn (setf *ch15-fib-calls* 0)
                (setf (fdefinition 'naive-fib) (memoize original))
                (check (= (naive-fib 20) 6765))
                (check (= *ch15-fib-calls* 21)))              ; each of fib(0)..fib(20) once
      (setf (fdefinition 'naive-fib) original)))
  ;; the open-recursion style does not depend on the compiler at all
  (let ((memo (memoize-open #'fib-step)))
    (setf *ch15-fib-calls* 0)
    (check (= (funcall memo 20) 6765))
    (check (= *ch15-fib-calls* 21))
    (check (= (funcall memo 80) 23416728348467685))
    (check (= *ch15-fib-calls* 81))                           ; 21 + 60 new values
    (check (= (funcall memo 20) 6765))
    (check (= *ch15-fib-calls* 81)))                          ; a cache hit
  ;; keys: EQUAL compares strings by content, EQL does not; EQUALP also ignores case
  (let ((counter 0))
    (let ((by-equal (memoize (lambda (s) (incf counter) (length s))))
          (by-eql (memoize (lambda (s) (incf counter) (length s)) :test 'eql))
          (by-equalp (memoize (lambda (s) (incf counter) (length s)) :test 'equalp)))
      (funcall by-equal (copy-seq "ab")) (funcall by-equal (copy-seq "ab"))
      (check (= counter 1))
      (setf counter 0)
      (funcall by-eql (copy-seq "ab")) (funcall by-eql (copy-seq "ab"))
      (check (= counter 2))                                ; (list "ab") is a new object each time
      (setf counter 0)
      (funcall by-equalp (copy-seq "Ab")) (funcall by-equalp (copy-seq "aB"))
      (check (= counter 1))))
  ;; only the first value survives, even on the call that computes it: SETF returns one value
  (let ((f (memoize #'floor)))
    (check (equal (multiple-value-list (funcall f 7 2)) '(3)))
    (check (equal (multiple-value-list (funcall f 7 2)) '(3)))
    (check (equal (multiple-value-list (floor 7 2)) '(3 1)))))        ; the original has both
(defstruct (promise (:constructor make-promise (thunk)))
  "A delayed computation: THUNK until it has run, then its VALUE."
  thunk (value nil) (done nil))

(defmacro delay (&body body)
  "A promise for BODY. BODY is not evaluated now; it is evaluated by FORCE, at most once."
  `(make-promise (lambda () ,@body)))

(defun force (promise)
  "The value of PROMISE: evaluate its body on the first call, remember the result."
  (unless (promise-done promise)
    (let ((value (funcall (promise-thunk promise))))
      (setf (promise-value promise) value
            (promise-done promise) t
            (promise-thunk promise) nil)))          ; let go of the captured environment
  (promise-value promise))

(defmacro lazy-cons (head tail)
  "A stream cell: HEAD now, TAIL delayed."
  `(cons ,head (delay ,tail)))

(defun lazy-car (stream) (car stream))
(defun lazy-cdr (stream) (force (cdr stream)))

(defun lazy-from (n)
  "The infinite stream N, N+1, N+2, ..."
  (lazy-cons n (lazy-from (1+ n))))

(defun lazy-take (n stream)
  "The first N elements of STREAM. The tail is forced only when another element is still needed."
  (loop for i from 1 to n
        while stream
        collect (lazy-car stream)
        do (when (< i n)
             (setf stream (lazy-cdr stream)))))

(defun lazy-map (function stream)
  (when stream
    (lazy-cons (funcall function (lazy-car stream))
               (lazy-map function (lazy-cdr stream)))))

(defun lazy-filter (predicate stream)
  (loop while (and stream (not (funcall predicate (lazy-car stream))))
        do (setf stream (lazy-cdr stream)))
  (when stream
    (lazy-cons (lazy-car stream)
               (lazy-filter predicate (lazy-cdr stream)))))

(defun lazy-sieve (stream)
  "The Sieve of Eratosthenes on a stream of integers starting with a prime."
  (let ((prime (lazy-car stream)))
    (lazy-cons prime
               (lazy-sieve (lazy-filter (lambda (n) (plusp (mod n prime)))
                                        (lazy-cdr stream))))))
(deftest test-promises
  (let* ((evaluations 0) (p (delay (incf evaluations) :result)))
    (check (= evaluations 0))                          ; nothing yet
    (check (eq (force p) :result))
    (check (eq (force p) :result))
    (check (= evaluations 1)))                         ; exactly once
  ;; after the first FORCE the thunk (and the environment it captured) is released
  (let ((p (delay :v)))
    (force p)
    (check (null (promise-thunk p))))
  ;; the body can be forced for its value even if it is NIL, and runs once
  (let* ((n 0) (p (delay (incf n) nil)))
    (force p) (force p)
    (check (= n 1)))
  ;; an ERROR inside is not cached: nothing was stored, so the next FORCE tries again
  (let* ((attempts 0) (p (delay (incf attempts) (error "no"))))
    (check (handler-case (progn (force p) nil) (error () t)))
    (check (handler-case (progn (force p) nil) (error () t)))
    (check (= attempts 2)))
  ;; why DELAY must be a macro: a function would evaluate its argument first
  (let ((evaluated nil))
    (flet ((eager-delay (value) (lambda () value)))
      (eager-delay (setf evaluated t)))
    (check evaluated)
    (setf evaluated nil)
    (delay (setf evaluated t))
    (check (not evaluated))))

(deftest test-lazy-streams
  (check (equal (lazy-take 5 (lazy-from 1)) '(1 2 3 4 5)))
  (check (equal (lazy-take 0 (lazy-from 1)) '()))
  (check (equal (lazy-take 5 (lazy-filter #'evenp (lazy-map (lambda (x) (* x x)) (lazy-from 1))))
                '(4 16 36 64 100)))
  (check (equal (lazy-take 10 (lazy-sieve (lazy-from 2))) '(2 3 5 7 11 13 17 19 23 29)))
  ;; laziness: exactly the demanded prefix is computed
  (let ((computed 0))
    (lazy-take 3 (lazy-map (lambda (x) (incf computed) x) (lazy-from 1)))
    (check (= computed 3)))
  ;; the cells are shared: asking again does not recompute
  (let* ((computed 0)
         (stream (lazy-map (lambda (x) (incf computed) x) (lazy-from 1))))
    (lazy-take 4 stream)
    (lazy-take 4 stream)
    (check (= computed 4)))
  ;; against a model: the first N of f(k), f(k+1), ...
  (check (for-all ((k (gen-integer 0 9)) (n (gen-integer 0 12)))
           (equal (lazy-take n (lazy-map (lambda (x) (* 3 x)) (lazy-from k)))
                  (loop for i from k repeat n collect (* 3 i)))))
  (check (for-all ((n (gen-integer 0 12)))
           (equal (lazy-take n (lazy-filter #'oddp (lazy-from 0)))
                  (loop for i from 1 by 2 repeat n collect i)))))
(defun count-down (n)
  "A self tail call: the recursive call is the last thing the function does."
  (if (zerop n) :done (count-down (1- n))))

(defun sum-to-accumulating (n accumulator)
  (if (zerop n) accumulator (sum-to-accumulating (1- n) (+ accumulator n))))

(deftest test-tail-calls-in-sbcl
  ;; The standard does NOT require tail-call elimination. SBCL performs it for calls in tail
  ;; position when debug is below 3 (the default is 1), so these deep recursions run in constant
  ;; stack. In an implementation without it they would exhaust the stack; the expectation
  ;; here is SBCL's.
  (check (eq (count-down 3000000) :done))
  (check (= (sum-to-accumulating 2000000 0) (/ (* 2000000 2000001) 2))))
