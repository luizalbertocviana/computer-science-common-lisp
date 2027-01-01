(in-package :cs)

(defun ascii-octets (string)
  "The character codes of STRING, which must all be below 128."
  (map 'vector (lambda (c)
                 (let ((code (char-code c)))
                   (assert (< code 128) () "Not ASCII: ~S" c)
                   code))
       string))

(defun fnv-1a (octets &key (bits 32))
  "The 32- or 64-bit FNV-1a hash of a sequence of bytes."
  (multiple-value-bind (hash prime)
      (ecase bits
        (32 (values #x811C9DC5 #x01000193))
        (64 (values #xCBF29CE484222325 #x100000001B3)))
    (map nil (lambda (byte)
               (setf hash (ldb (byte bits 0) (* (logxor hash byte) prime))))
         octets)
    hash))

(deftest test-fnv-1a
  ;; Published test values of the FNV authors.
  (check (= (fnv-1a (ascii-octets "")) #x811C9DC5))
  (check (= (fnv-1a (ascii-octets "a")) #xE40C292C))
  (check (= (fnv-1a (ascii-octets "foobar")) #xBF9CF968))
  (check (= (fnv-1a (ascii-octets "") :bits 64) #xCBF29CE484222325))
  (check (= (fnv-1a (ascii-octets "a") :bits 64) #xAF63DC4C8601EC8C)))
(defun polynomial-hash (string base prime)
  (let ((hash 0))
    (loop for c across string
          do (setf hash (mod (+ (* hash base) (char-code c) 1) prime)))
    hash))

(defun short-strings (alphabet max-length)
  (loop for n from 0 to max-length
        for level = (list "") then (loop for s in level
                                         append (loop for c across alphabet
                                                      collect (format nil "~A~C" s c)))
        append level))

(deftest test-polynomial-collision-bound
  ;; Every pair of the 40 strings of length <= 3, against every one of 257 bases.
  (let ((strings (short-strings "abz" 3))
        (worst 0))
    (check (= (length strings) 40))
    (loop for (a . rest) on strings
          do (dolist (b rest)
               (setf worst
                     (max worst (loop for x below 257
                                      count (= (polynomial-hash a x 257)
                                               (polynomial-hash b x 257)))))))
    ;; The bound n - 1 = 2 holds and is reached.
    (check (= worst 2)))
  ;; Why d = c + 1: without it a leading NUL character would vanish.
  (check (/= (polynomial-hash (coerce (list (code-char 0) #\a) 'string) 10 257)
             (polynomial-hash "a" 10 257))))
(defun make-tabulation (positions char-bits out-bits rng)
  (coerce (loop repeat positions
                collect (coerce (loop repeat (ash 1 char-bits)
                                      collect (random-below rng (ash 1 out-bits)))
                                'simple-vector))
          'simple-vector))

(defun tabulation-hash (tables key char-bits)
  "Xor of one table entry for each CHAR-BITS-wide character of KEY."
  (let ((hash 0))
    (dotimes (i (length tables) hash)
      (setf hash (logxor hash (svref (svref tables i)
                                     (ldb (byte char-bits (* i char-bits)) key)))))))

(defun all-bit-tabulations ()
  "All 256 fillings of two tables of four one-bit entries: every function of the family."
  (loop for bits below 256
        collect (flet ((table (start)
                         (coerce (loop for i below 4
                                       collect (ldb (byte 1 (+ start i)) bits))
                                 'simple-vector)))
                  (vector (table 0) (table 4)))))

(deftest test-tabulation-independence
  (let ((family (all-bit-tabulations)))
    ;; 3-independence, exactly: for every three distinct keys, each of the 8 outcomes
    ;; occurs for 256/8 = 32 of the functions.
    (check (loop for x below 16
                 always (loop for y from (1+ x) below 16
                              always (loop for z from (1+ y) below 16
                                           always (let ((counts (make-array 8 :initial-element 0)))
                                                    (dolist (f family)
                                                      (incf (aref counts
                                                                  (+ (* 4 (tabulation-hash f x 2))
                                                                     (* 2 (tabulation-hash f y 2))
                                                                     (tabulation-hash f z 2)))))
                                                    (every (lambda (c) (= c 32)) counts))))))
    ;; Not 4-independent: the corners of a rectangle always xor to zero.
    (check (every (lambda (f)
                    (zerop (logxor (tabulation-hash f #b0000 2) (tabulation-hash f #b0001 2)
                                   (tabulation-hash f #b0100 2) (tabulation-hash f #b0101 2))))
                  family))))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +mersenne-31+ 2147483647 "A prime; keys must be below it.")

  (defun affine-hash (a b key m)
    "The universal family of Chapter 41."
    (mod (mod (+ (* a key) b) +mersenne-31+) m))

  (defun draw-affine (rng)
    (values (1+ (random-below rng (1- +mersenne-31+)))
            (random-below rng (1- +mersenne-31+))))

  (defun build-injective (keys rng)
    "A vector (A B SLOTS) with length^2 slots and no two of KEYS in one slot."
    (let ((m (expt (length keys) 2)))
      (loop
        (multiple-value-bind (a b) (draw-affine rng)
          (let ((slots (make-array m :initial-element nil)))
            (when (dolist (key keys t)
                    (let ((i (affine-hash a b key m)))
                      (if (svref slots i)
                          (return nil)
                          (setf (svref slots i) key))))
              (return (vector a b slots))))))))

  (defun build-perfect (keys &key (seed 1))
    "A perfect hash table, (A B BUCKETS), for a list of distinct keys below 2^31 - 1."
    (dolist (key keys)
      (check-type key (integer 0 (2147483647))))
    (unless (= (length keys) (length (remove-duplicates keys)))
      (error "Perfect hashing needs distinct keys."))
    (let ((rng (make-rng seed))
          (m (max 1 (length keys))))
      (loop
        (multiple-value-bind (a b) (draw-affine rng)
          (let ((lists (make-array m :initial-element '())))
            (dolist (key keys)
              (push key (svref lists (affine-hash a b key m))))
            (when (<= (loop for list across lists sum (expt (length list) 2))
                      (* 4 m))
              (return (vector a b
                              (map 'simple-vector
                                   (lambda (list) (and list (build-injective list rng)))
                                   lists))))))))))

(defun perfect-member-p (table key)
  (and (typep key '(integer 0 (2147483647)))
       (let* ((buckets (svref table 2))
              (bucket (svref buckets (affine-hash (svref table 0) (svref table 1)
                                                  key (length buckets)))))
         (and bucket
              (let ((slots (svref bucket 2)))
                (eql key (svref slots (affine-hash (svref bucket 0) (svref bucket 1)
                                                   key (length slots)))))))))

(defun perfect-slot-count (table)
  (loop for bucket across (svref table 2)
        when bucket sum (length (svref bucket 2))))

(deftest test-perfect-hashing
  (check (for-all ((keys (gen-list (gen-integer 0 300) :max-length 60))
                   (seed (gen-integer 1 1000)))
           (let* ((set (remove-duplicates keys))
                  (table (build-perfect set :seed seed)))
             (and (loop for k from -2 to 302
                        always (eq (perfect-member-p table k) (and (member k set) t)))
                  (<= (perfect-slot-count table) (* 4 (max 1 (length set))))))))
  (let* ((keys (loop for i below 2000 collect (* i 1000003)))
         (table (build-perfect keys)))
    (check (every (lambda (k) (perfect-member-p table k)) keys))
    (check (notany (lambda (k) (perfect-member-p table (1+ k))) keys))
    (check (<= (perfect-slot-count table) 8000)))
  (check (not (perfect-member-p (build-perfect '(1 2)) "1")))
  (check (not (perfect-member-p (build-perfect '(5)) 2147483647))))
(defmacro define-perfect-set (name keys)
  "Define (NAME key) as a membership test for the literal integers KEYS, with the
perfect hash table computed at macroexpansion time."
  `(defun ,name (key)
     (perfect-member-p ,(build-perfect keys) key)))

(define-perfect-set redirect-status-p (301 302 303 307 308))

(deftest test-define-perfect-set
  (check (equal (loop for k from 0 below 600 when (redirect-status-p k) collect k)
                '(301 302 303 307 308)))
  ;; The table is a literal in the expansion, and bad keys fail at expansion time.
  (let ((form (macroexpand-1 '(define-perfect-set p (1 2 3)))))
    (check (vectorp (second (fourth form)))))
  (check (handler-case (progn (macroexpand-1 '(define-perfect-set p (1 1))) nil)
           (simple-error (e) (search "distinct" (princ-to-string e)))))
  (check (handler-case (progn (macroexpand-1 '(define-perfect-set p (1 -4))) nil)
           (type-error (e) (eql (type-error-datum e) -4)))))
(define-condition cuckoo-failure (error) ()
  (:report "No rebuild could place every key; the hash function is too weak."))

(defstruct (cuckoo (:constructor %make-cuckoo (hash seed left right)))
  hash seed left right (count 0))

(defun make-cuckoo (&key (size 8) (hash #'mix64) (seed 0))
  (%make-cuckoo hash seed
                (make-array size :initial-element nil)
                (make-array size :initial-element nil)))

(defun cuckoo-vector (table side)
  (if (zerop side) (cuckoo-left table) (cuckoo-right table)))

(defun cuckoo-index (table side key)
  (mod (funcall (cuckoo-hash table) key (+ (* 2 (cuckoo-seed table)) side))
       (length (cuckoo-left table))))

(defun cuckoo-member-p (table key)
  (or (eql key (svref (cuckoo-left table) (cuckoo-index table 0 key)))
      (eql key (svref (cuckoo-right table) (cuckoo-index table 1 key)))))

(defun cuckoo-place (table key)
  "Put an absent KEY in TABLE by moving others. Returns T, or NIL with TABLE unchanged."
  (let ((homeless key)
        (side 0)
        (path '()))
    (loop repeat (+ 8 (* 4 (integer-length (length (cuckoo-left table)))))
          do (let ((i (cuckoo-index table side homeless)))
               (push (cons side i) path)
               (rotatef homeless (svref (cuckoo-vector table side) i))
               (unless homeless
                 (return-from cuckoo-place t))
               (setf side (- 1 side))))
    ;; PATH is newest first: swapping along it reverses every move.
    (loop for (s . i) in path
          do (rotatef homeless (svref (cuckoo-vector table s) i)))
    nil))

(defun cuckoo-keys (table)
  (remove nil (concatenate 'list (cuckoo-left table) (cuckoo-right table))))

(defun cuckoo-rebuild (table keys size)
  "Install KEYS under new functions. TABLE changes only if every key finds a place."
  (loop for attempt from 1 to 64
        do (let ((fresh (make-cuckoo :size (* size (ash 1 (floor (1- attempt) 8)))
                                     :hash (cuckoo-hash table)
                                     :seed (+ (cuckoo-seed table) attempt))))
             (when (every (lambda (k) (cuckoo-place fresh k)) keys)
               (setf (cuckoo-seed table) (cuckoo-seed fresh)
                     (cuckoo-left table) (cuckoo-left fresh)
                     (cuckoo-right table) (cuckoo-right fresh)
                     (cuckoo-count table) (length keys))
               (return-from cuckoo-rebuild t))))
  (error 'cuckoo-failure))

(defun cuckoo-add (table key)
  "Add KEY. Returns true if it was absent."
  (check-type key (integer 0))
  (unless (cuckoo-member-p table key)
    (let ((size (length (cuckoo-left table))))
      (cond ((> (1+ (cuckoo-count table)) (* 4/5 size)) ; total load stays below 1/2
             (cuckoo-rebuild table (cons key (cuckoo-keys table)) (* 2 size)))
            ((cuckoo-place table key)
             (incf (cuckoo-count table)))
            (t
             (cuckoo-rebuild table (cons key (cuckoo-keys table)) size))))
    t))

(defun cuckoo-valid-p (table)
  (let ((keys (cuckoo-keys table)))
    (and (= (length keys) (cuckoo-count table))
         (= (length keys) (length (remove-duplicates keys)))
         (every (lambda (k) (cuckoo-member-p table k)) keys)
         (<= (cuckoo-count table) (* 4/5 (length (cuckoo-left table)))))))

(defun digit-hash (key seed)
  "The two functions of the trace in 64.6: the last two digits of KEY in base 5."
  (if (evenp seed) (mod key 5) (floor key 5)))

(deftest test-cuckoo-trace
  (let ((table (make-cuckoo :size 5 :hash #'digit-hash)))
    (dolist (k '(3 8 13 28 18))
      (check (cuckoo-place table k)))
    (check (equalp (cuckoo-left table) #(nil nil nil 3 nil)))
    (check (equalp (cuckoo-right table) #(28 8 13 18 nil)))))

(deftest test-cuckoo-model
  (check (for-all ((keys (gen-list (gen-integer 0 60) :max-length 50)))
           (let ((table (make-cuckoo :size 2))
                 (model '()))
             (and (loop for k in keys
                        always (and (eq (cuckoo-add table k) (not (member k model)))
                                    (progn (pushnew k model) (cuckoo-valid-p table))))
                  (loop for k from 0 to 61
                        always (eq (cuckoo-member-p table k) (and (member k model) t))))))))

(deftest test-cuckoo-growth-on-rebuild
  ;; Keys 0, 1, 2 hash to 0, 8, 16: one slot per side in a table of 8, whatever the
  ;; seed. Only a larger table can separate them.
  (let ((table (make-cuckoo :hash (lambda (k seed) (declare (ignore seed)) (* 8 k)))))
    (dotimes (k 3)
      (cuckoo-add table k))
    (check (= (length (cuckoo-left table)) 16))
    (check (cuckoo-valid-p table))
    (check (= (cuckoo-count table) 3))))

(deftest test-cuckoo-failure
  ;; A function that is useless for the first seeds forces rebuilds until it improves.
  (let ((table (make-cuckoo :hash (lambda (k seed) (if (< seed 10) 0 (mix64 k seed))))))
    (dotimes (k 20)
      (cuckoo-add table k))
    (check (cuckoo-valid-p table))
    (check (= (cuckoo-count table) 20))
    (check (>= (cuckoo-seed table) 5)))
  ;; A function that is always useless: two keys fit, a third cannot, nothing is lost.
  (let ((table (make-cuckoo :hash (constantly 0))))
    (cuckoo-add table 1)
    (cuckoo-add table 2)
    (let ((left (copy-seq (cuckoo-left table)))
          (right (copy-seq (cuckoo-right table))))
      (check (not (cuckoo-place table 3)))
      (check (equalp (cuckoo-left table) left))
      (check (equalp (cuckoo-right table) right)))
    (check (handler-case (progn (cuckoo-add table 3) nil) (cuckoo-failure () t)))
    (check (and (cuckoo-member-p table 1) (cuckoo-member-p table 2)
                (not (cuckoo-member-p table 3))
                (= (cuckoo-count table) 2)))))
(defun string-hash64 (string)
  (mix64 (fnv-1a (ascii-octets string) :bits 64)))

(defun make-hash-ring (nodes &key (replicas 100))
  "NODES are distinct ASCII strings, at least one. A sorted vector of (point . node)."
  (assert nodes)
  (sort (coerce (loop for node in nodes
                      append (loop for i below replicas
                                   collect (cons (mix64 (string-hash64 node) i) node)))
                'simple-vector)
        (lambda (a b)
          (or (< (car a) (car b))
              (and (= (car a) (car b)) (string< (cdr a) (cdr b)) t)))))

(defun ring-node (ring key)
  "The node of the first point at or after KEY's hash, going round."
  (let ((i (lower-bound ring (mix64 key) :key #'car)))
    (cdr (svref ring (mod i (length ring))))))

(defun rendezvous-node (nodes key)
  (let ((best nil)
        (best-score -1))
    (dolist (node nodes best)
      (let ((score (mix64 (logxor (string-hash64 node) key))))
        (when (or (> score best-score)
                  (and (= score best-score) (string< node best)))
          (setf best node
                best-score score))))))

(defun jump-hash (key buckets)
  "Lamping and Veach: a bucket in [0, BUCKETS) for a 64-bit KEY."
  (check-type key (unsigned-byte 64))
  (check-type buckets (integer 1))
  (let ((b -1)
        (j 0))
    (loop while (< j buckets)
          do (setf b j
                   key (ldb (byte 64 0) (1+ (* key 2862933555777941757)))
                   j (floor (* (1+ b) (/ 2147483648d0
                                         (float (1+ (ash key -33)) 1d0))))))
    b))

(defun moved-keys (before after keys)
  "The (old . new) pairs of the keys whose assignment differs."
  (loop for key in keys
        for old = (funcall before key)
        for new = (funcall after key)
        unless (equal old new)
          collect (cons old new)))

(defparameter *hash-nodes* '("ant" "bee" "cat" "dog" "eel" "fox" "gnu" "hen" "ibis" "jay"))

(deftest test-consistent-hashing
  (let ((keys (loop for k below 3000 collect k))
        (more (cons "kiwi" *hash-nodes*)))
    (dolist (assign (list (lambda (nodes)
                            (let ((ring (make-hash-ring nodes)))
                              (lambda (k) (ring-node ring k))))
                          (lambda (nodes)
                            (lambda (k) (rendezvous-node nodes k)))))
      (let ((ten (funcall assign *hash-nodes*))
            (eleven (funcall assign more)))
        ;; Adding a node moves keys only TO it; read backwards, removing it moves only ITS keys.
        (let ((moved (moved-keys ten eleven keys)))
          (check moved)
          (check (every (lambda (pair) (equal (cdr pair) "kiwi")) moved))
          (check (< (length moved) 600)))
        ;; The order in which nodes are listed does not matter.
        (check (null (moved-keys ten (funcall assign (reverse *hash-nodes*)) keys))))))
  (check (equal (rendezvous-node '("only") 5) "only"))
  (check (equal (ring-node (make-hash-ring '("only")) 5) "only"))
  ;; Past the last point the search wraps round to the first.
  (check (equal (ring-node (vector (cons 0 "first") (cons 1 "last")) 5) "first")))

(deftest test-jump-hash
  (check (loop for k below 500
               for key = (mix64 k)
               always (and (= (jump-hash key 1) 0)
                           (loop for n from 1 below 40
                                 for old = (jump-hash key n)
                                 for new = (jump-hash key (1+ n))
                                 always (and (< -1 old n) (or (= new old) (= new n)))))))
  ;; All ten buckets are used, none wildly: 10,000 keys, 1,000 expected in each.
  (let ((counts (make-array 10 :initial-element 0)))
    (dotimes (k 10000)
      (incf (aref counts (jump-hash (mix64 k) 10))))
    (check (every (lambda (c) (< 850 c 1150)) counts))))

(defun ring-imbalance (replicas)
  "Largest load divided by mean load, for 10,000 keys on the ten nodes."
  (let ((ring (make-hash-ring *hash-nodes* :replicas replicas))
        (loads (make-hash-table :test 'equal)))
    (dotimes (k 10000)
      (incf (gethash (ring-node ring k) loads 0)))
    (/ (loop for c being the hash-values of loads maximize c) 1000)))

(deftest test-ring-balance
  (check (< (ring-imbalance 200) (ring-imbalance 1))))
