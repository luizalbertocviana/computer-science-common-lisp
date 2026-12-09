(in-package :cs)

(defun log2 (x)
  (/ (log (float x 1d0)) (log 2d0)))

(defun entropy (distribution)
  "Shannon entropy in bits (a double-float). DISTRIBUTION is a space: entries (value . probability).
Zero-probability entries contribute nothing (0 log 0 = 0)."
  (+ 0d0 (- (loop for entry in distribution
                  for p = (cdr entry)
                  unless (zerop p) sum (* (float p 1d0) (log2 p))))))

(defun marginal (joint index)
  "The distribution of component INDEX of the outcomes (lists) of the space JOINT."
  (distribution-of joint (lambda (outcome) (nth index outcome))))

(defun conditional-entropy (joint)
  "H(Y | X) for a joint space of outcomes (x y), computed DIRECTLY as the average, over x,
of the entropy of the conditional distribution of y."
  (loop for (x . px) in (marginal joint 0)
        unless (zerop px)
          sum (* (float px 1d0)
                 (entropy (weighted-space
                           (loop for (outcome . weight) in joint
                                 when (equal (first outcome) x)
                                   collect (cons (second outcome) weight)))))))

(defun mutual-information (joint)
  "I(X; Y) = H(X) + H(Y) - H(X, Y)."
  (- (+ (entropy (marginal joint 0)) (entropy (marginal joint 1)))
     (entropy joint)))

(defun kl-divergence (p q)
  "D(p || q) in bits, or :INFINITY when q is zero where p is not. P and Q are spaces."
  (let ((total 0d0))
    (loop for (value . pv) in p
          unless (zerop pv)
            do (let ((qv (or (cdr (assoc value q :test #'equal)) 0)))
                 (when (zerop qv) (return-from kl-divergence :infinity))
                 (incf total (* (float pv 1d0) (log2 (/ pv qv))))))
    total))

(defun binary-entropy (p)
  (entropy (list (cons 1 p) (cons 0 (- 1 p)))))

(defun uniform-over (n)
  (uniform-space (loop for i below n collect i)))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun prefix-free-p (codes)
    "True if no string in CODES is a prefix of another (duplicates count as violations)."
    (loop for (a . rest) on codes
          always (notany (lambda (b)
                           (let ((short (min (length a) (length b))))
                             (string= a b :end1 short :end2 short)))
                         rest)))

  (defun kraft-sum (codes)
    "The sum over CODES of 2^-length, exactly (a rational)."
    (loop for code in codes sum (expt 1/2 (length code)))))

(defun prefix-code-from-lengths (lengths)
  "A prefix code with the given codeword LENGTHS (each >= 1): a list of bit strings in the
order of LENGTHS. Signals an error if Kraft's inequality fails (no such code exists)."
  (unless (<= (loop for l in lengths sum (expt 1/2 l)) 1)
    (error "Kraft's inequality fails for lengths ~S: no prefix code exists" lengths))
  (let* ((indexed (stable-sort (loop for l in lengths for i from 0 collect (cons i l))
                               #'< :key #'cdr))
         (codes (make-array (length lengths)))
         (code 0)
         (previous (if indexed (cdr (first indexed)) 0)))
    (dolist (entry indexed)
      (setf code (ash code (- (cdr entry) previous))
            previous (cdr entry)
            (aref codes (car entry)) (format nil "~v,'0B" (cdr entry) code))
      (incf code))
    (coerce codes 'list)))
(defun huffman-code (distribution)
  "A code table ((symbol . \"bits\") ...) for DISTRIBUTION, a space (symbol . probability).
Built by repeatedly merging the two least probable trees."
  (let ((forest '()) (counter 0))
    (dolist (entry distribution)                        ; (weight creation-order tree)
      (when (plusp (cdr entry))
        (push (list (cdr entry) (incf counter) (list :leaf (car entry))) forest)))
    (when (null forest)
      (error "Cannot build a code for an empty distribution"))
    (flet ((lighter-p (a b)
             (or (< (first a) (first b))
                 (and (= (first a) (first b)) (< (second a) (second b))))))
      (setf forest (sort (nreverse forest) #'lighter-p))
      (loop while (rest forest)
            do (destructuring-bind (a b &rest more) forest
                 (let ((merged (list (+ (first a) (first b))
                                     (incf counter)
                                     (list :node (third a) (third b)))))
                   (setf forest (merge 'list (list merged) more #'lighter-p)))))
      (let ((table '()))
        (labels ((walk (tree prefix)
                   (ecase (first tree)
                     (:leaf (push (cons (second tree) (if (string= prefix "") "0" prefix)) table))
                     (:node (walk (second tree) (concatenate 'string prefix "0"))
                            (walk (third tree) (concatenate 'string prefix "1"))))))
          (walk (third (first forest)) ""))
        (nreverse table)))))

(defun expected-code-length (distribution table)
  "The average codeword length, exactly (a rational)."
  (loop for (symbol . p) in distribution
        sum (* p (length (cdr (assoc symbol table :test #'equal))))))

(defun huffman-encode (table message)
  (with-output-to-string (out)
    (dolist (symbol message)
      (write-string (cdr (or (assoc symbol table :test #'equal)
                             (error "No codeword for ~S" symbol)))
                    out))))

(defun decode-with-table (table bits)
  "Decode the bit string BITS by matching codewords in TABLE (which must be prefix-free)."
  (let ((result '()) (start 0))
    (loop while (< start (length bits))
          do (let ((entry (find-if (lambda (e)
                                     (let ((end (+ start (length (cdr e)))))
                                       (and (<= end (length bits))
                                            (string= (cdr e) bits :start2 start :end2 end))))
                                   table)))
               (unless entry (error "Invalid or truncated code at bit ~D" start))
               (push (car entry) result)
               (incf start (length (cdr entry)))))
    (nreverse result)))

(defun optimal-prefix-cost (probabilities)
  "The minimum of sum p_i l_i over ALL integer length assignments satisfying Kraft's
inequality, by exhaustive search (lengths 1..n-1). Exact. For checking Huffman on small n."
  (let ((n (length probabilities)) (best nil))
    (if (= n 1)
        (first probabilities)
        (labels ((search* (remaining kraft cost)
                   (cond ((> kraft 1) nil)
                         ((null remaining) (when (or (null best) (< cost best)) (setf best cost)))
                         (t (loop for l from 1 to (1- n)
                                  do (search* (rest remaining)
                                              (+ kraft (expt 1/2 l))
                                              (+ cost (* (first remaining) l))))))))
          (search* probabilities 0 0)
          best))))
(defun hamming-syndrome (word)
  "The XOR of the 1-based positions of WORD that hold a 1."
  (let ((syndrome 0))
    (loop for bit in word
          for position from 1
          do (when (= bit 1) (setf syndrome (logxor syndrome position))))
    syndrome))

(defun hamming-encode (data)
  "DATA is (d1 d2 d3 d4). Returns the 7-bit codeword with data at positions 3 5 6 7 and
parity bits at 1 2 4 chosen so that the syndrome is zero."
  (destructuring-bind (d1 d2 d3 d4) data
    (let* ((word (list 0 0 d1 0 d2 d3 d4))
           (s (hamming-syndrome word)))
      (setf (nth 0 word) (logand s 1)
            (nth 1 word) (logand (ash s -1) 1)
            (nth 3 word) (logand (ash s -2) 1))
      word)))

(defun hamming-decode (word)
  "(values data error-position): repairs the single bit named by the syndrome, if any."
  (let ((s (hamming-syndrome word))
        (corrected (copy-list word)))
    (when (plusp s)
      (setf (nth (1- s) corrected) (- 1 (nth (1- s) corrected))))
    (values (list (nth 2 corrected) (nth 4 corrected) (nth 5 corrected) (nth 6 corrected))
            (and (plusp s) s))))

(defun flip-bits (word positions)
  "A copy of WORD with the bits at the 1-based POSITIONS flipped."
  (let ((copy (copy-list word)))
    (dolist (p positions copy)
      (setf (nth (1- p) copy) (- 1 (nth (1- p) copy))))))

(defun all-bit-lists (n)
  (mapcar (lambda (bits) (mapcar (lambda (b) (if b 1 0)) bits)) (boolean-vectors n)))
(defun gen-distribution (&optional (max-size 6))
  "A generator of spaces over the symbols 0..k-1, 1 <= k <= MAX-SIZE, with positive weights."
  (lambda (rng)
    (let ((k (1+ (random-below rng max-size))))
      (weighted-space (loop for i below k collect (cons i (1+ (random-below rng 9))))))))

(defun gen-joint ()
  "A generator of joint spaces over (x y) with x < 4, y < 4; some weights are zero."
  (lambda (rng)
    (let* ((rows (1+ (random-below rng 4)))
           (cols (1+ (random-below rng 4)))
           (entries (loop for x below rows
                          append (loop for y below cols
                                       collect (cons (list x y) (random-below rng 6))))))
      (weighted-space (if (every (lambda (e) (zerop (cdr e))) entries)
                          (cons (cons (car (first entries)) 1) (rest entries))
                          entries)))))

(defun close-p (a b &optional (tolerance 1d-9))
  (< (abs (- a b)) tolerance))

(deftest test-entropy-values
  (check (close-p (entropy (uniform-over 2)) 1d0))                       ; a fair coin
  (check (close-p (entropy (uniform-over 8)) 3d0))
  (check (close-p (entropy *die*) (log2 6)))
  (check (close-p (entropy '((a . 1))) 0d0))                              ; no surprise
  (check (close-p (entropy '((a . 1) (b . 0))) 0d0))                      ; 0 log 0 = 0
  (check (close-p (binary-entropy 1/4) 0.8112781244591328d0))
  (check (close-p (binary-entropy 1/2) 1d0))
  (check (close-p (binary-entropy 1/10) 0.4689955935892812d0))
  (check (close-p (entropy (weighted-space '((a . 1/2) (b . 1/10) (c . 1/10) (d . 1/10)
                                             (e . 1/10) (f . 1/10))))
                  (+ 0.5d0 (* 0.5d0 (log2 10)))))
  ;; 0 <= H <= log2 n, with equality at the uniform distribution (checked on 200 random ones)
  (check (for-all ((p (gen-distribution)))
           (and (>= (entropy p) 0d0)
                (<= (entropy p) (+ (log2 (length p)) 1d-12)))))
  (check (loop for n from 1 to 12 always (close-p (entropy (uniform-over n)) (log2 n)))))

(deftest test-gibbs-and-kl-divergence
  (check (for-all ((p (gen-distribution 5)) (q (gen-distribution 5)))
           (let ((q (subseq q 0 (min (length q) (length p)))))
             (or (/= (length q) (length p))
                 (>= (kl-divergence p (weighted-space q)) -1d-12)))))      ; Gibbs: D >= 0
  (check (for-all ((p (gen-distribution)))
           (close-p (kl-divergence p p) 0d0 1d-12)))                       ; D(p || p) = 0
  ;; D(p || uniform) = log2 n - H(p)
  (check (for-all ((p (gen-distribution)))
           (close-p (kl-divergence p (uniform-over (length p)))
                    (- (log2 (length p)) (entropy p)))))
  ;; Divergence is infinite when q misses support of p, and is not symmetric
  (check (eq (kl-divergence '((a . 1/2) (b . 1/2)) '((a . 1) (b . 0))) :infinity))
  (check (not (close-p (kl-divergence '((a . 9/10) (b . 1/10)) '((a . 1/2) (b . 1/2)))
                       (kl-divergence '((a . 1/2) (b . 1/2)) '((a . 9/10) (b . 1/10)))
                       1d-3))))

(deftest test-joint-entropy-and-mutual-information
  (check (for-all ((joint (gen-joint)))
           (let ((hx (entropy (marginal joint 0)))
                 (hy (entropy (marginal joint 1)))
                 (hxy (entropy joint))
                 (h-y-given-x (conditional-entropy joint)))
             (and (close-p hxy (+ hx h-y-given-x))                         ; the chain rule
                  (<= hxy (+ hx hy 1d-9))                                  ; subadditivity
                  (<= h-y-given-x (+ hy 1d-9))                             ; conditioning reduces
                  (>= (mutual-information joint) -1d-9)                    ; I >= 0
                  ;; I(X;Y) = D(joint || product of marginals)
                  (close-p (mutual-information joint)
                           (kl-divergence joint (product-spaces (list (marginal joint 0)
                                                                      (marginal joint 1)))))))))
  ;; Independence: the product of two spaces has I = 0
  (check (for-all ((a (gen-distribution 4)) (b (gen-distribution 4)))
           (close-p (mutual-information (product-spaces (list a b))) 0d0 1d-9)))
  ;; Perfect dependence: Y = X gives I = H(X)
  (check (for-all ((p (gen-distribution)))
           (let ((joint (mapcar (lambda (e) (cons (list (car e) (car e)) (cdr e))) p)))
             (close-p (mutual-information joint) (entropy p)))))
  ;; Symmetry: swapping X and Y leaves I unchanged
  (check (for-all ((joint (gen-joint)))
           (close-p (mutual-information joint)
                    (mutual-information (mapcar (lambda (e) (cons (reverse (car e)) (cdr e))) joint))))))
(defun gen-kraft-lengths ()
  "A generator of lists of 1..6 lengths (each 1..6); NIL-free, may or may not satisfy Kraft."
  (lambda (rng)
    (loop repeat (1+ (random-below rng 6)) collect (1+ (random-below rng 6)))))

(deftest test-kraft-both-directions
  (check (prefix-free-p '("0" "10" "110" "111")))
  (check (not (prefix-free-p '("0" "01"))))
  (check (not (prefix-free-p '("1" "1"))))                                 ; duplicates
  (check (= (kraft-sum '("0" "10" "110" "111")) 1))
  (check (< (kraft-sum '("00" "01" "10")) 1))
  ;; Construction: whenever Kraft holds, the canonical code is a prefix code with those lengths
  (let ((constructed 0) (refused 0))
    (check (for-all ((lengths (gen-kraft-lengths)))
             (if (<= (loop for l in lengths sum (expt 1/2 l)) 1)
                 (let ((codes (prefix-code-from-lengths lengths)))
                   (incf constructed)
                   (and (equal (mapcar #'length codes) lengths)
                        (prefix-free-p codes)
                        (every (lambda (code) (every (lambda (c) (find c "01")) code)) codes)))
                 (handler-case (progn (prefix-code-from-lengths lengths) nil)
                   (error () (incf refused) t)))))
    (check (> constructed 20))
    (check (> refused 20)))
  (check (equal (prefix-code-from-lengths '(1 2 3 3)) '("0" "10" "110" "111")))
  (check (equal (prefix-code-from-lengths '(2 2 2 2)) '("00" "01" "10" "11"))))

(deftest test-huffman-coding
  ;; Worked example: "abracadabra" has frequencies a5 b2 r2 c1 d1; Huffman needs 23 bits,
  ;; against 88 bits in 8-bit ASCII and an entropy bound of about 22.4 bits.
  (let* ((message (coerce "abracadabra" 'list))
         (distribution (weighted-space (loop for symbol in (remove-duplicates message)
                                             collect (cons symbol (count symbol message)))))
         (table (huffman-code distribution))
         (bits (huffman-encode table message)))
    (check (= (length bits) 23))
    (check (equal (decode-with-table table bits) message))
    (check (prefix-free-p (mapcar #'cdr table)))
    (check (< (* 11 (entropy distribution)) 23))
    (check (< 23 (* 11 (+ 1 (entropy distribution))))))
  ;; Edge cases
  (check (equal (huffman-code '((x . 1))) '((x . "0"))))
  (check (equal (sort (mapcar #'cdr (huffman-code '((a . 1/2) (b . 1/2)))) #'string<) '("0" "1")))
  (check (handler-case (progn (huffman-code '()) nil) (error () t)))
  (check (equal (huffman-code '((a . 1/2) (z . 0) (b . 1/2))) (huffman-code '((a . 1/2) (b . 1/2)))))
  ;; On 200 random distributions: prefix-free, complete (Kraft sum 1), and H <= L < H + 1
  (check (for-all ((p (gen-distribution 6)))
           (let* ((table (huffman-code p))
                  (length-bar (expected-code-length p table))
                  (h (entropy p)))
             (and (prefix-free-p (mapcar #'cdr table))
                  (or (= (length p) 1) (= (kraft-sum (mapcar #'cdr table)) 1))
                  (>= (float length-bar 1d0) (- h 1d-12))
                  ;; the strict upper bound needs two or more symbols: with ONE symbol the
                  ;; convention codeword "0" costs 1 bit against an entropy of 0
                  (if (= (length p) 1)
                      (= length-bar 1)
                      (< (float length-bar 1d0) (+ h 1d0)))))))
  ;; Optimality, EXACT: no prefix code beats Huffman (checked against exhaustive search, n <= 5)
  (check (for-all ((p (gen-distribution 5)))
           (= (expected-code-length p (huffman-code p))
              (optimal-prefix-cost (mapcar #'cdr p)))))
  ;; Encode/decode round trip on random messages
  (check (for-all ((p (gen-distribution 6)) (message (gen-list (gen-integer 0 5) :max-length 20)))
           (let ((message (remove-if (lambda (s) (>= s (length p))) message)))
             (equal (decode-with-table (huffman-code p) (huffman-encode (huffman-code p) message))
                    message))))
  ;; Truncation and unknown symbols are errors, not silent garbage
  (let ((table (huffman-code '((a . 1/2) (b . 1/4) (c . 1/4)))))
    (check (handler-case (progn (decode-with-table table (concatenate 'string (cdr (assoc 'b table)) "1")) nil)
             (error () t))
           )
    (check (handler-case (progn (huffman-encode table '(q)) nil) (error () t)))))
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun symbolicate (package &rest parts)
    "Intern the concatenation of the string designators PARTS in PACKAGE."
    (intern (apply #'concatenate 'string (mapcar #'string parts)) package))

  (defun check-prefix-code (name entries)
    "ENTRIES is a list of (symbol . bits). Signal an error naming the defect, if any."
    (dolist (entry entries)
      (unless (or (symbolp (car entry)) (numberp (car entry)) (characterp (car entry)))
        (error "~S: ~S is not a symbol, number or character" name (car entry)))
      (unless (and (stringp (cdr entry)) (plusp (length (cdr entry)))
                   (every (lambda (c) (find c "01")) (cdr entry)))
        (error "~S: the code of ~S, ~S, is not a non-empty string of 0s and 1s"
               name (car entry) (cdr entry))))
    (loop for (a . rest) on entries
          do (dolist (b rest)
               (when (eql (car a) (car b))
                 (error "~S: symbol ~S appears twice" name (car a)))
               (let ((short (min (length (cdr a)) (length (cdr b)))))
                 (when (string= (cdr a) (cdr b) :end1 short :end2 short)
                   (error "~S: the code of ~S (~A) is a prefix of the code of ~S (~A)"
                          name (car (if (<= (length (cdr a)) (length (cdr b))) a b))
                          (cdr (if (<= (length (cdr a)) (length (cdr b))) a b))
                          (car (if (<= (length (cdr a)) (length (cdr b))) b a))
                          (cdr (if (<= (length (cdr a)) (length (cdr b))) b a)))))))
    t)

  (defun prefix-trie (entries &optional (depth 0))
    "(:leaf symbol), or (:node zero-child one-child), with NIL for unused branches.
ENTRIES must be prefix-free."
    (cond ((null entries) nil)
          ((= depth (length (cdr (first entries)))) (list :leaf (car (first entries))))
          (t (list :node
                   (prefix-trie (remove-if-not (lambda (e) (char= #\0 (char (cdr e) depth))) entries)
                                (1+ depth))
                   (prefix-trie (remove-if-not (lambda (e) (char= #\1 (char (cdr e) depth))) entries)
                                (1+ depth))))))

  (defun prefix-decoder-form (entries)
    "A LAMBDA form decoding a bit string into the list of symbols, as a state machine:
one TAGBODY tag per node of the code tree."
    (let ((root (gensym "ROOT")) (done (gensym "DONE"))
          (bits (gensym "BITS")) (i (gensym "I")) (n (gensym "N"))
          (result (gensym "RESULT")) (c (gensym "C"))
          (items '()))
      (labels ((emit (node tag root-p)
                 (push tag items)
                 (ecase (first node)
                   (:leaf (push `(push ',(second node) ,result) items)
                    (push `(go ,root) items))
                   (:node
                    (let ((zero (and (second node) (gensym "NODE")))
                          (one (and (third node) (gensym "NODE"))))
                      (push (if root-p
                                `(when (= ,i ,n) (go ,done))
                                `(when (= ,i ,n) (error "Truncated code: the input ends inside a codeword")))
                            items)
                      (push `(let ((,c (char ,bits ,i)))
                               (incf ,i)
                               (case ,c
                                 (#\0 ,(if zero `(go ,zero)
                                           `(error "No codeword begins with this bit sequence")))
                                 (#\1 ,(if one `(go ,one)
                                           `(error "No codeword begins with this bit sequence")))
                                 (t (error "Not a bit: ~S" ,c))))
                            items)
                      (when zero (emit (second node) zero nil))
                      (when one (emit (third node) one nil)))))))
        (emit (prefix-trie entries) root t))
      `(lambda (,bits)
         (let ((,i 0) (,n (length ,bits)) (,result '()))
           (declare (type fixnum ,i ,n))
           (tagbody ,@(nreverse items) ,done)
           (nreverse ,result)))))

  (defun prefix-encoder-form (entries)
    (let ((symbols (gensym "SYMBOLS")) (symbol (gensym "SYMBOL")) (out (gensym "OUT")))
      `(lambda (,symbols)
         (with-output-to-string (,out)
           (dolist (,symbol ,symbols)
             (write-string (cond ,@(mapcar (lambda (e) `((eql ,symbol ',(car e)) ,(cdr e))) entries)
                                 (t (error "No codeword for ~S" ,symbol)))
                           ,out)))))))

(defmacro define-prefix-code (name &body entries)
  "ENTRIES are (symbol \"bits\"). Defines NAME-ENCODE (list of symbols to bit string) and
NAME-DECODE (bit string to list of symbols), after checking at macroexpansion that the table is
well-formed and prefix-free. A table that is not complete (Kraft sum below 1) leaves some bit
sequences undecodable, which NAME-DECODE reports as an error."
  (let ((entries (mapcar (lambda (entry) (cons (first entry) (second entry))) entries)))
    (check-prefix-code name entries)
    (let ((package (symbol-package name)))
      `(progn
         (setf (fdefinition ',(symbolicate package name '-encode)) ,(prefix-encoder-form entries)
               (fdefinition ',(symbolicate package name '-decode)) ,(prefix-decoder-form entries))
         ',name))))

(define-prefix-code quad-code (a "0") (b "10") (c "110") (d "111"))
(define-prefix-code partial-code (x "00") (y "01") (z "10"))            ; incomplete: nothing starts with 11
(define-prefix-code digit-code (0 "0") (1 "1"))

(defun compile-quietly (form)
  (let ((*error-output* (make-broadcast-stream)))
    (compile nil form)))

(deftest test-the-prefix-code-macro
  ;; Exhaustive round trip: all words over {a,b,c,d} of length 0..4 (341 words)
  (check (loop for n from 0 to 4
               always (every (lambda (word) (equal (funcall #'quad-code-decode
                                                            (funcall #'quad-code-encode word))
                                                   word))
                             (collect-generated
                              (lambda (f)
                                (labels ((walk (prefix k)
                                           (if (zerop k)
                                               (funcall f (reverse prefix))
                                               (dolist (s '(a b c d)) (walk (cons s prefix) (1- k))))))
                                  (walk '() n)))))))
  (check (string= (quad-code-encode '(a b c d)) "010110111"))
  (check (equal (quad-code-decode "010110111") '(a b c d)))
  (check (equal (quad-code-decode "") '()))
  (check (equal (digit-code-decode "0110") '(0 1 1 0)))
  ;; Errors: truncation, wrong characters, undecodable prefixes, unknown symbols
  (check (handler-case (progn (quad-code-decode "11") nil) (error () t)))        ; ends inside a codeword
  (check (handler-case (progn (quad-code-decode "01x") nil) (error () t)))
  (check (handler-case (progn (partial-code-decode "11") nil) (error () t)))     ; no codeword starts 11
  (check (equal (partial-code-decode "0001") '(x y)))
  (check (handler-case (progn (quad-code-encode '(q)) nil) (error () t)))
  ;; The table is analyzed at macroexpansion time
  (flet ((rejected (form) (handler-case (progn (macroexpand-1 form) nil) (error () t))))
    (check (rejected '(define-prefix-code bad (a "0") (b "01"))))                ; a prefixes b
    (check (rejected '(define-prefix-code bad (a "0") (a "1"))))                 ; duplicate symbol
    (check (rejected '(define-prefix-code bad (a "1") (b "1"))))                 ; duplicate code
    (check (rejected '(define-prefix-code bad (a "0") (b "12"))))                ; not binary
    (check (rejected '(define-prefix-code bad (a ""))))                          ; empty code
    (check (not (rejected '(define-prefix-code fine (a "0") (b "1"))))))
  ;; The error message names the offending pair
  (check (search "prefix" (handler-case (macroexpand-1 '(define-prefix-code bad (a "0") (b "01")))
                            (error (e) (princ-to-string e)))))
  ;; The compiled decoder IS the code tree: for runtime Huffman tables built from random
  ;; distributions, it agrees with the table-search decoder on random messages.
  (let ((*property-trials* 40))
    (check (for-all ((p (gen-distribution 6)) (message (gen-list (gen-integer 0 5) :max-length 15)))
             (let* ((table (huffman-code p))
                    (message (remove-if (lambda (s) (>= s (length p))) message))
                    (encode (compile-quietly (prefix-encoder-form table)))
                    (decode (compile-quietly (prefix-decoder-form table)))
                    (bits (funcall encode message)))
               (and (string= bits (huffman-encode table message))
                    (equal (funcall decode bits) message)
                    (equal (funcall decode bits) (decode-with-table table bits))))))))
(defun bsc-joint (input-probability crossover)
  "The joint space of (sent received) for a binary symmetric channel."
  (let ((q input-probability) (p crossover))
    (weighted-space (list (cons '(0 0) (* (- 1 q) (- 1 p)))
                          (cons '(0 1) (* (- 1 q) p))
                          (cons '(1 0) (* q p))
                          (cons '(1 1) (* q (- 1 p)))))))

(deftest test-binary-symmetric-channel-capacity
  (let* ((p 1/10)
         (capacity (- 1d0 (binary-entropy p)))
         (information (loop for k from 0 to 100
                            collect (mutual-information (bsc-joint (/ k 100) p)))))
    (check (close-p capacity 0.5310044064107188d0))
    ;; Over 101 input distributions, I(X;Y) peaks at the uniform input (k = 50) ...
    (check (= (position (reduce #'max information) information) 50))
    ;; ... and the peak equals 1 - H2(p)
    (check (close-p (nth 50 information) capacity 1d-12))
    (check (every (lambda (i) (<= i (+ capacity 1d-12))) information))
    ;; a useless channel (p = 1/2) carries nothing; a noiseless one carries a full bit
    (check (close-p (mutual-information (bsc-joint 1/2 1/2)) 0d0 1d-12))
    (check (close-p (mutual-information (bsc-joint 1/2 0)) 1d0 1d-12))
    ;; closed form: I = H2(q(1-p) + (1-q)p) - H2(p)
    (check (loop for k from 0 to 100
                 always (let ((q (/ k 100)))
                          (close-p (nth k information)
                                   (- (binary-entropy (+ (* q (- 1 p)) (* (- 1 q) p)))
                                      (binary-entropy p))
                                   1d-12))))))

(deftest test-hamming-code-exhaustively
  (let* ((messages (all-bit-lists 4))
         (codewords (mapcar #'hamming-encode messages)))
    (check (= (length messages) 16))
    (check (= (length (remove-duplicates codewords :test #'equal)) 16))
    (check (every (lambda (w) (= (length w) 7)) codewords))
    (check (every (lambda (w) (zerop (hamming-syndrome w))) codewords))
    (check (equal (hamming-encode '(1 0 1 1)) '(0 1 1 0 0 1 1)))
    ;; The data bits survive in positions 3 5 6 7
    (check (every (lambda (m w) (equal m (list (nth 2 w) (nth 4 w) (nth 5 w) (nth 6 w))))
                  messages codewords))
    ;; Linear: the XOR of two codewords is a codeword
    (check (every (lambda (a) (every (lambda (b)
                                       (member (mapcar #'logxor a b) codewords :test #'equal))
                                     codewords))
                  codewords))
    ;; Minimum distance 3, over all 120 pairs
    (check (= 3 (loop for (a . rest) on codewords
                      when rest
                        minimize (loop for b in rest minimize (count nil (mapcar #'= a b))))))
    ;; EVERY single-bit error, in EVERY codeword (16 x (no error + 7 positions) = 128 cases) is repaired
    (check (every (lambda (message)
                    (let ((word (hamming-encode message)))
                      (and (multiple-value-bind (data position) (hamming-decode word)
                             (and (equal data message) (null position)))
                           (loop for position from 1 to 7
                                 always (multiple-value-bind (data located)
                                            (hamming-decode (flip-bits word (list position)))
                                          (and (equal data message) (= located position)))))))
                  messages))
    ;; EVERY double-bit error (16 x 21 = 336 cases) is decoded to the WRONG message
    (check (every (lambda (message)
                    (let ((word (hamming-encode message)))
                      (loop for a from 1 to 7
                            always (loop for b from (1+ a) to 7
                                         always (not (equal (hamming-decode (flip-bits word (list a b)))
                                                            message))))))
                  messages))
    ;; A perfect code: each of the 128 words is within distance 1 of exactly one codeword,
    ;; and 2^4 * (1 + 7) = 2^7
    (check (= (* 16 (+ 1 (binomial 7 1))) 128))
    (check (every (lambda (word)
                    (= 1 (count-if (lambda (c) (<= (count nil (mapcar #'= word c)) 1)) codewords)))
                  (all-bit-lists 7)))))

(deftest test-hamming-over-a-noisy-channel
  ;; Over a BSC with p = 1/10, decoding succeeds exactly when at most one of the 7 bits flips.
  ;; Enumerate all 128 error patterns with their exact probabilities (Chapters 8 and 9).
  (let* ((p 1/10)
         (message '(1 0 1 1))
         (word (hamming-encode message))
         (patterns (all-bit-lists 7))
         (success (loop for pattern in patterns
                        when (equal (hamming-decode (mapcar #'logxor word pattern)) message)
                          sum (* (expt p (count 1 pattern)) (expt (- 1 p) (count 0 pattern))))))
    (check (= success (+ (expt (- 1 p) 7) (* 7 p (expt (- 1 p) 6)))))
    (check (> success (expt (- 1 p) 4)))                       ; better than 4 uncoded bits succeed
    (check (< (float (- 1 success) 1d0) 0.15d0))))
