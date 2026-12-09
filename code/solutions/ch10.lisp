(in-package :cs)

;; 10.5: coding blocks of k symbols
(defun block-code-rate (symbol-distribution k)
  "Bits per original symbol when Huffman-coding blocks of K symbols. An exact rational."
  (let ((blocks (power-space symbol-distribution k)))
    (/ (expected-code-length blocks (huffman-code blocks)) k)))

;; 10.6: the extended Hamming (8,4) code: single-error correction, double-error detection
(defun secded-encode (data)
  (let ((word (hamming-encode data)))
    (append word (list (reduce #'logxor word)))))

(defun secded-decode (word)
  "(values data status), status one of :OK, :CORRECTED, :DOUBLE-ERROR (DATA is NIL then)."
  (let* ((seven (subseq word 0 7))
         (syndrome (hamming-syndrome seven))
         (overall-odd (= 1 (reduce #'logxor word))))
    (cond ((and (zerop syndrome) (not overall-odd)) (values (hamming-decode seven) :ok))
          ((and (zerop syndrome) overall-odd) (values (hamming-decode seven) :corrected))
          (overall-odd (values (hamming-decode seven) :corrected))
          (t (values nil :double-error)))))

;; 10.8: cross-entropy
(defun cross-entropy (p q)
  (+ 0d0 (- (loop for (value . pv) in p
                  unless (zerop pv)
                    sum (* (float pv 1d0) (log2 (cdr (assoc value q :test #'equal))))))))

(defun binary-erasure-joint (input-probability erasure)
  "Joint space of (sent received); received is the sent bit, or :E with probability ERASURE."
  (let ((q input-probability) (e erasure))
    (weighted-space (list (cons '(0 0) (* (- 1 q) (- 1 e)))
                          (cons '(0 :e) (* (- 1 q) e))
                          (cons '(1 1) (* q (- 1 e)))
                          (cons '(1 :e) (* q e))))))

(deftest test-solutions-ch10
  ;; 10.1
  (check (close-p (entropy (weighted-space '((1 . 1/2) (2 . 1/10) (3 . 1/10) (4 . 1/10)
                                             (5 . 1/10) (6 . 1/10))))
                  (+ 0.5d0 (* 0.5d0 (log2 10)))))
  (check (< 2.16d0 (entropy (weighted-space '((1 . 1/2) (2 . 1/10) (3 . 1/10) (4 . 1/10)
                                              (5 . 1/10) (6 . 1/10))))
            2.17d0))
  ;; 10.4: two optimal prefix codes with DIFFERENT length sets
  (let ((p '(1/3 1/3 1/6 1/6)))
    (flet ((cost (lengths) (reduce #'+ (mapcar #'* p lengths))))
      (check (= (optimal-prefix-cost p) 2))
      (check (= (cost '(2 2 2 2)) 2))
      (check (= (cost '(1 2 3 3)) 2))
      (check (prefix-free-p (prefix-code-from-lengths '(2 2 2 2))))
      (check (prefix-free-p (prefix-code-from-lengths '(1 2 3 3))))))
  ;; 10.5: coding blocks of a biased coin approaches the entropy (0.469 bits per flip)
  (let* ((coin (weighted-space '((h . 1/10) (tl . 9/10))))
         (h (entropy coin)))
    (check (equal (loop for k from 1 to 5 collect (block-code-rate coin k))
                  '(1 129/200 799/1500 9851/20000 240097/500000)))
    (check (loop for k from 1 to 5
                 always (let ((rate (float (block-code-rate coin k) 1d0)))
                          (and (>= rate (- h 1d-12)) (< rate (+ h (/ 1d0 k)))))))
    (check (<= (block-code-rate coin 2) (block-code-rate coin 1)))
    (check (<= (block-code-rate coin 4) (block-code-rate coin 2))))
  ;; 10.6: SECDED, exhaustively: 16 messages x (no error + 8 single + 28 double errors)
  (let ((messages (all-bit-lists 4)))
    (check (every (lambda (message)
                    (let ((word (secded-encode message)))
                      (and (= (length word) 8)
                           (multiple-value-bind (data status) (secded-decode word)
                             (and (equal data message) (eq status :ok)))
                           (loop for a from 1 to 8
                                 always (multiple-value-bind (data status)
                                            (secded-decode (flip-bits word (list a)))
                                          (and (equal data message) (eq status :corrected))))
                           (loop for a from 1 to 8
                                 always (loop for b from (1+ a) to 8
                                              always (eq :double-error
                                                         (nth-value 1 (secded-decode
                                                                       (flip-bits word (list a b))))))))))
                  messages)))
  ;; 10.7: the binary erasure channel has capacity 1 - epsilon, reached at the uniform input
  (check (loop for k from 0 to 10
               always (close-p (mutual-information (binary-erasure-joint 1/2 (/ k 10)))
                               (- 1d0 (/ k 10d0))
                               1d-12)))
  (let* ((e 1/5)
         (information (loop for k from 0 to 100
                            collect (mutual-information (binary-erasure-joint (/ k 100) e)))))
    (check (= (position (reduce #'max information) information) 50))
    (check (every (lambda (i) (<= i (+ 0.8d0 1d-12))) information)))
  ;; 10.8: H(p, q) = H(p) + D(p || q), on random pairs; and D is not symmetric
  (check (for-all ((p (gen-distribution 5)) (q (gen-distribution 5)))
           (or (/= (length p) (length q))
               (close-p (cross-entropy p q) (+ (entropy p) (kl-divergence p q))))))
  (check (close-p (kl-divergence '((a . 9/10) (b . 1/10)) '((a . 1/2) (b . 1/2))) 0.5310044064107188d0))
  (check (close-p (kl-divergence '((a . 1/2) (b . 1/2)) '((a . 9/10) (b . 1/10))) 0.7369655941662062d0)))
