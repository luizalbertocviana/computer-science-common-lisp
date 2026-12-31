(in-package :cs)

(defun lsd-radix-sort (vector &key (key #'identity) (bits 8))
  "A new vector: VECTOR's elements in order of their integer keys, digits of BITS bits.
Stable. Returns (values RESULT passes)."
  (check-type bits (integer 1 20))
  (let ((result (map 'simple-vector #'identity vector))
        (passes 0))
    (when (plusp (length result))
      (let* ((low (loop for x across result minimize (funcall key x)))
             (span (- (loop for x across result maximize (funcall key x)) low)))
        ;; Sort the offsets KEY - LOW, which are never negative.
        (loop for shift from 0 by bits below (integer-length span)
              do (setf result
                       (counting-sort result
                                      :key (lambda (x)
                                             (ldb (byte bits shift) (- (funcall key x) low)))
                                      :low 0
                                      :high (1- (ash 1 bits))))
                 (incf passes))))
    (values result passes)))
(defun random-keys (n bound seed)
  (let ((rng (make-rng seed)))
    (coerce (loop repeat n collect (random-below rng bound)) 'vector)))

(deftest test-lsd-radix-sort
  (check (for-all ((xs (gen-list (gen-integer -500 500) :max-length 40))
                   (bits (gen-integer 1 9)))
           (equalp (lsd-radix-sort (coerce xs 'vector) :bits bits)
                   (coerce (sort (copy-list xs) #'<) 'vector))))
  (check (for-all ((keys (gen-list (gen-integer 0 40) :max-length 30)))
           (sorts-like-stable-sort-p
            (lambda (v less &key key)
              (declare (ignore less))
              (values (lsd-radix-sort v :key key :bits 2)))
            (loop for k in keys for tag from 0 collect (cons k tag)))))
  ;; Passes depend on the SPREAD of the keys.
  (check (= (nth-value 1 (lsd-radix-sort #(1000200 1000000 1000007))) 1))
  (check (= (nth-value 1 (lsd-radix-sort #(0 256))) 2))
  (check (= (nth-value 1 (lsd-radix-sort #(7 7 7))) 0))
  (check (equalp (lsd-radix-sort #()) #()))
  ;; Keys far beyond a machine word.
  (let ((v (random-keys 200 (expt 10 30) 5)))
    (check (equalp (lsd-radix-sort v) (sort (copy-seq v) #'<)))))
(defun string-digit (string position)
  "0 past the end; otherwise one more than the character code, which must be below 256."
  (if (< position (length string))
      (let ((code (char-code (char string position))))
        (unless (< code 256)
          (error "Character ~S is outside the radix." (char string position)))
        (1+ code))
      0))

(defun msd-radix-sort-strings (vector &key (key #'identity) (cutoff 16))
  "A new vector ordered by STRING< on the keys. Stable. Groups smaller than CUTOFF are
finished by STABLE-SORT."
  (let ((result (map 'simple-vector #'identity vector)))
    (labels ((walk (start end position)
               (if (< (- end start) (max 2 cutoff))
                   (replace result (stable-sort (subseq result start end) #'string< :key key)
                            :start1 start)
                   (flet ((digit (x) (string-digit (funcall key x) position)))
                     (let* ((part (subseq result start end))
                            (starts (count-starts part #'digit 0 256)))
                       (replace result (counting-sort part :key #'digit :low 0 :high 256)
                                :start1 start)
                       ;; Group 0 holds strings that have ended: all equal, so finished.
                       (loop for d from 1 to 256
                             do (let ((from (+ start (aref starts d)))
                                      (to (+ start (aref starts (1+ d)))))
                                  (when (> (- to from) 1)
                                    (walk from to (1+ position))))))))))
      (walk 0 (length result) 0))
    result))
(defun random-words (n seed)
  "N strings of length 0 to 6 over a small alphabet, so that prefixes and repeats occur."
  (let ((rng (make-rng seed)))
    (coerce (loop repeat n
                  collect (coerce (loop repeat (random-below rng 7)
                                        collect (char "abAZ" (random-below rng 4)))
                                  'string))
            'vector)))

(deftest test-msd-radix-sort
  (check (equalp (msd-radix-sort-strings #("b" "ab" "a" "" "abc") :cutoff 1)
                 #("" "a" "ab" "abc" "b")))
  ;; Character code 0 is a character, not the end of the string.
  (let ((with-nul (coerce (list #\a (code-char 0)) 'string)))
    (check (equalp (msd-radix-sort-strings (vector with-nul "a") :cutoff 1)
                   (vector "a" with-nul))))
  (loop for seed from 1 to 60
        for words = (random-words (mod (* 7 seed) 90) seed)
        do (dolist (cutoff '(1 4 16))
             (check (equalp (msd-radix-sort-strings words :cutoff cutoff)
                            (stable-sort (copy-seq words) #'string<))))
           ;; Records: equal keys keep their order.
           (let ((records (map 'vector #'cons words
                               (loop for i below (length words) collect i))))
             (check (equalp (msd-radix-sort-strings records :key #'car :cutoff 3)
                            (stable-sort (copy-seq records) #'string< :key #'car)))))
  (check (handler-case (progn (msd-radix-sort-strings
                               (vector (string (code-char 300)) "a") :cutoff 1)
                              nil)
           (simple-error () t))))
(defun radix-sort-in-place (vector &key (bits 8))
  "Sort non-negative integers in place, most significant digit first."
  (check-type bits (integer 1 20))
  (assert (every (lambda (x) (typep x '(integer 0))) vector))
  (labels ((walk (start end shift)
             (let* ((window (make-array (- end start)
                                        :element-type (array-element-type vector)
                                        :displaced-to vector
                                        :displaced-index-offset start))
                    (high (1- (ash 1 bits))))
               (flet ((digit (x) (ldb (byte bits shift) x)))
                 (american-flag-sort window 0 high :key #'digit)
                 (when (plusp shift)
                   (let ((starts (count-starts window #'digit 0 high)))
                     (loop for d from 0 to high
                           do (let ((from (+ start (aref starts d)))
                                    (to (+ start (aref starts (1+ d)))))
                                (when (> (- to from) 1)
                                  (walk from to (- shift bits)))))))))))
    (when (> (length vector) 1)
      (let ((top (integer-length (reduce #'max vector))))
        (walk 0 (length vector) (* bits (floor (max 0 (1- top)) bits))))))
  vector)

(deftest test-radix-sort-in-place
  (check (for-all ((xs (gen-list (gen-integer 0 2000) :max-length 40))
                   (bits (gen-integer 1 9)))
           (equalp (radix-sort-in-place (coerce xs 'vector) :bits bits)
                   (coerce (sort (copy-list xs) #'<) 'vector))))
  (let ((v (random-keys 300 (expt 2 40) 9)))
    (check (equalp (radix-sort-in-place (copy-seq v)) (sort (copy-seq v) #'<))))
  (check (handler-case (progn (radix-sort-in-place (vector 3 -1)) nil)
           (error () t))))
(defun radix-work (n key-bits r)
  "Model cost of sorting N keys of KEY-BITS bits with R-bit digits."
  (* (ceiling key-bits r) (+ n (ash 1 r))))

(defun best-radix-bits (n key-bits)
  (let ((best 1))
    (loop for r from 2 to (min key-bits 30)
          when (< (radix-work n key-bits r) (radix-work n key-bits best))
            do (setf best r))
    best))

(deftest test-radix-choice
  (check (= (radix-work 1000 32 8) 5024))
  (check (equal (loop for n in '(100 1000 1000000)
                      collect (best-radix-bits n 32))
                '(5 8 16))))
