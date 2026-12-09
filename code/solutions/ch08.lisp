(in-package :cs)

;; 8.1: seatings at a round table, grouped by rotation
(defun rotations-of (list)
  (loop for i below (length list)
        collect (append (nthcdr i list) (subseq list 0 i))))

(defun canonical-rotation (list)
  "The rotation of LIST that starts with its smallest element (elements distinct)."
  (let ((smallest (reduce #'min list)))
    (find smallest (rotations-of list) :key #'first)))

;; 8.3: multinomial coefficient
(defun multinomial (counts)
  (/ (factorial (reduce #'+ counts))
     (reduce #'* (mapcar #'factorial counts))))

(defun letter-counts (string)
  (mapcar (lambda (c) (count c string)) (remove-duplicates (coerce string 'list))))

;; 8.4: surjections by inclusion-exclusion
(defun surjections-by-inclusion-exclusion (n k)
  (loop for j from 0 to k
        sum (* (expt -1 j) (binomial k j) (expt (- k j) n))))

;; 8.5: Heap's algorithm, one swap per step
(defun map-permutations-heap (function list)
  "Call FUNCTION on every permutation of LIST, each obtained from the previous by ONE
swap. FUNCTION receives a fresh list."
  (let* ((n (length list))
         (a (coerce list 'vector))
         (c (make-array n :initial-element 0))
         (i 0))
    (funcall function (coerce a 'list))
    (loop while (< i n)
          do (if (< (aref c i) i)
                 (progn
                   (if (evenp i)
                       (rotatef (aref a 0) (aref a i))
                       (rotatef (aref a (aref c i)) (aref a i)))
                   (funcall function (coerce a 'list))
                   (incf (aref c i))
                   (setf i 0))
                 (progn (setf (aref c i) 0)
                        (incf i))))
    nil))

;; 8.6: Dyck words and lattice paths
(defun dyck->lattice-path (word)
  (map 'list (lambda (c) (if (char= c #\() :east :north)) word))

(defun path-stays-below-diagonal-p (path)
  (let ((x 0) (y 0))
    (loop for step in path
          do (ecase step (:east (incf x)) (:north (incf y)))
          always (<= y x))))

;; 8.8: subsets in binary reflected Gray code order
(defun map-subsets-gray (function list)
  "Call FUNCTION on every subset of LIST so that consecutive subsets differ in one element."
  (dotimes (i (expt 2 (length list)) nil)
    (let ((gray (logxor i (ash i -1))))
      (funcall function (loop for item in list
                              for bit from 0
                              when (logbitp bit gray) collect item)))))

(defun symmetric-difference-size (a b)
  (+ (length (set-difference a b :test #'equal)) (length (set-difference b a :test #'equal))))

(deftest test-solutions-ch8
  ;; 8.1: 720 seatings, 120 rotation classes of exactly 6 each
  (let* ((perms (collect-generated #'map-permutations '(0 1 2 3 4 5)))
         (classes (remove-duplicates (mapcar #'canonical-rotation perms) :test #'equal)))
    (check (= (length perms) 720))
    (check (= (length classes) 120))
    (check (= 120 (factorial 5)))
    (check (every (lambda (class)
                    (= 6 (count class perms :key #'canonical-rotation :test #'equal)))
                  classes)))
  ;; 8.3: anagrams
  (check (= (multinomial (letter-counts "MISSISSIPPI")) 34650))
  (check (equal (sort (letter-counts "MISSISSIPPI") #'<) '(1 2 4 4)))
  (dolist (word '("AABBC" "AABBCC" "ABCD" "AAAB"))
    (let ((perms (collect-generated #'map-permutations (coerce word 'list))))
      (check (= (length (remove-duplicates perms :test #'equal))
                (multinomial (letter-counts word))))))
  ;; 8.4: the inclusion-exclusion formula, Stirling numbers, and brute force all agree
  (check (loop for n from 0 to 5
               always (loop for k from 0 to 4
                            always (let ((codomain (loop for i below k collect i)))
                                     (= (surjections-by-inclusion-exclusion n k)
                                        (* (factorial k) (stirling2 n k))
                                        (count-if (lambda (f) (function-surjective-p f codomain))
                                                  (all-functions (loop for i below n collect i)
                                                                 codomain)))))))
  ;; 8.5: Heap's algorithm yields every permutation exactly once, one swap apart
  (check (loop for n from 0 to 7
               always (let ((perms (collect-generated #'map-permutations-heap
                                                      (loop for i below n collect i))))
                        (and (= (length perms) (factorial n))
                             (= (length (remove-duplicates perms :test #'equal)) (factorial n))
                             (loop for (a b) on perms
                                   while b
                                   always (= 2 (count nil (mapcar #'eql a b)))))))) 
  (check (loop for n from 0 to 6
               always (let ((items (loop for i below n collect i)))
                        (set-equal-p (collect-generated #'map-permutations-heap items)
                                     (collect-generated #'map-permutations items)))))
  ;; 8.6: Dyck words are exactly the lattice paths from (0,0) to (n,n) staying below the diagonal
  (check (loop for n from 0 to 7
               always (let* ((words (collect-generated #'map-dyck-words n))
                             (all-paths (mapcar (lambda (east-positions)
                                                  (loop for i below (* 2 n)
                                                        collect (if (member i east-positions) :east :north)))
                                                (collect-generated #'map-combinations
                                                                   (loop for i below (* 2 n) collect i)
                                                                   n)))
                             (good (remove-if-not #'path-stays-below-diagonal-p all-paths)))
                        (and (= (length good) (catalan n))
                             (set-equal-p (mapcar #'dyck->lattice-path words) good)))))
  ;; 8.8: Gray code order
  (check (loop for n from 0 to 8
               always (let* ((items (loop for i below n collect i))
                             (subsets (collect-generated #'map-subsets-gray items)))
                        (and (= (length subsets) (expt 2 n))
                             (= (length (remove-duplicates subsets :test #'equal)) (expt 2 n))
                             (loop for (a b) on subsets while b always (= 1 (symmetric-difference-size a b)))
                             (set-equal-p subsets (collect-generated #'map-subsets items)))))))
