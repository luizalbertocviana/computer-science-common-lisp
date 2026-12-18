(in-package :cs)

;; 21.1
(defun approximately= (a b &optional (tolerance 1d-9))
  (<= (abs (- a b)) (* tolerance (max 1 (abs a) (abs b)))))

(deftest test-solution-21-1
  (check (not (= (+ 0.1d0 0.2d0) 0.3d0)))
  (check (approximately= (+ 0.1d0 0.2d0) 0.3d0))
  (check (approximately= 1d12 (+ 1d12 1d0)))
  (check (approximately= 0d0 1d-12))
  (check (not (approximately= 1d0 1.001d0))))
;; 21.2
(defun warnings-from (function)
  (let ((messages '()))
    (handler-bind ((warning (lambda (w)
                              (push (princ-to-string w) messages)
                              (muffle-warning w))))
      (funcall function))
    (nreverse messages)))

(deftest test-solution-21-2
  (check (equal (warnings-from (lambda () (warn "one") (warn "two ~D" 2))) '("one" "two 2")))
  (check (null (warnings-from (lambda () 1))))
  ;; muffled: nothing reaches a handler further out
  (let ((escaped 0))
    (handler-bind ((warning (lambda (w) (incf escaped) (muffle-warning w))))
      (warnings-from (lambda () (warn "inner"))))
    (check (eql escaped 0))))
;; 21.3
(defun gen-sorted-list (element-generator &key (max-length 8))
  (let ((lists (gen-list element-generator :max-length max-length)))
    (lambda (rng) (sort (funcall lists rng) #'<))))

(deftest test-solution-21-3
  (let ((generator (gen-sorted-list (gen-integer 0 9))))
    (check (for-all ((list generator)) (equal list (sort (copy-list list) #'<))))
    (check (> (coverage-count generator #'null) 5))
    (check (> (coverage-count generator
                              (lambda (l) (/= (length l) (length (remove-duplicates l)))))
              50))))
;; 21.4
(defun shrink-elements (fails list)
  (let ((current (copy-list list)))
    (dotimes (i (length current) current)
      (setf (nth i current)
            (shrink-integer (lambda (n)
                              (let ((candidate (copy-list current)))
                                (setf (nth i candidate) n)
                                (funcall fails candidate)))
                            (nth i current))))))

(deftest test-solution-21-4
  (flet ((fails (l) (>= (count-if (lambda (n) (> n 10)) l) 2)))
    (let ((input (list 3 500 -7 90 12)))
      (check (equal (shrink-elements #'fails (shrink-list #'fails input)) '(11 11)))
      (check (equal input '(3 500 -7 90 12))))))
;; 21.5
(defun count-calls (name function)
  (let ((count 0)
        (original (fdefinition name)))
    (call-with-stub name
                    (lambda (&rest arguments)
                      (incf count)
                      (apply original arguments))
                    function)
    count))

(defun halve (n) (floor n 2))
(declaim (notinline halve))
(defun pack (&rest items) items)
(declaim (notinline pack))

(deftest test-solution-21-5
  (check (eql (count-calls 'halve (lambda () (halve 8) (halve (halve 8)))) 3))
  (check (eql (count-calls 'halve (lambda () nil)) 0))
  (let ((saved #'halve))
    ;; all the arguments are passed on
    (let ((result nil))
      (count-calls 'pack (lambda () (setf result (pack 1 2 3))))
      (check (equal result '(1 2 3))))
    (check (eql (count-calls 'halve (lambda () (funcall saved 8))) 0))
    (check (eq (fdefinition 'halve) saved))))
;; 21.6
(defun median-duration (thunk &key (trials 5) (clock #'get-internal-real-time))
  (let* ((durations (sort (loop repeat trials
                                collect (let ((start (funcall clock)))
                                          (setf *sink* (funcall thunk))
                                          (- (funcall clock) start)))
                          #'<))
         (middle (floor trials 2)))
    (if (oddp trials)
        (nth middle durations)
        (/ (+ (nth middle durations) (nth (1- middle) durations)) 2))))

(deftest test-solution-21-6
  (flet ((clock (ticks) (lambda () (pop ticks))))
    (check (eql (median-duration (lambda () 0) :trials 3 :clock (clock (list 0 7 10 13 20 29))) 7))
    (check (eql (median-duration (lambda () 0) :trials 4
                                 :clock (clock (list 0 7 10 13 20 29 30 31)))
                5))))
;; 21.7
(defparameter *operator-swaps*
  '((< . <=) (<= . <) (> . >=) (>= . >) (+ . -) (- . +) (and . or) (or . and)))

(defun operator-mutants (form)
  (cond ((symbolp form)
         (let ((swap (assoc form *operator-swaps*)))
           (if swap (list (cdr swap)) '())))
        ((atom form) '())
        ((eq (first form) 'quote) '())
        (t (append (mapcar (lambda (head) (cons head (rest form)))
                           (operator-mutants (car form)))
                   (mapcar (lambda (tail) (cons (car form) tail))
                           (operator-mutants-in-tail (cdr form)))))))

(defun operator-mutants-in-tail (tail)
  "Mutants of the elements of a list tail; the tail itself is never read as a form."
  (if (consp tail)
      (append (mapcar (lambda (head) (cons head (rest tail))) (operator-mutants (car tail)))
              (mapcar (lambda (rest) (cons (car tail) rest)) (operator-mutants-in-tail (cdr tail))))
      '()))

(deftest test-solution-21-7
  (check (equal (operator-mutants '(< a b)) '((<= a b))))
  (check (equal (operator-mutants '(and (> x 0) (< x 9)))
                '((or (> x 0) (< x 9)) (and (>= x 0) (< x 9)) (and (> x 0) (<= x 9)))))
  (check (null (operator-mutants '(list '+ 'and "a < b" 3))))
  ;; an argument list that happens to begin with QUOTE's name is still walked
  (check (equal (operator-mutants '(f quote (+ 1 2))) '((f quote (- 1 2))))))
;; 21.8
(defun delete-block (start size list)
  (append (subseq list 0 start) (nthcdr (min (length list) (+ start size)) list)))

(defun shrink-chunks (fails list)
  (let ((size (max 1 (floor (length list) 2))))
    (loop
      (let ((smaller (loop for start below (length list) by size
                           for candidate = (delete-block start size list)
                           when (funcall fails candidate) return (list candidate))))
        (cond (smaller (setf list (first smaller)))
              ((= size 1) (return list))
              (t (setf size (floor size 2))))))))

(deftest test-solution-21-8
  (let* ((input (loop for i below 200 collect i))
         (calls 0))
    (flet ((fails (l) (incf calls) (and (member 17 l) (member 150 l) t)))
      (check (equal (shrink-chunks #'fails input) '(17 150)))
      (let ((with-chunks calls))
        (setf calls 0)
        (check (equal (shrink-list #'fails input) '(17 150)))
        (check (< (* 5 with-chunks) calls)))))
  (check (equal (shrink-chunks (lambda (l) (declare (ignore l)) t) '(1 2 3)) '()))
  ;; no block of two can go, but a single element can: the last pass must use blocks of one
  (check (eql (length (shrink-chunks (lambda (l) (>= (length l) 3)) '(1 2 3 4))) 3))
  ;; the failing list can be the empty one only if FAILS says so
  (check (equal (shrink-chunks (lambda (l) (and l t)) '(1 2 3)) '(3))))
