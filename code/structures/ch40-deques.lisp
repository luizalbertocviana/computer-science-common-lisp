(in-package :cs)

(defstruct (deque (:constructor make-deque ()))
  (buffer (make-array 2 :initial-element nil))
  (start 0)
  (count 0))

(defun deque-slot (deque i)
  "Physical index of logical position I."
  (mod (+ (deque-start deque) i) (length (deque-buffer deque))))

(defun deque-grow (deque)
  (when (= (deque-count deque) (length (deque-buffer deque)))
    (let ((new (make-array (* 2 (deque-count deque)) :initial-element nil)))
      (dotimes (i (deque-count deque))
        (setf (svref new i) (svref (deque-buffer deque) (deque-slot deque i))))
      (setf (deque-buffer deque) new
            (deque-start deque) 0))))

(defun deque-push-back (deque item)
  (deque-grow deque)
  (setf (svref (deque-buffer deque) (deque-slot deque (deque-count deque))) item)
  (incf (deque-count deque))
  item)

(defun deque-push-front (deque item)
  (deque-grow deque)
  (setf (deque-start deque) (deque-slot deque -1))
  (setf (svref (deque-buffer deque) (deque-start deque)) item)
  (incf (deque-count deque))
  item)

(defun deque-ref (deque i)
  (assert (< -1 i (deque-count deque)))
  (svref (deque-buffer deque) (deque-slot deque i)))

(defun deque-pop-front (deque)
  (let ((item (deque-ref deque 0)))
    (setf (svref (deque-buffer deque) (deque-start deque)) nil) ; let it be collected
    (setf (deque-start deque) (deque-slot deque 1))
    (decf (deque-count deque))
    item))

(defun deque-pop-back (deque)
  (let* ((last (1- (deque-count deque)))
         (item (deque-ref deque last)))
    (setf (svref (deque-buffer deque) (deque-slot deque last)) nil)
    (decf (deque-count deque))
    item))

(defun make-deque-subject ()
  (let ((d (make-deque)))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (ecase name
          (:push-front (deque-push-front d x) nil)
          (:push-back (deque-push-back d x) nil)
          (:pop-front (if (zerop (deque-count d)) :empty (deque-pop-front d)))
          (:pop-back (if (zerop (deque-count d)) :empty (deque-pop-back d)))
          (:contents (loop for i below (deque-count d) collect (deque-ref d i))))))))

(defun deque-model-step (items operation)
  (destructuring-bind (name x) operation
    (ecase name
      (:push-front (values (cons x items) nil))
      (:push-back (values (append items (list x)) nil))
      (:pop-front (if items
                      (values (rest items) (first items))
                      (values items :empty)))
      (:pop-back (if items
                     (values (butlast items) (first (last items)))
                     (values items :empty)))
      (:contents (values items items)))))

(deftest test-deque-releases-popped-items
  ;; A popped slot must not keep its item reachable.
  (let ((d (make-deque)))
    (dotimes (i 4) (deque-push-back d (list i)))
    (deque-pop-front d)
    (deque-pop-back d)
    (deque-pop-front d)
    (deque-pop-back d)
    (check (every #'null (deque-buffer d)))))

(deftest test-deque
  (let ((rng (make-rng 43)))
    (dotimes (trial 300)
      (check (not (first-disagreement
                   (random-operations rng 80 '(:push-front :push-back :push-back
                                               :pop-front :pop-back :contents)
                                      50)
                   #'make-deque-subject #'deque-model-step '())))))
  (check (handler-case (progn (deque-pop-front (make-deque)) nil)
           (error () t))))
(defun balanced-p (string)
  "True when the () and [] in STRING nest properly; other characters are ignored."
  (let ((open '()))
    (loop for ch across string
          do (case ch
               ((#\( #\[) (push ch open))
               ((#\) #\])
                (unless (eql (pop open) (if (char= ch #\)) #\( #\[))
                  (return-from balanced-p nil)))))
    (null open)))

(defun balanced-by-deletion-p (string)
  "Reference definition for bracket-only strings: delete adjacent pairs while possible."
  (let ((at (or (search "()" string) (search "[]" string))))
    (if at
        (balanced-by-deletion-p (concatenate 'string (subseq string 0 at)
                                             (subseq string (+ at 2))))
        (zerop (length string)))))

(deftest test-balanced
  (dolist (chars (all-lists '(#\( #\) #\[ #\]) 6))
    (let ((s (coerce chars 'string)))
      (check (eq (balanced-p s) (balanced-by-deletion-p s)))))
  (check (balanced-p "(defun f (x) [x])")))
(defun next-greater (v)
  "(values answers operations): for each index of V, the first later index with a
larger value, or NIL."
  (let ((answer (make-array (length v) :initial-element nil))
        (waiting '())
        (operations 0))
    (dotimes (i (length v))
      (loop while (and waiting (< (aref v (first waiting)) (aref v i)))
            do (setf (aref answer (pop waiting)) i)
               (incf operations))
      (push i waiting)
      (incf operations))
    (values answer operations)))

(defun sliding-window-maximum (v width)
  "The maximum of each window of WIDTH consecutive elements of V, as a list."
  (assert (<= 1 width))
  (let ((candidates (make-deque))     ; indices; their values strictly decrease
        (result '()))
    (dotimes (i (length v) (nreverse result))
      (loop while (and (plusp (deque-count candidates))
                       (<= (aref v (deque-ref candidates (1- (deque-count candidates))))
                           (aref v i)))
            do (deque-pop-back candidates))
      (deque-push-back candidates i)
      (when (<= (deque-ref candidates 0) (- i width))
        (deque-pop-front candidates))
      (when (>= i (1- width))
        (push (aref v (deque-ref candidates 0)) result)))))

(deftest test-monotonic
  (let ((rng (make-rng 44)))
    (dotimes (trial 300)
      (let* ((n (random-below rng 25))
             (v (coerce (loop repeat n collect (random-below rng 8)) 'vector)))
        (multiple-value-bind (answer operations) (next-greater v)
          (check (<= operations (* 2 n)))
          (dotimes (i n)
            (check (eql (aref answer i)
                        (position-if (lambda (x) (> x (aref v i))) v :start (1+ i))))))
        (loop for width from 1 to 6
              do (check (equal (sliding-window-maximum v width)
                               (loop for start from 0 to (- n width)
                                     collect (reduce #'max v :start start
                                                             :end (+ start width))))))))))
