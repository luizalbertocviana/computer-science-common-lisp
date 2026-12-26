(in-package :cs)

(defun k-largest (list k)
  "The K largest elements, largest first."
  (let ((heap (make-bheap #'<)))
    (dolist (x list)
      (bheap-push heap x)
      (when (> (bheap-size heap) k)
        (bheap-pop heap)))
    (let ((out '()))
      (loop while (plusp (bheap-size heap))
            do (push (bheap-pop heap) out))
      out)))

(defun running-medians (list)
  "The lower median after each element."
  (let ((low (make-bheap #'>))
        (high (make-bheap #'<)))
    (loop for x in list
          do (if (or (zerop (bheap-size low)) (<= x (bheap-peek low)))
                 (bheap-push low x)
                 (bheap-push high x))
             (cond ((> (bheap-size low) (1+ (bheap-size high)))
                    (bheap-push high (bheap-pop low)))
                   ((> (bheap-size high) (bheap-size low))
                    (bheap-push low (bheap-pop high))))
          collect (bheap-peek low))))

(deftest test-solutions-43
  (let ((rng (make-rng 9)))
    (dotimes (trial 100)
      (let ((list (loop repeat (1+ (random-below rng 30)) collect (random-below rng 20))))
        (check (equal (k-largest list 4)
                      (subseq (sort (copy-list list) #'>) 0 (min 4 (length list)))))
        (check (equal (running-medians list)
                      (loop for n from 1 to (length list)
                            collect (let ((s (sort (subseq list 0 n) #'<)))
                                      (nth (floor (1- n) 2) s)))))))))
