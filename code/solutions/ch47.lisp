(in-package :cs)

(defun bt-node-sizes (tree)
  (cons (length (bt-keys tree))
        (mapcan #'bt-node-sizes (bt-children tree))))

(deftest test-solution-47
  (check (= (floor (+ 1 (log (/ 1000001 2) 100))) 3))
  (let* ((tree (bt-from-list (iota-list 1000) 2))
         (sizes (bt-node-sizes tree)))
    (check (<= (bt-levels tree 2) 9))
    ;; Most nodes hold the minimum, one key.
    (check (> (count 1 sizes) (* 9/10 (length sizes))))))
