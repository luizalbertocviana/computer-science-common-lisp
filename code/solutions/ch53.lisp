(in-package :cs)

(deftest test-solutions-53
  (let ((a (make-bloom 512 3))
        (b (make-bloom 512 3))
        (both (make-bloom 512 3)))
    (dotimes (i 40) (bloom-add a i) (bloom-add both i))
    (loop for i from 30 below 90 do (bloom-add b i) (bloom-add both i))
    (check (equal (bit-ior (bloom-bits a) (bloom-bits b)) (bloom-bits both))))
  (let ((sketch (make-count-min 1 1)))        ; one counter: everything collides
    (cm-add sketch 1 5)
    (cm-add sketch 2 -3)
    (check (< (cm-estimate sketch 1) 5))))
