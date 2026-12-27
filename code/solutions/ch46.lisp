(in-package :cs)

(deftest test-solution-46
  (let ((tree (reduce #'rb-insert '(1 2 3) :initial-value nil)))
    (check (eq (rbn-color tree) :black))
    (check (eq (rbn-color (rbn-left tree)) :black))
    (check (eq (rbn-color (rbn-right tree)) :black)))
  (check (= (loop for order in (all-orderings (iota-list 7))
                  maximize (rb-height (reduce #'rb-insert order :initial-value nil)))
            4)))
