(in-package :cs)

(defconstant +skip-levels+ 16)

(defstruct (skip-node (:constructor make-skip-node (key next)))
  key next)                                ; NEXT: one successor per level

(defmethod print-object ((node skip-node) stream)
  (print-unreadable-object (node stream :type t)
    (prin1 (skip-node-key node) stream)))

(defstruct (skip-list (:constructor %make-skip-list (rng head)))
  rng head)

(defun make-skip-list (rng)
  (%make-skip-list rng (make-skip-node nil (make-array +skip-levels+ :initial-element nil))))

(defun skip-predecessors (s key)
  "For each level, the last node whose key is below KEY."
  (let ((update (make-array +skip-levels+))
        (x (skip-list-head s)))
    (loop for level from (1- +skip-levels+) downto 0
          do (loop for next = (svref (skip-node-next x) level)
                   while (and next (< (skip-node-key next) key))
                   do (setf x next))
             (setf (svref update level) x))
    update))

(defun skip-after (update key)
  "The node holding KEY, given its predecessors, or NIL."
  (let ((node (svref (skip-node-next (svref update 0)) 0)))
    (and node (= (skip-node-key node) key) node)))

(defun skip-member-p (s key)
  (and (skip-after (skip-predecessors s key) key) t))

(defun random-level (rng)
  (let ((level 1))
    (loop while (and (< level +skip-levels+) (= (random-below rng 2) 1))
          do (incf level))
    level))

(defun skip-insert (s key)
  (let ((update (skip-predecessors s key)))
    (unless (skip-after update key)
      (let* ((level (random-level (skip-list-rng s)))
             (node (make-skip-node key (make-array level))))
        (dotimes (i level)
          (setf (svref (skip-node-next node) i) (svref (skip-node-next (svref update i)) i)
                (svref (skip-node-next (svref update i)) i) node))))))

(defun skip-delete (s key)
  (let* ((update (skip-predecessors s key))
         (node (skip-after update key)))
    (when node
      (dotimes (i (length (skip-node-next node)))
        (setf (svref (skip-node-next (svref update i)) i)
              (svref (skip-node-next node) i))))))

(defun skip-level-nodes (s level)
  (loop for x = (svref (skip-node-next (skip-list-head s)) level)
          then (svref (skip-node-next x) level)
        while x collect x))

(defun skip-keys (s)
  (mapcar #'skip-node-key (skip-level-nodes s 0)))

(defun skip-valid-p (s)
  "Level 0 is increasing, and level i lists exactly the nodes taller than i."
  (let ((all (skip-level-nodes s 0)))
    (and (strictly-increasing-p (mapcar #'skip-node-key all))
         (loop for i from 1 below +skip-levels+
               always (equal (skip-level-nodes s i)
                             (remove-if-not (lambda (x) (> (length (skip-node-next x)) i))
                                            all))))))

(defun make-skip-subject ()
  (let ((s (make-skip-list (make-rng 510))))
    (lambda (operation)
      (destructuring-bind (name x) operation
        (prog1 (ecase name
                 (:insert (skip-insert s x) nil)
                 (:delete (skip-delete s x) nil)
                 (:member (skip-member-p s x))
                 (:keys (skip-keys s)))
          (assert (skip-valid-p s)))))))

(deftest test-skip-list
  (let ((rng (make-rng 52)))
    (dotimes (trial 100)
      (check (not (first-disagreement
                   (random-operations rng 150 '(:insert :insert :delete :member :keys) 40)
                   #'make-skip-subject #'bst-model-step '()))))))

(deftest test-skip-validator-and-levels
  (let ((s (make-skip-list (make-rng 7))))
    (dotimes (i 4000) (skip-insert s i))
    (check (skip-valid-p s))
    ;; Roughly half the nodes reach level 2 and a quarter level 3.
    (check (< 1800 (length (skip-level-nodes s 1)) 2200))
    (check (< 850 (length (skip-level-nodes s 2)) 1150))
    ;; Unlink one node from level 1 only: the validator must notice.
    (let ((head (skip-node-next (skip-list-head s))))
      (setf (svref head 1) (svref (skip-node-next (svref head 1)) 1)))
    (check (not (skip-valid-p s)))))
