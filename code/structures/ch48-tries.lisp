(in-package :cs)

(defstruct (trie (:constructor trie (terminal count children)))
  (terminal nil :read-only t)
  (count 0 :read-only t)                   ; words at or below this node
  (children '() :read-only t))             ; (char . trie), characters increasing

(defun empty-trie () (trie nil 0 '()))

(defun trie-find (node string)
  "The node reached by spelling STRING, or NIL."
  (loop for ch across string
        while node
        do (setf node (cdr (assoc ch (trie-children node)))))
  node)

(defun trie-member-p (root word)
  (let ((node (trie-find root word)))
    (and node (trie-terminal node))))

(defun trie-with-child (children ch child)
  "CHILDREN with CH bound to CHILD, or removed if CHILD is empty; order kept."
  (let ((others (remove ch children :key #'car)))
    (if (zerop (trie-count child))
        others
        (merge 'list (list (cons ch child)) (copy-list others) #'char< :key #'car))))

(defun trie-change (node word i delta)
  "Add (DELTA = 1) or remove (DELTA = -1) WORD, known to be absent or present."
  (if (= i (length word))
      (trie (= delta 1) (+ (trie-count node) delta) (trie-children node))
      (let* ((ch (char word i))
             (child (or (cdr (assoc ch (trie-children node))) (empty-trie))))
        (trie (trie-terminal node)
              (+ (trie-count node) delta)
              (trie-with-child (trie-children node) ch
                               (trie-change child word (1+ i) delta))))))

(defun trie-insert (root word)
  (if (trie-member-p root word) root (trie-change root word 0 1)))

(defun trie-delete (root word)
  (if (trie-member-p root word) (trie-change root word 0 -1) root))

(defun trie-words (root &optional (prefix ""))
  "All words beginning with PREFIX, in lexicographic order."
  (let ((out '()))
    (labels ((walk (node so-far)
               (when (trie-terminal node) (push so-far out))
               (loop for (ch . child) in (trie-children node)
                     do (walk child (concatenate 'string so-far (string ch))))))
      (let ((node (trie-find root prefix)))
        (when node (walk node prefix))))
    (nreverse out)))

(defun trie-count-prefix (root prefix)
  (let ((node (trie-find root prefix)))
    (if node (trie-count node) 0)))

(defun trie-longest-prefix (root string)
  "The longest stored word that is a prefix of STRING, or NIL."
  (let ((node root)
        (best (and (trie-terminal root) 0)))
    (loop for ch across string
          for i from 1
          do (setf node (cdr (assoc ch (trie-children node))))
          while node
          when (trie-terminal node) do (setf best i))
    (and best (subseq string 0 best))))

(defun trie-node-count (node)
  (1+ (loop for (nil . child) in (trie-children node)
            sum (trie-node-count child))))

(defun trie-valid-p (node &optional (rootp t))
  (and (= (trie-count node)
          (+ (if (trie-terminal node) 1 0)
             (loop for (nil . child) in (trie-children node) sum (trie-count child))))
       (or rootp (plusp (trie-count node)))           ; no dead branches
       (loop for (a b) on (mapcar #'car (trie-children node))
             always (or (null b) (char< a b)))
       (every (lambda (pair) (trie-valid-p (cdr pair) nil)) (trie-children node))))
(defun words-over (alphabet max-length)
  (mapcar (lambda (chars) (coerce chars 'string))
          (all-lists (coerce alphabet 'list) max-length)))

(defun make-trie-subject (words)
  (lambda ()
    (let ((root (empty-trie)))
      (lambda (operation)
        (destructuring-bind (name x) operation
          (let ((w (nth x words)))
            (prog1 (ecase name
                     (:add (setf root (trie-insert root w)) nil)
                     (:remove (setf root (trie-delete root w)) nil)
                     (:starting (trie-words root w))
                     (:counting (trie-count-prefix root w))
                     (:longest (trie-longest-prefix root w)))
              (assert (trie-valid-p root)))))))))

(defun trie-model-step (words)
  (lambda (stored operation)
    (destructuring-bind (name x) operation
      (let* ((w (nth x words))
             (starting (remove-if-not (lambda (s) (eql (search w s) 0)) stored))
             (prefixes (remove-if-not (lambda (s) (eql (search s w) 0)) stored)))
        (ecase name
          (:add (values (adjoin w stored :test #'string=) nil))
          (:remove (values (remove w stored :test #'string=) nil))
          (:starting (values stored (sort (copy-list starting) #'string<)))
          (:counting (values stored (length starting)))
          (:longest (values stored
                            (first (sort (copy-list prefixes) #'> :key #'length)))))))))

(deftest test-trie
  (let ((words (words-over "ab" 3))
        (rng (make-rng 48)))
    (dotimes (trial 300)
      (check (not (first-disagreement
                   (random-operations rng 60 '(:add :add :remove :starting :counting :longest)
                                      (length words))
                   (make-trie-subject words) (trie-model-step words) '()))))))

(deftest test-trie-validator-rejects
  (let ((leaf (trie t 1 '())))
    (check (trie-valid-p (trie nil 1 (list (cons #\a leaf)))))
    (check (not (trie-valid-p (trie nil 2 (list (cons #\a leaf))))))           ; count
    (check (not (trie-valid-p (trie nil 1 (list (cons #\a leaf)
                                                (cons #\b (empty-trie)))))))  ; dead branch
    (check (not (trie-valid-p (trie nil 2 (list (cons #\b leaf)
                                                (cons #\a leaf))))))))        ; order

(deftest test-trie-shares-prefixes
  (let ((root (reduce #'trie-insert '("car" "cart" "cat" "dog")
                      :initial-value (empty-trie))))
    ;; "", c, ca, car, cart, cat, d, do, dog
    (check (= (trie-node-count root) 9))
    (check (= (trie-node-count (trie-delete root "dog")) 6))))
