(in-package :cs)

;; 26.1 Predict the value and the trace, then let both loops confirm it.
(deftest test-solution-26-1
  (both-loops ((1 2 3)) (:body :body :body :fin)
              for i from 1 to 3 collect (ml-note :body i) finally (ml-note :fin))
  ;; UNTIL is tested before each body, and ends the loop, but FINALLY still runs
  (both-loops ((1)) (:until :until)
              for x in '(1 2 3) until (ml-note :until (> x 1)) collect x)
  ;; REPEAT stops after two iterations; the THEN form is evaluated only once
  (both-loops (1) (:i)
              repeat 2 for i = (ml-note :i 0) then (1+ i) sum i)
  ;; THEREIS returns from the loop, and FINALLY is skipped
  (both-loops (2) (:t :t)
              for x in '(1 2) thereis (ml-note :t (and (> x 1) x)) finally (ml-note :fin)))
;; 26.2 "none", "1", "1 and 2", "1, 2 and 3": the control string uses ~#[ ... ~], which selects by the
;; NUMBER OF REMAINING ARGUMENTS and which the subset does not have.
(defparameter *english-list-control*
  "~#[none~;~A~;~A and ~A~:;~@{~A~#[~; and ~:;, ~]~}~]")

(defun english-list (items)
  (apply #'format nil *english-list-control* items))

(deftest test-solution-26-2
  (check (string= (english-list '()) "none"))
  (check (string= (english-list '(1)) "1"))
  (check (string= (english-list '(1 2)) "1 and 2"))
  (check (string= (english-list '(1 2 3)) "1, 2 and 3"))
  (check (string= (english-list '(1 2 3 4 5)) "1, 2, 3, 4 and 5"))
  ;; the subset refuses ~#[ rather than guessing what it means
  (check (handler-case (progn (mf-parse *english-list-control*) nil)
           (mini-format-syntax-error () t))))
;; 26.3 A profile of a loop, from the parsed clauses.
(defun ex26-loop-profile (tokens)
  (multiple-value-bind (name clauses) (ml-parse tokens)
    (let ((drivers 0) (conditionals 0) (kinds '()) (stops '()))
      (ml-walk-clauses
       (lambda (clause)
         (case (first clause)
           ((:repeat :for-in :for-equals :for-then :for-arith) (incf drivers))
           (:cond (incf conditionals))
           (:acc (pushnew (second clause) kinds))
           ((:while :until :always :never :thereis) (pushnew (first clause) stops))))
       clauses)
      (list :named name :drivers drivers :conditionals conditionals
            :accumulation (sort kinds #'string<) :stops (sort stops #'string<)))))

(deftest test-solution-26-3
  (check (equal (ex26-loop-profile '(for x in l collect x))
                '(:named nil :drivers 1 :conditionals 0 :accumulation (:collect) :stops ())))
  (check (equal (ex26-loop-profile '(named n for x in l for i from 0 when (oddp i) sum x
                                     else count x into c until (> i 9)))
                '(:named n :drivers 2 :conditionals 1 :accumulation (:count :sum)
                  :stops (:until)))))
;; 26.4 Count the directives of a control string, inside blocks too.
(defun ex26-count-directives (control)
  (let ((counts '()))
    (labels ((bump (key)
               (let ((entry (assoc key counts)))
                 (if entry
                     (incf (cdr entry))
                     (push (cons key 1) counts))))
             (walk (nodes)
               (dolist (node nodes)
                 (unless (stringp node)
                   (ecase (first node)
                     (:simple (bump (second node)))
                     (:iterate (bump #\{) (walk (fourth node)))
                     (:select (bump #\[) (mapc #'walk (fourth node)))
                     (:case (bump #\() (walk (fourth node))))))))
      (walk (mf-parse control)))
    (sort counts #'char< :key #'car)))

(deftest test-solution-26-4
  (check (equal (ex26-count-directives "") '()))
  (check (equal (ex26-count-directives "~A and ~A")
                '((#\A . 2))))
  (check (equal (ex26-count-directives "~{~A~^, ~}~%~[x~;~D~]")
                '((#\% . 1) (#\A . 1) (#\D . 1) (#\[ . 1) (#\^ . 1) (#\{ . 1)))))
;; 26.5 From a simple loop to DOLIST (or to a PUSH loop), or NIL for anything else.
(defun ex26-loop-to-dolist (tokens)
  (destructuring-bind (&optional for var in list verb &rest more) tokens
    (when (and (ml-word-p for "FOR") (symbolp var) (ml-word-p in "IN"))
      (cond ((and (ml-word-p verb "DO") more (every #'consp more))
             `(progn (dolist (,var ,list) ,@more) nil))
            ((and (ml-word-p verb "COLLECT") (= (length more) 1))
             (let ((acc (gensym "ACC")))
               `(let ((,acc '()))
                  (dolist (,var ,list) (push ,(first more) ,acc))
                  (nreverse ,acc))))))))

(deftest test-solution-26-5
  (check (null (ex26-loop-to-dolist '(for x from 1 to 3 do (print x)))))
  (check (null (ex26-loop-to-dolist '(for x in l collect x sum x))))
  (dolist (tokens '((for x in (list 1 2 3) collect (* x x))
                    (for x in nil collect x)
                    (for x in '(a b) do (push x trace) (push x trace))))
    (let ((translation (ex26-loop-to-dolist tokens)))
      (check (consp translation))
      (check (equal (with-ml-trace (let ((trace '())) (eval `(let ((trace '())) ,translation))))
                    (with-ml-trace (let ((trace '())) (eval `(let ((trace '())) (loop ,@tokens))))))))))
;; 26.6 Simplify feature expressions, and prove the simplifier right by truth tables.
(defun simplify-feature (expression)
  (if (atom expression)
      expression
      (let ((arguments (mapcar #'simplify-feature (rest expression))))
        (ecase (first expression)
          (:not (let ((x (first arguments)))
                  (cond ((equal x '(:and)) '(:or))
                        ((equal x '(:or)) '(:and))
                        ((and (consp x) (eq (first x) :not)) (second x))
                        (t (list :not x)))))
          ((:and :or)
           (let* ((operator (first expression))
                  (identity (if (eq operator :and) '(:and) '(:or)))
                  (absorbing (if (eq operator :and) '(:or) '(:and)))
                  (flat (loop for a in arguments
                              append (if (and (consp a) (eq (first a) operator)) (rest a) (list a))))
                  (unique (remove-duplicates (remove identity flat :test #'equal)
                                             :test #'equal :from-end t)))
             (cond ((member absorbing unique :test #'equal) absorbing)
                   ((null unique) identity)
                   ((null (rest unique)) (first unique))
                   (t (cons operator unique)))))))))

(defun all-feature-expressions (depth names)
  (let ((level (append names '((:and) (:or)))))
    (dotimes (i depth level)
      (setf level
            (remove-duplicates
             (append level
                     (loop for x in level collect (list :not x))
                     (loop for x in level
                           append (loop for y in level
                                        append (list (list :and x y) (list :or x y)))))
             :test #'equal)))))

(defun expression-size (e) (if (atom e) 1 (1+ (reduce #'+ (mapcar #'expression-size (rest e))))))

(deftest test-solution-26-6
  (check (eq (simplify-feature '(:not (:not :a))) :a))
  (check (equal (simplify-feature '(:and :a (:and :b :a))) '(:and :a :b)))
  (check (equal (simplify-feature '(:or :a (:and))) '(:and)))
  (check (equal (simplify-feature '(:and :a (:or))) '(:or)))
  (let* ((names '(:a :b)) (expressions (all-feature-expressions 2 names))
         (feature-sets '(() (:a) (:b) (:a :b))))
    (check (> (length expressions) 500))
    (check (every (lambda (e)
                    (let ((s (simplify-feature e)))
                      (and (<= (expression-size s) (expression-size e))
                           (every (lambda (fs) (eq (feature-true-p e fs) (feature-true-p s fs)))
                                  feature-sets))))
                  expressions))
    ;; and it is idempotent
    (check (every (lambda (e) (equal (simplify-feature e) (simplify-feature (simplify-feature e))))
                  expressions))))
;; 26.7 Why ~{~^a~} never ends, and what ends it.
(deftest test-solution-26-7
  ;; Each pass takes no argument, so the list is never shorter; ~^ only ends the iteration when
  ;; no arguments remain. A count limit ends it (SBCL), and the subset signals an error instead of
  ;; running for ever when nothing limits it.
  (check (string= (format nil "~3{~^a~}" '(1 2 3 4)) "aaa"))
  (check (string= (mini-format nil "~3{~^a~}" '(1 2 3 4)) "aaa"))
  (check (eq (handler-case (mini-format nil "~{~^a~}" '(1)) (mini-format-runtime-error () :stopped))
             :stopped)))
