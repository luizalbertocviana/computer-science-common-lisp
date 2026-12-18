(in-package :cs)

;; 23.1
(defun second-from-end (list)
  (first (last list 2)))

(defun (setf second-from-end) (new list)
  (assert (rest list) () "~S has fewer than two elements" list)
  (setf (first (last list 2)) new))

(deftest test-solution-23-1
  (let ((l (list 1 2 3)))
    (check (eql (second-from-end l) 2))
    (incf (second-from-end l) 10)
    (check (equal l '(1 12 3))))
  (check (signals error (setf (second-from-end (list 1)) 0))))
;; 23.2
(define-modify-macro togglef () not)

(deftest test-solution-23-2
  (let ((v (vector nil t))
        (i -1))
    (togglef (aref v (incf i)))
    (check (equalp v #(t t)))
    (check (eql i 0))))
;; 23.3
(defmacro my-push (item place &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (held)
      `(let* ((,held ,item)
              ,@(mapcar #'list temporaries forms)
              (,(first stores) (cons ,held ,reader)))
         ,writer))))

(deftest test-solution-23-3
  (let ((v (vector '() '())))
    (setf *ch17-trace* '())
    (check (equal (my-push (ch17-note :item 'x) (aref v (ch17-note :index 1))) '(x)))
    (check (equalp v #(() (x))))
    (check (equal (reverse *ch17-trace*) '(:item :index))))
  ;; the item is evaluated before the place is READ
  (let ((l (list 1)))
    (my-push (progn (setf l (list 9)) 2) l)
    (check (equal l '(2 9)))))
;; 23.4
(defmacro my-pop (place &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (old)
      `(let* (,@(mapcar #'list temporaries forms)
              (,old ,reader)
              (,(first stores) (cdr ,old)))
         ,writer
         (car ,old)))))

(deftest test-solution-23-4
  (let ((v (vector (list 1 2)))
        (i -1))
    (check (eql (my-pop (aref v (incf i))) 1))
    (check (equalp v #((2))))
    (check (eql i 0)))
  (let ((l '()))
    (check (null (my-pop l)))
    (check (null l))))
;; 23.5
(defun magnitude (x) (abs x))

(define-setf-expander magnitude (place &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (new)
      (values temporaries forms (list new)
              `(let ((,(first stores) (if (minusp ,reader) (- ,new) ,new)))
                 ,writer
                 ,new)
              `(abs ,reader)))))

(deftest test-solution-23-5
  (let ((v (vector -3 4 0))
        (i -1))
    (incf (magnitude (aref v (incf i))) 10)
    (check (equalp v #(-13 4 0)))
    (check (eql i 0))
    (setf (magnitude (aref v 1)) 7
          (magnitude (aref v 2)) 2)
    (check (equalp v #(-13 7 2)))))
;; 23.6
(defmacro with-saved-value ((place) &body body &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (saved)
      `(let* (,@(mapcar #'list temporaries forms)
              (,saved ,reader))
         (unwind-protect (progn ,@body)
           (let ((,(first stores) ,saved))
             ,writer))))))

(deftest test-solution-23-6
  (let ((v (vector 1 2))
        (i -1))
    (check (eql (with-saved-value ((aref v (incf i)))
                  (setf (aref v 0) 100)
                  (aref v 0))
                100))
    (check (equalp v #(1 2)))
    (check (eql i 0))
    (handler-case (with-saved-value ((aref v 1))
                    (setf (aref v 1) 50)
                    (error "leave"))
      (simple-error () nil))
    (check (equalp v #(1 2)))))
;; 23.7
(defmacro my-psetf (&rest pairs &environment environment)
  (let ((bindings '())
        (writes '()))
    (loop for (place value) on pairs by #'cddr
          do (multiple-value-bind (temporaries forms stores writer)
                 (get-setf-expansion place environment)
               (setf bindings (append bindings
                                      (mapcar #'list temporaries forms)
                                      (list (list (first stores) value))))
               (push writer writes)))
    `(let* ,bindings ,@(nreverse writes) nil)))

(deftest test-solution-23-7
  (let ((a 1) (b 2))
    (check (null (my-psetf a b b a)))
    (check (equal (list a b) '(2 1))))
  ;; this macro's choice for a repeated place: the stores run left to right
  (let ((a 0))
    (my-psetf a 1 a 2)
    (check (eql a 2)))
  (let ((v (vector 10 20))
        (i 0))
    (my-psetf i 1 (aref v i) (aref v 1))
    ;; the subform I of the second place was evaluated after the NEW VALUE 1 was computed
    ;; but before I was assigned
    (check (eql i 1))
    (check (equalp v #(20 20)))))
;; 23.8
(defun endpoints (vector)
  (values (aref vector 0) (aref vector (1- (length vector)))))

(define-setf-expander endpoints (vector-form)
  (with-gensyms (vector first last)
    (values (list vector)
            (list vector-form)
            (list first last)
            `(progn (setf (aref ,vector 0) ,first
                          (aref ,vector (1- (length ,vector))) ,last)
                    (values ,first ,last))
            `(endpoints ,vector))))

(deftest test-solution-23-8
  (let ((v (vector 1 2 3)))
    (check (equal (multiple-value-list (setf (endpoints v) (values 10 30))) '(10 30)))
    (check (equalp v #(10 2 30)))
    ;; two store variables, so UPDATE-PLACE passes both values
    (update-place (endpoints v) (lambda (first last) (values (1+ first) (1- last))))
    (check (equalp v #(11 2 29)))))
