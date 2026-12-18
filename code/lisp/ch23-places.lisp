(in-package :cs)

(defun expansion-shape (place &optional environment)
  "The number of temporaries, the subforms, and the number of store variables of PLACE."
  (multiple-value-bind (temporaries forms stores) (get-setf-expansion place environment)
    (list (length temporaries) forms (length stores))))

(deftest test-23-expansion-shapes
  (check (equal (expansion-shape 'x) '(0 () 1)))
  (check (equal (second (expansion-shape '(aref v (incf i)))) '(v (incf i))))
  (check (equal (third (expansion-shape '(gethash k table 0))) 1))
  (check (equal (expansion-shape '(values a b)) '(0 () 2)))
  ;; the reader reads through the temporaries, so (INCF I) is not repeated
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion '(aref v (incf i)))
    (declare (ignore forms stores writer))
    (check (eq (first reader) 'aref))
    (check (equal (rest reader) temporaries))))
(defmacro update-place (place function &rest arguments &environment environment)
  "Store (FUNCTION old... ARGUMENTS...) in PLACE, evaluating PLACE's subforms once, before
the arguments. With one store variable, old is the reader's PRIMARY value; with several, the
function receives all the reader's values and returns that many."
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (operator)
      `(let* (,@(mapcar #'list temporaries forms)
              (,operator ,function))
         (multiple-value-bind ,stores
             ,(if (rest stores)
                  `(multiple-value-call ,operator ,reader
                                        ,@(mapcar (lambda (a) `(values ,a)) arguments))
                  `(funcall ,operator ,reader ,@arguments))
           (declare (ignorable ,@stores))
           ,writer)))))

(deftest test-23-update-place
  (let ((v (vector 10 20 30)))
    (setf *ch17-trace* '())
    (check (eql (update-place (aref v (ch17-note :index 1)) #'+ (ch17-note :argument 5)) 25))
    (check (equalp v #(10 25 30)))
    (check (equal (reverse *ch17-trace*) '(:index :argument))))
  ;; arguments keep their order, and the function form runs after the place's subforms
  (let ((v (vector 10)))
    (setf *ch17-trace* '())
    (update-place (aref v (ch17-note :index 0)) (progn (ch17-note :function 0) #'-) 3 2)
    (check (equalp v #(5)))
    (check (equal (reverse *ch17-trace*) '(:index :function))))
  (let ((x :old))
    (update-place x #'list :first :second)       ; an order that can be seen
    (check (equal x '(:old :first :second))))
  (let ((table (make-hash-table)))
    (update-place (gethash :k table 100) #'1+)
    (check (eql (gethash :k table) 101)))
  (let ((n #x00ff))
    (update-place (ldb (byte 4 0) n) (lambda (old) (- old 5)))
    (check (eql n #xfa)))
  ;; two store variables: the function receives both values and returns two new ones
  (let ((a 3) (b 4))
    (update-place (values a b) (lambda (x y) (values y x)))
    (check (equal (list a b) '(4 3)))))
(define-modify-macro maxf (&rest numbers) max
  "Store in PLACE the largest of its value and NUMBERS.")

(deftest test-23-maxf
  (let ((v (vector 1 2))
        (i 0))
    (maxf (aref v (incf i)) 9 4)
    (check (equalp v #(1 9)))
    (check (eql i 1))
    (maxf (aref v i) 0)
    (check (equalp v #(1 9)))))
(defmacro shift-places (&rest places-and-value &environment environment)
  "Like SHIFTF for places with one store variable."
  (let ((places (butlast places-and-value))
        (new (first (last places-and-value)))
        (bindings '())
        (entries '()))
    (dolist (place places)
      (multiple-value-bind (temporaries forms stores writer reader)
          (get-setf-expansion place environment)
        (unless (= (length stores) 1)
          (error "SHIFT-PLACES: ~S has several store variables" place))
        (setf bindings (append bindings (mapcar #'list temporaries forms)))
        (let ((old (gensym "OLD")))
          (setf bindings (append bindings (list (list old reader))))
          (push (list (first stores) writer old) entries))))
    (setf entries (nreverse entries))
    (with-gensyms (last)
      `(let* (,@bindings (,last ,new))
         ,@(loop for (entry next) on entries
                 for (store writer) = entry
                 collect `(let ((,store ,(if next (third next) last))) ,writer))
         ,(third (first entries))))))

(defun gen-shift-case ()
  "A vector and two to four indexes into it, repetitions allowed, plus a new value."
  (lambda (rng)
    (list (coerce (loop repeat 4 collect (random-below rng 100)) 'vector)
          (loop repeat (+ 2 (random-below rng 3)) collect (random-below rng 4))
          (random-below rng 100))))

(defun run-shift (operator contents indexes new)
  "Apply OPERATOR to the places (AREF V i). Returns the result, the vector and the trace."
  (setf *ch17-trace* '())
  (let ((function (compile nil `(lambda (v)
                                  (,operator
                                   ,@(loop for i in indexes
                                           for n from 0
                                           collect `(aref v (ch17-note ,n ,i)))
                                   (ch17-note :new ,new)))))
        (v (copy-seq contents)))
    (let ((result (funcall function v)))
      (list result v (reverse *ch17-trace*)))))

(deftest test-23-shift-places
  (let ((a 1) (b 2) (c 3))
    (check (eql (shift-places a b c 4) 1))
    (check (equal (list a b c) '(2 3 4))))
  (check (for-all ((spec (gen-shift-case)))
           (destructuring-bind (contents indexes new) spec
             (equalp (run-shift 'shift-places contents indexes new)
                     (run-shift 'shiftf contents indexes new)))))
  ;; the random cases include a repeated index, where the order of the stores shows
  (check (> (coverage-count (gen-shift-case)
                            (lambda (spec)
                              (let ((indexes (second spec)))
                                (/= (length indexes) (length (remove-duplicates indexes))))))
            50))
  (check (> (coverage-count (gen-shift-case)
                            (lambda (spec)
                              (let ((indexes (second spec)))
                                (= (length indexes) (length (remove-duplicates indexes))))))
            50))
  ;; the contents differ, so that a wrong move shows
  (check (> (coverage-count (gen-shift-case)
                            (lambda (spec) (= 4 (length (remove-duplicates (first spec))))))
            50))
  ;; the helper really reports the order of evaluation
  (check (equal (third (run-shift 'shiftf #(1 2 3 4) '(0 1) 9)) '(0 1 :new))))
(defmacro increment-without-environment (place)
  "DELIBERATELY WRONG: the call to GET-SETF-EXPANSION gets no environment."
  (multiple-value-bind (temporaries forms stores writer reader) (get-setf-expansion place)
    `(let* (,@(mapcar #'list temporaries forms)
            (,(first stores) (1+ ,reader)))
       ,writer)))

(deftest test-23-environment
  ;; HEAD stands for (AREF V (INCF I)). Seen as a plain variable, it is expanded once for
  ;; the read and again for the write
  (let ((v (vector 0 10 20))
        (i 0))
    (symbol-macrolet ((head (aref v (incf i))))
      (increment-without-environment head))
    (check (eql i 2))
    (check (equalp v #(0 10 11))))
  (let ((v (vector 0 10 20))
        (i 0))
    (symbol-macrolet ((head (aref v (incf i))))
      (update-place head #'1+))
    (check (eql i 1))
    (check (equalp v #(0 11 20)))))
(defstruct (sparse (:constructor make-sparse (&key (default 0))))
  (default 0)
  (entries (make-hash-table)))

(declaim (notinline sparse-ref sparse-count))  ; so that a test can stub them (Chapter 21)

(defun sparse-ref (vector index)
  (values (gethash index (sparse-entries vector) (sparse-default vector))))

(defun (setf sparse-ref) (new vector index)
  (if (eql new (sparse-default vector))
      (remhash index (sparse-entries vector))
      (setf (gethash index (sparse-entries vector)) new))
  new)

(defun sparse-count (vector)
  (hash-table-count (sparse-entries vector)))

(defun gen-sparse-operations ()
  (lambda (rng)
    (loop repeat (random-below rng 30)
          collect (list (nth (random-below rng 3) '(:set :add :swap))
                        (random-below rng 5)
                        (random-below rng 5)))))

(defun sparse-agrees-with-dense-p (operations)
  "Apply OPERATIONS to a sparse vector and to an ordinary one; compare after each step."
  (let ((sparse (make-sparse))
        (dense (make-array 5 :initial-element 0)))
    (loop for (kind i j) in operations
          always (progn
                   (ecase kind
                     (:set (setf (sparse-ref sparse i) (- j 2)
                                 (aref dense i) (- j 2)))
                     (:add (incf (sparse-ref sparse i) (- j 2))
                           (incf (aref dense i) (- j 2)))
                     (:swap (rotatef (sparse-ref sparse i) (sparse-ref sparse j))
                            (rotatef (aref dense i) (aref dense j))))
                   (and (loop for k below 5
                              always (eql (sparse-ref sparse k) (aref dense k)))
                        (= (sparse-count sparse) (count-if-not #'zerop dense)))))))

(deftest test-23-sparse
  (let ((s (make-sparse)))
    (check (eql (setf (sparse-ref s 1000000) 7) 7))
    (incf (sparse-ref s 1000000) -7)
    (check (eql (sparse-count s) 0))
    ;; the value of SETF is the new value, also when it is the default
    (check (eql (setf (sparse-ref s 3) 0) 0)))
  (let ((s (make-sparse :default :none)))
    (check (eq (sparse-ref s 5) :none)))
  ;; the comparison with the model can fail: break the reader, then the count
  (with-stub (sparse-ref (lambda (vector index) (declare (ignore vector index)) 0))
    (check (not (sparse-agrees-with-dense-p '((:set 0 3))))))
  (with-stub (sparse-count (lambda (vector) (declare (ignore vector)) -1))
    (check (not (sparse-agrees-with-dense-p '((:set 0 3))))))
  ;; and every kind of operation occurs
  (dolist (kind '(:set :add :swap))
    (check (> (coverage-count (gen-sparse-operations)
                              (lambda (ops) (find kind ops :key #'first)))
              100)))
  (check (for-all ((operations (gen-sparse-operations)))
           (sparse-agrees-with-dense-p operations))))
(defun middle-element (vector)
  (aref vector (floor (length vector) 2)))

(defun (setf middle-element) (new vector)
  (setf (aref vector (floor (length vector) 2)) new)
  :careless)                            ; should be NEW

(deftest test-23-careless-setf-function
  (let ((v (vector 1 2 3)))
    (check (eq (setf (middle-element v) 9) :careless))
    (check (equalp v #(1 9 3)))))
(defun window-item (vector start offset)
  "Element OFFSET of the window of VECTOR that begins at START."
  (aref vector (+ start offset)))

(defsetf window-item (vector start offset) (new)
  `(setf (aref ,vector (+ ,start ,offset)) ,new))

(deftest test-23-defsetf
  (let ((v (vector 0 1 2 3 4)))
    (setf *ch17-trace* '())
    (incf (window-item (ch17-note :vector v) (ch17-note :start 2) (ch17-note :offset 1)) 10)
    (check (equalp v #(0 1 2 13 4)))
    (check (equal (reverse *ch17-trace*) '(:vector :start :offset)))))
(defun flag (integer index)
  "Is bit INDEX of INTEGER set?"
  (logbitp index integer))

(define-setf-expander flag (place index &environment environment)
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (with-gensyms (bit new)
      (values (append temporaries (list bit))
              (append forms (list index))
              (list new)
              `(let ((,(first stores) (dpb (if ,new 1 0) (byte 1 ,bit) ,reader)))
                 ,writer
                 ,new)
              `(flag ,reader ,bit)))))

(deftest test-23-flag
  (let ((n 0))
    (check (eq (setf (flag n 3) t) t))
    (check (eql n 8))
    (setf (flag n 3) nil)
    (check (eql n 0)))
  ;; the inner place may be any place, and its subforms run once, before the index
  (let ((v (vector 0 0))
        (table (make-hash-table)))
    (setf *ch17-trace* '())
    (setf (flag (aref v (ch17-note :where 1)) (ch17-note :index 4)) t)
    (check (equalp v #(0 16)))
    (check (equal (reverse *ch17-trace*) '(:where :index)))
    (update-place (flag (gethash :k table 1) 2) #'not)
    (check (eql (gethash :k table) 5))))
(defmacro with-table-entries ((&rest names) table &body body)
  "In BODY, each NAME is the entry of TABLE under the keyword of the same name."
  (with-gensyms (held)
    `(let ((,held ,table))
       (declare (ignorable ,held))
       (symbol-macrolet
           ,(mapcar (lambda (name)
                      `(,name (gethash ,(intern (symbol-name name) :keyword) ,held)))
                    names)
         ,@body))))

(deftest test-23-table-entries
  (let ((table (make-hash-table))
        (made 0))
    (setf (gethash :width table) 3)
    (with-table-entries (width height) (progn (incf made) table)
      (setf height (* 2 width))
      (incf width))
    (check (eql made 1))
    (check (eql (gethash :width table) 4))
    (check (eql (gethash :height table) 6))))
(deftest test-23-symbol-macro-traps
  (let ((count 0))
    (symbol-macrolet ((tick (incf count)))
      (check (equal (list tick tick tick) '(1 2 3)))))
  (let ((items (list :outer)))
    (symbol-macrolet ((head (car items)))
      (let ((items (list :inner)))
        (check (eq head :inner)))
      (check (eq head :outer))
      ;; an inner binding of the symbol itself shadows the macro
      (let ((head 1))
        (check (eql head 1))))))
(defvar *ch23-special* 0)

(deftest test-23-special-conflict
  (check (signals error (eval '(symbol-macrolet ((*ch23-special* 1)) *ch23-special*))))
  (check (signals error (eval '(define-symbol-macro *ch23-special* 1)))))
