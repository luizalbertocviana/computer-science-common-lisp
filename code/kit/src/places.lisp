;;;; places.lisp --- macros that read and write places.

(in-package #:csbook-kit)

(defmacro swap-places (a b &environment environment)
  "Exchange the values of two places. The subforms of A's place and then of B's place are
evaluated exactly once. Returns NIL, like ROTATEF. Signals an error at expansion for a place
with several store variables."
  (multiple-value-bind (vars-a vals-a stores-a writer-a reader-a) (get-setf-expansion a environment)
    (multiple-value-bind (vars-b vals-b stores-b writer-b reader-b)
        (get-setf-expansion b environment)
      (unless (and (= (length stores-a) 1) (= (length stores-b) 1))
        (error "SWAP-PLACES: ~S and ~S: places with several store variables are not supported"
               a b))
      (with-gensyms (old)
        `(let* (,@(mapcar #'list vars-a vals-a)
                ,@(mapcar #'list vars-b vals-b)
                (,old ,reader-a))
           (let ((,(first stores-a) ,reader-b)) ,writer-a)
           (let ((,(first stores-b) ,old)) ,writer-b)
           nil)))))

(defmacro update-place (place function &rest arguments &environment environment)
  "Store (FUNCTION old ARGUMENTS...) in PLACE, where old is the place's current value. PLACE's
subforms are evaluated once, before FUNCTION and the ARGUMENTS. Returns the new value."
  (multiple-value-bind (temporaries forms stores writer reader)
      (get-setf-expansion place environment)
    (unless (= (length stores) 1)
      (error "UPDATE-PLACE: ~S: places with several store variables are not supported" place))
    (with-gensyms (operator)
      `(let* (,@(mapcar #'list temporaries forms)
              (,operator ,function)
              (,(first stores) (funcall ,operator ,reader ,@arguments)))
         ,writer))))
