;;;; functions.lisp --- higher-order functions.

(in-package #:csbook-kit)

(defun compose (&rest functions)
  "A function applying FUNCTIONS right to left: (compose f g) is x -> f(g(x)). The rightmost
function may take any arguments; every other function receives the one value before it.
(COMPOSE) is the identity function."
  (if (null functions)
      #'identity
      (let ((reversed (reverse functions)))
        (lambda (&rest arguments)
          (let ((result (apply (first reversed) arguments)))
            (dolist (function (rest reversed) result)
              (setf result (funcall function result))))))))

(defun curry (function &rest leading)
  "A function that calls FUNCTION with LEADING followed by its own arguments."
  (lambda (&rest more) (apply function (append leading more))))

(defun rcurry (function &rest trailing)
  "A function that calls FUNCTION with its own arguments followed by TRAILING."
  (lambda (&rest more) (apply function (append more trailing))))

(defun flip (function)
  "A binary function that calls FUNCTION with its two arguments swapped."
  (lambda (a b) (funcall function b a)))

(defun juxt (&rest functions)
  "A function returning the list of every function's result on the same arguments."
  (lambda (&rest arguments)
    (mapcar (lambda (function) (apply function arguments)) functions)))

(defun memoize (function &key (test 'equal))
  "A caching version of FUNCTION, keyed on the argument list with TEST. Valid only for functions
whose result depends on nothing but their arguments. Only the FIRST value is cached and
returned. The cache grows without bound and is not thread-safe."
  (let ((cache (make-hash-table :test test)))
    (lambda (&rest arguments)
      (multiple-value-bind (value found) (gethash arguments cache)
        (if found
            value
            (setf (gethash arguments cache) (apply function arguments)))))))
