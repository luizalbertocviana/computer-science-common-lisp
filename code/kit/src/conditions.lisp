;;;; conditions.lisp --- recovery policies as functions and macros.

(in-package #:csbook-kit)

(defun call-with-retries (function &key (attempts 3) (on 'error))
  "Call FUNCTION. Whenever it signals a condition of type ON and fewer than ATTEMPTS calls have
been made, call it again. After the last attempt the condition is not handled here, so it
reaches the caller's handlers. A restart named CSBOOK-KIT:RETRY, which calls FUNCTION again, is
offered to them while FUNCTION runs. ATTEMPTS must be a positive integer."
  (check-type attempts (integer 1))
  (let ((remaining (1- attempts)))
    (loop
      (restart-case
          (return
            (handler-bind ((condition (lambda (condition)
                                        (when (and (typep condition on) (plusp remaining))
                                          (decf remaining)
                                          (invoke-restart 'retry)))))
              (funcall function)))
        (retry () nil)))))

(defmacro with-retries ((&key (attempts 3) (on ''error)) &body body)
  "Evaluate BODY, retrying as CALL-WITH-RETRIES does. ATTEMPTS and ON are evaluated once, before
BODY. Returns BODY's values."
  `(call-with-retries (lambda () ,@body) :attempts ,attempts :on ,on))
