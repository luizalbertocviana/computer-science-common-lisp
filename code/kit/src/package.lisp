;;;; package.lisp --- the public contract: the exported names and nothing else.

(defpackage #:csbook-kit
  (:use #:common-lisp)
  (:documentation "Small, composable macro and function utilities. See the contract table in the
book (chapter C.4) for what each exported name evaluates, returns and captures.")
  (:export
   ;; writing macros
   #:with-gensyms #:once-only
   ;; binding and looping
   #:if-let #:when-let #:while #:until
   ;; anaphora: IT is part of the interface
   #:aif #:awhen #:it
   ;; places
   #:swap-places #:update-place
   ;; functions
   #:compose #:curry #:rcurry #:flip #:juxt #:memoize
   ;; conditions
   #:call-with-retries #:with-retries #:retry
   ;; features
   #:feature-case))
