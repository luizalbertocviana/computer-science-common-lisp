;;;; csbook-kit.asd --- the Part II capstone: small macro and function utilities.

(asdf:defsystem "csbook-kit"
  :description "Small, composable macro and function utilities, drawn from Part II of the book."
  :version "1.0.0"
  :license "MIT"
  :serial t
  :pathname "src/"
  :components ((:file "package")
               (:file "macros")
               (:file "binding")
               (:file "places")
               (:file "functions")
               (:file "conditions")
               (:file "features"))
  :in-order-to ((asdf:test-op (asdf:test-op "csbook-kit/tests"))))

(asdf:defsystem "csbook-kit/tests"
  :description "Tests for csbook-kit: no dependency except the library itself."
  :depends-on ("csbook-kit")
  :pathname "t/"
  :serial t
  :components ((:file "harness")
               (:file "tests")
               (:file "contract"))
  :perform (asdf:test-op (operation component)
             (declare (ignore operation component))
             (unless (uiop:symbol-call "CSBOOK-KIT-TESTS" "RUN")
               (error "csbook-kit tests failed"))))
