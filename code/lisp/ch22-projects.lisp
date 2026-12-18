(in-package :cs)

(define-condition dependency-problem (error)
  ((names :initarg :names :reader dependency-problem-names)))
(define-condition dependency-cycle (dependency-problem) ()
  (:report (lambda (c s) (format s "No build order for ~A" (dependency-problem-names c)))))
(define-condition unknown-dependency (dependency-problem) ()
  (:report (lambda (c s) (format s "Unknown components: ~A" (dependency-problem-names c)))))

(defun dependency-order (graph)
  "The names of GRAPH in a build order, earlier entries first where there is a choice."
  (let* ((names (mapcar #'first graph))
         (unknown (remove-duplicates
                   (loop for entry in graph
                         append (remove-if (lambda (d) (member d names :test #'equal))
                                           (rest entry)))
                   :test #'equal)))
    (when unknown (error 'unknown-dependency :names unknown))
    (let ((listed '())
          (waiting (copy-list graph)))
      (loop while waiting
            do (let ((ready (find-if (lambda (entry)
                                       (subsetp (rest entry) listed :test #'equal))
                                     waiting)))
                 (unless ready
                   (error 'dependency-cycle :names (mapcar #'first waiting)))
                 (push (first ready) listed)
                 (setf waiting (remove ready waiting))))
      (nreverse listed))))

(defun affected-components (graph changed)
  "CHANGED and everything that depends on it, directly or indirectly, in build order."
  (let ((result '()))
    (dolist (name (dependency-order graph) (nreverse result))
      (let ((dependencies (rest (assoc name graph :test #'equal))))
        (when (or (equal name changed)
                  (intersection dependencies result :test #'equal))
          (push name result))))))

(defun respects-dependencies-p (order graph)
  "Does ORDER list every component once, after everything it depends on?"
  (and (= (length order) (length graph))
       (loop for entry in graph
             always (let ((position (position (first entry) order :test #'equal)))
                      (and position
                           (loop for d in (rest entry)
                                 always (member d (subseq order 0 position)
                                                :test #'equal)))))))

(defun gen-dependency-graph (&key (size 5))
  "A random graph without cycles on \"f0\" ... \"fN\": a component may depend only on lower
numbers. The entries are then listed in a random order, so the listing is no hint."
  (lambda (rng)
    (let ((graph (loop for i below size
                       collect (cons (format nil "f~D" i)
                                     (loop for j below i
                                           when (< (random-below rng 3) 1)
                                             collect (format nil "f~D" j))))))
      (mapcar #'cdr
              (sort (mapcar (lambda (entry) (cons (random-below rng 1000) entry)) graph)
                    #'< :key #'car)))))

(deftest test-22-dependency-model
  (let ((graph '(("use" "macros") ("other" "package") ("macros" "package") ("package"))))
    (check (equal (dependency-order graph) '("package" "other" "macros" "use")))
    (check (equal (affected-components graph "macros") '("macros" "use")))
    (check (equal (affected-components graph "use") '("use")))
    (check (equal (affected-components graph "package") '("package" "other" "macros" "use"))))
  (check (equal (dependency-order '(("b") ("a"))) '("b" "a")))
  (check (null (dependency-order '())))
  (let ((c (condition-signaled 'dependency-cycle
                               (lambda () (dependency-order '(("x") ("a" "b") ("b" "a")))))))
    (check (equal (dependency-problem-names c) '("a" "b"))))
  (check (signals dependency-cycle (dependency-order '(("a" "a")))))
  (check (equal (dependency-problem-names
                 (condition-signaled 'unknown-dependency
                                     (lambda () (dependency-order '(("a" "z") ("b" "z"))))))
                '("z")))
  (check (not (respects-dependencies-p '("a" "b") '(("a" "b") ("b")))))
  (check (not (respects-dependencies-p '("b") '(("a" "b") ("b")))))
  (check (not (respects-dependencies-p '("b" "a" "b") '(("a" "b") ("b")))))
  (check (for-all ((graph (gen-dependency-graph :size 7)))
           (respects-dependencies-p (dependency-order graph) graph))))
(defvar *ch22-counter* 0)

#+sbcl
(defun call-with-temporary-project (files function)
  "FILES is a list of (relative-name . contents). Write them into a new directory, call
FUNCTION with the directory's name (ending in a slash), then delete the directory."
  (let ((directory (format nil "/tmp/cs-ch22-~D-~D/" (get-universal-time) (incf *ch22-counter*))))
    (unwind-protect
         (progn
           (loop for (name . contents) in files
                 for path = (concatenate 'string directory name)
                 do (ensure-directories-exist path)
                    (write-file-string path contents))
           (funcall function directory))
      (sb-ext:delete-directory directory :recursive t))))

(defparameter *asdf-preamble*
  "(require :asdf)
(require :sb-posix)
(asdf:initialize-output-translations
 '(:output-translations (t (~S :**/ :*.*.*)) :ignore-inherited-configuration))
(setf *compile-verbose* nil *load-verbose* nil *compile-print* nil)
(defvar cl-user::*compiled* '())
(defun emit (value)
  (with-standard-io-syntax
    (let ((*print-readably* nil) (*print-pretty* nil))
      (format t \"~~&RESULT ~~S~~%\" value)
      (finish-output))))
(defun date-source (source seconds)
  \"Set SOURCE's modification time to that of its compiled file plus SECONDS.\"
  (let ((stamp (+ (- (file-write-date (asdf:apply-output-translations
                                       (compile-file-pathname source)))
                     2208988800)
                  seconds)))
    (sb-posix:utime source stamp stamp)))
")

(defun result-lines (output)
  "The values on the lines of OUTPUT that start with `RESULT `, read back as data."
  (with-input-from-string (stream output)
    (loop for line = (read-line stream nil)
          while line
          when (eql (search "RESULT " line) 0)
            collect (let ((*read-eval* nil))
                      (read-from-string line t nil :start 7)))))

#+sbcl
(defun run-asdf-script (directory forms &key (timeout 60))
  "Run FORMS (a string) after the preamble in a fresh SBCL. Returns the emitted values and
the whole output."
  (let ((script (concatenate 'string directory "run-script.lisp")))
    (write-file-string script
                       (format nil "~?~%~A~%"
                               *asdf-preamble*
                               (list (concatenate 'string directory "fasl/"))
                               forms))
    (multiple-value-bind (output timed-out) (run-lisp-script script :timeout timeout)
      (when timed-out (error "The build did not finish."))
      (values (result-lines output) output))))

#+sbcl
(deftest test-22-laboratory
  ;; the files are there during the call and gone afterwards, also after an error
  (let ((seen nil))
    (handler-case (call-with-temporary-project
                   '(("a/b.txt" . "hello"))
                   (lambda (directory)
                     (setf seen (concatenate 'string directory "a/b.txt"))
                     (check (equal (read-file-string seen) "hello"))
                     (error "leave")))
      (simple-error () nil))
    (check (and seen (not (probe-file seen)))))
  (call-with-temporary-project
   (list (cons "s.asd" (system-source "s" '(("x"))))
         (cons "x.lisp" ""))
   (lambda (directory)
     ;; compiled files go under the project's own directory
     (let ((fasl (first (run-asdf-script
                         directory
                         (format nil "(emit (namestring (asdf:apply-output-translations
                                       (compile-file-pathname \"~Ax.lisp\"))))" directory)))))
       (check (eql (search (concatenate 'string directory "fasl/") fasl) 0)))
     ;; a result is found even after output that did not end its line
     (check (equal (run-asdf-script directory "(write-string \"partial\") (emit 1)") '(1)))
     ;; a script that does not finish is an error, not a short list of results
     (check (signals simple-error (run-asdf-script directory "(loop)" :timeout 3))))))

(deftest test-22-result-lines
  (check (equal (result-lines (format nil "noise~%RESULT (:A 1)~%x RESULT 2~%RESULT \"s\"~%"))
                '((:a 1) "s")))
  (check (null (result-lines "")))
  ;; output is data: it is never evaluated
  (check (signals reader-error (result-lines "RESULT #.(+ 1 2)"))))
(defun system-source (name graph)
  "The text of a system definition NAME with one file per entry of GRAPH."
  (format nil "(asdf:defsystem ~S~%  :components (~{~A~^~%               ~}))~%"
          name
          (loop for (file . dependencies) in graph
                collect (format nil "(:file ~S~@[ :depends-on (~{~S~^ ~})~])"
                                file dependencies))))

(defun announcing-source (name)
  (format nil "(eval-when (:compile-toplevel) (push ~S cl-user::*compiled*))~%" name))

(defun project-files (system graph)
  (cons (cons (format nil "~A/~A.asd" system system) (system-source system graph))
        (loop for (file) in graph
              collect (cons (format nil "~A/~A.lisp" system file) (announcing-source file)))))

#+sbcl
(defun compiled-by-asdf (cases)
  "CASES is a list of (graph changed-file). For each, the list (first second third) of files
compiled by: the first build; a rebuild with nothing changed; a rebuild after CHANGED-FILE
was modified."
  (let ((systems (loop for i below (length cases) collect (format nil "g~D" i))))
    (call-with-temporary-project
     (loop for system in systems
           for (graph) in cases
           append (project-files system graph))
     (lambda (directory)
       (run-asdf-script
        directory
        (format nil "(defun build (name)
  (setf cl-user::*compiled* '())
  (asdf:load-system name)
  (sort (copy-list cl-user::*compiled*) #'string<))
(loop for (name changed) in '~S
      do (let ((directory (format nil \"~A~~A/\" name)))
           (asdf:load-asd (format nil \"~~A~~A.asd\" directory name))
           (let ((first (build name))
                 (second (build name)))
             (date-source (format nil \"~~A~~A.lisp\" directory changed) 10)
             (emit (list first second (build name))))))"
                (loop for system in systems
                      for (nil changed) in cases
                      collect (list system changed))
                directory))))))

(defun gen-change-cases (count &key (seed 20240101))
  "COUNT pairs (graph changed-file)."
  (let ((rng (make-rng seed))
        (graphs (gen-dependency-graph :size 5)))
    (loop repeat count
          collect (list (funcall graphs rng) (format nil "f~D" (random-below rng 5))))))

#+sbcl
(deftest test-22-asdf-agrees-with-the-model
  (let* ((cases (gen-change-cases 12))
         (results (compiled-by-asdf cases))
         (all '("f0" "f1" "f2" "f3" "f4")))
    (check (= (length results) 12))
    (loop for (graph changed) in cases
          for (first second third) in results
          do (check (equal first all))
             (check (null second))
             (check (equal third (sort (copy-list (affected-components graph changed))
                                       #'string<))))
    ;; the cases are not all trivial: some rebuild only the changed file, some more,
    ;; and at least one of those not everything
    (let ((sizes (loop for (graph changed) in cases
                       collect (length (affected-components graph changed)))))
      (check (member 1 sizes))
      (check (some (lambda (n) (< 1 n 5)) sizes)))))
(defun macro-source (value)
  (format nil "(defmacro ch22-value () ~D)~%" value))

#+sbcl
(defun answer-after-macro-change (&key (declared t) (seconds 10))
  "Build a macro file and a file that uses it; change the macro from 1 to 2, date the new
source SECONDS after the old compiled file, rebuild, and return what the user answers."
  (call-with-temporary-project
   (list (cons "s.asd" (system-source "s" (list '("mac")
                                                (if declared '("use" "mac") '("use")))))
         (cons "mac.lisp" (macro-source 1))
         (cons "use.lisp" (format nil "(defun ch22-answer () (ch22-value))~%")))
   (lambda (directory)
     (first
      (run-asdf-script
       directory
       (format nil "(asdf:load-asd \"~As.asd\")
(asdf:load-system \"s\")
(with-open-file (out \"~Amac.lisp\" :direction :output :if-exists :supersede)
  (write-string ~S out))
(date-source \"~Amac.lisp\" ~D)
(asdf:load-system \"s\")
(emit (funcall 'ch22-answer))"
               directory directory (macro-source 2) directory seconds))))))

#+sbcl
(deftest test-22-stale-code
  (check (eql (answer-after-macro-change) 2))
  ;; 1. a dependency that is not declared
  (check (eql (answer-after-macro-change :declared nil) 1))
  ;; 2. a new source that is not NEWER than the compiled file
  (check (eql (answer-after-macro-change :seconds 0) 1))
  (check (eql (answer-after-macro-change :seconds -100) 1)))
#+sbcl
(defun test-system-outcome (perform)
  "Run TEST-SYSTEM on an empty system whose test method has the body PERFORM (a string)."
  (call-with-temporary-project
   (list (cons "t.asd" (format nil "(asdf:defsystem \"t\"~%  ~
                                    :perform (asdf:test-op (o c) ~A))~%" perform)))
   (lambda (directory)
     (first
      (run-asdf-script
       directory
       (format nil "(asdf:load-asd \"~At.asd\")
(emit (handler-case (if (asdf:test-system \"t\") :true :false)
        (error () :signaled)))" directory))))))

#+sbcl
(deftest test-22-test-op
  (check (eq (test-system-outcome "t") :true))
  (check (eq (test-system-outcome "nil") :true))       ; the failure is lost
  (check (eq (test-system-outcome "(error \"failed\")") :signaled)))
#+sbcl
(defun build-outcomes ()
  "What loading each of several broken systems signals."
  (flet ((asd (name body) (cons (format nil "~A.asd" name)
                                (format nil "(asdf:defsystem ~S ~A)~%" name body))))
    (call-with-temporary-project
     (list (asd "cyc" ":components ((:file \"x\" :depends-on (\"y\")) (:file \"y\" :depends-on (\"x\")))")
           (cons "x.lisp" "") (cons "y.lisp" "")
           (asd "old" ":version \"1.0\"")
           (asd "needs-new" ":depends-on ((:version \"old\" \"2.0\"))")
           (asd "warns" ":components ((:file \"w\"))")
           (cons "w.lisp" "(defun ch22-w () (+ 1 \"a\"))")
           (asd "style" ":components ((:file \"st\"))")
           (cons "st.lisp" "(defun ch22-st (unused) 1)"))
     (lambda (directory)
       (run-asdf-script
        directory
        (format nil "(dolist (name '(\"old\" \"cyc\" \"needs-new\" \"warns\" \"style\"))
  (asdf:load-asd (format nil \"~A~~A.asd\" name)))
(dolist (name '(\"cyc\" \"needs-new\" \"no-such-system\" \"warns\" \"style\"))
  (emit (handler-case (progn (asdf:load-system name) :loaded)
          (error (e) (intern (symbol-name (type-of e)) :keyword)))))" directory))))))

#+sbcl
(deftest test-22-build-errors
  (check (equal (build-outcomes)
                '(:circular-dependency
                  :missing-dependency-of-version
                  :missing-component
                  :compile-file-error
                  :loaded))))
(defun version-numbers (string)
  "\"1.10.2\" => (1 10 2)."
  (loop with start = 0
        for dot = (position #\. string :start start)
        collect (parse-integer string :start start :end dot)
        while dot
        do (setf start (1+ dot))))

(defun version-at-least-p (version required)
  "A model of the comparison: lexicographic, and a proper prefix is older."
  (loop for v = (version-numbers version) then (rest v)
        for r = (version-numbers required) then (rest r)
        do (cond ((null r) (return t))
                 ((null v) (return nil))
                 ((/= (first v) (first r)) (return (> (first v) (first r)))))))

(defun gen-version ()
  (lambda (rng)
    (format nil "~{~D~^.~}" (loop repeat (1+ (random-below rng 3))
                                  collect (nth (random-below rng 4) '(0 1 9 10))))))

#+sbcl
(defun asdf-version-answers (pairs)
  "For each (version required) in PAIRS, what ASDF:VERSION-SATISFIES says."
  (call-with-temporary-project
   '()
   (lambda (directory)
     (ensure-directories-exist directory)
     (first (run-asdf-script
             directory
             (format nil "(emit (mapcar (lambda (p) (and (asdf:version-satisfies (first p) (second p)) t))
              '~S))" pairs))))))

(deftest test-22-versions
  (check (equal (version-numbers "1.10.2") '(1 10 2)))
  (check (version-at-least-p "1.10" "1.9"))
  (check (not (version-at-least-p "1.9" "1.10")))
  (check (version-at-least-p "2.0" "1.0"))
  (check (version-at-least-p "1.0.0" "1.0"))
  (check (not (version-at-least-p "1.0" "1.0.0")))
  #+sbcl
  (let* ((rng (make-rng 7))
         (generator (gen-version))
         (pairs (loop repeat 200 collect (list (funcall generator rng) (funcall generator rng))))
         (answers (asdf-version-answers pairs)))
    (check (equal answers (loop for (v r) in pairs collect (version-at-least-p v r))))
    (check (< 40 (count t answers) 160))
    ;; the cases that separate comparing numbers from comparing strings do occur
    (check (> (loop for (v r) in pairs
                    count (and (search "10" v) (search "9" r)))
              5))))
(deftest test-22-packages
  (let ((library (make-package (symbol-name (gensym "LIB")) :use '()))
        (user (make-package (symbol-name (gensym "USER")) :use '())))
    (unwind-protect
         (let ((public (intern "PUBLIC" library))
               (private (intern "PRIVATE" library)))
           (export public library)
           (use-package library user)
           (check (equal (multiple-value-list (find-symbol "PUBLIC" user))
                         (list public :inherited)))
           (check (null (find-symbol "PRIVATE" user)))
           (check (eq (nth-value 1 (find-symbol "PRIVATE" library)) :internal))
           (check (not (eq private (intern "PRIVATE" user)))))
      (delete-package user)
      (delete-package library))))
(defun component-name (file)
  "\"lisp/a.lisp\" => \"lisp/a\"."
  (let ((dot (position #\. file :from-end t))
        (slash (position #\/ file :from-end t)))
    (if (and dot (or (null slash) (> dot slash)))
        (subseq file 0 dot)
        file)))

(defun asd-text (name files &key (version "0.1.0") test-call)
  "A serial system definition for FILES. TEST-CALL, a string, is a form that returns false
when the tests fail; the generated test method turns that into an error."
  (format nil "(asdf:defsystem ~S~%  :version ~S~%  :serial t~%  ~
               :components (~{(:file ~S)~^~%               ~})~
               ~@[~%  :perform (asdf:test-op (operation component)~%             ~
               (unless ~A~%               (error \"Tests failed.\")))~])~%"
          name version (mapcar #'component-name files) test-call))

#+sbcl
(defun generated-system-outcome (result)
  "Generate a two-file system whose test call returns RESULT, then build and test it."
  (call-with-temporary-project
   (list (cons "g.asd" (asd-text "g" '("src/b.lisp" "src/a.lisp")
                                 :test-call "(uiop:symbol-call \"CL-USER\" \"CH22-CHECK\")"))
         (cons "src/b.lisp" (format nil "(defparameter *ch22-result* ~S)~%" result))
         (cons "src/a.lisp" (format nil "(defun ch22-check () *ch22-result*)~%")))
   (lambda (directory)
     (first (run-asdf-script
             directory
             (format nil "(asdf:load-asd \"~Ag.asd\")
(emit (handler-case (progn (asdf:test-system \"g\") :passed) (error () :failed)))"
                     directory))))))

(deftest test-22-asd-text
  (check (string= (component-name "lisp/a.lisp") "lisp/a"))
  (check (string= (component-name "v1.0/readme") "v1.0/readme"))
  (check (search "(:file \"lisp/a\")" (asd-text "s" '("lisp/a.lisp"))))
  (check (search ":serial t" (asd-text "s" '("a.lisp"))))
  (check (not (search ":perform" (asd-text "s" '("a.lisp")))))
  #+sbcl (check (eq (generated-system-outcome t) :passed))
  #+sbcl (check (eq (generated-system-outcome nil) :failed)))
