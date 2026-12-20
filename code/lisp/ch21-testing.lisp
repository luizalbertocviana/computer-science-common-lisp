(in-package :cs)

(defun checks-made-by (function)
  "Call FUNCTION with fresh counters. Returns the number of checks it made, the number that
failed, and what they printed. The counters of the surrounding run are not touched."
  (let ((*checks* 0)
        (*failures* 0))
    (let ((output (capture-output function)))
      (values *checks* *failures* output))))

(deftest test-21-check-itself
  (let ((evaluations 0))
    (multiple-value-bind (checks failures)
        (checks-made-by (lambda () (check (incf evaluations))))
      (check (eql evaluations 1))
      (check (eql checks 1))
      (check (eql failures 0))))
  (multiple-value-bind (checks failures output)
      (checks-made-by (lambda ()
                        (check (eq 'a 'b))
                        (check (error "boom"))
                        (check t)))
    (check (eql checks 3))
    (check (eql failures 2))
    ;; a failure names its form, and an error shows its message
    (check (search "FAIL" output))
    (check (search "boom" output)))
  ;; failures already counted outside do not leak in
  ;; The CHECK is OUTSIDE the LET: inside it, a failure would be counted in the temporary
  ;; variable and forgotten
  (check (eql (let ((*failures* 5))
                (nth-value 1 (checks-made-by (lambda () nil))))
              0)))
(defun naive-maximum (numbers)
  "Intended: the largest of NUMBERS, a non-empty list. WRONG when all of them are negative."
  (reduce #'max numbers :initial-value 0))

(defun maximum-correct-p (numbers)
  "The property: the maximum of a non-empty list is one of its elements."
  (or (null numbers)
      (and (member (naive-maximum numbers) numbers) t)))

(defun find-failing (generator property &key (trials 200) (seed 20240101))
  "Draw values from GENERATOR until PROPERTY is false. Returns the value and T, or NIL and NIL."
  (let ((rng (make-rng seed)))
    (dotimes (i trials (values nil nil))
      (let ((value (funcall generator rng)))
        (unless (funcall property value)
          (return (values value t)))))))

(defun delete-position (position list)
  (append (subseq list 0 position) (nthcdr (1+ position) list)))

(defun shrink-list (fails list)
  "A 1-minimal sublist of LIST, which must satisfy FAILS (Theorem 1)."
  (loop for i below (length list)
        for candidate = (delete-position i list)
        when (funcall fails candidate)
          return (shrink-list fails candidate)
        finally (return list)))

(defun shrink-integer (fails n)
  "Move the failing integer N toward zero while it still fails. Halving does the long jumps, a
step of one does the last. The result fails, and its neighbour toward zero does not (or it is 0)."
  (if (zerop n)
      n
      (let ((half (truncate n 2))
            (step (- n (signum n))))
        (cond ((funcall fails half) (shrink-integer fails half))
              ((funcall fails step) (shrink-integer fails step))
              (t n)))))

(deftest test-21-shrinking
  (flet ((fails (list) (not (maximum-correct-p list))))
    (multiple-value-bind (found foundp)
        (find-failing (gen-list (gen-integer -100 10)) #'maximum-correct-p)
      (check foundp)
      (check (fails found))
      (let ((small (shrink-list #'fails found)))
        (check (eql (length small) 1))
        ;; then shrink the one element: the smallest counterexample is (-1)
        (check (eql (shrink-integer (lambda (n) (fails (list n))) (first small)) -1)))))
  ;; a property that never fails finds nothing
  (check (equal (multiple-value-list (find-failing (gen-integer 0 9) #'integerp)) '(nil nil)))
  (check (eql (shrink-integer (lambda (n) (> n 57)) 1000) 58))
  (check (eql (shrink-integer (lambda (n) (< n -3)) -1000) -4))
  (check (eql (shrink-integer (lambda (n) (declare (ignore n)) t) 9) 0))
  ;; 1-minimal is not minimal
  (flet ((even-and-positive (l) (and l (evenp (length l)))))
    (check (equal (shrink-list #'even-and-positive '(1 2 3 4)) '(1 2 3 4)))
    (check (funcall #'even-and-positive '(1 2)))))
(defun make-ring (capacity)
  "A first-in first-out queue of at most CAPACITY items in a circular vector. Returns a
closure taking (:PUSH x), answering T or :FULL, or (:POP), answering the item or :EMPTY."
  (let ((items (make-array capacity))
        (head 0)
        (size 0))
    (lambda (operation)
      (ecase (first operation)
        (:push (cond ((= size capacity) :full)
                     (t (setf (aref items (mod (+ head size) capacity)) (second operation))
                        (incf size)
                        t)))
        (:pop (cond ((= size 0) :empty)
                    (t (prog1 (aref items head)
                         (setf head (mod (1+ head) capacity))
                         (decf size)))))))))

(defun ring-answers (capacity operations)
  (let ((ring (make-ring capacity)))
    (mapcar ring operations)))

(defun model-answers (capacity operations)
  "The model: the queue is a list, oldest first."
  (let ((queue '()))
    (loop for (kind item) in operations
          collect (ecase kind
                    (:push (if (= (length queue) capacity)
                               :full
                               (progn (setf queue (append queue (list item))) t)))
                    (:pop (if queue (pop queue) :empty))))))

(defun gen-operations (&key (max-length 30))
  "Operation sequences with pushes a little more likely than pops."
  (lambda (rng)
    (loop repeat (random-below rng (1+ max-length))
          collect (if (< (random-below rng 5) 3)
                      (list :push (random-below rng 100))
                      (list :pop)))))

(defun wraps-around-p (capacity operations)
  "Do these operations make the ring reuse its first cell? True when more items are accepted
than the vector holds. Computed from the MODEL, so it does not trust the code under test."
  (> (loop for operation in operations
           for answer in (model-answers capacity operations)
           count (and (eq (first operation) :push) (eq answer t)))
     capacity))

(defun coverage-count (generator predicate &key (trials 200) (seed 20240101))
  "How many of TRIALS values drawn from GENERATOR satisfy PREDICATE."
  (let ((rng (make-rng seed)))
    (loop repeat trials count (funcall predicate (funcall generator rng)))))

(deftest test-21-ring-against-model
  (check (equal (ring-answers 2 '((:pop) (:push 1) (:push 2) (:push 3) (:pop) (:push 4) (:pop) (:pop) (:pop)))
                '(:empty t t :full 1 t 2 4 :empty)))
  (dolist (capacity '(1 2 3 7))
    (check (for-all ((operations (gen-operations)))
             (equal (ring-answers capacity operations) (model-answers capacity operations)))))
  ;; the property is worth only as much as the states it reaches
  (dolist (capacity '(1 2 3 7))
    (check (> (coverage-count (gen-operations)
                              (lambda (ops) (wraps-around-p capacity ops)))
              50)))
  (check (not (wraps-around-p 2 '((:push 1) (:push 2)))))
  ;; a REFUSED push does not count
  (check (not (wraps-around-p 1 '((:push 1) (:push 2)))))
  (check (eql (coverage-count (gen-integer 0 9) #'integerp :trials 7) 7))
  (check (wraps-around-p 2 '((:push 1) (:pop) (:push 2) (:pop) (:push 3)))))
(defun call-with-stub (name replacement function)
  "Call FUNCTION while the global function NAME is REPLACEMENT. The old definition, or the lack
of one, is restored however control leaves."
  (let ((old (and (fboundp name) (fdefinition name))))
    (setf (fdefinition name) replacement)
    (unwind-protect (funcall function)
      (if old
          (setf (fdefinition name) old)
          (fmakunbound name)))))

(defmacro with-stub ((name replacement) &body body)
  `(call-with-stub ',name ,replacement (lambda () ,@body)))

(defun current-temperature () (error "No sensor in a test run."))
(declaim (notinline current-temperature))     ; needed: see the second trap below

(defun clothing-advice ()
  (if (< (current-temperature) 10) :coat :shirt))

(declaim (inline sensor-offset))
(defun sensor-offset () 3)
(defun adjusted-reading (raw)
  (declare (inline sensor-offset))
  (+ raw (sensor-offset)))

(deftest test-21-stubs
  (with-stub (current-temperature (lambda () 5))
    (check (eq (clothing-advice) :coat)))
  (with-stub (current-temperature (lambda () 25))
    (check (eq (clothing-advice) :shirt)))
  ;; restored after a normal exit and after an error
  (check (eq (handler-case (clothing-advice) (simple-error () :restored)) :restored))
  (check (eq (handler-case (with-stub (current-temperature (lambda () 0)) (error "out"))
               (simple-error () :left))
             :left))
  (check (eq (handler-case (clothing-advice) (simple-error () :restored)) :restored))
  ;; a name with no definition has none again afterwards
  (let ((name (make-symbol "NOBODY")))
    (call-with-stub name (lambda () 1) (lambda () (check (eql (funcall name) 1))))
    (check (not (fboundp name))))
  ;; NO EFFECT on a call that was compiled inline (SBCL)
  (with-stub (sensor-offset (lambda () 1000))
    (check (eql (funcall 'sensor-offset) 1000))
    #+sbcl (check (eql (adjusted-reading 1) 4))))
(defun stubbed-answer-after-compile-file (declaration)
  "Compile and load a file in which SAME-FILE-CALLER calls SAME-FILE-CALLEE, preceded by
DECLARATION (a string). Then stub the callee with another kind of answer and return what the
caller answers, or :REJECTED if the call signals an error."
  (let ((source (format nil "(in-package :cs)~%~A~%~
                             (defun same-file-callee () :real)~%~
                             (defun same-file-caller () (values (same-file-callee)))~%"
                        declaration)))
    (call-with-temporary-source
     source
     (lambda (source-file fasl-file)
       (compile-file-quietly source-file fasl-file)
       (load fasl-file)
       (unwind-protect
            (call-with-stub 'same-file-callee (lambda () :stub)
                            (lambda ()
                              (handler-case (funcall 'same-file-caller)
                                (error () :rejected))))
         (fmakunbound 'same-file-caller)
         (fmakunbound 'same-file-callee))))))

(deftest test-21-same-file-calls
  #+sbcl (check (eq (stubbed-answer-after-compile-file "") :rejected))
  (check (eq (stubbed-answer-after-compile-file "(declaim (notinline same-file-callee))")
             :stub)))
(defun condition-signaled (type function)
  "The condition of TYPE signaled by FUNCTION, or :NONE if it returned normally. A condition of
another type is not handled here: it goes on to the handlers outside, as if this were not here."
  (block found
    (handler-bind ((condition (lambda (c)
                                (when (typep c type)
                                  (return-from found c)))))
      (funcall function)
      :none)))

(defmacro signals (type form)
  "True when FORM signals a condition of TYPE."
  `(typep (condition-signaled ',type (lambda () ,form)) ',type))

(deftest test-21-conditions-output-macros
  (check (signals division-by-zero (/ 1 (eval 0))))
  (check (signals arithmetic-error (/ 1 (eval 0))))
  (check (not (signals error (+ 1 1))))
  (check (eq (condition-signaled 'error (lambda () :a-value)) :none))
  ;; a WARNING of another type passes through untouched (it can be muffled outside); my first
  ;; version caught every condition and re-signaled it with ERROR, which made it an error
  (let ((seen 0))
    (check (eq (handler-bind ((warning (lambda (w) (incf seen) (muffle-warning w))))
                 (condition-signaled 'error (lambda () (warn "careful") :done)))
               :none))
    (check (eql seen 1)))
  ;; a different error is not swallowed
  (check (eq (handler-case (signals type-error (error "something else"))
               (simple-error () :passed-through))
             :passed-through))
  ;; inspect the condition, not only its type
  (check (eql (arithmetic-error-operation
               (condition-signaled 'division-by-zero (lambda () (/ 1 (eval 0)))))
              '/))
  ;; output: capture it (Chapter 20) and compare
  (check (string= (capture-output (lambda () (format t "~D item~:P" 2))) "2 items"))
  ;; macros: test the shape (Chapter 16), the capture behavior (Chapter 17), and the behavior
  (check (equal-modulo-gensyms (macroexpand-1 '(signals error (f)))
                               '(typep (condition-signaled 'error (lambda () (f))) 'error)))
  (check (equal (getf (hygiene-report 'signals 'error '(f c type)) :capture) '())))
(define-condition invalid-mutant (error)
  ((reason :initarg :reason :reader invalid-mutant-reason))
  (:report (lambda (c s) (format s "Invalid mutant: ~A" (invalid-mutant-reason c)))))

(defun occurrences (needle haystack)
  "The positions at which NEEDLE occurs in HAYSTACK, overlapping ones included."
  (loop for position = (search needle haystack)
          then (search needle haystack :start2 (1+ position))
        while position
        collect position))

(defun mutate-source (source old new)
  "SOURCE with OLD replaced by NEW. OLD must occur exactly once and differ from NEW: otherwise
the mutant is not the one the author had in mind."
  (let ((positions (if (string= old "") '() (occurrences old source))))
    (cond ((string= old new)
           (error 'invalid-mutant :reason "the replacement changes nothing"))
          ((/= (length positions) 1)
           (error 'invalid-mutant
                  :reason (format nil "~S occurs ~D times" old (length positions))))
          (t (let ((start (first positions)))
               (concatenate 'string
                            (subseq source 0 start) new
                            (subseq source (+ start (length old)))))))))

(defparameter *loaded-marker* "MUTANT-LOADED")

(defun summary-failures (output)
  "The failure count on the LAST line of the form `N tests, M checks, K failures`, or NIL."
  (let ((result nil))
    (with-input-from-string (stream output)
      (loop for line = (read-line stream nil)
            while line
            do (let ((end (search " failures" line))
                     (comma (position #\, line :from-end t)))
                 (when (and (search " tests, " line) (search " checks, " line) end comma)
                   (setf result (parse-integer line :start (1+ comma) :end end
                                                    :junk-allowed t))))))
    result))

(defun classify-run (output timed-out)
  "One of :HANG, :INVALID, :CRASH, :SURVIVED, :KILLED (Section 21.6)."
  (cond (timed-out :hang)
        ((not (search *loaded-marker* output)) :invalid)
        (t (let ((failures (summary-failures output)))
             (cond ((null failures) :crash)
                   ((zerop failures) :survived)
                   (t :killed))))))

(deftest test-21-mutation-functions
  (check (equal (occurrences "aa" "aaaa") '(0 1 2)))
  (check (string= (mutate-source "(< a b)" "<" "<=") "(<= a b)"))
  (check (signals invalid-mutant (mutate-source "(< a b)" ">" "<")))
  (check (signals invalid-mutant (mutate-source "(f x x)" "x" "y")))
  (check (signals invalid-mutant (mutate-source "(f x)" "x" "x")))
  (check (signals invalid-mutant (mutate-source "(f x)" "" "y")))
  (flet ((run (&rest lines) (format nil "~{~A~%~}" lines)))
    (check (eq (classify-run (run "MUTANT-LOADED" "3 tests, 9 checks, 0 failures") nil) :survived))
    (check (eq (classify-run (run "MUTANT-LOADED" "3 tests, 9 checks, 2 failures") nil) :killed))
    (check (eq (classify-run (run "MUTANT-LOADED" "3 tests, 9 checks, 10 failures") nil) :killed))
    (check (eq (classify-run (run "MUTANT-LOADED" "debugger...") nil) :crash))
    (check (eq (classify-run (run "end of file") nil) :invalid))
    (check (eq (classify-run (run "MUTANT-LOADED") t) :hang))
    ;; the last summary is the one that counts
    (check (eql (summary-failures (run "1 tests, 1 checks, 0 failures"
                                       "2 tests, 2 checks, 1 failures"))
                1))))
#+sbcl
(defun run-lisp-script (path &key (timeout 10))
  "Run the file PATH in a fresh SBCL. Returns its output and whether it was killed for taking
more than TIMEOUT seconds. SBCL-SPECIFIC."
  (call-with-temporary-file
   (lambda (log)
     (let ((process (sb-ext:run-program
                     sb-ext:*runtime-pathname*
                     (list "--core" (sb-ext:native-namestring sb-ext:*core-pathname*)
                           "--script" (namestring path))
                     :output log :error :output :wait nil))
           (deadline (+ (get-internal-real-time)
                        (* timeout internal-time-units-per-second)))
           (timed-out nil))
       (loop while (sb-ext:process-alive-p process)
             do (when (> (get-internal-real-time) deadline)
                  (setf timed-out t)
                  (sb-ext:process-kill process 9)
                  (return))
                (sleep 0.01))
       (sb-ext:process-wait process)
       (values (or (read-file-string log) "") timed-out)))
   :type "log"))

(defparameter *mini-harness*
  "(defvar *n* 0) (defvar *bad* 0)
(defmacro expect (form)
  `(progn (incf *n*) (unless (ignore-errors ,form) (incf *bad*))))
"
  "Enough of a harness for a self-contained subject program.")

#+sbcl
(defun run-mutant (code tests old new &key (timeout 10))
  "Mutate the string CODE, run it with the string TESTS in a fresh Lisp, classify the result."
  (let ((mutant (mutate-source code old new)))
    (call-with-temporary-file
     (lambda (script)
       (write-file-string script
                          (format nil "~A~A~%(write-line ~S)~%~A~%~
                                       (format t \"1 tests, ~~D checks, ~~D failures~~%\" *n* *bad*)~%"
                                  *mini-harness* mutant *loaded-marker* tests))
       (multiple-value-bind (output timed-out) (run-lisp-script script :timeout timeout)
         (classify-run output timed-out)))
     :type "lisp")))
(defparameter *subject-code* "(defun clamp (x low high) (max low (min x high)))")

(defparameter *weak-tests*
  "(expect (= (clamp 5 0 10) 5)) (expect (= (clamp -5 0 10) 0))"
  "These never try a value above HIGH.")

#+sbcl
(deftest test-21-mutation-runs
  (flet ((verdict (old new &optional (tests *weak-tests*) (timeout 10))
           (run-mutant *subject-code* tests old new :timeout timeout)))
    (check (eq (verdict "(max low" "(max high") :killed))
    ;; a KNOWN SURVIVOR: the upper bound is never exercised
    (check (eq (verdict "(min x high)" "x") :survived))
    ;; one more expectation kills it
    (check (eq (verdict "(min x high)" "x"
                        (concatenate 'string *weak-tests* "(expect (= (clamp 50 0 10) 10))"))
               :killed))
    ;; a KNOWN INVALID mutant: a lost parenthesis
    (check (eq (verdict "high)))" "high))") :invalid))
    (check (eq (verdict "(min x high)" "(sb-ext:exit :code 3)") :crash))
    (check (eq (verdict "(min x high)" "(loop)" "(clamp 1 0 2)" 1) :hang))
    ;; an ERROR inside EXPECT is a failed expectation, not a crash
    (check (eq (verdict "(min x high)" "(error \"inside\")") :killed))))

#+sbcl
(deftest test-21-run-lisp-script
  ;; what a script writes to either output stream comes back
  (call-with-temporary-file
   (lambda (script)
     (write-file-string script "(write-line \"to-out\") (write-line \"to-err\" *error-output*)")
     (multiple-value-bind (output timed-out) (run-lisp-script script)
       (check (search "to-out" output))
       (check (search "to-err" output))
       (check (not timed-out))))
   :type "lisp"))
(defun countdown (n)
  (if (zerop n) :done (values (countdown (1- n)))))
(declaim (notinline countdown))

(deftest test-21-trace-and-lookup
  (let ((output (with-output-to-string (stream)
                  (let ((*trace-output* stream))
                    (trace countdown)
                    (unwind-protect (countdown 2)
                      (untrace countdown))))))
    (check (search "COUNTDOWN" output))
    (check (search "returned" output)))          ; SBCL's wording
  ;; untraced again: silent
  (check (string= (with-output-to-string (stream)
                    (let ((*trace-output* stream)) (countdown 2)))
                  ""))
  (check (member 'countdown (apropos-list "COUNTDOWN" :cs)))
  (check (search "COUNTDOWN" (with-output-to-string (s) (describe 'countdown s)))))
(defun debugger-would-receive (function)
  "Call FUNCTION; if it enters the debugger, leave at once and return the condition. An error
must not be handled on the way, so call this where no handler is in force."
  (block debugger
    (let (#+sbcl (sb-ext:*invoke-debugger-hook* nil)
          (*debugger-hook* (lambda (condition hook)
                             (declare (ignore hook))
                             (return-from debugger condition))))
      (funcall function)
      :no-debugger)))

(deftest test-21-debugger-hook
  (let ((condition (debugger-would-receive
                    (lambda () (invoke-debugger (make-condition 'simple-error
                                                                :format-control "halt"))))))
    (check (typep condition 'simple-error)))
  (check (eq (debugger-would-receive (lambda () 1)) :no-debugger)))
#+sbcl
(progn
  (defun frame-names ()
    (mapcar (lambda (frame) (if (consp frame) (first frame) frame))
            (sb-debug:list-backtrace :count 8)))

  (defun calls-in-tail-position ()
    (declare (optimize (debug 1)))
    (frame-names))

  (defun calls-and-then-returns ()
    (declare (optimize (debug 1)))
    (let ((names (calls-in-tail-position)))
      (values names)))
  (declaim (notinline frame-names calls-in-tail-position calls-and-then-returns))

  (deftest test-21-missing-frames
    (let ((names (calls-and-then-returns)))
      (check (member 'calls-and-then-returns names))
      (check (not (member 'calls-in-tail-position names))))))
(defvar *sink* nil "Where measured results go, so that they are used.")

(defun measure (thunk &key (trials 5) (clock #'get-internal-real-time))
  "Call THUNK TRIALS times. Returns the shortest and the longest duration, in CLOCK's units."
  (let ((durations (loop repeat trials
                         collect (let ((start (funcall clock)))
                                   (setf *sink* (funcall thunk))
                                   (- (funcall clock) start)))))
    (values (reduce #'min durations) (reduce #'max durations))))

#+sbcl
(defun bytes-consed-by (thunk)
  "Approximate bytes allocated while THUNK runs (SBCL-specific; coarse for small amounts)."
  (let ((before (sb-ext:get-bytes-consed)))
    (setf *sink* (funcall thunk))
    (- (sb-ext:get-bytes-consed) before)))

(deftest test-21-measure
  (let ((ticks (list 0 7 10 13 20 29))
        (calls 0))
    ;; the three durations are 7, 3 and 9
    (multiple-value-bind (best worst)
        (measure (lambda () (incf calls)) :trials 3 :clock (lambda () (pop ticks)))
      (check (eql best 3))
      (check (eql worst 9))
      (check (eql calls 3))
      (check (eql *sink* 3))))
  #+sbcl
  (progn
    (check (> (bytes-consed-by (lambda () (make-list 100000))) 1500000))
    ;; a difference, not a running total
    (check (< (bytes-consed-by (lambda () nil)) 1000000))))
