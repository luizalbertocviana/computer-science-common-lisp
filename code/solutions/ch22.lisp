(in-package :cs)

;; 22.1
(defun direct-dependents (graph name)
  (loop for (file . dependencies) in graph
        when (member name dependencies :test #'equal) collect file))

(deftest test-solution-22-1
  (let ((graph '(("a") ("b" "a") ("c" "b") ("d" "a" "c"))))
    (check (equal (direct-dependents graph "a") '("b" "d")))
    (check (equal (direct-dependents graph "c") '("d")))
    (check (null (direct-dependents graph "d")))))
;; 22.2
(defun serial-graph (names)
  (loop for name in names
        for i from 0
        collect (cons name (subseq names 0 i))))

(deftest test-solution-22-2
  (let ((graph (serial-graph '("a" "b" "c" "d"))))
    (check (equal (third graph) '("c" "a" "b")))
    (check (equal (affected-components graph "b") '("b" "c" "d")))
    (check (equal (affected-components graph "a") '("a" "b" "c" "d")))))
;; 22.3
(defun find-cycle (graph)
  (let ((done '()))
    (labels ((visit (name path)
               (cond ((member name path :test #'equal)
                      (let ((from (position name (reverse path) :test #'equal)))
                        (return-from find-cycle (subseq (reverse path) from))))
                     ((member name done :test #'equal) nil)
                     (t (dolist (next (rest (assoc name graph :test #'equal)))
                          (visit next (cons name path)))
                        (push name done)))))
      (dolist (entry graph nil)
        (visit (first entry) '())))))

(deftest test-solution-22-3
  (check (null (find-cycle '(("a") ("b" "a") ("c" "a" "b")))))
  (check (equal (find-cycle '(("x" "a") ("a" "b") ("b" "c") ("c" "a"))) '("a" "b" "c")))
  (check (equal (find-cycle '(("a" "a"))) '("a")))
  ;; agreement with dependency-order on random graphs that may have cycles
  (check (for-all ((graph (lambda (rng)
                            (loop for i below 4
                                  collect (cons i (loop for j below 4
                                                        when (< (random-below rng 5) 1)
                                                          collect j))))))
           (eq (not (find-cycle graph))
               (eq (condition-signaled 'dependency-cycle
                                       (lambda () (dependency-order graph)))
                   :none)))))
;; 22.4
(defun build-levels (graph)
  (let ((levels (make-hash-table :test 'equal))
        (top -1))
    (dolist (name (dependency-order graph))
      (let ((level (1+ (reduce #'max (rest (assoc name graph :test #'equal))
                               :key (lambda (d) (gethash d levels))
                               :initial-value -1))))
        (setf (gethash name levels) level
              top (max top level))))
    (loop for level from 0 to top
          collect (loop for (name) in graph
                        when (= (gethash name levels) level) collect name))))

(deftest test-solution-22-4
  (check (equal (build-levels '(("u" "m") ("o" "p") ("m" "p") ("p")))
                '(("p") ("o" "m") ("u"))))
  (check (equal (build-levels '(("a") ("b" "a") ("c" "a" "b"))) '(("a") ("b") ("c"))))
  (check (null (build-levels '()))))
;; 22.5
(defun all-dependencies (graph name)
  "Everything NAME depends on, directly or indirectly (GRAPH without cycles)."
  (let ((direct (rest (assoc name graph :test #'equal))))
    (remove-duplicates
     (append direct (loop for d in direct append (all-dependencies graph d)))
     :test #'equal)))

(defun redundant-arrows (graph)
  (loop for (name . direct) in graph
        append (loop for d in direct
                     when (some (lambda (other)
                                  (member d (all-dependencies graph other) :test #'equal))
                                direct)
                       collect (list name d))))

(deftest test-solution-22-5
  (check (equal (redundant-arrows '(("p") ("m" "p") ("u" "p" "m"))) '(("u" "p"))))
  (check (null (redundant-arrows '(("p") ("m" "p") ("u" "m")))))
  (check (for-all ((graph (gen-dependency-graph :size 5)))
           (let* ((redundant (redundant-arrows graph))
                  (reduced (loop for (name . direct) in graph
                                 collect (cons name (remove-if
                                                     (lambda (d)
                                                       (member (list name d) redundant :test #'equal))
                                                     direct)))))
             (loop for (name) in graph
                   always (null (set-exclusive-or (affected-components graph name)
                                                  (affected-components reduced name)
                                                  :test #'equal)))))))
;; 22.6
(defun undeclared-uses (graph uses)
  "USES is a list of (file referred-file...). Returns (file missing...) for each problem."
  (loop for (file . referred) in uses
        for missing = (remove-if (lambda (r)
                                   (or (equal r file)
                                       (member r (all-dependencies graph file) :test #'equal)))
                                 referred)
        when missing collect (cons file missing)))

(deftest test-solution-22-6
  (let ((graph '(("p") ("m" "p") ("u" "m") ("o"))))
    (check (null (undeclared-uses graph '(("u" "m" "p" "u") ("m" "p")))))
    (check (equal (undeclared-uses graph '(("o" "m") ("u" "o" "m"))) '(("o" "m") ("u" "o"))))))
;; 22.7
(defun stale-components (graph source-times output-times)
  "The files a date-comparing tool rebuilds. The times are association lists."
  (let ((result '()))
    (dolist (name (dependency-order graph) (nreverse result))
      (when (or (> (cdr (assoc name source-times :test #'equal))
                   (cdr (assoc name output-times :test #'equal)))
                (intersection (rest (assoc name graph :test #'equal)) result :test #'equal))
        (push name result)))))

(deftest test-solution-22-7
  (let ((declared '(("mac") ("use" "mac")))
        (undeclared '(("mac") ("use")))
        (outputs '(("mac" . 100) ("use" . 100))))
    (flet ((rebuilt (graph mac-time)
             (stale-components graph (list (cons "mac" mac-time) (cons "use" 50)) outputs)))
      (check (equal (rebuilt declared 110) '("mac" "use")))
      (check (equal (rebuilt undeclared 110) '("mac")))      ; use is stale
      (check (null (rebuilt declared 100)))                  ; same second
      (check (null (rebuilt declared 0))))))                 ; older copy
;; 22.8
(defun manifest-problems (manifest existing)
  (list :twice (remove-duplicates
                (loop for (file . later) on manifest
                      when (member file later :test #'string=) collect file)
                :test #'string=)
        :missing (remove-if (lambda (f) (member f existing :test #'string=))
                            (remove-duplicates manifest :test #'string=))
        :unlisted (remove-if (lambda (f) (member f manifest :test #'string=)) existing)))

(deftest test-solution-22-8
  (check (equal (manifest-problems '("a" "b" "a" "a" "c") '("a" "c" "d"))
                '(:twice ("a") :missing ("b") :unlisted ("d"))))
  (check (equal (manifest-problems '("a") '("a")) '(:twice nil :missing nil :unlisted nil)))
  (check (equal (getf (manifest-problems '("z" "z") '()) :missing) '("z"))))
