(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (define-condition invalid-proof (error)
    ((line :initarg :line :reader invalid-proof-line)
     (reason :initarg :reason :reader invalid-proof-reason))
    (:report (lambda (condition stream)
               (format stream "Invalid proof at line ~S: ~A"
                       (invalid-proof-line condition)
                       (invalid-proof-reason condition)))))

  (defun proof-fail (line control &rest arguments)
    (error 'invalid-proof :line line :reason (apply #'format nil control arguments)))

  (defparameter *proof-rules*
    '(premise assume and-intro and-elim-left and-elim-right or-intro-left or-intro-right
      or-elim implies-intro implies-elim not-intro not-elim ex-falso double-negation
      iff-intro iff-elim-left iff-elim-right)
    "Every rule name the checker understands.")

  (defun verify-proof (premises conclusion lines)
    "Return T if LINES prove PREMISES |- CONCLUSION; otherwise signal INVALID-PROOF.
Each line is (ID FORMULA RULE . REFERENCES)."
    (when (null lines) (proof-fail nil "empty proof"))
    (let ((table '())            ; entries (id formula . dependency-ids)
          (assumptions '())      ; ids of ASSUME lines
          (premise-ids '()))
      (labels ((entry (line ref)
                 (or (assoc ref table :test #'equal)
                     (proof-fail line "~S is not an earlier line" ref)))
               (formula-of (line ref) (second (entry line ref)))
               (deps-of (line ref) (cddr (entry line ref)))
               (need (line ok control &rest arguments)
                 (unless ok (apply #'proof-fail line control arguments)))
               (shape (line formula head arity)
                 (need line (and (consp formula) (eq (first formula) head)
                                 (= (length formula) (1+ arity)))
                       "expected (~(~A~) ...) with ~D arguments, found ~S"
                       head arity formula))
               (discharge (line deps ref)
                 (need line (member ref assumptions :test #'equal)
                       "line ~S is not an assumption, so it cannot be discharged" ref)
                 (remove ref deps :test #'equal))
               (merge-deps (&rest sets)
                 (reduce (lambda (a b) (union a b :test #'equal)) sets :initial-value '())))
        (dolist (item lines)
          (destructuring-bind (id formula rule &rest refs) item
            (need id (not (assoc id table :test #'equal)) "duplicate line number")
            (flet ((arity (n)
                     (need id (= (length refs) n)
                           "rule ~A takes ~D references, got ~D" rule n (length refs)))
                   (ref (n) (nth n refs)))
              (let ((deps
                      (case rule
                        (premise
                         (arity 0)
                         (need id (member formula premises :test #'equal)
                               "~S is not a listed premise" formula)
                         (push id premise-ids)
                         (list id))
                        (assume
                         (arity 0)
                         (push id assumptions)
                         (list id))
                        (and-intro
                         (arity 2)
                         (need id (equal formula `(and ,(formula-of id (ref 0))
                                                       ,(formula-of id (ref 1))))
                               "conclusion is not the conjunction of the cited lines")
                         (merge-deps (deps-of id (ref 0)) (deps-of id (ref 1))))
                        ((and-elim-left and-elim-right)
                         (arity 1)
                         (let ((source (formula-of id (ref 0))))
                           (shape id source 'and 2)
                           (need id (equal formula (if (eq rule 'and-elim-left)
                                                       (second source)
                                                       (third source)))
                                 "~S is not a conjunct of ~S" formula source))
                         (deps-of id (ref 0)))
                        ((or-intro-left or-intro-right)
                         (arity 1)
                         (shape id formula 'or 2)
                         (need id (equal (formula-of id (ref 0))
                                         (if (eq rule 'or-intro-left)
                                             (second formula)
                                             (third formula)))
                               "the cited line is not the ~(~A~) disjunct of ~S"
                               (if (eq rule 'or-intro-left) "left" "right") formula)
                         (deps-of id (ref 0)))
                        (or-elim
                         (arity 5)
                         (destructuring-bind (i j k l m) refs
                           (let ((disjunction (formula-of id i)))
                             (shape id disjunction 'or 2)
                             (need id (equal (formula-of id j) (second disjunction))
                                   "line ~S must assume ~S" j (second disjunction))
                             (need id (equal (formula-of id l) (third disjunction))
                                   "line ~S must assume ~S" l (third disjunction))
                             (need id (and (equal (formula-of id k) formula)
                                           (equal (formula-of id m) formula))
                                   "both branches must conclude ~S" formula)
                             (merge-deps (deps-of id i)
                                         (discharge id (deps-of id k) j)
                                         (discharge id (deps-of id m) l)))))
                        (implies-intro
                         (arity 2)
                         (need id (equal formula `(implies ,(formula-of id (ref 0))
                                                           ,(formula-of id (ref 1))))
                               "conclusion is not (implies <assumption> <consequence>)")
                         (discharge id (deps-of id (ref 1)) (ref 0)))
                        (implies-elim
                         (arity 2)
                         (let ((implication (formula-of id (ref 0))))
                           (shape id implication 'implies 2)
                           (need id (equal (second implication) (formula-of id (ref 1)))
                                 "the second cited line is not the antecedent ~S"
                                 (second implication))
                           (need id (equal formula (third implication))
                                 "~S is not the consequent ~S" formula (third implication)))
                         (merge-deps (deps-of id (ref 0)) (deps-of id (ref 1))))
                        (not-intro
                         (arity 2)
                         (need id (null (formula-of id (ref 1)))
                               "the second cited line must be falsity (NIL)")
                         (need id (equal formula `(not ,(formula-of id (ref 0))))
                               "conclusion is not the negation of the assumption")
                         (discharge id (deps-of id (ref 1)) (ref 0)))
                        (not-elim
                         (arity 2)
                         (need id (null formula) "not-elim concludes falsity (NIL)")
                         (need id (equal (formula-of id (ref 1))
                                         `(not ,(formula-of id (ref 0))))
                               "the second cited line is not the negation of the first")
                         (merge-deps (deps-of id (ref 0)) (deps-of id (ref 1))))
                        (ex-falso
                         (arity 1)
                         (need id (null (formula-of id (ref 0))) "the cited line is not falsity")
                         (deps-of id (ref 0)))
                        (double-negation
                         (arity 1)
                         (let ((source (formula-of id (ref 0))))
                           (shape id source 'not 1)
                           (shape id (second source) 'not 1)
                           (need id (equal formula (second (second source)))
                                 "~S is not the double negation of the cited line" formula))
                         (deps-of id (ref 0)))
                        (iff-intro
                         (arity 2)
                         (let ((forward (formula-of id (ref 0)))
                               (backward (formula-of id (ref 1))))
                           (shape id forward 'implies 2)
                           (shape id backward 'implies 2)
                           (need id (and (equal (second forward) (third backward))
                                         (equal (third forward) (second backward))
                                         (equal formula `(iff ,(second forward) ,(third forward))))
                                 "the cited implications do not give ~S" formula))
                         (merge-deps (deps-of id (ref 0)) (deps-of id (ref 1))))
                        ((iff-elim-left iff-elim-right)
                         (arity 1)
                         (let ((source (formula-of id (ref 0))))
                           (shape id source 'iff 2)
                           (need id (equal formula
                                           (if (eq rule 'iff-elim-left)
                                               `(implies ,(second source) ,(third source))
                                               `(implies ,(third source) ,(second source))))
                                 "wrong direction of the biconditional"))
                         (deps-of id (ref 0)))
                        (t (proof-fail id "unknown rule ~S" rule)))))
                (push (cons id (cons formula deps)) table)))))
        (let* ((last-entry (first table))
               (id (first last-entry)))
          (need id (equal (second last-entry) conclusion)
                "the last line is ~S, not the conclusion ~S" (second last-entry) conclusion)
          (let ((stray (set-difference (cddr last-entry) premise-ids :test #'equal)))
            (need id (null stray)
                  "the conclusion depends on undischarged assumption(s) ~S" stray))
          t)))))

(defun entails-p (premises conclusion)
  "Semantic entailment, by Chapter 2's truth tables."
  (tautology-p `(implies (and ,@premises) ,conclusion)))
(defmacro defproof (name (&rest premises) conclusion &body lines)
  "Define NAME as the proof data (:premises :conclusion :lines), after VERIFY-PROOF
succeeds. An invalid proof is an error at macroexpansion; the IGNORE-PROOF restart
skips it and defines nothing."
  (restart-case
      (progn
        (verify-proof premises conclusion lines)
        `(defparameter ,name '(:premises ,premises :conclusion ,conclusion :lines ,lines)))
    (ignore-proof () nil)))

;; ---- direct proofs and chains of modus ponens ----
(defproof proof-modus-ponens-chain ((implies p q) (implies q r) p) r
  (1 (implies p q) premise)
  (2 (implies q r) premise)
  (3 p premise)
  (4 q implies-elim 1 3)
  (5 r implies-elim 2 4))

(defproof proof-hypothetical-syllogism ((implies p q) (implies q r)) (implies p r)
  (1 (implies p q) premise)
  (2 (implies q r) premise)
  (3 p assume)
  (4 q implies-elim 1 3)
  (5 r implies-elim 2 4)
  (6 (implies p r) implies-intro 3 5))

(defproof proof-identity () (implies p p)
  (1 p assume)
  (2 (implies p p) implies-intro 1 1))

(defproof proof-and-commutes ((and p q)) (and q p)
  (1 (and p q) premise)
  (2 p and-elim-left 1)
  (3 q and-elim-right 1)
  (4 (and q p) and-intro 3 2))

;; ---- contrapositive ----
(defproof proof-contrapositive ((implies p q)) (implies (not q) (not p))
  (1 (implies p q) premise)
  (2 (not q) assume)
  (3 p assume)
  (4 q implies-elim 1 3)
  (5 nil not-elim 4 2)
  (6 (not p) not-intro 3 5)
  (7 (implies (not q) (not p)) implies-intro 2 6))

;; ---- cases ----
(defproof proof-by-cases ((or p q) (implies p r) (implies q r)) r
  (1 (or p q) premise)
  (2 (implies p r) premise)
  (3 (implies q r) premise)
  (4 p assume)
  (5 r implies-elim 2 4)
  (6 q assume)
  (7 r implies-elim 3 6)
  (8 r or-elim 1 4 5 6 7))

;; ---- contradiction: the law of the excluded middle ----
(defproof proof-excluded-middle () (or p (not p))
  (1 (not (or p (not p))) assume)
  (2 p assume)
  (3 (or p (not p)) or-intro-left 2)
  (4 nil not-elim 3 1)
  (5 (not p) not-intro 2 4)
  (6 (or p (not p)) or-intro-right 5)
  (7 nil not-elim 6 1)
  (8 (not (not (or p (not p)))) not-intro 1 7)
  (9 (or p (not p)) double-negation 8))

(defproof proof-de-morgan ((not (or p q))) (and (not p) (not q))
  (1 (not (or p q)) premise)
  (2 p assume)
  (3 (or p q) or-intro-left 2)
  (4 nil not-elim 3 1)
  (5 (not p) not-intro 2 4)
  (6 q assume)
  (7 (or p q) or-intro-right 6)
  (8 nil not-elim 7 1)
  (9 (not q) not-intro 6 8)
  (10 (and (not p) (not q)) and-intro 5 9))

(defproof proof-explosion (p (not p)) q
  (1 p premise)
  (2 (not p) premise)
  (3 nil not-elim 1 2)
  (4 q ex-falso 3))

(defproof proof-double-negation-intro (p) (not (not p))
  (1 p premise)
  (2 (not p) assume)
  (3 nil not-elim 1 2)
  (4 (not (not p)) not-intro 2 3))

(defproof proof-iff ((implies p q) (implies q p)) (iff p q)
  (1 (implies p q) premise)
  (2 (implies q p) premise)
  (3 (iff p q) iff-intro 1 2))

(defproof proof-weakening (p) (implies q p)
  (1 p premise)
  (2 q assume)
  (3 (implies q p) implies-intro 2 1))

(defparameter *sample-proofs*
  (list proof-modus-ponens-chain proof-hypothetical-syllogism proof-identity
        proof-and-commutes proof-contrapositive proof-by-cases proof-excluded-middle
        proof-de-morgan proof-explosion proof-double-negation-intro proof-iff
        proof-weakening))
(defun proof-outcome (premises conclusion lines)
  "(:valid) or (:invalid line-number) for a proof attempt."
  (handler-case (progn (verify-proof premises conclusion lines) '(:valid))
    (invalid-proof (condition) (list :invalid (invalid-proof-line condition)))))

(deftest test-accepted-proofs
  (check (= (length *sample-proofs*) 12))
  (dolist (proof *sample-proofs*)
    (check (equal (proof-outcome (getf proof :premises) (getf proof :conclusion)
                                 (getf proof :lines))
                  '(:valid))))
  ;; Soundness, end to end: every proved sequent is semantically valid (Chapter 2).
  (dolist (proof *sample-proofs*)
    (check (entails-p (getf proof :premises) (getf proof :conclusion))))
  (check (equal (getf proof-excluded-middle :conclusion) '(or p (not p)))))

(deftest test-rejected-proofs
  ;; the number is the line the checker blames
  (check (equal (proof-outcome '() 'q '((1 q assume))) '(:invalid 1)))             ; undischarged
  (check (equal (proof-outcome '((implies p q) q) 'p
                               '((1 (implies p q) premise) (2 q premise)
                                 (3 p implies-elim 1 2)))
                '(:invalid 3)))                                                    ; affirming the consequent
  (check (equal (proof-outcome '() 'p '((1 p implies-elim 2 3))) '(:invalid 1)))   ; not earlier lines
  (check (equal (proof-outcome '(p) '(implies p p)
                               '((1 p premise) (2 (implies p p) implies-intro 1 1)))
                '(:invalid 2)))                                                    ; discharging a premise
  (check (equal (proof-outcome '() 'p '((1 p magic))) '(:invalid 1)))              ; unknown rule
  (check (equal (proof-outcome '(p) 'p '((1 p premise) (1 p premise))) '(:invalid 1))) ; duplicate id
  (check (equal (proof-outcome '() 'p '((1 p premise))) '(:invalid 1)))            ; not a listed premise
  (check (equal (proof-outcome '(p) 'q '((1 p premise))) '(:invalid 1)))           ; wrong conclusion
  (check (equal (proof-outcome '(p) 'p '((1 p premise 7))) '(:invalid 1)))         ; wrong arity
  (check (equal (proof-outcome '(p) 'p '()) '(:invalid nil)))                      ; empty
  ;; or-elim whose branches conclude different things:
  (check (equal (proof-outcome '((or p q)) 'r
                               '((1 (or p q) premise) (2 p assume) (3 r assume)
                                 (4 q assume) (5 r assume)
                                 (6 r or-elim 1 2 3 4 5)))
                '(:invalid 6)))                                                    ; r was ASSUMED, not derived from p
  ;; a wrong direction of a biconditional:
  (check (equal (proof-outcome '((iff p q)) '(implies q q)
                               '((1 (iff p q) premise) (2 (implies q q) iff-elim-left 1)))
                '(:invalid 2))))

(deftest test-every-side-condition-is-tested
  ;; One rejection per side condition. Fuzzing alone cannot find these: a wrong citation
  ;; that leaves the *claim* semantically true is invisible to a soundness check on claims.
  (flet ((rejects-at (premises conclusion lines line)
           (equal (proof-outcome premises conclusion lines) (list :invalid line))))
    ;; and-intro: not the conjunction of the cited lines
    (check (rejects-at '(p q) '(and q p)
                       '((1 p premise) (2 q premise) (3 (and q p) and-intro 1 2)) 3))
    ;; and-elim: not a conjunct; and: source is not a conjunction
    (check (rejects-at '((and p q)) 'r '((1 (and p q) premise) (2 r and-elim-left 1)) 2))
    (check (rejects-at '(p) 'p '((1 p premise) (2 p and-elim-left 1)) 2))
    (check (rejects-at '((and p q)) 'q '((1 (and p q) premise) (2 q and-elim-left 1)) 2))
    ;; or-intro: the cited line is not the claimed disjunct
    (check (rejects-at '(p) '(or q r) '((1 p premise) (2 (or q r) or-intro-left 1)) 2))
    (check (rejects-at '(p) '(or p q) '((1 p premise) (2 (or p q) or-intro-right 1)) 2))
    ;; or-elim: the first branch assumes the wrong disjunct
    (check (rejects-at '((or p q) (implies q r)) 'r
                       '((1 (or p q) premise) (2 (implies q r) premise)
                         (3 q assume) (4 r implies-elim 2 3)
                         (5 q assume) (6 r implies-elim 2 5)
                         (7 r or-elim 1 3 4 5 6))
                       7))
    ;; or-elim: the second branch assumes the wrong disjunct
    (check (rejects-at '((or p q) (implies p r)) 'r
                       '((1 (or p q) premise) (2 (implies p r) premise)
                         (3 p assume) (4 r implies-elim 2 3)
                         (5 p assume) (6 r implies-elim 2 5)
                         (7 r or-elim 1 3 4 5 6))
                       7))
    ;; implies-intro: the conclusion is not (implies assumption consequence)
    (check (rejects-at '() '(implies q p)
                       '((1 p assume) (2 (implies q p) implies-intro 1 1)) 2))
    ;; implies-elim: wrong antecedent; and: not an implication
    (check (rejects-at '((implies p q) r) 'q
                       '((1 (implies p q) premise) (2 r premise) (3 q implies-elim 1 2)) 3))
    (check (rejects-at '(p) 'p '((1 p premise) (2 p implies-elim 1 1)) 2))
    ;; not-intro: second line is not falsity; conclusion is not the negated assumption
    (check (rejects-at '(q) '(not p)
                       '((1 q premise) (2 p assume) (3 (not p) not-intro 2 1)) 3))
    (check (rejects-at '(p (not p)) '(not p)
                       '((1 p premise) (2 (not p) premise) (3 nil not-elim 1 2)
                         (4 q assume) (5 (not p) not-intro 4 3))
                       5))
    ;; not-elim: second line is not the negation of the first; conclusion is not falsity
    (check (rejects-at '(p q) nil '((1 p premise) (2 q premise) (3 nil not-elim 1 2)) 3))
    (check (rejects-at '(p (not p)) 'q
                       '((1 p premise) (2 (not p) premise) (3 q not-elim 1 2)) 3))
    ;; ex-falso: the cited line is not falsity
    (check (rejects-at '(p) 'q '((1 p premise) (2 q ex-falso 1)) 2))
    ;; double-negation: wrong shape; wrong result
    (check (rejects-at '((not p)) 'p '((1 (not p) premise) (2 p double-negation 1)) 2))
    (check (rejects-at '((not (not p))) 'q
                       '((1 (not (not p)) premise) (2 q double-negation 1)) 2))
    ;; iff-intro: the implications do not match up
    (check (rejects-at '((implies p q) (implies q r)) '(iff p q)
                       '((1 (implies p q) premise) (2 (implies q r) premise)
                         (3 (iff p q) iff-intro 1 2))
                       3))
    ;; iff-elim-right: wrong direction
    (check (rejects-at '((iff p q)) '(implies p q)
                       '((1 (iff p q) premise) (2 (implies p q) iff-elim-right 1)) 2))))

(deftest test-defproof-macro
  (check (equal (getf proof-iff :conclusion) '(iff p q)))
  (check (= (length (getf proof-excluded-middle :lines)) 9))
  ;; An invalid proof cannot even be defined:
  (check (handler-case
             (progn (macroexpand-1 '(defproof bad (p) q (1 p premise) (2 q implies-elim 1 1)))
                    nil)
           (invalid-proof (condition) (eql (invalid-proof-line condition) 2))))
  ;; The restart lets a caller skip the broken proof; nothing is defined:
  (check (null (handler-bind ((invalid-proof (lambda (condition)
                                               (declare (ignore condition))
                                               (invoke-restart 'ignore-proof))))
                 (macroexpand-1 '(defproof bad2 (p) q (1 p premise) (2 q implies-elim 1 1)))))))
(deftest test-rule-schemas-are-sound
  (flet ((sound (premises conclusion) (entails-p premises conclusion)))
    (check (sound '(p q) '(and p q)))                               ; and-intro
    (check (sound '((and p q)) 'p))                                 ; and-elim-left
    (check (sound '((and p q)) 'q))                                 ; and-elim-right
    (check (sound '(p) '(or p q)))                                  ; or-intro-left
    (check (sound '(q) '(or p q)))                                  ; or-intro-right
    (check (sound '((or p q) (implies p r) (implies q r)) 'r))      ; or-elim
    (check (sound '(q) '(implies p q)))                             ; implies-intro, vacuous
    (check (sound '((implies p q) p) 'q))                           ; implies-elim
    (check (sound '((implies p nil)) '(not p)))                     ; not-intro
    (check (sound '(p (not p)) nil))                                ; not-elim
    (check (sound '(nil) 'q))                                       ; ex-falso
    (check (sound '((not (not p))) 'p))                             ; double-negation
    (check (sound '((implies p q) (implies q p)) '(iff p q)))       ; iff-intro
    (check (sound '((iff p q)) '(implies p q)))                     ; iff-elim-left
    (check (sound '((iff p q)) '(implies q p)))                     ; iff-elim-right
    ;; and the classic fallacies are NOT sound:
    (check (not (sound '((implies p q) q) 'p)))                     ; affirming the consequent
    (check (not (sound '((implies p q) (not p)) '(not q))))         ; denying the antecedent
    (check (not (sound '((or p q)) 'p)))))
(defun mutate-once (lines rng pool)
  (let* ((copy (copy-tree lines))
         (n (length copy))
         (index (random-below rng n))
         (line (nth index copy)))
    (case (random-below rng 4)
      (0 (setf (third line) (nth (random-below rng (length *proof-rules*)) *proof-rules*)))
      (1 (when (cdddr line)
           (setf (nth (+ 3 (random-below rng (length (cdddr line)))) line)
                 (1+ (random-below rng n)))))
      (2 (setf (second line) (nth (random-below rng (length pool)) pool)))
      (t (rotatef (nth index copy) (nth (random-below rng n) copy))))
    copy))

(defun mutate-proof (lines rng pool)
  "A copy of LINES with one random corruption that really changes it (a mutation of a
line with no citations, or a swap of a line with itself, would be a no-op, so retry)."
  (loop repeat 50
        for copy = (mutate-once lines rng pool)
        unless (equal copy lines) do (return copy)
        finally (return (mutate-once lines rng pool))))

(defun fuzz-proof-soundness (proofs trials-per-proof seed)
  "Returns (values accepted rejected unsound-claims). Every mutant differs from its
original proof."
  (let ((rng (make-rng seed))
        (pool (cons nil (formulas-of-depth 1 '(p q r))))
        (accepted 0) (rejected 0) (unsound '()))
    (dolist (proof proofs)
      (let ((premises (getf proof :premises)))
        (dotimes (trial trials-per-proof)
          (declare (ignorable trial))
          (let* ((lines (mutate-proof (getf proof :lines) rng pool))
                 (conclusion (second (car (last lines)))))
            (if (handler-case (progn (verify-proof premises conclusion lines) t)
                  (invalid-proof () nil))
                (progn (incf accepted)
                       (unless (entails-p premises conclusion)
                         (push (list premises conclusion lines) unsound)))
                (incf rejected))))))
    (values accepted rejected unsound)))

(deftest test-checker-soundness-under-mutation
  (multiple-value-bind (accepted rejected unsound)
      (fuzz-proof-soundness *sample-proofs* 400 424242)
    (check (= (+ accepted rejected) (* 12 400)))
    (check (null unsound))                  ; never accept an invalid claim
    (check (plusp accepted))                ; some mutants survive: see the note below
    (check (> rejected (* 9 accepted)))))   ; and the great majority are caught
(defun holds-for-all-residues-p (modulus predicate)
  "Proof by cases over residues: PREDICATE must depend only on the residue.
Because every integer is congruent to exactly one residue, checking 0..MODULUS-1
covers ALL integers, so this finite check is a proof."
  (every predicate (loop for r below modulus collect r)))

(defun count-domino-tilings (rows columns &optional removed)
  "The number of ways to tile a ROWS x COLUMNS board, minus the cells in REMOVED
(a list of (row column)), with 1x2 dominoes. Backtracking on the first free cell."
  (let ((free (make-array (list rows columns) :initial-element t)))
    (dolist (cell removed) (setf (aref free (first cell) (second cell)) nil))
    (labels ((first-free ()
               (dotimes (r rows nil)
                 (dotimes (c columns)
                   (when (aref free r c) (return-from first-free (list r c))))))
             (place (r c)
               (setf (aref free r c) nil)
               (prog1 (tilings) (setf (aref free r c) t)))
             (tilings ()
               (let ((cell (first-free)))
                 (if (null cell)
                     1
                     (destructuring-bind (r c) cell
                       (setf (aref free r c) nil)
                       (prog1
                           (+ (if (and (< (1+ c) columns) (aref free r (1+ c)))
                                  (place r (1+ c))
                                  0)
                              (if (and (< (1+ r) rows) (aref free (1+ r) c))
                                  (place (1+ r) c)
                                  0))
                         (setf (aref free r c) t)))))))
      (tilings))))

(defun color-imbalance (rows columns &optional removed)
  "Black cells minus white cells of the (mutilated) board, chessboard coloring."
  (let ((balance 0))
    (dotimes (r rows balance)
      (dotimes (c columns)
        (unless (member (list r c) removed :test #'equal)
          (incf balance (if (evenp (+ r c)) 1 -1)))))))

(deftest test-proof-techniques
  ;; C. cases: squares mod 4 are 0 or 1; x^2 + y^2 is never 3 mod 4. Both are proofs.
  (check (holds-for-all-residues-p 4 (lambda (r) (member (mod (* r r) 4) '(0 1)))))
  (check (holds-for-all-residues-p
          4 (lambda (a) (holds-for-all-residues-p
                         4 (lambda (b) (/= 3 (mod (+ (* a a) (* b b)) 4)))))))
  ;; ... and a sanity check of the premise "depends only on the residue", on big integers
  ;; including negative ones:
  (check (for-all ((x (gen-integer -100000 100000)))
           (and (= (mod (* x x) 4) (mod (* (mod x 4) (mod x 4)) 4))
                (member (mod (* x x) 4) '(0 1)))))
  ;; A. contrapositive: the algebra (2k+1)^2 = 2(2k^2 + 2k) + 1, and the statement itself.
  (check (for-all ((k (gen-integer -1000 1000)))
           (= (expt (1+ (* 2 k)) 2) (1+ (* 2 (+ (* 2 k k) (* 2 k)))))))
  (check (for-all ((n (gen-integer -1000 1000)))
           (or (oddp n) (evenp (* n n)))))
  ;; B. A finite search is NOT the proof of irrationality, only an illustration: no solution
  ;; of p^2 = 2 q^2 with 0 < q <= 3000. The proof by contradiction covers every q.
  (check (loop for q from 1 to 3000
               never (let ((p2 (* 2 q q))) (= (* (isqrt p2) (isqrt p2)) p2))))
  ;; Pigeonhole: among any 5 integers, two are congruent mod 4.
  (check (for-all ((xs (lambda (rng) (loop repeat 5 collect (funcall (gen-integer -1000 1000) rng)))))
           (let ((residues (mapcar (lambda (x) (mod x 4)) xs)))
             (< (length (remove-duplicates residues)) 5)))))

(deftest test-the-coloring-invariant
  ;; Known counts of domino tilings of full boards: 2x1 -> 1, 2x5 -> 8 (Fibonacci), 4x4 -> 36, 6x6 -> 6728
  (check (= (count-domino-tilings 2 1) 1))
  (check (= (count-domino-tilings 2 5) 8))
  (check (= (count-domino-tilings 4 4) 36))
  (check (= (count-domino-tilings 6 6) 6728))
  (check (= (count-domino-tilings 3 3) 0))                      ; odd number of cells
  ;; D. Mutilated boards: opposite corners are the same color ...
  (let ((corners4 '((0 0) (3 3))) (corners6 '((0 0) (5 5))))
    (check (= (color-imbalance 4 4 corners4) -2))
    (check (= (color-imbalance 6 6 corners6) -2))
    ;; ... so the invariant says 0 tilings, and counting agrees:
    (check (= (count-domino-tilings 4 4 corners4) 0))
    (check (= (count-domino-tilings 6 6 corners6) 0)))
  ;; The invariant is a SUFFICIENT condition for impossibility, never a promise of tilings:
  ;; for every pair of removed cells on a 4x4 board, imbalance /= 0 implies zero tilings.
  (let ((cells (loop for r below 4 append (loop for c below 4 collect (list r c)))))
    (check (every (lambda (a)
                    (every (lambda (b)
                             (let ((removed (list a b)))
                               (or (equal a b)
                                   (zerop (color-imbalance 4 4 removed))
                                   (zerop (count-domino-tilings 4 4 removed)))))
                           cells))
                  cells))))
