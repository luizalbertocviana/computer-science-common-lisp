# The Complete Computer Science Book in Common Lisp

### Computation as the Transformation of Programs: Functions, Closures, and Macros as a Way to Understand How Computers Work

> *A computer scientist studies what can be computed, how cheaply, and how to say it clearly. Lisp is the one language in which the last of those questions can be answered in the language itself.*

**Status:** Installment 8 of the long-term project (Phase 1 architecture complete; Phase 2 in progress). Chapters written so far: **1 to 11** (Part I complete; Part II begun). See [PROGRESS.md](PROGRESS.md) and [TABLE_OF_CONTENTS.md](TABLE_OF_CONTENTS.md).

---

# Preface: How This Book Works

## The thesis

Most computer science textbooks pick a language and then treat it as a notation for algorithms. This book picks Common Lisp for the opposite reason: it lets a program treat *programs as data*, so that the central objects of computer science (algorithms, machines, languages, proofs, queries, protocols) can be written, inspected, transformed, and compiled by ordinary code.

Three mechanisms recur in every part:

```text
  functions ──►  abstract over COMPUTATION   (they run when the program runs)
  closures  ──►  abstract over STATE         (they remember where they were made)
  macros    ──►  abstract over SYNTAX        (they run when the program is compiled)
```

Every chapter ends with a **Macro Verdict**: a short table that says where a macro earned its keep, where it was a thin wrapper over a function, and where *no macro was warranted*. The best macro is often no macro. Learning to say so is part of the discipline.

## What this book adds to a conventional CS text

1. **Theory first, then executable theory.** Each concept gets an intuition, a definition, a proof or invariant, pseudocode, and a Common Lisp implementation that is *run* before it is claimed to work.
2. **Language-embedded capstones.** Each Part ends by building a small embedded language for its domain: a logic DSL, a data-structure definer, a DP definer, a DFA compiler, an interpreter and compiler, a relational query language, a rule engine. The macro does compile-time analysis; ordinary functions do the work.
3. **Testing as a first-class topic.** Exhaustive testing over small universes, reproducible property-based testing, and expansion tests for macros, all built from scratch in the first three chapters.
4. **Honest verification.** See below.

## Honesty about verification

* Every code block whose first line is `;;; [tested] path/to/file.lisp` was extracted by `tools/extract.lisp` into `code/path/to/file.lisp` and executed on **SBCL 2.2.9.debian**, in two ways: by `load`ing the source, and by `compile-file` followed by loading the fasl. The results are in the [verification record](#verification-record) at the end of this installment.
* Blocks without the marker are illustrative: pseudocode, REPL transcripts, or fragments. They are labeled.
* Pseudocode is never presented as Common Lisp, and untested code is never presented as verified.
* Claims about *other* Common Lisp implementations rest on the ANSI standard, not on runs. I tested only SBCL.
* The bibliography lists works I know to exist. URLs are deliberately omitted where I could not re-check them.

## Reproducing everything

```text
$ sh tools/build.sh
```

extracts the code from `BOOK.md` and `SOLUTIONS.md` and runs the whole test suite in both modes. `BOOK.md` is the source of truth; `code/` is generated and can be deleted and rebuilt at any time.

## The chapter template

Every chapter follows the same seventeen steps (some are brief when the topic is small): learning objectives; motivation; intuitive explanation; formal definition; mathematical foundations; how it works; pseudocode; Common Lisp implementation; correctness; complexity; applications; alternatives; common mistakes; exercises; solutions (in [SOLUTIONS.md](SOLUTIONS.md)); further reading; summary. We add one item to the template: the **Macro Verdict**.

## A Lisp survival kit

Part II teaches Common Lisp properly. Until then, here is everything the first chapters assume:

| Form | Meaning |
|---|---|
| `(f a b)` | call function `f` with the *values* of `a` and `b` |
| `'x` or `(quote x)` | the symbol or list itself, not evaluated |
| `` `(a ,x ,@xs) `` | template: insert `x`'s value, splice the list `xs` |
| `(let ((v 1)) ...)` | local variable |
| `(lambda (x) ...)`, `#'f` | function value; `#'f` names function `f` |
| `(funcall f a)`, `(apply f list)` | call a function value |
| `(defun f (x) ...)` | define function |
| `(defmacro m (x) ...)` | define a macro: a function from code to code, run at compile time |
| `(destructuring-bind (a b) list ...)` | take a list apart |
| `(cond (test result) ...)`, `(ecase x (a ...) (b ...))` | conditionals; `ecase` signals an error if no case matches |
| `(assoc k alist)` | look up `k` in a list of `(key . value)` pairs |
| `nil`, `t` | false (and the empty list); true |

## The test harness

The book's tests use a minimal harness so that they run on a bare SBCL. It is also our first macro. Notice the disciplines that Part II will explain: `with-gensyms` creates names no user code can collide with, and `check` evaluates its argument **exactly once**.

```lisp
;;; [tested] foundations/harness.lisp
(defpackage :cs
  (:use :common-lisp))
(in-package :cs)

(defmacro with-gensyms ((&rest names) &body body)
  "Bind each symbol in NAMES to a fresh uninterned symbol named after it."
  `(let ,(mapcar (lambda (name) `(,name (gensym ,(string name)))) names)
     ,@body))

(defvar *tests* '() "Registered test function names, in definition order.")
(defvar *current-test* nil)
(defvar *checks* 0)
(defvar *failures* 0)

(defmacro deftest (name &body body)
  "Define a test function NAME and register it. The body runs with *PACKAGE* bound to CS, the
package the tests are written in: the test runner itself starts in CL-USER, and symbols
written in a test would otherwise print and read as different symbols (Chapter 11)."
  `(progn
     (setf *tests* (append (remove ',name *tests*) (list ',name)))
     (defun ,name ()
       (let ((*current-test* ',name)
             (*package* (find-package :cs)))
         ,@body))
     ',name))

(defmacro check (form)
  "Evaluate FORM once; record a failure unless it returns true.
An ERROR inside FORM counts as a failure and is reported."
  (with-gensyms (result)
    `(let ((,result
             (handler-case ,form
               (error (e)
                 (format t "~&  ERROR in ~A, ~S:~%    ~A~%" *current-test* ',form e)
                 nil))))
       (incf *checks*)
       (unless ,result
         (incf *failures*)
         (format t "~&  FAIL in ~A: ~S~%" *current-test* ',form))
       ,result)))

(defvar *test-time-limit* 120
  "How many seconds one test may run. It is enforced only in SBCL; NIL means no limit.")

(defun call-with-time-limit (seconds function)
  "Call FUNCTION. If it runs longer than SECONDS, interrupt it and return :TIMED-OUT instead;
otherwise return what FUNCTION returned. SBCL-SPECIFIC (it uses SB-EXT:WITH-TIMEOUT); in other
implementations, and when SECONDS is NIL, there is no limit."
  (if (null seconds)
      (funcall function)
      #+sbcl (handler-case (sb-ext:with-timeout seconds (funcall function))
               (sb-ext:timeout () :timed-out))
      #-sbcl (funcall function)))

(defun run-one-test (name)
  "Run the test NAME. An ERROR that escapes the test body (not one inside a CHECK, which CHECK
handles), or a time-out, counts as a failure and is reported by name, and the run goes on: a
test that crashes or hangs must not take the other tests down with it."
  (handler-case
      (when (eq (call-with-time-limit *test-time-limit* (lambda () (funcall name) :finished))
                :timed-out)
        (incf *failures*)
        (format t "~&  TIMEOUT in ~A: it ran for more than ~D seconds~%" name *test-time-limit*))
    (error (e)
      (incf *failures*)
      (format t "~&  ERROR escaped from ~A:~%    ~A~%" name e))))

(defun run-tests ()
  "Run every registered test. Returns true when there are no failures."
  (setf *checks* 0 *failures* 0)
  (dolist (name *tests*)
    (run-one-test name))
  (format t "~&~D tests, ~D checks, ~D failures~%"
          (length *tests*) *checks* *failures*)
  (zerop *failures*))
```

Run any one test from the REPL by calling it: `(test-name)`. A test body runs with `*package*` bound to `CS`, because the symbols written in a test live there; Chapter 11 explains why this matters (it was found by a failing test).

**The runner protects itself.** Until the end of Chapter 19 the runner called each test directly, and mutation testing showed two ways in which that lets a bad change hide: an error that escapes a test body *outside* a `check` aborted the whole process with a backtrace (and no later test ran), and an infinite loop was stopped only by the outside world's timeout. `run-one-test` turns both into a named failure and goes on, and `call-with-time-limit` does the stopping. The next block tests that: it makes a test function that signals an error, and one that never returns, and runs them under a local failure count so that the real count is not affected.

```lisp
;;; [tested] foundations/harness.lisp
(deftest test-the-runner-survives-bad-tests
  (let ((escaped (make-symbol "ESCAPES")))
    (setf (symbol-function escaped) (lambda () (error "an error outside any check")))
    ;; an escaped error is one failure, and the call returns
    (let ((*failures* 0) (*standard-output* (make-broadcast-stream)))
      (run-one-test escaped)
      (check (eql *failures* 1))))
  (check (eql (call-with-time-limit 5 (lambda () 42)) 42))
  (check (eql (call-with-time-limit nil (lambda () 7)) 7))
  #+sbcl
  (progn
    (check (eq (call-with-time-limit 1 (lambda () (loop))) :timed-out))
    (let ((forever (make-symbol "FOREVER")))
      (setf (symbol-function forever) (lambda () (loop)))
      (let ((*failures* 0) (*standard-output* (make-broadcast-stream)) (*test-time-limit* 1))
        (run-one-test forever)
        (check (eql *failures* 1))))))
```

---

# Part I: Foundations of Computer Science

```mermaid
flowchart LR
    C1["1 What is CS?<br/>programs as data"] --> C2["2 Propositional logic<br/>formulas as programs"]
    C2 --> C3["3 Induction, recursion,<br/>recurrences, properties"]
    C3 --> C4["4+ Predicate logic, sets,<br/>number theory, ..."]
    C3 --> A["Part III: Algorithm analysis"]
```

---

# Chapter 1: What Is Computer Science?

## 1.1 Learning objectives

After this chapter you can:

* state the three questions computer science asks (*what can be computed, at what cost, how do we express it*);
* explain why "program = data" is the idea that makes metaprogramming possible;
* write an evaluator, a symbolic transformer, and a compile-time checker for a tiny expression language;
* distinguish an **interpreter** from a **compiler** operationally, and say what a macro adds.

## 1.2 Motivation

Computer science is not the study of computers any more than astronomy is the study of telescopes. It is the study of **processes that transform information**, and of the notations in which those processes are described. A spreadsheet formula, a regular expression, a SQL query, a type rule, and a compiler pass are all *descriptions of transformations*. A good deal of the subject is learning to move between three views of the same description:

```mermaid
flowchart LR
    S["Source text<br/>(+ (* 2 x) 1)"] -->|read| D["Data structure<br/>a list of symbols and numbers"]
    D -->|interpret| V["Value<br/>(given x = 5, it is 11)"]
    D -->|compile| F["Machine code<br/>a function object"]
    D -->|transform| D2["Another description<br/>(derivative, simplified, optimized)"]
```

## 1.3 Intuitive explanation: three questions

| Question | Area | Where in this book |
|---|---|---|
| *What* can be computed at all? | computability, logic | Parts I, X |
| *How cheaply* can it be computed? | algorithms, complexity | Parts III–IX |
| *How do we say it* so that people and machines agree? | languages, types, semantics, software engineering | Parts II, XI, XVI |

Everything else (systems, databases, AI, security) applies those three questions to a particular kind of problem.

The unifying object is the **description of a computation**. If descriptions are ordinary data, then *programs that manipulate descriptions* (evaluators, optimizers, verifiers, compilers) are ordinary programs. Lisp makes that literal: a Lisp program is a list.

## 1.4 Formal definition: a small language

We make "description of a computation" precise with a deliberately tiny language, **arithmetic expressions**:

> An *expression* is (1) a number, (2) a symbol (a *variable*), or (3) a list `(op e₁ … eₙ)` where `op` is one of `+ - * / expt` and each `eᵢ` is an expression.

This is an inductive definition (Chapter 3 returns to why that matters). An *environment* maps variables to numbers. The **meaning** of an expression in an environment is defined by structural recursion:

```text
⟦n⟧ρ                = n
⟦x⟧ρ                = ρ(x)                       (error if x ∉ ρ)
⟦(op e₁ … eₙ)⟧ρ     = op(⟦e₁⟧ρ, …, ⟦eₙ⟧ρ)
```

## 1.5 How it works, and the pseudocode

*Evaluation* walks the tree bottom-up. *Differentiation* is a different walk over the same tree that produces a **new tree**, using the calculus rules as rewrite rules. *Simplification* is a third walk that removes `0`, `1`, and constants.

```text
EVALUATE(e, ρ):
    if e is a number:     return e
    if e is a variable:   return ρ(e), or signal an error
    otherwise e = (op e1 ... en):
        return op(EVALUATE(e1, ρ), ..., EVALUATE(en, ρ))

DERIVATIVE(e, x):
    number            →  0
    variable v        →  1 if v = x else 0
    (+ e1 ... en)     →  (+ DERIVATIVE(e1) ... DERIVATIVE(en))
    (* e1 ... en)     →  sum over i of the product with factor i replaced by DERIVATIVE(ei)
    (expt b n)        →  (* n (expt b (n-1)) DERIVATIVE(b))      for integer n
```

## 1.6 Common Lisp implementation

### The functions

Everything the later macros need *at compile time* is wrapped in `eval-when`, so it exists while `compile-file` expands macros. Chapter 24 explains why. For now treat it as the cost of using a function inside a macro.

```lisp
;;; [tested] foundations/ch01-expressions.lisp
(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *operators*
    (list (cons '+ #'+) (cons '- #'-) (cons '* #'*) (cons '/ #'/) (cons 'expt #'expt))
    "The operator table: the only place where operator meaning is defined.")

  (defun evaluate (expression &optional environment)
    "The value of EXPRESSION; ENVIRONMENT is an alist of (variable . number)."
    (cond ((numberp expression) expression)
          ((symbolp expression)
           (let ((binding (assoc expression environment)))
             (unless binding (error "Unbound variable ~S" expression))
             (cdr binding)))
          ((consp expression)
           (let ((function (cdr (assoc (first expression) *operators*))))
             (unless function (error "Unknown operator ~S" (first expression)))
             (apply function
                    (mapcar (lambda (argument) (evaluate argument environment))
                            (rest expression)))))
          (t (error "Not an expression: ~S" expression))))

  (defun derivative (expression variable)
    "A NEW expression: the derivative of EXPRESSION with respect to VARIABLE.
Not simplified; see SIMPLIFY."
    (cond ((numberp expression) 0)
          ((symbolp expression) (if (eq expression variable) 1 0))
          (t
           (destructuring-bind (operator &rest arguments) expression
             (flet ((d (e) (derivative e variable)))
               (case operator
                 (+ `(+ ,@(mapcar #'d arguments)))
                 (- `(- ,@(mapcar #'d arguments)))
                 (* `(+ ,@(loop for i from 0 below (length arguments)
                                collect `(* ,@(loop for a in arguments
                                                    for j from 0
                                                    collect (if (= i j) (d a) a))))))
                 (expt
                  (destructuring-bind (base exponent) arguments
                    (unless (integerp exponent)
                      (error "DERIVATIVE: exponent ~S must be an integer literal" exponent))
                    (if (zerop exponent)
                        0
                        `(* ,exponent (expt ,base ,(1- exponent)) ,(d base)))))
                 (t (error "DERIVATIVE: no rule for operator ~S" operator))))))))

  (defun simplify-sum (arguments)
    (let ((constant (reduce #'+ (remove-if-not #'numberp arguments)))
          (terms (remove-if #'numberp arguments)))
      (cond ((null terms) constant)
            ((and (zerop constant) (null (rest terms))) (first terms))
            ((zerop constant) `(+ ,@terms))
            (t `(+ ,@terms ,constant)))))

  (defun simplify-product (arguments)
    (let ((constant (reduce #'* (remove-if-not #'numberp arguments)))
          (terms (remove-if #'numberp arguments)))
      (cond ((zerop constant) 0)
            ((null terms) constant)
            ((and (= constant 1) (null (rest terms))) (first terms))
            ((= constant 1) `(* ,@terms))
            (t `(* ,constant ,@terms)))))

  (defun simplify (expression)
    "A semantically equal expression with constants folded and 0/1 identities removed."
    (if (atom expression)
        expression
        (let ((operator (first expression))
              (arguments (mapcar #'simplify (rest expression))))
          (cond ((and arguments (every #'numberp arguments)
                      (member operator '(+ - * expt)))
                 (apply (cdr (assoc operator *operators*)) arguments))
                ((eq operator '+) (simplify-sum arguments))
                ((eq operator '*) (simplify-product arguments))
                ((eq operator 'expt)
                 (destructuring-bind (base exponent) arguments
                   (cond ((eql exponent 0) 1)
                         ((eql exponent 1) base)
                         (t `(expt ,base ,exponent)))))
                (t (cons operator arguments)))))))
```

### Tests

```lisp
;;; [tested] foundations/ch01-expressions.lisp
(deftest test-evaluate
  (check (= (evaluate '(+ 1 (* 2 3))) 7))
  (check (= (evaluate '(+ (* 2 x) 1) '((x . 5))) 11))
  (check (= (evaluate '(/ 1 3)) 1/3))                       ; exact rationals
  (check (= (evaluate 42) 42))
  (check (handler-case (progn (evaluate 'y) nil) (error () t)))          ; unbound
  (check (handler-case (progn (evaluate '(sqrt 4)) nil) (error () t)))   ; unknown op
  (check (handler-case (progn (evaluate "text") nil) (error () t))))

(deftest test-derivative-and-simplify
  (check (equal (simplify '(+ (* 1 x) (* 0 y) (expt x 1) (+ 2 3))) '(+ x x 5)))
  (check (equal (simplify (derivative '(+ (expt x 3) (* 2 x)) 'x))
                '(+ (* 3 (expt x 2)) 2)))
  (check (equal (simplify (derivative 7 'x)) 0))
  (check (equal (simplify (derivative '(* x x) 'x)) '(+ x x)))
  (check (handler-case (progn (derivative '(/ x 2) 'x) nil) (error () t)))
  ;; Simplification preserves meaning, over a grid of environments:
  (let ((expression '(+ (* 1 x) (* 0 y) (expt x 1) (+ 2 3) (* 2 (* 3 y)))))
    (check (every (lambda (env)
                    (= (evaluate expression env)
                       (evaluate (simplify expression) env)))
                  (loop for x from -3 to 3
                        append (loop for y from -3 to 3
                                     collect `((x . ,x) (y . ,y))))))))
```

### From interpreter to compiler: the first macro

`evaluate` is an **interpreter**: it re-walks the tree on every call. But our expressions are *already valid Lisp*, so the "compiler" is almost trivial: wrap the expression in a `defun` and let SBCL's native compiler do the work. A macro lets the translation happen at compile time, and lets us **analyze the expression before the program runs**, reporting unknown operators and unbound variables as compile-time errors instead of runtime surprises:

```lisp
;;; [tested] foundations/ch01-expressions.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun check-expression (name expression parameters)
    "Signal an error unless EXPRESSION uses only known operators and PARAMETERS."
    (labels ((walk (e)
               (cond ((numberp e) t)
                     ((symbolp e)
                      (unless (member e parameters)
                        (error "~S: unbound variable ~S in ~S" name e expression)))
                     ((consp e)
                      (unless (assoc (first e) *operators*)
                        (error "~S: unknown operator ~S in ~S" name (first e) expression))
                      (mapc #'walk (rest e)))
                     (t (error "~S: not an expression: ~S" name e)))))
      (walk expression))))

(defmacro define-expression-function (name parameters expression)
  "Define NAME as a compiled function computing EXPRESSION. The expression is
checked at macroexpansion time and remembered for later transformation."
  (check-expression name expression parameters)
  `(progn
     (eval-when (:compile-toplevel :load-toplevel :execute)
       (setf (get ',name 'expression) '(,parameters ,expression)))
     (defun ,name ,parameters
       (declare (ignorable ,@parameters))
       ,expression)))

(defmacro define-derivative (new-name old-name variable)
  "Define NEW-NAME as the derivative of the expression function OLD-NAME.
The symbolic differentiation happens when the macro expands, once."
  (destructuring-bind (parameters expression)
      (or (get old-name 'expression)
          (error "DEFINE-DERIVATIVE: ~S is not an expression function" old-name))
    `(define-expression-function ,new-name ,parameters
       ,(simplify (derivative expression variable)))))

(define-expression-function polynomial (x) (+ (expt x 3) (* 2 x)))
(define-derivative polynomial-slope polynomial x)

(deftest test-expression-macros
  (check (= (polynomial 2) 12))
  (check (= (polynomial-slope 2) 14))                         ; 3x^2 + 2 at x = 2
  ;; The derivative was computed at macroexpansion time:
  (check (equal (macroexpand-1 '(define-derivative polynomial-slope polynomial x))
                '(define-expression-function polynomial-slope (x)
                  (+ (* 3 (expt x 2)) 2))))
  ;; Compare against a central difference, exactly, in rational arithmetic:
  (let ((h 1/1000))
    (check (< (abs (- (polynomial-slope 2)
                      (/ (- (polynomial (+ 2 h)) (polynomial (- 2 h))) (* 2 h))))
              1/100000)))
  ;; Compile-time analysis of the object language:
  (check (handler-case
             (progn (macroexpand-1 '(define-expression-function f (x) (+ x y))) nil)
           (error () t)))                                     ; unbound variable
  (check (handler-case
             (progn (macroexpand-1 '(define-expression-function f (x) (sqrt x))) nil)
           (error () t)))                                     ; unknown operator
  (check (handler-case
             (progn (macroexpand-1 '(define-derivative d unknown-function x)) nil)
           (error () t))))
```

## 1.7 Correctness

`evaluate` is correct by **structural induction** on expressions: the three clauses of the definition in §1.4 are the three cases of the code. For `simplify`, the claim is *semantic preservation*: for every environment ρ, `⟦simplify e⟧ρ = ⟦e⟧ρ`. The proof is by structural induction as well; the interesting cases are the identities, for instance `(* 0 …) → 0`, which hold because multiplication by 0 gives 0 for every value of the other factors. The grid test above checks the claim on 49 environments; it is evidence, not a proof. Chapter 3 shows how to turn this kind of claim into thousands of reproducible random tests.

A caution that this chapter's tests quietly respect: `(* 0 x)` is `0` over the *rationals*, but over IEEE floats it is not (`0 × ∞ = NaN`). **A simplifier is correct relative to the semantics of its number system.**

## 1.8 Complexity

| Operation | Time | Space |
|---|---|---|
| `evaluate` | O(size of expression) per call | O(depth) stack |
| `derivative` (n-ary product rule) | O(size × arity) | O(size of result) |
| `simplify` | O(size) after the arguments are simplified | O(size) |
| compiled function (`polynomial`) | O(size) arithmetic operations, native speed, no tree walk | none beyond arithmetic |

The product rule on `(* e₁ … eₙ)` produces n terms of n factors each: the result can be quadratically larger than the input. Simplification does not repair that.

## 1.9 Practical applications

* Computer algebra systems and automatic differentiation (Part XVII) are this chapter at scale.
* Query optimizers rewrite relational-algebra trees exactly as `simplify` rewrites arithmetic trees (Part XIII).
* Compilers are sequences of tree-to-tree transformations ending in machine code (Part XI).

## 1.10 Alternatives and comparisons

| Approach | Strength | Weakness |
|---|---|---|
| Interpreter (`evaluate`) | Accepts expressions built at **runtime**; trivial to debug | Re-walks the tree on every call |
| Macro-compiled (`define-expression-function`) | Native speed; **compile-time errors**; derivative computed once | The expression must be a literal in the source |
| `(compile nil (list 'lambda ...))` at runtime | Native speed for runtime-built expressions | Compilation latency; the compiler is now in your trust boundary |
| Hand-written parser + evaluator for a non-Lisp syntax | Familiar notation (`2*x + 1`) | You must write the parser (Chapters 140–145) |

## 1.11 Common mistakes

* **Treating code as strings.** The expression `(+ 1 2)` is a list. Never build it with `format` and parse it back.
* **Evaluating the wrong program.** In `define-derivative`, the `derivative` call runs at **compile time** and the generated function runs at **runtime**. Two programs, two times (Chapter 16).
* **Forgetting `eval-when`.** Delete the `eval-when` around `derivative` and `simplify` and `compile-file` will fail when `define-derivative` expands, even though loading the source works. The tests in this book run both ways precisely to catch this.
* **Assuming simplification is free of side conditions** (see §1.7).

## 1.12 Macro Verdict

| Construct | Verdict |
|---|---|
| `evaluate`, `derivative`, `simplify` | **Functions.** They must run on expressions built at runtime; a macro could not. |
| `check-expression` | **Function** called by a macro: the analysis is testable without expanding anything. |
| `define-expression-function` | **Macro earns its keep:** it defines a name, and analyzes its input at compile time. |
| `define-derivative` | **Macro earns its keep:** computation at compile time, definition of a new function. |

## 1.13 Exercises

1. **(Beginner)** Add `sqrt` to the operator table. What other functions in the book break, and why?
2. **(Beginner)** Predict `(simplify '(* x (+ 0 1)))`, then run it.
3. **(Intermediate)** Add the quotient rule to `derivative` for `(/ a b)`. What must `simplify` never do with a denominator?
4. **(Intermediate)** Write `free-variables` for expressions and use it to simplify `check-expression`.
5. **(Advanced)** `derivative` of `(* x x x x)` yields a sum of four products. Write `expand-power-products` that rewrites repeated factors as `expt`, and prove it preserves meaning.
6. **(Advanced)** Why can `define-derivative` not be applied to a function whose expression is built at runtime? Design a *function* `derivative-function` that can, and say what it costs.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 1.14 Further reading

* Abelson and Sussman, *Structure and Interpretation of Computer Programs*, §2.3.2 (symbolic differentiation) and Chapter 4 (evaluators).
* Seibel, *Practical Common Lisp*, chapters on macros.
* Norvig, *Paradigms of Artificial Intelligence Programming*, chapter 8 (symbolic mathematics).
* Knuth, *The Art of Computer Programming*, Volume 1, §2.3 (trees).

## 1.15 Chapter summary

* Computer science studies processes that transform information and the notations that describe them.
* A *description* of a computation is data; interpreting, transforming, and compiling are all functions over that data.
* A macro is a function from code to code that runs at compile time. It earns its place when it must analyze input before the program runs or define new names.
* Correctness of tree-walking functions is structural induction, and tests are evidence, not proof.

---

# Chapter 2: Propositional Logic: Formulas as Programs

## 2.1 Learning objectives

* define the syntax and semantics of propositional formulas;
* compute truth tables, tautologies, equivalences, and negation normal form;
* prove a transformation correct by structural induction, then confirm it by **exhaustive testing over a finite universe**;
* explain why a macro-compiled formula and an interpreted formula agree, and test that they do.

## 2.2 Motivation

Logic is the assembly language of reasoning. Digital circuits (Part XII) are formulas made of gates; program conditions are formulas; type systems, databases, and SAT solvers (Part IX) all reduce questions to the truth or satisfiability of formulas. Propositional logic is also the smallest setting in which we can say *exactly* what a proof of correctness means, because every question about it can be settled by checking finitely many cases.

## 2.3 Intuitive explanation

A **proposition** is something that is true or false. Formulas combine propositions with *not*, *and*, *or*, *implies*, *iff* (if and only if), and *xor* (exactly one). The surprising one is **implication**: `p ⇒ q` is false only when `p` is true and `q` is false. "If the moon is cheese then 2+2=5" is true, vacuously, because the premise is false. Treat `p ⇒ q` as the promise "whenever `p` holds, so does `q`": a promise is broken only by a counterexample.

## 2.4 Formal definition

**Syntax.** Fix a set of variables. A *formula* is `t` (true), `nil` (false), a variable, `(not φ)`, `(and φ₁ … φₙ)`, `(or φ₁ … φₙ)`, `(implies φ ψ)`, `(iff φ ψ)`, or `(xor φ ψ)`.

**Semantics.** An *assignment* ρ sends each variable to a boolean. The truth value ⟦φ⟧ρ is defined by structural recursion with the usual truth tables (`and` of zero arguments is true, `or` of zero arguments is false).

| p | q | ¬p | p∧q | p∨q | p⇒q | p⇔q | p⊕q |
|---|---|----|-----|-----|-----|-----|-----|
| T | T | F | T | T | T | T | F |
| T | F | F | F | T | F | F | T |
| F | T | T | F | T | T | F | T |
| F | F | T | F | F | T | T | F |

A formula is a **tautology** if ⟦φ⟧ρ is true for every ρ; **satisfiable** if true for some ρ; **unsatisfiable** if for none. Two formulas are **equivalent** (φ ≡ ψ) if they have the same value under every assignment.

## 2.5 Mathematical foundations

* A formula with *n* variables has 2ⁿ assignments, so there are 2^(2ⁿ) distinct *n*-ary truth functions: 4 unary, **16 binary**, 256 ternary.
* `{not, and}` is **functionally complete**: every truth function is expressible with them (hence also `{not, or}`). Our tests confirm the binary case empirically; the general proof is by disjunctive normal form (Exercise 6).
* **De Morgan's laws**: ¬(p∧q) ≡ ¬p∨¬q and ¬(p∨q) ≡ ¬p∧¬q.
* **Negation normal form (NNF):** negation applies only to variables, and the only connectives are `and`/`or`. Every formula has an equivalent NNF, computed in two steps below.

## 2.6 How it works: pseudocode

```text
DESUGAR(φ):                       -- remove implies, iff, xor
    implies(a, b)  →  or(not a, b)
    iff(a, b)      →  and(or(not a, b), or(not b, a))
    xor(a, b)      →  and(or(a, b), not and(a, b))
    other connectives: recurse on arguments

NNF(φ, negated):                  -- push negations to the leaves
    constant c            →  c, flipped if negated
    variable v            →  v, or (not v) if negated
    (not ψ)               →  NNF(ψ, not negated)
    (and ψ1 ... ψn)       →  (and NNF(ψi, negated) ...)  but `or` if negated   -- De Morgan
    (or  ψ1 ... ψn)       →  (or  NNF(ψi, negated) ...)  but `and` if negated

TRUTH-TABLE(φ):  for each assignment ρ of FORMULA-VARIABLES(φ): record ⟦φ⟧ρ
```

## 2.7 Common Lisp implementation: the interpretive core

Formulas are data, so the whole toolkit is functions over lists. `formula-variables` is wrapped in `eval-when` because the compile-time macro below uses it.

```lisp
;;; [tested] foundations/ch02-logic.lisp
(in-package :cs)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun formula-variables (formula)
    "The variables of FORMULA, in order of first appearance."
    (let ((variables '()))
      (labels ((walk (f)
                 (cond ((or (null f) (eq f t)) nil)
                       ((symbolp f) (pushnew f variables))
                       (t (mapc #'walk (rest f))))))
        (walk formula))
      (nreverse variables))))

(defun evaluate-formula (formula assignment)
  "The truth value (exactly T or NIL) of FORMULA under ASSIGNMENT, an alist
of (variable . boolean)."
  (cond ((null formula) nil)
        ((eq formula t) t)
        ((symbolp formula)
         (let ((binding (assoc formula assignment)))
           (unless binding (error "Unbound propositional variable ~S" formula))
           (not (not (cdr binding)))))
        ((consp formula)
         (destructuring-bind (operator &rest arguments) formula
           (flet ((value (f) (evaluate-formula f assignment)))
             (ecase operator
               (not     (not (value (first arguments))))
               (and     (every #'value arguments))
               (or      (some #'value arguments))
               (implies (or (not (value (first arguments))) (value (second arguments))))
               (iff     (eq (value (first arguments)) (value (second arguments))))
               (xor     (not (eq (value (first arguments)) (value (second arguments)))))))))
        (t (error "Not a formula: ~S" formula))))

(defun all-assignments (variables)
  "Every assignment of T/NIL to VARIABLES, first variable varying slowest, T before NIL."
  (if (null variables)
      (list '())
      (let ((rest (all-assignments (rest variables))))
        (append (mapcar (lambda (a) (acons (first variables) t a)) rest)
                (mapcar (lambda (a) (acons (first variables) nil a)) rest)))))

(defun truth-table (formula)
  "A list of (assignment . value), one row per assignment."
  (mapcar (lambda (assignment) (cons assignment (evaluate-formula formula assignment)))
          (all-assignments (formula-variables formula))))

(defun tautology-p (formula)
  (every #'cdr (truth-table formula)))

(defun satisfiable-p (formula)
  (and (some #'cdr (truth-table formula)) t))

(defun formula-equivalent-p (a b)
  (let ((variables (remove-duplicates
                    (append (formula-variables a) (formula-variables b))
                    :from-end t)))
    (every (lambda (assignment)
             (eq (evaluate-formula a assignment) (evaluate-formula b assignment)))
           (all-assignments variables))))

(defun desugar (formula)
  "Rewrite IMPLIES, IFF and XOR using NOT, AND and OR only."
  (if (atom formula)
      formula
      (destructuring-bind (operator &rest arguments) formula
        (let ((a (mapcar #'desugar arguments)))
          (ecase operator
            ((not and or) (cons operator a))
            (implies `(or (not ,(first a)) ,(second a)))
            (iff `(and (or (not ,(first a)) ,(second a))
                       (or (not ,(second a)) ,(first a))))
            (xor `(and (or ,(first a) ,(second a))
                       (not (and ,(first a) ,(second a))))))))))

(defun nnf (formula negated)
  (cond ((eq formula t) (not negated))
        ((null formula) (and negated t))
        ((symbolp formula) (if negated `(not ,formula) formula))
        (t (ecase (first formula)
             (not (nnf (second formula) (not negated)))
             (and (cons (if negated 'or 'and)
                        (mapcar (lambda (f) (nnf f negated)) (rest formula))))
             (or  (cons (if negated 'and 'or)
                        (mapcar (lambda (f) (nnf f negated)) (rest formula))))))))

(defun to-nnf (formula)
  (nnf (desugar formula) nil))

(defun nnf-p (formula)
  "True if FORMULA uses only AND/OR, with NOT applied directly to variables."
  (cond ((atom formula) t)
        ((eq (first formula) 'not) (and (symbolp (second formula)) (second formula) t))
        ((member (first formula) '(and or)) (every #'nnf-p (rest formula)))
        (t nil)))
```

### Tests: from one example to *every* formula of bounded depth

Random testing samples a huge space. Here the space is small enough to **enumerate**: all formulas over `p` and `q` up to depth 2. That is 2,928 formulas, and for each one we can check the claim against all four assignments. A property verified this way is a *proof for that finite universe*.

```lisp
;;; [tested] foundations/ch02-logic.lisp
(defun formulas-of-depth (depth variables)
  "Every formula over VARIABLES with nesting depth at most DEPTH, using
not, and, or, implies, iff and xor."
  (if (zerop depth)
      (copy-list variables)
      (let ((smaller (formulas-of-depth (1- depth) variables)))
        (append smaller
                (mapcar (lambda (f) `(not ,f)) smaller)
                (loop for operator in '(and or implies iff xor)
                      append (loop for a in smaller
                                   append (loop for b in smaller
                                                collect (list operator a b))))))))

(deftest test-truth-tables
  (check (equal (mapcar #'cdr (truth-table '(implies p q))) '(t nil t t)))
  (check (equal (mapcar #'cdr (truth-table '(xor p q))) '(nil t t nil)))
  (check (equal (mapcar #'car (truth-table '(and p q)))
                '(((p . t) (q . t)) ((p . t) (q . nil))
                  ((p . nil) (q . t)) ((p . nil) (q . nil)))))
  (check (tautology-p '(or p (not p))))
  (check (not (satisfiable-p '(and p (not p)))))
  (check (satisfiable-p '(implies p q)))
  (check (tautology-p t))                                    ; zero variables: one assignment
  (check (not (tautology-p nil)))
  (check (handler-case (progn (evaluate-formula 'p '()) nil) (error () t))))

(deftest test-classical-laws
  (check (formula-equivalent-p '(not (and p q)) '(or (not p) (not q))))        ; De Morgan
  (check (formula-equivalent-p '(not (or p q)) '(and (not p) (not q))))
  (check (formula-equivalent-p '(implies p q) '(implies (not q) (not p))))     ; contrapositive
  (check (tautology-p '(implies (and p (implies p q)) q)))                     ; modus ponens
  ;; A classic fallacy is NOT a tautology: affirming the consequent.
  (check (not (tautology-p '(implies (and q (implies p q)) p))))
  (check (equal (cdr (find '((p . nil) (q . t))
                           (truth-table '(implies (and q (implies p q)) p))
                           :key #'car :test #'equal))
                nil))                                                          ; the counterexample
  (check (formula-equivalent-p '(iff p q) '(not (xor p q)))))

(deftest test-exhaustive-nnf
  (let ((universe (formulas-of-depth 2 '(p q))))
    (check (= (length universe) 2928))
    ;; Desugaring preserves meaning and removes the sugar:
    (check (every (lambda (f) (formula-equivalent-p f (desugar f))) universe))
    ;; NNF preserves meaning and has the promised shape:
    (check (every (lambda (f) (formula-equivalent-p f (to-nnf f))) universe))
    (check (every (lambda (f) (nnf-p (to-nnf f))) universe))
    ;; Constants are part of the language too, so test a universe that includes them:
    (let ((with-constants (formulas-of-depth 1 '(p q t nil))))
      (check (every (lambda (f) (formula-equivalent-p f (to-nnf f))) with-constants))
      (check (every (lambda (f) (nnf-p (to-nnf f))) with-constants)))
    ;; Functional completeness, empirically: depth 2 realizes all 2^(2^2) = 16 functions.
    (check (= 16 (length (remove-duplicates
                          (mapcar (lambda (f) (mapcar #'cdr (truth-table-over f '(p q))))
                                  universe)
                          :test #'equal))))))
```

`truth-table-over` fixes the variable list so that formulas that mention only `p` still produce 4-row tables:

```lisp
;;; [tested] foundations/ch02-logic.lisp
(defun truth-table-over (formula variables)
  "Like TRUTH-TABLE, but over the given VARIABLES even if FORMULA mentions fewer."
  (mapcar (lambda (assignment) (cons assignment (evaluate-formula formula assignment)))
          (all-assignments variables)))
```

### Compiling formulas: the macro

`evaluate-formula` is an interpreter. The host language already has `and`, `or`, `not`; it lacks only `implies`, `iff`, and `xor`. A **local macro** (`macrolet`) supplies them, so a formula becomes ordinary native Lisp with each argument evaluated exactly once. The defining macro also checks, at compile time, that the formula mentions no unbound variable.

```lisp
;;; [tested] foundations/ch02-logic.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun boolean-body-form (formula)
    "Code for FORMULA in which IMPLIES, IFF and XOR are available as local macros."
    `(macrolet ((implies (a b) `(or (not ,a) ,b))
                (iff (a b) `(eq (not ,a) (not ,b)))
                (xor (a b) `(not (eq (not ,a) (not ,b)))))
       ,formula)))

(defmacro define-boolean-function (name parameters formula)
  "Define NAME as a compiled boolean function of PARAMETERS computing FORMULA.
Unbound variables in FORMULA are an error at macroexpansion time."
  (let ((free (set-difference (formula-variables formula) parameters)))
    (when free
      (error "DEFINE-BOOLEAN-FUNCTION ~S: unbound variables ~S in ~S" name free formula)))
  `(defun ,name ,parameters
     (declare (ignorable ,@parameters))
     ,(boolean-body-form formula)))

(defun boolean-vectors (n)
  "All lists of N booleans."
  (if (zerop n)
      (list '())
      (let ((rest (boolean-vectors (1- n))))
        (append (mapcar (lambda (v) (cons t v)) rest)
                (mapcar (lambda (v) (cons nil v)) rest)))))

(defun function-tautology-p (function arity)
  (every (lambda (arguments) (apply function arguments)) (boolean-vectors arity)))

(defun function-equivalent-p (f g arity)
  (every (lambda (arguments)
           (eq (not (apply f arguments)) (not (apply g arguments))))
         (boolean-vectors arity)))

(define-boolean-function modus-ponens-law (p q) (implies (and p (implies p q)) q))
(define-boolean-function de-morgan-left (p q) (not (and p q)))
(define-boolean-function de-morgan-right (p q) (or (not p) (not q)))
(define-boolean-function affirm-consequent (p q) (implies (and q (implies p q)) p))

(defun compile-formula (formula variables)
  "Compile FORMULA at runtime into a function of VARIABLES (quietly)."
  (let ((*error-output* (make-broadcast-stream)))
    (compile nil `(lambda ,variables
                    (declare (ignorable ,@variables))
                    ,(boolean-body-form formula)))))

(deftest test-compiled-formulas
  (check (function-tautology-p #'modus-ponens-law 2))
  (check (function-equivalent-p #'de-morgan-left #'de-morgan-right 2))
  (check (not (function-tautology-p #'affirm-consequent 2)))
  ;; Single evaluation: each operand form of IFF and XOR runs exactly once.
  (let* ((count 0)
         (f (let ((*error-output* (make-broadcast-stream)))
              (compile nil `(lambda (counter)
                              ,(boolean-body-form
                                '(iff (funcall counter)
                                  (xor (funcall counter) (funcall counter)))))))))
    (funcall f (lambda () (incf count) t))
    (check (= count 3)))
  ;; The interpreter and the compiler agree on every depth-1 formula, every assignment:
  (let ((variables '(p q)))
    (dolist (formula (formulas-of-depth 1 variables))
      (let ((compiled (compile-formula formula variables)))
        (check (every (lambda (assignment)
                        (eq (evaluate-formula formula assignment)
                            (not (not (apply compiled (mapcar #'cdr assignment))))))
                      (all-assignments variables))))))
  ;; Compile-time analysis:
  (check (handler-case
             (progn (macroexpand-1 '(define-boolean-function broken (p) (and p z))) nil)
           (error () t))))
```

The single-evaluation test counts how often a side-effecting operand runs: `iff` and `xor` each mention their operands twice in their *meaning* (an `iff` is "both or neither"), yet the expansion `(eq (not a) (not b))` evaluates each operand once. That is the first macro discipline of Chapter 17, verified.

## 2.8 Correctness

**Claim 1 (desugar).** ⟦desugar φ⟧ρ = ⟦φ⟧ρ for all ρ.
*Proof.* Structural induction on φ. Atoms are unchanged. For `not`/`and`/`or` the arguments are replaced by equivalent ones (induction hypothesis) under the same connective. For `implies`, ⟦(or (not a) b)⟧ is false exactly when `a` is true and `b` is false, which is the truth table of ⇒. The `iff` and `xor` cases are checked row by row against the table in §2.4. ∎

**Claim 2 (nnf).** For desugared φ, `nnf(φ, false) ≡ φ` and `nnf(φ, true) ≡ ¬φ`, and the result is in NNF.
*Proof.* Induction on φ with the two parts proved simultaneously. For `(not ψ)`: `nnf(¬ψ, false) = nnf(ψ, true) ≡ ¬ψ` by hypothesis, and `nnf(¬ψ, true) = nnf(ψ, false) ≡ ψ ≡ ¬¬ψ`. For `(and ψ₁…ψₙ)` with `negated = true`, the result is `(or nnf(ψᵢ,true)…) ≡ (or ¬ψ₁ … ¬ψₙ) ≡ ¬(and ψ₁…ψₙ)` by De Morgan. Shape: negation is only ever emitted in the variable case, and only `and`/`or` are produced. ∎

The exhaustive test in `test-exhaustive-nnf` checks both claims for all 2,928 formulas of depth ≤ 2. It does not prove them for all formulas (the proof above does), but any bug in a *base case or a single rule* would almost certainly show up in that universe, because every rule is exercised many times.

## 2.9 Complexity

* `truth-table`, `tautology-p`, `satisfiable-p`: **O(2ⁿ · |φ|)** time. This is not a weakness of our code. Deciding satisfiability is **NP-complete** (Cook–Levin, Chapter 166) and tautology is co-NP-complete: no known algorithm avoids exponential worst-case time. SAT solvers (Chapter 149) are clever about *typical* instances.
* `desugar` of `iff` duplicates both operands. Nested `iff`s can therefore blow up **exponentially** in size: `iff(iff(iff(a,b),c),d)` doubles at each level. Real systems use Tseitin's transformation to stay linear.
* `nnf` is linear in the size of its (desugared) input.

## 2.10 Practical applications

Hardware design (gates are connectives), static analysis conditions, access-control policies, feature flags, configuration validation, database predicates, test-case reduction, and the front end of every SAT/SMT solver.

## 2.11 Alternatives and comparisons

| Method | Decides | Cost |
|---|---|---|
| Truth tables (this chapter) | everything, for tiny *n* | 2ⁿ |
| DPLL/CDCL SAT solving | satisfiability of CNF | exponential worst case, fast on many real instances (Chapter 149) |
| Binary decision diagrams | equivalence, with canonical form | size depends on variable order |
| Resolution proofs | unsatisfiability, with a *certificate* | proofs can be exponentially long |

## 2.12 Common mistakes

* **Confusing `implies` with a conditional.** `(implies p q)` is a truth function, not control flow.
* **Vacuous truth.** `(implies nil q)` is true for every `q`.
* **Lisp truthiness.** Any non-`nil` value is "true" in Lisp, but `eq` on two different true values is false. That is why `evaluate-formula` normalizes with `(not (not ...))`, and why the macro's `iff` compares `(not a)` with `(not b)` and not `a` with `b`.
* **Forgetting variables that disappear.** `p ∨ ¬p` mentions one variable; a table over `(p q)` has four rows, not two. Use `truth-table-over` when comparing.
* **Trusting examples.** A test on three formulas says nothing about the other 2,925.

## 2.13 Macro Verdict

| Construct | Verdict |
|---|---|
| `evaluate-formula`, `desugar`, `to-nnf`, `truth-table` | **Functions.** Formulas are data, often built at runtime. |
| `implies`/`iff`/`xor` as `macrolet` | **Macro earns its keep:** they must not evaluate operands eagerly or twice, and they cost nothing at runtime. |
| `define-boolean-function` | **Macro earns its keep:** compile-time free-variable check, plus native compilation. |
| `formulas-of-depth` for testing | **Function.** Enumeration is data generation. |

## 2.14 Exercises

1. **(Beginner)** Write the truth table of `(iff p (not p))`. What is special about it?
2. **(Beginner)** Predict `(truth-table-over 'p '(p q))`, then run it.
3. **(Intermediate)** Add a `nand` connective to `evaluate-formula`, `desugar`, and the `macrolet`. Show `{nand}` alone is functionally complete by expressing `not` and `and`.
4. **(Intermediate)** Using the counting technique of `test-compiled-formulas`, predict how many operand evaluations `(implies (funcall counter) (funcall counter))` performs when the first call returns `nil`. Confirm it. Does `evaluate-formula` behave the same way? Is that a bug or a feature?
5. **(Advanced)** Write `to-cnf` (conjunctive normal form) on top of `to-nnf` by distributing `or` over `and`. Find a family of formulas where the result is exponentially larger.
6. **(Advanced)** Prove functional completeness of `{not, and}` using disjunctive normal form, and write `formula-from-truth-table` implementing the construction. Test it on all 16 binary functions.
7. **(Advanced)** Implement Tseitin's transformation so that `iff` chains stay linear.

## 2.15 Further reading

* Enderton, *A Mathematical Introduction to Logic*, chapter 1.
* Huth and Ryan, *Logic in Computer Science*, chapter 1.
* Biere, Heule, van Maaren, and Walsh (eds.), *Handbook of Satisfiability*.
* Cook, "The complexity of theorem-proving procedures," *STOC 1971*.

## 2.16 Chapter summary

* Propositional formulas are data; their meaning is defined by structural recursion, and the interpreter is a direct transcription of the definition.
* Tautology, satisfiability, and equivalence are decided by truth tables in 2ⁿ time, and that exponential is believed unavoidable in the worst case.
* Normal forms are correctness-preserving rewrites; their proofs are structural inductions, and their tests can be **exhaustive over small universes**.
* A tiny macro turns formulas into native code and checks them at compile time.

---

# Chapter 3: Induction, Recursion, and Recurrences

## 3.1 Learning objectives

* state and apply mathematical induction and structural induction;
* turn a recurrence into code and solve simple recurrences by induction;
* build a reproducible **property-based testing** tool from scratch, and say precisely what it does and does not establish;
* design a macro (`for-all`) with the disciplines of single evaluation and no capture.

## 3.2 Motivation

Every algorithm in this book is either a loop or a recursion, and every correctness proof about them is an induction. Recurrences are how we count the cost of recursion. Induction is the one proof technique that a student must own completely.

## 3.3 Intuitive explanation

Induction is dominoes: show the first falls, and show that whenever one falls the next does; then all fall. **Recursion** is the program that mirrors the proof: a base case that is solved directly, and a step that solves a larger problem using the solution of a smaller one. When you can write the recursive function, you have already outlined the inductive proof.

## 3.4 Formal definition

**Mathematical induction.** To prove P(n) for every natural n: (1) prove P(0) (*base case*); (2) prove that P(k) implies P(k+1) for arbitrary k (*inductive step*).

**Strong induction.** Prove P(n) assuming P(m) for *all* m < n.

**Structural induction.** For an inductively defined set (lists, trees, the expressions of Chapter 1, the formulas of Chapter 2), to prove P(x) for every x: prove P for each *base constructor*, and for each *compound constructor* prove that P holds of the compound assuming it holds of its parts. A list is either `nil` or `(cons a rest)`; so P holds of all lists if P(nil) and, for all `a` and `rest`, P(rest) ⇒ P(cons a rest).

**Recurrence.** An equation T(n) = f(T(smaller arguments), n) together with base values.

## 3.5 Mathematical foundations: three worked proofs

**Example A: the sum of the first n odd numbers is n².**
*Base:* n = 0: the empty sum is 0 = 0². *Step:* assume 1 + 3 + … + (2k−1) = k². Adding the next odd number, 2k+1, gives k² + 2k + 1 = (k+1)². ∎

**Example B: Cassini's identity.** For n ≥ 1, F(n+1)·F(n−1) − F(n)² = (−1)ⁿ, where F(0)=0, F(1)=1, F(n+2)=F(n+1)+F(n).
*Base:* n=1: F(2)F(0) − F(1)² = 0 − 1 = −1 = (−1)¹. *Step:* assume it for n. Then
F(n+2)F(n) − F(n+1)² = (F(n+1)+F(n))F(n) − F(n+1)² = F(n)² + F(n+1)(F(n) − F(n+1)) = F(n)² − F(n+1)F(n−1) = −(−1)ⁿ = (−1)ⁿ⁺¹. ∎

**Example C (structural): length(append(xs, ys)) = length(xs) + length(ys).**
*Base:* xs = nil: append(nil, ys) = ys, and length(nil) = 0. *Step:* xs = (cons a rest), assume the claim for `rest`. Then append(xs, ys) = (cons a (append rest ys)), so its length is 1 + length(append(rest, ys)) = 1 + length(rest) + length(ys) = length(xs) + length(ys). ∎

**Example D: a divide-and-conquer recurrence.** T(1) = 0 and T(n) = 2T(n/2) + n for n a power of two has the solution T(2ᵏ) = k·2ᵏ.
*Base:* T(2⁰) = 0 = 0·1. *Step:* T(2ᵏ⁺¹) = 2T(2ᵏ) + 2ᵏ⁺¹ = 2k·2ᵏ + 2ᵏ⁺¹ = (k+1)·2ᵏ⁺¹. ∎ (This is the shape of merge sort's comparison count; Chapter 31 generalizes it into the Master theorem.)

## 3.6 How it works: the recursion–induction correspondence

| Proof | Program |
|---|---|
| base case | the `cond` clause that returns without recursing |
| inductive hypothesis | "assume the recursive call returns the right answer" |
| inductive step | the code that combines the recursive result |
| well-founded order (n decreases) | termination argument |

```text
FIB-PAIR(n)  returns (F(n), F(n+1)):                  -- fast doubling
    if n = 0: return (0, 1)
    (a, b) ← FIB-PAIR(floor(n/2))
    c ← a · (2b − a)            -- F(2k)
    d ← a² + b²                 -- F(2k+1)
    if n is even: return (c, d) else return (d, c + d)
```

The two doubling identities, F(2k) = F(k)(2F(k+1) − F(k)) and F(2k+1) = F(k)² + F(k+1)², can themselves be proved by induction. They reduce the *number of steps* from n to log n.

## 3.7 Common Lisp implementation

### Recurrences as code

```lisp
;;; [tested] foundations/ch03-induction.lisp
(in-package :cs)

(defun sum-of-first-odds (n)
  "1 + 3 + ... + (2n - 1), computed by a loop (NOT by the closed form)."
  (loop for i from 1 to n sum (1- (* 2 i))))

(defun fib-naive (n)
  "F(n) straight from the recurrence. Exponential time."
  (if (< n 2) n (+ (fib-naive (- n 1)) (fib-naive (- n 2)))))

(defun fib-pair (n)
  "Two values: F(n) and F(n+1), by fast doubling. O(log n) arithmetic steps."
  (if (zerop n)
      (values 0 1)
      (multiple-value-bind (a b) (fib-pair (floor n 2))
        (let ((c (* a (- (* 2 b) a)))
              (d (+ (* a a) (* b b))))
          (if (evenp n)
              (values c d)
              (values d (+ c d)))))))

(defun fib-doubling (n)
  (check-type n (integer 0))
  (values (fib-pair n)))

(defun halving-cost (n)
  "T(1) = 0, T(n) = 2 T(n/2) + n, for N a power of two."
  (if (= n 1)
      0
      (+ n (* 2 (halving-cost (/ n 2))))))
```

### A reproducible random-number generator

Property-based testing needs random inputs, but a failing test must be **reproducible**. Implementation-specific `random` state handling is not portable, so we implement the Park–Miller "minimal standard" generator: `state ← state × 48271 mod (2³¹ − 1)`.

```lisp
;;; [tested] foundations/ch03-induction.lisp
(defun make-rng (seed)
  "A closure returning the next raw state (1 .. 2^31-2) of a Park-Miller
generator. The same SEED always gives the same sequence, on every implementation."
  (let ((state (1+ (mod (1- seed) 2147483646))))
    (lambda ()
      (setf state (mod (* state 48271) 2147483647)))))

(defun random-below (rng n)
  "An integer in [0, N). For N below the generator's modulus it uses MOD directly. For
larger N it combines several draws as digits in base 2^31 - 1 and takes MOD, so ranges
beyond 31 bits are really reached. Both paths use MOD, so there is a (tiny, for N well
below the number of combinations) bias: acceptable for testing, not for statistics or
cryptography."
  (if (< n 2147483647)
      (mod (funcall rng) n)
      (let ((value 0))
        (loop repeat (+ 2 (ceiling (integer-length n) 30))
              do (setf value (+ (* value 2147483647) (funcall rng))))
        (mod value n))))

(defun gen-integer (low high)
  "A generator: a function of an RNG returning an integer in [LOW, HIGH]."
  (lambda (rng) (+ low (random-below rng (1+ (- high low))))))

(defun gen-list (element-generator &key (max-length 8))
  (lambda (rng)
    (loop repeat (random-below rng (1+ max-length))
          collect (funcall element-generator rng))))
```

### The macro: `for-all`

A property test says: *for all* values `x₁…xₖ` drawn from these generators, this expression is true. A function cannot bind the variables the caller names inside the caller's own expression, so this is a case where a macro is justified (a **name supplied by the caller** is bound around a **body**).

```lisp
;;; [tested] foundations/ch03-induction.lisp
(defvar *property-trials* 200 "How many random cases FOR-ALL tries.")
(defvar *property-seed* 20240101 "The seed that makes every run identical.")

(defmacro for-all (bindings &body body)
  "BINDINGS is ((variable generator-form) ...). Runs BODY *property-trials* times with
the variables bound to generated values. Returns T if BODY was true every time;
otherwise prints the first counterexample and returns NIL.
Generator forms are evaluated once, before any trial, and cannot refer to the variables."
  (let* ((rng (gensym "RNG"))
         (trial (gensym "TRIAL"))
         (variables (mapcar #'first bindings))
         (generators (mapcar (lambda (b) (declare (ignore b)) (gensym "GENERATOR"))
                             bindings)))
    `(let ((,rng (make-rng *property-seed*))
           ,@(mapcar (lambda (g b) `(,g ,(second b))) generators bindings))
       (dotimes (,trial *property-trials* t)
         (let* ,(mapcar (lambda (v g) `(,v (funcall ,g ,rng))) variables generators)
           (declare (ignorable ,@variables))
           (unless (progn ,@body)
             (format t "~&  COUNTEREXAMPLE at trial ~D:~{ ~S = ~S~^,~}~%"
                     ,trial (list ,@(loop for v in variables append `(',v ,v))))
             (return nil)))))))
```

### Tests

```lisp
;;; [tested] foundations/ch03-induction.lisp
(deftest test-rng-and-for-all-machinery
  ;; Park-Miller from seed 1: the first state is 48271, and 48271 mod 100 = 71.
  (check (= (random-below (make-rng 1) 100) 71))
  (check (equal (let ((r (make-rng 5))) (loop repeat 6 collect (random-below r 1000)))
                (let ((r (make-rng 5))) (loop repeat 6 collect (random-below r 1000)))))
  ;; A false property is caught, and the counterexample is printed:
  (let* ((result t)
         (output (with-output-to-string (*standard-output*)
                   (setf result (for-all ((xs (gen-list (gen-integer 0 9) :max-length 4)))
                                  (equal (reverse xs) xs))))))
    (check (null result))
    (check (search "COUNTEREXAMPLE" output)))
  ;; Generator forms are evaluated exactly once:
  (let ((count 0))
    (for-all ((x (progn (incf count) (gen-integer 0 1)))) t)
    (check (= count 1)))
  ;; No capture: user variables named like the macro's internals are untouched.
  (let ((rng 7) (trial 8))
    (check (for-all ((x (gen-integer 0 3))) (and (= rng 7) (= trial 8) (<= 0 x 3)))))
  ;; The body really runs *property-trials* times:
  (let ((trials 0))
    (for-all ((x (gen-integer 0 1))) (incf trials))
    (check (= trials *property-trials*)))
  ;; Ranges beyond 31 bits are really reached (an earlier version silently stopped at 2^31):
  (let* ((rng (make-rng 11))
         (generator (gen-integer 0 (expt 10 30)))
         (samples (loop repeat 100 collect (funcall generator rng))))
    (check (every (lambda (x) (<= 0 x (expt 10 30))) samples))
    (check (some (lambda (x) (> x (expt 2 62))) samples))
    (check (> (length (remove-duplicates samples)) 95)))
  ;; Generators respect their bounds:
  (check (for-all ((x (gen-integer -5 5))
                   (xs (gen-list (gen-integer 0 3) :max-length 3)))
           (and (<= -5 x 5)
                (<= (length xs) 3)
                (every (lambda (e) (<= 0 e 3)) xs)))))

(defun buggy-maximum (list)
  "BUG: the initial value 0 is wrong when every element is negative."
  (reduce #'max list :initial-value 0))

(deftest test-induction-theorems
  ;; Example A
  (check (for-all ((n (gen-integer 0 300))) (= (sum-of-first-odds n) (* n n))))
  ;; Fast doubling agrees with the recurrence, exhaustively on 0..19, and on known values:
  (check (equal (loop for n below 20 collect (fib-doubling n))
                (loop for n below 20 collect (fib-naive n))))
  (check (= (fib-doubling 100) 354224848179261915075))
  (check (and (= (fib-doubling 0) 0) (= (fib-doubling 1) 1)))
  (check (handler-case (progn (apply #'fib-doubling '(-1)) nil) (type-error () t)))
  ;; Example B: Cassini's identity, for 500 values of n including huge integers
  (check (for-all ((n (gen-integer 1 500)))
           (= (- (* (fib-doubling (1+ n)) (fib-doubling (1- n)))
                 (expt (fib-doubling n) 2))
              (expt -1 n))))
  ;; The defining recurrence holds for the doubling implementation:
  (check (for-all ((n (gen-integer 0 2000)))
           (= (fib-doubling (+ n 2)) (+ (fib-doubling (1+ n)) (fib-doubling n)))))
  ;; Example C and friends: structural properties of lists
  (check (for-all ((xs (gen-list (gen-integer -9 9))) (ys (gen-list (gen-integer -9 9))))
           (= (length (append xs ys)) (+ (length xs) (length ys)))))
  (check (for-all ((xs (gen-list (gen-integer -9 9))))
           (equal (reverse (reverse xs)) xs)))
  (check (for-all ((xs (gen-list (gen-integer 0 5)))
                   (ys (gen-list (gen-integer 0 5)))
                   (zs (gen-list (gen-integer 0 5))))
           (equal (append xs (append ys zs)) (append (append xs ys) zs))))
  (check (for-all ((xs (gen-list (gen-integer 0 5))) (ys (gen-list (gen-integer 0 5))))
           (equal (reverse (append xs ys)) (append (reverse ys) (reverse xs)))))
  ;; Example D, exhaustively for k = 0..16:
  (check (loop for k from 0 to 16
               always (= (halving-cost (expt 2 k)) (* k (expt 2 k)))))
  ;; Property testing finds a real bug: all-negative lists expose BUGGY-MAXIMUM.
  (let* ((result t)
         (output (with-output-to-string (*standard-output*)
                   (setf result
                         (for-all ((xs (gen-list (gen-integer -9 -1) :max-length 5)))
                           (or (null xs)
                               (= (buggy-maximum xs) (apply #'max xs))))))))
    (check (null result))
    (check (search "COUNTEREXAMPLE" output)))
  ;; ...while the same property is true for lists that contain a non-negative number:
  (check (for-all ((xs (gen-list (gen-integer 0 9) :max-length 5)))
           (or (null xs) (= (buggy-maximum xs) (apply #'max xs))))))
```

## 3.8 Correctness

* `sum-of-first-odds`: a loop whose invariant is "after processing *i*, `sum` equals the sum of the first *i* odd numbers"; Example A proves that equals *i*². The property test checks the loop against the closed form for 200 random `n` in 0..300.
* `fib-pair`: by strong induction on *n*. The recursive call on ⌊n/2⌋ returns (F(k), F(k+1)) by hypothesis; the doubling identities give F(2k) and F(2k+1); for odd *n* = 2k+1 we also need F(2k+2) = F(2k) + F(2k+1), which is the `(+ c d)`. Termination: ⌊n/2⌋ < n for n ≥ 1.
* `halving-cost`: Example D proves the closed form; the loop test checks 17 values of *k* **exhaustively**.

### What property testing does and does not establish

A passing `for-all` means: *no counterexample among these 200 samples from these generators*. It cannot prove the property. Its value is that (1) it finds bugs examples miss, as `buggy-maximum` shows, because the generator produces the all-negative lists the author forgot; (2) it is **reproducible**, because the seed is fixed; (3) it is cheap enough to run on every build. The right division of labor is *proofs for the idea, enumeration for small universes, random testing for the rest*. This is the approach of QuickCheck (Claessen and Hughes, 2000), minus its **shrinking** of counterexamples (Exercise 5).

## 3.9 Complexity

| Function | Time | Note |
|---|---|---|
| `fib-naive` | Θ(φⁿ), φ ≈ 1.618 | the call tree recomputes subproblems; Chapter 91 repairs it with memoization |
| `fib-pair` / `fib-doubling` | Θ(log n) multiplications | on big integers each multiplication costs more than O(1), so wall time is superlinear in the *digits* |
| `halving-cost` | Θ(log n) calls | single recursive call |
| `sum-of-first-odds` | Θ(n) | the closed form n² is Θ(1), the point of the induction |
| `for-all` | trials × cost of body | |

## 3.10 Practical applications

Loop invariants and termination arguments (Chapter 28), the recurrences of divide-and-conquer algorithms (Chapter 31), structural induction on syntax trees for compiler correctness (Part XI), and property-based tests for every data structure in Part IV.

## 3.11 Alternatives and comparisons

| Tool | Gives | Cost |
|---|---|---|
| Hand proof by induction | certainty, insight | human effort |
| Exhaustive enumeration (Chapter 2's formulas) | certainty for a finite universe | grows combinatorially |
| Random property testing (`for-all`) | strong evidence, finds unexpected bugs | no certainty; generators must be well chosen |
| Mechanized proof (Chapter 272) | certainty, checked by machine | steep learning curve |
| Library: FiveAM `for-all`, `check-it`, `cl-quickcheck` | shrinking, richer generators | external dependencies (not used or tested here) |

## 3.12 Common mistakes

* **Proving the step but not the base** (or a base that does not reach the recursion's actual bottom).
* **Assuming what you want to prove**: the inductive hypothesis is about *k*, not *k+1*.
* **Non-well-founded recursion**: the argument does not shrink toward the base case.
* **Weak generators:** if `gen-integer` only ever returned positive numbers, `buggy-maximum` would pass. *Test the edges.*
* **Property = implementation.** Checking `(= (sum-of-first-odds n) (* n n))` is meaningful because the two sides are computed differently; a property that restates the code proves nothing.
* **Non-reproducible randomness.** Without a fixed seed, a failure on CI cannot be replayed.
* **Wrong tool for the claim.** A single `for-all` over a *finite* small domain should be an enumeration (see `test-exhaustive-nnf`).

## 3.13 Macro Verdict

| Construct | Verdict |
|---|---|
| `fib-pair`, `halving-cost`, `make-rng`, `gen-integer`, `gen-list` | **Functions.** Generators are first-class closures, which is exactly what lets users compose new ones. |
| `for-all` | **Macro earns its keep:** it binds the caller's variable names around the caller's body; single evaluation of generators, no capture (tested). |
| A `define-property` wrapper | **Not warranted.** `(deftest ... (check (for-all ...)))` already composes. |

## 3.14 Exercises

1. **(Beginner)** Prove by induction that 1 + 2 + … + n = n(n+1)/2, then test it with `for-all`.
2. **(Beginner)** Write the structural-induction proof that `(length (reverse xs))` equals `(length xs)`.
3. **(Intermediate)** Write `gen-one-of` (choose from a list) and `gen-string`, then test that `(string-upcase (string-upcase s))` equals `(string-upcase s)`.
4. **(Intermediate)** Solve T(n) = T(n−1) + n with T(0) = 0 by induction. What does the resulting growth rate say about a loop with an inner loop?
5. **(Advanced)** Add *shrinking*: when a counterexample is found, repeatedly try smaller values (shorter lists, integers closer to zero) that still fail, and report the smallest. What must a generator provide?
6. **(Advanced)** Prove the doubling identities from F(n+2) = F(n+1) + F(n) using the matrix identity [[1,1],[1,0]]ⁿ = [[F(n+1),F(n)],[F(n),F(n−1)]].
7. **(Advanced)** Show that `fib-naive` makes F(n+1)·2 − 1 calls, by induction.

## 3.15 Further reading

* Cormen, Leiserson, Rivest, and Stein, *Introduction to Algorithms*, appendix on summations and chapter 4 on recurrences.
* Graham, Knuth, and Patashnik, *Concrete Mathematics*, chapters 1 and 7.
* Claessen and Hughes, "QuickCheck: a lightweight tool for random testing of Haskell programs," *ICFP 2000*.
* Park and Miller, "Random number generators: good ones are hard to find," *Communications of the ACM* 31(10), 1988.

## 3.16 Chapter summary

* Induction proves statements about all naturals; structural induction proves statements about all values of an inductively defined type. Recursive functions are the programs that mirror those proofs.
* Recurrences count the cost of recursion; small ones are solved and verified by induction.
* A fixed-seed generator makes randomized tests reproducible, and `for-all` binds names around a property.
* Tests establish evidence. Proofs establish truth. Each has a job.

---

# Chapter 4: Predicate Logic and Quantifiers

## 4.1 Learning objectives

* extend propositional logic with predicates, equality, and the quantifiers ∀ and ∃;
* evaluate sentences in finite *models* and enumerate **every** model of a given size;
* separate what exhaustive finite checking can *refute* from what it can never *prove*;
* implement first-order **unification**, the engine behind logic programming, and test it against a brute-force oracle;
* compile quantified sentences to native Lisp, with quantified variables becoming real lexical variables, and prevent variable capture.

## 4.2 Motivation

Propositional logic cannot say "every element has a successor", "there is a least element", or "the relation is transitive". Those statements quantify over objects. Predicate logic is the language of specifications, database queries (Part XIII), type rules, program assertions (Chapter 122), and logic programming (Chapter 144). It is also where we meet the first *limits* of mechanical reasoning: validity is no longer decidable by enumeration.

## 4.3 Intuitive explanation

A **model** is a small world: a set of objects (the *domain*) and, for each predicate name, the set of tuples of objects for which it holds. `∀x φ` says φ holds no matter which object `x` names; `∃x φ` says some object makes φ hold. Over a finite domain these are just "every" and "some", and our evaluator is a transcription of that sentence into `every` and `some`.

## 4.4 Formal definition

**Syntax.** *Terms* are variables (symbols) and constants (numbers, keywords, strings). *Atomic formulas* are `(P t₁ … tₙ)` and `(= t₁ t₂)`. *Formulas* are atoms, `t`, `nil`, the propositional connectives of Chapter 2 (`not and or implies iff`), and `(forall x φ)` and `(exists x φ)`; a list of variables, `(forall (x y) φ)`, abbreviates nested quantifiers.

**Semantics.** A *model* 𝓜 = (D, I) assigns a domain D and, to each predicate P of arity n, a set I(P) ⊆ Dⁿ. An *environment* ρ maps variables to elements of D.

```text
⟦P(t1…tn)⟧ρ   = true  iff  (⟦t1⟧ρ, …, ⟦tn⟧ρ) ∈ I(P)
⟦t1 = t2⟧ρ    = true  iff  ⟦t1⟧ρ and ⟦t2⟧ρ are the same element
⟦∀x φ⟧ρ       = true  iff  ⟦φ⟧ρ[x↦d] is true for every d ∈ D
⟦∃x φ⟧ρ       = true  iff  ⟦φ⟧ρ[x↦d] is true for some d ∈ D
```

A variable occurrence is *bound* if it lies within a quantifier for that variable, otherwise *free*. A **sentence** has no free variables. A sentence is **valid** if true in every model, **satisfiable** if true in some model.

**Convention.** Classical logic assumes a *nonempty* domain. Our code does not enforce this, and a test below shows exactly what changes on the empty domain.

## 4.5 Mathematical foundations

* **Quantifier duality:** ¬∀x φ ≡ ∃x ¬φ and ¬∃x φ ≡ ∀x ¬φ.
* **Distribution:** ∀ distributes over ∧, and ∃ over ∨. ∀ does *not* distribute over ∨, nor ∃ over ∧.
* **Quantifier order:** like quantifiers commute; unlike ones do not. ∃x∀y R(x,y) implies ∀y∃x R(x,y), not conversely. This is the difference between "someone loves everyone" and "everyone is loved by someone".
* **Counting models:** over a domain of size n, a unary predicate has 2ⁿ interpretations and a binary predicate 2^(n²). A signature with one unary and one binary predicate has 2ⁿ·2^(n²) models of size n: 64 for n=2, 4,096 for n=3.
* **Limits (established results).** Gödel's completeness theorem: a sentence is valid iff it has a proof. Church and Turing (1936): validity of first-order sentences is *undecidable*, only semi-decidable. No finite enumeration can establish validity. Some satisfiable sentences have *only infinite* models (below), so searching small models can also fail to find satisfiability.

## 4.6 How it works: pseudocode

```text
EVAL(φ, 𝓜, ρ):
    φ = P(t1..tn):  return (VALUE(t1,ρ), …, VALUE(tn,ρ)) ∈ I(P)
    φ = (t1 = t2):  return VALUE(t1,ρ) = VALUE(t2,ρ)
    φ = ¬ψ, ψ∧χ, …: as in Chapter 2
    φ = ∀x ψ:       return for all d in D: EVAL(ψ, 𝓜, ρ[x↦d])
    φ = ∃x ψ:       return for some d in D: EVAL(ψ, 𝓜, ρ[x↦d])

UNIFY(a, b, θ):     -- find a substitution θ making a and b equal
    a ← WALK(a, θ);  b ← WALK(b, θ)
    if a = b:                         return θ
    if a is a variable:               return FAIL if a occurs in b, else θ ∪ {a ↦ b}
    if b is a variable:               symmetric
    if both are compound:             return UNIFY(rest a, rest b, UNIFY(first a, first b, θ))
    otherwise:                        return FAIL
```

## 4.7 Common Lisp implementation: models and the interpreter

```lisp
;;; [tested] foundations/ch04-predicate-logic.lisp
(in-package :cs)

(defstruct (model (:constructor make-model (domain relations)))
  "DOMAIN is a list of objects. RELATIONS is an alist (predicate . list-of-tuples)."
  domain relations)

(defun holds-p (model predicate &rest arguments)
  "True if ARGUMENTS (a tuple) is in the interpretation of PREDICATE."
  (let ((entry (assoc predicate (model-relations model))))
    (unless entry (error "Unknown predicate ~S" predicate))
    (and (member arguments (cdr entry) :test #'equal) t)))

(defun term-value (term environment)
  (cond ((or (numberp term) (keywordp term) (stringp term)) term)
        ((symbolp term)
         (let ((binding (assoc term environment)))
           (unless binding (error "Free variable ~S" term))
           (cdr binding)))
        (t (error "Not a term: ~S" term))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun quantifier-variables (spec)
    "The list of variables bound by a quantifier spec: X or (X Y ...)."
    (if (listp spec) spec (list spec))))

(defun evaluate-sentence (formula model &optional environment)
  "The truth value (exactly T or NIL) of FORMULA in MODEL under ENVIRONMENT."
  (cond
    ((null formula) nil)
    ((eq formula t) t)
    ((consp formula)
     (destructuring-bind (head &rest args) formula
       (labels ((value (f &optional (env environment))
                  (evaluate-sentence f model env))
                (quantify (kind variables body env)
                  (if (null variables)
                      (value body env)
                      (let ((results
                              (lambda (d)
                                (quantify kind (rest variables) body
                                          (acons (first variables) d env)))))
                        (ecase kind
                          (:all (every results (model-domain model)))
                          (:some (and (some results (model-domain model)) t)))))))
         (case head
           (not     (not (value (first args))))
           (and     (every #'value args))
           (or      (and (some #'value args) t))
           (implies (or (not (value (first args))) (value (second args))))
           (iff     (eq (value (first args)) (value (second args))))
           (=       (and (equal (term-value (first args) environment)
                                (term-value (second args) environment))
                         t))
           (forall  (quantify :all (quantifier-variables (first args)) (second args) environment))
           (exists  (quantify :some (quantifier-variables (first args)) (second args) environment))
           (t (apply #'holds-p model head
                     (mapcar (lambda (term) (term-value term environment)) args)))))))
    (t (error "Not a formula: ~S" formula))))
```

### Free variables, and enumerating all models

```lisp
;;; [tested] foundations/ch04-predicate-logic.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun formula-free-variables (formula &optional bound)
    "Free variables of a predicate-logic FORMULA, in order of first appearance."
    (if (atom formula)
        '()
        (case (first formula)
          ((forall exists)
           (formula-free-variables
            (third formula)
            (append (quantifier-variables (second formula)) bound)))
          ((not and or implies iff)
           (remove-duplicates
            (loop for f in (rest formula) append (formula-free-variables f bound))
            :from-end t))
          (t (remove-duplicates
              (loop for term in (rest formula)
                    when (and (symbolp term) term (not (keywordp term))
                              (not (member term bound)))
                      collect term)
              :from-end t))))))

(defun subsets (list)
  "Every subset of LIST (a list of 2^n lists)."
  (if (null list)
      (list '())
      (let ((rest (subsets (rest list))))
        (append rest (mapcar (lambda (s) (cons (first list) s)) rest)))))

(defun tuples-of (domain arity)
  "Every list of length ARITY over DOMAIN."
  (if (zerop arity)
      (list '())
      (loop for d in domain
            append (mapcar (lambda (tuple) (cons d tuple))
                           (tuples-of domain (1- arity))))))

(defun all-relation-sets (domain signature)
  (if (null signature)
      (list '())
      (let ((tuples (tuples-of domain (cdr (first signature))))
            (rest (all-relation-sets domain (rest signature))))
        (loop for subset in (subsets tuples)
              append (loop for more in rest
                           collect (cons (cons (car (first signature)) subset) more))))))

(defun all-models (domain signature)
  "EVERY model over DOMAIN for SIGNATURE, an alist (predicate . arity)."
  (mapcar (lambda (relations) (make-model domain relations))
          (all-relation-sets domain signature)))

(defun models-of-size (n signature)
  (all-models (loop for i below n collect i) signature))

(defun valid-over-p (formula models)
  (every (lambda (m) (evaluate-sentence formula m)) models))

(defun find-countermodel (formula models)
  "A model in MODELS where FORMULA is false, or NIL."
  (find-if-not (lambda (m) (evaluate-sentence formula m)) models))

(defun equivalent-over-p (a b models)
  (every (lambda (m) (eq (evaluate-sentence a m) (evaluate-sentence b m))) models))
```

### Tests: the quantifier laws, over every model of sizes 0 to 3

```lisp
;;; [tested] foundations/ch04-predicate-logic.lisp
(defun unary-models (n) (models-of-size n '((p . 1) (q . 1))))
(defun binary-models (n) (models-of-size n '((r . 2))))

(deftest test-models-and-evaluation
  (let ((m (make-model '(1 2 3) '((less (1 2) (1 3) (2 3))))))
    (check (holds-p m 'less 1 2))
    (check (not (holds-p m 'less 2 1)))
    (check (not (evaluate-sentence '(forall x (exists y (less x y))) m)))   ; 3 has no successor
    (check (evaluate-sentence '(exists x (forall y (or (= x y) (less x y)))) m)) ; 1 is least
    (check (evaluate-sentence '(forall (x y) (implies (less x y) (not (less y x)))) m))
    (check (evaluate-sentence '(less 1 3) m))                               ; constants
    (check (handler-case (progn (evaluate-sentence '(less x 1) m) nil) (error () t))) ; free var
    (check (handler-case (progn (evaluate-sentence '(unknown 1) m) nil) (error () t)))
    (check (equal (formula-free-variables '(and (p x) (forall y (r x y z)))) '(x z))))
  ;; The empty domain: forall is vacuously true, exists is false.
  (let ((empty (make-model '() '((p)))))
    (check (evaluate-sentence '(forall x (p x)) empty))
    (check (not (evaluate-sentence '(exists x (p x)) empty)))))

(deftest test-model-counting
  (check (= (length (models-of-size 0 '((p . 1)))) 1))
  (check (= (length (models-of-size 2 '((p . 1) (r . 2)))) 64))        ; 2^2 * 2^4
  (check (= (length (models-of-size 3 '((p . 1) (r . 2)))) 4096))      ; 2^3 * 2^9
  (check (= (length (tuples-of '(a b c) 2)) 9)))

(deftest test-quantifier-laws
  (dolist (n '(1 2 3))
    (let ((u (unary-models n)) (b (binary-models n)))
      ;; duality
      (check (equivalent-over-p '(not (forall x (p x))) '(exists x (not (p x))) u))
      (check (equivalent-over-p '(not (exists x (p x))) '(forall x (not (p x))) u))
      ;; distribution
      (check (equivalent-over-p '(forall x (and (p x) (q x)))
                                '(and (forall x (p x)) (forall x (q x))) u))
      (check (equivalent-over-p '(exists x (or (p x) (q x)))
                                '(or (exists x (p x)) (exists x (q x))) u))
      ;; like quantifiers commute
      (check (equivalent-over-p '(forall x (forall y (r x y))) '(forall y (forall x (r x y))) b))
      (check (equivalent-over-p '(exists x (exists y (r x y))) '(exists y (exists x (r x y))) b))
      ;; exists-forall implies forall-exists
      (check (valid-over-p '(implies (exists x (forall y (r x y))) (forall y (exists x (r x y)))) b))
      ;; for nonempty domains, forall implies exists
      (check (valid-over-p '(implies (forall x (p x)) (exists x (p x))) u))))
  ;; ... but not for the empty domain:
  (check (not (valid-over-p '(implies (forall x (p x)) (exists x (p x))) (unary-models 0)))))

(deftest test-non-laws-have-countermodels
  (let ((u (unary-models 2)) (b (binary-models 2)))
    ;; forall does not distribute over or
    (check (find-countermodel '(iff (forall x (or (p x) (q x)))
                                    (or (forall x (p x)) (forall x (q x))))
                              u))
    ;; exists does not distribute over and
    (check (find-countermodel '(iff (exists x (and (p x) (q x)))
                                    (and (exists x (p x)) (exists x (q x))))
                              u))
    ;; the converse of exists-forall => forall-exists fails; one countermodel is the loop-only relation
    (let ((counter (find-countermodel
                    '(implies (forall y (exists x (r x y))) (exists x (forall y (r x y))))
                    b)))
      ;; Several relations qualify; the first one found must satisfy the premise and
      ;; falsify the conclusion, whichever it is:
      (check counter)
      (check (evaluate-sentence '(forall y (exists x (r x y))) counter))
      (check (not (evaluate-sentence '(exists x (forall y (r x y))) counter))))
    ;; The loop-only relation is one such countermodel:
    (let ((identity (make-model '(0 1) '((r (0 0) (1 1))))))
      (check (evaluate-sentence '(forall y (exists x (r x y))) identity))
      (check (not (evaluate-sentence '(exists x (forall y (r x y))) identity))))))

(deftest test-equality-expresses-size
  ;; "there are at least two objects" is true exactly in models of size >= 2.
  (loop for n from 0 to 3
        do (check (eq (evaluate-sentence '(exists (x y) (not (= x y))) (first (unary-models n)))
                      (>= n 2))))
  ;; "exactly one object" is true exactly in models of size 1.
  (loop for n from 0 to 3
        do (check (eq (evaluate-sentence '(exists x (forall y (= x y))) (first (unary-models n)))
                      (= n 1)))))

(deftest test-sentence-with-only-infinite-models
  ;; Irreflexive + transitive + every element has a successor.
  ;; Satisfiable over the naturals with <, but by NO finite model.
  (let ((infinite-only '(and (forall x (not (r x x)))
                             (forall (x y z) (implies (and (r x y) (r y z)) (r x z)))
                             (forall x (exists y (r x y))))))
    (check (not (find-if (lambda (m) (evaluate-sentence infinite-only m))
                         (append (binary-models 1) (binary-models 2) (binary-models 3)))))
    ;; Sanity: the same sentence IS true of < on a long initial segment, except that
    ;; the last element lacks a successor, which is exactly the obstruction.
    (let ((m (make-model '(0 1 2 3) `((r ,@(loop for i below 4 append
                                                 (loop for j from (1+ i) below 4
                                                       collect (list i j))))))))
      (check (not (evaluate-sentence infinite-only m)))
      (check (evaluate-sentence '(and (forall x (not (r x x)))
                                      (forall (x y z) (implies (and (r x y) (r y z)) (r x z))))
                                m)))))
```

## 4.8 The macro: compiling sentences

As in Chapter 2, interpretation walks the formula for every model. A macro can compile a sentence into a native function of the model, where each quantified variable is an ordinary Lisp variable bound by `lambda`. Three things happen at *expansion* time: closedness (no free variables), predicate arities against a declared signature, and that no bound variable is a Lisp constant such as `pi` or `t`.

The model parameter of the generated function is a **gensym**. If it were a plain symbol such as `model`, a sentence quantifying over a variable *named* `model` would silently capture it (Chapter 17). A test below uses exactly that name.

```lisp
;;; [tested] foundations/ch04-predicate-logic.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun check-sentence (name signature formula)
    "Signal an error unless FORMULA is a closed sentence that uses only the predicates
in SIGNATURE (an alist predicate . arity), with the right arities, and binds no constants."
    (let ((free (formula-free-variables formula)))
      (when free
        (error "~S: free variables ~S in ~S" name free formula)))
    (labels ((walk (f)
               (cond ((or (null f) (eq f t)))
                     ((atom f) (error "~S: not a formula: ~S" name f))
                     (t (destructuring-bind (head &rest args) f
                          (case head
                            ((not and or implies iff) (mapc #'walk args))
                            ((forall exists)
                             (dolist (v (quantifier-variables (first args)))
                               (when (or (not (symbolp v)) (constantp v) (keywordp v))
                                 (error "~S: ~S cannot be a bound variable" name v)))
                             (walk (second args)))
                            (=  (unless (= (length args) 2)
                                  (error "~S: = takes two arguments: ~S" name f)))
                            (t (let ((entry (assoc head signature)))
                                 (unless entry
                                   (error "~S: unknown predicate ~S" name head))
                                 (unless (= (cdr entry) (length args))
                                   (error "~S: ~S has arity ~D, used with ~D arguments"
                                          name head (cdr entry) (length args)))))))))))
      (walk formula)))

  (defun sentence-form (formula model)
    "Lisp code computing the truth of FORMULA in the model held by the variable MODEL."
    (cond
      ((null formula) nil)
      ((eq formula t) t)
      (t (destructuring-bind (head &rest args) formula
           (flet ((sub (f) (sentence-form f model)))
             (case head
               (not     `(not ,(sub (first args))))
               (and     `(and ,@(mapcar #'sub args)))
               (or      `(or ,@(mapcar #'sub args)))
               (implies `(or (not ,(sub (first args))) ,(sub (second args))))
               (iff     `(eq (not ,(sub (first args))) (not ,(sub (second args)))))
               (=       `(equal ,(first args) ,(second args)))
               ((forall exists)
                (let ((body (sub (second args))))
                  (dolist (v (reverse (quantifier-variables (first args))) body)
                    (setf body
                          `(,(if (eq head 'forall) 'every 'some)
                            (lambda (,v) (declare (ignorable ,v)) ,body)
                            (model-domain ,model))))))
               (t `(holds-p ,model ',head ,@args)))))))))

(defmacro define-sentence (name signature formula)
  "Define NAME as a compiled function of a model returning the truth of the sentence
FORMULA. Closedness, predicate arities and bound variables are checked at macroexpansion."
  (check-sentence name signature formula)
  (let ((model (gensym "MODEL")))
    `(defun ,name (,model)
       (not (not ,(sentence-form formula model))))))

(define-sentence serial-p ((r . 2)) (forall x (exists y (r x y))))
(define-sentence transitive-sentence-p ((r . 2))
  (forall (x y z) (implies (and (r x y) (r y z)) (r x z))))
(define-sentence has-least-element-p ((r . 2))
  (exists x (forall y (or (= x y) (r x y)))))
(define-sentence variable-named-model ((p . 1)) (forall model (p model)))   ; capture test
(define-sentence some-p-and-some-q ((p . 1) (q . 1)) (and (exists x (p x)) (exists x (q x))))

(deftest test-compiled-sentences
  (flet ((agree (function sentence models)
           (every (lambda (m)
                    (eq (funcall function m) (evaluate-sentence sentence m)))
                  models)))
    (dolist (n '(0 1 2 3))
      (let ((b (binary-models n)) (u (unary-models n)))
        (check (agree #'serial-p '(forall x (exists y (r x y))) b))
        (check (agree #'transitive-sentence-p
                      '(forall (x y z) (implies (and (r x y) (r y z)) (r x z))) b))
        (check (agree #'has-least-element-p '(exists x (forall y (or (= x y) (r x y)))) b))
        (check (agree #'some-p-and-some-q '(and (exists x (p x)) (exists x (q x))) u)))))
  ;; No capture: a user variable named MODEL still ranges over the domain.
  (check (funcall #'variable-named-model (make-model '(0 1) '((p (0) (1))))))
  (check (not (funcall #'variable-named-model (make-model '(0 1) '((p (0)))))))
  ;; Compile-time analysis
  (flet ((rejected (form) (handler-case (progn (macroexpand-1 form) nil) (error () t))))
    (check (rejected '(define-sentence bad ((p . 1)) (p x))))                  ; free variable
    (check (rejected '(define-sentence bad ((p . 1)) (forall x (q x)))))       ; unknown predicate
    (check (rejected '(define-sentence bad ((p . 1)) (forall x (p x x)))))     ; wrong arity
    (check (rejected '(define-sentence bad ((p . 1)) (forall pi (p pi)))))     ; binds a constant
    (check (not (rejected '(define-sentence fine ((p . 1)) (exists x (p x))))))))
```

## 4.9 First-order unification

Unification asks: given two terms containing variables (symbols starting with `?`), is there a *substitution* that makes them identical? It is the matching step of resolution, of Prolog, of type inference (Chapter 118), and of the Datalog engine in Chapter 144.

```lisp
;;; [tested] foundations/ch04-predicate-logic.lisp
(defun logic-variable-p (x)
  (and (symbolp x)
       (> (length (symbol-name x)) 1)
       (char= (char (symbol-name x) 0) #\?)))

(defun walk-binding (term bindings)
  "Follow variable-to-variable chains in BINDINGS."
  (loop while (and (logic-variable-p term) (assoc term bindings))
        do (setf term (cdr (assoc term bindings))))
  term)

(defun occurs-p (variable term bindings)
  (let ((term (walk-binding term bindings)))
    (cond ((eq term variable) t)
          ((consp term) (or (occurs-p variable (car term) bindings)
                            (occurs-p variable (cdr term) bindings)))
          (t nil))))

(defun unify (a b &optional (bindings '()))
  "A substitution (alist) extending BINDINGS that makes A and B equal, or :FAIL.
Performs the occurs check, so ?x does not unify with (f ?x)."
  (if (eq bindings :fail)
      :fail
      (let ((a (walk-binding a bindings))
            (b (walk-binding b bindings)))
        (cond ((and (atom a) (atom b) (equal a b)) bindings)
              ((logic-variable-p a)
               (if (occurs-p a b bindings) :fail (acons a b bindings)))
              ((logic-variable-p b)
               (if (occurs-p b a bindings) :fail (acons b a bindings)))
              ((and (consp a) (consp b))
               (unify (cdr a) (cdr b) (unify (car a) (car b) bindings)))
              (t :fail)))))

(defun resolve (term bindings)
  "TERM with every bound variable replaced, recursively."
  (let ((term (walk-binding term bindings)))
    (if (consp term)
        (cons (resolve (car term) bindings) (resolve (cdr term) bindings))
        term)))

(defun gen-term (&optional (depth 2))
  "A generator of random terms over constants a, b, variables ?x ?y ?z, f/1 and g/2."
  (lambda (rng)
    (labels ((term (d)
               (case (random-below rng (if (zerop d) 5 8))
                 (0 'a) (1 'b) (2 '?x) (3 '?y) (4 '?z)
                 (5 (list 'f (term (1- d))))
                 (6 (list 'g (term (1- d)) (term (1- d))))
                 (t (list 'g (term (1- d)) 'a)))))
      (term depth))))

(defun ground-substitutions ()
  "All 27 ways to map ?x ?y ?z to the ground terms a, b, (f a)."
  (let ((pool '(a b (f a))))
    (loop for x in pool
          append (loop for y in pool
                       append (loop for z in pool
                                    collect (list (cons '?x x) (cons '?y y) (cons '?z z)))))))

(deftest test-unification-examples
  (check (equal (resolve '(f ?x) (unify '(f ?x) '(f a))) '(f a)))
  (check (eq (unify '?x '(f ?x)) :fail))                                  ; occurs check
  (check (eq (unify '(f ?x ?x) '(f a b)) :fail))                          ; inconsistent
  (check (equal (resolve '(g ?x (f ?y)) (unify '(g ?x (f ?y)) '(g (f a) ?z)))
                '(g (f a) (f ?y))))
  (check (not (eq (unify 'a 'a) :fail)))
  (check (eq (unify 'a 'b) :fail))
  (check (eq (unify '(f a) '(g a)) :fail))
  ;; Chains: ?x = ?y, ?y = a  =>  ?x resolves to a
  (check (eq (resolve '?x (unify '?y 'a (unify '?x '?y))) 'a)))

(deftest test-unification-properties
  ;; Soundness: whenever UNIFY succeeds, the resolved terms are equal.
  (check (for-all ((s (gen-term 3)) (u (gen-term 3)))
           (let ((r (unify s u)))
             (or (eq r :fail) (equal (resolve s r) (resolve u r))))))
  ;; Symmetry: success does not depend on argument order.
  (check (for-all ((s (gen-term 3)) (u (gen-term 3)))
           (eq (eq (unify s u) :fail) (eq (unify u s) :fail))))
  ;; Completeness against a brute-force oracle: if UNIFY fails, then NO assignment of
  ;; ground terms to the variables makes the two terms equal.
  (check (for-all ((s (gen-term 3)) (u (gen-term 3)))
           (or (not (eq (unify s u) :fail))
               (notany (lambda (sigma) (equal (resolve s sigma) (resolve u sigma)))
                       (ground-substitutions))))))
```

## 4.10 Correctness

*Evaluator.* Each clause is the definition in §4.4; the quantifier clauses are induction on the list of bound variables. *Compiled sentences.* `sentence-form` is a structural-recursion translation preserving meaning, and the tests compare it with the evaluator on **every** model of sizes 0–3 for four sentences (about 4,700 model-sentence pairs). *Unification.* Soundness: each `acons` adds a binding that is consistent with all earlier ones, and the occurs check guarantees `resolve` terminates (no variable's value contains itself). The completeness test is only a *relative* statement: it cannot see substitutions that use terms outside the pool of three ground terms, though a most general unifier, when one exists, covers all of them (Robinson, 1965).

## 4.11 Complexity

| Operation | Cost |
|---|---|
| `evaluate-sentence` with k nested quantifiers, domain size n, body size s | O(nᵏ · s) |
| Enumerating all models | 2^(Σ n^arity) models: grows doubly exponentially in the arity |
| `unify` | worst case exponential in term size on pathological input, because `resolve` can expand shared subterms; linear-time algorithms exist (Paterson and Wegman, 1978) |

Checking a *fixed* sentence on a finite model is cheap in the size of the model; the exponent is the sentence's quantifier depth. This is why query languages (Part XIII), which are essentially first-order logic on finite models, are practical.

## 4.12 Practical applications

SQL's `WHERE` clauses with `EXISTS` and `NOT EXISTS` are first-order sentences over finite models (Chapter 134). Integrity constraints, access-control policies, and static-analysis rules are quantified formulas. Unification powers Prolog, type inference, theorem provers, and the rule matcher of Chapter 144.

## 4.13 Alternatives and comparisons

| Method | Gives | Limit |
|---|---|---|
| Finite model enumeration (here) | refutation, finite satisfiability | cannot prove validity; blind to infinite-only sentences |
| Resolution / tableau provers | proofs of validity (semi-decision) | may not terminate on invalid sentences |
| SMT solvers | decision for useful decidable fragments | restricted theories |
| Interactive provers (Chapter 272) | machine-checked proofs | human effort |

## 4.14 Common mistakes

* **Treating bounded checking as proof.** Passing every model up to size 3 does not make a sentence valid. The infinite-only sentence is the standing counterexample.
* **Scope confusion.** `∀x (P(x) ∨ Q)` and `(∀x P(x)) ∨ Q` coincide only when `x` is not free in `Q`.
* **`∀` with `∧` versus `→`.** `∀x (P(x) → Q(x))` says "every P is Q"; `∀x (P(x) ∧ Q(x))` says "everything is both". Likewise `∃x (P(x) ∧ Q(x))` is the right reading of "some P is Q", and `∃x (P(x) → Q(x))` is true whenever anything fails `P`.
* **Forgetting the empty domain.** It breaks `∀ ⇒ ∃` (tested).
* **Variable capture in generated code,** fixed here with a gensym and checked by a test.

## 4.15 Macro Verdict

| Construct | Verdict |
|---|---|
| `evaluate-sentence`, models, enumeration, `unify`, `resolve` | **Functions.** Sentences are data, often built at runtime. |
| `check-sentence`, `sentence-form` | **Functions** called by the macro: analysis and generation stay testable without expanding anything. |
| `define-sentence` | **Macro earns its keep:** binds caller-named variables as real lexical variables, defines a name, and analyzes at compile time. |
| `forall`/`exists` as Lisp macros | **Not warranted:** `every` and `some` with a `lambda` say the same thing. |

## 4.16 Exercises

1. **(Beginner)** Write the sentence "every element has exactly one successor" and evaluate it in a model of your own.
2. **(Beginner)** Why is `(exists x (implies (p x) (q x)))` true in every model where some object fails `p`? Test it.
3. **(Intermediate)** Add *function symbols* to terms, such as `(plus x y)` interpreted by a Lisp function stored in the model. What must `check-sentence` now verify?
4. **(Intermediate)** Write a sentence true exactly in models of size at least 3, and another true exactly in models of size at most 2. Verify over sizes 0–4.
5. **(Intermediate)** Find, by exhaustive search over models of size ≤ 3, a sentence in the signature ((r . 2)) that is satisfiable but not valid and whose smallest model has size 3.
6. **(Advanced)** Implement `match-pattern`-style *one-way* matching as a special case of `unify`, and explain why Datalog evaluation (Chapter 144) can use it.
7. **(Advanced)** Add *shrinking* of counterexample terms to the unifier properties (Exercise 3.5 of Chapter 3).

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 4.17 Further reading

* Enderton, *A Mathematical Introduction to Logic*, chapter 2.
* Huth and Ryan, *Logic in Computer Science*, chapter 2.
* Robinson, "A machine-oriented logic based on the resolution principle," *Journal of the ACM* 12(1), 1965.
* Paterson and Wegman, "Linear unification," *Journal of Computer and System Sciences* 16(2), 1978.
* Church, "A note on the Entscheidungsproblem," *Journal of Symbolic Logic* 1, 1936.
* Abelson and Sussman, *SICP*, §4.4 (a logic programming language).

## 4.18 Chapter summary

* Predicate logic adds objects, predicates, equality, and quantifiers; over finite models, quantifiers are `every` and `some`.
* Exhaustive enumeration of all small models can *refute* quantifier laws (and found real countermodels), but it cannot prove validity, which is undecidable.
* A sentence can have only infinite models, so finite search is blind to it.
* Quantified sentences compile to native Lisp with the model parameter as a gensym, which is what keeps user variables safe.
* Unification, with the occurs check, is tested against a brute-force oracle.

---

# Chapter 5: Sets, Relations, and Functions

## 5.1 Learning objectives

* define sets, relations, and functions in terms of one another;
* implement set algebra, relation properties, closures, equivalence classes, and function properties;
* **verify classical counts by enumeration**: Bell numbers, labeled partial orders, and the pigeonhole principle;
* cross-check a hand-written implementation against a *second, independent* one built from the logic of Chapter 4.

## 5.2 Motivation

Every data structure in Part IV is a representation of a set, a relation, or a function. A hash table is a finite function. A graph is a relation. A type is a set of values. Equivalence relations are how we say "same for our purposes", and closures are how we compute reachability.

## 5.3 Intuitive explanation

A **set** is a collection without order or repetition. A **relation** from A to B is a set of pairs, a way of saying which `a` goes with which `b`. A **function** is a relation in which each `a` goes with exactly one `b`. An **equivalence relation** sorts a set into groups of "alike" elements; a **partial order** arranges elements so that some are "below" others, and some pairs are simply incomparable.

## 5.4 Formal definition

* A *relation* on A is R ⊆ A × A. R is **reflexive** if ∀a (a,a)∈R; **symmetric** if (a,b)∈R ⇒ (b,a)∈R; **transitive** if (a,b),(b,c)∈R ⇒ (a,c)∈R; **antisymmetric** if (a,b),(b,a)∈R ⇒ a=b.
* An **equivalence relation** is reflexive, symmetric, and transitive. A **partial order** is reflexive, antisymmetric, and transitive.
* A **function** f: A → B is a relation with, for each a∈A, exactly one b with (a,b)∈f. It is **injective** if distinct inputs give distinct outputs, **surjective** if every b is hit, **bijective** if both.
* The **transitive closure** R⁺ is the smallest transitive relation containing R.

## 5.5 Mathematical foundations

* |P(A)| = 2ⁿ; |A × B| = |A||B|; the number of relations on an n-set is 2^(n²).
* The number of functions A → B is |B|^|A|. Injections from a k-set to an n-set: n!/(n−k)!. Bijections of an n-set: n!. Surjections from a 4-set onto a 3-set: 3!·S(4,3) = 36.
* **Pigeonhole principle:** no injection exists from a larger finite set to a smaller one.
* **Equivalence relations on A correspond one-to-one with partitions of A** (the classes). Their number is the **Bell number**: 1, 2, 5, 15, 52, … for n = 1, 2, 3, 4, 5.
* The number of labeled partial orders on n elements is 1, 3, 19, 219, 4231, … (known sequence).
* Set algebra obeys De Morgan, distributive, and absorption laws.

## 5.6 How it works: pseudocode

```text
TRANSITIVE-CLOSURE(R):
    C ← R
    repeat
        N ← { (a, c) : (a, b) ∈ C and (b, c) ∈ C }
        if N ⊆ C: return C
        C ← C ∪ N

EQUIVALENCE-CLASSES(R, A):
    for each a in A: class(a) ← { b ∈ A : (a, b) ∈ R }
    return the distinct classes
```

## 5.7 Common Lisp implementation

Relations are lists of two-element lists `(a b)`, exactly the tuples of Chapter 4's models, which is what makes the cross-check in §5.9 almost free. Names avoid the standard `union`, `intersection`, and `set-difference`, whose result order is unspecified and which we do not redefine.

```lisp
;;; [tested] foundations/ch05-sets-relations-functions.lisp
(in-package :cs)

;;; ---- sets, as duplicate-free lists compared with EQUAL ----
(defun make-set (list)
  (remove-duplicates list :test #'equal :from-end t))

(defun set-equal-p (a b)
  (and (subsetp a b :test #'equal) (subsetp b a :test #'equal)))

(defun union-of (a b) (make-set (append a b)))

(defun intersection-of (a b)
  (remove-if-not (lambda (x) (member x b :test #'equal)) a))

(defun difference-of (a b)
  (remove-if (lambda (x) (member x b :test #'equal)) a))

(defun complement-in (universe a) (difference-of universe a))

(defun cartesian-product (a b)
  (loop for x in a append (loop for y in b collect (list x y))))

;;; ---- relations, as lists of (a b) ----
(defun related-p (relation a b)
  (and (member (list a b) relation :test #'equal) t))

(defun relation-reflexive-p (relation domain)
  (every (lambda (a) (related-p relation a a)) domain))

(defun relation-symmetric-p (relation)
  (every (lambda (pair) (related-p relation (second pair) (first pair))) relation))

(defun relation-transitive-p (relation)
  (every (lambda (p)
           (every (lambda (q)
                    (or (not (equal (second p) (first q)))
                        (related-p relation (first p) (second q))))
                  relation))
         relation))

(defun relation-antisymmetric-p (relation)
  (every (lambda (p)
           (or (equal (first p) (second p))
               (not (related-p relation (second p) (first p)))))
         relation))

(defun equivalence-relation-p (relation domain)
  (and (relation-reflexive-p relation domain)
       (relation-symmetric-p relation)
       (relation-transitive-p relation)))

(defun partial-order-p (relation domain)
  (and (relation-reflexive-p relation domain)
       (relation-antisymmetric-p relation)
       (relation-transitive-p relation)))

(defun transitive-closure (relation)
  "The smallest transitive relation containing RELATION (iterate to a fixed point)."
  (let ((closure (make-set relation)))
    (loop
      (let* ((new (loop for p in closure
                        append (loop for q in closure
                                     when (equal (second p) (first q))
                                       collect (list (first p) (second q)))))
             (extended (union-of closure new)))
        (when (= (length extended) (length closure))
          (return closure))
        (setf closure extended)))))

(defun equivalence-classes (relation domain)
  "The classes of an equivalence RELATION on DOMAIN, in order of first element."
  (let ((classes '()))
    (dolist (a domain (nreverse classes))
      (pushnew (remove-if-not (lambda (b) (related-p relation a b)) domain)
               classes :test #'set-equal-p))))

;;; ---- functions, as alists (input . output) ----
(defun all-functions (domain codomain)
  "EVERY function from DOMAIN to CODOMAIN (|codomain|^|domain| of them)."
  (if (null domain)
      (list '())
      (let ((rest (all-functions (rest domain) codomain)))
        (loop for b in codomain
              append (mapcar (lambda (f) (acons (first domain) b f)) rest)))))

(defun function-injective-p (f)
  (let ((outputs (mapcar #'cdr f)))
    (= (length outputs) (length (remove-duplicates outputs :test #'equal)))))

(defun function-surjective-p (f codomain)
  (every (lambda (b) (member b f :key #'cdr :test #'equal)) codomain))

(defun function-bijective-p (f codomain)
  (and (function-injective-p f) (function-surjective-p f codomain)))

(defun compose-functions (g f)
  "g after f, for alists: (a . (g (f a)))."
  (mapcar (lambda (pair) (cons (car pair) (cdr (assoc (cdr pair) g :test #'equal)))) f))

(defun invert-function (f)
  "The inverse of a BIJECTIVE F."
  (mapcar (lambda (pair) (cons (cdr pair) (car pair))) f))

(defun function-as-relation (f)
  (mapcar (lambda (pair) (list (car pair) (cdr pair))) f))

(defun relation-functional-p (relation domain)
  "Each element of DOMAIN is related to exactly one element."
  (every (lambda (a) (= 1 (count a relation :key #'first :test #'equal))) domain))
```

### Tests: laws over *all* subsets, counts by enumeration

```lisp
;;; [tested] foundations/ch05-sets-relations-functions.lisp
(defun count-if-all (predicate sequence)
  (count-if predicate sequence))

(deftest test-set-algebra-exhaustive
  (let* ((universe '(0 1 2))
         (all (subsets universe)))
    (check (= (length all) 8))
    ;; every triple of subsets of a 3-element universe: 8^3 = 512 cases
    (dolist (a all)
      (dolist (b all)
        (check (set-equal-p (complement-in universe (union-of a b))
                            (intersection-of (complement-in universe a)
                                             (complement-in universe b))))      ; De Morgan
        (check (set-equal-p (complement-in universe (intersection-of a b))
                            (union-of (complement-in universe a)
                                      (complement-in universe b))))
        (check (set-equal-p a (intersection-of a (union-of a b))))               ; absorption
        (dolist (c all)
          (check (set-equal-p (intersection-of a (union-of b c))
                              (union-of (intersection-of a b) (intersection-of a c)))))))
    (check (= (length (cartesian-product '(1 2 3) '(a b))) 6))
    (check (= (length (subsets '(1 2 3 4 5))) 32))
    (check (equal (make-set '(1 2 1 3 2)) '(1 2 3)))))

(deftest test-relation-properties
  (let ((d '(1 2 3)))
    (check (partial-order-p '((1 1) (2 2) (3 3) (1 2) (1 3) (2 3)) d))
    (check (equivalence-relation-p '((1 1) (2 2) (3 3) (1 2) (2 1)) d))
    (check (not (relation-transitive-p '((1 2) (2 3)))))
    (check (relation-transitive-p (transitive-closure '((1 2) (2 3)))))
    (check (set-equal-p (transitive-closure '((1 2) (2 3) (3 4)))
                        '((1 2) (2 3) (3 4) (1 3) (2 4) (1 4))))
    (check (equal (equivalence-classes '((1 1) (2 2) (3 3) (1 2) (2 1)) d) '((1 2) (3))))
    (check (null (transitive-closure '())))))

(deftest test-transitive-closure-is-the-smallest
  ;; For EVERY relation on a 3-element set (512 of them): the closure contains R, is
  ;; transitive, and is contained in every transitive relation that contains R.
  (let* ((domain '(0 1 2))
         (pairs (cartesian-product domain domain))
         (relations (subsets pairs))
         (transitive (remove-if-not #'relation-transitive-p relations)))
    (check (= (length relations) 512))
    (dolist (r relations)
      (let ((closure (transitive-closure r)))
        (check (subsetp r closure :test #'equal))
        (check (relation-transitive-p closure))
        (check (every (lambda (s) (or (not (subsetp r s :test #'equal))
                                      (subsetp closure s :test #'equal)))
                      transitive))))))

(deftest test-function-counts
  (check (= (length (all-functions '(1 2 3) '(a b))) 8))                  ; 2^3
  (check (= (length (all-functions '(1 2) '(a b c))) 9))                  ; 3^2
  (check (= (length (all-functions '() '(a b))) 1))                       ; the empty function
  (check (= (count-if #'function-injective-p (all-functions '(1 2 3) '(a b c d e))) 60))
  (check (= (count-if (lambda (f) (function-bijective-p f '(a b c d)))
                      (all-functions '(1 2 3 4) '(a b c d)))
            24))
  (check (= (count-if (lambda (f) (function-surjective-p f '(a b c)))
                      (all-functions '(1 2 3 4) '(a b c)))
            36)))

(deftest test-pigeonhole-and-composition
  ;; Pigeonhole: no injection from 4 elements into 3.
  (check (zerop (count-if #'function-injective-p (all-functions '(1 2 3 4) '(a b c)))))
  ;; ... but there are injections from 3 into 4:
  (check (plusp (count-if #'function-injective-p (all-functions '(1 2 3) '(a b c d)))))
  ;; The composition of injections is an injection, over all 27 x 27 pairs on a 3-set:
  (let ((fs (all-functions '(0 1 2) '(0 1 2))))
    (dolist (f fs)
      (dolist (g fs)
        (when (and (function-injective-p f) (function-injective-p g))
          (check (function-injective-p (compose-functions g f)))))))
  ;; Inverse of a bijection undoes it:
  (dolist (f (all-functions '(0 1 2) '(0 1 2)))
    (when (function-bijective-p f '(0 1 2))
      (check (every (lambda (pair) (= (car pair) (cdr pair)))
                    (compose-functions (invert-function f) f)))))
  ;; Functions are exactly the total functional relations: 2^3 of the 64 relations 3 -> 2.
  (let* ((domain '(0 1 2))
         (relations (subsets (cartesian-product domain '(a b)))))
    (check (= (count-if (lambda (r) (relation-functional-p r domain)) relations) 8))))
```

## 5.8 Counting by enumeration: Bell numbers and partial orders

Equivalence relations correspond to partitions, so their count on an n-set is the Bell number. We never *use* that theorem in the code: we enumerate **every** relation on n elements and count those satisfying the definition. If our definitions or the theory were wrong, the numbers would not come out.

```lisp
;;; [tested] foundations/ch05-sets-relations-functions.lisp
(defun count-relations-satisfying (n predicate)
  "How many of the 2^(n^2) relations on {0..n-1} satisfy PREDICATE (relation domain)?"
  (let* ((domain (loop for i below n collect i))
         (pairs (cartesian-product domain domain)))
    (count-if (lambda (r) (funcall predicate r domain)) (subsets pairs))))

(deftest test-bell-numbers-and-posets
  ;; equivalence relations: Bell numbers 1, 2, 5, 15
  (check (equal (loop for n from 1 to 4
                      collect (count-relations-satisfying n #'equivalence-relation-p))
                '(1 2 5 15)))
  ;; labeled partial orders: 1, 3, 19, 219
  (check (equal (loop for n from 1 to 4
                      collect (count-relations-satisfying n #'partial-order-p))
                '(1 3 19 219)))
  ;; and the correspondence with partitions: classes cover the domain, pairwise disjoint
  (let* ((domain '(0 1 2))
         (relations (remove-if-not (lambda (r) (equivalence-relation-p r domain))
                                   (subsets (cartesian-product domain domain)))))
    (check (= (length relations) 5))
    (dolist (r relations)
      (let ((classes (equivalence-classes r domain)))
        (check (set-equal-p (reduce #'union-of classes) domain))
        (check (= (reduce #'+ (mapcar #'length classes)) (length domain)))))))
```

## 5.9 A second implementation from logic, and the cross-check

The same properties are first-order sentences over the signature `((r . 2))`. Chapter 4's `define-sentence` compiles them. If the set-based functions above and the logic-based sentences agree on all 512 relations over three elements, two independent implementations match the *definitions*.

```lisp
;;; [tested] foundations/ch05-sets-relations-functions.lisp
(define-sentence logic-reflexive ((r . 2)) (forall x (r x x)))
(define-sentence logic-symmetric ((r . 2)) (forall (x y) (implies (r x y) (r y x))))
(define-sentence logic-transitive ((r . 2))
  (forall (x y z) (implies (and (r x y) (r y z)) (r x z))))
(define-sentence logic-antisymmetric ((r . 2))
  (forall (x y) (implies (and (r x y) (r y x)) (= x y))))

(defun relation->model (relation domain)
  (make-model domain (list (cons 'r relation))))

(deftest test-two-implementations-agree
  (dolist (n '(1 2 3))
    (let* ((domain (loop for i below n collect i))
           (relations (subsets (cartesian-product domain domain))))
      (dolist (r relations)
        (let ((m (relation->model r domain)))
          (check (eq (relation-reflexive-p r domain) (logic-reflexive m)))
          (check (eq (not (not (relation-symmetric-p r))) (logic-symmetric m)))
          (check (eq (not (not (relation-transitive-p r))) (logic-transitive m)))
          (check (eq (not (not (relation-antisymmetric-p r))) (logic-antisymmetric m))))))))
```

## 5.10 Correctness

* **Set laws:** each is a statement about membership; the exhaustive test checks every instance over a 3-element universe, a proof for that universe. The general proof reduces each law to the corresponding propositional law of Chapter 2 applied to "x ∈ A".
* **`transitive-closure`:** each pass adds only pairs forced by transitivity (so the result is contained in every transitive superset), and termination at a fixed point makes the result transitive. The test verifies *all three* defining properties on all 512 relations.
* **Counting results:** they confirm the definitions are the intended ones. The Bell and poset counts are *known results*, not discovered by this book.

## 5.11 Complexity

| Operation | Time |
|---|---|
| set operations on lists | O(|A|·|B|), because `member` is linear (a hash table or sorted structure gives O(n) or O(n log n); Chapter 41) |
| `relation-transitive-p` | O(|R|²) pairs times a membership test of O(|R|) = O(|R|³) |
| `transitive-closure` | up to O(|R|⁴ ) naively. **Warshall's algorithm** does O(n³) on an adjacency matrix; Chapter 82 |
| `all-functions` | |B|^|A|, necessarily, since it lists them all |
| `count-relations-satisfying` | 2^(n²) relations: feasible only for n ≤ 4 |

## 5.12 Practical applications

Union–find (Chapter 49) maintains equivalence classes. Reachability is transitive closure (Part VII). Type subtyping and class hierarchies are partial orders. Relational databases are sets of tuples, and joins are compositions of relations (Chapter 134). Hash tables are finite functions.

## 5.13 Alternatives and comparisons

| Representation | Membership | Notes |
|---|---|---|
| list of tuples (here) | O(n) | simplest; fine for specification and testing |
| adjacency matrix (bit array) | O(1) | O(n²) space; closure by Warshall |
| hash set of tuples | O(1) expected | needs a good `equal` hash |
| sorted vector | O(log n) | static data |

## 5.14 Common mistakes

* **Using `union` and `intersection` and expecting an order.** The standard does not specify result order, so compare with `set-equal-p`.
* **`equal` versus `eql`.** Tuples are lists: `member` needs `:test #'equal`. This is the commonest relation-code bug.
* **Confusing `a→b` as an *edge* with `(a b)` as *ordered pair*:** the pair is ordered, the relation need not be symmetric.
* **Counting functions but forgetting the empty function** (one function from ∅ to any set).
* **Reflexivity needs the domain.** `'((1 2))` is not reflexive on `{1,2}`, but a relation alone cannot be asked "reflexive?" without saying on what set.

## 5.15 Macro Verdict

| Construct | Verdict |
|---|---|
| set, relation, and function operations | **Functions.** They take data, return data, and compose with `mapcar`, `remove-if`, and the rest. |
| `logic-*` predicates | **Reuse of an earlier macro:** `define-sentence` (Chapter 4) turned a specification into an independent implementation with no new macro machinery. |
| a `defrelation` macro | **Not warranted.** A new name for `defparameter` would add nothing. |

## 5.16 Exercises

1. **(Beginner)** Show that `'((1 1) (2 2) (1 2))` is a partial order on `(1 2)`. Is it an equivalence relation?
2. **(Beginner)** Compute the transitive closure of the cycle `((1 2) (2 3) (3 1))` by hand and then with `transitive-closure`.
3. **(Intermediate)** Add *reflexive closure* and *symmetric closure*, then show that the equivalence closure of R is `(transitive-closure (symmetric-closure (reflexive-closure R)))`. Test minimality as in `test-transitive-closure-is-the-smallest`.
4. **(Intermediate)** Count the labeled **preorders** (reflexive and transitive) on 3 and 4 elements. Do you recognize the sequence?
5. **(Intermediate)** Enumerate all functions from a 3-set to a 3-set and count those that are idempotent (`f(f(x)) = f(x)`).
6. **(Advanced)** Prove that the relation "same image under f" is an equivalence relation, and that its classes are the preimages of the elements of the image. Test on all 27 functions of a 3-set.
7. **(Advanced)** Implement Warshall's algorithm on a bit matrix and test it against `transitive-closure` on all 512 relations.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 5.17 Further reading

* Halmos, *Naive Set Theory*.
* Rosen, *Discrete Mathematics and Its Applications*, chapters on sets, functions, and relations.
* Graham, Knuth, and Patashnik, *Concrete Mathematics*, on Bell and Stirling numbers.
* Cormen, Leiserson, Rivest, and Stein, *Introduction to Algorithms*, on transitive closure (Floyd–Warshall).

## 5.18 Chapter summary

* Sets, relations, and functions are one idea at three levels: sets of pairs, with extra conditions for functions.
* Relation properties and closures are short functions; their correctness is checked here over **all** relations on three elements.
* Known counting results (Bell numbers, labeled posets, surjection counts, pigeonhole) are reproduced by brute-force enumeration from the definitions.
* An independent implementation from first-order logic agrees with the direct one on every case, which is far stronger evidence than agreement on examples.

---

# Chapter 6: Proof Techniques

## 6.1 Learning objectives

* recognize and apply the standard proof techniques: direct proof, contrapositive, contradiction, cases, counting (pigeonhole), and invariants;
* explain what a *proof system* is, and state soundness and completeness;
* write proofs **as data** in a small natural-deduction system and have a program check them;
* test the checker for *soundness* against truth tables, including by deliberately corrupting valid proofs;
* distinguish a proof from a finite check, and use finite checks only where they really are proofs.

## 6.2 Motivation

Chapters 2 to 5 proved things by hand and then tested them. This chapter asks what a proof *is*, precisely enough that a machine can check one. That is the foundation of proof assistants, program verification (Chapter 122), and type checking (Chapter 118), where a type derivation is a proof. It also trains the habit that runs through the rest of the book: say which technique justifies a claim, and say what, if anything, the tests add.

## 6.3 Intuitive explanation: a catalog of techniques

| Technique | Idea | Shape |
|---|---|---|
| **Direct** | Chain implications from hypotheses to conclusion | P ⇒ … ⇒ Q |
| **Contrapositive** | Prove ¬Q ⇒ ¬P instead of P ⇒ Q (they are equivalent, Chapter 2) | useful when ¬Q gives more to work with |
| **Contradiction** | Assume the negation, derive falsehood | ¬P ⇒ ⊥, hence P |
| **Cases** | Split into exhaustive cases and prove each | P ∨ Q, P ⇒ R, Q ⇒ R, so R |
| **Induction** | Base case and step (Chapter 3) | for all n |
| **Counting / pigeonhole** | More objects than boxes forces a collision | existence |
| **Invariant** | A quantity preserved by every step shows some state is unreachable | impossibility |
| **Construction** | Exhibit an object | ∃ |
| **Exhaustion** | Check every case of a *finite* universe | a proof only when the universe is finite and fully covered |

## 6.4 Formal definition: a natural-deduction system

A **proof system** is a set of *rules* for deriving *sequents* Γ ⊢ φ ("φ follows from the assumptions Γ"). We use a line-numbered natural deduction in the style popularized by Lemmon: every line records the formula, the rule that justifies it, and the lines it cites; the *set of assumptions each line depends on* is computed by the checker and shrinks when a rule *discharges* an assumption.

| Rule | Cites | Conclusion | Assumptions |
|---|---|---|---|
| `premise` | none | a listed premise | itself |
| `assume` | none | any formula | itself |
| `and-intro` | A, B | (and A B) | union |
| `and-elim-left` / `-right` | (and A B) | A / B | same |
| `or-intro-left` / `-right` | A (or B) | (or A X) / (or X B) | same |
| `or-elim` | (or A B); assume A; C; assume B; C | C | union, minus both assumptions |
| `implies-intro` | assume A; B | (implies A B) | those of B, minus A |
| `implies-elim` | (implies A B); A | B | union |
| `not-intro` | assume A; falsity | (not A) | those of the falsity line, minus A |
| `not-elim` | A; (not A) | falsity (`nil`) | union |
| `ex-falso` | falsity | any formula | same |
| `double-negation` | (not (not A)) | A | same |
| `iff-intro` | (implies A B); (implies B A) | (iff A B) | union |
| `iff-elim-left` / `-right` | (iff A B) | (implies A B) / (implies B A) | same |

A **proof of Γ ⊢ φ** is a sequence of lines, each justified by a rule citing *earlier* lines, whose last line is φ and depends only on premises from Γ. Falsity is the formula `nil` of Chapter 2.

**Soundness:** if Γ ⊢ φ is provable then Γ ⊨ φ (every assignment making all of Γ true makes φ true). **Completeness:** the converse. Both hold for this system; propositional completeness is a classical theorem (first proved by Post in 1921). Soundness is the property we can *test* here, because Chapter 2 gives us ⊨ by truth tables.

## 6.5 Mathematical foundations: four proofs by hand

**A. Contrapositive.** *If n² is even then n is even.* Contrapositive: if n is odd then n² is odd. Write n = 2k+1; then n² = 4k²+4k+1 = 2(2k²+2k)+1, which is odd. ∎

**B. Contradiction.** *√2 is irrational.* Suppose √2 = p/q in lowest terms. Then p² = 2q², so p² is even, so p is even by A; write p = 2k. Then 4k² = 2q², so q² = 2k² is even, so q is even by A. Both even contradicts "lowest terms". ∎

**C. Cases.** *The square of any integer leaves remainder 0 or 1 mod 4.* Every integer x ≡ 0, 1, 2, or 3 (mod 4), and x² mod 4 depends only on x mod 4. Squares of 0, 1, 2, 3 are 0, 1, 4, 9, with remainders 0, 1, 0, 1. ∎ Notice that this is a proof by exhaustion over **four residue classes that cover every integer**, so the finite check *is* the proof. A corollary by the same method: x² + y² is never ≡ 3 (mod 4).

**D. Invariant (coloring).** *A chessboard with two opposite corners removed cannot be tiled by dominoes.* Color the squares like a chessboard. Each domino covers one black and one white square, so any tiling covers equally many of each. Opposite corners have the same color, so the mutilated board has two more squares of one color than the other. ∎ Section 6.12 confirms this by counting tilings.

## 6.6 How it works: pseudocode

```text
VERIFY(premises, conclusion, lines):
    table ← empty;  assumptions ← empty
    for each line (id, formula, rule, refs) in order:
        reject if id is already in table
        deps ← case rule of
            premise:        formula must be in premises;           { id }
            assume:                                                { id }
            and-intro:      formula = (and A B) for the cited A, B; deps(A) ∪ deps(B)
            implies-intro:  cited i must be an assume line;
                            formula = (implies A(i) B(j));         deps(j) − { i }
            …               (one clause per rule, as in the table)
            otherwise:      reject
        table[id] ← (formula, deps)
    last ← the final line
    reject unless formula(last) = conclusion
    reject unless deps(last) ⊆ { ids of premise lines }
    accept
```

## 6.7 Common Lisp implementation: the checker

Everything the macro needs at expansion time sits in `eval-when`. Failures signal a condition that carries the *line number*, so the error says where the proof went wrong, which is what a human prover needs.

```lisp
;;; [tested] foundations/ch06-proofs.lisp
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
```

## 6.8 The macro: proofs that must check before the program compiles

`defproof` stores a proof as data, but only after verifying it **at macroexpansion time**. A proof with a mistake is a *compile-time error naming the faulty line*. The macro also offers an `ignore-proof` restart, in the style of Chapter 18, so that a caller can say "skip the broken proofs and carry on" (for instance while loading a draft file). The restart defines nothing, so a skipped proof cannot be mistaken for a checked one.

```lisp
;;; [tested] foundations/ch06-proofs.lisp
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
```

### Tests: what the checker accepts, and, more importantly, what it rejects

```lisp
;;; [tested] foundations/ch06-proofs.lisp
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
```

### Testing soundness: rule by rule

Each rule must be *semantically sound*: its conclusion follows from its premises. For the rules that discharge assumptions, soundness is a statement about a derived sequent, so we test the standard sequent forms:

```lisp
;;; [tested] foundations/ch06-proofs.lisp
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
```

### Testing soundness: corrupting valid proofs

A checker that accepts only the proofs on our list proves nothing about what it *rejects*. So we **mutate** the sample proofs (change a rule, redirect a citation, replace a formula, swap two lines) and ask the checker about the *mutated proof's own final line*. If it accepts, the claimed sequent must be semantically valid. Any acceptance of an invalid claim would be a soundness bug. The mutations are driven by Chapter 3's reproducible generator, so a failure can be replayed.

```lisp
;;; [tested] foundations/ch06-proofs.lisp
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
```

**What survives.** Every mutant differs from its original, so the mutants the checker *accepts* are not no-ops. They are proofs that are still proofs: for instance, swapping two independent `premise` lines gives another valid ordering, and a mutation that happens to produce another derivable line is also accepted, with its own (valid) final line as the claim. The soundness test does not require that mutants be rejected; it requires that **no accepted mutant claims something false**.

## 6.9 Proof techniques executed: cases, contrapositive, pigeonhole, invariants

```lisp
;;; [tested] foundations/ch06-proofs.lisp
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
```

## 6.10 Correctness

* **The checker's soundness** (valid proof implies semantic validity) is proved by induction on proof lines: each line's formula is entailed by the assumptions it depends on. Each rule preserves this; the table in §6.4 is exactly the list of cases, and `test-rule-schemas-are-sound` checks every case semantically. The discharging rules are the delicate ones: `implies-intro` removes the assumption A from the dependencies of B, which is sound because Γ, A ⊨ B implies Γ ⊨ A → B.
* **Why the discharge check matters.** Without the "is an assumption line" test in `discharge`, a *premise* could be discharged, which would let `p ⊢ (implies p p)` pass for the wrong reason, and a proof could discard dependencies it still needs. The test suite includes that attempt, and the mutation experiment of §6.12 shows it is detected.
* **Mutation testing is evidence, not proof.** 4,800 mutated proofs without an unsound acceptance is strong evidence that nothing is grossly wrong; it is not a proof that no unsound proof exists. The proof by induction is the guarantee; the fuzz test is the safety net for implementation slips.
* **The fuzz test alone was not enough, and the way I found out is instructive.** I weakened the checker in five hand-picked ways. Three weakenings were detected; two survived every test: `not-elim` no longer checking that its second citation is the negation of the first, and `implies-elim` no longer checking the antecedent. The fuzz tests *claims*, and a wrong citation can leave the claim semantically true, so such slips are invisible to it. The fix is one targeted rejection test per side condition (`test-every-side-condition-is-tested`). A systematic analysis then neutralized each of the checker's 24 calls to `need` in turn; with the targeted tests, **all 24** are detected. Soundness fuzzing complements side-condition tests; it does not replace them.
* **The finite checks inside proofs** (§6.5 C) are legitimate only because the case split is exhaustive and the property depends on the residue alone; the random test on large integers checks *that dependency*.

## 6.11 Complexity

`verify-proof` is O(n · m) for n lines and a table of size m ≤ n (association-list lookup), plus the cost of `equal` on formulas. Entailment by truth table is O(2^v · |φ|) for v variables (Chapter 2). **Finding** a proof is much harder than checking one: that asymmetry is the heart of NP (Chapter 107), and in first-order logic proof search is only semi-decidable (Chapter 4).

`count-domino-tilings` is exponential in the board size in the worst case (the number of tilings of an n × n board grows exponentially); 6 × 6 is instant, 8 × 8 (12,988,816 tilings) would take noticeably longer with this naive backtracking, and efficient algorithms use transfer matrices or the Kasteleyn determinant.

## 6.12 Practical applications

Proof assistants (Coq, Lean, Isabelle, ACL2) are checkers like `verify-proof` with far richer rules; **the checker is small and trusted, the prover can be large and untrusted**, the same architecture as type checkers and certified compilers. Invariants prove loop correctness (Chapter 28) and protocol safety (Chapter 133). Case analysis over residues underlies hashing and cryptography (Chapters 64 and 157).

## 6.13 Alternatives and comparisons

| System | Proofs look like | Trade-off |
|---|---|---|
| Line-numbered natural deduction (here) | numbered lines, citations | easy to check and to read |
| Hilbert-style axioms + modus ponens | long chains | few rules, hard to write proofs |
| Sequent calculus | trees of sequents | good for proof search and cut-elimination |
| Truth tables | none, just enumeration | only for propositional logic, exponential |
| Resolution | refutations | basis of SAT/Prolog (Chapters 98, 144) |
| Tactic-based assistants | scripts that build proof objects | scalable; proof object is still checked by a small kernel |

## 6.14 Common mistakes

* **Proving the converse.** "If n is even then n² is even" is not the contrapositive of "if n² is even then n is even": that is its *converse*.
* **Assuming the conclusion.** Circular reasoning in disguise is most common in induction steps (Chapter 3).
* **Proof by example.** Checking 3,000 values of q does not prove √2 irrational. Exhaustion is a proof only over a *finite* universe that is *entirely* covered.
* **Arguing from a counterexample that is not one.** Disproving a universal claim needs one genuine counterexample; finding it by search (Chapter 4's countermodels) *is* a proof of the negation.
* **Discharging an assumption you never made**, or leaving one undischarged: the checker's two most common complaints.
* **Treating the invariant as an iff.** A balanced coloring does not guarantee a tiling.

## 6.15 Macro Verdict

| Construct | Verdict |
|---|---|
| `verify-proof`, `entails-p`, `mutate-proof`, `fuzz-proof-soundness` | **Functions.** Proofs are data; the checker must also run on proofs built at runtime, such as the mutants. |
| `defproof` | **Macro earns its keep:** defines a name, and rejects a faulty proof at compile time with the line number. Analysis stays in a function, so it is testable without expansion. The `ignore-proof` restart keeps policy with the caller. |
| a `with-proof-lines` auto-numbering macro | **Not built here:** numbering is mechanical but a function can renumber data (Exercise 4). |

## 6.16 Exercises

1. **(Beginner)** Prove by contrapositive: if n² is odd then n is odd. Then state its converse and say whether it is true.
2. **(Beginner)** Write a `defproof` of `p ∧ q ⊢ p ∨ q`.
3. **(Intermediate)** Prove `¬(p ∧ q) ⊢ ¬p ∨ ¬q` (the other De Morgan law). This needs classical reasoning: where does `double-negation` come in? (Hint: assume the negation of the conclusion, as in the excluded-middle proof.)
4. **(Intermediate)** Write `renumber-proof`, a function that takes lines with symbolic labels (`:start`, `:next`) and produces numbered lines, rewriting citations. Then write a macro `defproof-labeled` on top, and decide honestly whether the macro adds anything over calling the function.
5. **(Intermediate)** Prove by cases on x mod 3 that x³ ≡ x (mod 3) for all integers x, using `holds-for-all-residues-p`.
6. **(Advanced)** Add a rule `de-morgan` as a *derived* rule: write a function that expands one use into the lines of `proof-de-morgan`, and test that the expansion verifies. Why is a derived rule safer than a new primitive rule?
7. **(Advanced)** Weaken the checker on purpose: neutralize one call to `need`, rerun the suite, and see which test fails. Do it for every call (a short script can). Which weakenings does the *fuzz test alone* detect? Which need a targeted test?
8. **(Advanced)** Write a naive proof *search* for propositional logic (backward application of intro rules) and use it to test *completeness* on all formulas of depth ≤ 1 over p, q that are tautologies.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 6.17 Further reading

* Velleman, *How to Prove It: A Structured Approach*.
* Lemmon, *Beginning Logic* (the line-numbered, dependency-tracking style used here).
* Huth and Ryan, *Logic in Computer Science*, chapter 1 (natural deduction, soundness, completeness).
* Gentzen, "Untersuchungen über das logische Schließen," *Mathematische Zeitschrift* 39, 1935 (the origin of natural deduction).
* Post, "Introduction to a general theory of elementary propositions," *American Journal of Mathematics* 43, 1921.
* Hardy and Wright, *An Introduction to the Theory of Numbers*, for √2 and residue arguments.

## 6.18 Chapter summary

* Proof techniques are patterns of argument; each has a shape, and a good proof states which one it uses.
* A proof system turns "is this a proof?" into a mechanical check. The checker here is a few dozen lines, and its job is **to reject**.
* Soundness is tested rule by rule against truth tables and by corrupting valid proofs thousands of times; completeness is left to the theorem.
* A finite check is a proof only when the finite cases provably cover everything (residue classes), and an illustration otherwise (√2).
* An invariant proves impossibility; counting tilings by brute force confirms the coloring argument without being needed for it.

---

# Chapter 7: Number Theory

## 7.1 Learning objectives

* state and use the division algorithm, gcd, Bézout's identity, modular arithmetic, Euler's and Fermat's theorems, and the Chinese remainder theorem;
* implement Euclid's algorithm, the extended algorithm, fast modular exponentiation, and the Miller–Rabin primality test, and **state their loop invariants**;
* use a macro that *checks loop invariants at runtime*, and say honestly when that is worth its cost;
* distinguish a probabilistic test from a deterministic one, and know exactly what bound a deterministic claim rests on.

## 7.2 Motivation

Number theory was the purest of pure mathematics until computers made it the foundation of cryptography. RSA (Chapter 157), Diffie–Hellman (Chapter 159), hashing (Chapter 64), pseudo-random generators (Chapter 160), and error-correcting codes all run on the arithmetic of this chapter. It is also the best place to learn **loop invariants**: every algorithm here is a loop whose correctness is a one-line invariant.

## 7.3 Intuitive explanation

Clock arithmetic is the whole idea. On a 12-hour clock, 9 + 5 = 2: we only keep the *remainder*. Remainders can be added and multiplied consistently, so we can do arithmetic on a clock of any size m. Division is the interesting part: some numbers can be undone (have a *multiplicative inverse*) and some cannot, and **exactly the numbers sharing no factor with m can**. Euclid's algorithm finds common factors; its extended form finds inverses.

## 7.4 Formal definition

* **Division algorithm.** For integers a and b > 0 there are *unique* q and r with a = qb + r and 0 ≤ r < b. Common Lisp computes q and r as `(floor a b)`.
* **Divisibility** d | a means a = dk for some integer k. **gcd(a, b)** is the largest positive d dividing both (gcd(0, 0) = 0 by convention).
* **Congruence** a ≡ b (mod m) means m | (a − b). The residues 0 … m−1 form the ring ℤ/m.
* **Bézout's identity.** There are integers x, y with ax + by = gcd(a, b).
* **Inverse.** a has an inverse mod m iff gcd(a, m) = 1.
* **Euler's totient** φ(m) is the number of a in 1 … m with gcd(a, m) = 1.
* **Prime** p > 1 has only the divisors 1 and p.

## 7.5 Mathematical foundations

* **gcd(a, b) = gcd(b, a mod b).** The common divisors of a and b are exactly the common divisors of b and a − qb. This is the entire correctness argument for Euclid.
* **Lamé's theorem (1844).** If Euclid's algorithm takes k division steps on a > b > 0, then a ≥ F(k+2) and b ≥ F(k+1), the Fibonacci numbers of Chapter 3. So the algorithm takes O(log b) steps, and consecutive Fibonacci numbers are the worst case.
* **Euler's theorem.** If gcd(a, m) = 1 then a^φ(m) ≡ 1 (mod m). **Fermat's little theorem** is the case m = p prime: a^(p−1) ≡ 1.
* **Chinese remainder theorem.** If m₁, …, mₖ are pairwise coprime, the map x ↦ (x mod m₁, …, x mod mₖ) is a bijection from ℤ/(m₁⋯mₖ) onto ℤ/m₁ × ⋯ × ℤ/mₖ.
* **Wilson's theorem.** For n > 1, (n−1)! ≡ −1 (mod n) iff n is prime. (A perfect characterization of primes, and hopelessly slow.)
* **Square roots of 1.** Modulo a *prime* p, the only solutions of x² ≡ 1 are x ≡ ±1. This is the fact Miller–Rabin exploits.
* **Carmichael numbers** are composites n with a^(n−1) ≡ 1 (mod n) for *every* a coprime to n. The smallest is 561 = 3·11·17. There are infinitely many (Alford, Granville, and Pomerance, 1994).
* **Miller–Rabin.** Write n − 1 = 2ˢd with d odd. If n is prime then for every base a not divisible by n, either a^d ≡ 1 or a^(2ʳd) ≡ −1 for some 0 ≤ r < s. A base failing both conditions is a *witness* that n is composite. For an odd composite n, at least three quarters of the bases are witnesses (Rabin, 1980). **Deterministic bounds** (computed by search, Sorenson and Webster): testing the first twelve primes 2 … 37 as bases is correct for every n below 318,665,857,834,031,151,167,461, which exceeds 2⁶⁴. We use this as a cited result, and test it only against what we can enumerate.

## 7.6 How it works: algorithms and invariants

```text
EUCLID(a, b):                           invariant: gcd(a, b) = gcd(a0, b0)
    a ← |a|;  b ← |b|
    while b ≠ 0:    (a, b) ← (b, a mod b)
    return a                            variant: b is a non-negative integer that strictly decreases

EXTENDED-EUCLID(a, b):                  invariants: r0 = a·s0 + b·t0   and   r1 = a·s1 + b·t1
    (r0, r1, s0, s1, t0, t1) ← (a, b, 1, 0, 0, 1)
    while r1 ≠ 0:
        q ← floor(r0 / r1)
        (r0, r1) ← (r1, r0 − q·r1);  (s0, s1) ← (s1, s0 − q·s1);  (t0, t1) ← (t1, t0 − q·t1)
    return (r0, s0, t0)                 -- r0 = gcd = a·s0 + b·t0

MOD-EXPT(x, e, m):                      invariant: result · b^e ≡ x^E  (mod m),  E the original exponent
    result ← 1;  b ← x mod m
    while e > 0:
        if e is odd: result ← result·b mod m
        b ← b·b mod m;  e ← floor(e / 2)
    return result mod m

MILLER-RABIN-ROUND(a, n, d, s):         -- true if a is NOT a witness
    x ← a^d mod n
    if x = 1 or x = n − 1: return true
    repeat s − 1 times:  x ← x² mod n;  if x = n − 1: return true
    return false
```

## 7.7 The macro: checking loop invariants at runtime

An invariant is a claim about the variables, true before the loop and after every iteration. A comment states it; a program can *check* it. `while-invariant` wraps a `while` loop and checks the invariant on entry and after every iteration, but only when `*check-invariants*` is true. That makes it a legitimate macro for a reason we listed in Chapter 1: it **controls evaluation**. The invariant form is *not evaluated at all* when checking is off (it may be far more expensive than the loop it guards: our `mod-expt` invariant computes `(expt b e)`, which would be astronomically costly on a 64-bit exponent). A function taking the invariant as an argument would evaluate it eagerly.

It also reports the invariant's **source text** when it fails, which only a macro can do.

```lisp
;;; [tested] foundations/ch07-number-theory.lisp
(in-package :cs)

(defvar *check-invariants* nil
  "When true, WHILE-INVARIANT evaluates and enforces its invariant. Off by default:
invariants may cost far more than the loops they guard.")

(define-condition invariant-violation (error)
  ((form :initarg :form :reader invariant-violation-form)
   (label :initarg :label :reader invariant-violation-label)
   (phase :initarg :phase :reader invariant-violation-phase))
  (:report (lambda (condition stream)
             (format stream "Invariant of ~A violated (~(~A~)): ~S"
                     (invariant-violation-label condition)
                     (invariant-violation-phase condition)
                     (invariant-violation-form condition)))))

(defmacro while-invariant ((invariant &key (label "loop")) test &body body)
  "Run BODY while TEST is true. When *CHECK-INVARIANTS* is true, signal
INVARIANT-VIOLATION unless INVARIANT holds on entry and after every iteration.
INVARIANT is evaluated only when checking is on. (RETURN) exits the loop; returns NIL."
  (with-gensyms (check phase)
    `(flet ((,check (,phase)
              (when (and *check-invariants* (not ,invariant))
                (error 'invariant-violation :form ',invariant :label ,label :phase ,phase))))
       (,check :entry)
       (loop while ,test
             do (progn ,@body (,check :iteration))))))
```

### The algorithms

```lisp
;;; [tested] foundations/ch07-number-theory.lisp
(defun euclid-gcd (a0 b0)
  "The greatest common divisor of integers A0 and B0 (0 when both are 0)."
  (let ((a (abs a0)) (b (abs b0)))
    (while-invariant ((= (gcd a b) (gcd a0 b0)) :label "Euclid")
        (/= b 0)
      (psetf a b
             b (mod a b)))
    a))

(defun euclid-steps (a b)
  "How many division steps Euclid's algorithm takes on A and B."
  (let ((steps 0))
    (loop while (/= b 0)
          do (psetf a b b (mod a b))
             (incf steps))
    steps))

(defun extended-gcd (a b)
  "(values g x y) with g = gcd(a, b) >= 0 and a*x + b*y = g."
  (let ((r0 a) (r1 b) (s0 1) (s1 0) (t0 0) (t1 1))
    (while-invariant ((and (= r0 (+ (* a s0) (* b t0)))
                           (= r1 (+ (* a s1) (* b t1))))
                      :label "extended Euclid")
        (/= r1 0)
      (let ((q (floor r0 r1)))
        (psetf r0 r1  r1 (- r0 (* q r1))
               s0 s1  s1 (- s0 (* q s1))
               t0 t1  t1 (- t0 (* q t1)))))
    (if (minusp r0)
        (values (- r0) (- s0) (- t0))
        (values r0 s0 t0))))

(defun solve-linear-diophantine (a b c)
  "One solution (values x y) of a*x + b*y = c, or NIL when there is none."
  (multiple-value-bind (g x y) (extended-gcd a b)
    (cond ((zerop g) (when (zerop c) (values 0 0)))
          ((zerop (mod c g)) (values (* x (/ c g)) (* y (/ c g)))))))

(defun mod-inverse (a m)
  "The inverse of A modulo M (M >= 1) in 0..M-1, or NIL if gcd(a, m) /= 1."
  (check-type m (integer 1))
  (multiple-value-bind (g x) (extended-gcd (mod a m) m)
    (when (= g 1) (mod x m))))

(defun mod-expt (base exponent modulus)
  "BASE^EXPONENT mod MODULUS by repeated squaring: O(log exponent) multiplications."
  (check-type exponent (integer 0))
  (check-type modulus (integer 1))
  (let ((result 1) (b (mod base modulus)) (e exponent))
    (while-invariant ((= (mod (* result (expt b e)) modulus)
                         (mod (expt base exponent) modulus))
                      :label "square-and-multiply")
        (> e 0)
      (when (oddp e) (setf result (mod (* result b) modulus)))
      (setf b (mod (* b b) modulus)
            e (ash e -1)))
    (mod result modulus)))

(defun chinese-remainder (residues moduli)
  "The unique x in 0..M-1 (M the product of MODULI) with x = r_i mod m_i, or NIL when the
moduli are not pairwise coprime."
  (when (loop for (m . rest) on moduli
              always (every (lambda (n) (= 1 (gcd m n))) rest))
    (let ((product (reduce #'* moduli)) (x 0))
      (loop for r in residues
            for m in moduli
            do (let ((partial (/ product m)))
                 (incf x (* r partial (mod-inverse partial m)))))
      (mod x product))))
```

### Primes: sieve, factoring, Fermat, Miller–Rabin

```lisp
;;; [tested] foundations/ch07-number-theory.lisp
(defun sieve-primes (limit)
  "All primes <= LIMIT, by the sieve of Eratosthenes: O(n log log n)."
  (let ((composite (make-array (1+ limit) :element-type 'bit :initial-element 0))
        (primes '()))
    (loop for p from 2 to limit
          do (when (zerop (aref composite p))
               (push p primes)
               (loop for multiple from (* p p) to limit by p
                     do (setf (aref composite multiple) 1))))
    (nreverse primes)))

(defun prime-factors (n)
  "The prime factorization of N >= 1 as a list of (prime . exponent), by trial division."
  (check-type n (integer 1))
  (let ((factors '()) (p 2))
    (loop while (<= (* p p) n)
          do (let ((e 0))
               (loop while (zerop (mod n p)) do (setf n (/ n p)) (incf e))
               (when (plusp e) (push (cons p e) factors))
               (incf p (if (= p 2) 1 2))))
    (when (> n 1) (push (cons n 1) factors))
    (nreverse factors)))

(defun totient (n)
  "Euler's phi, from the DEFINITION: how many a in 1..n are coprime to n."
  (count-if (lambda (a) (= 1 (gcd a n))) (loop for a from 1 to n collect a)))

(defun totient-from-factors (n)
  "Euler's phi from the product formula: product of p^(e-1) (p-1)."
  (reduce #'* (mapcar (lambda (f) (* (expt (car f) (1- (cdr f))) (1- (car f))))
                      (prime-factors n))))

(defun fermat-test (n base)
  "True if N passes the Fermat test to BASE (it may still be composite)."
  (= 1 (mod-expt base (1- n) n)))

(defun carmichael-number-p (n)
  "A composite N passing the Fermat test for every base coprime to N."
  (and (> n 3)
       (loop for d from 2 to (isqrt n) thereis (zerop (mod n d)))      ; composite
       (loop for a from 2 below n
             always (or (/= 1 (gcd a n)) (fermat-test n a)))))

(defparameter *miller-rabin-bases* '(2 3 5 7 11 13 17 19 23 29 31 37)
  "Deterministic for every n below 318665857834031151167461 (Sorenson and Webster),
a bound that exceeds 2^64. A cited result; see section 7.5.")

(defun miller-rabin-round-p (a n d s)
  "True if N survives the round for base A, where N - 1 = 2^S * D with D odd."
  (let ((x (mod-expt a d n)))
    (or (= x 1)
        (= x (1- n))
        (loop repeat (1- s)
              do (setf x (mod (* x x) n))
              thereis (= x (1- n))))))

(defun miller-rabin-prime-p (n &optional (bases *miller-rabin-bases*))
  "Is N prime? Exact when BASES is the default set and N < 3.18e23. With a smaller set of
bases, a strong pseudoprime can be reported prime."
  (cond ((< n 2) nil)
        ((member n bases) t)
        ((some (lambda (p) (zerop (mod n p))) bases) nil)
        (t (let ((d (1- n)) (s 0))
             (loop while (evenp d) do (setf d (ash d -1)) (incf s))
             (every (lambda (a) (miller-rabin-round-p a n d s)) bases)))))

(defun next-prime (n)
  "The smallest prime greater than N."
  (loop for k from (1+ n) when (miller-rabin-prime-p k) return k))
```

### Tests: exhaustive where the universe is small, random where it is huge

```lisp
;;; [tested] foundations/ch07-number-theory.lisp
(deftest test-division-conventions
  (check (= (mod -7 3) 2))
  (check (= (rem -7 3) -1))
  (check (equal (multiple-value-list (floor -7 3)) '(-3 2)))
  (check (equal (multiple-value-list (truncate -7 3)) '(-2 -1)))
  ;; The division algorithm: a = qb + r with 0 <= r < b, for FLOOR and b > 0.
  (check (for-all ((a (gen-integer -100000 100000)) (b (gen-integer 1 500)))
           (multiple-value-bind (q r) (floor a b)
             (and (= a (+ (* q b) r)) (<= 0 r (1- b)))))))

(deftest test-euclid-gcd
  (check (= (euclid-gcd 48 18) 6))
  (check (= (euclid-gcd 0 5) 5))
  (check (= (euclid-gcd 0 0) 0))
  (check (= (euclid-gcd -12 18) 6))
  (check (= (euclid-gcd 17 5) 1))
  (check (for-all ((a (gen-integer -100000 100000)) (b (gen-integer -100000 100000)))
           (= (euclid-gcd a b) (gcd a b))))
  (check (for-all ((a (gen-integer 1 100000)) (b (gen-integer 1 100000)))
           (= (* (euclid-gcd a b) (lcm a b)) (* a b))))
  ;; With invariant checking ON, every one of the 3,721 pairs on -30..30 passes its invariant:
  (let ((*check-invariants* t))
    (check (loop for a from -30 to 30
                 always (loop for b from -30 to 30
                              always (= (euclid-gcd a b) (gcd a b)))))))

(deftest test-lame-and-the-worst-case
  ;; Consecutive Fibonacci numbers are the worst case: F(n+1), F(n) take exactly n-1 steps.
  (check (loop for n from 2 to 80
               always (= (euclid-steps (fib-doubling (1+ n)) (fib-doubling n)) (1- n))))
  ;; Lame: k steps on a > b > 0 forces a >= F(k+2) and b >= F(k+1).
  (check (for-all ((b (gen-integer 1 1000000)) (d (gen-integer 1 1000000)))
           (let* ((a (+ b d)) (k (euclid-steps a b)))
             (and (>= a (fib-doubling (+ k 2)))
                  (>= b (fib-doubling (1+ k))))))))

(deftest test-extended-gcd
  ;; Bezout's identity for all 41 x 41 pairs on -20..20 (with invariant checking on)
  (let ((*check-invariants* t))
    (check (loop for a from -20 to 20
                 always (loop for b from -20 to 20
                              always (multiple-value-bind (g x y) (extended-gcd a b)
                                       (and (= g (gcd a b))
                                            (= g (+ (* a x) (* b y)))))))))
  (check (for-all ((a (gen-integer -10000000 10000000)) (b (gen-integer -10000000 10000000)))
           (multiple-value-bind (g x y) (extended-gcd a b)
             (and (= g (gcd a b)) (= g (+ (* a x) (* b y)))))))
  ;; Linear Diophantine equations: solvable iff gcd divides c. The oracle: for a, b >= 1, a
  ;; solution exists iff some x in 0..b-1 makes c - a x divisible by b (solutions form a
  ;; residue class mod b/g, so a representative lies in 0..b-1).
  (check (loop for a from 1 to 9
               always (loop for b from 1 to 9
                            always (loop for c from -12 to 12
                                         always (let* ((x (solve-linear-diophantine a b c))
                                                       (y (nth-value 1 (solve-linear-diophantine a b c)))
                                                       (brute (loop for k from 0 below b
                                                                    thereis (zerop (mod (- c (* a k)) b)))))
                                                  (and (eq (not (null x)) (and brute t))
                                                       (or (null x) (= c (+ (* a x) (* b y))))))))))
  (check (equal (multiple-value-list (solve-linear-diophantine 0 0 0)) '(0 0)))
  (check (null (solve-linear-diophantine 0 0 5))))

(deftest test-modular-inverses-exhaustively
  ;; For every modulus 1..40 and every residue: an inverse exists iff gcd = 1, and it is one.
  (check (loop for m from 1 to 40
               always (loop for a from 0 below m
                            always (let ((inverse (mod-inverse a m)))
                                     (and (eq (and inverse t) (= 1 (gcd a m)))
                                          (or (null inverse)
                                              (= (mod (* a inverse) m) (mod 1 m))))))))
  (check (not (mod-inverse 4 8)))
  (check (= (mod-inverse 3 7) 5))
  (check (handler-case (progn (apply #'mod-inverse '(3 0)) nil) (type-error () t))))
```

```lisp
;;; [tested] foundations/ch07-number-theory.lisp
(defun count-invertible (m)
  "How many residues mod M have an inverse."
  (loop for a below m count (mod-inverse a m)))

(deftest test-totient-and-euler
  ;; The two definitions of phi agree, n = 1..300, and the first values are the known ones.
  (check (loop for n from 1 to 300 always (= (totient n) (totient-from-factors n))))
  (check (equal (loop for n from 1 to 12 collect (totient n)) '(1 1 2 2 4 2 6 4 6 4 10 4)))
  ;; The invertible residues mod m are counted by phi(m), m = 1..60.
  (check (loop for m from 1 to 60 always (= (count-invertible m) (totient m))))
  ;; Euler's theorem, exhaustively: a^phi(m) = 1 (mod m) for every coprime a, m = 1..60
  (check (loop for m from 1 to 60
               always (loop for a from 1 to m
                            always (or (/= 1 (gcd a m))
                                       (= (mod-expt a (totient m) m) (mod 1 m))))))
  ;; Fermat's little theorem for the primes below 100
  (check (every (lambda (p) (loop for a from 1 below p always (= 1 (mod-expt a (1- p) p))))
                (sieve-primes 100)))
  ;; Wilson's theorem characterizes the primes up to 300 exactly
  (flet ((factorial-mod (k n) (let ((r 1)) (loop for i from 2 to k do (setf r (mod (* r i) n))) r)))
    (let ((primes (sieve-primes 300)))
      (check (loop for n from 2 to 300
                   always (eq (and (member n primes) t)
                              (= (factorial-mod (1- n) n) (1- n))))))))

(deftest test-fast-exponentiation
  ;; With invariant checking on, against the naive definition (small, so the check is cheap)
  (let ((*check-invariants* t))
    (check (for-all ((b (gen-integer -50 50)) (e (gen-integer 0 25)) (m (gen-integer 1 100)))
             (= (mod-expt b e m) (mod (expt b e) m)))))
  ;; Large cases, no invariant, against the naive definition:
  (check (for-all ((b (gen-integer 0 1000000)) (e (gen-integer 0 1500)) (m (gen-integer 1 1000000007)))
           (= (mod-expt b e m) (mod (expt b e) m))))
  (check (= (mod-expt 2 10 1000) 24))
  (check (= (mod-expt 5 0 7) 1))
  (check (= (mod-expt 5 0 1) 0))
  ;; A 64-bit exponent is instant (the naive way could not even be started):
  (check (= (mod-expt 3 (1- (expt 2 64)) 1000000007)
            (mod-expt 3 (mod (1- (expt 2 64)) 1000000006) 1000000007)))   ; Fermat reduces the exponent
  (check (handler-case (progn (apply #'mod-expt '(2 -1 5)) nil) (type-error () t))))

(deftest test-the-invariant-macro
  ;; A correct loop never violates its invariant.
  (let ((*check-invariants* t))
    (check (null (let ((n 5)) (while-invariant ((>= n 0)) (> n 0) (decf n))))))
  ;; A buggy Euclid (sequential SETF instead of parallel PSETF) is caught at once, and the
  ;; error names the invariant's SOURCE TEXT:
  (flet ((buggy-gcd (a0 b0)
           (let ((a a0) (b b0))
             (while-invariant ((= (gcd a b) (gcd a0 b0)) :label "buggy Euclid")
                 (/= b 0)
               (setf a b)
               (setf b (mod a b)))
             a)))
    (check (let ((*check-invariants* t))
             (handler-case (progn (buggy-gcd 12 18) nil)
               (invariant-violation (condition)
                 (and (equal (invariant-violation-form condition) '(= (gcd a b) (gcd a0 b0)))
                      (equal (invariant-violation-label condition) "buggy Euclid")
                      (eq (invariant-violation-phase condition) :iteration))))))
    ;; ... and with checking off, the same bug silently returns a WRONG answer:
    (check (let ((*check-invariants* nil)) (= (buggy-gcd 12 18) 18))))
  ;; Evaluation control: with checking off the invariant form is never evaluated;
  ;; with it on, it runs once on entry and once per iteration (1 + 3 = 4 times).
  (let ((evaluations 0) (n 3))
    (let ((*check-invariants* nil))
      (while-invariant ((progn (incf evaluations) t)) (> n 0) (decf n)))
    (check (= evaluations 0)))
  (let ((evaluations 0) (n 3) (*check-invariants* t))
    (while-invariant ((progn (incf evaluations) t)) (> n 0) (decf n))
    (check (= evaluations 4)))
  ;; The TEST is evaluated exactly once per iteration, plus once to exit:
  (let ((tests 0) (n 3))
    (while-invariant (t) (progn (incf tests) (> n 0)) (decf n))
    (check (= tests 4)))
  ;; No capture: a user variable named like the macro's internals is not disturbed.
  (let ((phase :mine) (check :also-mine) (*check-invariants* t) (n 2))
    (while-invariant ((and (eq phase :mine) (eq check :also-mine))) (> n 0) (decf n))
    (check (= n 0)))
  ;; (RETURN) leaves the loop early:
  (let ((n 0))
    (while-invariant (t) t (incf n) (when (= n 5) (return)))
    (check (= n 5))))

(deftest test-primes-and-factoring
  (let ((primes (sieve-primes 1000000)))
    (check (= (length (sieve-primes 100)) 25))
    (check (= (length (sieve-primes 1000)) 168))
    (check (= (length primes) 78498))
    (check (equal (sieve-primes 30) '(2 3 5 7 11 13 17 19 23 29)))
    (check (null (sieve-primes 1))))
  ;; Factorization: the product is n, every factor is prime, for n = 1..3000
  (check (loop for n from 1 to 3000
               always (let ((factors (prime-factors n)))
                        (and (= n (reduce #'* (mapcar (lambda (f) (expt (car f) (cdr f))) factors)))
                             (every (lambda (f) (= (length (prime-factors (car f))) 1)) factors)))))
  (check (equal (prime-factors 360) '((2 . 3) (3 . 2) (5 . 1))))
  (check (equal (prime-factors 1) '()))
  (check (equal (prime-factors 97) '((97 . 1)))))

(deftest test-fermat-test-and-carmichael-numbers
  (check (fermat-test 101 2))
  (check (not (fermat-test 100 3)))
  ;; 561 fools the Fermat test for EVERY coprime base, though it is composite:
  (check (= 561 (* 3 11 17)))
  (check (loop for a from 1 below 561 always (or (/= 1 (gcd a 561)) (fermat-test 561 a))))
  ;; The Carmichael numbers below 3000, by the definition:
  (check (equal (loop for n from 2 below 3000 when (carmichael-number-p n) collect n)
                '(561 1105 1729 2465 2821))))

(deftest test-miller-rabin
  ;; Against the sieve, EVERY n below 200,000
  (let ((primes (sieve-primes 200000)))
    (check (equal (loop for n from 0 to 200000 when (miller-rabin-prime-p n) collect n) primes)))
  ;; Carmichael numbers do not fool it
  (check (notany #'miller-rabin-prime-p '(561 1105 1729 2465 2821 6601)))
  ;; The base set matters. 2047 = 23 * 89 is a strong pseudoprime to base 2:
  (check (= 2047 (* 23 89)))
  (check (miller-rabin-prime-p 2047 '(2)))           ; WRONG answer, with one base
  (check (not (miller-rabin-prime-p 2047 '(2 3))))
  ;; 3215031751 = 151 * 751 * 28351 is a strong pseudoprime to bases 2, 3, 5 and 7:
  (check (= 3215031751 (* 151 751 28351)))
  (check (miller-rabin-prime-p 3215031751 '(2 3 5 7)))   ; WRONG answer
  (check (not (miller-rabin-prime-p 3215031751)))        ; the default twelve bases get it right
  ;; Known large primes and composites
  (check (miller-rabin-prime-p (1- (expt 2 61))))        ; a Mersenne prime
  (check (miller-rabin-prime-p 1000000007))
  (check (miller-rabin-prime-p (- (expt 2 64) 59)))      ; the largest prime below 2^64
  (check (not (miller-rabin-prime-p (1- (expt 2 64)))))
  (check (not (miller-rabin-prime-p (1+ (expt 2 61)))))  ; divisible by 3
  (check (not (miller-rabin-prime-p (* 1000000007 1000000009))))
  (check (= (next-prime 100) 101))
  (check (= (next-prime 1000000) 1000003)))

(deftest test-chinese-remainder-theorem
  ;; The CRT bijection, exhaustively: mod 3, 5, 7 -> mod 105, all 105 values
  (let ((moduli '(3 5 7)))
    (check (loop for x below 105
                 always (= x (chinese-remainder (mapcar (lambda (m) (mod x m)) moduli) moduli))))
    (check (= 105 (length (remove-duplicates
                           (loop for a below 3
                                 append (loop for b below 5
                                              append (loop for c below 7
                                                           collect (chinese-remainder (list a b c)
                                                                                      moduli)))))))))
  (check (= (chinese-remainder '(2 3 2) '(3 5 7)) 23))      ; Sun Zi's classical problem
  (check (null (chinese-remainder '(1 2) '(4 6))))          ; not coprime
  ;; With three ~20-bit primes the modulus is over 2^60:
  (let* ((p (next-prime 1000000)) (q (next-prime p)) (r (next-prime q)) (moduli (list p q r)))
    (check (for-all ((x (gen-integer 0 (1- (* p q r)))))
             (= x (chinese-remainder (mapcar (lambda (m) (mod x m)) moduli) moduli))))))
```

## 7.8 Correctness

* **Euclid.** *Invariant:* gcd(a, b) = gcd(a₀, b₀). It holds on entry; each step replaces (a, b) by (b, a mod b), which preserves the gcd (§7.5); at exit b = 0 and gcd(a, 0) = a. *Termination (variant):* b is a non-negative integer and a mod b < b, so b strictly decreases. The code states the invariant in `while-invariant` using Common Lisp's own `gcd` as the oracle, and the test with checking on runs it for 3,721 pairs.
* **Extended Euclid.** *Invariants:* r₀ = a·s₀ + b·t₀ and r₁ = a·s₁ + b·t₁. They hold initially ((r₀, s₀, t₀) = (a, 1, 0), (r₁, s₁, t₁) = (b, 0, 1)) and are preserved because the update is *linear*: if two rows each satisfy the identity, so does any integer combination of them. At exit r₀ = gcd = a·s₀ + b·t₀: Bézout.
* **Modular inverse.** If gcd(a, m) = 1 then a·x + m·y = 1 for some x, y, so a·x ≡ 1 (mod m). Conversely, if a·x ≡ 1 then any common divisor of a and m divides 1. The test checks both directions for every residue of every modulus up to 40.
* **`mod-expt`.** *Invariant:* result·bᵉ ≡ xᴱ (mod m). Initially result = 1, b = x, e = E. If e is odd, multiplying result by b and decrementing the exponent preserves it; squaring b and halving e preserves it (b²)^(e/2) = bᵉ. At e = 0 the invariant says result ≡ xᴱ.
* **CRT.** The construction x = Σ rᵢ·Mᵢ·(Mᵢ⁻¹ mod mᵢ), with Mᵢ = M/mᵢ, satisfies x ≡ rᵢ (mod mᵢ) because every other term is divisible by mᵢ and Mᵢ·Mᵢ⁻¹ ≡ 1. Uniqueness below M follows from a counting argument; the exhaustive test shows the 105 triples map to 105 distinct values.
* **Miller–Rabin.** *Soundness of "composite":* a witness is a proof (§7.5). *Completeness* is the part that depends on the base set: a composite can be a **strong pseudoprime** to a chosen base, and the tests exhibit two, 2047 and 3215031751. The default twelve bases are correct below the cited bound; we verified every n below 200,000 against the sieve and the listed large cases, which is *evidence consistent with* the theorem, not a re-proof of it.

## 7.9 Complexity

| Algorithm | Cost |
|---|---|
| `euclid-gcd` | O(log min(a, b)) division steps (Lamé); O(n²) bit operations for n-bit inputs |
| `extended-gcd` | same order |
| `mod-expt` | O(log e) modular multiplications |
| `miller-rabin-prime-p` | k bases × O(log n) multiplications, so O(k log³ n) bit operations with schoolbook multiplication |
| `prime-factors` (trial division) | O(√n) |
| `sieve-primes` | O(n log log n) time, O(n) space (one bit per number) |
| `totient` (definition) | O(n log n); the factor formula is O(√n) |

The gulf between **primality testing** (polynomial, here a few thousand operations for 64-bit numbers) and **factoring** (no known polynomial algorithm) is exactly what RSA stands on (Chapter 157). Deterministic polynomial primality testing exists (Agrawal, Kayal, and Saxena, 2002) but is much slower in practice than Miller–Rabin.

## 7.10 Practical applications

RSA keys need large primes (`next-prime` is a toy version of key generation) and modular inverses (the private exponent is `mod-inverse` of the public one modulo φ(n)). Diffie–Hellman is `mod-expt`. Hash tables and pseudo-random generators use modular arithmetic. CRT speeds up RSA decryption and underlies residue-number-system arithmetic. Scheduling problems with periodic tasks reduce to linear Diophantine equations.

## 7.11 Alternatives and comparisons

| Task | This chapter | Alternative |
|---|---|---|
| gcd | Euclid | binary gcd (shifts and subtractions, avoids division); Lehmer's algorithm for huge integers |
| primality | Miller–Rabin | trial division (tiny n); Baillie–PSW (no known counterexample); AKS (deterministic, slow) |
| factoring | trial division, Pollard's rho (Exercise 6) | quadratic sieve, number field sieve |
| listing primes | sieve | segmented sieve for ranges beyond memory |
| modular exponentiation | square-and-multiply | Montgomery multiplication; sliding windows |

Common Lisp has a built-in `gcd` and `lcm`; we reimplement `gcd` only to teach it and to use the built-in as an *oracle*. There is no built-in modular exponentiation: `(mod (expt a e) m)` is correct but computes a number with about e·log a digits.

## 7.12 Common mistakes

* **`rem` instead of `mod` on negative numbers.** `(rem -7 3)` is -1, `(mod -7 3)` is 2. Modular arithmetic wants `mod`.
* **`(mod (expt a e) m)` for large e.** Correct and catastrophic: the intermediate number can have billions of digits.
* **Trusting the Fermat test.** Carmichael numbers pass it for every coprime base.
* **Quoting a deterministic primality claim without its bound.** "These bases suffice" is true *below a stated limit*; with a smaller set, strong pseudoprimes exist (and the tests show two).
* **Inverse that does not exist.** `mod-inverse` returns `nil` when gcd ≠ 1; code that multiplies by it without checking will signal a type error far from the cause.
* **Using Wilson's theorem as a primality test.** True, and impossibly slow.
* **Believing a test generator reaches the whole range.** A generator built on a 31-bit source silently never produces bigger numbers. (This chapter's first draft hit exactly that; see the Verification Record.)
* **Leaving invariant checks on in production**, or turning them off and forgetting the bug they would have caught: the test with checking off returns 18 for gcd(12, 18).

## 7.13 Macro Verdict

| Construct | Verdict |
|---|---|
| `euclid-gcd`, `extended-gcd`, `mod-expt`, `mod-inverse`, `chinese-remainder`, primality functions | **Functions.** Plain arithmetic on integers. |
| `while-invariant` | **Macro earns its keep.** It *controls evaluation*: the invariant is not evaluated when checking is off (it can be exponentially costlier than the loop). It also reports the invariant's *source text*, which a function cannot. |
| a `with-modulus` macro that rewrites `+` and `*` into modular operations | **Considered and rejected.** Rebinding `+` and `*` is forbidden (package locks, and undefined by the standard). With new names such as `m+` and `m*` the macro would save a few characters over `(mod+ a b m)` and hide the modulus. A function, or a closure over `m`, does the same job. |

## 7.14 Exercises

1. **(Beginner)** Compute gcd(1071, 462) by hand, listing each remainder, then check with `euclid-steps`.
2. **(Beginner)** Find the inverse of 17 modulo 3120 with `mod-inverse`, and verify it with `mod-expt`-free arithmetic.
3. **(Intermediate)** Write `solve-linear-congruence (a c m)` returning *all* x in 0 … m−1 with a·x ≡ c (mod m), and test it against brute force for all a, c, m ≤ 20.
4. **(Intermediate)** Implement Garner's version of the Chinese remainder theorem, which builds x in mixed-radix form, and compare it with `chinese-remainder`.
5. **(Intermediate)** Find the smallest Carmichael number above 3000 using `carmichael-number-p`, then explain why Miller–Rabin still classifies it correctly.
6. **(Advanced)** Implement Pollard's rho factoring method, and use it with `miller-rabin-prime-p` to write a `factor` that handles products of two 30-bit primes quickly.
7. **(Advanced)** Extend `while-invariant` with a `:variant` option: a non-negative integer form that must strictly decrease each iteration. This turns a termination argument into a runtime check. What does it show for the buggy Euclid of the tests?
8. **(Advanced)** Why can `gen-integer` of Chapter 3 not have produced the large CRT moduli before the fix described in the Verification Record? Construct a test that would have detected it.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 7.15 Further reading

* Cormen, Leiserson, Rivest, and Stein, *Introduction to Algorithms*, chapter on number-theoretic algorithms.
* Knuth, *The Art of Computer Programming*, Volume 2, chapter 4 (arithmetic).
* Hardy and Wright, *An Introduction to the Theory of Numbers*.
* Miller, "Riemann's hypothesis and tests for primality," *Journal of Computer and System Sciences* 13, 1976.
* Rabin, "Probabilistic algorithm for testing primality," *Journal of Number Theory* 12, 1980.
* Sorenson and Webster, "Strong pseudoprimes to twelve prime bases," *Mathematics of Computation* 86, 2017.
* Alford, Granville, and Pomerance, "There are infinitely many Carmichael numbers," *Annals of Mathematics* 139, 1994.
* Agrawal, Kayal, and Saxena, "PRIMES is in P," *Annals of Mathematics* 160, 2004.
* Pollard, "A Monte Carlo method for factorization," *BIT* 15, 1975.

## 7.16 Chapter summary

* Euclid's algorithm computes gcd in O(log) steps (Lamé), the Fibonacci numbers are its worst case, and its extended form yields Bézout coefficients and modular inverses.
* Residues mod m form a ring; the invertible ones are exactly those coprime to m, and there are φ(m) of them. Euler's and Fermat's theorems, Wilson's theorem, and the CRT bijection are all verified exhaustively on small moduli.
* Square-and-multiply makes huge modular exponents cheap, and Miller–Rabin makes primality testing fast; the deterministic claim holds only below its stated bound, and fewer bases fail on concrete numbers (2047, 3215031751).
* A loop invariant is a checkable claim. `while-invariant` is a macro because it must *not evaluate* the invariant when checking is off, and because it can report the invariant's text.

---

# Chapter 8: Combinatorics

## 8.1 Learning objectives

* apply the rules of sum and product, permutations, combinations, binomial coefficients, inclusion–exclusion, derangements, Stirling, Bell, and Catalan numbers;
* write **enumerators** as mapping functions with early exit, and wrap them in a thin `do-` macro;
* prove a counting identity two ways (algebra and double counting) and *check* it by generating the objects;
* verify that two different families of objects are in bijection by building the correspondence and testing it in both directions.

## 8.2 Motivation

Counting is how we measure the cost of brute force (Chapter 65), the size of a search space (Chapter 70), the number of possible inputs to a hash function (Chapter 64), and the probability of an event (Chapter 9). The number of steps of an algorithm is usually *a count of something*. The skill here is twofold: count without enumerating when you can (closed forms), and enumerate cleanly when you must (generators).

## 8.3 Intuitive explanation

Two principles carry most of the weight. **Sum:** if a task can be done in one of two *disjoint* ways, add the counts. **Product:** if a task is a sequence of independent choices, multiply the counts. Everything else is bookkeeping about *order matters or not* and *repeats allowed or not*:

| | order matters | order does not matter |
|---|---|---|
| **no repeats** | permutations: n!/(n−k)! | combinations: C(n, k) |
| **repeats allowed** | sequences: nᵏ | multisets: C(n+k−1, k) ("stars and bars") |

## 8.4 Formal definition

* n! = n·(n−1)⋯1, with 0! = 1.
* C(n, k) = n! / (k!(n−k)!) is the number of k-element subsets of an n-element set (0 when k < 0 or k > n).
* A **derangement** is a permutation with no fixed point; Dₙ counts them.
* S(n, k), a **Stirling number of the second kind**, is the number of partitions of an n-set into k nonempty blocks. The **Bell number** Bₙ = Σₖ S(n, k) counts all partitions.
* The **Catalan number** Cₙ = C(2n, n) / (n+1).
* A *bijection* between finite sets A and B is a function f: A → B with an inverse; its existence proves |A| = |B|.

## 8.5 Mathematical foundations

* **Pascal's rule:** C(n, k) = C(n−1, k−1) + C(n−1, k). *Proof by double counting:* the k-subsets of an n-set either contain a chosen element (C(n−1, k−1) of them) or do not (C(n−1, k)).
* **Binomial theorem:** (x + y)ⁿ = Σₖ C(n, k) xᵏ yⁿ⁻ᵏ. Setting x = y = 1 gives Σₖ C(n, k) = 2ⁿ; setting x = 1, y = −1 gives the alternating sum 0 for n ≥ 1.
* **Vandermonde's identity:** Σₖ C(m, k) C(n, r−k) = C(m+n, r) (choose r people from two groups, split by how many come from the first). The case m = n = r gives Σₖ C(n, k)² = C(2n, n).
* **Hockey stick:** Σ_{i=r}^{n} C(i, r) = C(n+1, r+1).
* **Σₖ k·C(n, k) = n·2ⁿ⁻¹.** *Double counting:* count pairs (committee, chair) two ways: pick the committee then its chair, or the chair then the rest of the committee.
* **Inclusion–exclusion:** |A₁ ∪ ⋯ ∪ Aₙ| = Σ_{S ≠ ∅} (−1)^{|S|+1} |⋂_{i∈S} Aᵢ|. Equivalently, the number of items in *none* of the sets is Σ_S (−1)^{|S|} |⋂_{i∈S} Aᵢ|, including S = ∅ for the whole universe.
* **Derangements:** Dₙ = Σₖ (−1)ᵏ n!/k!, equivalently Dₙ = (n−1)(Dₙ₋₁ + Dₙ₋₂) with D₀ = 1, D₁ = 0; and Dₙ/n! → 1/e.
* **Stirling:** S(n, k) = k·S(n−1, k) + S(n−1, k−1) (element n joins an existing block, or starts a new one). The number of *surjections* from an n-set onto a k-set is k!·S(n, k) (Chapter 5 counted 36 for n = 4, k = 3).
* **Catalan numbers count many things**, all in bijection: balanced parenthesizations of n pairs (Dyck words), binary trees with n nodes, triangulations of a convex (n+2)-gon by non-crossing diagonals. They satisfy Cₙ₊₁ = Σᵢ Cᵢ Cₙ₋ᵢ.
* **Stars and bars:** the number of solutions of x₁ + ⋯ + x_k = n in non-negative integers is C(n+k−1, k−1).

```mermaid
flowchart LR
    D["Dyck words<br/>(()())"] <-->|"dyck->tree / tree->dyck"| T["Binary trees<br/>with n nodes"]
    T -. "same count" .- G["Triangulations of an<br/>(n+2)-gon"]
    D -. "same count" .- F["Catalan formula<br/>C(2n,n)/(n+1)"]
    G -. "same count" .- F
```

## 8.6 How it works: pseudocode

```text
MAP-PERMUTATIONS(f, items):                      -- f is called on each permutation
    WALK(remaining, prefix):
        if remaining is empty:  f(prefix);  return
        for each position i in remaining:
            WALK(remaining without item i,  prefix followed by item i)
    WALK(items, empty)

MAP-SUBSETS(f, items):
    WALK(remaining, chosen):
        if remaining is empty:  f(chosen);  return
        WALK(rest of remaining, chosen)                         -- leave the first item out
        WALK(rest of remaining, chosen with first item added)   -- put it in

MAP-COMBINATIONS(f, items, k):
    WALK(remaining, need, chosen):
        if need = 0:                    f(chosen);  return
        if |remaining| < need:          return                  -- prune
        WALK(rest, need - 1, chosen + first)
        WALK(rest, need,     chosen)

PERMUTATION-RANK(p):    -- p a permutation of 0..n-1; the position in lexicographic order
    sum over i of  (number of later entries smaller than p[i]) * (n - 1 - i)!
```

## 8.7 Common Lisp implementation

### Counting functions

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(in-package :cs)

(defun factorial (n)
  (check-type n (integer 0))
  (let ((result 1))
    (loop for i from 2 to n do (setf result (* result i)))
    result))

(defun binomial (n k)
  "C(n, k), exactly, using the multiplicative formula. After step i the running value is
C(n-k'+i, i), always an integer, so no intermediate fraction survives."
  (check-type n (integer 0))
  (cond ((or (< k 0) (> k n)) 0)
        (t (let ((k (min k (- n k))) (result 1))
             (loop for i from 1 to k
                   do (setf result (/ (* result (+ (- n k) i)) i)))
             result))))

(defun pascal-row (n)
  "Row N of Pascal's triangle, built ONLY by Pascal's rule (no factorials)."
  (let ((row (list 1)))
    (loop repeat n
          do (setf row (mapcar #'+ (cons 0 row) (append row (list 0)))))
    row))

(defun catalan (n)
  (/ (binomial (* 2 n) n) (1+ n)))

(defun catalan-by-recurrence (n)
  "C_n from C_{m+1} = sum_i C_i C_{m-i}, with no closed form involved."
  (let ((values (list 1)))                       ; values = (C_0 ... C_m), newest last
    (loop for m from 0 below n
          do (setf values (append values
                                  (list (loop for i from 0 to m
                                              sum (* (nth i values) (nth (- m i) values)))))))
    (nth n values)))

(defun derangements-by-recurrence (n)
  (cond ((= n 0) 1)
        ((= n 1) 0)
        (t (let ((a 1) (b 0))                    ; D_{m-2}, D_{m-1}
             (loop for m from 2 to n
                   do (psetf a b b (* (1- m) (+ a b))))
             b))))

(defun derangements-by-formula (n)
  "Sum over k of (-1)^k n!/k!, an exact integer."
  (loop for k from 0 to n
        sum (* (if (evenp k) 1 -1) (/ (factorial n) (factorial k)))))

(defun stirling2 (n k)
  "S(n, k) by the recurrence S(n,k) = k S(n-1,k) + S(n-1,k-1)."
  (cond ((and (zerop n) (zerop k)) 1)
        ((or (zerop n) (zerop k) (> k n)) 0)
        (t (+ (* k (stirling2 (1- n) k)) (stirling2 (1- n) (1- k))))))

(defun bell (n)
  (loop for k from 0 to n sum (stirling2 n k)))
```

### Enumerators: mapping functions

Each enumerator takes a function and calls it on a **fresh list** for every object, so callers may keep what they receive. They return `nil`. Positions, not values, are distinct: a list with repeated values produces repeated objects (a test shows this).

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(defun map-permutations (function list)
  "Call FUNCTION on every permutation of LIST (n! of them, in lexicographic order of
positions in LIST). Returns NIL."
  (labels ((walk (remaining prefix-reversed)
             (if (null remaining)
                 (funcall function (reverse prefix-reversed))
                 (loop for item in remaining
                       for i from 0
                       do (walk (append (subseq remaining 0 i) (nthcdr (1+ i) remaining))
                                (cons item prefix-reversed))))))
    (walk list '())
    nil))

(defun map-subsets (function list)
  "Call FUNCTION on every subset of LIST (2^n of them), elements in LIST order. Returns NIL."
  (labels ((walk (remaining chosen-reversed)
             (if (null remaining)
                 (funcall function (reverse chosen-reversed))
                 (progn (walk (rest remaining) chosen-reversed)
                        (walk (rest remaining) (cons (first remaining) chosen-reversed))))))
    (walk list '())
    nil))

(defun map-combinations (function list k)
  "Call FUNCTION on every K-element subset of LIST (C(n, k) of them), in LIST order."
  (labels ((walk (remaining need chosen-reversed)
             (cond ((zerop need) (funcall function (reverse chosen-reversed)))
                   ((< (length remaining) need) nil)
                   (t (walk (rest remaining) (1- need) (cons (first remaining) chosen-reversed))
                      (walk (rest remaining) need chosen-reversed)))))
    (walk list k '())
    nil))

(defun map-weak-compositions (function n k)
  "Call FUNCTION on every list of K non-negative integers summing to N (stars and bars)."
  (labels ((walk (remaining slots prefix-reversed)
             (if (= slots 1)
                 (funcall function (reverse (cons remaining prefix-reversed)))
                 (loop for x from 0 to remaining
                       do (walk (- remaining x) (1- slots) (cons x prefix-reversed))))))
    (cond ((zerop k) (when (zerop n) (funcall function '())))
          (t (walk n k '())))
    nil))

(defun map-set-partitions (function n)
  "Call FUNCTION on every partition of {0..n-1}, encoded as a restricted growth string:
a list of block indices where each new index is at most 1 + the largest so far."
  (labels ((walk (position prefix-reversed blocks)
             (if (= position n)
                 (funcall function (reverse prefix-reversed))
                 (dotimes (b (1+ blocks))
                   (walk (1+ position) (cons b prefix-reversed) (max blocks (1+ b)))))))
    (walk 0 '() 0)
    nil))

(defun map-dyck-words (function n)
  "Call FUNCTION on every balanced string of N pairs of parentheses."
  (labels ((walk (open close prefix-reversed)
             (cond ((and (= open n) (= close n))
                    (funcall function (coerce (reverse prefix-reversed) 'string)))
                   (t (when (< open n) (walk (1+ open) close (cons #\( prefix-reversed)))
                      (when (< close open) (walk open (1+ close) (cons #\) prefix-reversed)))))))
    (walk 0 0 '())
    nil))

(defun collect-generated (mapper &rest arguments)
  "Everything MAPPER produces, in order. MAPPER is called as (MAPPER FUNCTION . ARGUMENTS)."
  (let ((results '()))
    (apply mapper (lambda (object) (push object results)) arguments)
    (nreverse results)))

(defun count-generated (mapper &rest arguments)
  (let ((count 0))
    (apply mapper (lambda (object) (declare (ignore object)) (incf count)) arguments)
    count))
```

### The `do-` macros

Every standard iteration macro (`dolist`, `dotimes`, `maphash`'s wrapper `with-hash-table-iterator`) has this structure: *a function does the traversal; a macro hides the `lambda` and establishes a `nil` block so that `(return)` works*. All of our enumerators share the signature `(mapper function . arguments)`, so one macro-defining macro generates the `do-` forms. It builds the inner form with `list` and `list*` instead of a nested backquote, which is where macro-writing macros usually become unreadable.

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(defmacro define-do-macro (name mapper)
  "Define a macro NAME such that (NAME (VARIABLE . ARGUMENTS) . BODY) runs BODY once for
each object produced by (MAPPER function . ARGUMENTS). (RETURN) exits early; the
macro returns NIL. ARGUMENTS are evaluated once, before the iteration begins."
  `(defmacro ,name ((variable &rest arguments) &body body)
     (list 'block 'nil
           (list* ',mapper
                  (list* 'lambda (list variable)
                         (list 'declare (list 'ignorable variable))
                         body)
                  arguments)
           nil)))

(define-do-macro do-permutations map-permutations)
(define-do-macro do-subsets map-subsets)
(define-do-macro do-combinations map-combinations)
(define-do-macro do-weak-compositions map-weak-compositions)
(define-do-macro do-set-partitions map-set-partitions)
(define-do-macro do-dyck-words map-dyck-words)
```

### Inclusion–exclusion, ranking, and the Catalan family

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(defun count-divisible-by-none (n divisors)
  "How many integers in 1..N are divisible by none of DIVISORS, by inclusion-exclusion over
every subset of DIVISORS (the term for a subset is +/- floor(N / lcm))."
  (let ((total 0))
    (do-subsets (subset divisors)
      (incf total (* (if (evenp (length subset)) 1 -1)
                     (floor n (reduce #'lcm subset :initial-value 1)))))
    total))

(defun totient-by-inclusion-exclusion (n)
  "Euler's phi (Chapter 7) as the count of 1..N divisible by none of N's prime factors."
  (count-divisible-by-none n (mapcar #'car (prime-factors n))))

(defun permutation-rank (permutation)
  "The position of PERMUTATION (of 0..n-1) in lexicographic order, from 0."
  (let ((n (length permutation)) (rank 0))
    (loop for tail on permutation
          for i from 0
          do (incf rank (* (count-if (lambda (x) (< x (first tail))) (rest tail))
                           (factorial (- n i 1)))))
    rank))

(defun permutation-unrank (rank n)
  "The permutation of 0..n-1 at position RANK in lexicographic order."
  (check-type rank (integer 0))
  (when (>= rank (factorial n))
    (error "Rank ~D is out of range for permutations of ~D elements" rank n))
  (let ((available (loop for i below n collect i)) (result '()))
    (loop for i from 0 below n
          do (multiple-value-bind (q r) (floor rank (factorial (- n i 1)))
               (let ((chosen (nth q available)))
                 (push chosen result)
                 (setf available (remove chosen available)
                       rank r))))
    (nreverse result)))

(defun dyck->tree (word)
  "A Dyck word is empty, or ( A ) B. The binary tree is NIL, or (tree-of-A tree-of-B)."
  (if (zerop (length word))
      nil
      (let ((depth 0) (split nil))
        (dotimes (i (length word))
          (incf depth (if (char= (char word i) #\() 1 -1))
          (when (zerop depth) (setf split i) (return)))
        (list (dyck->tree (subseq word 1 split))
              (dyck->tree (subseq word (1+ split)))))))

(defun tree->dyck (tree)
  (if (null tree)
      ""
      (concatenate 'string "(" (tree->dyck (first tree)) ")" (tree->dyck (second tree)))))

(defun binary-trees (n)
  "Every binary tree shape with N nodes (a tree is NIL or (left right))."
  (if (zerop n)
      (list nil)
      (loop for left-size from 0 below n
            append (loop for left in (binary-trees left-size)
                         append (loop for right in (binary-trees (- n 1 left-size))
                                      collect (list left right))))))

(defun polygon-diagonals (m)
  "The diagonals (i j), i < j, of a convex polygon with vertices 0..M-1."
  (loop for i below m
        append (loop for j from (+ i 2) below m
                     unless (and (= i 0) (= j (1- m)))
                       collect (list i j))))

(defun chords-cross-p (a b)
  "Do the chords A = (i j) and B = (k l), i<j and k<l, cross in their interiors?"
  (destructuring-bind (i j) a
    (destructuring-bind (k l) b
      (or (< i k j l) (< k i l j)))))

(defun non-crossing-sets (m size)
  "Every set of SIZE pairwise non-crossing diagonals of the M-gon, found by brute force."
  (let ((results '()))
    (do-combinations (set (polygon-diagonals m) size)
      (when (loop for (a . rest) on set always (notany (lambda (b) (chords-cross-p a b)) rest))
        (push set results)))
    (nreverse results)))

(defun diagonal< (a b)
  (or (< (first a) (first b))
      (and (= (first a) (first b)) (< (second a) (second b)))))

(defun triangulations (m)
  "Every triangulation of the convex M-gon, each as a sorted list of its diagonals,
built by choosing the apex of the triangle on the edge (0, M-1) and recursing."
  (labels ((tri (lo hi)
             (if (= (- hi lo) 1)
                 (list '())
                 (loop for mid from (1+ lo) below hi
                       append (loop for left in (tri lo mid)
                                    append (loop for right in (tri mid hi)
                                                 collect (append left right
                                                                 (when (> (- mid lo) 1)
                                                                   (list (list lo mid)))
                                                                 (when (> (- hi mid) 1)
                                                                   (list (list mid hi))))))))))
    (mapcar (lambda (diagonals) (sort (copy-list diagonals) #'diagonal<))
            (tri 0 (1- m)))))
```

## 8.8 Tests: closed forms against enumeration

### Counts, and the shape of the objects

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(deftest test-counting-functions
  (check (equal (loop for n from 0 to 10 collect (factorial n))
                '(1 1 2 6 24 120 720 5040 40320 362880 3628800)))
  (check (= (binomial 5 2) 10))
  (check (= (binomial 5 0) 1))
  (check (= (binomial 5 7) 0))
  (check (= (binomial 5 -1) 0))
  (check (= (binomial 52 5) 2598960))                       ; poker hands
  (check (= (binomial 100 50) 100891344545564193334812497256))
  (check (handler-case (progn (apply #'factorial '(-1)) nil) (type-error () t)))
  ;; Three independent computations of C(n, k) agree for all n <= 40: the multiplicative
  ;; formula, the factorial formula, and Pascal's rule alone.
  (check (loop for n from 0 to 40
               always (let ((row (pascal-row n)))
                        (loop for k from 0 to n
                              always (and (= (nth k row) (binomial n k))
                                          (= (binomial n k)
                                             (/ (factorial n) (* (factorial k) (factorial (- n k))))))))))
  (check (equal (pascal-row 5) '(1 5 10 10 5 1))))

(deftest test-enumerators-have-the-right-counts
  (check (loop for n from 0 to 7
               always (= (count-generated #'map-permutations (loop for i below n collect i))
                         (factorial n))))
  (check (loop for n from 0 to 12
               always (= (count-generated #'map-subsets (loop for i below n collect i)) (expt 2 n))))
  (check (loop for n from 0 to 10
               always (loop for k from 0 to n
                            always (= (count-generated #'map-combinations
                                                       (loop for i below n collect i) k)
                                      (binomial n k)))))
  ;; Every object is what it claims to be, and all objects are distinct:
  (let ((perms (collect-generated #'map-permutations '(0 1 2 3 4))))
    (check (= (length perms) 120))
    (check (= (length (remove-duplicates perms :test #'equal)) 120))
    (check (every (lambda (p) (equal (sort (copy-list p) #'<) '(0 1 2 3 4))) perms))
    (check (equal (first perms) '(0 1 2 3 4)))
    (check (equal (car (last perms)) '(4 3 2 1 0))))
  (let ((subsets (collect-generated #'map-subsets '(a b c))))
    (check (equal subsets '(() (c) (b) (b c) (a) (a c) (a b) (a b c)))))
  (check (equal (collect-generated #'map-combinations '(a b c d) 2)
                '((a b) (a c) (a d) (b c) (b d) (c d))))
  (check (equal (collect-generated #'map-combinations '(a b) 3) '()))
  (check (equal (collect-generated #'map-combinations '(a b) 0) '(())))
  ;; Agreement with the list-building SUBSETS of Chapter 4:
  (check (loop for n from 0 to 8
               always (let ((items (loop for i below n collect i)))
                        (set-equal-p (collect-generated #'map-subsets items) (subsets items)))))
  ;; Fresh lists: keeping what the enumerator hands out is safe
  (let ((kept (collect-generated #'map-permutations '(1 2 3))))
    (check (equal (first kept) '(1 2 3)))
    (check (equal (second kept) '(1 3 2))))
  ;; Positions, not values, are distinct: a repeated value repeats objects
  (let ((perms (collect-generated #'map-permutations '(a a b))))
    (check (= (length perms) 6))
    (check (= (length (remove-duplicates perms :test #'equal)) 3))))

(deftest test-the-do-macros
  (let ((seen '()))
    (do-combinations (c '(1 2 3 4) 2) (push c seen))
    (check (= (length seen) 6)))
  ;; (RETURN) exits early, and the macro returns what RETURN gives:
  (check (equal (do-permutations (p '(1 2 3)) (when (equal p '(2 1 3)) (return p))) '(2 1 3)))
  (check (null (do-subsets (s '(1 2)) s)))
  ;; The argument forms are evaluated exactly once:
  (let ((evaluations 0) (count 0))
    (do-permutations (p (progn (incf evaluations) '(1 2 3))) (incf count))
    (check (= evaluations 1))
    (check (= count 6)))
  ;; The variable is optional to use (no unused-variable noise), and may shadow anything:
  (let ((count 0))
    (do-subsets (ignored '(a b c)) (incf count))
    (check (= count 8)))
  (let ((list '(9)) (seen '()))
    (do-subsets (list '(1 2)) (push list seen))
    (check (= (length seen) 4)))
  ;; The expansion has the documented shape:
  (check (equal (macroexpand-1 '(do-subsets (s xs) (foo s)))
                '(block nil
                  (map-subsets (lambda (s) (declare (ignorable s)) (foo s)) xs)
                  nil))))
```

### Identities: algebra and double counting, checked

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(deftest test-binomial-identities
  ;; Row sums and alternating sums
  (check (loop for n from 0 to 30
               always (= (loop for k from 0 to n sum (binomial n k)) (expt 2 n))))
  (check (loop for n from 1 to 30
               always (zerop (loop for k from 0 to n sum (* (expt -1 k) (binomial n k))))))
  ;; Pascal's rule, symmetry
  (check (loop for n from 1 to 40
               always (loop for k from 1 below n
                            always (= (binomial n k)
                                      (+ (binomial (1- n) (1- k)) (binomial (1- n) k))))))
  (check (loop for n from 0 to 40 always (loop for k from 0 to n always (= (binomial n k) (binomial n (- n k))))))
  ;; Vandermonde, for all m, n <= 10 and all r
  (check (loop for m from 0 to 10
               always (loop for n from 0 to 10
                            always (loop for r from 0 to (+ m n)
                                         always (= (loop for k from 0 to r
                                                         sum (* (binomial m k) (binomial n (- r k))))
                                                   (binomial (+ m n) r))))))
  ;; The special case: sum of squares of a row is the central binomial coefficient
  (check (loop for n from 0 to 30
               always (= (loop for k from 0 to n sum (expt (binomial n k) 2)) (binomial (* 2 n) n))))
  ;; Hockey stick
  (check (loop for r from 0 to 12
               always (loop for n from r to 30
                            always (= (loop for i from r to n sum (binomial i r))
                                      (binomial (1+ n) (1+ r))))))
  ;; Committee-and-chair: sum k C(n, k) = n 2^(n-1), by double counting
  (check (loop for n from 1 to 30
               always (= (loop for k from 0 to n sum (* k (binomial n k))) (* n (expt 2 (1- n))))))
  ;; The binomial theorem on random integers, large exponents included
  (check (for-all ((x (gen-integer -20 20)) (y (gen-integer -20 20)) (n (gen-integer 0 40)))
           (= (expt (+ x y) n)
              (loop for k from 0 to n sum (* (binomial n k) (expt x k) (expt y (- n k))))))))

(deftest test-stars-and-bars-and-multisets
  (check (loop for n from 0 to 8
               always (loop for k from 1 to 8
                            always (= (count-generated #'map-weak-compositions n k)
                                      (binomial (+ n k -1) (1- k))))))
  (check (every (lambda (c) (and (= (length c) 3) (= (reduce #'+ c) 4) (every #'>= c '(0 0 0))))
                (collect-generated #'map-weak-compositions 4 3)))
  (check (equal (collect-generated #'map-weak-compositions 2 2) '((0 2) (1 1) (2 0)))))

(deftest test-inclusion-exclusion
  ;; Against brute force, for every n <= 60 and every subset of {2,3,4,5,6,7} as divisors
  (check (loop for n from 1 to 60
               always (every (lambda (divisors)
                               (= (count-divisible-by-none n divisors)
                                  (count-if (lambda (m) (notany (lambda (d) (zerop (mod m d))) divisors))
                                            (loop for m from 1 to n collect m))))
                             (subsets '(2 3 4 5 6 7)))))
  ;; Chapter 7's totient, a third way
  (check (loop for n from 1 to 300 always (= (totient-by-inclusion-exclusion n) (totient n)))))

(deftest test-derangements
  (check (equal (loop for n from 0 to 9 collect (derangements-by-recurrence n))
                '(1 0 1 2 9 44 265 1854 14833 133496)))
  ;; Three independent computations agree: recurrence, formula, and brute-force enumeration
  (check (loop for n from 0 to 10 always (= (derangements-by-recurrence n) (derangements-by-formula n))))
  (check (loop for n from 0 to 8
               always (let ((indexes (loop for i below n collect i)))
                        (= (derangements-by-recurrence n)
                           (let ((count 0))
                             (do-permutations (p indexes)
                               (when (loop for x in p for i from 0 never (= x i)) (incf count)))
                             count)))))
  ;; D_n / n! approaches 1/e quickly
  (check (< (abs (- (float (/ (derangements-by-recurrence 10) (factorial 10)) 1d0) (exp -1d0)))
            1d-6)))
```

### Stirling and Bell numbers: partitions are equivalence relations

Chapter 5 *counted* equivalence relations by brute force (1, 2, 5, 15). Here partitions are *generated* directly as restricted growth strings, converted to relations, and compared with Chapter 5's relations **as sets**, which proves the bijection (for n ≤ 4) and not just equal counts.

```lisp
;;; [tested] foundations/ch08-combinatorics.lisp
(defun rgs->relation (rgs)
  "The equivalence relation on 0..n-1 whose classes are the blocks of the partition RGS."
  (loop for i from 0 for a in rgs
        append (loop for j from 0 for b in rgs
                     when (= a b) collect (list i j))))

(deftest test-stirling-bell-and-partitions
  (check (equal (loop for n from 0 to 8 collect (bell n)) '(1 1 2 5 15 52 203 877 4140)))
  (check (equal (loop for k from 0 to 5 collect (stirling2 5 k)) '(0 1 15 25 10 1)))
  ;; Partitions generated directly, sorted by number of blocks, give the Stirling numbers
  (check (loop for n from 0 to 8
               always (let ((by-blocks (make-array (1+ n) :initial-element 0)))
                        (do-set-partitions (rgs n)
                          (incf (aref by-blocks (if rgs (1+ (reduce #'max rgs)) 0))))
                        (loop for k from 0 to n always (= (aref by-blocks k) (stirling2 n k))))))
  ;; The number of surjections n -> k is k! S(n, k): Chapter 5 found 36 by brute force
  (check (= (* (factorial 3) (stirling2 4 3)) 36))
  (check (loop for n from 0 to 5
               always (loop for k from 1 to 4
                            always (= (* (factorial k) (stirling2 n k))
                                      (count-if (lambda (f) (function-surjective-p f (loop for i below k collect i)))
                                                (all-functions (loop for i below n collect i)
                                                               (loop for i below k collect i)))))))
  ;; Bijection with Chapter 5: the relations from partitions ARE the equivalence relations
  (check (loop for n from 1 to 4
               always (let* ((domain (loop for i below n collect i))
                             (from-partitions (mapcar #'rgs->relation
                                                      (collect-generated #'map-set-partitions n)))
                             (all-equivalences (remove-if-not
                                                (lambda (r) (equivalence-relation-p r domain))
                                                (subsets (cartesian-product domain domain)))))
                        (and (= (length from-partitions) (length all-equivalences))
                             (set-equal-p from-partitions all-equivalences))))))

(deftest test-catalan-numbers
  (check (equal (loop for n from 0 to 10 collect (catalan n)) '(1 1 2 5 14 42 132 429 1430 4862 16796)))
  (check (loop for n from 0 to 30 always (= (catalan n) (catalan-by-recurrence n))))
  ;; Dyck words, binary trees, and triangulations are counted by Catalan numbers
  (check (loop for n from 0 to 8 always (= (count-generated #'map-dyck-words n) (catalan n))))
  (check (loop for n from 0 to 8 always (= (length (binary-trees n)) (catalan n))))
  (check (loop for n from 1 to 7 always (= (length (triangulations (+ n 2))) (catalan n))))
  ;; The Dyck-word / binary-tree correspondence is a bijection (n <= 7): inverse functions,
  ;; and the image is exactly the set of all binary trees
  (check (loop for n from 0 to 7
               always (let ((words (collect-generated #'map-dyck-words n)))
                        (and (every (lambda (w) (string= w (tree->dyck (dyck->tree w)))) words)
                             (set-equal-p (mapcar #'dyck->tree words) (binary-trees n))))))
  ;; Every generated Dyck word is balanced: no prefix has more ) than (
  (check (every (lambda (w) (and (loop with depth = 0
                                       for c across w
                                       do (incf depth (if (char= c #\() 1 -1))
                                       always (>= depth 0))
                                 (= (count #\( w) (count #\) w))))
                (collect-generated #'map-dyck-words 6)))
  ;; Triangulations, validated against BRUTE FORCE: the maximal sets of pairwise
  ;; non-crossing diagonals of an m-gon have m-3 diagonals, and these are exactly them.
  (check (loop for m from 3 to 8
               always (let ((brute (mapcar (lambda (s) (sort (copy-list s) #'diagonal<))
                                           (non-crossing-sets m (- m 3))))
                            (built (triangulations m)))
                        (and (= (length brute) (length built))
                             (set-equal-p brute built)
                             (every (lambda (diagonals) (= (length diagonals) (- m 3))) built)))))
  (check (= (length (polygon-diagonals 8)) 20)))

(deftest test-permutation-ranking
  ;; Rank and unrank are inverse bijections between permutations and 0..n!-1; and the
  ;; k-th generated permutation (lexicographic) has rank k.
  (check (loop for n from 0 to 6
               always (let ((perms (collect-generated #'map-permutations (loop for i below n collect i))))
                        (loop for p in perms
                              for k from 0
                              always (and (= (permutation-rank p) k)
                                          (equal (permutation-unrank k n) p))))))
  (check (equal (permutation-unrank 0 4) '(0 1 2 3)))
  (check (equal (permutation-unrank 23 4) '(3 2 1 0)))
  ;; Unranking reaches huge permutations without enumerating: rank 10^20 of 25 elements
  (check (let ((p (permutation-unrank (expt 10 20) 25)))
           (and (= (length p) 25)
                (equal (sort (copy-list p) #'<) (loop for i below 25 collect i))
                (= (permutation-rank p) (expt 10 20)))))
  (check (handler-case (progn (permutation-unrank 24 4) nil) (error () t))))
```

## 8.9 Correctness

* **Enumerators.** Each is a structural recursion whose cases partition the objects: `map-permutations` branches on *which item comes first*, `map-subsets` on *whether the first item is in*, `map-combinations` on the same with a size budget and a pruning rule, `map-dyck-words` on *the next character*. The counts in `test-enumerators-have-the-right-counts` check every case against the closed forms; distinctness and well-formedness are checked on the objects themselves.
* **Pruning is safe.** In `map-combinations`, `(< (length remaining) need)` cuts only branches that cannot finish, so no object is lost; the count test for all n ≤ 10, k ≤ n confirms it.
* **Identities.** The algebraic proofs are in §8.5. The tests verify each identity over a range of parameters; **a check for n ≤ 40 is not a proof for all n**, but each identity also has a proof (algebra or double counting), and the checks guard the *implementations* of `binomial` and `pascal-row`.
* **Bijections are checked, not assumed.** For Catalan objects we do not rely on "they have the same count": `dyck->tree` and `tree->dyck` are exhibited, tested as mutual inverses, and their image is shown to be *all* binary trees. The triangulation enumerator is validated against a **brute-force search that does not use its recursion at all** (all combinations of m−3 diagonals, kept if non-crossing).
* **Inclusion–exclusion.** The proof counts each item once: an item lying in exactly j > 0 of the sets contributes Σ_{i=0}^{j} (−1)ⁱ C(j, i) = 0 to the sum, and an item in none contributes 1.

## 8.10 Complexity

| Task | Cost |
|---|---|
| `factorial n`, `binomial n k` | O(n) and O(k) arithmetic operations on growing integers |
| `pascal-row n` | O(n²) additions |
| `map-permutations` | Θ(n · n!) here (each object is built with `append`/`subseq`); Heap's algorithm (Exercise 5) does O(1) amortized work per object |
| `map-subsets`, `map-combinations` | Θ(2ⁿ · n) and Θ(C(n,k) · n) |
| `stirling2` (naive recursion) | exponential in n; a table is O(n²) |
| `permutation-rank` / `-unrank` | O(n²) |

Enumeration cost is **output-sensitive**: the generator cannot beat the number of objects. When only the *count* is needed, use a closed form or a recurrence, never an enumeration. Growth rates worth knowing: n! outgrows every exponential; Cₙ ≈ 4ⁿ / (n^{3/2} √π); Bₙ grows faster than any exponential but slower than n!.

## 8.11 Practical applications

Search-space sizes for brute force and backtracking (Chapters 65 and 70); test-case generation (a combinatorial test suite is `map-combinations` over options); the analysis of hash collisions and birthday paradoxes (Chapter 9); parsing ambiguity (Catalan numbers count parse trees of an ambiguous binary grammar); balanced-structure generation in compilers; random permutations by unranking (Chapter 72) and cryptography (permutation ciphers).

## 8.12 Alternatives and comparisons

| Need | This chapter | Alternative |
|---|---|---|
| all permutations | `map-permutations` (lexicographic, allocates) | Heap's algorithm (swaps in place); Steinhaus–Johnson–Trotter (adjacent swaps) |
| all subsets | `map-subsets` | Gray code order, one element changes per step (Exercise 8) |
| k-th object directly | `permutation-unrank` | combinadics for combinations |
| count only | closed form / recurrence | generating functions |
| laziness | not provided; a mapper is *push-style* | a *pull-style* iterator closure; or a lazy stream (Chapter 15) |

A *push-style* enumerator (it calls you) is easy to write recursively and supports early exit via `return-from`. A *pull-style* one (you ask for the next) needs explicit state but can be interleaved; closures from Chapter 3 provide it.

## 8.13 Common mistakes

* **Ordered versus unordered.** Choosing a committee is C(n, k); choosing a president, treasurer, and secretary is n!/(n−3)!.
* **Overcounting identical items.** Anagrams of AABBC are 5!/(2!2!) = 30, not 120; `map-permutations` on a list with repeated values produces repeats (tested).
* **Off-by-one in stars and bars.** The number of non-negative solutions of x₁+⋯+x_k = n is C(n+k−1, k−1), not C(n+k, k).
* **Inclusion–exclusion with the wrong sign** or forgetting the empty intersection (the whole universe).
* **Floating-point binomials.** C(100, 50) has 30 digits; doubles lose it. Common Lisp's exact integers and rationals are the right tool; the test checks the 30-digit value.
* **Computing `(factorial n)` then dividing** when `binomial` stays small longer.
* **Recursing with no memo** (`stirling2` here is exponential; fine for n ≤ 9, not beyond).
* **Mutating what the enumerator hands you** if the enumerator reuses the object. Ours allocates fresh lists, and the contract says so; many libraries do *not*.
* **Believing a count matches because the numbers agree.** Equal counts do not give a bijection; build it (§8.8).

## 8.14 Macro Verdict

| Construct | Verdict |
|---|---|
| `map-permutations`, `map-subsets`, `map-combinations`, `map-dyck-words`, … | **Functions.** They compose with `collect-generated`, `count-generated`, `apply`; a macro could not be passed as `mapper`. |
| `do-permutations` and the other `do-` forms | **Thin wrappers, justified narrowly:** they save a `lambda` at every call site and establish the `nil` block so that `(return)` works as in `dolist`. Evaluation of the arguments is *not* controlled, so nothing here needed a macro for semantics. |
| `define-do-macro` | **Marginal.** It removes six near-identical macro definitions (rule of three), but it is a macro-writing macro and reads harder than the macros it writes. If you only needed two `do-` forms, write them by hand. The implementation avoids nested backquote on purpose. |
| `catalan`, `binomial`, `bell` | **Functions**, obviously. |

## 8.15 Exercises

1. **(Beginner)** How many ways can 6 people sit at a round table, if rotations count as the same arrangement? Verify by grouping the 720 permutations into rotation classes.
2. **(Beginner)** Prove Pascal's rule algebraically from the factorial formula, then by double counting. Which proof makes the *recurrence* `pascal-row` obvious?
3. **(Intermediate)** How many distinct anagrams does MISSISSIPPI have? Derive the multinomial formula, then verify it by generating the distinct permutations of a shorter word.
4. **(Intermediate)** Prove by inclusion–exclusion that the number of surjections from an n-set onto a k-set is Σⱼ (−1)ʲ C(k, j)(k−j)ⁿ, and test it against `all-functions` of Chapter 5.
5. **(Advanced)** Implement **Heap's algorithm** (generating each permutation from the previous one by one swap) and test that it produces every permutation of 0..n−1 exactly once for n ≤ 7.
6. **(Advanced)** Show that Dyck words of length 2n are in bijection with lattice paths from (0,0) to (n,n) that never go above the diagonal, and with *ballot sequences*. Implement one of the bijections and test it in both directions.
7. **(Advanced)** Prove Cₙ₊₁ = Σᵢ Cᵢ Cₙ₋ᵢ using the Dyck-word decomposition `( A ) B`, and say how `dyck->tree` is *that proof, as code*.
8. **(Advanced)** Implement `map-subsets` in **Gray code order**, so consecutive subsets differ in exactly one element, and test that all 2ⁿ subsets appear once and every step changes one element.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 8.16 Further reading

* Graham, Knuth, and Patashnik, *Concrete Mathematics*, chapters 5 (binomial coefficients) and 6 (special numbers).
* Stanley, *Enumerative Combinatorics*, Volume 1, and, for Catalan numbers, his *Catalan Numbers*.
* Knuth, *The Art of Computer Programming*, Volume 4A (combinatorial algorithms: permutations, combinations, partitions, Gray codes).
* Heap, "Permutations by interchanges," *The Computer Journal* 6(3), 1963.
* Cormen, Leiserson, Rivest, and Stein, *Introduction to Algorithms*, appendix on counting and probability.

## 8.17 Chapter summary

* Sum and product, with the ordered/unordered and repeats/no-repeats table, solve most counting problems; closed forms beat enumeration whenever only the count is needed.
* Enumerators are *mapping functions*; a thin `do-` macro hides the `lambda` and enables `(return)`. All of them are validated by counts and by the objects themselves.
* Identities are proved (algebra, double counting, inclusion–exclusion) and the implementations are checked against them over wide ranges.
* **Equal counts are not bijections.** Partitions ↔ equivalence relations (Chapter 5) and Dyck words ↔ binary trees are checked by building the correspondence; triangulations are validated against a brute-force search that shares no code with the recursion.

---

# Chapter 9: Probability and Statistics

## 9.1 Learning objectives

* model finite random experiments as *exact* probability spaces and compute event probabilities, conditional probabilities, expectations, and variances with rational arithmetic;
* state and use Bayes' rule, independence, linearity of expectation, and the Markov and Chebyshev inequalities;
* resolve classic puzzles (birthday, Monty Hall, base-rate fallacy, coupon collector) *by enumeration* and compare with closed forms;
* design a macro that binds caller-chosen variable names over a product space, and say why a macro is warranted here;
* simulate with Chapter 3's generator and choose test tolerances from Chebyshev's inequality, so tests are deterministic and principled;
* explain why the textbook variance formula fails in floating point, and implement Welford's stable one-pass algorithm.

## 9.2 Motivation

Probability is how we reason about randomized algorithms (Chapter 72), hashing (Chapter 64), expected running time (Chapter 30), machine learning (Part XIV), and cryptographic security (Part XV). Statistics is how we reason about *data*: measuring, summarizing, and deciding whether a number is believable. Human intuition about both is notoriously poor, so this chapter works with **exact answers** you can check, not estimates you must trust.

## 9.3 Intuitive explanation

A random experiment has a list of possible *outcomes*, each with a *weight* (its probability); the weights add to 1. An *event* is a set of outcomes; its probability is the sum of their weights. A *random variable* is a number attached to each outcome (the sum of two dice), and its *expectation* is the weighted average. Everything in this chapter is a transcription of those sentences into code, because **in a finite space, probability is counting with weights**, and Chapter 8 taught us to count.

## 9.4 Formal definition

* A **finite probability space** is a finite set Ω of outcomes with weights P(ω) ≥ 0 and Σ P(ω) = 1. An **event** is A ⊆ Ω, with P(A) = Σ_{ω∈A} P(ω).
* **Conditional probability:** P(A | B) = P(A ∩ B) / P(B), defined when P(B) > 0.
* **Bayes' rule:** P(H | E) = P(E | H) P(H) / P(E), where P(E) = Σ_H P(E | H) P(H).
* Events A and B are **independent** if P(A ∩ B) = P(A) P(B). Events A₁, …, Aₙ are *mutually* independent if this holds for every sub-collection, not just pairs.
* A **random variable** is a function X: Ω → ℝ. Its **expectation** is E[X] = Σ P(ω) X(ω), its **variance** is Var X = E[(X − E[X])²] = E[X²] − E[X]², and the **covariance** is Cov(X, Y) = E[XY] − E[X]E[Y].
* The **product space** of Ω₁ and Ω₂ has outcomes (ω₁, ω₂) with weight P₁(ω₁) P₂(ω₂): two experiments run independently.

## 9.5 Mathematical foundations

* **Linearity of expectation:** E[aX + bY] = aE[X] + bE[Y] *always*, with no independence assumption. *Proof:* the sum Σ P(ω)(aX(ω) + bY(ω)) splits term by term. This is the most useful fact in applied probability.
* **Variance of a sum:** Var(X + Y) = Var X + Var Y + 2 Cov(X, Y); for independent X and Y the covariance is 0.
* **Markov's inequality:** for X ≥ 0 and a > 0, P(X ≥ a) ≤ E[X] / a. *Proof:* E[X] ≥ a · P(X ≥ a), since dropping the part of the sum where X < a only decreases it.
* **Chebyshev's inequality:** P(|X − μ| ≥ k) ≤ Var X / k². *Proof:* apply Markov to (X − μ)² with a = k².
* **Birthday problem:** among n people with d equally likely birthdays, P(some pair shares one) = 1 − ∏_{i=0}^{n−1} (d − i)/d. For d = 365 it first exceeds ½ at n = 23.
* **Indicator trick:** write a count as a sum of 0/1 variables and use linearity. Example: the expected number of colliding *pairs* when n items are hashed uniformly into m bins is C(n, 2)/m, because each pair collides with probability 1/m. Likewise a random permutation has **exactly one fixed point on average**, for every n (each position is fixed with probability 1/n).
* **Binomial distribution:** the number of successes in n independent trials of probability p has P(X = k) = C(n, k) pᵏ (1−p)ⁿ⁻ᵏ, mean np, variance np(1−p).
* **Coupon collector:** with n equally likely coupon types, the probability that all have been seen within t draws is Σⱼ (−1)ʲ C(n, j) ((n−j)/n)ᵗ (inclusion–exclusion, Chapter 8), and the expected number of draws is n·Hₙ, where Hₙ = 1 + ½ + ⋯ + 1/n.
* **Floating-point variance.** For data with a large mean and small spread, E[X²] − (E[X])² subtracts two nearly equal huge numbers: *catastrophic cancellation*. The two-pass formula (subtract the mean first) and **Welford's update** (a running mean and a running sum of squared deviations) are stable.

## 9.6 How it works: pseudocode

```text
P(A)        = sum of weight(w) over outcomes w in A
P(A | B)    = P(A and B) / P(B)                          -- error if P(B) = 0
E[X]        = sum of weight(w) * X(w)
Var X       = E[ (X - E[X])^2 ]
PRODUCT(S1, ..., Sn) = outcomes (w1, ..., wn), weight = product of the weights

WELFORD:    count ← 0;  mean ← 0;  M2 ← 0
    ADD(x):  count ← count + 1
             delta ← x - mean
             mean  ← mean + delta / count
             M2    ← M2 + delta * (x - mean)             -- note: the NEW mean
    population variance = M2 / count;   sample variance = M2 / (count - 1)
```

## 9.7 Common Lisp implementation: exact probability spaces

A space is a list of `(outcome . weight)` with rational weights. Using **rationals** makes every identity an exact equality: no tolerance, no rounding.

```lisp
;;; [tested] foundations/ch09-probability.lisp
(in-package :cs)

(define-condition conditioning-on-null-event (error)
  ()
  (:report "Cannot condition on an event of probability zero."))

(defun valid-space-p (space)
  "Non-negative rational weights summing to exactly 1."
  (and (every (lambda (entry) (and (rationalp (cdr entry)) (>= (cdr entry) 0))) space)
       (= 1 (reduce #'+ space :key #'cdr))))

(defun weighted-space (pairs)
  "A probability space from (outcome . weight) pairs, normalized to total weight 1."
  (let ((total (reduce #'+ pairs :key #'cdr)))
    (unless (and (every (lambda (pair) (and (rationalp (cdr pair)) (>= (cdr pair) 0))) pairs)
                 (plusp total))
      (error "A space needs non-negative rational weights with a positive total: ~S" pairs))
    (mapcar (lambda (pair) (cons (car pair) (/ (cdr pair) total))) pairs)))

(defun uniform-space (outcomes)
  (let ((n (length outcomes)))
    (mapcar (lambda (outcome) (cons outcome (/ 1 n))) outcomes)))

(defun event-probability (space predicate)
  "P(event), the event being the outcomes satisfying PREDICATE."
  (loop for (outcome . weight) in space
        when (funcall predicate outcome) sum weight))

(defun conditional-probability (space event given)
  "P(EVENT | GIVEN); signals CONDITIONING-ON-NULL-EVENT when P(GIVEN) = 0."
  (let ((given-probability (event-probability space given)))
    (when (zerop given-probability)
      (error 'conditioning-on-null-event))
    (/ (event-probability space (lambda (outcome)
                                  (and (funcall event outcome) (funcall given outcome))))
       given-probability)))

(defun expectation (space function)
  "E[X] where X is FUNCTION applied to the outcome."
  (loop for (outcome . weight) in space
        sum (* weight (funcall function outcome))))

(defun space-variance (space function)
  (let ((mu (expectation space function)))
    (expectation space (lambda (outcome) (expt (- (funcall function outcome) mu) 2)))))

(defun covariance (space x y)
  (- (expectation space (lambda (outcome) (* (funcall x outcome) (funcall y outcome))))
     (* (expectation space x) (expectation space y))))

(defun product-spaces (spaces)
  "The product of a list of spaces: outcomes are lists, weights multiply (independence)."
  (if (null spaces)
      (list (cons '() 1))
      (let ((rest (product-spaces (rest spaces))))
        (loop for (outcome . weight) in (first spaces)
              append (loop for (tuple . tuple-weight) in rest
                           collect (cons (cons outcome tuple) (* weight tuple-weight)))))))

(defun power-space (space n)
  "N independent repetitions of SPACE."
  (product-spaces (make-list n :initial-element space)))

(defun distribution-of (space function)
  "The space of VALUES of FUNCTION: equal values merged, weights added."
  (let ((table '()))
    (loop for (outcome . weight) in space
          do (let* ((value (funcall function outcome))
                    (entry (assoc value table :test #'equal)))
               (if entry
                   (incf (cdr entry) weight)
                   (push (cons value weight) table))))
    (nreverse table)))

(defun bayes-update (prior likelihood)
  "PRIOR is a space of hypotheses; LIKELIHOOD maps a hypothesis to P(evidence | hypothesis).
Returns the posterior space."
  (weighted-space (mapcar (lambda (entry)
                            (cons (car entry) (* (cdr entry) (funcall likelihood (car entry)))))
                          prior)))
```

### The macros: binding the caller's names over a product space

`(probability ((d1 die) (d2 die)) (= (+ d1 d2) 7))` reads as ordinary mathematics: *the probability, over two independent dice d1 and d2, that they sum to 7.* The macro must bind the **names the caller chose** (`d1`, `d2`) inside the caller's own expression, which a function cannot do (this is exactly the reason `for-all` in Chapter 3 is a macro). The space forms are evaluated **once, left to right**, before any outcome is visited; everything else is ordinary functions.

```lisp
;;; [tested] foundations/ch09-probability.lisp
(defmacro probability ((&rest bindings) event &key given)
  "The probability of EVENT over the product of the spaces in BINDINGS, ((variable space) ...),
with each VARIABLE bound to its component of the outcome. With :GIVEN, the conditional
probability. Space forms are evaluated once, left to right."
  (with-gensyms (outcome)
    (flet ((predicate (form)
             `(lambda (,outcome)
                (destructuring-bind ,(mapcar #'first bindings) ,outcome
                  (declare (ignorable ,@(mapcar #'first bindings)))
                  ,form))))
      (let ((space `(product-spaces (list ,@(mapcar #'second bindings)))))
        (if given
            `(conditional-probability ,space ,(predicate event) ,(predicate given))
            `(event-probability ,space ,(predicate event)))))))

(defmacro expected-value ((&rest bindings) expression)
  "The expectation of EXPRESSION over the product of the spaces in BINDINGS."
  (with-gensyms (outcome)
    `(expectation (product-spaces (list ,@(mapcar #'second bindings)))
                  (lambda (,outcome)
                    (destructuring-bind ,(mapcar #'first bindings) ,outcome
                      (declare (ignorable ,@(mapcar #'first bindings)))
                      ,expression)))))
```

### Classic problems, as data

```lisp
;;; [tested] foundations/ch09-probability.lisp
(defparameter *die* (uniform-space '(1 2 3 4 5 6)))

(defun birthday-collision-probability (people days)
  "Exact P(at least two of PEOPLE share a birthday among DAYS equally likely days)."
  (- 1 (loop with product = 1
             for i from 0 below people
             do (setf product (* product (/ (max 0 (- days i)) days)))
             finally (return product))))

(defun monty-hall-space ()
  "Outcomes (prize pick host). Prize and pick are uniform over doors 1..3. The host KNOWS:
he opens a door that is neither the pick nor the prize, choosing uniformly when he has
two goat doors to choose from."
  (let ((entries '()))
    (dolist (prize '(1 2 3))
      (dolist (pick '(1 2 3))
        (let ((options (remove-if (lambda (door) (or (= door pick) (= door prize))) '(1 2 3))))
          (dolist (host options)
            (push (cons (list prize pick host) (/ 1 (* 9 (length options)))) entries)))))
    (weighted-space (nreverse entries))))

(defun ignorant-host-space ()
  "The variant in which the host does NOT know: he opens a uniformly random door other than
the pick, and may reveal the prize."
  (let ((entries '()))
    (dolist (prize '(1 2 3))
      (dolist (pick '(1 2 3))
        (dolist (host (remove pick '(1 2 3)))
          (push (cons (list prize pick host) 1/18) entries))))
    (weighted-space (nreverse entries))))

(defun coupon-all-seen-probability (types draws)
  "P(every one of TYPES coupon types has appeared within DRAWS draws), by inclusion-exclusion."
  (loop for j from 0 to types
        sum (* (expt -1 j) (binomial types j) (expt (/ (- types j) types) draws))))

(defun harmonic-number (n)
  (loop for i from 1 to n sum (/ 1 i)))
```

### Tests: the space machinery and the classic puzzles

```lisp
;;; [tested] foundations/ch09-probability.lisp
(deftest test-spaces-and-validation
  (check (valid-space-p *die*))
  (check (= (event-probability *die* #'evenp) 1/2))
  (check (= (expectation *die* #'identity) 7/2))
  (check (= (space-variance *die* #'identity) 35/12))
  (check (valid-space-p (weighted-space '((a . 1) (b . 2) (c . 5)))))
  (check (equal (weighted-space '((a . 1) (b . 3))) '((a . 1/4) (b . 3/4))))
  ;; Bad weights are rejected
  (check (handler-case (progn (weighted-space '((a . -1) (b . 2))) nil) (error () t)))
  (check (handler-case (progn (weighted-space '((a . 0) (b . 0))) nil) (error () t)))
  (check (handler-case (progn (weighted-space '((a . 0.5) (b . 0.5))) nil) (error () t)))
  (check (not (valid-space-p '((a . 1/2) (b . 1/3)))))
  ;; Conditioning on an impossible event is an error, not a division by zero
  (check (handler-case (conditional-probability *die* #'evenp (lambda (x) (> x 6)))
           (conditioning-on-null-event () t)))
  ;; Product spaces: sizes and total weight
  (check (= (length (power-space *die* 3)) 216))
  (check (valid-space-p (power-space *die* 3)))
  (check (valid-space-p (product-spaces '())))
  (check (= (event-probability (product-spaces '()) (constantly t)) 1)))

(deftest test-the-probability-macros
  (check (= (probability ((a *die*) (b *die*)) (= (+ a b) 7)) 1/6))
  (check (= (probability ((a *die*) (b *die*)) (or (= a 6) (= b 6))) 11/36))
  (check (= (probability ((a *die*) (b *die*)) (= (+ a b) 7) :given (= a 3)) 1/6))
  (check (= (probability ((a *die*) (b *die*)) (= a 6) :given (= (+ a b) 12)) 1))
  (check (= (expected-value ((a *die*) (b *die*)) (+ a b)) 7))
  ;; Space forms are evaluated exactly once, even though the macro visits 36 outcomes
  (let ((evaluations 0))
    (probability ((a (progn (incf evaluations) *die*))) (evenp a))
    (check (= evaluations 1)))
  ;; No capture: variables named like the macro's own parameters work
  (check (= (probability ((outcome *die*) (bindings *die*)) (< outcome bindings)) 5/12))
  ;; The expansion has the documented shape
  (check (eq (first (macroexpand-1 '(probability ((a s)) (foo a)))) 'event-probability))
  (check (eq (first (macroexpand-1 '(probability ((a s)) (foo a) :given (bar a))))
             'conditional-probability)))

(deftest test-independence
  (let ((two-dice (product-spaces (list *die* *die*))))
    ;; The sum being 7 is independent of the first die; the sum being 8 is not.
    (flet ((independent-p (a b)
             (= (event-probability two-dice (lambda (o) (and (funcall a o) (funcall b o))))
                (* (event-probability two-dice a) (event-probability two-dice b)))))
      (check (independent-p (lambda (o) (= 7 (+ (first o) (second o)))) (lambda (o) (= 3 (first o)))))
      (check (not (independent-p (lambda (o) (= 8 (+ (first o) (second o)))) (lambda (o) (= 3 (first o))))))))
  ;; Pairwise independent does NOT mean mutually independent.
  (let ((coins (power-space '((h . 1/2) (tl . 1/2)) 2)))
    (flet ((p (&rest predicates)
             (event-probability coins (lambda (o) (every (lambda (f) (funcall f o)) predicates))))
           (first-heads (o) (eq (first o) 'h))
           (second-heads (o) (eq (second o) 'h))
           (equal-coins (o) (eq (first o) (second o))))
      (check (= (p #'first-heads #'second-heads) (* (p #'first-heads) (p #'second-heads))))
      (check (= (p #'first-heads #'equal-coins) (* (p #'first-heads) (p #'equal-coins))))
      (check (= (p #'second-heads #'equal-coins) (* (p #'second-heads) (p #'equal-coins))))
      (check (/= (p #'first-heads #'second-heads #'equal-coins)
                 (* (p #'first-heads) (p #'second-heads) (p #'equal-coins)))))))

(deftest test-bayes-and-the-base-rate-fallacy
  ;; 1% of people are sick. The test detects 99% of the sick and wrongly flags 5% of the healthy.
  (let* ((prior (weighted-space '((sick . 1/100) (healthy . 99/100))))
         (posterior (bayes-update prior (lambda (h) (if (eq h 'sick) 99/100 5/100)))))
    ;; A positive result makes you sick with probability only 1/6.
    (check (= (cdr (assoc 'sick posterior)) 1/6))
    (check (valid-space-p posterior))
    ;; The same number, computed a second way: a two-stage space and conditioning
    (let ((two-stage (weighted-space
                      (loop for (state . p) in prior
                            append (list (cons (list state :positive)
                                               (* p (if (eq state 'sick) 99/100 5/100)))
                                         (cons (list state :negative)
                                               (* p (if (eq state 'sick) 1/100 95/100))))))))
      (check (valid-space-p two-stage))
      (check (= 1/6 (conditional-probability two-stage
                                             (lambda (o) (eq (first o) 'sick))
                                             (lambda (o) (eq (second o) :positive)))))
      (check (= (event-probability two-stage (lambda (o) (eq (second o) :positive)))
                (+ (* 1/100 99/100) (* 99/100 5/100)))))))

(deftest test-monty-hall
  (let ((space (monty-hall-space)))
    (check (valid-space-p space))
    ;; Unconditionally: staying wins 1/3 of the time, switching wins 2/3
    (check (= (event-probability space (lambda (o) (= (first o) (second o)))) 1/3))
    (check (= (event-probability space (lambda (o) (/= (first o) (second o)))) 2/3))
    ;; You pick door 1; the host opens door 3. The prize is behind door 2 with probability 2/3:
    (flet ((picked-1-host-3 (o) (and (= (second o) 1) (= (third o) 3))))
      (check (= (conditional-probability space (lambda (o) (= (first o) 2)) #'picked-1-host-3) 2/3))
      (check (= (conditional-probability space (lambda (o) (= (first o) 1)) #'picked-1-host-3) 1/3))))
  ;; If the host does NOT know where the prize is, and happens to reveal a goat, the odds are even:
  (let ((space (ignorant-host-space)))
    (check (valid-space-p space))
    (check (= (conditional-probability space
                                       (lambda (o) (= (first o) (second o)))
                                       (lambda (o) (/= (third o) (first o))))
              1/2))))

(deftest test-birthday-problem
  (check (= (birthday-collision-probability 0 365) 0))
  (check (= (birthday-collision-probability 1 365) 0))
  (check (= (birthday-collision-probability 366 365) 1))
  (check (< (birthday-collision-probability 22 365) 1/2))
  (check (> (birthday-collision-probability 23 365) 1/2))
  (check (< (abs (- (float (birthday-collision-probability 23 365) 1d0) 0.5072972343d0)) 1d-9))
  ;; The formula agrees with exhaustive enumeration for every small case
  (check (loop for days from 1 to 7
               always (loop for people from 0 to 5
                            always (let ((space (power-space (uniform-space (loop for d below days collect d))
                                                             people)))
                                     (= (birthday-collision-probability people days)
                                        (event-probability space
                                                           (lambda (o) (/= (length (remove-duplicates o))
                                                                           (length o))))))))))

(deftest test-linearity-of-expectation-by-enumeration
  ;; Expected collisions: n items into m bins, by enumeration of all m^n assignments
  (check (= (expected-value ((a *die*) (b *die*))  (if (= a b) 1 0)) 1/6))
  (let ((bin (uniform-space '(0 1 2 3))))
    (check (= (expected-value ((a bin) (b bin) (c bin) (d bin))
                (+ (if (= a b) 1 0) (if (= a c) 1 0) (if (= a d) 1 0)
                   (if (= b c) 1 0) (if (= b d) 1 0) (if (= c d) 1 0)))
              3/2)))                                                  ; C(4,2)/4
  (check (loop for n from 0 to 5
               always (loop for m from 1 to 5
                            always (= (expectation (power-space (uniform-space (loop for i below m collect i)) n)
                                                   (lambda (o) (loop for (x . rest) on o
                                                                     sum (count x rest))))
                                      (/ (binomial n 2) m)))))
  ;; A random permutation has exactly ONE fixed point on average, for every n
  ;; (here over all n! permutations of Chapter 8), and no fixed point with probability D_n / n!
  (check (loop for n from 1 to 7
               always (let ((space (uniform-space (collect-generated #'map-permutations
                                                                     (loop for i below n collect i)))))
                        (and (= 1 (expectation space (lambda (p) (loop for x in p for i from 0 count (= x i)))))
                             (= (event-probability space (lambda (p) (loop for x in p for i from 0 never (= x i))))
                                (/ (derangements-by-recurrence n) (factorial n))))))))

(deftest test-binomial-distribution
  (let ((bernoulli (weighted-space '((1 . 1/3) (0 . 2/3)))) (p 1/3))
    (check (loop for n from 0 to 8
                 always (let* ((space (power-space bernoulli n))
                               (counts (distribution-of space (lambda (o) (reduce #'+ o)))))
                          (and (loop for k from 0 to n
                                     always (= (cdr (assoc k counts))
                                               (* (binomial n k) (expt p k) (expt (- 1 p) (- n k)))))
                               (= (expectation space (lambda (o) (reduce #'+ o))) (* n p))
                               (= (space-variance space (lambda (o) (reduce #'+ o)))
                                  (* n p (- 1 p)))))))))

(deftest test-coupon-collector
  ;; The inclusion-exclusion formula against brute-force enumeration (3 types, up to 7 draws)
  (check (loop for draws from 0 to 7
               always (= (coupon-all-seen-probability 3 draws)
                         (event-probability (power-space (uniform-space '(0 1 2)) draws)
                                            (lambda (o) (= 3 (length (remove-duplicates o))))))))
  ;; Expected draws = n H_n, as the sum of P(not done after t draws), truncated where the
  ;; tail is below 10^-9 (exact rational arithmetic throughout)
  (check (loop for n from 1 to 4
               always (< (abs (- (loop for draws from 0 below 300
                                       sum (- 1 (coupon-all-seen-probability n draws)))
                                 (* n (harmonic-number n))))
                         1/1000000000)))
  (check (= (* 3 (harmonic-number 3)) 11/2)))
```

### Linearity, variance, Markov, and Chebyshev on 200 random spaces

These are *proved* theorems; the tests check the **implementations** (and would catch, say, a wrong covariance) on random spaces with exact rational arithmetic. Each random space has up to 8 outcomes with weights 1…9, and two random variables X, Y with values in 0…20.

```lisp
;;; [tested] foundations/ch09-probability.lisp
(defun gen-triples ()
  "A generator of lists of (weight x y) triples."
  (gen-list (lambda (rng)
              (list (1+ (random-below rng 9)) (random-below rng 21) (random-below rng 21)))
            :max-length 8))

(defun triples->space (triples)
  (weighted-space (mapcar (lambda (triple) (cons triple (first triple))) triples)))

(deftest test-expectation-laws-on-random-spaces
  (check (for-all ((triples (gen-triples)))
           (or (null triples)
               (let* ((space (triples->space triples))
                      (x #'second) (y #'third)
                      (mu (expectation space x))
                      (var (space-variance space x)))
                 (and (valid-space-p space)
                      ;; linearity of expectation, with dependent X and Y
                      (= (expectation space (lambda (o) (+ (* 3 (funcall x o)) (* -2 (funcall y o)))))
                         (- (* 3 mu) (* 2 (expectation space y))))
                      ;; the variance of a sum includes the covariance
                      (= (space-variance space (lambda (o) (+ (funcall x o) (funcall y o))))
                         (+ var (space-variance space y) (* 2 (covariance space x y))))
                      ;; Var X = E[X^2] - E[X]^2
                      (= var (- (expectation space (lambda (o) (expt (funcall x o) 2))) (expt mu 2)))
                      ;; Markov: P(X >= a) <= E[X]/a
                      (loop for a from 1 to 5
                            always (<= (event-probability space (lambda (o) (>= (funcall x o) a)))
                                       (/ mu a)))
                      ;; Chebyshev: P(|X - mu| >= k) <= Var/k^2
                      (loop for k in '(1 2 5)
                            always (<= (event-probability space (lambda (o) (>= (abs (- (funcall x o) mu)) k)))
                                       (/ var (* k k))))
                      ;; the law of total probability, splitting on X >= 10
                      (let ((b (lambda (o) (>= (funcall x o) 10)))
                            (a (lambda (o) (evenp (funcall y o)))))
                        (or (zerop (event-probability space b))
                            (zerop (event-probability space (complement b)))
                            (= (event-probability space a)
                               (+ (* (conditional-probability space a b) (event-probability space b))
                                  (* (conditional-probability space a (complement b))
                                     (event-probability space (complement b))))))))))))
  ;; Independence: on a PRODUCT space, E[XY] = E[X]E[Y] and variances add
  (check (for-all ((s1 (gen-triples)) (s2 (gen-triples)))
           (or (null s1) (null s2)
               (let* ((a (triples->space s1)) (b (triples->space s2))
                      (both (product-spaces (list a b)))
                      (x (lambda (o) (second (first o))))
                      (y (lambda (o) (third (second o)))))
                 (and (zerop (covariance both x y))
                      (= (space-variance both (lambda (o) (+ (funcall x o) (funcall y o))))
                         (+ (space-variance both x) (space-variance both y)))))))))

(deftest test-chebyshev-is-tight
  ;; X = +-k with probability 1/(2k^2) each, else 0: variance 1 and P(|X| >= k) = 1/k^2 exactly.
  (dolist (k '(1 2 3 5 10))
    (let ((space (weighted-space (list (cons (- k) (/ 1 (* 2 k k)))
                                       (cons k (/ 1 (* 2 k k)))
                                       (cons 0 (- 1 (/ 1 (* k k))))))))
      (check (= (space-variance space #'identity) 1))
      (check (= (event-probability space (lambda (x) (>= (abs x) k))) (/ 1 (* k k)))))))
```

## 9.8 Simulation with a principled tolerance

Simulation estimates a probability by the fraction of trials in which an event occurs. It needs a random source that is **reproducible** (Chapter 3's Park–Miller generator), and a tolerance that is **derived, not guessed**. The sample proportion of N independent trials with success probability p has variance p(1−p)/N, so by Chebyshev's inequality it differs from p by more than √(p(1−p)/(N·δ)) with probability at most δ. Choosing δ = 1% gives a tolerance a *random* seed would exceed only 1% of the time, so passing at a fixed seed is not a lucky seed in disguise.

```lisp
;;; [tested] foundations/ch09-probability.lisp
(defun simulate-probability (rng trials experiment)
  "The fraction (a double-float) of TRIALS in which (funcall EXPERIMENT RNG) is true."
  (/ (loop repeat trials count (funcall experiment rng)) (float trials 1d0)))

(defun proportion-tolerance (p trials failure-probability)
  "By Chebyshev: the sample proportion of TRIALS independent trials differs from P by more
than the returned amount with probability at most FAILURE-PROBABILITY."
  (sqrt (/ (* (float p 1d0) (- 1d0 (float p 1d0))) (* trials failure-probability))))

(deftest test-simulation-against-exact-answers
  (dolist (seed '(1 424242 20240101))
    (let ((rng (make-rng seed)))
      ;; Two dice sum to 7: exact 1/6
      (let ((estimate (simulate-probability
                       rng 60000
                       (lambda (r) (= 7 (+ (1+ (random-below r 6)) (1+ (random-below r 6))))))))
        (check (< (abs (- estimate (/ 1d0 6))) (proportion-tolerance 1/6 60000 0.01d0))))
      ;; The birthday problem with 23 people: exact value above 1/2
      (let ((estimate (simulate-probability
                       rng 20000
                       (lambda (r)
                         (let ((days (loop repeat 23 collect (random-below r 365))))
                           (/= (length (remove-duplicates days)) 23)))))
            (exact (birthday-collision-probability 23 365)))
        (check (< (abs (- estimate (float exact 1d0)))
                  (proportion-tolerance exact 20000 0.01d0))))))
  ;; The tolerance shrinks like 1/sqrt(N):
  (check (< (abs (- (/ (proportion-tolerance 1/2 10000 0.01d0)
                       (proportion-tolerance 1/2 40000 0.01d0))
                    2d0))
            1d-9)))
```

## 9.9 Statistics: stable variance

```lisp
;;; [tested] foundations/ch09-probability.lisp
(defun mean (list)
  (/ (reduce #'+ list) (length list)))

(defun population-variance (list)
  "Two-pass: subtract the mean first. Stable."
  (let ((m (mean list)))
    (/ (reduce #'+ (mapcar (lambda (x) (expt (- x m) 2)) list)) (length list))))

(defun sample-variance (list)
  "Bessel's correction: divide by n - 1."
  (let ((m (mean list)))
    (/ (reduce #'+ (mapcar (lambda (x) (expt (- x m) 2)) list)) (1- (length list)))))

(defun naive-population-variance (list)
  "E[x^2] - mean^2. UNSTABLE in floating point: shown here to be avoided."
  (- (/ (reduce #'+ (mapcar (lambda (x) (* x x)) list)) (length list))
     (expt (mean list) 2)))

(defun make-welford ()
  "A closure accumulating a stream with Welford's algorithm. Messages: (:add x), :count,
:mean, :variance (population) and :sample-variance. O(1) time per item, O(1) memory."
  (let ((count 0) (running-mean 0) (sum-of-squares 0))
    (lambda (message &optional x)
      (ecase message
        (:add (incf count)
         (let ((delta (- x running-mean)))
           (incf running-mean (/ delta count))
           (incf sum-of-squares (* delta (- x running-mean))))
         x)
        (:count count)
        (:mean running-mean)
        (:variance (/ sum-of-squares count))
        (:sample-variance (/ sum-of-squares (1- count)))))))

(defun welford-variance (list)
  (let ((w (make-welford)))
    (dolist (x list) (funcall w :add x))
    (funcall w :variance)))

(deftest test-statistics-in-exact-arithmetic
  (check (= (mean '(1 2 3 4)) 5/2))
  (check (= (population-variance '(2 4 4 4 5 5 7 9)) 4))        ; the classic: mean 5, sd 2
  (check (= (sample-variance '(2 4 4 4 5 5 7 9)) 32/7))
  ;; In exact arithmetic, all three formulas and Welford agree on random data
  (check (for-all ((xs (gen-list (gen-integer -1000 1000) :max-length 12)))
           (or (null xs)
               (let ((exact (population-variance xs)))
                 (and (= exact (naive-population-variance xs))
                      (= exact (welford-variance xs))
                      (let ((w (make-welford)))
                        (dolist (x xs) (funcall w :add x))
                        (and (= (funcall w :count) (length xs))
                             (= (funcall w :mean) (mean xs))))))))))

(deftest test-catastrophic-cancellation
  ;; Four measurements near one billion. Exact arithmetic: the offsets 4 7 13 16 have
  ;; population variance exactly 45/2.
  (let* ((data '(1000000004d0 1000000007d0 1000000013d0 1000000016d0))
         (exact (population-variance (mapcar #'rational data))))
    (check (= exact 45/2))
    ;; The textbook one-pass formula in double precision is wildly wrong (squares near 10^18
    ;; are spaced 128 apart), while two-pass and Welford are accurate:
    (check (> (abs (- (naive-population-variance data) 22.5d0)) 1d0))
    (check (minusp (naive-population-variance data)))              ; a NEGATIVE variance
    (check (< (abs (- (population-variance data) 22.5d0)) 1d-6))
    (check (< (abs (- (welford-variance data) 22.5d0)) 1d-6))))
```

On the SBCL used for this book the naive formula returns **-128.0**: a *negative* variance, which is impossible. (Measured: with the offsets 4, 7, 13, 16 shifted by 10⁸ the naive result is already inexact (22.0), and at a shift of 10⁹ it is -128.0.) The last test relies on IEEE 754 binary64 arithmetic with no extended-precision intermediates, which is what SBCL uses on x86-64. On an implementation or CPU that kept 80-bit intermediates the naive result could be less wrong, though still not exact.)

## 9.10 Correctness

* **Spaces, events, expectations:** direct transcriptions of §9.4; the tests check them against hand-computed values (E[die] = 7/2, Var = 35/12) and validate that every constructed space has total weight exactly 1.
* **The theorems** (linearity, variance of a sum, Markov, Chebyshev, total probability) are proved in §9.5. The 200-space tests check that *the implementations satisfy them exactly*, with rational arithmetic, so a single wrong weight or sign would break an equality. Chebyshev's **tightness** is shown by an explicit family (`test-chebyshev-is-tight`).
* **Enumeration versus formula:** birthday (days ≤ 7, people ≤ 5), expected collisions, the fixed-point average (all permutations for n ≤ 7), the binomial distribution (n ≤ 8), and the coupon collector probabilities (3 types, ≤ 7 draws) are each computed twice, by a closed form and by enumerating the product space, and must be equal.
* **Welford's algorithm:** the invariant is that after k items, `running-mean` is the mean of those k items and `sum-of-squares` is Σ (xᵢ − mean)². Adding x updates the mean by δ/(k+1) and the sum by δ·(x − new mean); this is checked exactly on rationals against the two-pass definition.
* **Simulation:** what a passing test establishes is statistical: "the observed frequency is within a distance that would be exceeded with probability at most 1% if the exact answer were right". It is evidence about the generator and the code, not a proof.

## 9.11 Complexity

| Operation | Cost |
|---|---|
| `event-probability`, `expectation` on a space of size s | O(s) |
| `product-spaces` / `power-space` of n copies of an s-outcome space | sⁿ outcomes: exponential in n |
| `distribution-of` | O(s · distinct values) with the association list |
| Welford | O(1) per item, O(1) memory (one pass, streaming) |
| simulation to error ε | O(1/ε²) trials (error shrinks like 1/√N) |

Exact enumeration is a *reference implementation*: it is the specification against which closed forms and simulations are checked, and it stops being feasible around 10⁷ outcomes. Closed forms and dynamic programming (Chapter 91) handle larger cases; Monte Carlo handles the rest, at a precision that improves only as the square root of the work.

## 9.12 Practical applications

Expected-time analysis of quicksort and hashing (Chapters 58 and 64); randomized algorithms and their failure probabilities (Chapter 72); spam filters and diagnostic systems (Bayes); A/B testing; reliability engineering; cryptography (the birthday bound sets the collision resistance of a hash: an n-bit hash needs about 2^(n/2) inputs for a collision, which is why Chapter 156 treats 128-bit hashes as broken for that purpose); streaming statistics (Welford) in monitoring systems.

## 9.13 Alternatives and comparisons

| Task | This chapter | Alternative |
|---|---|---|
| probabilities of finite experiments | exact enumeration with rationals | closed forms; dynamic programming over states |
| large or continuous spaces | simulation with a seeded generator | analytic distributions; MCMC |
| variance of data | two-pass or Welford | naive formula (only in exact arithmetic) |
| variance of data that arrives in parts | merge Welford accumulators (Exercise 6) | recompute from scratch |
| random numbers | Park–Miller (reproducible, portable) | the implementation's `random` (unspecified algorithm; fine for simulation, unreproducible across systems); a cryptographic generator for security (Chapter 160) |

## 9.14 Common mistakes

* **Confusing P(A | B) with P(B | A).** The base-rate fallacy: a test that is "99% accurate" can still mean a positive result is only 1/6 likely to be right (tested).
* **Assuming independence.** Events can be pairwise independent without being mutually independent (the two-coins example).
* **Monty Hall without the host's knowledge.** The 2/3 answer depends on the host *knowing* where the prize is; with an ignorant host who happens to reveal a goat, the odds are 1/2 (both tested).
* **The gambler's fallacy.** Independent trials have no memory.
* **Probabilities as floats.** Sums of probabilities rarely equal 1 exactly in floating point; exact rationals avoid the whole class of errors, at a cost in speed.
* **`E[X²] − E[X]²` in floating point** (tested above). Use two-pass or Welford.
* **Population versus sample variance.** Divide by n for the population, by n − 1 for an unbiased estimate from a sample.
* **Choosing a simulation tolerance by trial and error.** Derive it (Chebyshev), then the test means something.
* **Seeding with the clock in tests,** which makes a failure unreproducible.
* **Comparing events by identity.** An event is a *predicate over outcomes*; two different predicates can describe the same event.

## 9.15 Macro Verdict

| Construct | Verdict |
|---|---|
| `event-probability`, `expectation`, `product-spaces`, `bayes-update`, simulation, Welford | **Functions.** Spaces and predicates are values; these compose with `mapcar`, `loop`, and each other. Welford is a **closure** (Chapter 3) because its state is private and its interface is a message. |
| `probability`, `expected-value` | **Macros earn their keep, narrowly:** they bind the *caller's variable names* over a product space and evaluate the space forms once, left to right (the same reason as `for-all`). Everything they expand into is a function. |
| a macro for defining named distributions | **Not warranted:** a function returning a space does it. |

## 9.16 Exercises

1. **(Beginner)** The Chevalier de Méré asked: is it more likely to get at least one six in 4 rolls of a die, or at least one double six in 24 rolls of two dice? Compute both exactly, and confirm the first by enumerating all 6⁴ outcomes.
2. **(Beginner)** Prove linearity of expectation without assuming independence, and show with `expectation` a dependent pair for which E[XY] ≠ E[X]E[Y] while E[X + Y] = E[X] + E[Y].
3. **(Intermediate)** A family has two children. What is P(both boys | at least one is a boy)? What is P(both boys | the older is a boy)? Compute both with `conditional-probability` and explain the difference.
4. **(Intermediate)** Using `power-space`, derive the distribution of the *maximum* of two dice and verify that its expectation is 161/36.
5. **(Intermediate)** Prove that the variance of a Binomial(n, p) variable is np(1−p) using indicator variables (a sum of n independent Bernoulli variables), and test it with `expected-value`.
6. **(Advanced)** Extend `make-welford` with a `:merge` message that combines two accumulators exactly (the parallel algorithm of Chan, Golub, and LeVeque), and test that merging two halves equals processing the whole.
7. **(Advanced)** Measure how the error of `naive-population-variance` grows as you add a larger and larger constant shift to a fixed data set, and find the shift at which it first becomes useless.
8. **(Advanced)** Show that Chebyshev's inequality cannot be improved without further assumptions: construct, for each k, a distribution with equality (the test `test-chebyshev-is-tight` does this; derive it).

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 9.17 Further reading

* Grinstead and Snell, *Introduction to Probability* (freely available from the authors).
* Feller, *An Introduction to Probability Theory and Its Applications*, Volume 1.
* Mitzenmacher and Upfal, *Probability and Computing*.
* Motwani and Raghavan, *Randomized Algorithms*.
* Welford, "Note on a method for calculating corrected sums of squares and products," *Technometrics* 4(3), 1962.
* Chan, Golub, and LeVeque, "Algorithms for computing the sample variance: analysis and recommendations," *The American Statistician* 37(3), 1983.
* Goldberg, "What every computer scientist should know about floating-point arithmetic," *ACM Computing Surveys* 23(1), 1991.
* Claessen and Hughes, "QuickCheck," *ICFP 2000* (random testing, Chapter 3).

## 9.18 Chapter summary

* In a finite probability space, probability is counting with weights; with rational weights every identity is an exact equality.
* Conditioning, Bayes' rule, independence, expectation, variance, linearity of expectation, Markov, and Chebyshev are a few lines of code each, and are checked here on hundreds of random spaces.
* Puzzles that fool intuition (birthday, Monty Hall, base rates, coupon collector, fixed points) become short enumerations that agree with their closed forms.
* A macro that binds caller-chosen names over a product space is warranted for the same reason `for-all` is.
* Simulation needs a reproducible generator and a derived tolerance; the naive variance formula fails catastrophically in floating point, and Welford's algorithm does not.

---

# Chapter 10: Information Theory

## 10.1 Learning objectives

* define entropy, joint and conditional entropy, mutual information, and KL divergence, and state the identities that connect them;
* explain Shannon's source-coding idea and build **Huffman codes**, checking that the average length lies in [H, H + 1) and that no prefix code does better;
* state Kraft's inequality and use it in both directions (to test a code and to construct one);
* compute the capacity of a binary symmetric channel and see where it comes from;
* implement and **exhaustively test** a single-error-correcting Hamming code;
* write a macro that analyzes a code table at compile time and generates a specialized decoder.

## 10.2 Motivation

Information theory answers two engineering questions: *how few bits are needed to represent data* (compression) and *how reliably can bits be sent over a noisy channel* (error correction). Its quantities reappear everywhere: entropy and KL divergence are the loss functions of machine learning (Part XIV), information gain drives decision trees (Chapter 145), Huffman coding is inside every `zip` file (Chapter 91), and the birthday-style limits of Chapter 9 combine with entropy to size hash functions and keys (Part XV). This chapter closes the mathematical foundations of Part I.

## 10.3 Intuitive explanation

Measure *surprise*. An event of probability p is surprising by −log₂ p **bits**: a fair coin flip carries 1 bit, a one-in-a-million event carries about 20. The **entropy** of a source is its average surprise, and it is the best possible average number of bits per symbol for any lossless code. Codes that achieve it give frequent symbols short codewords and rare symbols long ones (Morse code does this by hand). **Mutual information** measures how many bits one variable tells you about another. A **noisy channel** destroys some bits, and carefully added redundancy (a *code*) lets the receiver detect and repair the damage, at a cost in rate.

## 10.4 Formal definition

For a distribution p over values x (with 0·log 0 := 0), and logarithms to base 2:

* **Entropy:** H(X) = −Σ p(x) log₂ p(x).
* **Joint entropy** H(X, Y) is the entropy of the pair; **conditional entropy** H(Y | X) = Σₓ p(x) H(Y | X = x).
* **Mutual information:** I(X; Y) = H(X) + H(Y) − H(X, Y).
* **KL divergence:** D(p ‖ q) = Σ p(x) log₂ (p(x)/q(x)), infinite when q(x) = 0 < p(x).
* A **binary code** assigns a bit string to each symbol. It is a **prefix code** if no codeword is a prefix of another, which makes decoding instantaneous. The **average length** is L = Σ p(x) · length(code(x)).
* The **binary symmetric channel** with crossover probability p flips each transmitted bit independently with probability p.
* A **(7,4) Hamming code** maps 4 data bits to 7 bits so that any single flipped bit can be located and repaired.

## 10.5 Mathematical foundations

* **Bounds:** 0 ≤ H(X) ≤ log₂ n for n outcomes, with equality on the right exactly for the uniform distribution.
* **Gibbs' inequality:** D(p ‖ q) ≥ 0, with equality iff p = q. *Proof:* −D = Σ p log₂ (q/p) ≤ log₂ Σ q ≤ 0 by Jensen's inequality for the concave logarithm. It implies H(X) ≤ log₂ n, since D(p ‖ uniform) = log₂ n − H(p).
* **Chain rule:** H(X, Y) = H(X) + H(Y | X). Consequences: H(X, Y) ≤ H(X) + H(Y) (conditioning cannot increase entropy), so I(X; Y) ≥ 0, with I(X; Y) = 0 iff X and Y are independent.
* **I(X; Y) = D(p(x, y) ‖ p(x) p(y))**: mutual information is the divergence of the joint distribution from the product of its marginals.
* **Kraft's inequality (1949).** A prefix code with codeword lengths l₁, …, lₙ exists iff Σ 2^(−lᵢ) ≤ 1. A *complete* code (every internal node of the code tree has two children) has Σ = 1.
* **Source-coding bound.** Every prefix code has L ≥ H, and an optimal one has L < H + 1 (for an alphabet of at least two symbols; with a single symbol the entropy is 0 and a code still needs one bit, which is why `huffman-code` assigns it `"0"` by convention). **Huffman's algorithm** (1952) produces an optimal prefix code: no prefix code has smaller L.
* **Channel capacity.** The capacity of a channel is the maximum over input distributions of I(input; output). For the binary symmetric channel with crossover p it is C = 1 − H₂(p), where H₂(p) = −p log₂ p − (1−p) log₂ (1−p) is the binary entropy; the maximum occurs at the uniform input. **Shannon's noisy-channel coding theorem (1948)** says rates below C are achievable with arbitrarily small error, and rates above C are not. We verify the capacity formula numerically; we do not prove the theorem.
* **Hamming(7,4).** Number the 7 positions 1…7; positions 1, 2, 4 hold parity bits, and positions 3, 5, 6, 7 hold data. The **syndrome** of a word is the XOR of the position numbers holding a 1; it is 0 for codewords, and after a single bit flip at position j it equals j. The minimum distance between codewords is 3, so one error is correctable. It is a **perfect code**: 2⁴ codewords × (1 + 7) words within distance 1 = 2⁷, so every 7-bit word is within distance 1 of exactly one codeword. With two or more errors the decoder always returns a wrong codeword.

## 10.6 How it works: pseudocode

```text
ENTROPY(p):        - sum over x with p(x) > 0 of  p(x) * log2 p(x)

HUFFMAN(p):        -- p: symbols with positive probabilities
    forest ← one leaf per symbol, weighted by its probability
    while forest has more than one tree:
        a, b ← the two lightest trees (ties: the earlier-created first)
        replace them by a node with children a (bit 0) and b (bit 1), weight = weight(a) + weight(b)
    the code of a symbol is the path of bits from the root to its leaf

CANONICAL-CODE(lengths):                  -- build a prefix code from lengths satisfying Kraft
    sort symbols by length;  code ← 0
    for each symbol in that order:
        code ← code << (length - previous length);  assign `code` in `length` bits;  code ← code + 1

HAMMING-ENCODE(d1 d2 d3 d4):
    word ← (0 0 d1 0 d2 d3 d4)
    s ← SYNDROME(word)
    set the bits at positions 1, 2, 4 to the bits 0, 1, 2 of s        -- makes SYNDROME(word) = 0

HAMMING-DECODE(word):
    s ← SYNDROME(word);  if s ≠ 0: flip the bit at position s
    return the bits at positions 3, 5, 6, 7
```

## 10.7 Common Lisp implementation: the quantities

Probabilities are the exact rationals of Chapter 9; only the logarithms are floating point (double precision). Identities are therefore checked with a stated tolerance, 10⁻⁹.

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(in-package :cs)

(defun log2 (x)
  (/ (log (float x 1d0)) (log 2d0)))

(defun entropy (distribution)
  "Shannon entropy in bits (a double-float). DISTRIBUTION is a space: entries (value . probability).
Zero-probability entries contribute nothing (0 log 0 = 0)."
  (+ 0d0 (- (loop for entry in distribution
                  for p = (cdr entry)
                  unless (zerop p) sum (* (float p 1d0) (log2 p))))))

(defun marginal (joint index)
  "The distribution of component INDEX of the outcomes (lists) of the space JOINT."
  (distribution-of joint (lambda (outcome) (nth index outcome))))

(defun conditional-entropy (joint)
  "H(Y | X) for a joint space of outcomes (x y), computed DIRECTLY as the average, over x,
of the entropy of the conditional distribution of y."
  (loop for (x . px) in (marginal joint 0)
        unless (zerop px)
          sum (* (float px 1d0)
                 (entropy (weighted-space
                           (loop for (outcome . weight) in joint
                                 when (equal (first outcome) x)
                                   collect (cons (second outcome) weight)))))))

(defun mutual-information (joint)
  "I(X; Y) = H(X) + H(Y) - H(X, Y)."
  (- (+ (entropy (marginal joint 0)) (entropy (marginal joint 1)))
     (entropy joint)))

(defun kl-divergence (p q)
  "D(p || q) in bits, or :INFINITY when q is zero where p is not. P and Q are spaces."
  (let ((total 0d0))
    (loop for (value . pv) in p
          unless (zerop pv)
            do (let ((qv (or (cdr (assoc value q :test #'equal)) 0)))
                 (when (zerop qv) (return-from kl-divergence :infinity))
                 (incf total (* (float pv 1d0) (log2 (/ pv qv))))))
    total))

(defun binary-entropy (p)
  (entropy (list (cons 1 p) (cons 0 (- 1 p)))))

(defun uniform-over (n)
  (uniform-space (loop for i below n collect i)))
```

### Kraft's inequality, in both directions

`prefix-free-p` and `kraft-sum` are used by the macro of §10.9 at expansion time, so they live in `eval-when`.

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun prefix-free-p (codes)
    "True if no string in CODES is a prefix of another (duplicates count as violations)."
    (loop for (a . rest) on codes
          always (notany (lambda (b)
                           (let ((short (min (length a) (length b))))
                             (string= a b :end1 short :end2 short)))
                         rest)))

  (defun kraft-sum (codes)
    "The sum over CODES of 2^-length, exactly (a rational)."
    (loop for code in codes sum (expt 1/2 (length code)))))

(defun prefix-code-from-lengths (lengths)
  "A prefix code with the given codeword LENGTHS (each >= 1): a list of bit strings in the
order of LENGTHS. Signals an error if Kraft's inequality fails (no such code exists)."
  (unless (<= (loop for l in lengths sum (expt 1/2 l)) 1)
    (error "Kraft's inequality fails for lengths ~S: no prefix code exists" lengths))
  (let* ((indexed (stable-sort (loop for l in lengths for i from 0 collect (cons i l))
                               #'< :key #'cdr))
         (codes (make-array (length lengths)))
         (code 0)
         (previous (if indexed (cdr (first indexed)) 0)))
    (dolist (entry indexed)
      (setf code (ash code (- (cdr entry) previous))
            previous (cdr entry)
            (aref codes (car entry)) (format nil "~v,'0B" (cdr entry) code))
      (incf code))
    (coerce codes 'list)))
```

### Huffman coding

Ties are broken by *creation order*, so the table is deterministic. Symbols of probability zero get no codeword. A one-symbol alphabet receives the codeword `"0"` by convention.

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(defun huffman-code (distribution)
  "A code table ((symbol . \"bits\") ...) for DISTRIBUTION, a space (symbol . probability).
Built by repeatedly merging the two least probable trees."
  (let ((forest '()) (counter 0))
    (dolist (entry distribution)                        ; (weight creation-order tree)
      (when (plusp (cdr entry))
        (push (list (cdr entry) (incf counter) (list :leaf (car entry))) forest)))
    (when (null forest)
      (error "Cannot build a code for an empty distribution"))
    (flet ((lighter-p (a b)
             (or (< (first a) (first b))
                 (and (= (first a) (first b)) (< (second a) (second b))))))
      (setf forest (sort (nreverse forest) #'lighter-p))
      (loop while (rest forest)
            do (destructuring-bind (a b &rest more) forest
                 (let ((merged (list (+ (first a) (first b))
                                     (incf counter)
                                     (list :node (third a) (third b)))))
                   (setf forest (merge 'list (list merged) more #'lighter-p)))))
      (let ((table '()))
        (labels ((walk (tree prefix)
                   (ecase (first tree)
                     (:leaf (push (cons (second tree) (if (string= prefix "") "0" prefix)) table))
                     (:node (walk (second tree) (concatenate 'string prefix "0"))
                            (walk (third tree) (concatenate 'string prefix "1"))))))
          (walk (third (first forest)) ""))
        (nreverse table)))))

(defun expected-code-length (distribution table)
  "The average codeword length, exactly (a rational)."
  (loop for (symbol . p) in distribution
        sum (* p (length (cdr (assoc symbol table :test #'equal))))))

(defun huffman-encode (table message)
  (with-output-to-string (out)
    (dolist (symbol message)
      (write-string (cdr (or (assoc symbol table :test #'equal)
                             (error "No codeword for ~S" symbol)))
                    out))))

(defun decode-with-table (table bits)
  "Decode the bit string BITS by matching codewords in TABLE (which must be prefix-free)."
  (let ((result '()) (start 0))
    (loop while (< start (length bits))
          do (let ((entry (find-if (lambda (e)
                                     (let ((end (+ start (length (cdr e)))))
                                       (and (<= end (length bits))
                                            (string= (cdr e) bits :start2 start :end2 end))))
                                   table)))
               (unless entry (error "Invalid or truncated code at bit ~D" start))
               (push (car entry) result)
               (incf start (length (cdr entry)))))
    (nreverse result)))

(defun optimal-prefix-cost (probabilities)
  "The minimum of sum p_i l_i over ALL integer length assignments satisfying Kraft's
inequality, by exhaustive search (lengths 1..n-1). Exact. For checking Huffman on small n."
  (let ((n (length probabilities)) (best nil))
    (if (= n 1)
        (first probabilities)
        (labels ((search* (remaining kraft cost)
                   (cond ((> kraft 1) nil)
                         ((null remaining) (when (or (null best) (< cost best)) (setf best cost)))
                         (t (loop for l from 1 to (1- n)
                                  do (search* (rest remaining)
                                              (+ kraft (expt 1/2 l))
                                              (+ cost (* (first remaining) l))))))))
          (search* probabilities 0 0)
          best))))
```

### Hamming(7,4)

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(defun hamming-syndrome (word)
  "The XOR of the 1-based positions of WORD that hold a 1."
  (let ((syndrome 0))
    (loop for bit in word
          for position from 1
          do (when (= bit 1) (setf syndrome (logxor syndrome position))))
    syndrome))

(defun hamming-encode (data)
  "DATA is (d1 d2 d3 d4). Returns the 7-bit codeword with data at positions 3 5 6 7 and
parity bits at 1 2 4 chosen so that the syndrome is zero."
  (destructuring-bind (d1 d2 d3 d4) data
    (let* ((word (list 0 0 d1 0 d2 d3 d4))
           (s (hamming-syndrome word)))
      (setf (nth 0 word) (logand s 1)
            (nth 1 word) (logand (ash s -1) 1)
            (nth 3 word) (logand (ash s -2) 1))
      word)))

(defun hamming-decode (word)
  "(values data error-position): repairs the single bit named by the syndrome, if any."
  (let ((s (hamming-syndrome word))
        (corrected (copy-list word)))
    (when (plusp s)
      (setf (nth (1- s) corrected) (- 1 (nth (1- s) corrected))))
    (values (list (nth 2 corrected) (nth 4 corrected) (nth 5 corrected) (nth 6 corrected))
            (and (plusp s) s))))

(defun flip-bits (word positions)
  "A copy of WORD with the bits at the 1-based POSITIONS flipped."
  (let ((copy (copy-list word)))
    (dolist (p positions copy)
      (setf (nth (1- p) copy) (- 1 (nth (1- p) copy))))))

(defun all-bit-lists (n)
  (mapcar (lambda (bits) (mapcar (lambda (b) (if b 1 0)) bits)) (boolean-vectors n)))
```

## 10.8 Tests: identities on random distributions

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(defun gen-distribution (&optional (max-size 6))
  "A generator of spaces over the symbols 0..k-1, 1 <= k <= MAX-SIZE, with positive weights."
  (lambda (rng)
    (let ((k (1+ (random-below rng max-size))))
      (weighted-space (loop for i below k collect (cons i (1+ (random-below rng 9))))))))

(defun gen-joint ()
  "A generator of joint spaces over (x y) with x < 4, y < 4; some weights are zero."
  (lambda (rng)
    (let* ((rows (1+ (random-below rng 4)))
           (cols (1+ (random-below rng 4)))
           (entries (loop for x below rows
                          append (loop for y below cols
                                       collect (cons (list x y) (random-below rng 6))))))
      (weighted-space (if (every (lambda (e) (zerop (cdr e))) entries)
                          (cons (cons (car (first entries)) 1) (rest entries))
                          entries)))))

(defun close-p (a b &optional (tolerance 1d-9))
  (< (abs (- a b)) tolerance))

(deftest test-entropy-values
  (check (close-p (entropy (uniform-over 2)) 1d0))                       ; a fair coin
  (check (close-p (entropy (uniform-over 8)) 3d0))
  (check (close-p (entropy *die*) (log2 6)))
  (check (close-p (entropy '((a . 1))) 0d0))                              ; no surprise
  (check (close-p (entropy '((a . 1) (b . 0))) 0d0))                      ; 0 log 0 = 0
  (check (close-p (binary-entropy 1/4) 0.8112781244591328d0))
  (check (close-p (binary-entropy 1/2) 1d0))
  (check (close-p (binary-entropy 1/10) 0.4689955935892812d0))
  (check (close-p (entropy (weighted-space '((a . 1/2) (b . 1/10) (c . 1/10) (d . 1/10)
                                             (e . 1/10) (f . 1/10))))
                  (+ 0.5d0 (* 0.5d0 (log2 10)))))
  ;; 0 <= H <= log2 n, with equality at the uniform distribution (checked on 200 random ones)
  (check (for-all ((p (gen-distribution)))
           (and (>= (entropy p) 0d0)
                (<= (entropy p) (+ (log2 (length p)) 1d-12)))))
  (check (loop for n from 1 to 12 always (close-p (entropy (uniform-over n)) (log2 n)))))

(deftest test-gibbs-and-kl-divergence
  (check (for-all ((p (gen-distribution 5)) (q (gen-distribution 5)))
           (let ((q (subseq q 0 (min (length q) (length p)))))
             (or (/= (length q) (length p))
                 (>= (kl-divergence p (weighted-space q)) -1d-12)))))      ; Gibbs: D >= 0
  (check (for-all ((p (gen-distribution)))
           (close-p (kl-divergence p p) 0d0 1d-12)))                       ; D(p || p) = 0
  ;; D(p || uniform) = log2 n - H(p)
  (check (for-all ((p (gen-distribution)))
           (close-p (kl-divergence p (uniform-over (length p)))
                    (- (log2 (length p)) (entropy p)))))
  ;; Divergence is infinite when q misses support of p, and is not symmetric
  (check (eq (kl-divergence '((a . 1/2) (b . 1/2)) '((a . 1) (b . 0))) :infinity))
  (check (not (close-p (kl-divergence '((a . 9/10) (b . 1/10)) '((a . 1/2) (b . 1/2)))
                       (kl-divergence '((a . 1/2) (b . 1/2)) '((a . 9/10) (b . 1/10)))
                       1d-3))))

(deftest test-joint-entropy-and-mutual-information
  (check (for-all ((joint (gen-joint)))
           (let ((hx (entropy (marginal joint 0)))
                 (hy (entropy (marginal joint 1)))
                 (hxy (entropy joint))
                 (h-y-given-x (conditional-entropy joint)))
             (and (close-p hxy (+ hx h-y-given-x))                         ; the chain rule
                  (<= hxy (+ hx hy 1d-9))                                  ; subadditivity
                  (<= h-y-given-x (+ hy 1d-9))                             ; conditioning reduces
                  (>= (mutual-information joint) -1d-9)                    ; I >= 0
                  ;; I(X;Y) = D(joint || product of marginals)
                  (close-p (mutual-information joint)
                           (kl-divergence joint (product-spaces (list (marginal joint 0)
                                                                      (marginal joint 1)))))))))
  ;; Independence: the product of two spaces has I = 0
  (check (for-all ((a (gen-distribution 4)) (b (gen-distribution 4)))
           (close-p (mutual-information (product-spaces (list a b))) 0d0 1d-9)))
  ;; Perfect dependence: Y = X gives I = H(X)
  (check (for-all ((p (gen-distribution)))
           (let ((joint (mapcar (lambda (e) (cons (list (car e) (car e)) (cdr e))) p)))
             (close-p (mutual-information joint) (entropy p)))))
  ;; Symmetry: swapping X and Y leaves I unchanged
  (check (for-all ((joint (gen-joint)))
           (close-p (mutual-information joint)
                    (mutual-information (mapcar (lambda (e) (cons (reverse (car e)) (cdr e))) joint))))))
```

## 10.9 Tests: Kraft, Huffman, and optimality

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(defun gen-kraft-lengths ()
  "A generator of lists of 1..6 lengths (each 1..6); NIL-free, may or may not satisfy Kraft."
  (lambda (rng)
    (loop repeat (1+ (random-below rng 6)) collect (1+ (random-below rng 6)))))

(deftest test-kraft-both-directions
  (check (prefix-free-p '("0" "10" "110" "111")))
  (check (not (prefix-free-p '("0" "01"))))
  (check (not (prefix-free-p '("1" "1"))))                                 ; duplicates
  (check (= (kraft-sum '("0" "10" "110" "111")) 1))
  (check (< (kraft-sum '("00" "01" "10")) 1))
  ;; Construction: whenever Kraft holds, the canonical code is a prefix code with those lengths
  (let ((constructed 0) (refused 0))
    (check (for-all ((lengths (gen-kraft-lengths)))
             (if (<= (loop for l in lengths sum (expt 1/2 l)) 1)
                 (let ((codes (prefix-code-from-lengths lengths)))
                   (incf constructed)
                   (and (equal (mapcar #'length codes) lengths)
                        (prefix-free-p codes)
                        (every (lambda (code) (every (lambda (c) (find c "01")) code)) codes)))
                 (handler-case (progn (prefix-code-from-lengths lengths) nil)
                   (error () (incf refused) t)))))
    (check (> constructed 20))
    (check (> refused 20)))
  (check (equal (prefix-code-from-lengths '(1 2 3 3)) '("0" "10" "110" "111")))
  (check (equal (prefix-code-from-lengths '(2 2 2 2)) '("00" "01" "10" "11"))))

(deftest test-huffman-coding
  ;; Worked example: "abracadabra" has frequencies a5 b2 r2 c1 d1; Huffman needs 23 bits,
  ;; against 88 bits in 8-bit ASCII and an entropy bound of about 22.4 bits.
  (let* ((message (coerce "abracadabra" 'list))
         (distribution (weighted-space (loop for symbol in (remove-duplicates message)
                                             collect (cons symbol (count symbol message)))))
         (table (huffman-code distribution))
         (bits (huffman-encode table message)))
    (check (= (length bits) 23))
    (check (equal (decode-with-table table bits) message))
    (check (prefix-free-p (mapcar #'cdr table)))
    (check (< (* 11 (entropy distribution)) 23))
    (check (< 23 (* 11 (+ 1 (entropy distribution))))))
  ;; Edge cases
  (check (equal (huffman-code '((x . 1))) '((x . "0"))))
  (check (equal (sort (mapcar #'cdr (huffman-code '((a . 1/2) (b . 1/2)))) #'string<) '("0" "1")))
  (check (handler-case (progn (huffman-code '()) nil) (error () t)))
  (check (equal (huffman-code '((a . 1/2) (z . 0) (b . 1/2))) (huffman-code '((a . 1/2) (b . 1/2)))))
  ;; On 200 random distributions: prefix-free, complete (Kraft sum 1), and H <= L < H + 1
  (check (for-all ((p (gen-distribution 6)))
           (let* ((table (huffman-code p))
                  (length-bar (expected-code-length p table))
                  (h (entropy p)))
             (and (prefix-free-p (mapcar #'cdr table))
                  (or (= (length p) 1) (= (kraft-sum (mapcar #'cdr table)) 1))
                  (>= (float length-bar 1d0) (- h 1d-12))
                  ;; the strict upper bound needs two or more symbols: with ONE symbol the
                  ;; convention codeword "0" costs 1 bit against an entropy of 0
                  (if (= (length p) 1)
                      (= length-bar 1)
                      (< (float length-bar 1d0) (+ h 1d0)))))))
  ;; Optimality, EXACT: no prefix code beats Huffman (checked against exhaustive search, n <= 5)
  (check (for-all ((p (gen-distribution 5)))
           (= (expected-code-length p (huffman-code p))
              (optimal-prefix-cost (mapcar #'cdr p)))))
  ;; Encode/decode round trip on random messages
  (check (for-all ((p (gen-distribution 6)) (message (gen-list (gen-integer 0 5) :max-length 20)))
           (let ((message (remove-if (lambda (s) (>= s (length p))) message)))
             (equal (decode-with-table (huffman-code p) (huffman-encode (huffman-code p) message))
                    message))))
  ;; Truncation and unknown symbols are errors, not silent garbage
  (let ((table (huffman-code '((a . 1/2) (b . 1/4) (c . 1/4)))))
    (check (handler-case (progn (decode-with-table table (concatenate 'string (cdr (assoc 'b table)) "1")) nil)
             (error () t))
           )
    (check (handler-case (progn (huffman-encode table '(q)) nil) (error () t)))))
```

## 10.10 The macro: a code table compiled into a decoder

A code table is known when the program is written. Decoding with `decode-with-table` searches the table for every symbol; a **compiled** decoder instead *is* the code tree: one local state per tree node, each reading a bit and jumping straight to the next state. This is the interpreter-versus-compiler theme of Chapter 1 again. And because the macro sees the whole table, it can **analyze it at expansion time**: bit strings must be binary and non-empty, symbols and codewords must be distinct, and the table must be prefix-free, with the offending pair named in the error. Defects in a code table become compile-time errors.

The helpers return *forms*, so tests can also compile a table built at runtime (§10.9's Huffman tables) with the very same code generator.

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun symbolicate (package &rest parts)
    "Intern the concatenation of the string designators PARTS in PACKAGE."
    (intern (apply #'concatenate 'string (mapcar #'string parts)) package))

  (defun check-prefix-code (name entries)
    "ENTRIES is a list of (symbol . bits). Signal an error naming the defect, if any."
    (dolist (entry entries)
      (unless (or (symbolp (car entry)) (numberp (car entry)) (characterp (car entry)))
        (error "~S: ~S is not a symbol, number or character" name (car entry)))
      (unless (and (stringp (cdr entry)) (plusp (length (cdr entry)))
                   (every (lambda (c) (find c "01")) (cdr entry)))
        (error "~S: the code of ~S, ~S, is not a non-empty string of 0s and 1s"
               name (car entry) (cdr entry))))
    (loop for (a . rest) on entries
          do (dolist (b rest)
               (when (eql (car a) (car b))
                 (error "~S: symbol ~S appears twice" name (car a)))
               (let ((short (min (length (cdr a)) (length (cdr b)))))
                 (when (string= (cdr a) (cdr b) :end1 short :end2 short)
                   (error "~S: the code of ~S (~A) is a prefix of the code of ~S (~A)"
                          name (car (if (<= (length (cdr a)) (length (cdr b))) a b))
                          (cdr (if (<= (length (cdr a)) (length (cdr b))) a b))
                          (car (if (<= (length (cdr a)) (length (cdr b))) b a))
                          (cdr (if (<= (length (cdr a)) (length (cdr b))) b a)))))))
    t)

  (defun prefix-trie (entries &optional (depth 0))
    "(:leaf symbol), or (:node zero-child one-child), with NIL for unused branches.
ENTRIES must be prefix-free."
    (cond ((null entries) nil)
          ((= depth (length (cdr (first entries)))) (list :leaf (car (first entries))))
          (t (list :node
                   (prefix-trie (remove-if-not (lambda (e) (char= #\0 (char (cdr e) depth))) entries)
                                (1+ depth))
                   (prefix-trie (remove-if-not (lambda (e) (char= #\1 (char (cdr e) depth))) entries)
                                (1+ depth))))))

  (defun prefix-decoder-form (entries)
    "A LAMBDA form decoding a bit string into the list of symbols, as a state machine:
one TAGBODY tag per node of the code tree."
    (let ((root (gensym "ROOT")) (done (gensym "DONE"))
          (bits (gensym "BITS")) (i (gensym "I")) (n (gensym "N"))
          (result (gensym "RESULT")) (c (gensym "C"))
          (items '()))
      (labels ((emit (node tag root-p)
                 (push tag items)
                 (ecase (first node)
                   (:leaf (push `(push ',(second node) ,result) items)
                    (push `(go ,root) items))
                   (:node
                    (let ((zero (and (second node) (gensym "NODE")))
                          (one (and (third node) (gensym "NODE"))))
                      (push (if root-p
                                `(when (= ,i ,n) (go ,done))
                                `(when (= ,i ,n) (error "Truncated code: the input ends inside a codeword")))
                            items)
                      (push `(let ((,c (char ,bits ,i)))
                               (incf ,i)
                               (case ,c
                                 (#\0 ,(if zero `(go ,zero)
                                           `(error "No codeword begins with this bit sequence")))
                                 (#\1 ,(if one `(go ,one)
                                           `(error "No codeword begins with this bit sequence")))
                                 (t (error "Not a bit: ~S" ,c))))
                            items)
                      (when zero (emit (second node) zero nil))
                      (when one (emit (third node) one nil)))))))
        (emit (prefix-trie entries) root t))
      `(lambda (,bits)
         (let ((,i 0) (,n (length ,bits)) (,result '()))
           (declare (type fixnum ,i ,n))
           (tagbody ,@(nreverse items) ,done)
           (nreverse ,result)))))

  (defun prefix-encoder-form (entries)
    (let ((symbols (gensym "SYMBOLS")) (symbol (gensym "SYMBOL")) (out (gensym "OUT")))
      `(lambda (,symbols)
         (with-output-to-string (,out)
           (dolist (,symbol ,symbols)
             (write-string (cond ,@(mapcar (lambda (e) `((eql ,symbol ',(car e)) ,(cdr e))) entries)
                                 (t (error "No codeword for ~S" ,symbol)))
                           ,out)))))))

(defmacro define-prefix-code (name &body entries)
  "ENTRIES are (symbol \"bits\"). Defines NAME-ENCODE (list of symbols to bit string) and
NAME-DECODE (bit string to list of symbols), after checking at macroexpansion that the table is
well-formed and prefix-free. A table that is not complete (Kraft sum below 1) leaves some bit
sequences undecodable, which NAME-DECODE reports as an error."
  (let ((entries (mapcar (lambda (entry) (cons (first entry) (second entry))) entries)))
    (check-prefix-code name entries)
    (let ((package (symbol-package name)))
      `(progn
         (setf (fdefinition ',(symbolicate package name '-encode)) ,(prefix-encoder-form entries)
               (fdefinition ',(symbolicate package name '-decode)) ,(prefix-decoder-form entries))
         ',name))))

(define-prefix-code quad-code (a "0") (b "10") (c "110") (d "111"))
(define-prefix-code partial-code (x "00") (y "01") (z "10"))            ; incomplete: nothing starts with 11
(define-prefix-code digit-code (0 "0") (1 "1"))

(defun compile-quietly (form)
  (let ((*error-output* (make-broadcast-stream)))
    (compile nil form)))

(deftest test-the-prefix-code-macro
  ;; Exhaustive round trip: all words over {a,b,c,d} of length 0..4 (341 words)
  (check (loop for n from 0 to 4
               always (every (lambda (word) (equal (funcall #'quad-code-decode
                                                            (funcall #'quad-code-encode word))
                                                   word))
                             (collect-generated
                              (lambda (f)
                                (labels ((walk (prefix k)
                                           (if (zerop k)
                                               (funcall f (reverse prefix))
                                               (dolist (s '(a b c d)) (walk (cons s prefix) (1- k))))))
                                  (walk '() n)))))))
  (check (string= (quad-code-encode '(a b c d)) "010110111"))
  (check (equal (quad-code-decode "010110111") '(a b c d)))
  (check (equal (quad-code-decode "") '()))
  (check (equal (digit-code-decode "0110") '(0 1 1 0)))
  ;; Errors: truncation, wrong characters, undecodable prefixes, unknown symbols
  (check (handler-case (progn (quad-code-decode "11") nil) (error () t)))        ; ends inside a codeword
  (check (handler-case (progn (quad-code-decode "01x") nil) (error () t)))
  (check (handler-case (progn (partial-code-decode "11") nil) (error () t)))     ; no codeword starts 11
  (check (equal (partial-code-decode "0001") '(x y)))
  (check (handler-case (progn (quad-code-encode '(q)) nil) (error () t)))
  ;; The table is analyzed at macroexpansion time
  (flet ((rejected (form) (handler-case (progn (macroexpand-1 form) nil) (error () t))))
    (check (rejected '(define-prefix-code bad (a "0") (b "01"))))                ; a prefixes b
    (check (rejected '(define-prefix-code bad (a "0") (a "1"))))                 ; duplicate symbol
    (check (rejected '(define-prefix-code bad (a "1") (b "1"))))                 ; duplicate code
    (check (rejected '(define-prefix-code bad (a "0") (b "12"))))                ; not binary
    (check (rejected '(define-prefix-code bad (a ""))))                          ; empty code
    (check (not (rejected '(define-prefix-code fine (a "0") (b "1"))))))
  ;; The error message names the offending pair
  (check (search "prefix" (handler-case (macroexpand-1 '(define-prefix-code bad (a "0") (b "01")))
                            (error (e) (princ-to-string e)))))
  ;; The compiled decoder IS the code tree: for runtime Huffman tables built from random
  ;; distributions, it agrees with the table-search decoder on random messages.
  (let ((*property-trials* 40))
    (check (for-all ((p (gen-distribution 6)) (message (gen-list (gen-integer 0 5) :max-length 15)))
             (let* ((table (huffman-code p))
                    (message (remove-if (lambda (s) (>= s (length p))) message))
                    (encode (compile-quietly (prefix-encoder-form table)))
                    (decode (compile-quietly (prefix-decoder-form table)))
                    (bits (funcall encode message)))
               (and (string= bits (huffman-encode table message))
                    (equal (funcall decode bits) message)
                    (equal (funcall decode bits) (decode-with-table table bits))))))))
```

## 10.11 Tests: channel capacity and the Hamming code

```lisp
;;; [tested] foundations/ch10-information-theory.lisp
(defun bsc-joint (input-probability crossover)
  "The joint space of (sent received) for a binary symmetric channel."
  (let ((q input-probability) (p crossover))
    (weighted-space (list (cons '(0 0) (* (- 1 q) (- 1 p)))
                          (cons '(0 1) (* (- 1 q) p))
                          (cons '(1 0) (* q p))
                          (cons '(1 1) (* q (- 1 p)))))))

(deftest test-binary-symmetric-channel-capacity
  (let* ((p 1/10)
         (capacity (- 1d0 (binary-entropy p)))
         (information (loop for k from 0 to 100
                            collect (mutual-information (bsc-joint (/ k 100) p)))))
    (check (close-p capacity 0.5310044064107188d0))
    ;; Over 101 input distributions, I(X;Y) peaks at the uniform input (k = 50) ...
    (check (= (position (reduce #'max information) information) 50))
    ;; ... and the peak equals 1 - H2(p)
    (check (close-p (nth 50 information) capacity 1d-12))
    (check (every (lambda (i) (<= i (+ capacity 1d-12))) information))
    ;; a useless channel (p = 1/2) carries nothing; a noiseless one carries a full bit
    (check (close-p (mutual-information (bsc-joint 1/2 1/2)) 0d0 1d-12))
    (check (close-p (mutual-information (bsc-joint 1/2 0)) 1d0 1d-12))
    ;; closed form: I = H2(q(1-p) + (1-q)p) - H2(p)
    (check (loop for k from 0 to 100
                 always (let ((q (/ k 100)))
                          (close-p (nth k information)
                                   (- (binary-entropy (+ (* q (- 1 p)) (* (- 1 q) p)))
                                      (binary-entropy p))
                                   1d-12))))))

(deftest test-hamming-code-exhaustively
  (let* ((messages (all-bit-lists 4))
         (codewords (mapcar #'hamming-encode messages)))
    (check (= (length messages) 16))
    (check (= (length (remove-duplicates codewords :test #'equal)) 16))
    (check (every (lambda (w) (= (length w) 7)) codewords))
    (check (every (lambda (w) (zerop (hamming-syndrome w))) codewords))
    (check (equal (hamming-encode '(1 0 1 1)) '(0 1 1 0 0 1 1)))
    ;; The data bits survive in positions 3 5 6 7
    (check (every (lambda (m w) (equal m (list (nth 2 w) (nth 4 w) (nth 5 w) (nth 6 w))))
                  messages codewords))
    ;; Linear: the XOR of two codewords is a codeword
    (check (every (lambda (a) (every (lambda (b)
                                       (member (mapcar #'logxor a b) codewords :test #'equal))
                                     codewords))
                  codewords))
    ;; Minimum distance 3, over all 120 pairs
    (check (= 3 (loop for (a . rest) on codewords
                      when rest
                        minimize (loop for b in rest minimize (count nil (mapcar #'= a b))))))
    ;; EVERY single-bit error, in EVERY codeword (16 x (no error + 7 positions) = 128 cases) is repaired
    (check (every (lambda (message)
                    (let ((word (hamming-encode message)))
                      (and (multiple-value-bind (data position) (hamming-decode word)
                             (and (equal data message) (null position)))
                           (loop for position from 1 to 7
                                 always (multiple-value-bind (data located)
                                            (hamming-decode (flip-bits word (list position)))
                                          (and (equal data message) (= located position)))))))
                  messages))
    ;; EVERY double-bit error (16 x 21 = 336 cases) is decoded to the WRONG message
    (check (every (lambda (message)
                    (let ((word (hamming-encode message)))
                      (loop for a from 1 to 7
                            always (loop for b from (1+ a) to 7
                                         always (not (equal (hamming-decode (flip-bits word (list a b)))
                                                            message))))))
                  messages))
    ;; A perfect code: each of the 128 words is within distance 1 of exactly one codeword,
    ;; and 2^4 * (1 + 7) = 2^7
    (check (= (* 16 (+ 1 (binomial 7 1))) 128))
    (check (every (lambda (word)
                    (= 1 (count-if (lambda (c) (<= (count nil (mapcar #'= word c)) 1)) codewords)))
                  (all-bit-lists 7)))))

(deftest test-hamming-over-a-noisy-channel
  ;; Over a BSC with p = 1/10, decoding succeeds exactly when at most one of the 7 bits flips.
  ;; Enumerate all 128 error patterns with their exact probabilities (Chapters 8 and 9).
  (let* ((p 1/10)
         (message '(1 0 1 1))
         (word (hamming-encode message))
         (patterns (all-bit-lists 7))
         (success (loop for pattern in patterns
                        when (equal (hamming-decode (mapcar #'logxor word pattern)) message)
                          sum (* (expt p (count 1 pattern)) (expt (- 1 p) (count 0 pattern))))))
    (check (= success (+ (expt (- 1 p) 7) (* 7 p (expt (- 1 p) 6)))))
    (check (> success (expt (- 1 p) 4)))                       ; better than 4 uncoded bits succeed
    (check (< (float (- 1 success) 1d0) 0.15d0))))
```

At a crossover probability of 1/10 the four data bits sent *uncoded* all arrive intact with probability 0.9⁴ ≈ 0.6561. Sent as a Hamming codeword, they are recovered with probability 0.9⁷ + 7 · 0.1 · 0.9⁶ ≈ 0.8503. The price is the rate: 7 bits are sent for every 4 of data.

## 10.12 Correctness

* **Entropy and divergence** are transcriptions of the definitions; their tests check hand-computable values and the exact identities of §10.5 on hundreds of random distributions, to 10⁻⁹ in double precision (the probabilities are exact; only the logarithms are inexact).
* **The chain rule is checked two ways.** `conditional-entropy` is computed *directly* (average over x of the entropy of the conditional distribution), then compared with H(X, Y) − H(X). Agreement is evidence that both the definition and the identity are implemented correctly; it would not hold for a wrong conditional.
* **Huffman correctness.** *Prefix-free, complete:* the leaves of a binary tree always form a prefix code, and every internal node has two children. *Bounds:* H ≤ L < H + 1 holds on every random distribution tried. *Optimality:* the proof is an exchange argument (the two least probable symbols can be assumed to be siblings at maximum depth). We check the *conclusion* **exactly** (in rational arithmetic) against an exhaustive search over all Kraft-feasible length assignments for up to five symbols, which is independent of the Huffman construction.
* **Kraft in both directions.** Necessity is exercised by `kraft-sum` on valid codes; sufficiency by `prefix-code-from-lengths`, which is tested to succeed and produce a prefix-free code with the requested lengths whenever Kraft holds, and to fail otherwise.
* **The compiled decoder** is generated from the same trie as the table; it is validated against the table-search decoder on random messages for 40 random Huffman codes, and exhaustively on all 341 short words of a fixed code.
* **Hamming(7,4).** Syndrome = 0 for codewords by construction; a flip at position j changes the syndrome by j (XOR is its own inverse), so the syndrome *names* the error. All 128 single-error cases are checked, all 336 double-error cases are shown to fail, and perfection is checked on all 128 words.

## 10.13 Complexity

| Operation | Cost |
|---|---|
| `entropy`, `kl-divergence` | O(n) (or O(n²) with the association-list lookup in `kl-divergence`) |
| `huffman-code` as written | O(n²): each merge inserts into a sorted list. With a binary heap (Chapter 43) it is O(n log n) |
| encoding | O(total length of the output) |
| `decode-with-table` | O(table size) per symbol; the compiled decoder is O(1) per bit |
| `optimal-prefix-cost` | exponential in n: a *test oracle*, not an algorithm |
| Hamming encode/decode | O(1) for 7 bits |

## 10.14 Practical applications

Huffman coding appears inside DEFLATE (`zip`, `gzip`, PNG) and JPEG; arithmetic coding and asymmetric numeral systems approach entropy more closely when probabilities are not powers of ½. Hamming codes and their descendants protect memory (ECC RAM); Reed–Solomon and LDPC codes protect discs, QR codes, and satellite links. Cross-entropy and KL divergence are the standard training losses of classifiers (Chapter 149), mutual information selects features, and entropy measures the strength of passwords and keys (Part XV).

## 10.15 Alternatives and comparisons

| Task | This chapter | Alternative |
|---|---|---|
| lossless compression | Huffman: optimal among symbol-by-symbol prefix codes | arithmetic coding, ANS (fractional bits per symbol); dictionary methods (LZ77/LZ78), which exploit repetition |
| near-entropy coding | coding blocks of symbols (Exercise 5) | adaptive models |
| error correction | Hamming(7,4): corrects 1 error | extended Hamming (detects 2, Exercise 6); BCH, Reed–Solomon; LDPC, turbo codes near capacity |
| error detection only | parity or checksum | CRC (Chapter 156) |
| divergence | KL (asymmetric, not a metric) | Jensen–Shannon (symmetric), total variation |

## 10.16 Common mistakes

* **Using the natural logarithm and calling the result bits.** Entropy in nats is log₂-entropy times ln 2. Say the unit.
* **Evaluating 0 · log 0.** It is 0 by convention; the naive code raises an error or returns NaN (tested).
* **Treating KL divergence as a distance.** It is not symmetric and does not satisfy the triangle inequality (tested for asymmetry).
* **Believing Huffman achieves the entropy.** It achieves L < H + 1, and equals H only for dyadic probabilities (powers of ½). Coding *blocks* gets closer (Exercise 5).
* **Calling Huffman "the" optimal code.** It is optimal among prefix codes for known independent symbols; optimal codes need not be unique, nor have the same lengths (Exercise 4).
* **Prefix-free versus uniquely decodable.** Every prefix code is uniquely decodable, not conversely; McMillan's theorem says the lengths of any uniquely decodable code still satisfy Kraft, so nothing is lost by restricting to prefix codes.
* **Comparing floats for equality.** Entropy identities hold up to rounding; use a stated tolerance, or exact rationals where logs are absent (as the Huffman optimality check does).
* **Expecting Hamming(7,4) to detect two errors.** It *miscorrects* them silently (all 336 cases, tested). An extra overall parity bit (Exercise 6) detects them.
* **Forgetting that rate matters.** Hamming(7,4) sends 7 bits for 4: its rate is 4/7, and capacity says how high a rate is possible at all.
* **Not checking a code table.** A duplicated or prefix-violating codeword makes decoding ambiguous; the macro rejects it at compile time.

## 10.17 Macro Verdict

| Construct | Verdict |
|---|---|
| `entropy`, `kl-divergence`, `mutual-information`, `huffman-code`, `hamming-*`, `prefix-code-from-lengths` | **Functions.** Distributions and tables are runtime data. |
| `check-prefix-code`, `prefix-trie`, `prefix-decoder-form`, `prefix-encoder-form` | **Functions** called by the macro. Keeping analysis and generation as functions lets tests run them on *runtime* tables (the 40 random Huffman codes) without any macro expansion. |
| `define-prefix-code` | **Macro earns its keep:** (1) it analyzes the whole table *before the program runs* and reports the offending pair; (2) it generates code that is specialized to the table (a state machine with one state per tree node), which no function receiving the table as data can; (3) it defines two named functions. |
| a macro for entropy or Hamming | **Not warranted.** |

## 10.18 Exercises

1. **(Beginner)** Compute by hand the entropy of a die that shows 1 with probability ½ and each other face with probability 1/10, then check with `entropy`.
2. **(Beginner)** Prove H(X) ≤ log₂ n from Gibbs' inequality, using the identity D(p ‖ uniform) = log₂ n − H(p).
3. **(Intermediate)** Build the Huffman tree for the frequencies 5, 2, 2, 1, 1 by hand and verify the 23-bit total.
4. **(Intermediate)** Find a distribution that has two optimal prefix codes with *different* sets of lengths, and check with `optimal-prefix-cost`.
5. **(Intermediate)** For a biased coin with P(heads) = 1/10, compute the Huffman average length *per symbol* when coding blocks of 1, 2, 3, and 4 coin flips, and compare with the entropy.
6. **(Advanced)** Extend Hamming(7,4) with an overall parity bit to an (8,4) code that corrects any single error and **detects** any double error, and test it exhaustively.
7. **(Advanced)** Compute the capacity of the binary erasure channel (each bit is replaced by an erasure symbol with probability ε) numerically from the definition and compare with 1 − ε.
8. **(Advanced)** Show that cross-entropy H(p, q) = −Σ p log₂ q decomposes as H(p) + D(p ‖ q), and give a pair of distributions where D(p ‖ q) ≠ D(q ‖ p).

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 10.19 Further reading

* Shannon, "A mathematical theory of communication," *Bell System Technical Journal* 27, 1948.
* Huffman, "A method for the construction of minimum-redundancy codes," *Proceedings of the IRE* 40(9), 1952.
* Hamming, "Error detecting and error correcting codes," *Bell System Technical Journal* 29(2), 1950.
* Cover and Thomas, *Elements of Information Theory*.
* MacKay, *Information Theory, Inference, and Learning Algorithms*.
* Cormen, Leiserson, Rivest, and Stein, *Introduction to Algorithms*, the Huffman codes section.

## 10.20 Chapter summary

* Entropy is average surprise, in bits. Joint entropy, conditional entropy, mutual information, and KL divergence are linked by the chain rule and Gibbs' inequality, all of which are checked on random distributions.
* Kraft's inequality says exactly which codeword lengths a prefix code can have; Huffman's algorithm builds an optimal prefix code, with average length in [H, H + 1), and its optimality is checked *exactly* against exhaustive search.
* A noisy channel has a capacity, found here numerically as the peak of mutual information; Hamming(7,4) corrects any single error and is verified on all 128 single-error and 336 double-error cases.
* A macro earns its place when it analyzes a table at compile time and generates a decoder specialized to it, with the analysis and generation kept in testable functions.

---

# End of Part I

Part I built the toolkit of this book: **logic** (Chapters 2, 4, 6) as programs that compile and check themselves, **induction and recursion** (Chapter 3) with reproducible property testing, **sets and relations** (Chapter 5), **number theory** (Chapter 7) with invariant checking, **combinatorics** (Chapter 8) with enumerators, **probability** (Chapter 9) with exact spaces, and **information theory** (this chapter). The same pattern ran through all of them: functions do the work, a small macro is added only when it must bind names, control evaluation, or analyze input at compile time, and every claim is backed by a test that has itself been tested.

Part II turns the lens on the language itself.

---

# Part II: Common Lisp as a Language Workbench

Part I used a dozen Lisp forms to build logic, number theory, and probability. Part II turns the lens on the language itself, in the order a program meets it: **text** (the reader and printer), **evaluation** (symbols, packages, scope, closures), **abstraction** (functions, macros), **failure** (conditions), **structure** (CLOS, places, types), and **tooling** (testing, ASDF, `loop` and `format` as embedded languages). Each chapter keeps the book's discipline: it ends with a Macro Verdict, and every claim about the language that can be run, is run. Where a behavior depends on the implementation, the text says so; all runs are on SBCL 2.2.9.

The test material for Part II comes from Part I: the random generators of Chapter 3, the formulas of Chapter 2, and the enumerators of Chapter 8 are the data that the reader, printer, and evaluator are tested on.

---

# Chapter 11: S-Expressions and the Reader

## 11.1 Learning objectives

* define S-expressions, and read and write dotted-pair, list, and vector notation fluently;
* state the **print/read round trip** as a property, test it on random data, and explain every variable that can break it;
* read untrusted text without executing code, interning unbounded symbols, or building circular structure;
* extend the reader with a local readtable without affecting any other code;
* write a small reader in Lisp itself and check it against the real one on random inputs.

## 11.2 Motivation

The reader is the first thing every Lisp program meets: it turns characters into objects, and the evaluator never sees text at all. That one design decision makes configuration files, data interchange, source code, and the REPL the *same* notation, so the tools for one work for all. It is also a security boundary, because `read` is powerful enough to run code, and an indifferent use of it on network input is a classic vulnerability.

## 11.3 Intuitive explanation

An **S-expression** (symbolic expression) is either an *atom* (a symbol, number, string, or character) or a *pair* of S-expressions. A list is a chain of pairs ending in `nil`. The **reader** turns text such as `(a (b c) . d)` into that structure; the **printer** does the reverse. The two are meant to be inverse to each other, and *how* they fail to be is the practical content of this chapter.

```mermaid
flowchart LR
    subgraph "(a (b c) . d)"
    P1["cons"] --> A["a"]
    P1 --> P2["cons"]
    P2 --> P3["cons"]
    P3 --> B["b"]
    P3 --> P4["cons"]
    P4 --> C["c"]
    P4 --> N1["nil"]
    P2 --> D["d"]
    end
```

## 11.4 Formal definition

The subset of Common Lisp syntax used by the parser in §11.9, in BNF:

```text
sexp     ::= atom | list | quoted
list     ::= "(" sexp* ")"  |  "(" sexp+ "." sexp ")"
quoted   ::= "'" sexp                       -- shorthand for (quote sexp)
atom     ::= integer | symbol | string
integer  ::= [+-]? digit+
string   ::= '"' (char | "\" char)* '"'
symbol   ::= any other token not containing a delimiter
delimiter::= whitespace | ( | ) | " | ; | '
comment  ::= ";" up to the end of the line      -- ignored like whitespace
```

The **round-trip property.** Call an object *readable* if the printer can print it so that the reader can reconstruct an equivalent object. Under *matching* printer and reader settings, for every readable object x: `read(prin1(x))` is equivalent to x, where equivalence is `eql` on numbers, characters, and symbols, `string=` on strings, and elementwise on conses and vectors. The part of that sentence that matters is *matching settings*.

## 11.5 Mathematical foundations

* S-expressions are the **free algebra generated by atoms under `cons`**: every S-expression is an atom or `(cons a d)` for smaller S-expressions a and d, and distinct constructions give distinct objects. That is exactly what licenses *structural induction* (Chapter 3) and *structural recursion* over code and data.
* `(a b c)` is notation for `(a . (b . (c . nil)))`; the printer always chooses the shortest form, so `(a . (b . (c)))` prints as `(A B C)`.
* **Read is a partial left inverse of print:** `read ∘ print = identity` on readable objects, but `print ∘ read` is *not* the identity on text, since whitespace, comments, case, and notation (`'x` versus `(quote x)`) are forgotten.
* Parsing the grammar above is **linear time**: one left-to-right pass with one-token lookahead (an LL(1) grammar; Chapter 116).
* Reading is *recursive*, so nesting depth is bounded by the stack, and objects can be **circular** or **heavily shared** (`#1=` labels), so the size of what you read is not bounded by the size of the text.

## 11.6 How it works: pseudocode

```text
PARSE(text):                     -- one S-expression, nothing after it
    i ← 0
    form ← READ-FORM();  skip whitespace and comments
    if i < length(text): error "trailing input"
    return form

READ-FORM():
    skip whitespace and comments
    case the next character c of
        end of input:  error "unexpected end of input"
        "(":           return READ-LIST()
        ")":           error "unexpected )"
        "'":           consume it;  return (quote READ-FORM())
        '"':           return READ-STRING()
        otherwise:     token ← characters up to the next delimiter
                       return an integer if token is one, else the symbol named by UPCASE(token)

READ-LIST():                     -- after the "("
    items ← empty
    loop:
        skip whitespace and comments
        if next is ")":  consume it;  return items
        if next is "." followed by a delimiter:
            consume it;  tail ← READ-FORM();  skip;  expect ")";  return items . tail
        append READ-FORM() to items
```

## 11.7 Common Lisp implementation: the round trip as a property

`with-standard-io-syntax` rebinds every printer and reader variable to its standard value, which is the supported way to make printing and reading *match*. It also binds `*package*` to `CL-USER`, so the tests rebind it to `CS`.

```lisp
;;; [tested] lisp/ch11-reader.lisp
(in-package :cs)

(defun sexp-equal (a b)
  "Structural equality: EQL on atoms, STRING= on strings, elementwise on conses and vectors."
  (cond ((and (consp a) (consp b))
         (and (sexp-equal (car a) (car b)) (sexp-equal (cdr a) (cdr b))))
        ((and (stringp a) (stringp b)) (string= a b))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'sexp-equal a b)))
        (t (eql a b))))

(defun round-trip (object)
  "Print OBJECT readably and read it back, under standard syntax, in package CS."
  (with-standard-io-syntax
    (let ((*package* (find-package :cs)))
      (read-from-string (prin1-to-string object)))))

(defparameter *symbol-pool*
  (list 'foo 'bar 'baz :key :other nil t
        (intern "Mixed Case" :cs) (intern "with space" :cs) (intern "1" :cs)
        (intern "a;b" :cs) (intern "" :cs) (intern "x(y)" :cs) (intern "dot." :cs))
  "Symbols that exercise the printer's escaping: case, spaces, numbers, delimiters.")

(defparameter *string-pool*
  (list "" "a" "hello world" "quote\"inside" "back\\slash" (format nil "line~%break")
        "(parens)" "; not a comment" (coerce (list #\a (code-char 252) (code-char 955)) 'string)))

(defparameter *character-pool*
  (list #\a #\Space #\Newline #\( #\" #\\ (code-char 955)))

(defparameter *float-pool*
  (list 0d0 -0d0 0f0 -0f0 1.5d0 -2.25d0 0.125f0 3f0 1d10 1d-10 1f20 (/ 1d0 3) (float 1/3 1f0)
        (expt 2d0 -1000)))

(defun gen-atom ()
  (lambda (rng)
    (flet ((pick (list) (nth (random-below rng (length list)) list)))
      (case (random-below rng 8)
        (0 (- (random-below rng 2001) 1000))
        (1 (pick (list (expt 10 30) (- (expt 2 70)) 0 1 -1)))
        (2 (/ (- (random-below rng 41) 20) 8))                   ; ratios and integers
        (3 (pick *float-pool*))
        (4 (pick *string-pool*))
        (5 (pick *character-pool*))
        (t (pick *symbol-pool*))))))

(defun gen-sexp (&optional (depth 3))
  "A generator of random S-expressions: atoms, proper lists, dotted pairs, vectors."
  (lambda (rng)
    (labels ((sexp (d)
               (if (zerop d)
                   (funcall (gen-atom) rng)
                   (case (random-below rng 6)
                     ((0 5) (funcall (gen-atom) rng))
                     ((1 2) (loop repeat (random-below rng 5) collect (sexp (1- d))))
                     (3 (cons (sexp (1- d)) (funcall (gen-atom) rng)))
                     (t (coerce (loop repeat (random-below rng 4) collect (sexp (1- d)))
                                'simple-vector))))))
      (sexp depth))))

(deftest test-sexp-equal
  (check (sexp-equal '(a (b "c") #(1 2) . d) '(a (b "c") #(1 2) . d)))
  (check (not (sexp-equal '(a b) '(a b c))))
  (check (not (sexp-equal 1 1.0)))
  (check (not (sexp-equal 0.0 -0.0)))
  (check (not (sexp-equal "ab" #(#\a #\b))))
  (check (sexp-equal "" ""))
  ;; vectors of different length are different (EVERY alone would stop at the shorter one)
  (check (not (sexp-equal #(1 2) #(1 2 3))))
  (check (not (sexp-equal #(1 2 3) #(1 2))))
  (check (sexp-equal #() #()))
  (check (not (sexp-equal #() #(1)))))

(deftest test-the-round-trip-property
  ;; 300 random S-expressions survive print then read, EVEN with pretty printing
  ;; that inserts line breaks at a narrow right margin: whitespace is not significant.
  (let ((*property-trials* 300))
    (check (for-all ((x (gen-sexp 3)))
             (sexp-equal x (round-trip x))))
    (check (for-all ((x (gen-sexp 3)))
             (sexp-equal x (with-standard-io-syntax
                             (let ((*package* (find-package :cs))
                                   (*print-pretty* t)
                                   (*print-right-margin* 20))
                               (read-from-string (prin1-to-string x))))))))
  ;; The notation is canonical on the way out: the printer chooses the shortest form
  (check (equal (with-standard-io-syntax (prin1-to-string (read-from-string "(a . (b . (c)))")))
                "(A B C)"))
  (check (equal (read-from-string "(a . (b . (c)))") '(a b c)))
  ;; and many texts read to the same object (print o read is not the identity on text)
  (check (equal (read-from-string "(  A   b ; comment
                                      c )")
                (read-from-string "(a b c)")))
  (check (equal (read-from-string "'x") '(quote x)))
  (check (equal (read-from-string "#'car") '(function car))))
```

## 11.8 The traps, each one a failing example

A round trip fails when printing and reading disagree about *something*. Each test below demonstrates one disagreement and then its fix.

```lisp
;;; [tested] lisp/ch11-reader.lisp
(deftest test-trap-princ-is-not-readable
  ;; PRINC prints for people (no escapes). PRIN1 prints for the reader.
  (let ((string "a\"b") (symbol (intern "x y" :cs)))
    (check (string= (princ-to-string string) "a\"b"))
    (check (not (sexp-equal string (read-from-string (princ-to-string string)))))
    (check (string= (prin1-to-string string) "\"a\\\"b\""))
    (check (sexp-equal string (read-from-string (prin1-to-string string))))
    (check (not (eq symbol (read-from-string (princ-to-string symbol)))))
    (check (eq symbol (read-from-string (prin1-to-string symbol))))))

(deftest test-trap-package
  ;; A symbol printed WITHOUT a package prefix is read into whatever package is current.
  (let ((other (make-package "CH11-OTHER" :use '(:common-lisp))))
    (unwind-protect
         (let ((text (let ((*package* (find-package :cs))) (prin1-to-string 'foo))))
           (check (string= text "FOO"))
           (check (eq (let ((*package* (find-package :cs))) (read-from-string text)) 'foo))
           (check (not (eq (let ((*package* other)) (read-from-string text)) 'foo)))
           ;; Fix: print with the KEYWORD package current, so every symbol is qualified
           (let ((qualified (let ((*package* (find-package :keyword))) (prin1-to-string 'foo))))
             (check (string= qualified "CS::FOO"))
             (check (eq (let ((*package* other)) (read-from-string qualified)) 'foo))))
      (delete-package other))))

(deftest test-trap-float-format
  ;; A double-float printed under one default float format and read under another
  ;; becomes a different number of a different type.
  (let ((text (let ((*read-default-float-format* 'double-float)) (prin1-to-string 0.1d0))))
    (check (string= text "0.1"))
    (check (eql (let ((*read-default-float-format* 'double-float)) (read-from-string text)) 0.1d0))
    (check (eql (let ((*read-default-float-format* 'single-float)) (read-from-string text)) 0.1f0))
    (check (not (eql 0.1f0 0.1d0))))
  ;; Under standard syntax the exponent marker is always printed, so the text is unambiguous
  (check (string= (with-standard-io-syntax (prin1-to-string 0.1d0)) "0.1d0")))

(deftest test-trap-numeric-bases
  (check (string= (let ((*print-base* 16)) (prin1-to-string 255)) "FF"))
  (check (symbolp (read-from-string "FF")))                                ; text FF is a SYMBOL...
  (check (= (let ((*read-base* 16)) (read-from-string "FF")) 255))         ; ...unless the base matches
  (check (string= (let ((*print-base* 16) (*print-radix* t)) (prin1-to-string 255)) "#xFF"))
  (check (= (read-from-string "#xFF") 255)))

(deftest test-trap-case
  ;; Printing in lower case is harmless: the reader folds to upper case again...
  (check (eq (read-from-string (let ((*print-case* :downcase)) (prin1-to-string 'foo))) 'foo))
  (check (string= (let ((*print-case* :downcase)) (prin1-to-string 'foo)) "foo"))
  ;; ...but a mixed-case symbol needs bars, which PRIN1 supplies
  (check (string= (prin1-to-string (intern "Mixed" :cs)) "|Mixed|")))

(deftest test-trap-identity-and-sharing
  ;; Uninterned symbols: the text names no particular object, so each reading is a NEW symbol.
  (let* ((g (gensym "G")) (x (list g g)))
    (let ((y (read-from-string (let ((*print-circle* nil)) (prin1-to-string x)))))
      (check (string= (symbol-name (first y)) (symbol-name g)))
      (check (not (eq (first y) (second y)))))                  ; sharing was lost
    ;; *PRINT-CIRCLE* writes #1= labels, so sharing survives (within ONE reading)
    (let* ((text (let ((*print-circle* t)) (prin1-to-string x)))
           (y (read-from-string text)))
      (check (search "#1=" text))
      (check (eq (first y) (second y)))
      (check (not (eq (first y) g)))))
  ;; Circular structure needs *PRINT-CIRCLE* too, and comes back circular
  (let ((cycle (list 1 2)))
    (setf (cddr cycle) cycle)
    (let ((y (read-from-string (let ((*print-circle* t)) (prin1-to-string cycle)))))
      (check (eq (cddr y) y))
      (check (equal (list (first y) (second y) (third y)) '(1 2 1))))))

(defclass unreadable-demo () ()
  (:documentation "An object with no readable printed representation."))

(deftest test-trap-unreadable-objects
  ;; With *PRINT-READABLY* the printer refuses objects that cannot be read back. The value of
  ;; the printing call is RETURNED, never discarded: the compiler knows PRIN1-TO-STRING has no
  ;; side effects and DELETES a call whose result is unused, so the error would never happen.
  (flet ((refused-p (object)
           (eq :refused (handler-case (let ((*print-readably* t)) (prin1-to-string object))
                          (print-not-readable () :refused)))))
    (check (refused-p #'car))
    (check (refused-p (make-instance 'unreadable-demo)))
    (check (refused-p *standard-output*))
    (check (not (refused-p 42))))
  ;; Without it, the output is a text no reader can accept
  (check (search "#<" (prin1-to-string #'car)))
  (check (handler-case (progn (read-from-string "#<FUNCTION CAR>") nil) (error () t)))
  ;; IMPLEMENTATION-SPECIFIC (observed on SBCL 2.2.9): a hash table is printed readably as
  ;; #.(MAKE-HASH-TABLE), an extension that only reads back when *READ-EVAL* is true, which
  ;; is exactly the setting the untrusted reader of the next section turns off.
  (let ((text (let ((*print-readably* t)) (prin1-to-string (make-hash-table)))))
    (check (search "#." text))
    (check (hash-table-p (let ((*read-eval* t)) (read-from-string text))))
    (check (handler-case (let ((*read-eval* nil)) (read-from-string text) nil) (error () t)))))
```

## 11.9 Reading untrusted input

`read` is not a parser for data; it is part of the language, and five of its features are dangerous on untrusted text:

1. **`#.` evaluates a form at read time.** Binding `*read-eval*` to `nil` forbids it.
2. **Interning.** Every new symbol read is interned in the current package and stays there, so an attacker who sends a million distinct symbols fills memory permanently. Reading into a throwaway package that is **deleted afterwards** frees them. *But a scratch package is not enough:* a keyword (`:name`) is always interned in `KEYWORD`, and `somepackage::name` is interned in `somepackage`, both permanently and both outside the scratch package.
3. **Size is not bounded by length.** `#1=(a . #1#)` is a circular list in nine characters, and a few nested `#n=` labels build a structure of exponential size (the reader's "billion laughs"), either of which hangs any later walk over the result.
4. **Allocation by numeric argument.** `#1000000000(0)` allocates a vector of a billion elements from fifteen characters of text, and `#1000000000*1` a bit vector of the same length. The allocation happens inside the reader, *before* any size check on the result could run.
5. **Constructor calls.** `#S(name ...)` calls a structure constructor with attacker-chosen arguments.

The defenses are therefore a **restricted readtable** (a copy of the standard one) in which the colon is a terminating macro character that signals an error, `#S` is refused, and the numeric argument of `#(` and `#*` is capped; plus `*read-eval*` off, a deleted scratch package, a node budget, and a depth limit. The `with-` macro below establishes all of that as a *scope with guaranteed cleanup*, the same shape as `with-open-file`: it must bind a variable the caller names and run cleanup around the caller's body, which is what justifies a macro. The function that uses it converts every symbol to its name (a string) *before* the scratch package is deleted, requires **exactly one** form in the text, and returns plain data.

The price of forbidding colons is that keywords are not accepted in untrusted input: a protocol that needs names should use strings or plain symbols.

```lisp
;;; [tested] lisp/ch11-reader.lisp
(defvar *untrusted-max-length* 100000 "Longest input text accepted, in characters.")
(defvar *untrusted-node-budget* 100000 "Most conses, atoms and vector elements visited.")
(defvar *untrusted-max-depth* 200 "Deepest nesting accepted.")
(defvar *untrusted-max-vector-length* 1000 "Largest numeric argument of #( and #*.")

(defun make-untrusted-readtable ()
  "A copy of the STANDARD readtable that refuses package markers (colons) and #S, and caps the
numeric argument of #( and #* so that the reader cannot be made to allocate on demand."
  (let ((readtable (copy-readtable nil)))
    ;; A TERMINATING macro character ends a token even in the middle of one, so a:b and a::b
    ;; stop at the colon, and a leading colon (a keyword) is refused as well.
    (set-macro-character #\: (lambda (stream char)
                               (declare (ignore stream char))
                               (error "Package markers (colons) are not allowed in untrusted input"))
                         nil readtable)
    (set-dispatch-macro-character #\# #\S
                                  (lambda (stream sub-char argument)
                                    (declare (ignore stream sub-char argument))
                                    (error "#S is not allowed in untrusted input"))
                                  readtable)
    (dolist (sub-char '(#\( #\*))
      (let ((original (get-dispatch-macro-character #\# sub-char readtable))
            (sub-char sub-char))
        (set-dispatch-macro-character
         #\# sub-char
         (lambda (stream sub argument)
           (when (and argument (> argument *untrusted-max-vector-length*))
             (error "The numeric argument ~D of #~A exceeds the limit of ~D"
                    argument sub-char *untrusted-max-vector-length*))
           (funcall original stream sub argument))
         readtable)))
    readtable))

(defmacro with-untrusted-reader ((package-variable) &body body)
  "Run BODY with standard syntax, the restricted readtable, *READ-EVAL* off, and *PACKAGE* bound
to a fresh scratch package (also bound to PACKAGE-VARIABLE) that is DELETED afterwards, even if
BODY exits by error."
  `(let ((,package-variable
           (make-package (symbol-name (gensym "UNTRUSTED")) :use '(:common-lisp))))
     (declare (ignorable ,package-variable))
     (unwind-protect
          (with-standard-io-syntax
            (let ((*read-eval* nil)
                  (*readtable* (make-untrusted-readtable))
                  (*package* ,package-variable))
              ,@body))
       (delete-package ,package-variable))))

(defun sanitize-data (object &key (budget *untrusted-node-budget*) (max-depth *untrusted-max-depth*))
  "A copy of OBJECT in which every symbol except NIL and T is replaced by its name, a string.
Signals an error if more than BUDGET nodes are visited (circular or exponentially shared
structure) or the nesting exceeds MAX-DEPTH, or if OBJECT contains anything but conses,
simple vectors, numbers, characters, strings and symbols."
  (let ((visited 0))
    (labels ((tick ()
               (when (> (incf visited) budget)
                 (error "Untrusted data exceeds the node budget: circular or enormous")))
             (walk (x depth)
               (tick)
               (when (> depth max-depth)
                 (error "Untrusted data nests deeper than ~D" max-depth))
               (cond ((consp x)
                      (let ((items '()) (tail x))
                        (loop while (consp tail)
                              do (push (walk (car tail) (1+ depth)) items)
                                 (setf tail (cdr tail))
                                 (tick))
                        (nreconc items (if (null tail) nil (walk tail (1+ depth))))))
                     ((null x) nil)
                     ((eq x t) t)
                     ((symbolp x) (symbol-name x))
                     ((stringp x) (copy-seq x))
                     ((or (numberp x) (characterp x)) x)
                     ((simple-vector-p x)
                      (map 'simple-vector (lambda (e) (walk e (1+ depth))) x))
                     (t (error "Unsupported datum in untrusted input: ~S" x)))))
      (walk object 0))))

(defun read-untrusted-data (string &key (max-length *untrusted-max-length*))
  "Read EXACTLY ONE S-expression from STRING as plain data. Symbols other than NIL and T come
back as strings. No code is run, no symbol is interned in a lasting package, no large object is
allocated on request, and the size is bounded."
  (when (> (length string) max-length)
    (error "Input of ~D characters exceeds the limit of ~D" (length string) max-length))
  (with-untrusted-reader (scratch)
    (multiple-value-bind (object end) (read-from-string string)
      (let ((marker (list :end)))
        (unless (eq marker (read-from-string string nil marker :start end))
          (error "Untrusted input contains more than one form")))
      (sanitize-data object))))

(defun scratch-packages-p ()
  "True if any scratch package left by WITH-UNTRUSTED-READER still exists."
  (some (lambda (p) (let ((name (package-name p)))
                      (and (>= (length name) 9) (string= "UNTRUSTED" name :end2 9))))
        (list-all-packages)))

(deftest test-reading-untrusted-input
  ;; Ordinary data comes through as plain data
  (check (equal (read-untrusted-data "(1 2.5 \"s\" (nested foo) . bar)")
                '(1 2.5 "s" ("NESTED" "FOO") . "BAR")))
  (check (equalp (read-untrusted-data "#(1 foo \"x\")") #(1 "FOO" "x")))
  (check (equal (read-untrusted-data "(t nil car)") '(t nil "CAR")))
  (check (null (read-untrusted-data "()")))
  (check (equal (read-untrusted-data "  (a ; comment
                                         b)  ") '("A" "B")))
  (check (equal (read-untrusted-data "(#:uninterned 1)") '("UNINTERNED" 1)))
  (check (equal (read-untrusted-data "\"a:b\"") "a:b"))               ; colons inside strings are fine
  ;; (1) #. is refused, and the form is NOT evaluated
  (check (handler-case (progn (read-untrusted-data "#.(setf cs::*untrusted-max-depth* 1)") nil)
           (error () t)))
  (check (= *untrusted-max-depth* 200))
  ;; (2) Interning: plain symbols vanish with the scratch package ...
  (read-untrusted-data "(zz-unique-leak-symbol-11 1)")
  (check (null (find-symbol "ZZ-UNIQUE-LEAK-SYMBOL-11" :cs)))
  (check (not (scratch-packages-p)))
  ;; ... and keywords and package-qualified names are REFUSED before anything is interned.
  ;; (An earlier version of this reader let both through; see the Verification Record.)
  (check (handler-case (progn (read-untrusted-data "(:zz-keyword-leak 1)") nil) (error () t)))
  (check (null (find-symbol "ZZ-KEYWORD-LEAK" :keyword)))
  (check (handler-case (progn (read-untrusted-data "(cs::zz-qualified-leak 1)") nil) (error () t)))
  (check (handler-case (progn (read-untrusted-data "(a cs:zz-qualified-leak)") nil) (error () t)))
  (check (null (find-symbol "ZZ-QUALIFIED-LEAK" :cs)))
  (check (handler-case (progn (read-untrusted-data "zz:b") nil) (error () t)))   ; trailing colon form
  (check (not (scratch-packages-p)))
  ;; ... even when reading FAILS part-way
  (check (handler-case (read-untrusted-data "(unterminated zz-unique-leak-symbol-12") (error () t)))
  (check (null (find-symbol "ZZ-UNIQUE-LEAK-SYMBOL-12" :cs)))
  (check (not (scratch-packages-p)))
  ;; The caller's reader state is untouched
  (check *read-eval*)
  (check (null (get-macro-character #\:)))                            ; the standard colon is not a macro
  ;; (3) Circular structure and sharing bombs are rejected, not walked forever
  (check (handler-case (progn (read-untrusted-data "#1=(a . #1#)") nil) (error () t)))      ; cdr cycle
  (check (handler-case (progn (read-untrusted-data "#1=(a #1#)") nil) (error () t)))        ; car cycle
  (check (handler-case
             (progn (read-untrusted-data
                     (format nil "(#0=(a a) ~{#~D=(#~D# #~D#)~^ ~})"
                             (loop for k from 1 to 24
                                   append (list k (1- k) (1- k)))))
                    nil)
           (error () t)))                                                     ; 2^24 leaves
  ;; (4) Allocation on request: refused BEFORE the vector is built
  (check (search "numeric argument"
                 (handler-case (read-untrusted-data "#1000000000(0)") (error (e) (princ-to-string e)))))
  (check (search "numeric argument"
                 (handler-case (read-untrusted-data "#1000000000*1") (error (e) (princ-to-string e)))))
  (check (equalp (read-untrusted-data "#3(a)") #("A" "A" "A")))     ; small arguments are fine
  (check (equalp (read-untrusted-data "#()") #()))
  ;; (5) Constructor syntax
  ;; (the message must be OUR refusal: the standard #S also fails on an unknown structure
  ;; name, with a message that happens to quote the text "#S")
  (check (search "not allowed in untrusted input"
                 (handler-case (read-untrusted-data "#S(foo)") (error (e) (princ-to-string e)))))
  (check (search "not allowed in untrusted input"
                 (handler-case (read-untrusted-data "(a #s(foo 1))") (error (e) (princ-to-string e)))))
  ;; Length, nesting and form-count limits
  (check (handler-case (progn (read-untrusted-data (make-string 100001 :initial-element #\a)) nil)
           (error () t)))
  (check (handler-case
             (progn (read-untrusted-data (concatenate 'string
                                                      (make-string 300 :initial-element #\()
                                                      (make-string 300 :initial-element #\))))
                    nil)
           (error () t)))
  (check (equal (read-untrusted-data "(((a)))") '((("A")))))
  (check (handler-case (progn (read-untrusted-data "a b") nil) (error () t)))      ; two forms
  (check (handler-case (progn (read-untrusted-data "") nil) (error () t)))
  ;; Unsupported objects (here, a pathname from #P syntax) are refused
  (check (handler-case (progn (read-untrusted-data "#P\"/etc/passwd\"") nil) (error () t))))
```

## 11.10 Extending the reader: a local readtable

A **reader macro** is a function the reader calls when it meets a particular character. It receives the stream and returns the object to use in place of the text. Here `{:a 1 :b 2}` reads as an association list. The change is made in a **copy** of the standard readtable and is active only while it is bound to `*readtable*`; the test shows that the global syntax is untouched.

```lisp
;;; [tested] lisp/ch11-reader.lisp
(defun read-alist-literal (stream char)
  "Reader macro function for {key value key value ...}: returns ((key . value) ...)."
  (declare (ignore char))
  (let ((items (read-delimited-list #\} stream t)))
    (unless (evenp (length items))
      (error "Odd number of items in an alist literal: ~S" items))
    (loop for (key value) on items by #'cddr
          collect (cons key value))))

(defun make-alist-readtable ()
  "A copy of the STANDARD readtable in which { introduces an alist literal."
  (let ((readtable (copy-readtable nil)))
    (set-macro-character #\{ #'read-alist-literal nil readtable)
    ;; } must end a token and signal an error if it appears alone, exactly like )
    (set-macro-character #\} (get-macro-character #\) nil) nil readtable)
    readtable))

(defun read-with-alist-literals (string)
  (let ((*readtable* (make-alist-readtable)))
    (read-from-string string)))

(deftest test-a-local-readtable
  (check (equal (read-with-alist-literals "{:a 1 :b 2}") '((:a . 1) (:b . 2))))
  (check (null (read-with-alist-literals "{}")))
  (check (equal (read-with-alist-literals "{:a {:b 1} :c (1 2)}") '((:a . ((:b . 1))) (:c . (1 2)))))
  (check (equal (read-with-alist-literals "(x {:k 1} y)") '(x ((:k . 1)) y)))
  (check (handler-case (progn (read-with-alist-literals "{:a 1 :b}") nil) (error () t)))
  (check (handler-case (progn (read-with-alist-literals "}") nil) (error () t)))
  ;; The standard readtable is untouched: { is an ordinary constituent character there
  (check (null (get-macro-character #\{ nil)))
  (let ((symbol (read-from-string "{a")))
    (check (symbolp symbol))
    (check (string= (symbol-name symbol) "{A")))
  (check (null (get-macro-character #\{)))                          ; the CURRENT readtable too
  ;; Printing is not the inverse: the printer knows nothing of the literal
  (check (string= (let ((*print-pretty* nil)) (prin1-to-string (read-with-alist-literals "{:a 1}")))
                  "((:A . 1))")))
```

## 11.11 A reader written in Lisp: parsing S-expressions ourselves

The parser below implements the grammar of §11.4 by recursive descent. It is small enough to read in one sitting, and it can be tested against the real reader on random input, which makes it a good exercise in specifying a language and checking an implementation against an oracle. The condition carries the *position* and a *reason*, so errors point at the text.

```lisp
;;; [tested] lisp/ch11-reader.lisp
(define-condition sexp-syntax-error (error)
  ((position :initarg :position :reader sexp-error-position)
   (reason :initarg :reason :reader sexp-error-reason))
  (:report (lambda (condition stream)
             (format stream "S-expression syntax error at character ~D: ~A"
                     (sexp-error-position condition) (sexp-error-reason condition)))))

(defun parse-sexp (string &key (package *package*))
  "Parse exactly one S-expression from STRING in the subset of section 11.4: integers, symbols
(case-folded to upper case and interned in PACKAGE), strings, lists, dotted pairs, 'x, and
; comments. Signals SEXP-SYNTAX-ERROR on anything else, including trailing input."
  (let ((i 0) (n (length string)))
    (labels ((fail (reason) (error 'sexp-syntax-error :position i :reason reason))
             (whitespace-p (c) (member c '(#\Space #\Tab #\Newline #\Return)))
             (delimiter-p (c) (or (whitespace-p c) (member c '(#\( #\) #\" #\; #\'))))
             (skip ()
               (loop while (< i n)
                     do (let ((c (char string i)))
                          (cond ((whitespace-p c) (incf i))
                                ((char= c #\;)
                                 (loop while (and (< i n) (char/= (char string i) #\Newline))
                                       do (incf i)))
                                (t (return))))))
             (token ()
               (let ((start i))
                 (loop while (and (< i n) (not (delimiter-p (char string i)))) do (incf i))
                 (subseq string start i)))
             (atom-for (token)
               (when (or (char= (char token 0) #\#) (find #\| token) (find #\\ token))
                 (fail (format nil "unsupported syntax in token ~S" token)))
               (handler-case (parse-integer token)
                 (error () (intern (string-upcase token) package))))
             (read-string ()
               (incf i)                                   ; the opening quote
               (let ((out (make-string-output-stream)))
                 (loop
                   (when (>= i n) (fail "unterminated string"))
                   (let ((c (char string i)))
                     (incf i)
                     (cond ((char= c #\") (return (get-output-stream-string out)))
                           ((char= c #\\)
                            (when (>= i n) (fail "unterminated string"))
                            (write-char (char string i) out)
                            (incf i))
                           (t (write-char c out)))))))
             (dot-here-p ()
               (and (< i n) (char= (char string i) #\.)
                    (or (= (1+ i) n) (delimiter-p (char string (1+ i))))))
             (read-list ()
               (incf i)                                   ; the opening paren
               (let ((items '()))
                 (loop
                   (skip)
                   (when (>= i n) (fail "unterminated list"))
                   (cond ((char= (char string i) #\))
                          (incf i)
                          (return (nreverse items)))
                         ((dot-here-p)
                          (when (null items) (fail "a dot needs a form before it"))
                          (incf i)
                          (let ((tail (read-form)))
                            (skip)
                            (unless (and (< i n) (char= (char string i) #\)))
                              (fail "expected ) after the form following a dot"))
                            (incf i)
                            (return (nreconc items tail))))
                         (t (push (read-form) items))))))
             (read-form ()
               (skip)
               (when (>= i n) (fail "unexpected end of input"))
               (let ((c (char string i)))
                 (cond ((char= c #\() (read-list))
                       ((char= c #\)) (fail "unexpected )"))
                       ((char= c #\') (incf i) (list 'quote (read-form)))
                       ((char= c #\") (read-string))
                       (t (atom-for (token)))))))
      (let ((form (read-form)))
        (skip)
        (when (< i n) (fail "unexpected input after the first form"))
        form))))

(defun gen-simple-sexp (&optional (depth 3))
  "A generator of S-expressions within the parser's subset."
  (let ((symbols '(foo bar-baz a1 x* +op 1+ nil t))
        (strings (list "" "a" "hello world" "quote\"inside" "back\\slash" "(parens)")))
    (lambda (rng)
      (labels ((pick (list) (nth (random-below rng (length list)) list))
               (atom* ()
                 (case (random-below rng 3)
                   (0 (- (random-below rng 201) 100))
                   (1 (pick symbols))
                   (t (pick strings))))
               (sexp (d)
                 (if (zerop d)
                     (atom*)
                     (case (random-below rng 5)
                       (0 (atom*))
                       ((1 2) (loop repeat (random-below rng 5) collect (sexp (1- d))))
                       (3 (list 'quote (sexp (1- d))))
                       (t (cons (sexp (1- d)) (let ((tail (atom*))) tail)))))))
        (sexp depth)))))

(defun parse-outcome (string)
  "(:value x) or (:error position) for PARSE-SEXP on STRING, in package CS."
  (handler-case (list :value (parse-sexp string :package (find-package :cs)))
    (sexp-syntax-error (condition) (list :error (sexp-error-position condition)))))

(deftest test-our-reader-against-the-real-one
  ;; Hand-written inputs: whitespace, comments, quote, dotted pairs, escapes
  (dolist (text '("42" "-7" "+5" "foo" "FOO" "(a b c)" "(a . b)" "(a . (b . (c)))" "()" "( )"
                  "'x" "''x" "'(a b)" "(a 'b)" "\"hello\"" "\"a\\\"b\"" "\"back\\\\slash\""
                  "  (a   b ; a comment
                        c)  " "; leading comment
                        (x)" "(1+ x*)" "(a (b (c (d))))" "(a . ())" "(a .b)" "(a . .b)"))
    (let ((ours (parse-outcome text))
          (theirs (with-standard-io-syntax (let ((*package* (find-package :cs)))
                                             (read-from-string text)))))
      (check (eq (first ours) :value))
      (check (sexp-equal (second ours) theirs))))
  ;; Random inputs: print with the real printer, parse with ours, compare with the original
  (let ((*property-trials* 300))
    (check (for-all ((x (gen-simple-sexp 3)))
             (let ((text (with-standard-io-syntax
                           (let ((*package* (find-package :cs))) (prin1-to-string x)))))
               (sexp-equal x (second (parse-outcome text))))))
    ;; ... and with pretty printing, which adds newlines and indentation
    (check (for-all ((x (gen-simple-sexp 3)))
             (let ((text (with-standard-io-syntax
                           (let ((*package* (find-package :cs))
                                 (*print-pretty* t) (*print-right-margin* 15))
                             (prin1-to-string x)))))
               (sexp-equal x (second (parse-outcome text))))))))

(deftest test-our-reader-errors
  ;; Each malformed input is rejected with the character position where it went wrong
  (check (equal (parse-outcome "") '(:error 0)))
  (check (equal (parse-outcome "(a b") '(:error 4)))
  (check (equal (parse-outcome ")") '(:error 0)))
  (check (equal (parse-outcome "(a . )") '(:error 5)))
  (check (equal (parse-outcome "(. a)") '(:error 1)))
  (check (equal (parse-outcome "(a . b c)") '(:error 7)))
  (check (equal (parse-outcome "\"abc") '(:error 4)))
  (check (equal (parse-outcome "a b") '(:error 2)))
  (check (equal (parse-outcome "'") '(:error 1)))
  (check (eq (first (parse-outcome "#x10")) :error))                     ; unsupported syntax
  (check (eq (first (parse-outcome "|a b|")) :error))
  (check (eq (first (parse-outcome "a\\ b")) :error))
  ;; The real reader ALSO rejects the unbalanced ones (it signals END-OF-FILE or READER-ERROR)
  (dolist (text '("(a b" ")" "(a . )" "\"abc" "'"))
    (check (handler-case (progn (read-from-string text) nil) (error () t))))
  ;; The condition carries data, not just a message
  (let ((condition (handler-case (parse-sexp "(a b") (sexp-syntax-error (c) c))))
    (check (= (sexp-error-position condition) 4))
    (check (search "unterminated" (sexp-error-reason condition)))
    (check (search "character 4" (princ-to-string condition)))))
```

### Reading several forms, and where the reader stopped

`read-from-string` returns a second value, the index where it stopped, so a text with many forms can be read in a loop. `read` on a stream does the same, and `with-input-from-string` turns a string into a stream.

```lisp
;;; [tested] lisp/ch11-reader.lisp
(defun read-all-forms (string)
  "Every form in STRING, read with the standard reader, in order."
  (with-standard-io-syntax
    (let ((*package* (find-package :cs)) (*read-eval* nil) (end (list :end)))
      (with-input-from-string (stream string)
        (loop for form = (read stream nil end)
              until (eq form end)
              collect form)))))

(deftest test-reading-many-forms
  (check (equal (read-all-forms "(a) b ; comment
                                  \"c\" 42") '((a) b "c" 42)))
  (check (null (read-all-forms "")))
  (check (null (read-all-forms "; only a comment")))
  ;; the second value of READ-FROM-STRING is the position where reading stopped
  (multiple-value-bind (form position) (read-from-string "(a b) (c d)")
    (check (equal form '(a b)))
    ;; Whether the single whitespace character after the form is consumed is up to the
    ;; implementation: SBCL reports 6, an implementation that leaves it would report 5.
    (check (<= 5 position 6))
    (check (equal (read-from-string "(a b) (c d)" t nil :start position) '(c d))))
  ;; The standard reader reads only the FIRST form; PARSE-SEXP insists on exactly one
  (check (equal (read-from-string "a b") 'a))
  (check (eq (first (parse-outcome "a b")) :error))
  ;; End of input is an error unless you ask for a value instead
  (check (handler-case (progn (read-from-string "") nil) (end-of-file () t)))
  (check (eq (read-from-string "" nil :nothing) :nothing))
  ;; Whitespace handling: READ-PRESERVING-WHITESPACE leaves the delimiter in the stream
  (with-input-from-string (stream "abc def")
    (check (eq (read-preserving-whitespace stream) 'abc))
    (check (eql (read-char stream) #\Space))))
```

## 11.12 Correctness

* **Round trip.** The property holds on 300 random S-expressions (including symbols needing bars, empty symbols, strings with quotes, backslashes, newlines and non-ASCII characters, ratios, both float formats, signed zeros, big integers, dotted pairs, and vectors), with and without pretty printing. This is *evidence*; the underlying fact is the standard's requirement that `prin1` output be readable under standard syntax.
* **Each trap is demonstrated**, not merely described: `princ`, the package, the float format, the numeric base, case, identity and sharing, and unreadable objects.
* **The parser** implements the grammar of §11.4: each function corresponds to a nonterminal. It is checked against the real reader on 23 hand-written inputs and on 600 random ones, and against the *errors* the real reader signals on the unbalanced ones. Where the two *should* differ (it parses exactly one form; the real reader takes the first), the tests state the difference.
* **Untrusted reading.** The guarantees are: no evaluation (`*read-eval*` off, and the setting of a global variable by `#.` is checked not to happen), no lasting interned symbols (checked with `find-symbol` after success *and* after failure, for plain symbols, keywords, and package-qualified names), the scratch package is always deleted (checked by scanning `list-all-packages`), no allocation on request (a `#1000000000(0)` is refused before the vector is built), and size and depth are bounded (tests with a cdr cycle, a car cycle, a 2²⁴-leaf sharing bomb, 100,001 characters, and 300 levels of nesting). **An earlier version of this reader failed the keyword and package-qualified checks** (it let `:name` and `cs::name` through to lasting packages); the Verification Record describes how that was found.
* **What is not covered:** the stack-exhaustion behavior of very deep input is implementation-specific (a depth limit stops it before the reader would, but only *after* reading: `read` itself still recurses, so the input-length limit is the first line of defense); readtable-case other than the standard `:upcase`; and `*read-default-float-format*` values other than `single-float` and `double-float`.

## 11.13 Complexity

| Operation | Cost |
|---|---|
| `read`, `prin1`, `parse-sexp` | O(n) in the text length |
| `sanitize-data` | O(nodes), with a budget; the budget makes *adversarial* input cost bounded too |
| symbol interning | O(length of the name) expected (hash lookup in the package) |
| `sexp-equal` | O(size of the smaller structure); **does not terminate on circular input** |

Reading allocates one cons per list element; printing allocates a string. Reading is recursive in the *nesting* of the text but iterative along a list in our parser, as in most readers.

## 11.14 Practical applications

Configuration and data files in `.lisp` or `.sexp` form; saving and restoring program state (provided the round-trip conditions hold); source code itself (the compiler reads it with the same reader, Chapter 12); protocols such as SMTP-era *S-expression* formats and SPKI/SDSI certificates; REPL interaction; reading of test data in this book's own tools (`tools/run.lisp` reads `MANIFEST.sexp` with `read`).

## 11.15 Alternatives and comparisons

| Format | Strengths | Weaknesses |
|---|---|---|
| S-expressions with `read` | native, no library, supports every Lisp type | `read` is code-capable; package-sensitive; Lisp-specific |
| S-expressions with a restricted reader (§11.9 or §11.11) | safe on untrusted input; portable across languages | you write and test it |
| JSON | universal, small, widely supported | no symbols, ratios, or comments; one number type; no sharing |
| EDN, YAML, TOML | richer or friendlier than JSON | need libraries; YAML has its own safety history |
| XML | schemas, namespaces, tooling | verbose |
| binary formats (protobuf, CBOR) | compact, fast | need schema or library; not human readable |

## 11.16 Common mistakes

* **Using `read` on untrusted text without `*read-eval*` nil**, or at all when a restricted parser would do.
* **Believing a scratch package contains the interning.** Keywords and `package::name` bypass it (tested); only forbidding the colon does.
* **Capping the size of the *result* but not of what the reader allocates.** `#1000000000(0)` allocates before any check on the result can run, so the limit has to be inside the reader.
* **Using `princ` or `format ~A` to save data.** They print for people and drop the escapes (tested).
* **Forgetting `*package*`.** A symbol written unqualified is read into whichever package is current; save with qualified names, or avoid symbols in data (tested).
* **Assuming `*read-default-float-format*` is fixed.** A `double-float` written as `0.1` is a different number when read as single (tested); `with-standard-io-syntax` makes the exponent marker explicit.
* **Printing with `*print-base*` ≠ 10 and no radix marker,** which produces text that reads as a symbol (tested).
* **Expecting gensyms to round-trip.** They come back as *different* symbols unless `*print-circle*` is on, and then only as one new symbol (tested).
* **Printing a circular structure without `*print-circle*`,** which loops forever.
* **Comparing read results with `eq` or `equal`.** Use a structural equality that knows about floats, strings, and vectors (Chapter 5's `set-equal-p` needs it too).
* **Modifying the standard readtable** instead of a copy: the change then affects every library loaded afterwards (the test shows `{` untouched).
* **Believing `read-from-string` reads the whole string.** It reads one form and tells you where it stopped (tested).
* **Discarding the value in a test of an error.** `(handler-case (progn (prin1-to-string #'car) nil) ...)` may never signal: the compiler knows `prin1-to-string` has no side effects and deletes a call whose result is unused (found while writing this chapter's tests). Return or compare the value.
* **Running tests in a different package from the one they are written in.** The test runner starts in `CL-USER`, so a symbol written in a test printed and read as a different symbol from the one in the code under test (the same package trap as above; the harness now binds `*package*` to `CS` for every test).
* **Treating a parser that "works on my examples" as correct.** Check it against an oracle on random input and on malformed input.

## 11.17 Macro Verdict

| Construct | Verdict |
|---|---|
| `sexp-equal`, `round-trip`, `gen-sexp`, `sanitize-data`, `read-untrusted-data`, `parse-sexp`, `read-all-forms` | **Functions.** |
| `with-untrusted-reader` | **Macro earns its keep:** it binds a variable the caller names and establishes a dynamic scope (restricted readtable, `*read-eval*` off, a scratch package) with guaranteed cleanup (`unwind-protect`) around the caller's body: the `with-open-file` shape, which a function could imitate only by making every caller write a `lambda`. |
| the `{ }` reader macro | **Not a `defmacro` macro at all:** it runs at *read time*, before any macro expansion exists, and returns data. Reader macros are justified for *data literals in heavy use*. A function `(alist :a 1 :b 2)` is greppable, works in every tool, and needs no readtable discipline; it is the default choice (Exercise 4 makes the literal usable in code). |
| a macro for `round-trip` or `parse-sexp` | **Not warranted.** |

## 11.18 Exercises

1. **(Beginner)** Predict what `read-from-string` returns for each of `"1/2"`, `"1.0e3"`, `"#xFF"`, `"|a b|"`, `"'(a . (b))"`, then check.
2. **(Beginner)** Change exactly one printer or reader variable so that the round-trip test fails, and explain why in one sentence.
3. **(Intermediate)** Extend `parse-sexp` to read floating-point numbers like `1.5` and `-2.25`, and add a property test against the real reader.
4. **(Intermediate)** Make the `{ }` literal usable *inside code*: it should read as `(quote ((:a . 1)))`, so that `(foo {:a 1})` passes a constant alist to `foo`.
5. **(Intermediate)** Write `sexp-size` and `sexp-depth`, and use `for-all` to test that size ≥ depth for every generated S-expression.
6. **(Advanced)** Write `acyclic-p` that detects circular structure, prove it correct, and test it on the structures of §11.8. What does it say about shared (non-circular) structure?
7. **(Advanced)** Write your own printer for the parser's subset and test the round trip *parse ∘ print = identity* on random S-expressions, with your printer and with `prin1`.
8. **(Advanced)** Find inputs that make plain `read-from-string` intern a symbol in the `KEYWORD` package, and in a package other than the current one, even while `*package*` is a scratch package. Explain why `make-untrusted-readtable` forbids colons altogether.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 11.19 Further reading

* *Common Lisp HyperSpec*, chapter 2 (Syntax) and chapter 22 (Printer), authoritative for every claim about standard behavior in this chapter.
* Steele, *Common Lisp the Language*, 2nd edition, chapters 22 and 23.
* McCarthy, "Recursive functions of symbolic expressions and their computation by machine, Part I," *Communications of the ACM* 3(4), 1960 (the origin of S-expressions).
* Abelson and Sussman, *Structure and Interpretation of Computer Programs*, §2.2 and §2.3.
* Seibel, *Practical Common Lisp*, the chapters on the reader and on practical data formats.

## 11.20 Chapter summary

* An S-expression is an atom or a pair; lists are chains of pairs; the reader turns text into that structure and the printer reverses it.
* `read ∘ prin1` is the identity only under *matching* settings (package, float format, base, case, circle, readability); `with-standard-io-syntax` establishes them, and each way they can differ is demonstrated.
* `read` is part of the language, so untrusted input needs `*read-eval*` off, a throwaway package, a size budget, and a depth limit; a `with-`macro gives that a scope with guaranteed cleanup.
* A local readtable changes syntax for one `read` without touching anyone else's; a reader macro is a read-time device, not a `defmacro`, and a function is usually the better tool.
* A parser for a subset is short, and is trusted only after it has been tested against the real reader on random and malformed input.

---

# Chapter 12: Evaluation, the REPL, Symbols and Packages

## 12.1 Learning objectives

* state the evaluation rules of Common Lisp as a *specification*, classify any form by the rule that applies to it, and explain why `eval` knows nothing about your lexical variables;
* implement those rules in a short evaluator and check it against the real one on random programs;
* write a read-eval-print loop in twenty lines, including the history variables `*`, `**`, `***`, `+`, `++`, `+++`, `/`, `//`, `///`, and check it against the REPL of the running implementation;
* describe a symbol as an object with five parts (name, home package, value cell, function cell, property list), and explain what "Lisp-2" means in terms of those parts;
* use `intern`, `find-symbol` (and its second value), `import`, `export`, `shadow`, `shadowing-import`, `use-package`, and `unintern` correctly, and predict name conflicts;
* explain why a symbol prints differently in different packages, and test that print-then-read finds the same symbol.

## 12.2 Motivation

Chapter 11 ended with text becoming objects. This chapter is about what happens next: the objects are *evaluated*. Almost everything surprising about Lisp for a newcomer, and almost every bug in a first macro, comes from one of three misunderstandings: which forms evaluate their arguments, what a symbol *is*, and which package a symbol lives in. The REPL, the compiler, `eval`, `load`, and the macro expander are all variations of one idea (read a form, decide which rule applies, apply it), and symbols and packages are the vocabulary that idea works over. Part II's later chapters (scope, closures, macros, conditions) assume this chapter's rules, so they are stated precisely here and every one is run.

## 12.3 Intuitive explanation

Evaluating a form is answering the question "what does this stand for?":

* a number, string, character, or vector stands for itself;
* a symbol stands for the value currently attached to it as a *variable*;
* a list stands for a *computation*, and its first element says which kind: a **special operator** (`if`, `quote`, `let`...) has its own private rule, a **macro** is rewritten into another form and that form is evaluated instead, and anything else is a **function**, called on the values of the remaining elements, left to right.

```mermaid
flowchart TD
    F["form"] --> S{"symbol?"}
    S -- yes --> K{"nil, t or keyword?"}
    K -- yes --> SELF["itself"]
    K -- no --> SM{"symbol macro?"}
    SM -- yes --> RE["expand, then evaluate the expansion"]
    SM -- no --> VAR["value of the variable"]
    S -- no --> C{"cons?"}
    C -- no --> SELF2["itself (number, string, character, array)"]
    C -- yes --> H{"first element"}
    H -- "special operator" --> SPECIAL["that operator's own rule"]
    H -- "macro" --> MAC["expand, then evaluate the expansion"]
    H -- "function name" --> FUN["evaluate arguments left to right, call the function"]
    H -- "(lambda ...)" --> LAM["same, with an anonymous function"]
    H -- "anything else" --> ERR["error"]
```

A **symbol** is not a string and not a variable. It is an object that *has* a name and can carry a variable's value, a function, and a property list, all independently. Two symbols with the same name are the same object only if the same **package** supplies both; a package is a table from names to symbols, and the reader consults the current one (Chapter 11's `*package*` trap, now explained).

## 12.4 Formal definition

**Evaluation** is a partial function `eval : Form × Env → Values`, where a *form* is any object, an *environment* holds lexical bindings and the dynamic (special) bindings, and *values* is a list (zero or more). The function `eval` of the language is `eval(form, null-lexical-environment)`: it sees global and dynamic bindings, and no lexical ones.

The rules, for a form `f` in environment `e`:

```text
f is a symbol
    nil, t, or a keyword:                eval(f, e) = f
    defined as a symbol macro in e:      eval(f, e) = eval(expansion of f, e)
    otherwise:                           the value of the variable f in e   (error if unbound)
f is an atom that is not a symbol:       eval(f, e) = f
f = (op a1 ... an), op a symbol:
    op is a special operator:            op's own rule (25 of them are standardized)
    op is a macro in e:                  eval(expansion of f, e)
    otherwise:                           apply(function op, eval(a1, e), ..., eval(an, e)),
                                         arguments evaluated left to right
f = ((lambda ...) a1 ... an):            as above with the anonymous function
anything else:                           error
```

A **symbol** is a record `(name, package, value, function, plist)`; `name` is a string, `package` is a package or nothing (an *uninterned* symbol), and the other three are independent cells. A **package** is a record `(name, nicknames, symbols, shadowing, uses)` where `symbols` maps names to symbols, each *accessible* in exactly one of three ways: **internal** (present, not exported), **external** (present and exported), or **inherited** (external in a package this one uses). The **home package** of a symbol is the package it was first interned in, and it never changes when the symbol is imported elsewhere.

## 12.5 Mathematical foundations

* **Structural recursion.** `eval` is defined by recursion on the structure of the form, with the special operators supplying the cases that do *not* recurse on every subform (`quote` recurses on none, `if` on at most two of three). The correctness of any evaluator that follows these rules is a structural induction (Chapter 3).
* **Environments are finite maps, extended functionally.** `let` and function application *extend* an environment (a new map that agrees with the old one except on the new names); the old map is untouched. Our evaluator represents the map as an association list, so extension is `cons` onto the front and *shadowing* is lookup order.
* **A package is a finite partial function** from strings to symbols, plus a set of packages it inherits from. `find-symbol` is function application; `intern` is function application that, when undefined, extends the function. Distinct packages are distinct functions, which is why two symbols with the same name can differ.
* **Accessibility is a closure property.** The symbols accessible in `P` are the union of the present ones and the exported ones of `uses(P)`. It is *not transitive*: inheritance follows one step of `use`, not the transitive closure, unless the intermediate package re-exports (tested in Exercise 7).
* **Idempotence.** `intern` is idempotent: `intern(n, P)` called twice returns the same symbol, which is what makes symbols usable as names (`eq` comparison is enough). This is tested as a property in §12.12.

## 12.6 How it works: pseudocode

```text
EVAL(form, env):
    if form is a symbol:
        if form is nil, t, or a keyword: return form
        if form is a symbol macro in env: return EVAL(expansion, env)
        return LOOKUP(form, env)                    -- error if unbound
    if form is not a cons: return form
    op ← first(form)
    if op is a special operator:  return the operator's rule applied to rest(form), env
    if op is a macro in env:      return EVAL(MACROEXPAND-1(form), env)
    if op is a lambda expression: function ← CLOSURE(op, env)
    else if op is a symbol:       function ← the global function named op   (error if none)
    else error
    args ← [EVAL(a, env) for a in rest(form), in order]
    return APPLY(function, args)

REPL(history):
    loop:
        form ← READ()
        values ← EVAL(form, null-environment)       -- errors are reported, history unchanged
        PRINT(values)
        shift: *** ← **, ** ← *, * ← first(values); +++ ← ++, ++ ← +, + ← form;
               /// ← //, // ← /, / ← values

INTERN(name, package):
    if FIND-SYMBOL(name, package) finds one: return it and its status
    s ← new symbol with that name; home package ← package
    store s in package.symbols[name]
    return s, nil                                   -- nil: it was new

FIND-SYMBOL(name, package):
    if name in package.symbols:     return that symbol, :internal or :external
    for each u in package.uses:
        if name in u.symbols and it is external in u:  return it, :inherited
    return nil, nil

USE-PACKAGE(u, package):                            -- must not make two different symbols accessible by one name
    for each external name n of u:
        if FIND-SYMBOL(n, package) finds a different symbol, and package does not shadow n:
            signal a name conflict
    add u to package.uses
```

## 12.7 Common Lisp implementation: the rules as a classifier

`form-kind` is the decision tree of §12.3 as a function. It asks the *implementation* the questions the rules ask (`special-operator-p`, `macro-function`, `macroexpand-1`), so that the tests can compare our classification with what the language really does. It works in the null lexical environment, so a local `macrolet` or `symbol-macrolet` is not seen (the limits are listed in §12.14).

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(in-package :cs)
(defun form-kind (form)
  "Which evaluation rule applies to FORM, in the null lexical environment.
Returns :SELF-EVALUATING, :CONSTANT, :SYMBOL-MACRO, :VARIABLE, :SPECIAL-FORM, :MACRO-FORM,
:LAMBDA-CALL, :FUNCTION-CALL or :INVALID."
  (cond ((symbolp form)
         (cond ((or (null form) (eq form t) (keywordp form)) :constant)
               ((nth-value 1 (macroexpand-1 form)) :symbol-macro)
               (t :variable)))
        ((atom form) :self-evaluating)
        ((symbolp (car form))
         (cond ((special-operator-p (car form)) :special-form)
               ((macro-function (car form)) :macro-form)
               (t :function-call)))
        ((and (consp (car form)) (eq (caar form) 'lambda)) :lambda-call)
        (t :invalid)))

(defparameter *standard-special-operators*
  '(block catch eval-when flet function go if labels let let* load-time-value locally macrolet
    multiple-value-call multiple-value-prog1 progn progv quote return-from setq
    symbol-macrolet tagbody the throw unwind-protect)
  "The 25 special operators of ANSI Common Lisp (CLHS figure 3-2).")

(defvar *ch12-special-variable* :global)
```

The tests run each rule, including the failures: a cons is *never* self-evaluating, a constant cannot be assigned, and `eval` ignores lexical variables.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun safe-eval-outcome (thunk)
  "(:value v) or (:error). SBCL's EVAL compiles, and warns at compile time about forms that
cannot work (arithmetic on a keyword); those expected warnings are muffled and the compiler's
notes are discarded, so that a passing run prints nothing."
  (let ((*error-output* (make-broadcast-stream)))
    (handler-case (handler-bind ((warning #'muffle-warning))
                    (list :value (funcall thunk)))
      (error () (list :error)))))

(deftest test-evaluation-rules
  (check (eq (form-kind 42) :self-evaluating))
  (check (eq (form-kind "text") :self-evaluating))
  (check (eq (form-kind #\a) :self-evaluating))
  (check (eq (form-kind #(1 2 3)) :self-evaluating))
  (check (eq (form-kind :key) :constant))
  (check (eq (form-kind nil) :constant))
  (check (eq (form-kind t) :constant))
  (check (eq (form-kind 'some-variable) :variable))
  ;; a global symbol macro (made in a scratch package, which is deleted afterwards)
  (let ((package (make-package "CS-CH12-SYMBOL-MACRO" :use nil)))
    (unwind-protect
         (let ((s (intern "TWENTY-ONE" package)))
           (eval `(define-symbol-macro ,s (* 3 7)))
           (check (eq (form-kind s) :symbol-macro))
           (check (eql (eval s) 21)))
      (delete-package package)))
  (check (eq (form-kind '(quote x)) :special-form))
  (check (eq (form-kind '(if a b c)) :special-form))
  (check (eq (form-kind '(when a b)) :macro-form))
  (check (eq (form-kind '(loop)) :macro-form))
  (check (eq (form-kind '(car x)) :function-call))
  (check (eq (form-kind '(no-such-function 1)) :function-call))
  (check (eq (form-kind '((lambda (x) x) 1)) :lambda-call))
  (check (eq (form-kind '(1 2)) :invalid))
  (check (eq (form-kind '("f" 1)) :invalid))
  (check (eq (form-kind 'most-positive-fixnum) :variable))
  (check (= (length *standard-special-operators*) 25))
  (check (every #'special-operator-p *standard-special-operators*))
  (check (notany #'special-operator-p '(when unless cond and or case do dolist dotimes loop defun defmacro setf push)))
  (check (every #'macro-function '(when unless cond and or case do dolist dotimes loop defun defmacro setf push)))
  (check (not (some #'macro-function *standard-special-operators*)))
  ;; Arrays and strings evaluate to themselves (the same object, not a copy)
  (let ((v (vector 1 2)))
    (check (eq (eval v) v)))
  ;; A cons is NEVER self-evaluating
  (check (eq (first (safe-eval-outcome (lambda () (eval '(1 2 3))))) :error))
  ;; Constants cannot be assigned
  (check (eq (first (safe-eval-outcome (lambda () (eval '(setq t 1))))) :error))
  ;; Argument forms are evaluated left to right
  (let ((trace '()))
    (list (progn (push 1 trace) 1) (progn (push 2 trace) 2) (progn (push 3 trace) 3))
    (check (equal (reverse trace) '(1 2 3)))))

(deftest test-eval-has-no-lexical-environment
  (check (handler-case (let ((cs-zz 1)) (declare (ignorable cs-zz)) (eval 'cs-zz)) (unbound-variable () t)))
  (check (eql (let ((cs-zz 1)) (declare (special cs-zz)) (eval 'cs-zz)) 1))
  (check (eq (eval '*ch12-special-variable*) :global))
  (check (eq (let ((*ch12-special-variable* :bound)) (eval '*ch12-special-variable*)) :bound))
  (check (equal (eval ''(a b)) '(a b)))
  (check (eql (eval '(let ((x 2)) (* x x))) 4)))
```

Two facts in those tests deserve emphasis. The standard defines exactly **25** special operators (`*standard-special-operators*` is the list from the *HyperSpec*, section 3.1.2.1.2.1), and every other familiar construct (`when`, `cond`, `and`, `loop`, `defun`, `setf`, `push`) is a *macro* that must have a macro function, which the tests check. And `eval` is **not** the evaluation you get inside a `let`: `(let ((cs-zz 1)) (eval 'cs-zz))` is an unbound-variable error, because `eval` has no lexical environment, while a *special* declaration makes the same binding visible to it. That is the reason `eval` is almost never the right tool (§12.17).

## 12.8 An evaluator for a subset: the rules as a program

A specification you cannot run is a claim; a specification you can run is a test oracle. `spec-eval` implements the rules for constants, variables, `quote`, `if`, `progn`, `let`, calls to global functions, and calls of lambda expressions. It signals an error for anything else, instead of guessing.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun spec-eval (form &optional env)
  "A specification-grade evaluator for a subset of Lisp: constants, variables (an alist ENV),
QUOTE, IF, PROGN, LET, calls to global functions, and calls of lambda expressions.
Everything else is an error, so that nothing is silently mis-evaluated."
  (labels ((ev (f e) (spec-eval f e))
           (body (forms e) (let ((r nil)) (dolist (f forms r) (setf r (ev f e))))))
    (cond ((symbolp form)
           (cond ((or (null form) (eq form t) (keywordp form)) form)
                 (t (let ((cell (assoc form env)))
                      (if cell (cdr cell) (error "Unbound variable ~S" form))))))
          ((atom form) form)
          (t (case (car form)
               (quote (second form))
               (if (if (ev (second form) env) (ev (third form) env) (ev (fourth form) env)))
               (progn (body (cdr form) env))
               (let (body (cddr form)
                          (append (mapcar (lambda (b) (cons (first b) (ev (second b) env)))
                                          (second form))
                                  env)))
               (t (let ((args (mapcar (lambda (a) (ev a env)) (cdr form)))
                        (head (car form)))
                    (cond ((and (consp head) (eq (car head) 'lambda))
                           (body (cddr head)
                                 (append (mapcar #'cons (second head) args) env)))
                          ((and (symbolp head) (fboundp head)
                                (not (special-operator-p head)) (not (macro-function head)))
                           (apply head args))
                          (t (error "Cannot evaluate ~S" form))))))))))
```

Note what each rule *does not* do. `quote` does not look at its argument; `if` evaluates the test and exactly one branch; `let` evaluates *every* initial value in the *outer* environment before binding any (parallel binding, so `(let ((x 2) (y x)) y)` sees the outer `x`); a call evaluates the arguments and *then* the function; and a macro or special operator we did not implement is refused, because treating `(when a b)` as a function call would silently compute something else.

The test below is the point of the section: `spec-eval` is compared with the real `eval` on random closed forms, including forms that raise errors, so "agree" means "same value, or both signal an error".

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun gen-closed-form (&optional (depth 4))
  "A generator of random closed forms over integers: the variables X and Y are bound by an
outer LET that this generator supplies."
  (lambda (rng)
    (labels ((pick (list) (nth (random-below rng (length list)) list))
             (expr (d)
               (if (zerop d)
                   (if (zerop (random-below rng 100))
                       :k                          ; a keyword: arithmetic on it is an error
                       (pick (list 'x 'y 'x 'y 0 1 -3 7 '(quote 5) 2)))
                   (case (random-below rng 8)
                     (0 (list (pick '(+ - * max min)) (expr (1- d)) (expr (1- d))))
                     (1 (list (pick '(+ * max min)) (expr (1- d)) (expr (1- d)) (expr (1- d))))
                     (2 `(if (< ,(expr (1- d)) ,(expr (1- d))) ,(expr (1- d)) ,(expr (1- d))))
                     (3 `(progn ,(expr (1- d)) ,(expr (1- d))))
                     (4 `(let ((x ,(expr (1- d)))) ,(expr (1- d))))
                     (5 `((lambda (x) ,(expr (1- d))) ,(expr (1- d))))
                     (6 `(let ((x ,(expr (1- d))) (y ,(expr (1- d)))) ,(expr (1- d))))
                     (t (expr 0))))))
      `(let ((x ,(- (random-below rng 21) 10)) (y ,(- (random-below rng 21) 10)))
         ,(expr depth)))))

```

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-spec-eval
  (check (eql (spec-eval '(+ 1 2)) 3))
  (check (eql (spec-eval '(let ((x 2)) (* x x))) 4))
  (check (eql (spec-eval '((lambda (a b) (- a b)) 10 3)) 7))
  (check (eql (spec-eval '(if nil 1 2)) 2))
  (check (null (spec-eval '(if nil 1))))
  (check (equal (spec-eval '(quote (a b))) '(a b)))
  (check (eq (spec-eval :k) :k))
  (check (eql (spec-eval 'x '((x . 9))) 9))
  ;; inner binding shadows; outer env untouched
  (check (eql (spec-eval '(let ((x 1)) (let ((x 2)) x)) nil) 2))
  (check (eql (spec-eval '(+ x (let ((x 10)) x)) '((x . 1))) 11))
  ;; LET evaluates all inits in the OUTER environment (parallel binding)
  (check (eql (spec-eval '(let ((x 1)) (let ((x 2) (y x)) y))) 1))
  ;; errors: unbound variable, unsupported operator, macro
  (check (handler-case (progn (spec-eval 'zzz) nil) (error () t)))
  (check (handler-case (progn (spec-eval '(when t 1)) nil) (error () t)))
  (check (handler-case (progn (spec-eval '(setq x 1) '((x . 0))) nil) (error () t))))

(deftest test-spec-eval-against-eval
  ;; The specification agrees with the real evaluator on 400 random closed forms, including
  ;; the cases that raise errors (MAX of a keyword, and so on): same value, or both error.
  (let ((*property-trials* 400) (compared 0) (errors 0))
    (check (for-all ((form (gen-closed-form 4)))
             (let ((mine (safe-eval-outcome (lambda () (spec-eval form))))
                   (real (safe-eval-outcome (lambda () (eval form)))))
               (incf compared)
               (when (eq (first real) :error) (incf errors))
               (equal mine real))))
    (check (= compared 400))
    ;; the generator must exercise both outcomes, or the comparison would be vacuous
    (check (> errors 5))
    (check (> (- compared errors) 100))))
```

SBCL's `eval` compiles the form and warns at compile time about the ones that cannot work, so `safe-eval-outcome` (defined with the rules above) muffles those expected warnings. On the fixed seed, 44 of the 400 random forms raise an error (a keyword reaching arithmetic is the only source), and the other 356 compute integers; the test requires both outcomes to occur, so the comparison cannot be vacuous.

## 12.9 A REPL in twenty lines

The read-eval-print loop is the evaluator with a *reader in front and a printer behind*, plus nine variables the standard promises it maintains. `repl-session` takes the input as a list of strings instead of a terminal, so it can be tested. It rebinds the history variables with `let`, which is legal (they are standardized special variables, so the binding is dynamic) and keeps the session from disturbing the caller's.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun repl-session (inputs &key (package (find-package :cs)))
  "Run INPUTS (strings) through a REPL we wrote ourselves. Returns one entry per input:
a string of the printed values, or (:error TYPE) when evaluation signals an error. The
history variables are rebound, so the session cannot disturb the caller's."
  (let ((* nil) (** nil) (*** nil) (+ nil) (++ nil) (+++ nil) (/ nil) (// nil) (/// nil)
        (*package* package))
    (loop for text in inputs
          collect (handler-case
                      (let* ((form (read-from-string text))
                             (values (multiple-value-list (eval form))))
                        (setf +++ ++  ++ +  + form
                              /// //  // /  / values
                              *** **  ** *  * (first values))
                        (format nil "~{~S~^ ~}" values))
                    (error (condition) (list :error (type-of condition)))))))
```

Three details are easy to get wrong, and the tests pin each of them. `+` holds the previous *form* and is updated **after** evaluation, so a form that mentions `+` sees the form before it, never itself. `/` holds a *list* of all the values, and `*` only the first, so after `(values)` the value of `*` is `nil` and the value of `/` is the empty list. An error leaves the history untouched.

The strongest test available is to run the same script through the REPL of the running SBCL and compare. The helper below starts a fresh SBCL process (`sb-ext:*runtime-pathname*` and `sb-ext:*core-pathname*` are **SBCL-specific**) and feeds it the script on standard input; the parser then splits what the real REPL printed.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun parse-real-repl-output (output)
  "Split the text a real REPL printed into one string per input form (the values of one form
joined by a space). Every prompt \"* \" starts a new entry, including a prompt printed
directly after another one, which is what a form returning no values leaves behind. The
last prompt, printed when the input ends, belongs to no form and is dropped. Valid for
scripts that print nothing themselves and whose values do not begin with \"* \"."
  (let ((entries '()) (current '()) (open nil))
    (with-input-from-string (in output)
      (loop for line = (read-line in nil nil)
            while line
            do (loop while (and (>= (length line) 2) (string= "* " line :end2 2))
                     do (when open (push (nreverse current) entries))
                        (setf open t current '() line (subseq line 2)))
               (when (and open (plusp (length line)))
                 (push line current))))
    (when open (push (nreverse current) entries))
    (mapcar (lambda (lines) (format nil "~{~A~^ ~}" lines))
            (butlast (nreverse entries)))))

(defun run-in-real-repl (inputs)
  "SBCL-SPECIFIC: feed INPUTS to a fresh SBCL process's own REPL and return its output."
  (with-output-to-string (out)
    (sb-ext:run-program sb-ext:*runtime-pathname*
                        (list "--core" (namestring sb-ext:*core-pathname*)
                              "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger")
                        :input (make-string-input-stream
                                (format nil "~{~A~%~}" inputs))
                        :output out :error nil :wait t)))
```

One parsing subtlety was found by running it: a form that returns no values prints nothing, so the *next* prompt follows on the same line (`* * (NIL NIL)`), and the parser has to treat every prompt as starting a new entry.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-repl-history-variables
  (check (equal (repl-session '("(+ 1 2)" "*" "(list * **)" "(values 1 2)" "/"))
                '("3" "3" "(3 3)" "1 2" "(1 2)")))
  ;; + holds the PREVIOUS FORM: it is updated after the evaluation, not before
  (check (equal (repl-session '("(+ 1 2)" "+" "(list + ++)"))
                '("3" "(+ 1 2)" "(+ (+ 1 2))")))
  ;; three levels of history, shifting by one each time
  (check (equal (repl-session '("10" "20" "30" "(list * ** ***)"))
                '("10" "20" "30" "(30 20 10)")))
  ;; an error does not disturb the history
  (check (equal (repl-session '("5" "(car 1)" "*"))
                (list "5" (list :error 'type-error) "5")))
  ;; a form returning no values leaves * as NIL and / as the empty list
  (check (equal (repl-session '("5" "(values)" "(list * /)"))
                '("5" "" "(NIL NIL)")))
  ;; the session leaves the caller's variables alone
  (let ((before (list * ** +)))
    (repl-session '("1" "2" "3"))
    (check (equal before (list * ** +)))))

(deftest test-repl-against-the-real-repl
  ;; The strongest check available: the same script through SBCL's own REPL.
  (let ((script '("(+ 1 2)" "*" "(list + ++ * **)" "(values 1 2)" "/" "(list // /// *)"
                  ":keyword" "(* 6 7)" "(list *** ** *)" "(length '(a b c))"
                  "(values)" "(list * /)" "(floor 7 2)" "(list * /)")))
    (check (equal (repl-session script) (parse-real-repl-output (run-in-real-repl script))))))
```

The oracle script covers history shifting, multiple values, `(values)`, and a form that reads all nine variables. It does *not* cover errors (the real REPL would enter the debugger, which `--disable-debugger` turns into process exit), so error behavior is tested only against our own specification.

## 12.10 Scratch packages and the anatomy of a symbol

Every package experiment in this chapter creates a package, and a failed test must not leave one behind. That is a scope with guaranteed cleanup around a body the caller supplies, with a name the caller chooses: the shape of `with-open-file`, and the one construct in this chapter that earns a macro (§12.19).

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defvar *scratch-package-counter* 0)

(defun make-scratch-package (&key use)
  "A fresh package with a name no existing package has. USE defaults to nothing."
  (loop for name = (format nil "CS-SCRATCH-~D" (incf *scratch-package-counter*))
        unless (find-package name)
          return (make-package name :use use)))

(defmacro with-scratch-package ((variable &key use) &body body)
  "Bind VARIABLE to a fresh, empty package for the extent of BODY, and delete it afterwards,
however control leaves (return, throw, error)."
  `(let ((,variable (make-scratch-package :use ,use)))
     (unwind-protect (progn ,@body)
       (delete-package ,variable))))
```

The tests cover every way control can leave the body, the *evaluation* of the `:use` form (once, and before the body), that no package leaks, that the name never collides with an existing package, and that a user variable named like the macro's internals is not captured.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-with-scratch-package
  (let ((before (sort (mapcar #'package-name (list-all-packages)) #'string<)))
    ;; normal exit: the body's value is returned, and the package is gone afterwards
    (let ((remembered nil))
      (check (eql (with-scratch-package (p) (setf remembered p) (intern "X" p) 7) 7))
      (check (null (package-name remembered))))
    ;; error exit
    (let ((remembered nil))
      (check (handler-case (with-scratch-package (p) (setf remembered p) (error "boom"))
               (error () t)))
      (check (null (package-name remembered))))
    ;; non-local exits: return-from and throw
    (let ((remembered nil))
      (block escape
        (with-scratch-package (p) (setf remembered p) (return-from escape nil)))
      (check (null (package-name remembered))))
    (let ((remembered nil))
      (catch 'out (with-scratch-package (p) (setf remembered p) (throw 'out nil)))
      (check (null (package-name remembered))))
    ;; the body may already have deleted the package itself
    (check (eq (with-scratch-package (p) (delete-package p) :done) :done))
    ;; nesting: names differ, and the inner package goes first
    (with-scratch-package (outer)
      (with-scratch-package (inner :use (list outer))
        (check (not (string= (package-name outer) (package-name inner))))
        (check (member outer (package-use-list inner)))))
    ;; no package leaked by any of the above
    (check (equal before (sort (mapcar #'package-name (list-all-packages)) #'string<))))
  ;; the :USE form is evaluated exactly once, and before the body
  (let ((count 0) (order '()))
    (with-scratch-package (p :use (progn (incf count) (push :use order) nil))
      (push :body order))
    (check (= count 1))
    (check (equal (reverse order) '(:use :body))))
  ;; no capture: a user variable named like the macro's internals is untouched
  (let ((*scratch-package-counter* *scratch-package-counter*) (counter 5) (variable 6))
    (with-scratch-package (p)
      (check (and (= counter 5) (= variable 6) (packagep p))))
    (check (= counter 5)))
  ;; the scratch name never collides with an existing package
  (let ((squatter (make-package (format nil "CS-SCRATCH-~D" (1+ *scratch-package-counter*))
                                :use nil)))
    (unwind-protect
         (with-scratch-package (p)
           (check (not (eq p squatter))))
      (delete-package squatter))))
```

A symbol carries five things. `symbol-anatomy` reports them, and the test shows that the three cells are independent: the same symbol is a variable, a function, and a property list holder at once, and `makunbound` does not touch the function. That independence *is* the Lisp-2 design: `(list list)` calls the function `list` on the value of the variable `list`.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun symbol-anatomy (symbol)
  "The five things a symbol carries, as a plist."
  (list :name (symbol-name symbol)
        :package (let ((p (symbol-package symbol))) (and p (package-name p)))
        :value (if (boundp symbol) (list (symbol-value symbol)) :unbound)
        :function (if (fboundp symbol) :bound :unbound)
        :plist (copy-list (symbol-plist symbol))))
```

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-symbols-have-five-cells
  (with-scratch-package (p)
    (let ((s (intern "WIDGET" p)))
      (check (equal (symbol-anatomy s)
                    (list :name "WIDGET" :package (package-name p) :value :unbound
                          :function :unbound :plist '())))
      ;; the cells are independent: a value alone leaves the function cell empty
      (setf (symbol-value s) 42)
      (check (equal (getf (symbol-anatomy s) :function) :unbound))
      (check (equal (getf (symbol-anatomy s) :value) '(42)))
      (setf (symbol-function s) (lambda (x) (* 2 x))
            (get s 'color) :red)
      (check (equal (symbol-anatomy s)
                    (list :name "WIDGET" :package (package-name p) :value '(42)
                          :function :bound :plist '(color :red))))
      ;; Lisp-2: the SAME symbol is a variable AND a function, independently
      (check (eql (symbol-value s) 42))
      (check (eql (funcall s 21) 42))
      (check (eql (eval `(,s ,s)) 84))
      ;; the cells are independent
      (makunbound s)
      (check (not (boundp s)))
      (check (fboundp s))
      (fmakunbound s)
      (check (not (fboundp s)))
      (check (eq (get s 'color) :red))
      (remprop s 'color)
      (check (null (symbol-plist s)))))
  ;; the name is immutable text, the package is a back pointer
  (let ((list '(1 2 3)))
    (check (equal (list list) '((1 2 3)))))   ; variable LIST and function LIST in one form
  (check (eq (symbol-package :foo) (find-package :keyword)))
  (check (null (symbol-package (make-symbol "FOO"))))
  (check (null (symbol-package (gensym))))
  (check (string= (symbol-name 'cs::abc) "ABC"))
  (check (eq (symbol-value :foo) :foo))
  (check (handler-case (progn (set (read-from-string ":foo") 1) nil) (error () t)))
  (check (eq (symbol-value nil) nil))
  (check (eq (symbol-value t) t)))

(deftest test-symbol-identity
  (with-scratch-package (p)
    (check (eq (intern "A" p) (intern "A" p)))
    (check (not (eq (intern "A" p) (intern "a" p))))      ; case matters in names
    (check (not (eq (make-symbol "A") (make-symbol "A"))))
    (check (not (eq (gensym) (gensym))))
    ;; a symbol interned in two different packages is two different symbols
    (with-scratch-package (q)
      (check (not (eq (intern "A" p) (intern "A" q)))))
    ;; the reader upcases, so these are the same symbol; |a| is a different one
    (let ((*package* p))
      (check (eq (read-from-string "foo") (read-from-string "FOO")))
      (check (not (eq (read-from-string "foo") (read-from-string "|foo|"))))
      (check (string= (symbol-name (read-from-string "|foo|")) "foo")))))
```

Three identity facts follow. Names are case-sensitive, and the *reader* upcases unless bars protect the text (`|foo|` is a different symbol from `FOO`). `make-symbol` and `gensym` produce symbols with *no* package, never `eq` to anything else; Chapter 11 showed that they do not survive a print/read round trip, and Chapter 17 uses them to avoid variable capture. And the keywords evaluate to themselves because they live in `KEYWORD`, and assigning to one is an error.

## 12.11 Packages: every operation, demonstrated

Each operation is shown in a scratch package, with its effect on `find-symbol`'s two values. `symbol-status` extracts the second value: `:internal`, `:external`, `:inherited`, or `nil`.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun symbol-status (name package)
  "How NAME is accessible in PACKAGE: :INTERNAL, :EXTERNAL, :INHERITED, or NIL."
  (nth-value 1 (find-symbol name package)))
(deftest test-intern-and-find-symbol
  (with-scratch-package (p)
    ;; before: nothing
    (check (equal (multiple-value-list (find-symbol "X" p)) '(nil nil)))
    ;; INTERN creates and reports NIL for "was new", then :INTERNAL afterwards
    (multiple-value-bind (symbol status) (intern "X" p)
      (check (null status))
      (check (eq (symbol-package symbol) p))
      (check (eq (symbol-status "X" p) :internal))
      (multiple-value-bind (again status-again) (intern "X" p)
        (check (eq again symbol))
        (check (eq status-again :internal))))
    ;; EXPORT changes the status
    (export (find-symbol "X" p) p)
    (check (eq (symbol-status "X" p) :external))
    (unexport (find-symbol "X" p) p)
    (check (eq (symbol-status "X" p) :internal)))
  ;; from CS, CAR is inherited from COMMON-LISP; a keyword is external in KEYWORD
  (check (eq (symbol-status "CAR" :cs) :inherited))
  (check (eq (symbol-status "CAR" :common-lisp) :external))
  ;; the READER interns: a keyword nobody has written yet appears when it is first read
  (check (eq (symbol-status "CH12-NEVER-READ" :keyword) nil))
  (read-from-string ":ch12-never-read")
  (check (eq (symbol-status "CH12-NEVER-READ" :keyword) :external))
  (unintern (find-symbol "CH12-NEVER-READ" :keyword) :keyword)
  (intern "CH12-KEYWORD-STATUS" :keyword)
  (check (eq (symbol-status "CH12-KEYWORD-STATUS" :keyword) :external))
  (unintern (find-symbol "CH12-KEYWORD-STATUS" :keyword) :keyword))
```

Notice that the *reader* is an interning operation: reading `:ch12-never-read` creates the keyword. That is why Chapter 11's untrusted reader had to forbid colons.

`use-package` makes the exported symbols of another package inherited; `import` makes any one symbol accessible without changing its home. Both are tested, including that inheritance is *not* a copy (the symbol is the same object):

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-use-import-export
  (with-scratch-package (a)
    (with-scratch-package (b)
      (let ((x (intern "X" a)) (y (intern "Y" a)))
        (export x a)
        ;; B does not see X until it uses A, and then only the exported one, as :inherited
        (check (null (find-symbol "X" b)))
        (use-package a b)
        (check (eq (find-symbol "X" b) x))
        (check (eq (symbol-status "X" b) :inherited))
        (check (null (find-symbol "Y" b)))              ; Y is internal to A
        (check (equal (package-use-list b) (list a)))
        (check (equal (package-used-by-list a) (list b)))
        (unuse-package a b)
        (check (null (find-symbol "X" b)))
        ;; IMPORT makes any symbol accessible, as INTERNAL; the home package does not change
        (import y b)
        (check (eq (find-symbol "Y" b) y))
        (check (eq (symbol-status "Y" b) :internal))
        (check (eq (symbol-package y) a))))))
```

A **name conflict** arises when two different symbols with one name would both be accessible. The standard says it is an error to cause one (with `use-package`, `import`, or `export`), and SBCL signals a `package-error` and changes nothing; the test shows that the failed `use-package` leaves the use list empty. The two resolutions: `shadow` (keep your own symbol, or create a fresh one) and `shadowing-import` (take the other package's symbol, which *displaces* yours: the old symbol becomes homeless).

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-name-conflicts-and-shadowing
  (with-scratch-package (a)
    (with-scratch-package (b)
      (export (intern "X" a) a)
      (let ((own (intern "X" b)))
        ;; B already has its own X: using A would make two different X accessible
        (check (handler-case (progn (use-package a b) nil) (package-error () t)))
        (check (null (package-use-list b)))            ; the failed USE-PACKAGE changed nothing
        (check (eq (find-symbol "X" b) own))
        ;; The documented resolutions: shadow (keep B's), or shadowing-import (take A's)
        (shadow "X" b)
        (check (eq (find-symbol "X" b) own))
        (check (member own (package-shadowing-symbols b)))
        (use-package a b)
        (check (eq (find-symbol "X" b) own))
        (check (not (eq (find-symbol "X" b) (find-symbol "X" a))))
        (shadowing-import (find-symbol "X" a) b)
        (check (eq (find-symbol "X" b) (find-symbol "X" a)))
        ;; the displaced symbol is no longer accessible in B
        (check (null (symbol-package own)))))))

(deftest test-shadow-creates-a-fresh-symbol-when-needed
  (with-scratch-package (b :use (list (find-package :common-lisp)))
    ;; CAR is inherited; SHADOW gives B its own CAR, a different symbol
    (check (eq (find-symbol "CAR" b) 'car))
    (shadow "CAR" b)
    (check (not (eq (find-symbol "CAR" b) 'car)))
    (check (eq (symbol-status "CAR" b) :internal))
    (check (eq (symbol-package (find-symbol "CAR" b)) b))
    ;; and the shadowing symbol is NOT the function CL:CAR
    (check (not (fboundp (find-symbol "CAR" b))))))
```

The second test shows what `shadow` does when the name is only *inherited*: it creates a **new** symbol in your package, which is not the function `cl:car`. This is how a package defines its own `first` without disturbing the standard one, and why such a symbol is `fboundp` only after you define it.

`unintern` removes a symbol from a package: the symbol object survives, but loses its home if that package was it. Deleting a package removes its name.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-unintern-and-deletion
  (with-scratch-package (p)
    (let ((s (intern "GONE" p)))
      (check (unintern s p))
      (check (null (find-symbol "GONE" p)))
      (check (null (symbol-package s)))               ; the symbol survives, homeless
      (check (not (unintern s p)))))                  ; second time: nothing to remove
  (let ((name nil))
    (with-scratch-package (p)
      (setf name (package-name p))
      (check (find-package name)))
    (check (null (find-package name)))))
```

The printer chooses the shortest text the reader would read back to the same symbol *in the current package*: unqualified if accessible, `p:name` if external in `p`, `p::name` if only internal, `#:name` if homeless. Printing is therefore a function of `*package*` as well as of the symbol (a *new* finding about the round trip of Chapter 11, tested here). One more fact surfaced while writing: `*print-readably*`, which `with-standard-io-syntax` turns on, **overrides** `*print-gensym*`, so the gensym prefix `#:` cannot be switched off without also switching off readability.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-printing-depends-on-the-current-package
  (with-scratch-package (a)
    (with-scratch-package (b)
      (let ((internal (intern "HIDDEN" a))
            (external (intern "SHOWN" a)))
        (export external a)
        (with-standard-io-syntax
          (let ((*package* a))
            (check (string= (prin1-to-string internal) "HIDDEN"))
            (check (string= (prin1-to-string external) "SHOWN")))
          (let ((*package* b))
            (check (string= (prin1-to-string internal)
                            (format nil "~A::HIDDEN" (package-name a))))
            (check (string= (prin1-to-string external)
                            (format nil "~A:SHOWN" (package-name a)))))
          (check (string= (prin1-to-string :key) ":KEY"))
          (check (string= (prin1-to-string (make-symbol "G")) "#:G"))
          ;; *PRINT-READABLY* (true under standard syntax) overrides *PRINT-GENSYM*:
          (let ((*print-gensym* nil))
            (check (string= (prin1-to-string (make-symbol "G")) "#:G")))
          (let ((*print-gensym* nil) (*print-readably* nil))
            (check (string= (prin1-to-string (make-symbol "G")) "G"))))))))
```

**Package locks (implementation-specific).** The standard makes it *undefined* to add symbols to `COMMON-LISP` or to redefine its functions. SBCL turns that into a `package-error` (its subtype `package-locked-error`), which is why this book names its own `with-gensyms` and never `when`:

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-package-lock-is-implementation-specific
  ;; SBCL: COMMON-LISP is locked. Interning a NEW symbol there is a PACKAGE-ERROR.
  ;; (The standard says the consequences are undefined; this is what SBCL does.)
  (check (handler-case (progn (intern "CS-CH12-NEW-SYMBOL" :common-lisp) nil)
           (package-error () t)))
  (check (null (find-symbol "CS-CH12-NEW-SYMBOL" :common-lisp)))
  ;; Redefining a standard function is refused as well:
  (check (handler-case (progn (eval '(defun car (x) x)) nil) (error () t)))
  (check (equal (car '(1 2)) 1)))
```

`defpackage` is a macro that expands into package operations (create or update, then `shadow`, `use`, `import-from`, `export`...), done at *all three times* (compile, load, execute) so that later forms in the same file can be read in the package. The test builds one with every kind of option and checks each resulting status, including that `:export` *creates* a symbol even when nothing defines it, which is the typo hazard §12.13 checks for.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-defpackage
  (let ((name "CS-CH12-DEFPACKAGE-DEMO"))
    (when (find-package name) (delete-package name))
    (unwind-protect
         (progn
           (eval `(defpackage ,name
                    (:use :common-lisp)
                    (:export "PUBLIC-ONE" "PUBLIC-TWO")
                    (:shadow "FIRST")
                    (:import-from :cs "FOR-ALL")))
           (let ((package (find-package name)))
             (check (eq (symbol-status "PUBLIC-ONE" package) :external))
             (check (eq (symbol-status "PUBLIC-TWO" package) :external))
             (check (eq (symbol-status "FIRST" package) :internal))
             (check (not (eq (find-symbol "FIRST" package) 'first)))
             (check (eq (find-symbol "FOR-ALL" package) 'for-all))
             (check (eq (symbol-status "FOR-ALL" package) :internal))
             (check (eq (symbol-status "CAR" package) :inherited))
             ;; DEFPACKAGE creates the exported symbols even though nothing defines them
             (check (equal (sort (mapcar #'symbol-name
                                         (let ((names '()))
                                           (do-external-symbols (s package names) (push s names))))
                                 #'string<)
                           '("PUBLIC-ONE" "PUBLIC-TWO")))))
      (when (find-package name) (delete-package name)))))
```

Finally, `*package*` has a dynamic scope that matters for files: `load` and `compile-file` bind it (and `*readtable*`), so an `in-package` at the top of a file does not leak into the session that loaded it. The test writes a file and loads it. The expansion of `in-package` is an `eval-when` of all three situations, as the standard specifies; the exact printed shape is SBCL's.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-load-rebinds-package
  ;; LOAD binds *PACKAGE* (and *READTABLE*), so an IN-PACKAGE inside a file does not leak.
  (let ((file (format nil "/tmp/cs-ch12-load-~D.lisp" (random 1000000 (make-random-state t))))
        (name "CS-CH12-LOAD-DEMO"))
    (when (find-package name) (delete-package name))
    (make-package name :use '(:common-lisp))
    (unwind-protect
         (progn
           (with-open-file (out file :direction :output :if-exists :supersede)
             (format out "(in-package ~S)~%(defparameter cl-user::*ch12-seen-package* *package*)~%"
                     name))
           (let ((before *package*))
             (load file)
             (check (eq *package* before))
             (check (string= (package-name (symbol-value 'cl-user::*ch12-seen-package*)) name))))
      (ignore-errors (delete-file file))
      (makunbound 'cl-user::*ch12-seen-package*)
      (delete-package name))))

(deftest test-in-package-is-evaluated-at-all-three-times
  ;; The standard says IN-PACKAGE is (EVAL-WHEN (:COMPILE-TOPLEVEL :LOAD-TOPLEVEL :EXECUTE) ...).
  ;; The printed shape of the expansion is SBCL's; the head and situations are the claim.
  (let ((expansion (macroexpand-1 '(in-package :cs))))
    (check (eq (first expansion) 'eval-when))
    (check (equal (second expansion) '(:compile-toplevel :load-toplevel :execute)))))
```

## 12.12 Property tests on random names

The scenarios above use hand-picked names. The properties below hold for *every* name, so they are tested on random names built from a deliberately hostile alphabet (a test checks that the generator really produces every length from 0 to 8 and every character): both cases, digits, whitespace, every delimiter, a colon, a bar, a backslash, a dot, and two non-ASCII letters. The empty name is included.

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defparameter *name-characters*
  (coerce (list #\A #\B #\z #\a #\0 #\1 #\- #\_ #\Space #\: #\| #\\ #\( #\) #\' #\" #\; #\. #\#
                #\, #\` #\Tab #\Newline (code-char 233) (code-char 955))
          'simple-string)
  "Characters that stress the printer: case, digits, whitespace, every delimiter, a colon,
a bar, a backslash, a dot, and two non-ASCII letters.")

(defun gen-symbol-name (&optional (max-length 8))
  (lambda (rng)
    (let ((name (make-string (random-below rng (1+ max-length)))))
      (dotimes (i (length name) name)
        (setf (char name i)
              (char *name-characters* (random-below rng (length *name-characters*))))))))

(defun read-symbol-in (text package)
  "Read TEXT under standard syntax with *PACKAGE* bound to PACKAGE; one form."
  (with-standard-io-syntax
    (let ((*package* package))
      (values (read-from-string text)))))

(defun print-symbol-in (symbol package)
  (with-standard-io-syntax
    (let ((*package* package))
      (prin1-to-string symbol))))
```

Chapter 11's round trip for symbols (property 4) is the one that connects the two chapters: whatever the name, printing a symbol under standard syntax in package `P` and reading it back in `P` returns the *identical* symbol, and the same holds when the symbol is printed from another package, where the printer must add a qualifier (property 5), and when it is inherited through `use-package` (property 6).

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(deftest test-package-properties-on-random-names
  (with-scratch-package (p)
    (with-scratch-package (q)
      (let ((*property-trials* 400))
        ;; 1. interning is idempotent, and the second call reports :INTERNAL
        (check (for-all ((name (gen-symbol-name)))
                 (let ((first (intern name p)))
                   (multiple-value-bind (again status) (intern name p)
                     (and (eq first again) (eq status :internal))))))
        ;; 2. FIND-SYMBOL agrees with INTERN, and the symbol keeps its exact name
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (and (eq symbol (find-symbol name p))
                        (string= (symbol-name symbol) name)
                        (eq (symbol-package symbol) p)))))
        ;; 3. the same name in two packages gives two symbols
        (check (for-all ((name (gen-symbol-name)))
                 (not (eq (intern name p) (intern name q)))))
        ;; 4. print then read finds the SAME symbol (Chapter 11's round trip, now for symbols)
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (eq symbol (read-symbol-in (print-symbol-in symbol p) p)))))
        ;; 5. ... also from another package, where the printer must qualify the name
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (eq symbol (read-symbol-in (print-symbol-in symbol q) q)))))
        ;; 5b. the text depends on the current package: unqualified at home, qualified elsewhere
        (check (for-all ((name (gen-symbol-name)))
                 (let ((symbol (intern name p)))
                   (string/= (print-symbol-in symbol p) (print-symbol-in symbol q)))))
        ;; 6. an external symbol, read back through a package that uses its home package.
        ;; A third, empty package R does the using, so no name can already be there.
        (with-scratch-package (r)
          (use-package p r)
          (check (for-all ((name (gen-symbol-name)))
                   (let ((symbol (intern name p)))
                     (export symbol p)
                     (and (eq symbol (find-symbol name r))
                          (eq (symbol-status name r) :inherited)
                          (eq symbol (read-symbol-in (print-symbol-in symbol r) r))))))
          (unuse-package p r))))))

(deftest test-the-name-generator
  ;; a property test is only as good as its generator: check that it covers what it claims
  (let ((rng (make-rng 99)) (lengths '()) (seen '()))
    (dotimes (i 2000)
      (let ((name (funcall (gen-symbol-name) rng)))
        (pushnew (length name) lengths)
        (loop for c across name do (pushnew c seen))))
    (check (equal (sort (copy-list lengths) #'<) '(0 1 2 3 4 5 6 7 8)))
    (check (every (lambda (c) (member c seen)) (coerce *name-characters* 'list)))))

(deftest test-reader-upcases-and-bars-preserve
  (with-scratch-package (p)
    (check (for-all ((name (gen-symbol-name 6)))
             ;; a token made of letters only reads as the UPCASED name
             (let ((letters (remove-if-not #'alpha-char-p (remove-if (lambda (c) (> (char-code c) 127)) name))))
               (or (zerop (length letters))
                   (string= (symbol-name (read-symbol-in letters p)) (string-upcase letters))))))
    ;; bars preserve the text exactly; the only characters needing a backslash inside are | and \
    (check (for-all ((name (gen-symbol-name 6)))
             (let ((escaped (with-output-to-string (out)
                              (write-char #\| out)
                              (loop for c across name
                                    do (when (find c "|\\") (write-char #\\ out))
                                       (write-char c out))
                              (write-char #\| out))))
               (string= (symbol-name (read-symbol-in escaped p)) name))))))
```

## 12.13 Checking the exports of a package

A misspelled name in `:export` is silently accepted by `defpackage`, which *creates* the symbol (§12.11). The typo surfaces much later as an undefined function in client code. `undefined-exports` finds such names: run it after loading a system. Its blind spot is stated in its docstring and tested: type names made with `deftype` and declaration identifiers cannot be detected portably, and the check run on `COMMON-LISP` itself lists them (lambda-list keywords such as `&rest`, qualities such as `speed`, declarations such as `ignore`, and pure type specifiers such as `boolean`).

```lisp
;;; [tested] lisp/ch12-evaluation.lisp
(defun defined-symbol-p (symbol)
  "Does SYMBOL name anything: a variable, a function or macro, or a class (which includes
structures and conditions)? DEFTYPE names and declaration identifiers cannot be detected
portably, so they are reported as undefined."
  (or (boundp symbol) (fboundp symbol) (and (find-class symbol nil) t)))

(defun undefined-exports (package)
  "The exported symbols of PACKAGE that name nothing. Run it AFTER the system is loaded:
a misspelled export is a typo that DEFPACKAGE accepts without complaint."
  (let ((missing '()))
    (do-external-symbols (symbol package (sort missing #'string< :key #'symbol-name))
      (unless (defined-symbol-p symbol)
        (push symbol missing)))))
(deftest test-undefined-exports
  (with-scratch-package (p)
    (let ((function-name (intern "GOOD-FUNCTION" p))
          (variable-name (intern "*GOOD-VARIABLE*" p))
          (class-name (intern "GOOD-CLASS" p))
          (typo (intern "GOOD-FUNCTON" p))
          (macro-name (intern "GOOD-MACRO" p)))
      (dolist (s (list function-name variable-name class-name typo macro-name))
        (export s p))
      (check (equal (undefined-exports p) (sort (list function-name variable-name class-name typo macro-name) #'string< :key #'symbol-name)))
      (setf (symbol-function function-name) #'identity)
      (setf (symbol-value variable-name) 1)
      (eval `(defclass ,class-name () ()))
      (eval `(defmacro ,macro-name () nil))
      (check (equal (undefined-exports p) (list typo)))))
  )

(deftest test-undefined-exports-limits
  ;; What the check CANNOT see: lambda-list keywords, declaration identifiers, optimization
  ;; qualities, and type names made by DEFTYPE or built in as pure type specifiers.
  (let ((missing (undefined-exports :common-lisp)))
    (check (every (lambda (name) (member name missing))
                  '(&rest &key optimize speed ignore declare boolean signed-byte keyword)))
    (check (notany (lambda (name) (member name missing)) '(car list *package* pi t nil integer)))))
```

## 12.14 Correctness

* **The rules.** `form-kind` asks the implementation and is tested on every rule, including the negative ones. `spec-eval` is an executable statement of the rules for its subset and is **compared with the real `eval` on 400 random closed forms** (356 values, 44 errors), plus targeted tests of shadowing, parallel `let`, and refusal of anything unimplemented. This is evidence, not a proof; the structural induction that `spec-eval` computes the same function as `eval` on this subset follows from the rules being identical case by case.
* **The REPL.** The history variables are tested against the specification we wrote *and* against the REPL of the running SBCL, on a ten-form script with multiple values and an empty value list.
* **Symbols and packages.** Every operation is demonstrated with its observable effects, in scratch packages that are verified not to leak. The random-name properties (idempotence, agreement of `find-symbol` with `intern`, distinctness across packages, print/read identity, inherited access) run 400 trials each.
* **What is not covered.** Local macros and symbol macros in `form-kind` (it works in the null environment); the full special-operator semantics (`spec-eval` implements five); error behavior of the real REPL; packages other than the ones created here (nicknames, `rename-package`, `do-all-symbols`); `readtable-case` other than `:upcase`; and every statement about implementations other than SBCL 2.2.9.

## 12.15 Complexity

| Operation | Cost |
|---|---|
| `find-symbol`, `intern` | O(length of the name) expected: hash of the name, then a lookup in the package and, for inheritance, in each used package |
| `use-package` | O(number of exported symbols), each checked for conflicts |
| `delete-package` | O(number of symbols present) |
| `spec-eval` | O(size of the form) for variables found at depth d: O(d) alist search per lookup |
| `undefined-exports` | O(number of exported symbols) |

These are the expected costs of the standard data structures (hash tables), stated and not measured; Chapter 16A-style measurement of the package system was not done.

## 12.16 Practical applications

Every library defines a package, and a name conflict is the most common load-time failure in a large system. The REPL's history variables are used constantly in interactive work (`*` to name the last result, `/` for all values). Understanding that `eval` has no lexical environment is what prevents the most common abuse of `eval`. Symbols as cheap, `eq`-comparable names underlie macros (Chapter 17), property lists, enumerations, and the symbol tables of the interpreters and compilers of Part XI.

## 12.17 Alternatives and comparisons

| Need | Tool | Note |
|---|---|---|
| run code built at run time | `eval` | no lexical environment; compiles on each call; a security boundary |
| the same, with local variables | build a lambda form with the values as constants (Exercise 6), or use a function and `funcall` | the local variable's *value* is copied, never shared |
| a name comparable in one instruction | symbol (`eq`) | interning cost paid once, at read time |
| names that must never collide | uninterned symbol (`gensym`) | no package, no printed identity |
| names grouped by library | package | namespaces by convention; locks vary by implementation |
| a name from outside the program | string, *not* `intern` | `intern` on untrusted input fills the package forever (Chapter 11) |
| a nickname for a package | `:local-nicknames` (SBCL and others) | **not** standard |

## 12.18 Common mistakes

* **Calling `eval` on a form that mentions local variables** (tested: unbound variable). Pass values in, or restructure.
* **Reading in the wrong package.** A symbol written in a file is interned by the reader in whichever package is current; save and send *qualified* names, or strings (Chapter 11).
* **`(intern "foo")`** creates a symbol named `foo` (lower case), which is **not** the symbol the reader gives for `foo` (tested in `test-symbol-identity`). Intern `"FOO"`, or use `string-upcase`.
* **Believing `import` moves a symbol.** The home package never changes (tested); the symbol is simply accessible in two places.
* **Resolving a conflict with `shadowing-import` without noticing what it displaces**: the old symbol is silently unaccessible, and any code that held it still has an object that no longer prints as you expect (tested: it becomes homeless).
* **Expecting `use-package` to be transitive.** It inherits only what the used package *exports* (Exercise 7).
* **Misspelling an `:export` name.** `defpackage` creates the symbol and nothing complains (tested; use `undefined-exports`).
* **Defining a symbol in `COMMON-LISP`** or redefining one of its functions: undefined by the standard, an error on SBCL (tested).
* **Printing a symbol and expecting the text to be the same everywhere.** It depends on `*package*` (tested). `*print-readably*` also overrides `*print-gensym*` (found while writing this chapter, and the first version of the test was wrong).
* **Testing in the wrong package** (the harness binds `*package*` to `CS`, Chapter 11).
* **Assuming `+` is updated before the form is evaluated.** It is not: a form that mentions `+` sees the previous one (tested against the real REPL).
* **A parser for REPL output that assumes one prompt per line.** A form with no values prints nothing, and the next prompt shares the line (found when the oracle test first ran).
* **Leaking packages from tests.** Every failing test that creates a package without `unwind-protect` leaves it for the next run; `with-scratch-package` and a test that lists `list-all-packages` before and after prevent it.
* **Reading too much into `fboundp` or `boundp` for exports.** Types, declarations, and lambda-list keywords are exported but neither bound nor fbound (tested on `COMMON-LISP`).

## 12.19 Macro Verdict

| Construct | Verdict |
|---|---|
| `form-kind`, `spec-eval`, `repl-session`, `parse-real-repl-output`, `run-in-real-repl`, `symbol-anatomy`, `symbol-status`, `undefined-exports`, `make-scratch-package`, the generators | **Functions.** |
| `with-scratch-package` | **Macro earns its keep.** It binds a variable the caller names, establishes a scope, and guarantees cleanup (`unwind-protect`) around the caller's body: the `with-open-file` shape, which a function could imitate only by making every caller write a `lambda`. The tests check the three obligations of such a macro: the variable is not captured, `:use` is evaluated once and in order, and cleanup happens on every exit. |
| a `define-package` macro that verifies the exports | **Not warranted, and wrong in principle.** The check has to run *after the system is loaded*, when definitions exist; a macro runs at *expansion* time, before them. `defpackage` already exists, so a function (`undefined-exports`) called by a test or a build step is both simpler and correct. |
| `defpackage` itself | **A standard macro whose expansion matters:** it works at compile, load, and execute time, which a function could not (§12.11). |

## 12.20 Exercises

1. **(Beginner)** Classify by hand, then check with `form-kind`: `(quote x)`, `'x`, `#'car`, `(lambda (x) x)`, `((lambda (x) x) 1)`, `"s"`, `(setf x 1)`, `(declare (ignore x))`.
2. **(Beginner)** Predict the output of `repl-session` for `("1" "2" "3" "(list + ++ +++)" "(list * ** ***)")`, then run it.
3. **(Intermediate)** Add `let*`, `and`, `or`, and `cond` to `spec-eval` *by rewriting them into forms it already understands*, and test the result against `eval` on examples. Which of them are macros in the language, and what does that say about the rewriting?
4. **(Intermediate)** Write `symbol-home-report`, which for a name lists every package in which `find-symbol` finds a symbol of that name, with its status. Test it on three scratch packages.
5. **(Intermediate)** Add a `:current t` option to `with-scratch-package` that also binds `*package*` to the new package for the body. Test that reading inside the body interns in the scratch package, and that `*package*` is restored afterwards.
6. **(Advanced)** Write `eval-with`, a macro taking a list of variable names and a form, which evaluates the form with `eval` while giving it the *current values* of those variables. Show that it passes copies, not shared variables.
7. **(Advanced)** Is package inheritance transitive? Predict, then test with three scratch packages A, B, C where B uses A and C uses B. Then make A's symbol visible in C. Also: can two packages use each other?
8. **(Advanced)** Add the variable `-` (the form being evaluated) to `repl-session`, and test it against the real REPL.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 12.21 Further reading

* *Common Lisp HyperSpec*, section 3.1 (Evaluation), chapter 11 (Packages), section 25.1.1 (the REPL variables), and the entries for `intern`, `find-symbol`, `use-package`, `shadow`, `defpackage`, and `in-package`: authoritative for every standard behavior stated here.
* Steele, *Common Lisp the Language*, 2nd edition, chapters 5 and 11.
* McCarthy, "Recursive functions of symbolic expressions and their computation by machine, Part I," *Communications of the ACM* 3(4), 1960: the original `eval`.
* Abelson and Sussman, *Structure and Interpretation of Computer Programs*, §4.1 (the metacircular evaluator).
* Pitman, "Special Forms in Lisp," 1980, on why the evaluation rules distinguish functions, macros, and special forms.
* *SBCL Manual*, the section on package locks, for the implementation-specific behavior tested in §12.11.

## 12.22 Chapter summary

* A form is evaluated by one of a handful of rules: self-evaluating atoms, variables, special operators, macros (rewritten, then evaluated), and function calls (arguments left to right). The standard defines exactly 25 special operators, and everything else familiar is a macro or a function.
* `eval` has no lexical environment, so it cannot see a `let` variable; a special declaration makes the variable visible.
* The rules fit in a thirty-line evaluator, tested against the real `eval`; the REPL is that evaluator with a reader in front, a printer behind, and nine history variables, tested against the REPL of the running implementation.
* A symbol has a name, a home package, a value cell, a function cell, and a property list, all independent; that independence is Lisp-2.
* A package maps names to symbols and inherits the exported symbols of the packages it uses; accessibility is internal, external, or inherited, and not transitive. Name conflicts are errors; `shadow` and `shadowing-import` resolve them.
* The printer chooses the text the reader would read back to the same symbol *in the current package*, so print then read is the identity on symbols, in every package, as the random-name properties show.
* A scope macro (`with-scratch-package`) is justified by cleanup and a caller-named variable; a macro to check exports is not, because the check must happen after loading.

---

# Chapter 13: Lists and Cons Cells

## 13.1 Learning objectives

* describe a list as a chain of cons cells, and distinguish **proper**, **dotted**, and **circular** lists by their structure;
* use `eq` on cells to *see* structure sharing, and predict which operations share, copy, or destroy cells;
* write a persistent update that shares the unchanged tail, and test that it never touches its input;
* explain exactly what `nconc`, `nreverse`, `delete`, and `sort` do to their arguments, and why the result must always be used;
* detect a cycle in constant space (Floyd's tortoise and hare), compute where it starts and how long it is, and prove the algorithm correct;
* choose between association lists and property lists, and predict shadowing;
* state what a cons costs in memory, and what garbage collection does with an unreachable one.

## 13.2 Motivation

The cons cell is the one data structure Lisp cannot do without: source code, lists, trees, association tables, and the environments of the evaluator of Chapter 12 are all built from it. Because a cell is an *object with identity*, two lists can share part of their structure, a function can destroy its argument, and a list can be its own tail. Those three facts explain a large share of the bugs that newcomers meet (a list that "changed by itself", a variable that lost elements, a loop that never ends), and each is easy to reproduce and easy to test once the model is clear.

## 13.3 Intuitive explanation

A **cons cell** is a pair of two pointers, the *car* and the *cdr*. A list is a cell whose cdr is another list, or `nil`:

```mermaid
flowchart LR
    L["(1 2 3)"] --> C1["cons"]
    C1 -- car --> A1["1"]
    C1 -- cdr --> C2["cons"]
    C2 -- car --> A2["2"]
    C2 -- cdr --> C3["cons"]
    C3 -- car --> A3["3"]
    C3 -- cdr --> N["nil"]
```

`(cons 0 old)` makes **one** new cell and points its cdr at `old`; nothing is copied. So `old` and the new list *share* every cell of `old`:

```mermaid
flowchart LR
    NEW["new = (0 1 2 3)"] --> N0["cons 0"]
    N0 -- cdr --> OLDC["cons 1"]
    OLD["old = (1 2 3)"] --> OLDC
    OLDC -- cdr --> R["cons 2 -> cons 3 -> nil"]
```

This is why prepending is cheap and why lists are *persistent*: the old list is still intact. It is also why a destructive operation on one list can change another.

## 13.4 Formal definition

A **cons cell** is a mutable pair `(car, cdr)` with identity (`eq`). The set of **S-expressions** over atoms A is the least set containing A and every cell whose car and cdr are S-expressions (Chapter 11); with sharing and cycles allowed, it is better described as a *directed graph* in which every cell node has out-degree two.

Starting from an object `x`, let `x₀ = x` and `x_{i+1} = cdr(x_i)` while `x_i` is a cell. Then:

* `x` is a **proper list** if the sequence ends at `nil`;
* a **dotted list** if it ends at an atom other than `nil` (including `x` itself being a non-`nil` atom: zero cells);
* a **circular list** if the sequence never ends, which happens exactly when some `x_i = x_j` with `i < j`.

For a circular list let **μ** be the least index of a cell that repeats, and **λ** the least positive j - i with `x_i = x_j` (the cycle length). A non-circular list has *n* cells, and we write μ = n, λ = 0.

## 13.5 Mathematical foundations

* **Identity versus equality.** `eq` is identity of the cell; `equal` is structural equality, which for two cells is equality of their cars and of their cdrs. `equal` **does not terminate on circular lists** (it walks forever): it is a total function only on acyclic structure. Everything in this chapter that must work on circular input (`list-shape`, `count-distinct-conses`) therefore remembers or compares *cells*, not contents.
* **Persistence.** If an operation never modifies a cell after creating it, every list ever built remains valid, and structure can be shared freely. The sharing is *safe exactly as long as nobody mutates a shared cell*, which is why destructive operations are the dangerous part of the language.
* **Floyd's cycle detection.** Run a *tortoise* one step at a time and a *hare* two steps at a time. If the list is not circular, the hare reaches an atom. If it is circular, both enter the cycle after μ steps, and then the hare gains one cell per step on the tortoise, so they meet. Proof of the meeting point: after *i* tortoise steps the hare has made 2*i*. Both are in the cycle once *i* ≥ μ, and they are at the same cell when 2*i* ≡ *i* (mod λ), that is when λ divides *i*. The first such *i* ≥ μ exists and is at most μ + λ, so the loop ends. At that meeting, the tortoise has made *i* = *k*λ steps, so its offset into the cycle is (*i* - μ) mod λ = (-μ) mod λ; moving **μ** more steps from there reaches offset 0, the **first cell of the cycle**. A pointer started at the head also reaches the first cell of the cycle after μ steps. So moving one pointer from the head and one from the meeting point, one step at a time, they meet exactly at the cycle's first cell, and the number of steps counted is μ. Walking once around from that cell counts λ.
* **Space.** Floyd uses two pointers and a counter: O(1) extra space. The obvious alternative, remembering every visited cell in a hash table, uses O(μ + λ).

## 13.6 How it works: pseudocode

```text
SHAPE(x):                                 -- Floyd; returns (shape, μ, λ)
    slow ← x;  fast ← x
    loop:
        repeat twice:
            if fast is a cell: fast ← cdr(fast)
            else:              return (proper or dotted by the atom, #cells, 0)
        slow ← cdr(slow)
        if slow = fast: break              -- both inside the cycle
    μ ← 0;  start ← x
    while start ≠ fast:                    -- walk from the head and from the meeting point
        start ← cdr(start);  fast ← cdr(fast);  μ ← μ + 1
    λ ← 1
    for p ← cdr(start);  p ≠ start;  p ← cdr(p):  λ ← λ + 1
    return (circular, μ, λ)

LIST-SET-NTH(list, n, v):                 -- persistent update
    if n = 0:  return cons(v, cdr(list))   -- the tail is shared
    return cons(car(list), LIST-SET-NTH(cdr(list), n - 1, v))

NREVERSE(list):                           -- in place: turn every cdr around
    previous ← nil
    while list is a cell:
        next ← cdr(list);  cdr(list) ← previous;  previous ← list;  list ← next
    return previous
```

## 13.7 Common Lisp implementation: shape detection

`list-conses` gives the cells of a list as a fresh list; it is the tool the later tests use to talk about *which cells* a result is made of. It is safe on dotted lists and **not** safe on circular ones, which is what `list-shape` is for.

`list-shape` is the pseudocode above. `list-shape-oracle` is the brute-force alternative (a hash table of visited cells) and exists only to test it. `make-shaped-list` builds exactly the structure we ask for, including the cell a cycle returns to.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(in-package :cs)
(defun list-conses (list)
  "The conses of LIST in order, as a fresh list. Stops at the first non-cons, so it is safe
on dotted lists and NOT safe on circular ones."
  (loop for tail = list then (cdr tail)
        while (consp tail)
        collect tail))

(defun non-circular-shape (object)
  (let ((count 0) (tail object))
    (loop while (consp tail) do (incf count) (setf tail (cdr tail)))
    (values (if (null tail) :proper :dotted) count 0)))

(defun list-shape (object)
  "Floyd's tortoise and hare. Returns (values SHAPE MU LAMBDA): SHAPE is :PROPER, :DOTTED or
:CIRCULAR; MU is the number of conses before the cycle starts (all of them when there is no
cycle); LAMBDA is the length of the cycle (0 when there is none). Constant extra space."
  (let ((slow object) (fast object))
    (loop
      (dotimes (i 2)
        (declare (ignorable i))
        (if (consp fast)
            (setf fast (cdr fast))
            (return-from list-shape (non-circular-shape object))))
      (setf slow (cdr slow))
      (when (eq slow fast) (return)))
    ;; SLOW and FAST are now both inside the cycle. Walking one from the start and the
    ;; other from the meeting point, one step at a time, they meet at the cycle's first cons.
    (let ((mu 0) (start object))
      (loop until (eq start fast)
            do (setf start (cdr start) fast (cdr fast))
               (incf mu))
      (let ((cycle-length 1))
        (loop for tail = (cdr start) then (cdr tail)
              until (eq tail start)
              do (incf cycle-length))
        (values :circular mu cycle-length)))))

(defun list-shape-oracle (object)
  "The same answer by brute force: remember every cons visited (linear space)."
  (let ((seen (make-hash-table :test 'eq)) (index 0) (x object))
    (loop
      (cond ((not (consp x))
             (return (values (if (null x) :proper :dotted) index 0)))
            ((gethash x seen)
             (return (values :circular (gethash x seen) (- index (gethash x seen)))))
            (t (setf (gethash x seen) index)
               (incf index)
               (setf x (cdr x)))))))

(defun make-shaped-list (n tail)
  "N fresh conses whose cars are 0..N-1. TAIL is NIL (proper), any atom (dotted), or
(:CYCLE K), which links the last cdr to the cons number K."
  (let ((cells (loop for i below n collect (cons i nil))))
    (loop for (cell next) on cells
          do (setf (cdr cell) next))
    (when cells
      (let ((last (car (last cells))))
        (cond ((and (consp tail) (eq (first tail) :cycle))
               (setf (cdr last) (nth (second tail) cells)))
              (t (setf (cdr last) tail)))))
    (if cells (first cells) tail)))

(defun gen-shaped-list ()
  (lambda (rng)
    (let ((n (random-below rng 9)))
      (make-shaped-list
       n
       (case (random-below rng 3)
         (0 nil)
         (1 :end)
         (t (if (zerop n) nil (list :cycle (random-below rng n)))))))))
```

The test compares `list-shape` with the oracle on 500 random structures: proper lists, dotted lists, and circular lists with the loop-back point chosen at random. It also requires that the generator reaches all three shapes, that more than twenty cycles start after the head (μ > 0), and that more than twenty are longer than one cell; a mutation run showed that without those two requirements a generator that always looped back to the first cell was not noticed.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(deftest test-list-shape
  (check (equal (multiple-value-list (list-shape nil)) '(:proper 0 0)))
  (check (equal (multiple-value-list (list-shape '(1 2 3))) '(:proper 3 0)))
  (check (equal (multiple-value-list (list-shape '(1 2 . 3))) '(:dotted 2 0)))
  (check (equal (multiple-value-list (list-shape 5)) '(:dotted 0 0)))
  (let ((one (list 1)))
    (setf (cdr one) one)
    (check (equal (multiple-value-list (list-shape one)) '(:circular 0 1))))
  (let ((l (list 1 2 3 4 5)))
    (setf (cdr (last l)) (cdddr l))          ; the last cdr points back to the 4th cons
    (check (equal (multiple-value-list (list-shape l)) '(:circular 3 2))))
  (check (equal (multiple-value-list (list-shape (make-shaped-list 4 '(:cycle 0))))
                '(:circular 0 4))))

(deftest test-list-shape-against-the-oracle
  (let ((*property-trials* 500) (kinds '()) (deep-cycles 0) (long-cycles 0))
    (check (for-all ((x (gen-shaped-list)))
             (let ((mine (multiple-value-list (list-shape x)))
                   (reference (multiple-value-list (list-shape-oracle x))))
               (pushnew (first mine) kinds)
               (when (and (eq (first mine) :circular) (> (second mine) 0)) (incf deep-cycles))
               (when (and (eq (first mine) :circular) (> (third mine) 1)) (incf long-cycles))
               (equal mine reference))))
    ;; the generator must reach all three shapes, cycles that start AFTER the head (mu > 0),
    ;; and cycles longer than one cell, or the comparison would miss whole classes of error
    (check (= (length kinds) 3))
    (check (> deep-cycles 20))
    (check (> long-cycles 20))))
```

## 13.8 Structure sharing, shown with `eq`

`common-tail` finds the first tail two proper lists have in common, by aligning them from the end. `list-set-nth` is the persistent update of §13.6.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(defun common-tail (a b)
  "The first tail of proper list A that is EQ to a tail of proper list B, or NIL."
  (let ((la (length a)) (lb (length b)))
    (let ((a (nthcdr (max 0 (- la lb)) a))
          (b (nthcdr (max 0 (- lb la)) b)))
      ;; both lists now have the same length, so if they never become EQ they reach NIL
      ;; together, and A is then NIL: the answer is A in every case
      (loop until (or (eq a b) (null a))
            do (setf a (cdr a) b (cdr b)))
      a)))

(defun list-set-nth (list n value)
  "A NEW list equal to LIST with element N replaced by VALUE. LIST is not modified; the
cons cells after position N are SHARED with LIST, the ones up to N are fresh."
  (cond ((atom list) (error "Index out of range"))
        ((zerop n) (cons value (cdr list)))
        (t (cons (car list) (list-set-nth (cdr list) (1- n) value)))))
(defun random-int-list (rng &optional (max-length 8) (range 5))
  (loop repeat (random-below rng (1+ max-length))
        collect (random-below rng (1+ range))))
```

The tests establish, with `eq`, the facts that the standard guarantees: `cons` does not copy; `append` **copies every argument but the last and shares the last**; `copy-list` copies the spine but not the elements; `copy-tree` copies every cell. The persistent update is tested twice: on examples, and as a property on random lists against a model (an ordinary copy followed by `(setf (nth n copy) v)`), checking that the input is untouched, that the cells *after* position `n` are shared, and that the cells up to `n` are fresh.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(deftest test-structure-sharing
  ;; CONS never copies its arguments
  (let* ((old (list 2 3)) (new (cons 1 old)))
    (check (eq (cdr new) old))
    (check (equal new '(1 2 3))))
  ;; common-tail finds the shared part and ignores equal-but-separate structure
  (let* ((shared (list 3 4)) (a (cons 1 (cons 2 shared))) (b (cons 9 shared)))
    (check (eq (common-tail a b) shared))
    (check (null (common-tail (list 1 2) (list 1 2))))
    (check (eq (common-tail a a) a))
    (check (null (common-tail nil b))))
  ;; APPEND copies every list but the last, and SHARES the last
  (let* ((a (list 1 2)) (b (list 3 4)) (r (append a b)))
    (check (equal r '(1 2 3 4)))
    (check (eq (nthcdr 2 r) b))                      ; the last argument is shared
    (check (not (eq r a)))
    (check (not (eq (cdr r) (cdr a))))               ; the first argument is copied
    (check (equal a '(1 2))))
  ;; COPY-LIST copies the spine, not the elements; COPY-TREE copies every cons
  (let* ((inner (list 'x)) (l (list inner 2)))
    (check (eq (first (copy-list l)) inner))
    (check (not (eq (cdr (copy-list l)) (cdr l))))
    (check (not (eq (first (copy-tree l)) inner)))
    (check (equal (copy-tree l) l)))
  ;; a persistent update
  (let* ((old (list 1 2 3 4)) (new (list-set-nth old 1 :b)))
    (check (equal old '(1 2 3 4)))
    (check (equal new '(1 :b 3 4)))
    (check (eq (nthcdr 2 new) (nthcdr 2 old)))       ; the tail after the change is shared
    (check (not (eq (cdr new) (cdr old))))
    (check (not (eq new old))))
  (check (handler-case (progn (list-set-nth (list 1 2) 5 :x) nil) (error () t))))

(deftest test-persistent-update-property
  (check (for-all ((l (lambda (rng) (loop repeat (1+ (random-below rng 7)) collect (random-below rng 9))))
                   (n (gen-integer 0 6))
                   (v (gen-integer 10 19)))
           (or (>= n (length l))
               (let* ((before (copy-list l))
                      (new (list-set-nth l n v))
                      (model (let ((c (copy-list l))) (setf (nth n c) v) c)))
                 (and (equal new model)
                      (equal l before)                                   ; input untouched
                      (eq (nthcdr (1+ n) new) (nthcdr (1+ n) l))         ; tail shared
                      (loop for i from 0 to n                             ; prefix fresh
                            never (eq (nthcdr i new) (nthcdr i l)))))))))
```

## 13.9 Destructive operations

A destructive operation reuses the cells of its arguments instead of allocating new ones. The standard permits it to do so for `nconc`, `nreverse`, `delete`, `sort`, and a few others, and says that the *only* safe way to use them is to use the **returned value** and to treat the old variable as garbage. What actually happens to the old variable is implementation-specific; the tests record what SBCL does, and label each such expectation.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(deftest test-destructive-operations
  ;; NCONC links the LAST cdr of every list but the last: the arguments change
  (let* ((a (list 1 2)) (b (list 3)))
    (check (eq (nconc a b) a))
    (check (equal a '(1 2 3)))
    (check (eq (cddr a) b)))
  (check (null (nconc)))
  (check (equal (nconc nil (list 1) nil (list 2)) '(1 2)))
  ;; NCONC on a list and itself makes a circle
  (let ((l (list 1 2)))
    (nconc l l)
    (check (equal (multiple-value-list (list-shape l)) '(:circular 0 2))))
  ;; RPLACA and RPLACD return the cons, and modify it in place
  (let ((c (cons 1 2)))
    (check (eq (rplaca c :a) c))
    (check (eq (rplacd c :d) c))
    (check (equal c '(:a . :d))))
  ;; REMOVE never changes its argument; DELETE may
  (let* ((l (list 1 2 3)) (r (remove 2 l)))
    (check (equal l '(1 2 3)))
    (check (equal r '(1 3))))
  (let* ((l (list 1 2 3)) (r (delete 2 l)))
    (check (equal r '(1 3)))
    ;; SBCL (typical, not guaranteed by the standard): the old variable sees the splice
    (check (equal l '(1 3))))
  (let* ((l (list 1 2 3)) (r (delete 1 l)))
    (check (equal r '(2 3)))
    ;; deleting the FIRST element: the result is the old tail, and L still looks complete.
    ;; This is why the idiom is (setf l (delete ... l)) and never a bare (delete ... l).
    (check (equal l '(1 2 3))))
  ;; NREVERSE: the result is the new head; the old variable now points to what was the first
  ;; cons, which is the LAST of the result (SBCL's behavior; the standard says nothing)
  (let* ((l (list 1 2 3)) (r (nreverse l)))
    (check (equal r '(3 2 1)))
    (check (equal l '(1)))
    (check (eq l (last r))))
  ;; SORT on a list returns the sorted list; the old variable is NOT the sorted list
  (let* ((l (list 3 1 2)) (r (sort l #'<)))
    (check (equal r '(1 2 3))))
  ;; the safe pattern: copy first
  (let* ((l (list 3 1 2)) (r (sort (copy-list l) #'<)))
    (check (equal l '(3 1 2)))
    (check (equal r '(1 2 3)))))
```

Three of those results are worth memorizing:

* `(delete 1 l)` when `1` is the first element returns the old tail, and **`l` still looks complete**; `(delete 2 l)` splices the cell out and `l` now misses the `2`. The same call can therefore appear to work or not depending on the data. The idiom that is always right is `(setf l (delete x l))`; Exercise 8 turns it into a macro.
* `nreverse` leaves the variable pointing at what was the *first* cell and is now the *last*, so using `l` afterwards sees `(1)`.
* `nconc` of a list with itself builds a circular list, which `list-shape` identifies as μ = 0, λ = 2.

The second test states a stronger fact about SBCL: `nreverse` and `delete` allocate **no new cells**; the result is made of the same cells, checked as a property on random lists.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(deftest test-destructive-operations-reuse-cells
  ;; NREVERSE and DELETE allocate no new conses on SBCL: the result is made of the same cells
  (check (for-all ((l (lambda (rng) (random-int-list rng 8 9))))
           (let* ((original (copy-list l))
                  (cells (list-conses original))
                  (result (nreverse original)))
             (and (equal result (reverse l))
                  (every (lambda (c) (member c cells :test #'eq)) (list-conses result))
                  (= (length cells) (length (list-conses result)))))))
  (check (for-all ((l (lambda (rng) (random-int-list rng 8 3))))
           (let* ((original (copy-list l))
                  (cells (list-conses original))
                  (result (delete 1 original)))
             (and (equal result (remove 1 l))
                  (every (lambda (c) (member c cells :test #'eq)) (list-conses result)))))))
```

**The literal-constant trap.** A quoted list in source code is a constant of the program, and modifying it is undefined. SBCL notices when it can: compiling `(setf (car l) :x)` where `l` is bound to a quoted list prints a warning (`Destructive function ... called on constant data`; this appeared while building Chapter 12's solutions, and the solution was rewritten). The tests in this chapter therefore build every list they mutate with `list` or `copy-list`.

## 13.10 Association lists and property lists

An **association list** is a list of pairs, searched from the front, so a newer pair *shadows* an older one without removing it. A **property list** is a flat list of alternating keys and values, and `getf` is its lookup.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(deftest test-association-and-property-lists
  ;; ACONS conses a pair on the FRONT, so a newer pair shadows an older one; the older one
  ;; is still there, and dropping the newer pair uncovers it
  (let ((a (acons :x 1 (acons :x 2 (acons :y 3 nil)))))
    (check (equal (assoc :x a) '(:x . 1)))
    (check (equal (assoc :x (cdr a)) '(:x . 2)))
    (check (equal (assoc :y a) '(:y . 3)))
    (check (null (assoc :z a)))
    (check (equal (rassoc 3 a) '(:y . 3)))
    (check (= (length a) 3)))
  ;; the default test is EQL: strings are not found, unless a :TEST says so
  ;; (the strings are built at run time: identical string LITERALS in one file may be merged
  ;; by COMPILE-FILE into a single object, which would make them EQL: see section 13.10)
  (check (null (assoc (copy-seq "a") (list (cons (copy-seq "a") 1)))))
  (check (equal (assoc (copy-seq "a") (list (cons (copy-seq "a") 1)) :test #'string=) '("a" . 1)))
  ;; COPY-ALIST copies the pairs too, so changing a pair in the copy leaves the original alone
  (let* ((a (list (cons :k 1))) (c (copy-alist a)))
    (setf (cdr (first c)) 99)
    (check (equal a '((:k . 1))))
    (check (equal c '((:k . 99)))))
  ;; a plist is a flat list of alternating keys and values
  (let ((p (list :a 1 :b 2)))
    (check (eql (getf p :b) 2))
    (check (eq (getf p :z :missing) :missing))
    (setf (getf p :c) 3)                     ; a NEW key goes on the FRONT
    (check (equal p '(:c 3 :a 1 :b 2)))
    (setf (getf p :a) 10)                    ; an existing key is changed in place
    (check (equal p '(:c 3 :a 10 :b 2)))
    (check (remf p :a))
    (check (equal p '(:c 3 :b 2)))
    (check (not (remf p :nothing))))
  ;; ASSOC skips NIL elements of an alist, but a plist cannot hold a NIL key safely:
  (check (equal (assoc :a (list nil (cons :a 1))) '(:a . 1))))
```

Two traps are tested. `assoc` compares with `eql`, so two *different string objects* with the same text do not match, and the `:test` argument is required. (This test failed under `compile-file` the first time: with the literal `"a"` written twice, SBCL's file compiler merged the two literals into one object, which *is* `eql` to itself, so `assoc` found it. The standard allows the file compiler to coalesce similar constants. A test of identity must build its strings at run time, which is what `copy-seq` does here; it passed under `load` and failed under `compile-file`, the only difference between the two modes.) And `(setf (getf p :new) v)` puts a new key at the **front** of the plist, while an existing key is changed in place.

## 13.11 Property tests against a model

The standard functions are tested against simple models of themselves on random lists of small integers (small so that duplicates occur): `append` against `concatenate`, `reverse` against an explicit loop, `remove` against a filtering loop, `ldiff`/`tailp`/`butlast`/`last` against `subseq`, and sorting for being a permutation, ordered, and **stable** (equal keys keep their input order). Every property also checks that the inputs were not modified.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(deftest test-list-functions-against-a-model
  (check (for-all ((a (lambda (rng) (random-int-list rng)))
                    (b (lambda (rng) (random-int-list rng))))
           (let ((a0 (copy-list a)) (b0 (copy-list b)))
             (and (equal (append a b) (concatenate 'list a b))
                  (equal (reverse a) (let ((out '())) (dolist (x a out) (push x out))))
                  (eq (nthcdr (length a) (append a b)) b)              ; the last is shared
                  (equal a a0) (equal b b0)                            ; inputs untouched
                  (= (length (append a b)) (+ (length a) (length b)))
                  (equal (reverse (reverse a)) a)
                  (equal (reverse (append a b)) (append (reverse b) (reverse a)))))))
  (check (for-all ((l (lambda (rng) (random-int-list rng 8 4)))
                    (k (gen-integer 0 9)))
           (let ((before (copy-list l)))
             (and (equal (remove k l) (loop for x in l unless (eql x k) collect x))
                  (equal l before)
                  (<= (length (remove k l)) (length l))
                  (not (member k (remove k l)))))))
  (check (for-all ((l (lambda (rng) (random-int-list rng)))
                    (k (gen-integer 0 9)))
           (let ((tail (nthcdr k l)))
             (and (tailp tail l)
                  (equal (ldiff l tail) (subseq l 0 (min k (length l))))
                  (equal (append (ldiff l tail) tail) l)
                  (or (null l) (equal (append (butlast l) (last l)) l))
                  (equal (length (last l 2)) (min 2 (length l)))))))
  ;; sorting: a permutation, in order, and stable
  (check (for-all ((l (lambda (rng) (random-int-list rng 10 6))))
           (let* ((pairs (loop for x in l for i from 0 collect (cons x i)))
                  (sorted (stable-sort (copy-list pairs) #'< :key #'car)))
             (and (equal (sort (copy-list (mapcar #'car pairs)) #'<) (mapcar #'car sorted))
                  (equal (sort (copy-list sorted) #'< :key #'cdr) pairs)     ; a permutation
                  (loop for (x y) on sorted
                        while y
                        always (or (< (car x) (car y))
                                   (and (= (car x) (car y)) (< (cdr x) (cdr y)))))))))
  ;; the copies: EQUAL but not EQ
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (or (null l)
               (let ((c (copy-list l)))
                 (and (equal c l) (not (eq c l))
                      (or (null (cdr l)) (not (eq (cdr c) (cdr l))))      ; (cdr of a 1-list is NIL)
                      (tree-equal c l)))))))
```

## 13.12 Memory: what a cons costs

A cell is two machine words. On 64-bit SBCL that is 16 bytes, which `bytes-per-cons` measures by consing a 200,000-element list and dividing the growth of the allocation counter (`sb-ext:get-bytes-consed`, SBCL-specific). The measurement gave 15.93 bytes per cell (the counter is slightly coarse), so the test accepts 15 to 17.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(defvar *list-sink* nil)

(defun bytes-per-cons (&optional (n 200000))
  "SBCL-SPECIFIC: bytes allocated per cons, measured by consing a fresh N-element list.
The list is stored in *LIST-SINK* so the compiler cannot discard it."
  (let ((before (sb-ext:get-bytes-consed)))
    (setf *list-sink* (make-list n))
    (let ((after (sb-ext:get-bytes-consed)))
      (setf *list-sink* nil)
      (/ (- after before) n))))
(deftest test-a-cons-costs-two-words
  ;; two 8-byte words on a 64-bit SBCL: 16 bytes. The counter is slightly coarse (a
  ;; measurement of 200,000 conses gave 15.93), so the check allows 15 to 17; it is a
  ;; statement about SBCL on x86-64 only.
  (check (= (integer-length most-positive-fixnum) 62))       ; 64-bit words
  (let ((measured (bytes-per-cons)))
    (check (<= 15 measured 17))))
```

**Garbage collection (explanation, not tested).** A cell that no live variable, closure, or other reachable object points to can be reclaimed by the collector. Reachability is a property of the *graph*, which is why sharing matters: a long list stays alive as long as *any* reference to *any of its cells* exists, and holding a pointer to the last cell of a million-element list keeps only that cell alive, but holding the first keeps all of them. I did not write a test that observes collection directly: whether a particular object has been reclaimed at a given moment depends on the collector and on conservative stack scanning, and a test of it would be flaky.

## 13.13 Iterating over cells: `map-conses` and `do-conses`

`dolist` visits elements; `loop for x on l` visits cells, and so does `maplist`. `map-conses` is the function that visits cells and *refuses* a circular list instead of running forever (one constant-space pass first). `do-conses` is a thin macro on top of it that binds a variable the caller names and establishes a `nil` block, so `(return)` works.

```lisp
;;; [tested] lisp/ch13-lists.lisp
(defun map-conses (function list)
  "Call FUNCTION on each cons of LIST, in order. A dotted tail is ignored (as in LOOP ... ON);
a CIRCULAR list is refused with an error (checked first, in one pass of constant space)."
  (when (eq (list-shape list) :circular)
    (error "MAP-CONSES: the list is circular"))
  (loop for tail = list then (cdr tail)
        while (consp tail)
        do (funcall function tail))
  nil)

(defmacro do-conses ((variable list &optional result) &body body)
  "Iterate VARIABLE over the conses of LIST (not the elements); (RETURN) exits early."
  `(block nil
     (map-conses (lambda (,variable) ,@body) ,list)
     ,result))
(deftest test-do-conses
  (let ((l (list 1 2 3)))
    (check (equal (let ((out '())) (do-conses (c l) (push (car c) out)) (nreverse out)) '(1 2 3)))
    ;; the variable is the CONS, so it can be modified in place
    (do-conses (c l) (setf (car c) (* 10 (car c))))
    (check (equal l '(10 20 30)))
    (check (equal (let ((out '())) (do-conses (c l) (push (length c) out)) (nreverse out)) '(3 2 1))))
  ;; result form, early return, dotted list, empty list
  (check (eq (do-conses (c (list 1) :done) (declare (ignorable c))) :done))
  (check (eql (do-conses (c (list 1 2 3)) (when (= (car c) 2) (return (car c)))) 2))
  (check (equal (let ((out '())) (do-conses (c '(1 2 . 3)) (push (car c) out)) out) '(2 1)))
  (check (null (let ((out '())) (do-conses (c nil) (push c out)) out)))
  ;; same visits as LOOP ... ON
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (equal (let ((out '())) (do-conses (c l) (push c out)) (nreverse out))
                  (loop for tail on l collect tail))))
  ;; a circular list is an error, not an endless loop
  (check (handler-case (progn (do-conses (c (make-shaped-list 3 '(:cycle 1)))
                                (declare (ignorable c)))
                              nil)
           (error () t)))
  ;; the list form is evaluated exactly once, and a user variable named like the internals is safe
  (let ((count 0) (tail 7))
    (do-conses (c (progn (incf count) (list 1 2))) (declare (ignorable c)))
    (check (= count 1))
    (check (= tail 7))))
```

## 13.14 Correctness

* **`list-shape`** is the algorithm of §13.5, whose proof is given there, and is compared with a brute-force oracle on 500 random structures covering all three shapes (the test asserts that all three occur). Specific cases (the empty list, an atom, a one-cell cycle, a cycle with a tail) are checked by hand-computed μ and λ.
* **Sharing and copying.** Every claim in §13.8 is a statement about `eq` of specific cells, tested on constructed examples; the persistent update is also a property over random lists and indices.
* **Destructive operations.** The guaranteed behavior (`nconc` links the last cdr; `append` shares its last argument; `remove` does not modify) is tested; SBCL's *unspecified* behavior (what `l` points to after `delete` or `nreverse`, that no new cells are allocated) is tested and labeled as SBCL's.
* **Models.** Each model test also checks that inputs are unchanged. The generators use small ranges so that duplicates, empty lists, and one-element lists all occur.
* **Not covered.** `equal` and `tree-equal` on shared structure of large size; `sort` on lists in implementations other than SBCL; vectors (Chapter 14 onward); weak pointers and finalizers; concurrent modification.

## 13.15 Complexity

| Operation | Time | Extra space |
|---|---|---|
| `cons`, `car`, `cdr`, `rplaca`, `rplacd` | O(1) | O(1) (a new cell for `cons`) |
| `length`, `last`, `nth n`, `nthcdr n` | O(n) | O(1) |
| `append a b` | O(length a) | O(length a) fresh cells; the last argument is shared |
| `nconc a b`, `nreverse` | O(length a), O(n) | O(1): no new cells |
| `reverse`, `copy-list`, `remove` | O(n) | O(n) |
| `list-set-nth l n v` | O(n) | O(n) fresh cells; the tail after n is shared |
| `list-shape` (Floyd) | O(μ + λ) | O(1) |
| `list-shape-oracle` | O(μ + λ) expected | O(μ + λ) |
| `assoc`, `member`, `getf` | O(n) | O(1) |
| `sort`, `stable-sort` on lists | O(n log n) | O(log n) to O(n), implementation-specific |

Random access is O(n), which is the central trade-off against vectors: lists give O(1) prepend, cheap sharing, and a natural recursive structure; vectors give O(1) access and compact storage.

## 13.16 Practical applications

Source code and macros (every form handed to a macro is a tree of cells); the environments of interpreters (Chapter 12's `spec-eval` extends an alist by consing); persistent data in functional programs (undo histories, version trees); queues and stacks; symbol tables and small maps; the argument lists of `apply`; and the cell structure inspected by every printer and reader.

## 13.17 Alternatives and comparisons

| Need | Tool | Note |
|---|---|---|
| a small ordered collection, prepend-heavy | list | O(1) cons; sharing |
| fast random access, fixed size | vector (`simple-vector`) | O(1) `aref`; no sharing |
| keyed lookup, small | alist or plist | O(n); shadowing by order |
| keyed lookup, large | hash table | O(1) expected; mutable; no sharing |
| persistent large maps | a tree (a later chapter) | O(log n) updates that share structure |
| a queue | two lists, or a list with a tail pointer | `nconc` on a queue is O(n) each time unless the tail is kept |
| a copy that must not share | `copy-list`, `copy-tree`, `copy-alist` | each copies a different amount |

## 13.18 Common mistakes

* **Ignoring the return value of a destructive function.** `(delete 1 l)` or `(sort l #'<)` without `setf` or a binding leaves `l` in a state nobody specified (tested for `delete` and `nreverse`).
* **Destroying a quoted constant.** Build with `list` or `copy-list` (the compiler warns when it can see it).
* **Using `sort` on data someone else holds.** It reuses the cells of its argument. Sort a copy (tested).
* **Using `equal` on a list that may be circular.** It never returns. Test with `list-shape` first.
* **`(assoc "key" alist)` with strings.** The default `eql` test fails for separately built strings (tested), and *sometimes appears to work* when two identical literals are merged by the file compiler (found when the test failed under `compile-file`); give `:test #'string=` or `#'equal`.
* **Expecting `copy-list` to copy the elements.** It copies the spine only (tested); `copy-tree` copies every cell.
* **Calling `nconc` or `append` in a loop to build a list,** which is O(n²) because each call walks the whole accumulated list. Push and `nreverse` once, or keep a pointer to the tail.
* **Treating a list as a random-access collection.** `(nth i l)` in a loop over *i* is O(n²).
* **Assuming `(cdr (last l))` is safe on a dotted or circular list,** and `length` on a circular list (an error or a hang).
* **Believing `delete` and `remove` are interchangeable.** They agree on the *value* (tested as a property) and differ on what happens to the argument (tested).
* **Using `nreverse`'s old variable afterwards.** In SBCL it points to the last cell, which looks like a one-element list (tested).
* **Comparing property lists with `assoc`, or alists with `getf`.** They are different structures with different lookups.

## 13.19 Macro Verdict

| Construct | Verdict |
|---|---|
| `list-conses`, `list-shape`, `list-shape-oracle`, `common-tail`, `list-set-nth`, `map-conses`, `bytes-per-cons`, `make-shaped-list`, the generators | **Functions.** |
| `do-conses` | **Marginal, a thin wrapper.** All the substance (the cell iteration, the refusal of a circular list) is in the function `map-conses`. The macro adds only a caller-named variable and a `nil` block so that `(return)` works, which is what `loop for tail on l` already gives you. Its one real advantage over `loop ... on` is the circularity check. It would earn its place in a library only if that check is wanted at many call sites; otherwise the function with a `lambda` is enough. |
| a macro for persistent update or for `delete` | **Not warranted** as a `defmacro`: `list-set-nth` is a function. The `deletef` of Exercise 8 is a `define-modify-macro` (Chapter 23 on places), which exists to evaluate a place's subforms exactly once. |

## 13.20 Exercises

1. **(Beginner)** Predict the printed form of `(cons 1 (cons 2 3))`, `(cons nil nil)`, `'(a . (b . (c . nil)))`, `(list 'a (list 'b))`, `(cdr '(a))`, `(cons (cons 1 2) 3)`, then check.
2. **(Beginner)** With `a = (list 1 2 3)`, decide which of `(cons 0 (cdr a))`, `(append a nil)`, `(append nil a)`, `(copy-list a)`, `(append (list 9) a)` share cells with `a`, and which cells; test your answers with `eq`.
3. **(Intermediate)** Write the persistent `list-insert-nth`, and a property test that it equals the obvious `subseq`/`append` model and shares the tail from the insertion point.
4. **(Intermediate)** Write `my-nreverse`, which reverses by turning every cdr around, and test that it returns the *same cells* in the opposite order.
5. **(Intermediate)** Write `count-distinct-conses` for a tree with shared and circular structure, and compare it with a count that ignores sharing.
6. **(Advanced)** Implement Brent's cycle detection and test it against `list-shape` on random structures. Which of the two would you use on a very long list, and why?
7. **(Advanced)** Write a destructive stable merge sort on lists that reuses the cells, and test it against `stable-sort` on copies and for cell reuse.
8. **(Advanced)** Write `deletef`, so that `(deletef place item)` means `(setf place (delete item place))` with the subforms of `place` evaluated once, and test it on a variable and on `(aref v (incf i))`.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 13.21 Further reading

* *Common Lisp HyperSpec*, chapter 14 (Conses), and the notes on modification of literal objects (section 3.7.1).
* Steele, *Common Lisp the Language*, 2nd edition, chapter 15.
* McCarthy, "Recursive functions of symbolic expressions and their computation by machine, Part I," 1960 (the cons cell).
* Floyd's cycle-finding algorithm is described in Knuth, *The Art of Computer Programming*, volume 2, exercise 3.1-6; Brent, "An improved Monte Carlo factorization algorithm," *BIT* 20, 1980, gives the variant of Exercise 6.
* Okasaki, *Purely Functional Data Structures*, Cambridge University Press, 1998 (persistence and sharing).
* Abelson and Sussman, *Structure and Interpretation of Computer Programs*, §2.2 and §3.3.

## 13.22 Chapter summary

* A cons cell is a mutable pair with identity; a list is a chain of cells that is proper, dotted, or circular, and `eq` on cells reveals sharing.
* `cons` shares and `append` shares only its last argument; persistent updates copy the path to the change and share the rest.
* Destructive operations reuse the argument's cells: always use the returned value, never the old variable, and never mutate a quoted constant.
* Floyd's algorithm finds a cycle, where it starts, and how long it is, in constant space; its proof is a congruence argument on the tortoise's position.
* An alist's newer pair shadows an older one; `assoc` needs a `:test` for strings; a new plist key goes at the front.
* A cell is 16 bytes on 64-bit SBCL, and a list stays alive as long as any cell of it is reachable.

---

# Chapter 14: Bindings, Scope, and Closures

## 14.1 Learning objectives

* distinguish **lexical** scope (a variable means what it meant where it was *written*) from **dynamic** scope (it means what it means where it is *called*), and say which variables in Common Lisp are which;
* explain `let` versus `let*` in terms of *where each initial form is evaluated*, and predict the result of shadowing;
* define a **closure** as code together with the *bindings* (not the values) it refers to, and show that two closures can share one binding;
* write the **free variables** of a form by structural recursion, and use it with **alpha-renaming** to make a scope-correct program transformation;
* state what the standard does *not* promise about loop variables, and write code that does not depend on it;
* implement an evaluator with first-class closures and mutable captured variables, and check it against the real evaluator.

## 14.2 Motivation

Chapter 12 showed that `eval` cannot see a `let` variable. Chapter 13 showed that data can be shared. This chapter explains the same phenomenon for *variables*: a variable is not a value but a **binding**, an entry in an environment, and a function can keep an environment alive after the code that created it has returned. That single idea explains counters and callbacks, why a loop that builds `lambda`s can give surprising answers, why `defvar` and `let` interact in a way that confuses newcomers, and why macros (Chapters 16 and 17) must be careful about which names they introduce. It is also the key to implementing languages: an interpreter's environment is exactly an alist of bindings, and a closure is exactly a pair of a lambda expression and one of those alists.

## 14.3 Intuitive explanation

A **binding** associates a name with a place that holds a value. A **scope** is the part of the program where the association is visible. In *lexical* scope that part is the text inside the binding form, so you can read it off the page. In *dynamic* scope it is the *time* during which the binding form is running, so you can only discover it by asking who called whom.

```text
 (let ((x 1))                          (let ((*level* :a))
   (flet ((peek () x))                   (flet ((peek () *level*))
     (let ((x 2))                          (let ((*level* :b))
       (peek))))                             (peek))))
 => 1   the x written next to PEEK     => :b   the binding in force at the call
```

A **closure** is a function that remembers the lexical bindings around it. The environment is not copied: the function and its siblings hold *the same bindings*, so a change made through one is seen through all.

```mermaid
flowchart LR
    subgraph call1["one call of make-counter-pair"]
      N["binding n = 0"]
    end
    INC["closure: (lambda () (incf n))"] -- captures --> N
    GET["closure: (lambda () n)"] -- captures --> N
    subgraph call2["another call"]
      M["binding n = 0 (a different one)"]
    end
    OTHER["its own closures"] -- capture --> M
```

## 14.4 Formal definition

An **environment** is a finite map from names to *cells*; a **cell** is a mutable box. `let` creates new cells and extends the environment with them (the old map is unchanged); a variable reference looks up the *innermost* entry; assignment (`setq`) changes the contents of a cell.

**Free variables** are defined by structural recursion on the forms of the language of Chapter 12, extended with `lambda`, `setq` and `funcall`:

```text
FV(c)                         = {}                     for a constant (number, string, nil, t, keyword)
FV(x)                         = {x}                    for a variable
FV('d)                        = {}
FV(f a1 ... an)               = FV(a1) ∪ ... ∪ FV(an)           (f names a function, not a variable)
FV((lambda (p...) b...) a...) = FV(lambda-expression) ∪ FV(a1) ∪ ...
FV(if a b c), FV(progn ...)   = the union of the FV of the subforms
FV(let ((x1 e1)...) b...)     = FV(e1) ∪ ... ∪ (FV(b1) ∪ ...) \ {x1...}      (the inits are outside)
FV(lambda (p...) b...)        = (FV(b1) ∪ ...) \ {p...}
FV(setq x e)                  = {x} ∪ FV(e)
```

A **bound variable** is one introduced by a `let` or `lambda`. Two forms that differ only in the *names* of their bound variables are **alpha-equivalent**, and have the same meaning. A **closure** is a triple (parameters, body, environment), and applying it evaluates the body in the closure's environment extended with the parameters bound to the arguments, **not** in the environment of the caller.

The **extent** of a binding is how long it exists: *indefinite* for a lexical binding (it lives as long as anything refers to it, which is what lets closures outlive their creator), and *dynamic* for a special binding (it lives exactly as long as the form that made it is running).

## 14.5 Mathematical foundations

* **Scope is a lookup order.** An environment as a list of `(name . cell)` pairs makes shadowing a consequence of searching from the front. `let` conses new pairs onto the front of the *old* environment, so the old one is never disturbed (Chapter 13's persistence).
* **Free variables and meaning.** The value of a form depends only on the values of its free variables. This is the semantic content of the definition, and §14.9 tests it on random programs: if a variable is not free in a form, changing its binding cannot change the result.
* **Alpha-equivalence.** Renaming bound variables consistently, to names that clash with nothing, preserves meaning. It is the tool for **capture-avoiding substitution**: if you rename every bound variable to a fresh symbol first, then substituting an expression for a free variable cannot let a binder capture a free variable of that expression. (Exercise 7 builds this, and checks the *substitution lemma*: evaluating `let x = v in b` equals evaluating `b` with `v` substituted for `x`.)
* **Closure conversion.** A language with closures can be translated into one without them by pairing each function with an explicit record of its free variables. The set `FV(lambda)` is exactly what the record must contain, which is why free-variable analysis is the first step of every compiler for a language with closures (Part XI).
* **Why the Z combinator works (Exercise 8).** A function cannot name itself if no binding for its name is visible in its own body, but it can receive *itself* as an argument. The Z combinator builds, from a function `f` taking "the recursive function" as a parameter, a function that behaves like the fixed point of `f`. The evaluator needs only first-class closures; it needs no recursive binding, no `setq`, and no `labels`.

## 14.6 How it works: pseudocode

```text
LOOKUP(x, env):   return the contents of the first cell in env whose name is x   (error if none)

EVAL-LET(((x1 e1) ... (xn en)), body, env):
    v1 ← EVAL(e1, env); ...; vn ← EVAL(en, env)              -- all in the OUTER environment
    env' ← (x1 . cell(v1)) :: ... :: (xn . cell(vn)) :: env
    return EVAL-BODY(body, env')

EVAL-LAMBDA((lambda params body), env):
    return CLOSURE(params, body, env)                           -- no copy of env: a pointer

APPLY(closure, args):
    env' ← (p1 . cell(a1)) :: ... :: closure.environment        -- the CLOSURE's env, not the caller's
    return EVAL-BODY(closure.body, env')

EVAL-SETQ(x, e, env):   cell ← first cell for x in env; contents(cell) ← EVAL(e, env)

ALPHA-RENAME(form, renaming):
    variable x:        return renaming[x] if present, else x
    (let ((x e)...) b...): choose fresh x'; return (let ((x' ALPHA-RENAME(e, renaming))...)
                                                    ALPHA-RENAME(b, renaming + {x → x'})...)
    (lambda (p...) b...):  likewise for the parameters
    quote, function names: unchanged
```

## 14.7 Common Lisp implementation: dynamic variables and `progv`

`*ch14-level*` and `read-level` are the smallest example of a special variable. `call-with-dynamic-bindings` uses `progv`, the special operator that binds dynamically a list of symbols **chosen at run time**: `let` cannot do that, because the names in a `let` are fixed in the source.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(in-package :cs)
(defvar *ch14-level* :global
  "A special (dynamic) variable: the earmuffs are the convention that says so.")

(defun read-level ()
  *ch14-level*)

(defun call-with-dynamic-bindings (symbols values function)
  "Call FUNCTION with each of SYMBOLS dynamically bound to the corresponding one of VALUES.
Unlike LET, the symbols are chosen at RUN time. A symbol with no value is left unbound."
  (progv symbols values
    (funcall function)))
```

The tests contrast the two kinds of scope on one shape of code, show that a dynamic binding is undone on normal exit, on `throw`, and on error, and that an assignment to a dynamically bound variable changes only the current binding. They also show that a `special` *declaration* makes a single binding dynamic (so `symbol-value` can see it), and that such a declaration applies only to the binding form that carries it.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(deftest test-lexical-versus-dynamic
  ;; Lexical: a closure sees the binding of the place where it was WRITTEN
  (check (eql (let ((x 1))
                (flet ((peek () x))
                  (let ((x 2))
                    (declare (ignorable x))
                    (peek))))
              1))
  ;; Dynamic: a function sees the binding in force where it is CALLED
  (check (eq (let ((*ch14-level* :a))
               (flet ((peek () *ch14-level*))
                 (let ((*ch14-level* :b))
                   (peek))))
             :b))
  ;; a separately defined function reads the dynamic binding of its caller
  (check (eq (let ((*ch14-level* :caller)) (read-level)) :caller))
  (check (eq (read-level) :global))                          ; and it is undone on exit
  ;; assignment to a dynamically bound variable changes only the current binding
  (check (eq (progn (let ((*ch14-level* :a)) (setf *ch14-level* :changed)) (read-level)) :global))
  ;; the binding is undone on a non-local exit too
  (check (eq (progn (catch 'out (let ((*ch14-level* :a)) (throw 'out nil))) (read-level)) :global))
  ;; a lexical variable has no symbol-value; a SPECIAL declaration makes the binding dynamic
  (check (eq (let ((ch14-lex 7)) (declare (ignorable ch14-lex))
               (handler-case (symbol-value 'ch14-lex) (unbound-variable () :unbound)))
             :unbound))
  (check (eql (let ((ch14-dyn 7)) (declare (special ch14-dyn)) (symbol-value 'ch14-dyn)) 7))
  ;; the same name can be lexical in one place and special in another
  (check (eql (let ((ch14-dyn 1))
                (declare (special ch14-dyn))
                (let ((ch14-dyn 2))                           ; an inner binding: special too?
                  (declare (ignorable ch14-dyn))
                  (symbol-value 'ch14-dyn)))
              1)))

(deftest test-let-versus-let*
  ;; the initial forms of LET are evaluated left to right, but all in the OUTER scope
  (let ((trace '()))
    (check (equal (let ((a (progn (push :a trace) 1)) (b (progn (push :b trace) 2))) (list a b))
                  '(1 2)))
    (check (equal (reverse trace) '(:a :b))))
  (check (eql (let ((x 1)) (let ((x 2) (y x)) (declare (ignorable x)) y)) 1))      ; parallel
  (check (eql (let ((x 1)) (let* ((x 2) (y x)) (declare (ignorable x)) y)) 2))     ; sequential
  ;; shadowing: the inner binding hides the outer one, and the outer one is unharmed
  (check (equal (let ((x 1)) (list (let ((x 2)) x) x)) '(2 1)))
  ;; LET* can use an earlier variable in a later initial form; LET cannot see it
  (check (eql (let* ((a 3) (b (* a a))) b) 9))
  ;; (through SAFE-EVAL-OUTCOME, which silences the compiler's warning about the unbound A)
  (check (eq (first (safe-eval-outcome (lambda () (eval '(let ((a 3) (b (* a a))) b))))) :error)))

(deftest test-progv-and-dynamic-bindings-at-run-time
  (let ((a (make-symbol "A")) (b (make-symbol "B")))
    (check (eql (progv (list a b) (list 1 2) (+ (symbol-value a) (symbol-value b))) 3))
    (check (not (boundp a)))                                  ; undone afterwards
    ;; fewer values than symbols: the extra symbol is unbound inside
    (check (equal (progv (list a b) (list 1) (list (boundp a) (boundp b))) '(t nil)))
    ;; through a function: the symbol list is data
    (check (eql (call-with-dynamic-bindings (list a) (list 10) (lambda () (symbol-value a))) 10))
    (check (not (boundp a)))
    ;; and EVAL sees the binding, because it is dynamic (Chapter 12)
    (check (eql (call-with-dynamic-bindings (list a) (list 5) (lambda () (eval a))) 5))
    ;; restored on error
    (check (handler-case (call-with-dynamic-bindings (list a) (list 1) (lambda () (error "x")))
             (error () t)))
    (check (not (boundp a)))))
```

`defvar` assigns only if the variable is *unbound*, and `defparameter` always assigns, which is why reloading a file does not reset a `defvar`. Both proclaim the symbol special **globally and permanently**, so any later `let` of that name, in any file, is a dynamic binding. That is the reason for the earmuff convention (`*name*`): it prevents a harmless-looking local variable from being captured by a special declaration elsewhere. The tests use symbols in a scratch package (Chapter 12), so that the proclamation does not outlive the test.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(deftest test-defvar-and-defparameter
  (with-scratch-package (p)
    (let ((v (intern "*V*" p)) (q (intern "*Q*" p)))
      ;; DEFVAR assigns only if the variable is unbound; DEFPARAMETER always assigns
      (eval `(defvar ,v 1))
      (eval `(defvar ,v 2))
      (check (eql (symbol-value v) 1))
      (eval `(defparameter ,v 3))
      (check (eql (symbol-value v) 3))
      ;; DEFVAR with no value proclaims the variable special and leaves it unbound
      (eval `(defvar ,q))
      (check (not (boundp q)))
      ;; after the proclamation, a LET of that name is a dynamic binding
      (check (eql (eval `(let ((,q 9)) (symbol-value ',q))) 9))))
  ;; without the proclamation, the same LET is lexical and invisible to SYMBOL-VALUE
  (with-scratch-package (p)
    (let ((plain (intern "PLAIN" p)))
      (check (handler-case (eval `(let ((,plain 9)) (symbol-value ',plain)))
               (unbound-variable () t))))))
```

## 14.8 Closures: shared bindings, per-call bindings, loop variables

```lisp
;;; [tested] lisp/ch14-scope.lisp
(defun make-counter-pair ()
  "Two closures over ONE binding."
  (let ((n 0))
    (values (lambda () (incf n))
            (lambda () n))))

(defun make-counter ()
  (let ((n 0))
    (lambda () (incf n))))

(defun closures-from-dotimes ()
  (let ((functions '()))
    (dotimes (i 3) (push (lambda () i) functions))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-dotimes-with-fresh-binding ()
  (let ((functions '()))
    (dotimes (i 3)
      (let ((i i))                           ; the portable fix: a new binding per iteration
        (push (lambda () i) functions)))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-dolist ()
  (let ((functions '()))
    (dolist (x '(a b c)) (push (lambda () x) functions))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-do ()
  (let ((functions '()))
    (do ((i 0 (1+ i))) ((= i 3)) (push (lambda () i) functions))
    (mapcar #'funcall (nreverse functions))))

(defun closures-from-loop ()
  (let ((functions '()))
    (loop for i below 3 do (push (lambda () i) functions))
    (mapcar #'funcall (nreverse functions))))
(deftest test-closures-share-bindings
  ;; two closures over one binding see each other's changes
  (multiple-value-bind (increment peek) (make-counter-pair)
    (funcall increment) (funcall increment)
    (check (eql (funcall peek) 2)))
  ;; each CALL of the maker creates a NEW binding
  (let ((a (make-counter)) (b (make-counter)))
    (funcall a) (funcall a)
    (check (eql (funcall a) 3))
    (check (eql (funcall b) 1)))
  ;; the closure sees later assignments to the variable, because it holds the BINDING
  (let* ((x 1) (f (lambda () x)))
    (setf x 2)
    (check (eql (funcall f) 2)))
  ;; a closure outlives the form that made it (indefinite extent)
  (let ((f (let ((secret 42)) (lambda () secret))))
    (check (eql (funcall f) 42)))
  ;; FLET and LABELS functions are closures too; LABELS may call itself
  (check (eql (let ((base 10)) (labels ((f (n) (if (zerop n) base (+ 1 (f (1- n)))))) (f 3))) 13)))

(deftest test-loop-variable-binding-is-implementation-dependent
  ;; The standard lets DOTIMES, DO and LOOP either rebind the variable on every iteration or
  ;; assign to a single binding; DOLIST likewise. SBCL 2.2.9 shares one binding in DOTIMES,
  ;; DO and LOOP (the closures all see the final value) and makes a fresh one in DOLIST.
  ;; These two expectations are SBCL's, not the standard's:
  (check (equal (closures-from-dotimes) '(3 3 3)))
  (check (equal (closures-from-do) '(3 3 3)))
  (check (equal (closures-from-loop) '(3 3 3)))
  (check (equal (closures-from-dolist) '(a b c)))
  ;; the portable fix is guaranteed by the standard:
  (check (equal (closures-from-dotimes-with-fresh-binding) '(0 1 2))))
```

The first test establishes three facts. Two closures made by *one call* of a function share a binding; closures made by *separate calls* do not, because every call creates fresh bindings; and a closure sees later assignments to the variable, because it holds the binding rather than a value.

The second test records a result that surprises many programmers. The standard allows `dotimes`, `do` (and `loop`'s `for`) either to create a **new binding on each iteration** or to **assign to a single binding**, and the same latitude for `dolist`. SBCL 2.2.9 shares a single binding in `dotimes`, `do`, and `loop`, so closures created in the body all see the *final* value (`(3 3 3)`), and it creates a fresh binding in `dolist` (`(a b c)`). These expectations are SBCL's, not the standard's. The portable remedy, which the standard *does* guarantee, is to introduce an explicit `let` inside the body, copying the loop variable into a binding that belongs to one iteration.

## 14.9 Free variables, alpha-renaming, and what they preserve

`free-variables` is the recursion of §14.4. `alpha-rename` renames every bound variable to a fresh **uninterned** symbol (Chapter 12), which is what guarantees that the new name clashes with nothing. `bound-variables` is a helper for the test.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(defun union-in-order (&rest lists)
  "The elements of LISTS without duplicates (EQ), in order of first occurrence."
  (remove-duplicates (apply #'append lists) :from-end t))

(defun free-variables (form &optional bound)
  "The free variables of FORM, in the language of SPEC-EVAL (Chapter 12) extended with
LAMBDA expressions, SETQ and FUNCALL. A variable is free if it is referred to where no LET or
LAMBDA around it binds it. A symbol in the FUNCTION position of a call names a function,
not a variable, so it is not counted. BOUND lists the variables bound around FORM."
  (cond ((symbolp form)
         (if (or (null form) (eq form t) (keywordp form) (member form bound))
             '()
             (list form)))
        ((atom form) '())
        (t
         (case (car form)
           (quote '())
           (let (let ((inner (append (mapcar #'first (second form)) bound)))
                  (union-in-order
                   (loop for binding in (second form)
                         append (free-variables (second binding) bound))
                   (loop for body-form in (cddr form)
                         append (free-variables body-form inner)))))
           (lambda (let ((inner (append (second form) bound)))
                     (union-in-order
                      (loop for body-form in (cddr form)
                            append (free-variables body-form inner)))))
           (setq (union-in-order (free-variables (second form) bound)
                                 (free-variables (third form) bound)))
           (t (union-in-order
               (if (consp (car form)) (free-variables (car form) bound) '())
               (loop for argument in (cdr form)
                     append (free-variables argument bound))))))))

(defun alpha-rename (form &optional renaming)
  "Rename every variable bound inside FORM by LET or LAMBDA to a fresh uninterned symbol,
consistently with scope. Free variables, function names, and quoted data are untouched.
RENAMING is an alist (old . new) for the variables bound around FORM."
  (cond ((symbolp form)
         (let ((pair (assoc form renaming)))
           (if pair (cdr pair) form)))
        ((atom form) form)
        (t
         (case (car form)
           (quote form)
           (let (let* ((fresh (mapcar (lambda (binding)
                                        (cons (first binding) (gensym (symbol-name (first binding)))))
                                      (second form)))
                       (inner (append fresh renaming)))
                  `(let ,(mapcar (lambda (binding pair)
                                   (list (cdr pair) (alpha-rename (second binding) renaming)))
                                 (second form) fresh)
                     ,@(mapcar (lambda (body-form) (alpha-rename body-form inner)) (cddr form)))))
           (lambda (let* ((fresh (mapcar (lambda (parameter) (cons parameter (gensym (symbol-name parameter))))
                                         (second form)))
                          (inner (append fresh renaming)))
                     `(lambda ,(mapcar #'cdr fresh)
                        ,@(mapcar (lambda (body-form) (alpha-rename body-form inner)) (cddr form)))))
           (setq `(setq ,(alpha-rename (second form) renaming)
                        ,(alpha-rename (third form) renaming)))
           (t (cons (if (consp (car form)) (alpha-rename (car form) renaming) (car form))
                    (mapcar (lambda (argument) (alpha-rename argument renaming)) (cdr form))))))))

(defun bound-variables (form)
  "Every variable that some LET or LAMBDA inside FORM binds (with repetitions removed)."
  (cond ((atom form) '())
        (t (case (car form)
             (quote '())
             (let (union-in-order (mapcar #'first (second form))
                                  (loop for binding in (second form) append (bound-variables (second binding)))
                                  (loop for f in (cddr form) append (bound-variables f))))
             (lambda (union-in-order (second form)
                                     (loop for f in (cddr form) append (bound-variables f))))
             (t (union-in-order (loop for f in form append (bound-variables f))))))))
```

Both functions treat the head of a call as a *function name*, not a variable (Lisp-2, Chapter 12): `(+ x y)` has free variables `x` and `y`, never `+`, and a binding of a variable called `list` does not rename the function `list`. Quoted data is never touched.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(deftest test-free-variables
  (check (equal (free-variables 'x) '(x)))
  (check (null (free-variables 5)))
  (check (null (free-variables :k)))
  (check (null (free-variables nil)))
  (check (equal (free-variables '(+ x y)) '(x y)))                       ; + is a function name
  (check (equal (free-variables '(+ x x y)) '(x y)))                     ; no repetitions
  (check (null (free-variables '(quote x))))
  (check (equal (free-variables '(let ((x 1)) (+ x y))) '(y)))
  (check (equal (free-variables '(let ((x y)) x)) '(y)))                 ; the INIT is outside
  (check (equal (free-variables '(let ((x 1)) (let ((y x)) (+ y z)))) '(z)))
  (check (equal (free-variables '(let ((x x)) x)) '(x)))                 ; init x is free
  (check (null (free-variables '(lambda (x) x))))
  (check (equal (free-variables '(lambda (x) (+ x y))) '(y)))
  (check (equal (free-variables '((lambda (x) (+ x y)) z)) '(y z)))
  (check (equal (free-variables '(setq x (+ y 1))) '(x y)))
  (check (equal (free-variables '(funcall f x)) '(f x)))
  (check (equal (free-variables '(if a (let ((a 1)) a) b)) '(a b)))      ; same name, two scopes
  (check (equal (free-variables '(+ x 1) '(x)) '())))

(deftest test-alpha-rename
  (let ((renamed (alpha-rename '(let ((x 1)) (+ x y)))))
    (check (eq (first renamed) 'let))
    (let ((new (first (first (second renamed)))))
      (check (null (symbol-package new)))                                 ; a fresh symbol
      (check (not (eq new 'x)))
      (check (equal (third renamed) (list '+ new 'y)))))                  ; consistent, y free
  ;; shadowing: the inner binding gets its own name
  (let* ((renamed (alpha-rename '(let ((x 1)) (let ((x 2)) x))))
         (outer (first (first (second renamed))))
         (inner-let (third renamed))
         (inner (first (first (second inner-let)))))
    (check (not (eq outer inner)))
    (check (eq (third inner-let) inner)))
  ;; quoted data and function names are untouched
  (let ((renamed (alpha-rename '(let ((list 1)) (list list (quote list))))))
    (check (eq (first (third renamed)) 'list))                           ; the FUNCTION
    (check (equal (third (third renamed)) '(quote list))))               ; the DATUM
  ;; SETQ: the assigned variable is renamed with the binder, and a free one is left alone
  (let* ((renamed (alpha-rename '(let ((x 1)) (setq x (+ x 1)))))
         (new (first (first (second renamed)))))
    (check (equal (third renamed) (list 'setq new (list '+ new 1)))))
  (check (equal (alpha-rename '(setq z 1)) '(setq z 1)))
  ;; the lambda case
  (let ((renamed (alpha-rename '(lambda (a) (+ a b)))))
    (check (null (symbol-package (first (second renamed)))))
    (check (equal (third renamed) (list '+ (first (second renamed)) 'b)))))

(deftest test-renaming-preserves-meaning
  ;; On random closed forms: renaming every bound variable to a fresh symbol changes
  ;; neither the outcome (same value, or both an error) nor the free variables, and leaves
  ;; no original bound name in place.
  (let ((*property-trials* 400))
    (check (for-all ((form (gen-closed-form 4)))
             (let ((renamed (alpha-rename form)))
               (and (equal (safe-eval-outcome (lambda () (spec-eval renamed)))
                           (safe-eval-outcome (lambda () (spec-eval form))))
                    (equal (free-variables renamed) (free-variables form))
                    (null (free-variables form))                           ; the forms are closed
                    (every (lambda (v) (null (symbol-package v))) (bound-variables renamed))))))))
```

The last test is the semantic one. On 400 random closed forms from the generator of Chapter 12, renaming every bound variable gives a form with **the same outcome** under `spec-eval` (same value, or both an error), the **same free variables** (none, since the forms are closed), and in which every bound variable is an uninterned symbol. Exercise 4 tests the other half of the meaning of "free": if a variable is *not* free in a form, changing its binding cannot change the result.

## 14.10 An evaluator with closures

`clo-eval` extends `spec-eval` of Chapter 12 with `lambda` as a *value*, `setq`, and `funcall`. Its environment holds **cells**: `let` and application push new cells, and `setq` mutates one in place. A closure is a structure holding the parameters, the body, and the environment *at the point where the `lambda` was evaluated*; applying it extends *that* environment, never the caller's. These three decisions are the whole of the lexical-scope semantics, and they fit in about forty lines.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(defstruct (closure (:constructor make-closure (parameters body environment)))
  "A function value: its parameters, its body forms, and the ENVIRONMENT it was created in."
  parameters body environment)

(defun clo-eval (form &optional environment)
  "Evaluate FORM with closures. ENVIRONMENT is an alist of (name . value) CELLS. LET and
function application push fresh cells; SETQ changes a cell in place, so two closures that
captured the same cell share the variable. Forms: constants, variables, QUOTE, IF, PROGN, LET,
LAMBDA, SETQ, (FUNCALL closure arg...), calls of global functions, and calls of lambda
expressions. Anything else is an error."
  (labels ((ev (f) (clo-eval f environment))
           (body (forms env)
             (let ((result nil))
               (dolist (f forms result) (setf result (clo-eval f env)))))
           (apply-closure (closure arguments)
             (unless (closure-p closure)
               (error "Not a function: ~S" closure))
             (unless (= (length arguments) (length (closure-parameters closure)))
               (error "Wrong number of arguments"))
             (body (closure-body closure)
                   (append (mapcar #'cons (closure-parameters closure) arguments)
                           (closure-environment closure)))))
    (cond
      ((symbolp form)
       (cond ((or (null form) (eq form t) (keywordp form)) form)
             (t (let ((cell (assoc form environment)))
                  (if cell (cdr cell) (error "Unbound variable ~S" form))))))
      ((atom form) form)
      (t
       (case (car form)
         (quote (second form))
         (if (if (ev (second form)) (ev (third form)) (ev (fourth form))))
         (progn (body (cdr form) environment))
         (let (body (cddr form)
                    (append (mapcar (lambda (binding) (cons (first binding) (ev (second binding))))
                                    (second form))
                            environment)))
         (lambda (make-closure (second form) (cddr form) environment))
         (setq (let ((cell (assoc (second form) environment)))
                 (unless cell (error "Unbound variable ~S" (second form)))
                 (setf (cdr cell) (ev (third form)))))
         (funcall (let* ((function (ev (second form)))
                         (arguments (mapcar #'ev (cddr form))))
                    (apply-closure function arguments)))
         (t (let ((head (car form)) (arguments (mapcar #'ev (cdr form))))
              (cond ((and (consp head) (eq (car head) 'lambda))
                     (apply-closure (ev head) arguments))
                    ((and (symbolp head) (fboundp head)
                          (not (special-operator-p head)) (not (macro-function head)))
                     (apply head arguments))
                    (t (error "Cannot evaluate ~S" form))))))))))
```

The tests show the properties of §14.3 in the evaluator itself: a closure captures the variable next to it, not the one at the call site; it survives the form that created it; two closures made in one scope share one cell (a counter and its reader), while two made by separate calls of a maker do not; closures can be arguments and results (currying); and the error cases (unbound variable, a non-function, wrong arity, an unsupported operator) are refused. The second test runs the same programs through the real `eval`, and then 300 random closed forms through both, as in Chapter 12.

```lisp
;;; [tested] lisp/ch14-scope.lisp
(deftest test-clo-eval
  (check (eql (clo-eval '(+ 1 2)) 3))
  (check (eql (clo-eval '(funcall (lambda (x y) (- x y)) 10 3)) 7))
  ;; a closure captures the variable it was created next to
  (check (eql (clo-eval '(let ((n 5)) (let ((f (lambda () n))) (let ((n 99)) (funcall f))))) 5))
  ;; and keeps it after the creating form has returned
  (check (eql (clo-eval '(funcall (let ((secret 42)) (lambda () secret)))) 42))
  ;; a counter: SETQ mutates the captured cell, so the state persists between calls
  (check (eql (clo-eval '(let ((n 0))
                           (let ((inc (lambda () (setq n (+ n 1)))))
                             (progn (funcall inc) (funcall inc) (funcall inc)))))
              3))
  ;; two closures SHARE the cell; two counters made by separate calls do not
  (check (eql (clo-eval '(let ((n 0))
                           (let ((inc (lambda () (setq n (+ n 1)))) (get (lambda () n)))
                             (progn (funcall inc) (funcall inc) (funcall get)))))
              2))
  (check (equal (clo-eval '(let ((make (lambda () (let ((n 0)) (lambda () (setq n (+ n 1)))))))
                             (let ((a (funcall make)) (b (funcall make)))
                               (progn (funcall a) (funcall a)
                                      (list (quote (a b)) (funcall a) (funcall b))))))
                '((a b) 3 1)))
  ;; a closure over a PARAMETER (currying), and closures as arguments
  (check (eql (clo-eval '(let ((adder (lambda (a) (lambda (b) (+ a b)))))
                           (funcall (funcall adder 3) 4)))
              7))
  (check (eql (clo-eval '(let ((twice (lambda (f x) (funcall f (funcall f x)))))
                           (funcall twice (lambda (n) (* n n)) 3)))
              81))
  ;; errors: unbound variable, a non-function, wrong arity, unsupported operator
  (check (handler-case (progn (clo-eval 'zzz) nil) (error () t)))
  (check (handler-case (progn (clo-eval '(funcall 5)) nil) (error () t)))
  (check (handler-case (progn (clo-eval '(funcall (lambda (x) x))) nil) (error () t)))      ; too few
  (check (handler-case (progn (clo-eval '(funcall (lambda (x) x) 1 2)) nil) (error () t))) ; too many
  (check (handler-case (progn (clo-eval '(when t 1)) nil) (error () t)))
  (check (handler-case (progn (clo-eval '(setq q 1)) nil) (error () t))))

(deftest test-clo-eval-agrees-with-eval
  ;; the same programs through the real evaluator; the closures come back as numbers
  (dolist (program '((let ((n 0)) (let ((inc (lambda () (setq n (+ n 1)))))
                                    (progn (funcall inc) (funcall inc) n)))
                     (let ((x 1)) (let ((f (lambda () x))) (progn (setq x 2) (funcall f))))
                     (funcall (funcall (lambda (a) (lambda (b) (* a b))) 6) 7)
                     (let ((x 1)) (let ((f (lambda (x) (+ x 10)))) (funcall f 5)))))
    (check (eql (clo-eval program) (eval program))))
  ;; and on random closed forms, including lambda calls, as in Chapter 12
  (let ((*property-trials* 300))
    (check (for-all ((form (gen-closed-form 4)))
             (equal (safe-eval-outcome (lambda () (clo-eval form)))
                    (safe-eval-outcome (lambda () (eval form))))))))
```

## 14.11 Correctness

* **Scope rules.** Each claim in §14.3 and §14.7 is a test of an observable result on a minimal example, and the contrast between lexical and dynamic scope is tested on two programs of identical shape.
* **`free-variables` and `alpha-rename`.** The definitions are the equations of §14.4, tested on hand-computed cases (the init of a `let` is outside the binder; the same name free in one branch and bound in another; a function name is not a variable; quoted data is untouched) and on 400 random forms for meaning preservation. Exercise 4 adds the converse property.
* **`clo-eval`.** Compared with the real `eval` on four closure programs and 300 random closed forms, plus the error cases. Closures that share a cell, and the independence of separate calls, are tested directly.
* **Not covered.** `flet` and `labels` as evaluator forms; `function`; multiple values; declarations; `let` with special variables inside `clo-eval` (it has none); thread-local behaviour of special bindings; `dynamic-extent` (see §14.14). The loop-variable results are SBCL's.

## 14.12 Complexity

| Operation | Cost |
|---|---|
| variable lookup in an alist environment | O(d), *d* = number of bindings in scope |
| creating a closure | O(1): a pointer to the environment, no copy |
| applying a closure | O(parameters) to extend the environment, plus the body |
| `free-variables`, `alpha-rename` | O(size of the form × number of enclosing binders): `member` and `assoc` on the bound list |
| `progv`, special binding | O(number of symbols) to bind and to undo |

An alist environment makes lookup linear in the depth of scope; a compiler turns lexical variables into stack slots or registers (O(1)) and keeps a heap-allocated environment only for variables that a closure captures. These costs are stated from the algorithms and **not measured** here.

## 14.13 Practical applications

Callbacks and event handlers that need state; iterators and generators; memoization tables hidden inside a function; partial application and function factories (Chapter 15); dependency injection by capturing collaborators; the environments and function values of every interpreter (Part XI); and special variables as implicit parameters (`*standard-output*`, `*print-base*`, `*package*`, `*readtable*`), rebound with `let` at the edge of a computation, which is how the printer and reader are configured without passing arguments through every call.

## 14.14 Alternatives and comparisons

| Need | Tool | Note |
|---|---|---|
| private mutable state, a few operations | closure | no introspection, no inheritance |
| the same, with introspection and extension | structure or CLOS class (Chapter 19) | slots are visible; generic functions dispatch |
| a value needed deep inside a call tree | special variable | implicit parameter; convenient and invisible |
| the same, explicitly | pass a parameter | the call graph documents the dependency |
| a binding chosen at run time | `progv` | the only way to bind symbols you only know as data |
| a one-shot computation, cached | `make-once` (Exercise 5) or a promise (Chapter 15) | state in a closure |
| recursion in an anonymous function | `labels`, or a combinator (Exercise 8) | `labels` is the practical choice |

`(declare (dynamic-extent x))` promises the compiler that a value bound to `x` does not escape, so it may be allocated on the stack; a closure that retains such a value afterwards is undefined behavior. This chapter does not use it and does not test it, because misuse is a memory-safety hazard rather than an error you can write a portable test for.

**Special variables and threads (not tested, SBCL-specific).** In implementations with threads, a dynamic *binding* is thread-local, while the *global value* is shared by all threads. The standard says nothing about threads, and no test here creates one.

## 14.15 Common mistakes

* **Capturing a loop variable.** In SBCL, closures made in a `dotimes`, `do`, or `loop` body all see the final value; make a per-iteration `let` (tested).
* **Thinking a closure copies its variables.** It holds the bindings: later `setq`s are visible, and siblings share them (tested).
* **Expecting a fresh binding where there is one binding.** Two closures from one call share; two calls make two (tested).
* **Using `defvar` to reset a variable.** It assigns only if unbound; use `defparameter`, or `setf` (tested).
* **Naming a local variable like a global special one.** If any loaded code has proclaimed `x` special, your `let ((x ...))` is a dynamic binding that every function called from the body can see (tested on scratch symbols). Earmuffs on specials, and none on lexicals, keep the two apart.
* **Reading a dynamic variable and expecting the binding of the place where the function was *written*.** The binding in force at the *call* is used (tested).
* **Assuming `eval` sees your lexical variables.** It sees only special bindings (Chapter 12); `progv` and `special` declarations both work with it (tested).
* **Forgetting that a `let` initial form cannot see the other bindings of the same `let`.** Use `let*` (tested).
* **Assuming a closure that refers to itself by name works inside a plain `let`.** The name is not yet bound in its own initial form; use `labels` (tested for `clo-eval`; Exercise 6 adds `letrec`).
* **Substituting into a form without renaming first.** A free variable of the replacement is captured by an inner binder with the same name (tested in Exercise 7: the answer changes from 111 to 12).
* **Counting a function name as a free variable.** In a Lisp-2, `(list list)` mentions the variable once.
* **Leaving a dynamic extent too early.** A closure over a `dynamic-extent` value dangles (untested).

## 14.16 Macro Verdict

| Construct | Verdict |
|---|---|
| `call-with-dynamic-bindings`, `free-variables`, `alpha-rename`, `bound-variables`, `clo-eval`, `make-counter`, `make-counter-pair` | **Functions.** |
| a `with-dynamic-bindings` macro around `progv` | **Not warranted.** `progv` is already the construct: it takes the symbols and values as *forms*, so a macro would only rename it. The function `call-with-dynamic-bindings` takes a thunk, which is the call-with style this book recommends where a body is passed (Chapters 16 and 17). |
| `my-let*` (Exercise 2) | **A teaching macro, not for use.** It shows recursive expansion (`let*` as nested `let`s); the standard `let*` already exists. |
| `defvar` / `defparameter` | **Standard macros that matter**: they proclaim at compile time (a function could not), which is exactly the global effect §14.7 warns about. |

## 14.17 Exercises

1. **(Beginner)** Predict, then check, the values of the two scope-contrast programs of §14.3, of a `let` and a `let*` that shadow `x`, and of `closures-from-dolist`.
2. **(Beginner)** Define `my-let*` as a macro that expands into nested `let`s. Test it against `let*`, including the order of effects, and look at its `macroexpand-1`.
3. **(Intermediate)** Write `make-bank`, returning three closures (deposit, withdraw, balance) over one balance; withdrawing more than the balance is an error that leaves the balance unchanged.
4. **(Intermediate)** Write `occurs-free-p`, and test the *semantic* property on random bodies: if `y` is not free in a body, changing the binding of `y` cannot change the outcome.
5. **(Intermediate)** Write `make-once`, which takes a thunk and returns a closure that runs it at most once and caches the value.
6. **(Advanced)** Add `letrec` to `clo-eval` (by rewriting into `let` plus `setq`), and check factorial and a pair of mutually recursive functions. Explain why the plain `let` version cannot work.
7. **(Advanced)** Write capture-avoiding `substitute-variable` for the language of this chapter, by renaming first. Test the capture case, quote, function position, and the substitution lemma on random forms.
8. **(Advanced)** Compute factorial and Fibonacci in `clo-eval` using the Z combinator, with no `letrec`, `labels`, or `setq`.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 14.18 Further reading

* *Common Lisp HyperSpec*, section 3.1.1 (Evaluation Model: environments), section 3.1.2.1.1 (symbols as forms), the entries for `let`, `let*`, `progv`, `defvar`, `defparameter`, `declare` (`special`, `dynamic-extent`), `dotimes`, `do`, and `dolist`.
* Landin, "The mechanical evaluation of expressions," *The Computer Journal* 6(4), 1964 (the closure).
* Abelson and Sussman, *Structure and Interpretation of Computer Programs*, §3.2 (the environment model) and §4.1.
* Barendregt, *The Lambda Calculus: Its Syntax and Semantics*, North-Holland, 1984 (alpha-equivalence, substitution).
* Pierce, *Types and Programming Languages*, MIT Press, 2002, chapters 5 and 6 (substitution and name-free terms).
* Steele, *Common Lisp the Language*, 2nd edition, chapter 3.

## 14.19 Chapter summary

* A variable is a binding, a cell in an environment. Lexical scope is read from the text; dynamic scope from the call history. Only variables proclaimed special (by `defvar`, `defparameter`, or a `special` declaration) are dynamic.
* `let` evaluates every initial form in the outer scope, `let*` one at a time in the growing scope; the innermost binding shadows, and the outer one is unharmed.
* A closure is code plus the bindings it refers to. The bindings are shared, not copied; each call of a function makes new ones; and the closure keeps them alive.
* In SBCL, `dotimes`, `do`, and `loop` share one loop binding, and `dolist` rebinds; the standard permits either, so code that creates closures in a loop needs an explicit `let`.
* The free variables of a form are defined by structural recursion, and the value of a form depends only on them. Renaming bound variables to fresh symbols preserves meaning, and makes substitution safe.
* A scope-correct evaluator with first-class closures and mutable cells is forty lines, and is tested against the real one.

---

# Chapter 15: Functions and Higher-Order Programming

## 15.1 Learning objectives

* read and write every part of a **lambda list** (`&optional`, `&rest`, `&key`, `&aux`, supplied-p variables, defaults) and predict what a call binds, when each default is evaluated, and which calls are errors;
* use **multiple values** correctly, and say exactly where the secondary values are kept and where they are silently dropped;
* treat functions as objects: pass, return, store, name, and redefine them, and know what `#'`, `symbol-function`, and `fdefinition` return;
* use the mapping and reducing functions with confidence, including the order in which `reduce` calls its function and the trap in `mapcan`;
* build **composition, partial application, currying, and `juxt`**, and test their algebraic laws;
* write **memoization** that works, and explain why wrapping a recursive function from outside sometimes does not;
* implement **promises and lazy streams**, and justify the macro that creates them;
* say what the standard guarantees about **tail calls**, and what SBCL does.

## 15.2 Motivation

A function is the unit of abstraction in every program, and in Lisp it is also a value. That has two consequences that fill this chapter. First, a function's *interface* is richer than "positional parameters": the lambda list is a small language of optional, keyword, and rest arguments, and a function can return several values at once. Second, because functions are values, whole families of programs (map, filter, reduce, composition, caching, delayed evaluation) are themselves ordinary functions, whose behavior can be stated as laws and tested. The same machinery that Chapters 16 and 17 will use to build macros (taking functions apart and putting them together) is introduced here at run time.

## 15.3 Intuitive explanation

A **lambda list** is a contract between caller and function: which arguments must be given, which may be omitted (and what they default to), and which are named. Defaults are *code*, evaluated at the call, in order, so a later default can use an earlier parameter.

**Multiple values** are a second, quieter channel from callee to caller. `(floor 7 2)` returns `3` and `1`; a caller that wants only the first just uses the call as a value, and the second is discarded without any ceremony. That convenience is also the source of every bug in this area: any construct that rebuilds a result (a wrapper, `setf`, `prog1`, a non-final `or` form) hands on only the first.

**Higher-order functions** take or return functions. Three ideas recur: *composition* (build a function by chaining), *partial application* (fix some arguments now), and *delay* (package a computation so that it runs later, or only if needed).

```mermaid
flowchart LR
    CALL["(memo 20)"] --> LOOKUP{"in the cache?"}
    LOOKUP -- yes --> RET["return the stored value"]
    LOOKUP -- no --> STEP["(step memo 20)"]
    STEP -- "(funcall self 19), (funcall self 18)" --> CALL
    STEP --> STORE["store the result, return it"]
```

## 15.4 Formal definition

A **lambda list** is a sequence `r1 ... rm [&optional o1 ...] [&rest r | &key k1 ... [&allow-other-keys]] [&aux a1 ...]`, in that order, where an optional or keyword parameter is `name` or `(name default [supplied-p])`, and a keyword parameter may be `((:keyword name) default [supplied-p])`. A call **binds** the required parameters to the first *m* arguments (fewer or more is an error unless `&rest`/`&key` absorbs the extra), then the optionals left to right (a default form is evaluated *at that moment* if its argument is absent), then the rest list, then each keyword by searching the remaining arguments in pairs (the **first** occurrence of a repeated keyword wins), then the `&aux` variables.

A **function** (a closure, Chapter 14) is a lambda list, a body, and an environment. `apply f a1 ... an list` calls `f` on `a1 ... an` followed by the elements of `list`. A form may produce *k* **values** for any `k ≥ 0`; used as an ordinary argument or in `let`, it yields its first, or `nil` when `k = 0`.

`reduce f (x1 ... xn)` is the left fold `f(f(...f(x1,x2)...,x_{n-1}),xn)`; with `:from-end t` it is the right fold `f(x1,f(x2,...f(x_{n-1},xn)))`; with `:initial-value v` the value `v` is the first (or, from the end, the last) element. For `n = 1` and no initial value the result is `x1` and `f` is **not called**; for `n = 0` it is `f()` called with no arguments.

## 15.5 Mathematical foundations

* **Composition is a monoid.** `(f ∘ g)(x) = f(g(x))` is associative, and `identity` is its unit on both sides. These are the laws tested in §15.11. Because `(compose)` is the identity function, a list of functions of any length, including none, has a composition.
* **Currying.** Functions of two arguments `A × B → C` correspond one-to-one to functions `A → (B → C)`; `curry` and `curry-n` are the two directions made concrete, and Exercise 7 tests that every way of splitting the arguments of a call gives the same result.
* **Folds.** `reduce` from the left and from the right agree when the function is associative with the initial value as unit (tested for `+`), and differ otherwise (tested with a function that records its arguments). The left fold is the loop `acc ← f(acc, x)`; the right fold is structural recursion on the list.
* **Memoization is correct only for pure functions.** If `f(x)` depends on anything but `x`, a cache returns a stale answer. The cache is a finite partial function from argument lists to results, extended on each miss.
* **Open recursion and fixed points.** A recursive function `f` is a **fixed point** of the functional `step`, where `step(self)(n)` is the body with `self` standing for the recursive call. `memoize-open` builds the function `self` with `self(n) = cached(step(self)(n))`; because `self` itself (the caching function) is what `step` receives, every recursive call is cached, whatever the compiler does with self-calls. This is the idea behind the Z combinator of Chapter 14, with a cache added.
* **Call by need.** Lazy evaluation is call by name (evaluate the argument when it is used) plus *sharing* (remember the value after the first use). A promise is exactly that pair: a thunk and a cell.

## 15.6 How it works: pseudocode

```text
BIND(lambda-list, arguments):
    for each required parameter: take the next argument, or signal an error if none is left
    for each optional parameter:
        if an argument is left: bind it (supplied-p ← true)
        else:                   bind EVAL(default) in the scope of the parameters so far (supplied-p ← false)
    if there is &rest: bind the remaining arguments as a list
    if there is &key:
        if the remaining count is odd: error
        for each keyword parameter: the value of the FIRST pair with that key, else EVAL(default)
        unless &allow-other-keys or :allow-other-keys true: any other key is an error
    elif arguments remain: error
    for each &aux: bind EVAL(initial form), in order

REDUCE(f, list, initial?, from-end?):
    if from-end: reverse the roles: fold from the right
    items ← list (preceded by initial, if given)
    if items is empty: return f()            if one item: return it
    acc ← first(items);  for x in rest(items): acc ← f(acc, x);  return acc

MEMOIZE-OPEN(step):
    cache ← empty;   memo(args) := if args in cache: cache[args]
                                   else cache[args] ← step(memo, args)
    return memo

FORCE(p):  if not p.done: p.value ← p.thunk();  p.done ← true;  p.thunk ← nothing
           return p.value
```

## 15.7 Common Lisp implementation: lambda lists

The demonstration functions exercise every feature once. `counted-default` counts how often its default form is evaluated; `call-with-list` calls a function with an argument list built at run time, so that the *deliberately wrong calls* of the error tests cannot be seen (and warned about) by the compiler at compile time.

```lisp
;;; [tested] lisp/ch15-functions.lisp
(in-package :cs)
(defvar *default-evaluations* 0
  "Counts how many times the default form of COUNTED-DEFAULT has been evaluated.")

(defun optional-demo (a &optional (b (* a 10)) (c (+ a b) c-supplied-p))
  "B defaults to 10*A; C defaults to A+B (it can see the earlier parameters)."
  (list a b c c-supplied-p))

(defun key-demo (&key (x 1) (y (* x 2) y-supplied-p) ((:zed z) 3))
  "Keyword parameters: Y's default uses X; the variable Z is read from the keyword :ZED."
  (list x y y-supplied-p z))

(defun rest-key-demo (&rest arguments &key a &allow-other-keys)
  (list a arguments))

(defun aux-demo (n &aux (square (* n n)) (cube (* n square)))
  (list square cube))

(defun counted-default (&optional (x (incf *default-evaluations*)))
  x)

(defun call-with-list (function &rest arguments)
  "APPLY with an argument list built at run time, so that the compiler cannot see (and warn
about) a deliberately wrong call."
  (apply function (copy-list arguments)))
```

The tests show: a default form is evaluated *per call*, not once, and not at all when the argument is supplied; a supplied-p variable distinguishes "passed `nil`" from "not passed" (a difference no default can express); a repeated keyword is read from its **first** occurrence; and keyword order is free.

```lisp
;;; [tested] lisp/ch15-functions.lisp
(deftest test-lambda-lists
  ;; &optional: defaults are evaluated at CALL time, left to right, and see earlier parameters
  (check (equal (optional-demo 1) '(1 10 11 nil)))
  (check (equal (optional-demo 1 2) '(1 2 3 nil)))
  (check (equal (optional-demo 1 2 3) '(1 2 3 t)))
  (check (equal (optional-demo 1 2 nil) '(1 2 nil t)))          ; SUPPLIED-P distinguishes NIL from absent
  (setf *default-evaluations* 0)
  (counted-default) (counted-default)
  (check (= *default-evaluations* 2))                           ; evaluated per call, not once
  (check (eql (counted-default 99) 99))
  (check (= *default-evaluations* 2))                           ; not evaluated when supplied
  ;; &key
  (check (equal (key-demo) '(1 2 nil 3)))
  (check (equal (key-demo :x 5) '(5 10 nil 3)))
  (check (equal (key-demo :y 7) '(1 7 t 3)))
  (check (equal (key-demo :zed 9) '(1 2 nil 9)))
  (check (equal (key-demo :y nil) '(1 nil t 3)))
  (check (equal (key-demo :x 1 :x 2) '(1 2 nil 3)))             ; the FIRST of a repeated key wins
  (check (equal (key-demo :y 1 :x 5) '(5 1 t 3)))               ; order of keys is free
  ;; &rest and &key together: the list keeps the keywords
  (check (equal (rest-key-demo :a 1 :b 2) '(1 (:a 1 :b 2))))
  (check (equal (rest-key-demo) '(nil nil)))
  ;; &aux: local variables with initial forms, left to right
  (check (equal (aux-demo 3) '(9 27))))

(deftest test-argument-count-errors
  (flet ((signals-program-error (function &rest arguments)
           (handler-case (progn (apply #'call-with-list function arguments) nil)
             (program-error () t))))
    (check (signals-program-error #'optional-demo))                       ; too few
    (check (signals-program-error #'optional-demo 1 2 3 4))               ; too many
    (check (signals-program-error #'key-demo :x))                         ; odd keyword list
    (check (signals-program-error #'key-demo :bogus 1))                   ; unknown key
    (check (not (signals-program-error #'key-demo :bogus 1 :allow-other-keys t)))
    (check (not (signals-program-error #'rest-key-demo :anything 1)))     ; &allow-other-keys
    (check (signals-program-error #'aux-demo))                            ; &aux takes no argument
    (check (signals-program-error #'aux-demo 1 2))))
```

The errors are all `program-error`s: too few or too many arguments, an odd keyword list, an unknown keyword (unless `&allow-other-keys` in the lambda list or `:allow-other-keys t` in the call), and arguments given to a function whose only extra variables are `&aux`.

## 15.8 Multiple values

```lisp
;;; [tested] lisp/ch15-functions.lisp
(defun naive-wrapper (function log)
  "Wraps FUNCTION and logs, but returns only the FIRST value."
  (lambda (&rest arguments)
    (let ((result (apply function arguments)))
      (funcall log arguments (list result))
      result)))

(defun value-preserving-wrapper (function log)
  "Wraps FUNCTION and logs the argument list and ALL the values, and returns all of them."
  (lambda (&rest arguments)
    (let ((results (multiple-value-list (apply function arguments))))
      (funcall log arguments results)
      (values-list results))))
(deftest test-multiple-values
  (check (equal (multiple-value-list (values 1 2 3)) '(1 2 3)))
  (check (equal (multiple-value-list (values)) '()))
  (check (equal (multiple-value-list (floor 7 2)) '(3 1)))
  ;; MULTIPLE-VALUE-BIND: missing values are NIL, extra values are dropped
  (check (equal (multiple-value-bind (a b c) (values 1 2) (list a b c)) '(1 2 nil)))
  (check (equal (multiple-value-bind (a) (values 1 2 3) (list a)) '(1)))
  (check (eql (nth-value 1 (floor 7 2)) 1))
  (check (null (nth-value 5 (floor 7 2))))
  ;; where only the first value survives
  (check (equal (list (floor 7 2)) '(3)))
  (check (eql (let ((x (floor 7 2))) x) 3))
  (check (equal (multiple-value-list (prog1 (values 1 2) 3)) '(1)))      ; PROG1 returns one value
  (check (equal (multiple-value-list (multiple-value-prog1 (values 1 2) 3)) '(1 2)))
  (check (equal (multiple-value-list (or (values 1 2) 3)) '(1)))         ; a non-last form of OR
  (check (equal (multiple-value-list (or nil (values 1 2))) '(1 2)))     ; the LAST form passes all
  (check (equal (multiple-value-list (if t (values 1 2) 3)) '(1 2)))
  (check (equal (multiple-value-list (progn 0 (values 1 2))) '(1 2)))
  (check (equal (multiple-value-list (funcall #'floor 7 2)) '(3 1)))
  (check (equal (multiple-value-call #'list (values 1 2) (values 3 4)) '(1 2 3 4)))
  ;; the limits are implementation-dependent but have standard minimums
  (check (>= multiple-values-limit 20))
  (check (>= call-arguments-limit 50))
  ;; a wrapper that forgets the secondary values breaks callers; the other one does not
  (let ((log '()))
    (flet ((record (arguments results) (push (list arguments results) log)))
      (let ((naive (naive-wrapper #'floor #'record))
            (good (value-preserving-wrapper #'floor #'record)))
        (check (equal (multiple-value-list (funcall naive 7 2)) '(3)))
        (check (equal (multiple-value-list (funcall good 7 2)) '(3 1)))
        (check (equal (multiple-value-list (funcall (value-preserving-wrapper #'values #'record)))
                      '()))                                              ; zero values survive too
        (check (equal (first (reverse log)) '((7 2) (3))))
        (check (equal (second (reverse log)) '((7 2) (3 1))))))))
```

The wrapper pair is the lesson. `naive-wrapper` stores the result in a `let` variable, which keeps only the first value; the caller of the wrapped function silently loses the others. `value-preserving-wrapper` captures *all* values with `multiple-value-list` and returns them with `values-list`, and it keeps even *zero* values. The same loss occurs in `prog1` (use `multiple-value-prog1`), in every non-final form of `or`, in `setf` of a place, and in the argument position of a function call; the tests check each. The standard guarantees at least 20 values per call and 50 arguments per call; SBCL allows far more.

## 15.9 Functions as objects

```lisp
;;; [tested] lisp/ch15-functions.lisp
(deftest test-functions-are-objects
  (check (functionp #'car))
  (check (functionp (lambda (x) x)))
  (check (not (functionp 'car)))                       ; a SYMBOL is not a function...
  (check (eql (funcall 'car '(1 2)) 1))                ; ...but FUNCALL accepts one
  (check (eq (symbol-function 'car) #'car))
  (check (eq (fdefinition 'car) #'car))
  (check (functionp (fdefinition '(setf car))))        ; SETF functions have names too
  (check (eq #'car #'car))
  (check (not (eq (lambda (x) x) (lambda (x) x))))     ; two separate closures
  (check (equal (mapcar #'funcall (list #'1+ #'1- #'abs) '(1 1 -5)) '(2 0 5)))
  ;; changing a global function changes the callers that go through its name
  (with-scratch-package (p)
    (let ((name (intern "F" p)))
      (setf (fdefinition name) (lambda () :old))
      (let ((caller (compile nil `(lambda () (,name)))))
        (check (eq (funcall caller) :old))
        (setf (fdefinition name) (lambda () :new))
        (check (eq (funcall caller) :new))
        (fmakunbound name)
        (check (handler-case (progn (funcall caller) nil) (undefined-function () t)))))))
```

A *symbol* is not a function, although `funcall` and `apply` accept one and use its function cell (Chapter 12). `symbol-function` and `fdefinition` return the function object; `fdefinition` also accepts `(setf name)` names. The last test shows that a caller compiled earlier reaches a function **through its name**, so replacing the definition changes what the caller does, and removing it makes the call an `undefined-function` error. The exceptions are calls the compiler has inlined, and (see §15.12) some self-calls.

## 15.10 The mapping and reducing functions

```lisp
;;; [tested] lisp/ch15-functions.lisp
(defun call-counting (function)
  "Returns (values WRAPPED COUNTER): WRAPPED calls FUNCTION; (funcall COUNTER) says how often."
  (let ((count 0))
    (values (lambda (&rest arguments) (incf count) (apply function arguments))
            (lambda () count))))

(defun fold-left (function initial list)
  "A model of REDUCE: ((initial f x1) f x2) ... written as a loop."
  (let ((accumulator initial))
    (dolist (x list accumulator)
      (setf accumulator (funcall function accumulator x)))))

(defun fold-right (function initial list)
  "A model of REDUCE :FROM-END T: x1 f (x2 f (... (xn f initial)))."
  (if (null list)
      initial
      (funcall function (first list) (fold-right function initial (rest list)))))
(deftest test-the-mapping-and-reducing-functions
  ;; the shortest list decides
  (check (equal (mapcar #'+ '(1 2 3) '(10 20)) '(11 22)))
  (check (equal (mapcar #'list '(1 2) '(a b) '(x y)) '((1 a x) (2 b y))))
  ;; MAPC returns its FIRST list argument; MAPLIST walks the conses
  (check (let ((seen '())) (equal (mapc (lambda (x) (push x seen)) '(1 2)) '(1 2))))
  (check (equal (maplist #'length '(a b c)) '(3 2 1)))
  ;; MAPCAN splices the results with NCONC, so it DESTROYS the lists the function returns
  (let ((a (list 1)) (b (list 2)))
    (check (equal (mapcan (lambda (x) (if (eq x :a) a b)) '(:a :b)) '(1 2)))
    (check (equal a '(1 2))))                          ; A was modified
  (check (equal (mapcan (lambda (x) (list x x)) '(1 2)) '(1 1 2 2)))   ; fresh lists are fine
  ;; REDUCE: what is called, and in which order
  (check (equal (reduce #'list '(1 2 3)) '((1 2) 3)))
  (check (equal (reduce #'list '(1 2 3) :from-end t) '(1 (2 3))))
  (check (equal (reduce #'list '(1 2 3) :initial-value 0) '(((0 1) 2) 3)))
  (check (equal (reduce #'list '(1 2 3) :initial-value 0 :from-end t) '(1 (2 (3 0)))))
  (check (eql (reduce #'list '(7)) 7))                 ; ONE element: the function is NOT called
  (check (eql (reduce #'+ nil) 0))                     ; EMPTY: called with no arguments
  (check (handler-case (progn (call-with-list #'reduce #'- nil) nil) (error () t)))   ; (-) is an error
  (check (eql (reduce #'+ '((1) (2) (3)) :key #'car) 6))
  ;; the short-circuiting predicates stop at the first decisive element
  (multiple-value-bind (counted counter) (call-counting #'evenp)
    (check (some counted '(1 3 4 5 6 7)))
    (check (= (funcall counter) 3)))
  (multiple-value-bind (counted counter) (call-counting #'oddp)
    (check (not (every counted '(1 3 4 5 7))))
    (check (= (funcall counter) 3)))
  (check (eq (every #'evenp nil) t))
  (check (null (some #'evenp nil))))

(deftest test-sequence-functions-against-models
  (check (for-all ((l (lambda (rng) (random-int-list rng 9 9))))
           (and (equal (mapcar #'1+ l) (loop for x in l collect (1+ x)))
                (equal (remove-if #'evenp l) (loop for x in l unless (evenp x) collect x))
                (equal (remove-if-not #'evenp l) (loop for x in l when (evenp x) collect x))
                (eql (count-if #'evenp l) (loop for x in l count (evenp x)))
                (eql (find-if #'evenp l) (loop for x in l when (evenp x) return x))
                (eql (position-if #'evenp l) (loop for x in l for i from 0 when (evenp x) return i))
                (eq (and (some #'evenp l) t) (and (loop for x in l thereis (evenp x)) t))
                (eq (every #'evenp l) (loop for x in l always (evenp x)))
                (eql (reduce #'+ l) (loop for x in l sum x)))))
  ;; REDUCE against the two models, with a function that is NOT associative
  (check (for-all ((l (lambda (rng) (random-int-list rng 7 9)))
                    (init (gen-integer 0 9)))
           (let ((f (lambda (a b) (list a b))))
             (and (equal (reduce f l :initial-value init) (fold-left f init l))
                  (equal (reduce f l :initial-value init :from-end t) (fold-right f init l))
                  (or (null l) (equal (reduce f l) (fold-left f (first l) (rest l))))
                  (or (null l) (equal (reduce f l :from-end t)
                                      (let ((r (reverse l)))
                                        (fold-right f (first r) (reverse (rest r))))))))))
  ;; with an associative function the direction does not matter
  (check (for-all ((l (lambda (rng) (random-int-list rng 9 9))))
           (equal (reduce #'+ l) (reduce #'+ l :from-end t))))
  ;; mapcar and mapc visit the same elements in the same order
  (check (for-all ((l (lambda (rng) (random-int-list rng))))
           (let ((a '()) (b '()))
             (mapcar (lambda (x) (push x a) x) l)
             (mapc (lambda (x) (push x b)) l)
             (equal a b)))))
```

The first test records the facts that are not obvious from the names. The shortest list decides how many times `mapcar` calls its function. `mapc` returns its *first list argument*. `maplist` gives the function the successive *tails*. **`mapcan` splices the results with `nconc`**, so if the function returns a list it did not just create, that list is destroyed (here `a` becomes `(1 2)`); never return a constant or a shared list from a `mapcan` function. (An experiment in which the function returned the *same* list for two elements did not finish in SBCL within the time limit, so no test of it is included; I did not investigate the cause and rely on the general rule above.) `reduce` calls its function with *no arguments* on an empty list and not at all on a one-element list, which is why `(reduce #'- nil)` is an error and `(reduce #'+ nil)` is `0`.

The second test checks each function against a model written as a loop, and `reduce` against two hand-written folds (`fold-left`, `fold-right`) using a function that records its arguments, so that the *order and grouping* of the calls is tested, not just the final sum.

## 15.11 Composition and partial application

```lisp
;;; [tested] lisp/ch15-functions.lisp
(defun compose (&rest functions)
  "A function applying FUNCTIONS right to left: (compose f g) is x -> f(g(x)). The rightmost
function may take any arguments; every other function receives the one value before it.
(compose) is the identity function."
  (if (null functions)
      #'identity
      (let ((reversed (reverse functions)))
        (lambda (&rest arguments)
          (let ((result (apply (first reversed) arguments)))
            (dolist (function (rest reversed) result)
              (setf result (funcall function result))))))))

(defun curry (function &rest leading)
  "Fix the first arguments of FUNCTION."
  (lambda (&rest more) (apply function (append leading more))))

(defun rcurry (function &rest trailing)
  "Fix the last arguments of FUNCTION."
  (lambda (&rest more) (apply function (append more trailing))))

(defun flip (function)
  "Swap the two arguments of a binary FUNCTION."
  (lambda (a b) (funcall function b a)))

(defun juxt (&rest functions)
  "A function returning the list of every function's result on the same arguments."
  (lambda (&rest arguments)
    (mapcar (lambda (function) (apply function arguments)) functions)))

(defparameter *unary-pool*
  (list #'1+ #'1- #'abs (lambda (x) (* 2 x)) (lambda (x) (- x)) (lambda (x) (mod x 7)) #'identity)
  "Total unary functions on integers, for law tests.")

(defun gen-unary-function ()
  (lambda (rng) (nth (random-below rng (length *unary-pool*)) *unary-pool*)))
(deftest test-composition-and-partial-application
  (check (eql (funcall (compose #'1+ #'abs) -5) 6))               ; right to left
  (check (eql (funcall (compose #'abs #'1+) -5) 4))
  (check (eql (funcall (compose) 7) 7))
  (check (eql (funcall (compose #'1+ #'+) 1 2 3) 7))              ; the rightmost takes all arguments
  (check (eql (funcall (curry #'+ 10) 5) 15))
  (check (eql (funcall (curry #'- 10) 3) 7))
  (check (eql (funcall (rcurry #'- 10) 3) -7))
  (check (eql (funcall (flip #'-) 1 10) 9))
  (check (equal (funcall (juxt #'1+ #'1- #'list) 5) '(6 4 (5))))
  (check (equal (funcall (curry #'list 1 2)) '(1 2)))
  ;; the laws, on random functions and inputs
  (check (for-all ((f (gen-unary-function)) (g (gen-unary-function)) (h (gen-unary-function))
                   (x (gen-integer -20 20)))
           (and (eql (funcall (compose f (compose g h)) x)
                     (funcall (compose (compose f g) h) x))        ; associativity
                (eql (funcall (compose f #'identity) x) (funcall f x))   ; right identity
                (eql (funcall (compose #'identity f) x) (funcall f x))   ; left identity
                (eql (funcall (compose f g h) x) (funcall f (funcall g (funcall h x))))
                (eql (funcall (compose f) x) (funcall f x)))))
  (check (for-all ((a (gen-integer -9 9)) (b (gen-integer -9 9)) (c (gen-integer -9 9)))
           (and (eql (funcall (curry #'- a) b) (- a b))
                (eql (funcall (rcurry #'- a) b) (- b a))
                (eql (funcall (flip (flip #'-)) a b) (- a b))      ; flip is an involution
                (eql (funcall (flip #'-) a b) (- b a))
                (equal (funcall (curry #'list a b) c) (list a b c))
                (equal (funcall (juxt #'+ #'-) a b) (list (+ a b) (- a b)))))))
```

The laws are properties over random functions chosen from a pool of seven total unary functions on integers and random inputs: associativity, both identities, the equation `(compose f g h) = f(g(h x))`, `flip` as an involution, and the defining equations of `curry`, `rcurry`, and `juxt`. Note what `compose` does *not* preserve: it passes a single value from one function to the next, so a function that returns several values loses all but the first as soon as it is composed (Exercise 4 fixes the leftmost one).

## 15.12 Memoization

```lisp
;;; [tested] lisp/ch15-functions.lisp
(defvar *ch15-fib-calls* 0)

(defun naive-fib (n)
  (incf *ch15-fib-calls*)
  (if (< n 2) n (+ (naive-fib (- n 1)) (naive-fib (- n 2)))))

(defun memoize (function &key (test 'equal))
  "A caching version of FUNCTION, keyed on the argument list. Valid only for functions
whose result depends on nothing but their arguments; only the FIRST value is cached."
  (let ((cache (make-hash-table :test test)))
    (lambda (&rest arguments)
      (multiple-value-bind (value found) (gethash arguments cache)
        (if found
            value
            (setf (gethash arguments cache) (apply function arguments)))))))

(defun memoize-open (step &key (test 'equal))
  "Memoize a function written in OPEN-RECURSION style: STEP takes the function to recurse
through as its FIRST argument. The recursive calls go through the cache because the memoized
function is what is passed in, whatever the compiler does with self-calls."
  (let ((cache (make-hash-table :test test)) (memoized nil))
    (setf memoized
          (lambda (&rest arguments)
            (multiple-value-bind (value found) (gethash arguments cache)
              (if found
                  value
                  (setf (gethash arguments cache)
                        (apply step memoized arguments))))))
    memoized))

(defun fib-step (self n)
  (incf *ch15-fib-calls*)
  (if (< n 2) n (+ (funcall self (- n 1)) (funcall self (- n 2)))))
```

`memoize` stores results in a hash table keyed by the argument *list*, compared with `equal`. The tests establish several points that are easy to get wrong.

```lisp
;;; [tested] lisp/ch15-functions.lisp
(deftest test-memoization
  ;; the plain wrapper caches repeated calls
  (let* ((calls 0) (f (memoize (lambda (x) (incf calls) (* x x)))))
    (funcall f 9) (funcall f 9) (funcall f 3)
    (check (= calls 2)))
  ;; the unmemoized recursion makes 21891 calls for fib(20): calls(n) = 2*fib(n+1) - 1
  (setf *ch15-fib-calls* 0)
  (check (= (naive-fib 20) 6765))
  (check (= *ch15-fib-calls* 21891))
  ;; a recursive function that is LOCAL (LABELS) cannot be memoized from outside: the inner
  ;; calls refer to the local function, never to the wrapper. This is guaranteed.
  (let ((calls 0))
    (labels ((fib (n) (incf calls) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2))))))
      (let ((wrapped (memoize #'fib)))
        (check (= (funcall wrapped 20) 6765))
        (check (= calls 21891)))))
  ;; Replacing a GLOBAL function's definition does reach the inner calls on SBCL, because
  ;; SBCL compiles a self-call in DEFUN as a call through the name. The standard allows a
  ;; compiler to optimize such self-calls (HyperSpec 3.2.2.3), so this is SBCL's behavior.
  (let ((original (fdefinition 'naive-fib)))
    (unwind-protect
         (progn (setf *ch15-fib-calls* 0)
                (setf (fdefinition 'naive-fib) (memoize original))
                (check (= (naive-fib 20) 6765))
                (check (= *ch15-fib-calls* 21)))              ; each of fib(0)..fib(20) once
      (setf (fdefinition 'naive-fib) original)))
  ;; the open-recursion style does not depend on the compiler at all
  (let ((memo (memoize-open #'fib-step)))
    (setf *ch15-fib-calls* 0)
    (check (= (funcall memo 20) 6765))
    (check (= *ch15-fib-calls* 21))
    (check (= (funcall memo 80) 23416728348467685))
    (check (= *ch15-fib-calls* 81))                           ; 21 + 60 new values
    (check (= (funcall memo 20) 6765))
    (check (= *ch15-fib-calls* 81)))                          ; a cache hit
  ;; keys: EQUAL compares strings by content, EQL does not; EQUALP also ignores case
  (let ((counter 0))
    (let ((by-equal (memoize (lambda (s) (incf counter) (length s))))
          (by-eql (memoize (lambda (s) (incf counter) (length s)) :test 'eql))
          (by-equalp (memoize (lambda (s) (incf counter) (length s)) :test 'equalp)))
      (funcall by-equal (copy-seq "ab")) (funcall by-equal (copy-seq "ab"))
      (check (= counter 1))
      (setf counter 0)
      (funcall by-eql (copy-seq "ab")) (funcall by-eql (copy-seq "ab"))
      (check (= counter 2))                                ; (list "ab") is a new object each time
      (setf counter 0)
      (funcall by-equalp (copy-seq "Ab")) (funcall by-equalp (copy-seq "aB"))
      (check (= counter 1))))
  ;; only the first value survives, even on the call that computes it: SETF returns one value
  (let ((f (memoize #'floor)))
    (check (equal (multiple-value-list (funcall f 7 2)) '(3)))
    (check (equal (multiple-value-list (funcall f 7 2)) '(3)))
    (check (equal (multiple-value-list (floor 7 2)) '(3 1)))))        ; the original has both
```

1. The unmemoized recursion makes **21,891** calls for `fib(20)`, which is `2·fib(21) − 1`; with a cache each of the 21 values is computed once.
2. A *local* recursive function (`labels`) cannot be memoized from outside: its recursive calls refer to the local function and never to the wrapper, so the wrapped version still makes 21,891 calls. The standard guarantees this.
3. Replacing a *global* function's definition with its memoized version **does** speed up the recursion in SBCL, because a self-call in a `defun` goes through the function's name (21 calls). The standard permits a compiler to optimize such self-calls so that this would not work (HyperSpec 3.2.2.3); the test records SBCL's behavior, and passes in both `load` and `compile-file` modes.
4. The portable method is **open recursion**: write the function so that it receives the function to recurse through (`fib-step`), and let `memoize-open` pass it the memoized function. The call counts (21 for `fib(20)`, then 81 in total after `fib(80)`, then no change for a repeat) do not depend on the compiler.
5. The cache key matters: `equal` compares strings by content, `eql` does not, and `equalp` also ignores case.
6. The cached function returns **only the first value**, *even on the call that computes it*, because the `setf` that stores the result returns one value. The first version of this test expected both values on the first call and failed.

## 15.13 Promises and lazy streams

A promise delays a computation until it is needed and remembers the result. `delay` has to be a macro: a function would evaluate its argument before it was called. The last check of the first test shows exactly that, with an eager function and the macro side by side. Everything else is an ordinary function on a structure.

```lisp
;;; [tested] lisp/ch15-functions.lisp
(defstruct (promise (:constructor make-promise (thunk)))
  "A delayed computation: THUNK until it has run, then its VALUE."
  thunk (value nil) (done nil))

(defmacro delay (&body body)
  "A promise for BODY. BODY is not evaluated now; it is evaluated by FORCE, at most once."
  `(make-promise (lambda () ,@body)))

(defun force (promise)
  "The value of PROMISE: evaluate its body on the first call, remember the result."
  (unless (promise-done promise)
    (let ((value (funcall (promise-thunk promise))))
      (setf (promise-value promise) value
            (promise-done promise) t
            (promise-thunk promise) nil)))          ; let go of the captured environment
  (promise-value promise))

(defmacro lazy-cons (head tail)
  "A stream cell: HEAD now, TAIL delayed."
  `(cons ,head (delay ,tail)))

(defun lazy-car (stream) (car stream))
(defun lazy-cdr (stream) (force (cdr stream)))

(defun lazy-from (n)
  "The infinite stream N, N+1, N+2, ..."
  (lazy-cons n (lazy-from (1+ n))))

(defun lazy-take (n stream)
  "The first N elements of STREAM. The tail is forced only when another element is still needed."
  (loop for i from 1 to n
        while stream
        collect (lazy-car stream)
        do (when (< i n)
             (setf stream (lazy-cdr stream)))))

(defun lazy-map (function stream)
  (when stream
    (lazy-cons (funcall function (lazy-car stream))
               (lazy-map function (lazy-cdr stream)))))

(defun lazy-filter (predicate stream)
  (loop while (and stream (not (funcall predicate (lazy-car stream))))
        do (setf stream (lazy-cdr stream)))
  (when stream
    (lazy-cons (lazy-car stream)
               (lazy-filter predicate (lazy-cdr stream)))))

(defun lazy-sieve (stream)
  "The Sieve of Eratosthenes on a stream of integers starting with a prime."
  (let ((prime (lazy-car stream)))
    (lazy-cons prime
               (lazy-sieve (lazy-filter (lambda (n) (plusp (mod n prime)))
                                        (lazy-cdr stream))))))
(deftest test-promises
  (let* ((evaluations 0) (p (delay (incf evaluations) :result)))
    (check (= evaluations 0))                          ; nothing yet
    (check (eq (force p) :result))
    (check (eq (force p) :result))
    (check (= evaluations 1)))                         ; exactly once
  ;; after the first FORCE the thunk (and the environment it captured) is released
  (let ((p (delay :v)))
    (force p)
    (check (null (promise-thunk p))))
  ;; the body can be forced for its value even if it is NIL, and runs once
  (let* ((n 0) (p (delay (incf n) nil)))
    (force p) (force p)
    (check (= n 1)))
  ;; an ERROR inside is not cached: nothing was stored, so the next FORCE tries again
  (let* ((attempts 0) (p (delay (incf attempts) (error "no"))))
    (check (handler-case (progn (force p) nil) (error () t)))
    (check (handler-case (progn (force p) nil) (error () t)))
    (check (= attempts 2)))
  ;; why DELAY must be a macro: a function would evaluate its argument first
  (let ((evaluated nil))
    (flet ((eager-delay (value) (lambda () value)))
      (eager-delay (setf evaluated t)))
    (check evaluated)
    (setf evaluated nil)
    (delay (setf evaluated t))
    (check (not evaluated))))

(deftest test-lazy-streams
  (check (equal (lazy-take 5 (lazy-from 1)) '(1 2 3 4 5)))
  (check (equal (lazy-take 0 (lazy-from 1)) '()))
  (check (equal (lazy-take 5 (lazy-filter #'evenp (lazy-map (lambda (x) (* x x)) (lazy-from 1))))
                '(4 16 36 64 100)))
  (check (equal (lazy-take 10 (lazy-sieve (lazy-from 2))) '(2 3 5 7 11 13 17 19 23 29)))
  ;; laziness: exactly the demanded prefix is computed
  (let ((computed 0))
    (lazy-take 3 (lazy-map (lambda (x) (incf computed) x) (lazy-from 1)))
    (check (= computed 3)))
  ;; the cells are shared: asking again does not recompute
  (let* ((computed 0)
         (stream (lazy-map (lambda (x) (incf computed) x) (lazy-from 1))))
    (lazy-take 4 stream)
    (lazy-take 4 stream)
    (check (= computed 4)))
  ;; against a model: the first N of f(k), f(k+1), ...
  (check (for-all ((k (gen-integer 0 9)) (n (gen-integer 0 12)))
           (equal (lazy-take n (lazy-map (lambda (x) (* 3 x)) (lazy-from k)))
                  (loop for i from k repeat n collect (* 3 i)))))
  (check (for-all ((n (gen-integer 0 12)))
           (equal (lazy-take n (lazy-filter #'oddp (lazy-from 0)))
                  (loop for i from 1 by 2 repeat n collect i)))))
```

The tests establish exactly-once evaluation (including when the value is `nil`), that an *error* inside a promise is not cached (the next `force` tries again), that the demanded prefix is exactly what is computed, that asking again does not recompute (the cells are shared), the Sieve of Eratosthenes as a stream of primes, and, against loop models on random sizes, `lazy-map` and `lazy-filter`.

## 15.14 Tail calls

A **tail call** is a call whose result is returned unchanged by the caller. The standard does **not** require an implementation to run tail calls in constant stack space. SBCL does, in compiled code, at the default policy and any policy with `debug` below 3. The test runs two recursions three and two million calls deep, which would exhaust the default control stack if each call kept a frame; both finish. I did not test other optimization policies, nor any other implementation, and I did not include a test that *exhausts* the stack (it would print diagnostics from the runtime). For code that must work everywhere, use a loop or a trampoline (Exercise 8).

```lisp
;;; [tested] lisp/ch15-functions.lisp
(defun count-down (n)
  "A self tail call: the recursive call is the last thing the function does."
  (if (zerop n) :done (count-down (1- n))))

(defun sum-to-accumulating (n accumulator)
  (if (zerop n) accumulator (sum-to-accumulating (1- n) (+ accumulator n))))

(deftest test-tail-calls-in-sbcl
  ;; The standard does NOT require tail-call elimination. SBCL performs it for calls in tail
  ;; position when debug is below 3 (the default is 1), so these deep recursions run in constant
  ;; stack. In an implementation without it they would exhaust the stack; the expectation
  ;; here is SBCL's.
  (check (eq (count-down 3000000) :done))
  (check (= (sum-to-accumulating 2000000 0) (/ (* 2000000 2000001) 2))))
```

## 15.15 Correctness

* **Lambda lists and multiple values:** each rule in §15.4 is a test of one call with a hand-computed result, and the error cases are `program-error`s signalled through an apply the compiler cannot inspect.
* **Mapping and reducing:** loops written independently of the standard functions serve as models for 400 random lists each; `reduce` is checked against both folds with a function that is not associative.
* **Composition and currying:** the monoid laws are properties over random functions and inputs.
* **Memoization:** the counts of calls are exact (21,891, 21, 81), and the SBCL-specific one is labeled and tested in both build modes.
* **Promises and streams:** laziness is tested by counting evaluations, not by looking at results.
* **Not covered:** `ftype` and `type` declarations of function types (SBCL checks them at `safety 1`, but I did not test it); `declaim inline` semantics; `&environment`; `defgeneric` lambda lists (Chapter 19); `compiler-macro` (a later chapter); thread safety of the cache and of `force`, both unsynchronized; and every behavior of other implementations.

## 15.16 Complexity

| Operation | Cost |
|---|---|
| calling a function with *n* arguments, binding keywords | O(n) for required and optional; O(k·m) for *k* keywords searched in *m* argument pairs |
| `mapcar`, `reduce`, `remove-if` on a list of *n* | O(n) calls of the function; O(n) new cells for `mapcar` and `remove-if` |
| `some`, `every` | O(position of the first decisive element) |
| `compose` of *k* functions | O(k) per call |
| `memoize`, per call | O(size of the argument list) for the hash plus the lookup; O(1) amortized |
| memoized `fib(n)` | O(n) calls, O(n) space; the unmemoized version makes 2·fib(n+1) − 1 calls, which is exponential |
| `lazy-take n` | O(n) forced cells |
| `lazy-sieve`, the *n*th prime | each candidate passes through the filters of all smaller primes found so far: well above linear, and not an efficient prime generator |

Stated from the algorithms and not measured, except the exact call counts of `fib`, which are tested.

## 15.17 Practical applications

Keyword arguments are the usual way to give a library function options. Multiple values return a result together with a status (`gethash` returns the value and whether it was found; `floor` the quotient and remainder; `parse-integer` the number and the position). Mapping and reducing replace most hand-written loops over lists. Composition and partial application build pipelines and callbacks (later chapters). Memoization turns exponential recursion into linear time for dynamic programming (Part VI). Promises and streams model infinite or expensive sequences and are the basis of lazy evaluation in languages such as Haskell.

## 15.18 Alternatives and comparisons

| Need | Tool | Note |
|---|---|---|
| a few optional settings | `&key` | self-documenting at the call site |
| one or two common optionals | `&optional` | positional; easy to confuse |
| a result plus a status | multiple values | no allocation; invisible to wrappers that forget them |
| the same, as one object | a list or structure | allocates; survives any wrapper |
| a loop over a list | `dolist`, `loop`, or `mapc` | `mapcar` and `reduce` when the result is the point |
| combining results of unknown order | `reduce` with an associative function | direction then does not matter |
| caching a pure function | `memoize`, `memoize-open` | hash table; unbounded unless limited (Exercise 5) |
| deferred computation, once | promise | not thread-safe as written |
| unbounded recursion depth | loop or trampoline | portable; tail-call elimination is not guaranteed |

## 15.19 Common mistakes

* **Expecting defaults to be evaluated when the function is defined.** They are evaluated at each call that omits the argument (tested).
* **Using `nil` as "not supplied".** Only a supplied-p variable can tell them apart (tested).
* **Repeating a keyword and expecting the last to win.** The first wins (tested).
* **Passing an odd number of keyword arguments, or an unknown keyword** (tested).
* **Losing values in a wrapper, a `prog1`, a non-final `or` form, or a `setf`** (all tested); use `multiple-value-list`, `multiple-value-prog1`, and `values-list`.
* **Memoizing a function that returns several values**: only the first is returned, even on the first call (tested).
* **Memoizing an impure function**: the cache returns what *was* true.
* **Returning a constant or shared list from a `mapcan` function** (tested for the shared case).
* **Calling `reduce` on a possibly empty list without `:initial-value`**: the function is called with no arguments.
* **Wrapping a `labels` function and expecting its inner calls to be cached** (tested).
* **Depending on SBCL's treatment of self-calls** for memoization, or on tail-call elimination, in code meant for other implementations (labeled).
* **Passing `#'name` where the name is later redefined and expecting the old definition**: `#'car` is the object at that moment; a caller that uses the *name* sees redefinitions (tested).
* **Forgetting that `delay` must be a macro.** A function evaluates its argument first (tested).
* **Thinking `force` caches a failure.** It does not (tested).

## 15.20 Macro Verdict

| Construct | Verdict |
|---|---|
| `compose`, `curry`, `rcurry`, `flip`, `juxt`, `memoize`, `memoize-open`, `force`, `lazy-take`, `lazy-map`, `lazy-filter`, `lazy-sieve`, the wrappers | **Functions.** They take their arguments as values; a macro would gain nothing, and would not be usable with `mapcar` or `apply`. |
| `delay` | **Macro earns its keep.** It must *not* evaluate its argument: the one thing a function cannot do (shown by the test with an eager function). The substance is the closure and the structure; the macro only wraps the body in a `lambda`. |
| `lazy-cons` | **Thin macro, justified by the same reason.** Its second argument must not be evaluated. |
| a `defmemo` macro | **Not warranted here.** `memoize-open` with a plain function does the job and works for any function, including local ones; a macro would hide the one design decision (open recursion) that makes memoization reliable. |

## 15.21 Exercises

1. **(Beginner)** Predict the results of `(optional-demo 5)`, `(key-demo :y 0)`, `(key-demo :zed 4 :x 2)`, `(rest-key-demo :a 1)`, `(aux-demo 2)`, and `(floor -7 2)`; then check.
2. **(Beginner)** Write `min-max`, returning the minimum and the maximum of a list of numbers in one pass (and two `nil`s for an empty list). Show that `(list (min-max ...))` keeps only the first value.
3. **(Intermediate)** Write `safe-mapcan`, which behaves like `mapcan` on fresh lists but does not destroy the lists the function returns.
4. **(Intermediate)** Write `compose-values`, which returns *all* the values of the leftmost function, and compare with `compose` on `floor`.
5. **(Intermediate)** Write `memoize-bounded`, a memoizer that keeps at most *n* results and evicts the oldest; test that it never exceeds the limit and recomputes an evicted entry.
6. **(Advanced)** Add `lazy-zip-with` and `lazy-iterate`, and define the Fibonacci numbers as a stream defined in terms of itself.
7. **(Advanced)** Write `curry-n`, which gathers arguments, any number per call, until a given arity is reached; test every way of splitting the arguments.
8. **(Advanced)** Write a **trampoline** so that mutually recursive functions run a million steps deep without relying on tail-call elimination.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 15.22 Further reading

* *Common Lisp HyperSpec*, sections 3.4 (Lambda Lists), 3.2.2.3 (semantic constraints on calls within the same file), 5.3 (multiple values), and the entries for `reduce`, `mapcan`, `apply`, `funcall`, `multiple-value-call`, and `fdefinition`.
* Steele, *Common Lisp the Language*, 2nd edition, chapters 5 and 7.
* Hughes, "Why Functional Programming Matters," *The Computer Journal* 32(2), 1989 (composition, laziness, and modularity).
* Michie, "'Memo' functions and machine learning," *Nature* 218, 1968 (the origin of memoization).
* Abelson and Sussman, *Structure and Interpretation of Computer Programs*, §3.5 (streams) and §1.2.1 (tail recursion).
* Friedman and Wise, "CONS should not evaluate its arguments," in *Automata, Languages and Programming*, 1976 (lazy `cons`).

## 15.23 Chapter summary

* A lambda list binds required, optional, rest, keyword, and auxiliary parameters in a fixed order; defaults are evaluated at each call that omits the argument, and the first of a repeated keyword wins.
* Multiple values are a separate channel: they are dropped by `let`, `prog1`, non-final `or`, `setf`, and every wrapper that stores a result in a variable. Use `multiple-value-list` to carry them.
* `reduce` is a left or right fold; it calls its function with no arguments on an empty list and not at all on a one-element list. `mapcan` destroys the lists its function returns.
* Composition is a monoid with `identity` as unit; currying and `flip` obey simple laws, all tested.
* Memoization needs a pure function, and a design in which recursive calls reach the cache; open recursion is the portable way, and wrapping a local function from outside cannot work.
* A promise is a thunk plus a cell; `delay` is a macro because its argument must not be evaluated; streams are cells with delayed tails.
* The standard does not guarantee tail-call elimination; SBCL does it at the default policy, and a trampoline is the portable alternative.

---

# Chapter 16: Macros I: Expansion and Backquote

## 16.1 Learning objectives

* explain a macro as an ordinary function from **forms to forms**, run **before** the program, and read the expansion of any macro call with `macroexpand-1`;
* say exactly what a macro receives (unevaluated forms, plus the whole form and an environment), and what it cannot know (run-time values);
* write templates with backquote, comma, and comma-at, and predict the result, including which cells may be shared;
* use `&body`, `&whole`, nested (destructuring) lambda lists, and `&environment`;
* state **what runs at which time** (read, compile, load, run) for `compile-file`, for `load` of a source file, and for an `eval-when` form, and show it by running a real file;
* write recursive macros, argue that their expansion terminates, and test them against the standard macros they imitate;
* recognize the first macro bug (variable capture) and test it.

## 16.2 Motivation

Chapter 12 listed the rules of evaluation, and one entry in that list was "a macro is rewritten into another form, and that form is evaluated instead". This chapter is about that entry. Everything the earlier chapters could do with *functions* (abstract a computation, name it, pass it around) cannot abstract the one thing a function call always does: evaluate its arguments before the function runs. A macro is the tool for the cases where that is wrong: control constructs (`when`, `or`, loops), binding constructs, and notations. The standard library is full of them (`when`, `unless`, `and`, `or`, `cond`, `case`, `dolist`, `loop`, `defun`, `setf`), and writing a few of them by hand, with tests that compare them to the originals, is the best way to understand both the macros and the language.

## 16.3 Intuitive explanation

A function receives *values*. A macro receives *the text of its arguments, already read into data*, and returns *new text*; the compiler then compiles that text in place of the call.

```text
 (my-when (> x 0) (print x) (incf x))        <- what you wrote: a call of a macro
          |
          |  the MACRO FUNCTION runs now, at compile time,
          |  on the list  (my-when (> x 0) (print x) (incf x))
          v
 (if (> x 0) (progn (print x) (incf x)))     <- the expansion: ordinary code
          |
          |  compiled; runs when the program runs
          v
 ... a value
```

```mermaid
flowchart LR
    SRC["source text"] -- "READ (reader macros)" --> FORMS["forms (data)"]
    FORMS -- "MACROEXPAND (macro functions run here)" --> EXP["expanded forms"]
    EXP -- "COMPILE" --> CODE["compiled code"]
    CODE -- "LOAD (top-level forms run)" --> LOADED["loaded program"]
    LOADED -- "CALL" --> RESULT["run time"]
```

So there are always **two programs**: the one that runs the macro (the compiler, working on code as data), and the one the macro produces. Nearly all confusion about macros is confusion about which one a given expression belongs to.

## 16.4 Formal definition

A **macro** is a name associated with a **macro function** of two arguments: the entire macro form, and an environment. It returns a form, the **expansion**. `(defmacro name lambda-list . body)` defines it, with the lambda list matched against the *cdr* of the macro form by **destructuring**, which may nest and may contain `&optional`, `&key`, `&rest`/`&body`, `&whole`, and `&environment`.

`macroexpand-1` calls the macro function once and returns the expansion and `t`, or the form and `nil` if its head is not a macro. `macroexpand` repeats until the head is not a macro. **Neither expands subforms.**

A **backquote template** is read as a form that, evaluated, builds a list: everything is literal except `,x` (insert the value of `x`) and `,@x` (insert the elements of the list `x`). The standard says only that the result must be `equal` to the one built by the obvious `list`, `cons`, and `append` calls; the exact code the reader produces is implementation-specific.

The **times** at which Lisp code can run are: **read time** (reader macros), **macroexpansion time**, **compile time** (everything `compile-file` evaluates: macro bodies, `eval-when (:compile-toplevel)`), **load time** (top-level forms when a fasl or source file is loaded), and **run time**.

## 16.5 Mathematical foundations

* **A macro is a partial function on forms.** Its domain is the set of forms with the macro's name at the head and matching structure; outside it the macro signals an error *at expansion time*. Expansion is a rewrite rule of a term-rewriting system whose terms are S-expressions.
* **Termination.** The full expansion of a form terminates if the rewriting has no infinite chain. For a recursive macro the usual argument is a **measure**: each expansion step calls the macro on a *shorter* argument list (`my-or` on `(rest forms)`), and the base cases (an empty or one-element list) produce no further macro calls. Tests check the finite fully expanded tree.
* **Evaluation order is preserved by construction.** A macro that places the argument forms in the expansion in their written order, each once, preserves left-to-right evaluation; moving or duplicating a form changes the order or the number of evaluations (the bugs of Chapter 17).
* **Backquote as a homomorphism.** A template denotes `append` of the pieces: a literal contributes a one-element list, `,x` contributes `(list x)`, and `,@x` contributes `x` itself, which is why the *last* spliced list can be shared rather than copied (tested).
* **Compile time is a different process from run time.** Values computed by a macro body exist only in the compiler, and cannot refer to run-time variables. The only information that crosses is the expansion, which is a form.

## 16.6 How it works: pseudocode

```text
EXPAND-ONCE(form, env):
    if form is not a cons or its first element is not a macro name in env: return (form, false)
    macro-function ← the macro function of that name in env
    return (CALL(macro-function, form, env), true)

EXPAND(form, env):       -- what MACROEXPAND does
    repeat: (form, expanded?) ← EXPAND-ONCE(form, env)  until not expanded?
    return form

COMPILE-FORM(form):      -- what the compiler does for a macro call
    form ← EXPAND(form)
    if form is a special form or a function call: compile it, calling COMPILE-FORM on each subform

MY-OR(forms):            -- a recursive macro
    if no forms:    return nil
    if one form:    return that form
    v ← fresh symbol
    return (let ((v FIRST)) (if v v (my-or REST...)))
```

## 16.7 Common Lisp implementation: first macros

`my-when` and `my-unless` are the first macros anyone writes; `&body` is `&rest` with the extra meaning "these are forms to execute", which editors use for indentation. `form-symbol-p`, `local-macro-p`, `whole-form`, and `destructure-demo` are demonstrations: each exhibits one thing a macro receives.

```lisp
;;; [tested] lisp/ch16-macros.lisp
(in-package :cs)
(defmacro my-when (test &body body)
  "Evaluate BODY if TEST is true; return its last value, or NIL."
  `(if ,test (progn ,@body)))

(defmacro my-unless (test &body body)
  "Evaluate BODY unless TEST is true."
  `(if ,test nil (progn ,@body)))

(defmacro form-symbol-p (form)
  "Expands to T if the FORM written as the argument is a symbol, else NIL. A demonstration
that a macro receives forms, not values: it can look at the text of its argument."
  (symbolp form))

(defmacro local-macro-p (name &environment environment)
  "Expands to T if NAME is a macro in the lexical environment of the call, else NIL."
  (and (macro-function name environment) t))

(defmacro whole-form (&whole form &rest arguments)
  "Expands to the quoted form of the call itself."
  (declare (ignore arguments))
  `',form)

(defmacro destructure-demo ((first &optional (second 0)) (&key (key :none)) &body body)
  "Nested lambda lists in a macro: the macro call's STRUCTURE is the syntax."
  `(list ',first ',second ',key ',body))
```

The first test shows that the expansion is data (compared with `equal`), the two values of `macroexpand-1`, that a macro function takes the whole form and an environment, that `macroexpand` does not look inside subforms, and that the arguments are *not* evaluated (a body that would signal an error is never run).

```lisp
;;; [tested] lisp/ch16-macros.lisp
(deftest test-a-macro-is-a-function-from-forms-to-forms
  ;; the expansion is data, and equal to what we wrote in the backquote
  (check (equal (macroexpand-1 '(my-when a b c)) '(if a (progn b c))))
  (check (equal (macroexpand-1 '(my-unless a b)) '(if a nil (progn b))))
  ;; MACROEXPAND-1 returns a second value: was it a macro form?
  (check (equal (multiple-value-list (macroexpand-1 '(my-when a b))) '((if a (progn b)) t)))
  (check (equal (multiple-value-list (macroexpand-1 '(+ 1 2))) '((+ 1 2) nil)))
  (check (equal (multiple-value-list (macroexpand-1 'x)) '(x nil)))
  ;; a macro function takes the whole FORM and an environment, and returns the expansion
  (let ((expander (macro-function 'my-when)))
    (check (functionp expander))
    (check (equal (funcall expander '(my-when test body) nil) '(if test (progn body)))))
  (check (null (macro-function 'car)))                       ; a function
  (check (null (macro-function 'if)))                        ; a special operator
  ;; MACROEXPAND repeats until the head is not a macro; MACROEXPAND-1 does one step
  (check (equal (macroexpand '(my-unless a b)) '(if a nil (progn b))))
  (check (equal (macroexpand-1 '(my-unless a b)) '(if a nil (progn b))))
  ;; neither looks inside subforms: a macro call nested in a function call is not expanded
  (check (equal (macroexpand '(list (my-when a b))) '(list (my-when a b))))
  ;; the arguments are NOT evaluated: a body that would signal an error is never run
  (check (null (my-when nil (error "never evaluated"))))
  (check (eq (my-unless nil :ran) :ran))
  (check (eql (my-when t 1 2 3) 3))
  (check (null (my-when nil 1))))

(deftest test-macros-see-forms-not-values
  (let ((y 1))
    (declare (ignorable y))
    (check (eq (form-symbol-p y) t))                          ; the form Y is a symbol
    (check (eq (form-symbol-p 5) nil))
    (check (eq (form-symbol-p (+ 1 2)) nil))                  ; a list, though its value is 3
    (check (eq (form-symbol-p 'y) nil)))                      ; (quote y) is a list
  ;; the call has been replaced by the macro's answer, before the program runs
  (check (eq (macroexpand-1 '(form-symbol-p y)) t))
  (check (equal (whole-form a (b c) :d) '(whole-form a (b c) :d)))
  (check (equal (destructure-demo (a b) (:key k) x y) '(a b k (x y))))
  (check (equal (destructure-demo (a) () x) '(a 0 :none (x))))
  ;; a call that does not match the lambda list is an error at EXPANSION time
  (check (handler-case (progn (macroexpand-1 '(destructure-demo a () x)) nil) (error () t)))
  (check (handler-case (progn (macroexpand-1 '(destructure-demo (a b c) () x)) nil) (error () t))))

(deftest test-the-environment-argument
  (check (eq (local-macro-p anything) nil))                   ; not a macro anywhere
  (check (eq (local-macro-p when) t))                         ; a global macro
  (check (eq (macrolet ((local-one () 1)) (local-macro-p local-one)) t))
  (check (eq (macrolet ((local-one () 1)) (local-macro-p other)) nil))
  ;; SBCL's package lock refuses to define a local macro named like a COMMON-LISP macro
  (check (eq (first (safe-eval-outcome (lambda () (eval '(macrolet ((when () 1)) 1))))) :error)))
```

The second test is the central fact of the chapter. `(form-symbol-p y)` is `t` because the macro sees the *form* `y`, a symbol, even though the variable has a value; `(form-symbol-p (+ 1 2))` is `nil` because the form is a list, even though its value is a number. A macro *cannot* ask what `y` is bound to: that does not exist until the program runs. The call is *replaced* by the macro's answer, so `(macroexpand-1 '(form-symbol-p y))` is the constant `t`. A call whose arguments do not match the macro's lambda list is an error at *expansion* time, before the program runs.

The third test uses `&environment`. A macro that expands subforms or asks about names must pass the environment it was given, because **local** macros (`macrolet`) exist only in it: `(local-macro-p local-one)` is true inside the `macrolet` that defines it and false outside. SBCL's package lock refuses to define a local macro named like a standard macro (the last check; the *standard* says it is undefined).

## 16.8 Backquote

```lisp
;;; [tested] lisp/ch16-macros.lisp
(deftest test-backquote
  (let ((x 1) (xs (list 2 3)) (y 'sym))
    ;; a template is quoted except for what is marked
    (check (equal `(a b c) '(a b c)))
    (check (equal `(a ,x b) '(a 1 b)))                        ; , inserts a VALUE
    (check (equal `(a ,xs b) '(a (2 3) b)))                   ; as ONE element
    (check (equal `(a ,@xs b) '(a 2 3 b)))                    ; ,@ splices the ELEMENTS
    (check (equal `(,@xs) '(2 3)))
    (check (equal `(,@xs ,@xs) '(2 3 2 3)))
    (check (equal `(a (b ,x) (c (d ,y))) '(a (b 1) (c (d sym)))))   ; nesting
    (check (equal `(a . ,x) '(a . 1)))                        ; in the cdr position
    (check (equal `(a ,@xs . ,x) '(a 2 3 . 1)))
    (check (equal `,x 1))
    (check (equal `(,x ,(+ x 1) ,(list x)) '(1 2 (1))))       ; any expression after a comma
    ;; the template is just a way to write LIST, CONS and APPEND calls
    (check (equal `(a ,x ,@xs) (append (list 'a x) xs)))
    (check (equal `(a ,x ,@xs b) (append (list 'a x) xs (list 'b)))))
  ;; ,@ needs a LIST; splicing NIL adds nothing
  (check (equal `(a ,@nil b) '(a b)))
  ;; (through SAFE-EVAL-OUTCOME: the compiler warns about the splice of a non-list)
  (check (eq (first (safe-eval-outcome (lambda () (eval '(let ((n 5)) `(a ,@n b)))))) :error))
  ;; the last ,@ may SHARE its list with the result (the standard permits it; SBCL does it)
  (let ((tail (list 8 9)))
    (check (eq (cdr `(a ,@tail)) tail))
    (check (not (eq (cdr `(a ,@tail b)) tail))))
  ;; ,. is the destructive splice: it may reuse the cells of a list nobody else holds
  (let ((fresh (list 1 2)))
    (check (equal `(a ,.fresh b) '(a 1 2 b))))
  ;; a COMMA outside a backquote is a reader error
  (check (handler-case (read-from-string "(a ,b)") (error () t))))
```

Three points are worth restating. `,x` inserts a value as **one** element and `,@x` inserts the **elements** of a list; confusing them is the commonest template bug (a `progn` whose body is a nested list tries to call the first form as a function). A template may have a dotted tail (`(a . ,x)`). And `,@` shares its list with the result when it is the last element of a template: `` `(a ,@tail) `` has `tail` itself as its cdr (the standard permits this, and SBCL does it; the test labels it), so a **destructive** operation on the result would change `tail`. `,.` is the destructive splice, allowed to reuse the cells of a list no one else holds.

Nested backquotes (a backquote inside a backquote, used when a macro writes another macro) are not covered here; the reference list at the end has the standard's section.

## 16.9 Comparing expansions: gensyms

Macros that need a temporary variable create one with `gensym`, which makes a fresh **uninterned** symbol (Chapter 12), so that no user symbol can be the same. Its name differs on every expansion, so `equal` cannot compare two expansions. `equal-modulo-gensyms` treats two forms as equal if they differ only in a consistent one-to-one renaming of uninterned symbols. The tests include the failures it must report: a name used inconsistently, two names for one, one name for two, and an interned symbol where an uninterned one was expected.

```lisp
;;; [tested] lisp/ch16-macros.lisp
(defun equal-modulo-gensyms (a b)
  "True if forms A and B are EQUAL once their uninterned symbols are matched one to one: the
right comparison for the expansion of a macro that uses GENSYM, whose names differ per call."
  (let ((mapping '()))
    (labels ((same (x y)
               (cond ((and (consp x) (consp y))
                      (and (same (car x) (car y)) (same (cdr x) (cdr y))))
                     ((and (symbolp x) (symbolp y) (null (symbol-package x)) (null (symbol-package y)))
                      (let ((pair (assoc x mapping)))
                        (cond (pair (eq (cdr pair) y))
                              ((rassoc y mapping) nil)               ; Y already stands for another
                              (t (push (cons x y) mapping) t))))
                     (t (equal x y)))))
      (same a b))))
(deftest test-equal-modulo-gensyms
  (let ((g1 (gensym)) (g2 (gensym)) (g3 (gensym)))
    (check (equal-modulo-gensyms `(let ((,g1 1)) ,g1) `(let ((,g2 1)) ,g2)))
    (check (equal-modulo-gensyms '(a b (c d)) '(a b (c d))))
    (check (not (equal-modulo-gensyms `(let ((,g1 1)) ,g1) `(let ((,g2 1)) ,g3))))   ; not consistent
    (check (not (equal-modulo-gensyms `(,g1 ,g2) `(,g3 ,g3))))                      ; two names, one
    (check (not (equal-modulo-gensyms `(,g1 ,g1) `(,g2 ,g3))))                      ; one name, two
    (check (not (equal-modulo-gensyms `(let ((,g1 1)) ,g1) '(let ((x 1)) x))))      ; interned vs not
    (check (not (equal-modulo-gensyms '(a b) '(a c))))
    (check (not (equal-modulo-gensyms '(a b) '(a b c))))
    (check (equal-modulo-gensyms nil nil))))
```

## 16.10 Control macros and recursive expansion

```lisp
;;; [tested] lisp/ch16-macros.lisp
(defmacro while (test &body body)
  "Repeat BODY while TEST is true; return NIL. (RETURN) leaves the loop."
  `(loop (unless ,test (return))
         ,@body))

(defmacro until (test &body body)
  "Repeat BODY until TEST is true; return NIL. TEST is checked before each pass."
  `(loop (when ,test (return))
         ,@body))

(defmacro my-or (&rest forms)
  "Return the first non-NIL value among FORMS, evaluating each at most once and stopping at the
first success. The last form is returned as it is (its values and tail position are kept)."
  (cond ((null forms) nil)
        ((null (rest forms)) (first forms))
        (t (let ((value (gensym "VALUE")))
             `(let ((,value ,(first forms)))
                (if ,value ,value (my-or ,@(rest forms))))))))

(defmacro my-and (&rest forms)
  (cond ((null forms) t)
        ((null (rest forms)) (first forms))
        (t `(if ,(first forms) (my-and ,@(rest forms)) nil))))

(defmacro my-cond (&rest clauses)
  (if (null clauses)
      nil
      (destructuring-bind ((test &rest body) &rest more) clauses
        (if body
            `(if ,test (progn ,@body) (my-cond ,@more))
            (let ((value (gensym "VALUE")))                      ; (test) alone returns TEST's value
              `(let ((,value ,test))
                 (if ,value ,value (my-cond ,@more))))))))

(defmacro naive-swap (a b)
  "WRONG: introduces a variable named TMP into the caller's code. Kept to be tested."
  `(let ((tmp ,a))
     (setf ,a ,b
           ,b tmp)))

(defmacro my-swap (a b)
  "Swap two VARIABLES. (For general places use ROTATEF: Chapter 23.)"
  (let ((tmp (gensym "TMP")))
    `(let ((,tmp ,a))
       (setf ,a ,b
             ,b ,tmp))))
```

`while` and `until` need to be macros because their test and body are evaluated *repeatedly*, which a function could do only if the caller wrapped both in `lambda`s. They expand into `loop`, which establishes a `nil` block, so a `(return)` in the body leaves the loop. `my-or`, `my-and`, and `my-cond` need to be macros because they must *not* evaluate their later arguments. `my-or` is the instructive one: it must test the value of a form **and** return it, without evaluating the form twice, so it binds the value to a gensym. Its expansion contains another call of `my-or` on the remaining forms, which the compiler expands in turn.

`naive-swap` is wrong on purpose. It introduces a variable called `tmp` into the caller's code, and if the caller has a variable of that name the macro captures it; `my-swap` uses a gensym. Chapter 17 treats capture, multiple evaluation, and `once-only` fully (and shows why neither is right for general places, for which the answer is `rotatef`).

```lisp
;;; [tested] lisp/ch16-macros.lisp
(defvar *ch16-trace* '())

(defun trace-form (tag value)
  "A form that records TAG when evaluated and then yields VALUE."
  `(progn (push ,tag *ch16-trace*) ,value))

(deftest test-while-and-until
  (let ((n 0) (seen '()))
    (while (< n 3) (push n seen) (incf n))
    (check (equal seen '(2 1 0)))
    (check (null (while nil (error "not run")))))
  (let ((n 0))
    (until (>= n 3) (incf n))
    (check (= n 3)))
  (let ((n 0))
    (check (null (until t (incf n))))
    (check (= n 0)))                                             ; the test is first
  ;; (RETURN) works because the expansion is a LOOP, which establishes a NIL block
  (let ((n 0))
    (while t (incf n) (when (= n 5) (return)))
    (check (= n 5)))
  ;; the test form is evaluated again on every pass, not once
  (let ((tests 0) (n 0))
    (while (progn (incf tests) (< n 4)) (incf n))
    (check (= tests 5)))
  (check (equal-modulo-gensyms (macroexpand-1 '(while a b c)) '(loop (unless a (return)) b c))))

(deftest test-recursive-macros
  ;; the expansions
  (check (null (macroexpand-1 '(my-or))))
  (check (eq (macroexpand-1 '(my-or a)) 'a))
  (check (equal-modulo-gensyms (macroexpand-1 '(my-or a b c))
                               (let ((g (gensym)))
                                 `(let ((,g a)) (if ,g ,g (my-or b c))))))
  (check (eq (macroexpand-1 '(my-and)) t))
  (check (equal (macroexpand-1 '(my-and a b c)) '(if a (my-and b c) nil)))
  (check (null (macroexpand-1 '(my-cond))))
  (check (equal (macroexpand-1 '(my-cond (a b) (c d))) '(if a (progn b) (my-cond (c d)))))
  ;; the full expansion is a finite tree: the recursion stops at the base case
  (check (equal (macroexpand '(my-and a)) 'a))
  ;; behavior: values, short-circuiting, and single evaluation
  (check (eq (my-or nil nil :c) :c))
  (check (null (my-or)))
  (check (eql (my-or nil 7) 7))
  (check (eq (my-and) t))
  (check (eql (my-and 1 2 3) 3))
  (check (null (my-and 1 nil 3)))
  (check (eq (my-cond ((= 1 2) :a) (nil) (t :c)) :c))
  (check (eql (my-cond ((+ 1 2))) 3))                          ; a clause with only a test
  (check (null (my-cond (nil 1))))
  (let ((count 0))
    (my-or nil (progn (incf count) nil) (progn (incf count) :x) (progn (incf count) :y))
    (check (= count 2)))                                       ; the third form is never evaluated
  ;; the last form keeps its multiple values (tail position)
  (check (equal (multiple-value-list (my-or nil (values 1 2))) '(1 2)))
  (check (equal (multiple-value-list (my-and t (values 1 2))) '(1 2)))
  ;; an inner temporary does not capture a user variable named like it (it is a gensym)
  (check (eql (let ((value 5)) (my-or nil value)) 5)))

(deftest test-recursive-macros-against-the-standard-ones
  ;; the same random forms through MY-OR/OR, MY-AND/AND, MY-COND/COND: same value, same trace
  (let ((*property-trials* 300))
    (flet ((run (operator forms)
             (setf *ch16-trace* '())
             (let ((value (eval `(,operator ,@forms))))
               (list value (reverse *ch16-trace*)))))
      (check (for-all ((spec (lambda (rng)
                               (loop for i below (random-below rng 6)
                                     collect (list i (nth (random-below rng 4) '(nil 1 2 :k)))))))
               (let ((forms (mapcar (lambda (s) (trace-form (first s) (second s))) spec)))
                 (and (equal (run 'my-or forms) (run 'or forms))
                      (equal (run 'my-and forms) (run 'and forms))))))
      (check (for-all ((spec (lambda (rng)
                               (loop for i below (random-below rng 5)
                                     collect (list i (nth (random-below rng 3) '(nil 1 2))
                                                   (random-below rng 2))))))
               (let ((clauses (mapcar (lambda (s)
                                        (list (trace-form (first s) (second s))
                                              (if (zerop (third s)) :body `(quote ,(first s)))))
                                      spec)))
                 (equal (run 'my-cond clauses) (run 'cond clauses))))))))

(deftest test-variable-capture-and-the-fix
  ;; the naive swap introduces TMP into the user's code; a user variable called TMP is captured
  (check (equal (let ((tmp 1) (other 2)) (naive-swap tmp other) (list tmp other)) '(1 2)))   ; NOT swapped
  (check (equal (let ((a 1) (b 2)) (naive-swap a b) (list a b)) '(2 1)))                      ; works until then
  ;; the gensym version has no such problem
  (check (equal (let ((tmp 1) (other 2)) (my-swap tmp other) (list tmp other)) '(2 1)))
  (check (equal-modulo-gensyms (macroexpand-1 '(my-swap a b))
                               (let ((g (gensym))) `(let ((,g a)) (setf a b b ,g)))))
  ;; two expansions use two different temporaries
  (let ((e1 (macroexpand-1 '(my-swap a b))) (e2 (macroexpand-1 '(my-swap a b))))
    (check (not (eq (first (first (second e1))) (first (first (second e2))))))))
```

The tests check, for each macro: the shape of the expansion (with `equal-modulo-gensyms` where a gensym occurs); termination (the fully expanded form is finite); the values; short-circuiting and single evaluation (a counter); that the last form keeps its multiple values (tail position); and that a user variable named `value` is not captured. Then comes the strongest test: on 300 random lists of forms, each of which records a trace when evaluated, `my-or`, `my-and`, and `my-cond` are compared with the standard `or`, `and`, and `cond`, requiring the same **value** and the same **trace** (so the same forms evaluated in the same order, and no others).

## 16.11 What runs when: a test with real files

The claims of §16.4 about times are tested by writing a Lisp file to a temporary location, compiling it, loading the fasl, and observing a log that the file's own forms write. The file contains a form for each time, a macro that records when it is expanded, and a function that uses the macro.

```lisp
;;; [tested] lisp/ch16-macros.lisp
(defvar *phase-log* '()
  "Records, in order, what ran at which time in the files of the phase tests.")

(defvar *temporary-counter* 0)

(defun call-with-temporary-source (source function)
  "Write SOURCE (a string) to a temporary file and call FUNCTION with its pathname and the
pathname of a fasl beside it. Both files are deleted afterwards."
  (let* ((stem (format nil "/tmp/cs-ch16-~D-~D" (get-universal-time) (incf *temporary-counter*)))
         (source-file (concatenate 'string stem ".lisp"))
         (fasl-file (concatenate 'string stem ".fasl")))
    (with-open-file (out source-file :direction :output :if-exists :supersede)
      (write-string source out))
    (unwind-protect (funcall function source-file fasl-file)
      (ignore-errors (delete-file source-file))
      (ignore-errors (delete-file fasl-file)))))

(defun compile-file-quietly (source-file fasl-file)
  "COMPILE-FILE with all output discarded. Returns (values FAILURE-P WARNINGS-P)."
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (multiple-value-bind (output warnings-p failure-p)
        (compile-file source-file :output-file fasl-file)
      (declare (ignore output))
      (values failure-p warnings-p))))

(defun load-quietly (file)
  (let ((*standard-output* (make-broadcast-stream))
        (*error-output* (make-broadcast-stream)))
    (load file)))

(defparameter *phase-source*
  "(in-package :cs)
(eval-when (:compile-toplevel) (push :compile-time-form *phase-log*))
(eval-when (:load-toplevel) (push :load-time-form *phase-log*))
(eval-when (:execute) (push :execute-form *phase-log*))
(defmacro ch16-phase-macro () (push :macro-expanded *phase-log*) 42)
(defun ch16-phase-function () (ch16-phase-macro))
(push :plain-toplevel *phase-log*)
"
  "A file whose forms run at different times, and say so.")

(defun forget-phase-definitions ()
  (dolist (name '(ch16-phase-macro ch16-phase-function))
    (fmakunbound name)))
```

```lisp
;;; [tested] lisp/ch16-macros.lisp
(deftest test-what-runs-when
  ;; COMPILE-FILE, then LOAD the fasl
  (forget-phase-definitions)
  (call-with-temporary-source
   *phase-source*
   (lambda (source fasl)
     (setf *phase-log* '())
     (multiple-value-bind (failure-p warnings-p) (compile-file-quietly source fasl)
       (check (not failure-p))
       (check (not warnings-p)))
     ;; compiling ran the :compile-toplevel form and EXPANDED the macro (inside the DEFUN);
     ;; it ran nothing else
     (check (equal (reverse *phase-log*) '(:compile-time-form :macro-expanded)))
     (setf *phase-log* '())
     (load-quietly fasl)
     ;; loading the fasl ran the :load-toplevel form and the plain top-level form; the macro
     ;; is NOT expanded again, because its expansion is already in the compiled code
     (check (equal (reverse *phase-log*) '(:load-time-form :plain-toplevel)))
     (check (eql (funcall 'ch16-phase-function) 42))
     (check (equal (reverse *phase-log*) '(:load-time-form :plain-toplevel))))) ; running: no expansion
  ;; LOAD of the SOURCE file: forms are evaluated one by one
  (forget-phase-definitions)
  (call-with-temporary-source
   *phase-source*
   (lambda (source fasl)
     (declare (ignore fasl))
     (setf *phase-log* '())
     (load-quietly source)
     (check (equal (reverse *phase-log*) '(:execute-form :macro-expanded :plain-toplevel)))
     (check (eql (funcall 'ch16-phase-function) 42))))
  (forget-phase-definitions))

(deftest test-temporary-files-are-removed
  (let ((paths nil))
    (call-with-temporary-source
     "(in-package :cs)"
     (lambda (source fasl)
       (compile-file-quietly source fasl)
       (setf paths (list source fasl))
       (check (probe-file source))
       (check (probe-file fasl))))
    (check (null (probe-file (first paths))))
    (check (null (probe-file (second paths)))))
  ;; also when the function signals an error
  (let ((path nil))
    (ignore-errors
     (call-with-temporary-source "x" (lambda (source fasl) (declare (ignore fasl))
                                       (setf path source) (error "boom"))))
    (check (and path (null (probe-file path))))))

(deftest test-a-helper-needs-eval-when-for-the-file-compiler
  (let ((without "(in-package :cs)
(defun ch16-helper (x) (list 'quote x))
(defmacro ch16-uses-helper (x) (ch16-helper x))
(defun ch16-caller () (ch16-uses-helper 5))
")
        (with "(in-package :cs)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun ch16-helper (x) (list 'quote x)))
(defmacro ch16-uses-helper (x) (ch16-helper x))
(defun ch16-caller () (ch16-uses-helper 5))
"))
    (flet ((forget () (dolist (name '(ch16-helper ch16-uses-helper ch16-caller)) (fmakunbound name))))
      ;; WITHOUT eval-when: loading the SOURCE works (each form is evaluated in turn) ...
      (forget)
      (call-with-temporary-source
       without (lambda (source fasl)
                 (declare (ignore fasl))
                 (load-quietly source)
                 (check (eql (funcall 'ch16-caller) 5))))
      ;; ... but COMPILE-FILE fails: the helper does not exist at compile time, so the macro
      ;; cannot expand, and the call is replaced by a run-time error
      (forget)
      (call-with-temporary-source
       without (lambda (source fasl)
                 (check (compile-file-quietly source fasl))             ; failure-p is true
                 (load-quietly fasl)
                 (check (eq (first (safe-eval-outcome (lambda () (funcall 'ch16-caller)))) :error))))
      ;; WITH eval-when the file compiles cleanly and the fasl works
      (forget)
      (call-with-temporary-source
       with (lambda (source fasl)
              (check (not (compile-file-quietly source fasl)))
              (load-quietly fasl)
              (check (eql (funcall 'ch16-caller) 5))))
      (forget))))

(deftest test-a-macro-must-be-defined-before-its-use
  (let ((late "(in-package :cs)
(defun ch16-early () (ch16-late 1))
(defmacro ch16-late (x) `(+ ,x 100))
(defun ch16-after () (ch16-late 1))
"))
    (dolist (name '(ch16-early ch16-late ch16-after)) (fmakunbound name))
    (call-with-temporary-source
     late (lambda (source fasl)
            ;; the call to an undefined function is only a STYLE warning: SBCL counts it as
            ;; neither a failure nor a warning in the two values of COMPILE-FILE
            (multiple-value-bind (failure-p warnings-p) (compile-file-quietly source fasl)
              (check (not failure-p))
              (check (not warnings-p)))
            (load-quietly fasl)
            ;; the first function was compiled before the macro existed: a call to a function
            ;; that does not exist (the macro is not a function)
            (check (handler-case (progn (funcall 'ch16-early) nil) (undefined-function () t)))
            ;; the second was compiled after: the macro was expanded
            (check (eql (funcall 'ch16-after) 101))))
    (dolist (name '(ch16-early ch16-late ch16-after)) (fmakunbound name))))
```

The first test establishes: **compiling** the file ran the `:compile-toplevel` form and *expanded the macro* (when it compiled the function that uses it) and ran nothing else; **loading the fasl** ran the `:load-toplevel` form and the plain top-level form, and did **not** expand the macro again, because the expansion is already part of the compiled code; **calling the function** did not expand it either. Loading the *source* file instead runs the `:execute` form, expands the macro when the `defun` is evaluated, and runs the plain form, in file order.

The second test is the classic failure. A macro whose expansion function calls a helper defined by a plain `defun` works when the *source* is loaded (each form is evaluated in turn, so the helper exists), but **fails under `compile-file`**, because compiling does not run the `defun`, so at the moment the macro is expanded the helper does not exist: the compiler reports a failure and replaces the call with a run-time error. Wrapping the helper in `(eval-when (:compile-toplevel :load-toplevel :execute) ...)` fixes it. A macro that appears to work at the REPL and fails in a build is nearly always this.

The third test: a macro must be **defined before the first use is compiled**. A function compiled earlier treats the call as a call of a *function* with that name, and fails with `undefined-function` when run, even after the macro has been defined.

## 16.12 Correctness

* **Expansions** are tested by `equal` or `equal-modulo-gensyms`, so each macro's shape is pinned. **Behavior** is tested separately, by running the macros; the two kinds of test fail on different mutations (§ the Verification Record).
* **The standard macros imitated** (`or`, `and`, `cond`) are the oracle for 300 random trace-recording programs each.
* **Times** are tested with real files and `compile-file`, not by reasoning, in a way that depends on the file compiler's documented behavior and so runs the same in both build modes of this book.
* **Backquote:** each rule has a hand-computed result; the equivalence with `append`/`list` is checked on examples. Sharing is SBCL's and labeled.
* **Not covered:** nested backquote; reader macros (Chapter 11 and later); `macrolet` more than as an environment; compiler macros and `define-compiler-macro`; `&whole` inside a destructuring list; `declare` placement in macro bodies; symbol macros; and other implementations.

## 16.13 Complexity

A macro call costs, at compile time, the cost of running its macro function plus compiling its expansion; at run time it costs nothing of its own (the expansion is the program). `my-or` over *n* forms makes *n* expansions, each O(1), giving an expansion of size O(n); the nesting depth is also O(n). `equal-modulo-gensyms` is O(size of the forms × number of distinct gensyms), because of the association list. These are stated from the code and not measured.

## 16.14 Practical applications

Every `with-...`, `do...`, `define...` form in a library; control constructs; compile-time checks of arguments; notations for domain languages (Part XI); generation of repetitive definitions; and the standard's own `defun`, `setf`, and `loop`. The discipline of this chapter (macro for control and binding, function for computation) is the one the next chapter turns into a checklist.

## 16.15 Alternatives and comparisons

| Need | Tool | Note |
|---|---|---|
| a computation on values | function | usable with `mapcar` and `apply` |
| delay or skip evaluation of arguments | macro | a function would need `lambda`s at every call |
| a body run in a new dynamic context | function taking a thunk, plus a thin macro | the `call-with-` pattern |
| an optimization for a function's calls | compiler macro (later) | does not change the function's semantics |
| new syntax read from text | reader macro (Chapter 11) | happens before macros |
| a one-off rewrite while debugging | `macrolet` | local, no global name |
| keystroke savings only | nothing | the standard `loop`, `do`, and `case` exist |

## 16.16 Common mistakes

* **Treating a macro argument as a value.** The macro sees the form (tested with `form-symbol-p`).
* **Forgetting `,@`**, so that the body is a nested list instead of spliced forms (tested).
* **Calling `macroexpand` and expecting subforms to be expanded** (tested: it does not look inside).
* **A helper function without `eval-when`**: works at the REPL, fails in `compile-file` (tested with a real file).
* **Using a macro before it is defined in the file** (tested).
* **Evaluating an argument form twice** or in the wrong order by writing it twice in the expansion (Chapter 17).
* **Capturing a user variable** with a fixed name like `tmp` (tested; use `gensym`).
* **Comparing expansions containing gensyms with `equal`.** They never match; use `equal-modulo-gensyms` (tested).
* **Expecting `defmacro` to take effect for already compiled callers.** A caller compiled earlier keeps its old expansion until recompiled.
* **Defining a macro whose name is a function that is also called with `funcall`.** A macro is not a function object: `(funcall 'my-when ...)` is an error, and `#'my-when` does not exist.
* **Redefining a standard macro locally.** SBCL's package lock refuses (tested); the standard calls it undefined.
* **Putting run-time work in a macro body** that should be in the expansion: it runs once, in the compiler, not each time the program runs (tested by the phase log).

## 16.17 Macro Verdict

| Construct | Verdict |
|---|---|
| `my-when`, `my-unless` | **Macros earn their keep**: they must not evaluate the body unless the test allows it. (The standard `when` and `unless` exist; these are for understanding.) |
| `while`, `until` | **Marginal.** They need a macro to re-evaluate a form, but `loop`'s `while`/`until` clauses and `do` already do this; justified here by teaching and by the simple `(return)` contract. |
| `my-or`, `my-and`, `my-cond` | **Macros necessary** (short-circuit); written for understanding, tested against the standard ones. |
| `form-symbol-p`, `local-macro-p`, `whole-form`, `destructure-demo` | **Demonstrations**, not for use: each shows one thing the macro receives. |
| `naive-swap` / `my-swap` | **`rotatef` is the right answer.** `naive-swap` is a kept bug; `my-swap` is correct only for variables, because it evaluates place subforms twice (Chapter 17 and 23). |
| `equal-modulo-gensyms`, `call-with-temporary-source` | **Functions.** |

## 16.18 Exercises

1. **(Beginner)** Predict, then check with `macroexpand-1`: `(my-unless a b)`, `(my-and)`, `(my-or a)`, `(form-symbol-p x)`, and the expansion shape of `(my-cond (a))`.
2. **(Beginner)** Write `my-if-not (test then &optional else)`, and test its expansion and behavior.
3. **(Intermediate)** Write `repeat (count &body body)` that evaluates `count` once, is not confused by a user variable named `i` or `n`, and lets `(return)` leave it.
4. **(Intermediate)** Write `bind1 (variable value &body body)` that signals an error *at expansion time* when `variable` is not a bindable symbol.
5. **(Intermediate)** Write `macro-expands-to-p (form expected)`, a test helper using `equal-modulo-gensyms`; test that it rejects a wrong expectation.
6. **(Advanced)** Write `my-case` by recursion (keys, key lists, `t` and `otherwise`), evaluating its key once; compare with `case` on random keys.
7. **(Advanced)** Write `compile-time-fib`, a macro that computes a Fibonacci number at compile time, using a helper correctly placed in `eval-when`, and rejects a non-literal argument at expansion.
8. **(Advanced)** Write `expand-all`, which expands macros in all subforms for a small language, and explain what `lambda` being a macro does to it.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 16.19 Further reading

* *Common Lisp HyperSpec*, section 3.1.2.1.2.2 (macro forms), 3.2 (compilation, including 3.2.2.3 and `eval-when` in 3.2.3.1), 2.4.6 (backquote) and the entries for `defmacro`, `macroexpand`, `macro-function`, `eval-when`, and `gensym`.
* Steele, *Common Lisp the Language*, 2nd edition, chapters 7 and 8.
* Graham, *On Lisp*, Prentice Hall, 1993, chapters 7 to 10.
* Seibel, *Practical Common Lisp*, Apress, 2005, chapters 8 and 10 (macros).
* Kohlbecker, Friedman, Felleisen, and Duba, "Hygienic macro expansion," *LFP 1986* (the problem that `gensym` solves by hand).

## 16.20 Chapter summary

* A macro is a function from the *forms* of its call to a new form, run at compile time; the expansion replaces the call, and nothing of the macro remains at run time.
* A macro sees forms, never values: `(form-symbol-p (+ 1 2))` is `nil` although the value is a number.
* `macroexpand-1` is the debugging tool: expand a real call and read the result. It does not look inside subforms.
* Backquote builds the expansion: `,` inserts a value, `,@` splices elements; the last spliced list may be shared with the result.
* A helper called by a macro at expansion time must exist at compile time: use `eval-when`. A macro must be defined before the first use is compiled. Both are tested with real files.
* Recursive macros terminate because each expansion consumes part of its input; they are tested against the standard macros on random traces.
* A fixed temporary name in an expansion captures a user variable of the same name; a gensym does not.

---

# Chapter 17: Macros II: Capture, Single Evaluation, and Hygiene

## 17.1 Learning objectives

* name the **three classic macro bugs** (variable capture, multiple evaluation, wrong evaluation order), write a small test that exposes each one, and say which of them a static check can find;
* explain capture in **both directions**: a macro's binder hiding a caller's variable, and a caller's `flet` or `macrolet` changing what a macro's expansion calls;
* distinguish `gensym`, `make-symbol` and `gentemp` by what each interns, what each counts, and how each prints and reads back;
* write `once-only` **from scratch**, say at which of three times each part of it runs, and prove that its expansion evaluates every argument once, in order, without capture;
* write macros for **places** with `get-setf-expansion`, and explain why `my-swap` of Chapter 16 fails for them;
* use **anaphoric** macros deliberately, state their cost, and show what happens to an anaphor across packages;
* intern the symbols a macro generates in a package chosen on purpose;
* read a nested backquote, and write a macro that writes a macro;
* use a small **hygiene checker** that finds capture and duplicated arguments without running the macro, and state what it cannot see.

## 17.2 Motivation

Chapter 16 ended with a macro that worked and a macro that did not. `naive-swap` named its temporary `tmp`, and a caller who also had a `tmp` got a silent wrong answer. `my-swap` fixed that with a `gensym`, and the chapter admitted in one sentence that it is still wrong for most *places*, because it writes the place twice. Those two facts are the whole subject of this chapter, and they are not rare. Almost every macro bug that reaches production is one of three kinds:

1. the macro **captures** a variable (or a function name) that belongs to the caller;
2. the macro **evaluates an argument form more than once**, so a side effect happens twice and a value is computed twice;
3. the macro **evaluates the argument forms in a different order** from the one the call is written in.

A function can never have any of these three bugs, because the language evaluates its arguments exactly once, left to right, in the caller's scope, before the function runs. A macro takes over all three jobs from the compiler. That is the price of the power described in Chapter 16, and this chapter is about paying it correctly. It also introduces the one macro every serious library contains, `once-only`, and a small program that checks two of the three properties without running the macro.

## 17.3 Intuitive explanation

A macro call is replaced by its expansion, and the expansion is read *in the caller's scope*. The macro writer writes the expansion in the macro's own scope, and nothing in the language separates the two. Think of a form letter: the letter is written by one person and filled in by another, and the second person's names appear in the middle of the first person's sentences. If the letter contains the word "me", it will not mean the person who fills it in.

```mermaid
flowchart TD
    A["caller: (let ((tmp 1) (other 2)) (naive-swap tmp other))"] --> B["the macro is expanded"]
    B --> C["(let ((tmp tmp)) (setf tmp other other tmp))"]
    C --> D["the macro's TMP now hides the caller's TMP"]
    D --> E["the caller's two variables are unchanged"]
```

The three bugs are three ways in which the filled-in letter says something other than the writer meant:

| Bug | What the writer meant | What the expansion does |
|---|---|---|
| capture | "my temporary" | the caller's variable of the same name is hidden (or, the other way round, the caller's local function replaces the one the expansion calls) |
| multiple evaluation | "the value of this form" | the form is written twice, so it runs twice |
| wrong order | "evaluate the arguments as written" | the expansion mentions them in another order |

The remedies are as mechanical as the bugs. **Names** the macro introduces must be fresh, so that they cannot be the caller's: that is `gensym`. **Values** the macro needs more than once must be computed once and kept in a fresh variable, in the order of the call: that is `once-only`. And the few names that are *meant* to be visible to the caller must be documented and exported, because then the capture is the interface.

## 17.4 Formal definition

Let a **macro** be a function *E* from a list of argument forms *A = (a₁ … aₙ)* to a form *E(A)* (Chapter 16). Write *FV(f)* for the set of free variables of a form *f*, and *σ* for an injective renaming of variables. Let *α* denote equality of forms up to renaming of the variables that a `let` or `lambda` binds (alpha-equivalence, Chapter 14), and *σ(f)* the capture-avoiding renaming of the *free* occurrences of variables in *f*.

**Definition 1 (capture-freedom).** *E* is *capture-free on A* when, for every renaming *σ* of variables of *FV(a₁) ∪ … ∪ FV(aₙ)* to any other names,

> E(σ(a₁), …, σ(aₙ)) ≡α σ(E(a₁, …, aₙ)).

In words: it must not matter what the caller calls its variables. If a binder in the expansion has a fixed name *b*, take *σ* to be a renaming of some variable of the caller to *b*; the left side then has *b* bound over a use that was meant to be the caller's, and the right side (renamed with avoidance of capture) does not. The two sides differ, and that is exactly the bug. This is a *necessary* condition for the usual meaning of hygiene, and it is the one Section 17.15 tests. It does not hold, by design, for macros that look at the *names* of symbols (`form-symbol-p`, or a macro that interns `get-` plus a name), nor for anaphoric macros, whose capture is the specification (the second is tested in Section 17.15).

**Definition 2 (single evaluation).** *E* evaluates *aᵢ* **at most once** when, in every run of every program containing the call, the form *aᵢ* is evaluated at most once; and **exactly once** when the macro's contract says that *aᵢ* is always evaluated. (`my-or` evaluates each form at most once; `between-once` evaluates each exactly once.)

**Definition 3 (order).** *E* **preserves order** when, whenever it evaluates both *aᵢ* and *aⱼ* with *i < j*, it evaluates *aᵢ* first. A macro may document another order, but then the order is part of its contract.

**Definition 4 (fresh symbol).** A symbol *g* is *fresh for a form f* when *g* is not `eq` to any symbol that occurs in *f*.

`gensym` and `make-symbol` return an *uninterned* symbol: a newly allocated object that is not in any package. Everything the reader has produced from the caller's source existed before the macro ran, so such a symbol is fresh for every argument form. That is the whole argument for why uninterned symbols cannot be captured; Section 17.9 shows the one way to break it (printing and reading back).

## 17.5 Mathematical foundations

Two small facts carry the chapter.

**Evaluation order in `let`.** The standard says that `let` first evaluates all its init-forms, in order from left to right, and only then binds the variables (HyperSpec, `let`). Each init-form is evaluated in the environment *outside* the `let`, so one init-form cannot see the variables bound by another. These two properties are what make `once-only` simple: a single `let` evaluates every argument once, in order, in the caller's scope, and no temporary can be seen by any argument.

**Identity of symbols.** `eq` on symbols is identity of objects. A gensym is a fresh object, so it is `eq` only to itself. Two `make-symbol` calls with the same name give two symbols with the same name and no identity: `eq` is false and `string=` of their names is true. Alpha-equivalence of forms (Chapter 14) is how we compare *forms* that differ only in which fresh symbol names which variable, and `equal-modulo-gensyms` (Chapter 16) implements it for uninterned symbols.

A counting argument gives the cost of the remedy. A macro that needs its argument's value *k* times and does not bind it evaluates the form *k* times; with `once-only` it evaluates it once and reads a variable *k* times. If the form costs *c* and a variable reference costs *r*, the macro saves (*k − 1*)(*c − r*) per run, and, more important, it makes the *number of side effects* independent of *k*.

## 17.6 How it works: pseudocode

**The three remedies**

```text
fresh-names:   for every variable the expansion introduces
                   name := a symbol no caller form can contain        ; gensym
once:          for every argument form F needed more than once
                   temp := fresh name
                   bind temp to the value of F                        ; in the order of the call
                   use temp wherever the expansion needs F's value
```

**`once-only(names, body)`, the macro that automates `once`**

```text
once-only(names, body):                          ; runs when the USER's macro is expanded
    for each name in names:
        temp[name] := fresh symbol                ; the variable the final program will use
    expansion := evaluate body with each name bound to temp[name]
                                                  ; (the body builds a template that mentions temp, not the form)
    return ( let ( (temp[name1] FORM-OF-name1) ... (temp[namek] FORM-OF-namek) )
               expansion )
```

**The checker** (Section 17.15)

```text
capture-violations(E, A):
    binders   := names the expansion E(A) binds that the arguments do not bind
    variables := free variables of the arguments
    for each binder b, for each variable v:
        if v = b: new := a fresh symbol else new := b
        if  rename(E(A), v -> new)  differs from  E(rename(A, v -> new)) , up to bound-variable names:
            report (v . b)
```

`once-only` has three levels of time, which is why it is the hardest macro in this book so far. Keep the diagram next to the code.

```mermaid
flowchart LR
    D["compile defmacro square-once"] -->|"ONCE-ONLY expands here"| F["the macro function of square-once"]
    C["compile a call (square-once (incf n))"] -->|"the macro function runs: it makes a gensym G"| E["expansion: (let ((G (incf n))) (* G G))"]
    E -->|"the program runs"| R["INCF runs once"]
```

| When | What runs | In `(square-once (incf n))` |
|---|---|---|
| compile time of the `defmacro` | `once-only` itself, expanding into code | the macro function of `square-once` is built |
| compile time of each *call* | that macro function: it calls `gensym` and builds a form | a new symbol `G`, and the `let` form |
| run time of the program | the `let` form | `(incf n)` once; `G` read twice |

## 17.7 Common Lisp implementation: the three bugs, kept on purpose

Each buggy macro is kept in the code base, with the test that exposes it, so that the bug is demonstrated and not merely described. `ch17-note` records a tag whenever a form is evaluated, which turns "was this evaluated, how often, and when?" into a list that a test can compare.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(in-package :cs)
(defvar *ch17-trace* '() "Tags recorded by CH17-NOTE, most recent first.")

(defun ch17-note (tag value)
  "Record TAG in *CH17-TRACE* and return VALUE. Used as an argument form, it shows when
(and how often) the argument was evaluated."
  (push tag *ch17-trace*)
  value)

(defmacro naive-repeat (count &body body)
  "BUGGY (capture): introduces N and I into the caller's code."
  `(let ((n ,count))
     (dotimes (i n) ,@body)))

(defmacro naive-square (x)
  "BUGGY (multiple evaluation): X appears twice."
  `(* ,x ,x))

(defmacro naive-max2 (a b)
  "BUGGY (multiple evaluation): the winner's form is evaluated twice."
  `(if (> ,a ,b) ,a ,b))

(defmacro naive-between (low x high)
  "BUGGY (evaluation order): each form is evaluated once, but HIGH comes first."
  (with-gensyms (l v h)
    `(let* ((,h ,high) (,l ,low) (,v ,x))
       (<= ,l ,v ,h))))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-three-bugs
  ;; 1. capture: the macro's I and N hide the caller's
  (let ((i 100) (n 7) (seen '()))
    (declare (ignorable i n))
    (naive-repeat 2 (push (list i n) seen))
    (check (equal (reverse seen) '((0 2) (1 2)))))      ; the caller wanted ((100 7) (100 7))
  ;; 2. multiple evaluation: the side effect happens twice, and the value is wrong too
  (let ((n 0))
    (check (equal (list (naive-square (incf n)) n) '(2 2))))   ; 1 * 2, and N is 2
  (let ((a 0))
    (check (equal (list (naive-max2 (incf a) 0) a) '(2 2))))   ; wanted (1 1)
  ;; 3. order: the forms are evaluated HIGH, LOW, X instead of LOW, X, HIGH
  (setf *ch17-trace* '())
  (naive-between (ch17-note :low 0) (ch17-note :x 5) (ch17-note :high 10))
  (check (equal (reverse *ch17-trace*) '(:high :low :x))))
```

Four lessons, each visible in the checks above:

* `naive-repeat` introduces **two** names, `n` and `i`, and a caller who has either one gets the macro's value. The checker of Section 17.15 finds `n`; it does not find `i`, because `dotimes` is not a `let` (Section 17.15 explains why that is a blind spot, and Exercise 17.8 explores it).
* `naive-square` returns `2` for `(incf n)` when the right answer is `1`: multiple evaluation changes the *value*, not only the side effects.
* `naive-between` evaluates each form once and gets the order wrong. A test that counts evaluations passes; only a test of the *order* fails. That is why the traces record tags and are compared as lists.
* The tests pin **the behavior of the bugs**, so they pass; their purpose is that the *fixed* macros of the following sections are tested against the same traces.

A fourth kind of mistake is not on the list because it is not subtle: forgetting a comma. `half-fixed-swap` below binds a gensym correctly and then writes the plain name `tmp` in the template. The expansion mentions a variable that nothing binds, which both a test of its free variables and the compiler can see.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro half-fixed-swap (a b)
  "BUGGY: the temporary is a gensym, but the template mentions the plain name TMP: a forgotten comma."
  (let ((tmp (gensym "TMP")))
    `(let ((,tmp ,a))
       (setf ,a ,b
             ,b tmp))))

(deftest test-forgotten-comma
  ;; the expansion mentions a variable nothing binds: TMP is free in it
  (check (member 'tmp (free-variables (macroexpand-1 '(half-fixed-swap a b)))))
  (check (equal (free-variables (macroexpand-1 '(my-swap a b))) '(a b)))
  ;; and running it fails (EVAL inside SAFE-EVAL-OUTCOME, so that the compiler's warning is muffled)
  (check (equal (safe-eval-outcome (lambda () (eval '(let ((a 1) (b 2)) (half-fixed-swap a b) (list a b)))))
                '(:error))))
```

## 17.8 The other direction: the caller captures the macro

Capture is symmetric. The expansion of a macro is full of names that are not the macro's own variables: the functions and macros it calls. A caller may bind *those* names locally with `flet`, `labels`, or `macrolet`, and the expansion then calls the caller's function.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defun helper-double (x)
  "An ordinary global function that a macro expansion will call."
  (* 2 x))

(defmacro doubled (x)
  "Expands into a call of the GLOBAL function HELPER-DOUBLE. A caller's FLET can capture it."
  `(helper-double ,x))

(defmacro doubled-safely (x)
  "Calls HELPER-DOUBLE through its global function object, which no FLET can rebind."
  `(funcall (symbol-function 'helper-double) ,x))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-capture-of-function-names
  (check (= (doubled 5) 10))
  ;; the caller rebinds HELPER-DOUBLE locally; the macro's expansion silently changes meaning
  (check (= (flet ((helper-double (x) (+ x 1000))) (doubled 5)) 1005))
  (check (= (flet ((helper-double (x) (+ x 1000))) (doubled-safely 5)) 10))
  ;; the same holds for a local macro
  (check (= (macrolet ((helper-double (x) `(- ,x))) (doubled 5)) -5))
  (check (= (macrolet ((helper-double (x) `(- ,x))) (doubled-safely 5)) 10)))
```

The expansion of `doubled` contains the symbol `helper-double` in function position, and `flet` rebinds that name for the whole body, so the macro's meaning changes (the caller wrote `flet`, not the macro writer). The remedy used by `doubled-safely` is to call the *global function object*: `(symbol-function 'helper-double)` is a call of a function, not a reference to a name that an `flet` could capture. Its costs are the lost opportunity to inline and a run-time lookup of the symbol's function cell, and the benefit is that redefining `helper-double` globally still takes effect.

The standard offers a second, cheaper defense. A conforming program must not bind the names of the `COMMON-LISP` package as local functions or macros (the standard calls the consequences undefined, and SBCL's package locks refuse it, as Chapter 16 showed). **A macro whose expansion calls only standard functions and special operators therefore cannot be captured by a conforming caller.** The practical rule is to expand into standard operators where you can, and, when you cannot, to document the names the expansion calls, or call them as global function objects.

## 17.9 Symbols that cannot collide: `gensym`, `make-symbol`, `gentemp`

Three functions make symbols for macros, and they differ in exactly the ways that matter.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-gensym
  (let ((*gensym-counter* 100))
    (check (string= (symbol-name (gensym)) "G100"))
    (check (= *gensym-counter* 101))
    (check (string= (symbol-name (gensym "TMP")) "TMP101"))     ; a string prefix, this call only
    (check (= *gensym-counter* 102))
    (check (string= (symbol-name (gensym)) "G102"))             ; the default prefix is unchanged
    (check (string= (symbol-name (gensym 7)) "G7"))             ; an integer replaces the counter...
    (check (= *gensym-counter* 103)))                           ; ...and the counter is untouched by it
  (let ((a (gensym "X")) (b (gensym "X")))
    (check (null (symbol-package a)))                           ; uninterned
    (check (not (eq a b)))
    (check (not (string= (symbol-name a) (symbol-name b))))))
```

`gensym` makes an **uninterned** symbol whose name is a prefix (`"G"` by default, or the string you give it for that one call) followed by the value of `*gensym-counter*`, which it then increments. An integer argument is used *instead of* the counter, and the counter does not move. The counter is there to make the printed names of different gensyms differ, so that you can read an expansion; it plays no part in making them distinct objects.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-make-symbol
  (let ((*gensym-counter* 5)
        (a (make-symbol "TMP"))
        (b (make-symbol "TMP")))
    (check (null (symbol-package a)))
    (check (string= (symbol-name a) "TMP"))                     ; exactly the name given
    (check (not (eq a b)))                                      ; yet distinct objects with the same name
    (check (string= (symbol-name a) (symbol-name b)))
    (check (= *gensym-counter* 5))))                            ; MAKE-SYMBOL never touches the counter
```

`make-symbol` also makes an uninterned symbol, but its name is **exactly** the string you give, and it never touches the counter. Two symbols made with the same name print the same and are different objects. That is the right tool when the name should be readable and stable (a test that compares printed expansions, or a symbol that appears in an error message), and a worse tool when you want to tell two fresh variables apart in a printed expansion. `gensym` with a descriptive prefix, such as `(gensym "TMP")`, usually gives the better debugging output.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-gentemp-interns
  (with-scratch-package (package :use '(:common-lisp))
    (let ((a (gentemp "FOO" package)) (b (gentemp "FOO" package)))
      (check (eq (symbol-package a) package))                   ; INTERNED, unlike a gensym
      (check (not (eq a b)))
      (check (eql (search "FOO" (symbol-name a)) 0))
      ;; anyone who later writes that name gets the very same symbol: no privacy
      (check (eq (intern (symbol-name a) package) a)))))
```

`gentemp` is the odd one out: it makes **an interned symbol**. It cannot be captured *by accident* (its name is one the package has not seen), but it is public: anyone who later writes that name gets the very same symbol, and it stays in the package until someone removes it, which leaks. It is rarely the right tool for a macro, and the test above shows why in three checks.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-printing-uninterned-symbols
  (check (string= (let ((*print-gensym* t)) (prin1-to-string (make-symbol "X"))) "#:X"))
  (check (string= (let ((*print-gensym* nil)) (prin1-to-string (make-symbol "X"))) "X"))
  ;; Printing a form and reading it back: two occurrences of one gensym become two symbols...
  (let* ((g (gensym "G"))
         (form (list 'let (list (list g 1)) g)))
    (let ((plain (let ((*print-circle* nil)) (read-from-string (prin1-to-string form))))
          (shared (let ((*print-circle* t)) (read-from-string (prin1-to-string form)))))
      (check (not (eq (first (first (second plain))) (third plain))))
      ;; ...unless *PRINT-CIRCLE* labels them, which preserves the sharing
      (check (eq (first (first (second shared))) (third shared)))
      (check (eq (first (first (second shared))) (first (first (second shared))))))))
```

The last test shows the one way to defeat freshness. `*print-gensym*` controls whether an uninterned symbol prints with the `#:` prefix. Printing a form that contains one gensym *twice* and reading it back produces **two different symbols**, because each `#:G102` the reader meets makes a new one; the sharing is gone. Binding `*print-circle*` to true makes the printer label the shared symbol (`#1=#:G102 ... #1#`), and the reader then restores the sharing. The practical consequence: **never write an expansion to a file as text and read it back with the default printer settings.** Dumping the *compiled* code with `compile-file` is safe; that does not go through the printer.

## 17.10 Single evaluation, in order: `once-only` from scratch

A macro that needs an argument's value more than once must bind it, in the order of the call, to a variable nothing else can name. Writing that by hand for three arguments is the six lines of `between-once` below; `once-only` writes them.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro once-only ((&rest names) &body body)
  "Each NAME is a variable (a parameter of the macro being written) whose value is a FORM.
BODY computes the macro's expansion with each NAME rebound to a fresh variable. The result
evaluates the original forms once, in the order of NAMES, binds them to those variables, and
then evaluates the expansion BODY built. This macro runs when the *user's* macro is expanded."
  (let ((outer (mapcar (lambda (name) (gensym (symbol-name name))) names)))
    `(let ,(mapcar (lambda (temp name) `(,temp (gensym ,(symbol-name name)))) outer names)
       (list 'let (list ,@(mapcar (lambda (temp name) `(list ,temp ,name)) outer names))
             (let ,(mapcar (lambda (name temp) `(,name ,temp)) names outer)
               ,@body)))))
```

Read it in the three levels of the diagram. `once-only` is a macro, so it runs when the user's macro is compiled; what it *returns* is code. That code, inside the user's macro function, does three things each time the user's macro is expanded. It makes a gensym for each name and keeps it in a variable (`temp` in the source: one per name). It builds the form `(let ((g₁ F₁) … (gₖ Fₖ)) …)` with `list`: in `(list ,temp ,name)`, the variable `temp` holds the gensym and the variable `name`, which is the user's macro *parameter*, holds the argument **form** `Fᵢ`. And it evaluates `body` with each `name` rebound to its gensym, so that the backquote in the user's body inserts the *gensym* and never the form.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro square-once (x)
  (once-only (x) `(* ,x ,x)))

(defmacro between-once (low x high)
  (once-only (low x high) `(<= ,low ,x ,high)))

(defmacro pair-reversed (a b)
  "A list of the values of B and A, but A's form is still evaluated first."
  (once-only (a b) `(list ,b ,a)))

(defmacro naive-pair-reversed (a b)
  `(list ,b ,a))

(defmacro discard-then (value &body body)
  "Evaluate VALUE once and discard it, then evaluate BODY. BODY may mention a caller variable
with any name, including the name of the macro parameter VALUE."
  (once-only (value) `(progn ,value ,@body)))

(defmacro repeat-times (count &body body)
  "Evaluate BODY COUNT times. COUNT is evaluated once (by DOTIMES); I is a gensym."
  (with-gensyms (i)
    `(dotimes (,i ,count) ,@body)))

(defun between-function (low x high)
  "The behaviour BETWEEN-ONCE must reproduce: a function evaluates its arguments left to right, once."
  (<= low x high))

(defun run-traced (operator forms)
  "Evaluate (OPERATOR . FORMS) and return (values result trace)."
  (setf *ch17-trace* '())
  (let ((result (eval (cons operator forms))))
    (values result (reverse *ch17-trace*))))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-once-only
  ;; the expansion has the shape of the hand-written model
  (let ((l (gensym)) (v (gensym)) (h (gensym)))
    (check (equal-modulo-gensyms (macroexpand-1 '(between-once a b c))
                                 `(let ((,l a) (,v b) (,h c)) (<= ,l ,v ,h)))))
  ;; single evaluation
  (let ((n 0))
    (check (equal (list (square-once (incf n)) n) '(1 1))))
  ;; order of evaluation follows the order of the names, not the order in the body
  (let ((n 0))
    (check (equal (pair-reversed (incf n) (* n 10)) '(10 1))))
  (let ((n 0))
    (check (equal (naive-pair-reversed (incf n) (* n 10)) '(0 1))))          ; the bug
  ;; no capture: a temporary named like a caller variable would hide it from BODY
  (let ((value 10) (x 10))
    (check (= (discard-then (+ value 1) value) 10))
    (check (= (discard-then (+ x 1) x) 10)))
  ;; no capture: the caller's variables have the names the macros might have used
  (let ((low 1) (x 5) (high 9) (v 0) (l 0) (h 0))
    (declare (ignorable v l h))
    (check (between-once low x high)))
  (let ((i 100) (seen '()))
    (repeat-times 2 (push i seen))
    (check (equal seen '(100 100))))
  ;; the macro agrees with the function it models, on values AND on the trace
  (check (for-all ((spec (lambda (rng)
                           (list (random-below rng 10) (random-below rng 10) (random-below rng 10)))))
           (let ((forms (list `(ch17-note :low ,(first spec))
                              `(ch17-note :x ,(second spec))
                              `(ch17-note :high ,(third spec)))))
             (multiple-value-bind (macro-value macro-trace) (run-traced 'between-once forms)
               (multiple-value-bind (function-value function-trace) (run-traced 'between-function forms)
                 (and (eq macro-value function-value)
                      (equal macro-trace function-trace)
                      (equal macro-trace '(:low :x :high)))))))))
```

Seven properties are tested, each answering a bug of Section 17.3:

* **shape**: the expansion of `between-once` is equal, up to gensyms, to the `let` written by hand;
* **single evaluation**: `(square-once (incf n))` leaves `n` equal to 1;
* **order of the call, not of the body**: `pair-reversed` mentions `b` before `a` in its template, and the result still shows that `a`'s form was evaluated first, whereas `naive-pair-reversed`, which substitutes the forms, evaluates `b`'s first;
* **no capture**: `discard-then` has a body that mentions caller variables named like the macro's parameter. A temporary named `value` or `x` would hide them. This test exists because of an argument, not of a failure: `once-only` binds the forms with a parallel `let`, so no *argument* can expose a capture (an init-form cannot see the other temporaries), and only the user's *body* can. (In the mutation run of the Verification Record, a `once-only` that reuses the parameter names was caught by this test and also by the shape test; the two are independent evidence.)
* **agreement with a function**, on 200 random argument triples, for the **value** and for the **trace**: `between-once` must behave as `between-function`, which the language itself evaluates left to right, once;
* **the caller's variables** `low`, `x`, `high`, `v`, `l`, `h` can be used freely;
* **`repeat-times`** shows the cheap alternative when the macro does not need a value twice: `dotimes` already evaluates its count once, so only the counter needs a gensym.

> **A tempting optimization that is wrong.** Real implementations of `once-only` often skip the binding when a form is a constant or a variable symbol. Constants are safe: a constant cannot change, so reading it later or twice makes no difference. **Variables are not**: in `(list a (setq a 10))`, a function call reads `a` first and gets the old value, but a macro that substitutes the symbol `a` for the first argument and binds only the second would read `a` *after* the `setq`. The macro above binds everything, and Exercise 17.7 builds the optimized version and the counterexample.

### Nested backquote

Many libraries write `once-only` with a backquote inside a backquote. It is the same macro, and it is worth reading once. The HyperSpec (section 2.4.6) says: the innermost backquote is expanded first, and if several commas occur in a row, **the leftmost belongs to the innermost backquote**.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro once-only-nested ((&rest names) &body body)
  "The same macro written with nested backquotes, as it appears in many libraries."
  (let ((outer (mapcar (lambda (name) (gensym (symbol-name name))) names)))
    `(let ,(mapcar (lambda (temp name) `(,temp (gensym ,(symbol-name name)))) outer names)
       `(let (,,@(mapcar (lambda (temp name) ``(,,temp ,,name)) outer names))
          ,(let ,(mapcar (lambda (name temp) `(,name ,temp)) names outer)
             ,@body)))))

(defmacro between-nested (low x high)
  (once-only-nested (low x high) `(<= ,low ,x ,high)))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-once-only-nested
  (check (equal-modulo-gensyms (macroexpand-1 '(between-nested a b c))
                               (macroexpand-1 '(between-once a b c))))
  (check (between-nested 1 2 3))
  (check (not (between-nested 1 5 3))))
```

In ``(let (,,@(mapcar … ``(,,temp ,,name) …)) …)`` the rightmost comma of ``,,name`` belongs to the *outer* backquote and runs when the user's macro is expanded, producing the *form* that the parameter holds; the left comma belongs to the inner one and is left in the result as a comma, to be evaluated when the user's template is filled in. The test shows the two macros expand identically, so the version with `list` (above) and the nested version are interchangeable. **Prefer the `list` version when you can**: it has one level of quoting per line.

## 17.11 Places: why `my-swap` fails, and `get-setf-expansion`

A **place** is a form that names a storage location: a variable, `(car x)`, `(aref v i)`, `(gethash k table)`. `setf`, `incf`, `push` and `rotatef` accept any place, and their subforms must be evaluated once. `(aref v (incf i))` as a place has a subform with a side effect; a macro that writes the place twice evaluates it twice.

The standard gives the exact tool. `(get-setf-expansion place env)` returns five values: *vars* and *vals* (temporaries and the forms that compute them, for the place's subforms), the *store variables* that will hold the new value, a *writer* form that stores it, and a *reader* form that fetches the current value. A macro binds the temporaries once and uses the reader and writer, and then every subform is evaluated exactly once, in order.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro swap-places (a b &environment environment)
  "Exchange the values of two places, evaluating the subforms of A's place and then B's
place exactly once. Like ROTATEF, returns NIL. Handles places with ONE store variable."
  (multiple-value-bind (vars-a vals-a stores-a writer-a reader-a) (get-setf-expansion a environment)
    (multiple-value-bind (vars-b vals-b stores-b writer-b reader-b) (get-setf-expansion b environment)
      (unless (and (= (length stores-a) 1) (= (length stores-b) 1))
        (error "SWAP-PLACES: ~S and ~S: places with several store variables are not supported" a b))
      (with-gensyms (old)
        `(let* (,@(mapcar #'list vars-a vals-a)
                ,@(mapcar #'list vars-b vals-b)
                (,old ,reader-a))
           (let ((,(first stores-a) ,reader-b)) ,writer-a)
           (let ((,(first stores-b) ,old)) ,writer-b)
           nil)))))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-swap-places
  ;; MY-SWAP (Chapter 16) evaluates (INCF I) twice, and the wrong elements move
  (let ((v (vector 1 2 3)) (i 0))
    (my-swap (aref v (incf i)) (aref v 0))
    (check (equalp v #(2 2 1)))
    (check (= i 2)))
  ;; ROTATEF and SWAP-PLACES do it right
  (let ((v (vector 1 2 3)) (i 0))
    (rotatef (aref v (incf i)) (aref v 0))
    (check (equalp v #(2 1 3)))
    (check (= i 1)))
  (let ((v (vector 1 2 3)) (i 0))
    (check (null (swap-places (aref v (incf i)) (aref v 0))))
    (check (equalp v #(2 1 3)))
    (check (= i 1)))
  ;; other kinds of place
  (let ((x 1) (table (make-hash-table)) (cell (list 'a 'b)))
    (setf (gethash :k table) 10)
    (swap-places x (gethash :k table))
    (check (and (= x 10) (= (gethash :k table) 1)))
    (swap-places (car cell) (cadr cell))
    (check (equal cell '(b a))))
  ;; one expansion-time error: a place with two store variables
  (check (handler-case (progn (macroexpand-1 '(swap-places (values a b) c)) nil)
           (error () t)))
  ;; a property: same final vector and same evaluation trace as ROTATEF
  (check (for-all ((spec (lambda (rng)
                           (list (coerce (loop repeat 4 collect (random-below rng 100)) 'vector)
                                 (random-below rng 4) (random-below rng 4)))))
           (destructuring-bind (contents i j) spec
             (flet ((run (operator)
                      (setf *ch17-trace* '())
                      (let ((result (eval `(let ((v (copy-seq ',contents)))
                                             (,operator (aref v (ch17-note :first ,i))
                                                        (aref v (ch17-note :second ,j)))
                                             v))))
                        (list result (reverse *ch17-trace*)))))
               (equalp (run 'swap-places) (run 'rotatef)))))))
```

`my-swap` is exposed first: with `(aref v (incf i))` it leaves `v` as `#(2 2 1)` and `i` as 2, because the read used the element at 1 and the write used the one at 2. `rotatef` and `swap-places` agree: `#(2 1 3)` and `i` equal to 1. The property test generalizes this to 200 random vectors and index pairs, and compares the *final vector* and the *evaluation trace* with `rotatef`'s.

Two cautions. `&environment` is not decoration: without it, `get-setf-expansion` cannot see local `symbol-macrolet` or `macrolet` definitions in the caller. And a place may have **several store variables** (`(values a b)` is one), which `swap-places` refuses at expansion time, with an error that names the place, because a clear refusal is better than a wrong expansion. Writing your own place (with `defsetf`, `(setf name)` functions, and `define-setf-expander`) is Chapter 23's subject.

## 17.12 Intentional capture: anaphoric macros

Sometimes the capture *is* the design. An **anaphoric** macro binds a conventional name, traditionally `it`, to the value of a subform, so that the programmer need not invent a variable name for something used once.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro aif (test then &optional else)
  "Anaphoric IF: IT names the value of TEST in THEN and in ELSE."
  `(let ((it ,test))
     (declare (ignorable it))
     (if it ,then ,else)))

(defmacro awhen (test &body body)
  "Anaphoric WHEN: IT names the value of TEST in BODY."
  `(aif ,test (progn ,@body)))

(defmacro if-let ((variable test) then &optional else)
  "IF with a name chosen by the caller: nothing is captured, nothing is hidden."
  `(let ((,variable ,test))
     (if ,variable ,then ,else)))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-anaphora
  (check (eql (aif (find 3 '(1 2 3)) (* it 2) :none) 6))
  (check (eq (aif (find 9 '(1 2 3)) (* it 2) :none) :none))
  (check (eql (awhen (position 2 '(1 2 3)) (1+ it)) 2))
  (check (equal (let ((seen '())) (awhen 5 (push it seen) (push (1+ it) seen)) seen) '(6 5)))   ; a body of two forms
  ;; nesting shadows: the inner IT hides the outer one, even in the ELSE branch
  (check (eql (aif 1 (aif 2 it nil) nil) 2))
  (check (null (aif 1 (aif nil 0 it) nil)))                      ; IT is the inner NIL, not 1
  ;; with explicit names both values stay reachable
  (check (equal (if-let (outer 1) (if-let (inner 2) (list outer inner) nil) nil) '(1 2)))
  (check (eql (if-let (found (find 3 '(1 2 3))) (* found 2) :none) 6)))
```

It reads well and costs three things. **Nesting shadows**: in `(aif 1 (aif nil 0 it) nil)`, the `it` in the *else* branch of the inner `aif` is the inner `nil`, not the outer 1, and nothing in the source says so. **Readers cannot see the binding**: `it` is bound by a macro, not by anything near it. **The name belongs to one package**, which the next test shows.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-anaphor-and-packages
  ;; Code read in another package writes ITS own IT, which is not the macro's IT...
  (with-scratch-package (package :use '(:common-lisp))
    (let ((form (let ((*package* package)) (read-from-string "(cs::aif 5 (list it))"))))
      (check (not (eq (second (third form)) 'it)))
      (check (equal (safe-eval-outcome (lambda () (eval form))) '(:error)))))
  ;; ...unless that package imports the macro's symbol
  (with-scratch-package (package :use '(:common-lisp))
    (import 'it package)
    (let ((form (let ((*package* package)) (read-from-string "(cs::aif 5 (list it))"))))
      (check (eq (second (third form)) 'it))
      (check (equal (safe-eval-outcome (lambda () (eval form))) '(:value (5)))))))
```

Code read in another package writes *its own* `it`, a different symbol from the macro's, so the reference is unbound (the first test); a package that imports the macro's `it` works (the second). That is why libraries that offer anaphoric macros **export the anaphor** as part of their interface, and why a package that uses two libraries which both export an `it` has a name conflict. The `if-let` form at the top of the block avoids all three costs at the price of one more word, which is the general advice: **in shared code, let the caller name the variable.** Reserve anaphora for short, local, well-known idioms, and document the captured name as part of the macro's contract. `hygiene-report` (Section 17.15) reports the capture of `aif`, and that is the correct report: capture is the contract.

## 17.13 Symbols a macro creates: the package decision

A macro that defines names (`make-point`, `point-x`) must decide **which package** to intern them in. At expansion time, `*package*` is whatever the compiler happens to be reading in, which is usually, but not always, the caller's package. The robust choice is the package of the symbol the caller wrote for the name, so the generated names are where the caller will look for them.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defun prefixed-symbol (prefix name &optional (package (symbol-package name)))
  "Intern PREFIX-NAME in PACKAGE (by default the package of NAME). A symbol without a package,
such as a gensym, has no home to intern into, so this signals an error for it."
  (unless package
    (error "PREFIXED-SYMBOL: ~S has no home package; give one explicitly" name))
  (values (intern (format nil "~A-~A" prefix (symbol-name name)) package)))
```

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-prefixed-symbol
  (with-scratch-package (package :use '(:common-lisp))
    (let ((name (intern "POINT" package)))
      (check (eq (symbol-package (prefixed-symbol 'make name)) package))        ; where the caller looks
      (check (eq (symbol-package (prefixed-symbol 'make name package)) package))
      (check (eq (symbol-package (prefixed-symbol 'make name (find-package :cs))) (find-package :cs)))
      (check (string= (symbol-name (prefixed-symbol 'make name)) "MAKE-POINT"))))
  (check (handler-case (progn (prefixed-symbol 'make (gensym "P")) nil)
           (error (condition) (and (search "no home package" (princ-to-string condition)) t))))
  ;; with an explicit package even a gensym's NAME can be used
  (with-scratch-package (package :use '(:common-lisp))
    (let ((symbol (prefixed-symbol 'make (make-symbol "P") package)))
      (check (eq (symbol-package symbol) package))
      (check (string= (symbol-name symbol) "MAKE-P")))))
```

A symbol made by `gensym` has no home package (`symbol-package` returns `nil`), so `intern` cannot take it as a default, and the function signals an error that says so, which is better than interning into a surprising package. Chapter 24 treats the compile-time side of such helpers (`eval-when`).

## 17.14 Macros that write macros

A macro that expands into a `defmacro` needs two levels of everything: its own parameters (evaluated when it expands) and the generated macro's parameters (evaluated when *that* expands). Gensyms at the *outer* level name variables at the *inner* level, which is exactly the situation of `once-only`.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defmacro plus-alias (new old)
  "Define a macro NEW that expands (NEW args...) into (OLD args...). Written with nested backquotes."
  (with-gensyms (arguments)
    `(defmacro ,new (&rest ,arguments)
       `(,',old ,@,arguments))))

(plus-alias sum-of +)

(deftest test-macro-writing-macro
  (check (= (sum-of 1 2 3) 6))
  (check (equal (macroexpand-1 '(sum-of 1 2)) '(+ 1 2))))
```

`(plus-alias sum-of +)` expands into `(defmacro sum-of (&rest #:ARGUMENTS) `(,'+ ,@#:ARGUMENTS))`: the outer comma in `,',old` produces the symbol, the quote protects it, and the inner comma evaluates the quote. The generated macro's parameter is a gensym, so a caller's variable named `arguments` cannot clash with it. Writing macro-writing macros is a skill worth having and a trap worth fearing. The rule of Chapter 16 applies with extra force: if a function can build the form, write the function and test it, and add the macro on top.

## 17.15 A hygiene checker

The three bugs are mechanical enough that two of them can be found **without running the macro**. We check **capture** with Definition 1 (renaming the caller's variables must not change the meaning of the expansion), and **multiple evaluation** by looking for the argument forms in the expansion, by identity.

Both checks work on the small language of Chapter 14 (`let`, `lambda`, `setq`, `quote`, and function calls; `setf`, `if`, `list` are treated as calls, which is enough for names and scopes). They reuse `free-variables`, `alpha-rename` and `bound-variables` from that chapter and `equal-modulo-gensyms` from Chapter 16.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defun substitute-symbol (old new form)
  "Replace the symbol OLD by NEW everywhere in FORM except inside QUOTE forms. FORM must be a
proper list, as every form in the small language of Chapter 14 is."
  (cond ((eq form old) new)
        ((atom form) form)
        ((eq (car form) 'quote) form)
        (t (mapcar (lambda (sub) (substitute-symbol old new sub)) form))))

(defun introduced-binders (expansion arguments)
  "The variables that a LET or LAMBDA in EXPANSION binds and that no argument form binds: the
binders the MACRO introduced. Uninterned ones are left out, since nothing can collide with them.
Only LET and LAMBDA are understood (Chapter 14); DOTIMES, DO and LOOP are blind spots."
  (let ((from-arguments (loop for argument in arguments append (bound-variables argument))))
    (remove-if (lambda (variable)
                 (or (null (symbol-package variable)) (member variable from-arguments)))
               (bound-variables expansion))))
```

`substitute-symbol` replaces a symbol except under `quote`. `introduced-binders` is the set of variables bound in the expansion and not bound inside any argument: the macro's own binders. Uninterned ones are skipped, because nothing can collide with them.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defun capture-equivariant-p (expander arguments old new)
  "Is renaming the free variable OLD to NEW before expanding the same as renaming it afterwards?
Both sides are compared up to the names of bound variables. A macro whose binders cannot capture
passes; a macro with a binder named NEW fails, because only the first side keeps the binder and
the caller's variable apart."
  (flet ((rename-argument (argument) (substitute-symbol old new (alpha-rename argument))))
    (equal-modulo-gensyms
     (substitute-symbol old new (alpha-rename (apply expander arguments)))
     (alpha-rename (apply expander (mapcar #'rename-argument arguments))))))

(defun capture-violations (expander arguments)
  "A list of (VARIABLE . BINDER): VARIABLE occurs free in an argument, BINDER is a name the macro
binds, and a caller variable named BINDER would be captured, or already is when they are equal."
  (let* ((expansion (apply expander arguments))
         (binders (introduced-binders expansion arguments))
         (variables (remove-duplicates (loop for argument in arguments append (free-variables argument)))))
    (loop for binder in binders
          append (loop for variable in variables
                       unless (capture-equivariant-p expander arguments variable
                                                     (if (eq variable binder) (gensym "FRESH") binder))
                         collect (cons variable binder)))))
```

`capture-equivariant-p` is Definition 1 for one variable `old` and one new name. Both sides are renamed apart first, so binders cannot get in the way; then they are compared up to the names of uninterned symbols. For each binder `b` of the macro and each free variable `v` of an argument, `capture-violations` asks whether renaming `v` to `b` changes the meaning. When `v` is already `b` the caller has *already* hit the bug, so the new name is a fresh gensym instead: with a true capture the expansion does not agree with the renamed expansion.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(defun duplicated-arguments (expansion arguments)
  "Argument forms (conses, compared with EQ) that occur more than once in EXPANSION, as a list of
(FORM . COUNT). An atom cannot be told from an unrelated occurrence of itself, and evaluating one
twice is harmless, so atoms are not reported."
  (let ((counts '()))
    (labels ((walk (form)
               (cond ((not (consp form)) nil)
                     ((member form arguments :test #'eq)
                      (let ((entry (assoc form counts :test #'eq)))
                        (if entry (incf (cdr entry)) (push (cons form 1) counts))))
                     (t (walk (car form)) (walk (cdr form))))))
      (walk expansion))
    (remove-if-not (lambda (entry) (> (cdr entry) 1)) counts)))

(defun hygiene-report (macro-name &rest arguments)
  "Expand (MACRO-NAME . ARGUMENTS) once and report (:CAPTURE violations :DUPLICATED forms)."
  (flet ((expander (&rest forms) (macroexpand-1 (cons macro-name forms))))
    (list :capture (capture-violations #'expander arguments)
          :duplicated (mapcar #'car (duplicated-arguments (apply #'expander arguments) arguments)))))
```

`duplicated-arguments` finds argument forms that occur more than once **by identity**: backquote puts the *same object* into the expansion at every comma, so `eq` tells apart two occurrences of one argument from two arguments that happen to print alike. Atoms are ignored, because an atom cannot be told from an unrelated occurrence of itself and evaluating one twice is harmless.

```lisp
;;; [tested] lisp/ch17-hygiene.lisp
(deftest test-substitute-symbol
  (check (equal (substitute-symbol 'x 'y '(+ x (f x))) '(+ y (f y))))
  (check (equal (substitute-symbol 'x 'y '(list 'x x)) '(list 'x y)))
  (check (eq (substitute-symbol 'x 'y 'x) 'y))
  (check (equal (substitute-symbol 'x 'y '(let ((z x)) z)) '(let ((z y)) z))))

(defun sorted-pairs (pairs)
  (sort (copy-list pairs) #'string< :key (lambda (pair) (format nil "~A~A" (car pair) (cdr pair)))))

(deftest test-hygiene-report
  ;; the capture bug of Chapter 16, found without running the macro
  (let ((report (hygiene-report 'naive-swap 'a 'b)))
    (check (equal (sorted-pairs (getf report :capture)) '((a . tmp) (b . tmp))))
    (check (null (getf report :duplicated))))
  ;; the call that actually captures: the caller's own variable is called TMP
  (check (member '(tmp . tmp) (getf (hygiene-report 'naive-swap 'tmp 'other) :capture) :test #'equal))
  ;; the fixed macros are clean
  (check (null (getf (hygiene-report 'my-swap 'a 'b) :capture)))
  (check (equal (hygiene-report 'square-once '(incf n)) '(:capture nil :duplicated nil)))
  (check (equal (hygiene-report 'between-once '(f a) '(g b) '(h c)) '(:capture nil :duplicated nil)))
  ;; multiple evaluation: the argument form occurs twice in the expansion
  (let ((argument (list 'incf 'n)))
    (check (equal (getf (hygiene-report 'naive-square argument) :duplicated) (list argument))))
  ;; both forms occur twice in the TEXT of the expansion, though only one is evaluated twice
  (check (equal (length (getf (hygiene-report 'naive-max2 (list 'f 'a) (list 'g 'b)) :duplicated)) 2))
  ;; a binder the macro introduces with LET is found; DOTIMES is a blind spot of this checker
  (check (equal (sorted-pairs (getf (hygiene-report 'naive-repeat 3 '(push i seen)) :capture))
                '((i . n) (seen . n))))
  ;; intentional capture is reported too: that is the contract of AIF
  (check (equal (getf (hygiene-report 'aif '(find x y) '(list it) nil) :capture) '((it . it))))
  (check (null (getf (hygiene-report 'if-let '(found (find x y)) '(list found) nil) :capture))))
```

What the tests establish: the bug of Chapter 16 is found (`naive-swap` is flagged for each caller variable, and the call that actually has the caller's variable `tmp` is flagged too); the fixed macros are clean, including a `once-only` macro; multiple evaluation is found; `if-let` is clean; and `aif` is flagged, correctly.

**What the checker cannot see.** It needs the expansion in the small language, so a binder introduced by `dotimes`, `do`, `loop`, `flet`, `labels`, `prog`, `multiple-value-bind`, or a symbol macro is **invisible**: the test for `naive-repeat` reports `n` and not `i`. It does not see capture *in the other direction* (Section 17.8). It does not check **order**; Exercise 17.6 adds a static order check for conses, and `ch17-note` traces remain the general method. It is a check on the *given arguments*, so a capture bug that needs a particular name to appear can survive: that is why `capture-violations` generates the name from the binders it finds, and also why a macro's own tests must include a caller variable named like each of the macro's likely internal names, as the checklist of Section 17.16 says.

## 17.16 Correctness

* **Each bug has a kept buggy macro and a test that fails it**, and each fixed macro passes the same style of test: single evaluation by a counter, order by a trace, capture by a caller variable with the macro's likely name.
* **`once-only` is argued, not only tested.** *Claim:* for `(once-only (n₁ … nₖ) body)`, the expansion of the user's macro on forms `F₁ … Fₖ` is `(let ((g₁ F₁) … (gₖ Fₖ)) B)`, where `B` is the value of `body` with each `nᵢ` bound to `gᵢ`. *Proof.* By construction, since the macro returns code that builds exactly that list. Then: (a) by the rule for `let` (Section 17.5), `F₁ … Fₖ` are evaluated once each, in this order, in the caller's scope; (b) each `gᵢ` is a gensym made during this expansion, so it is fresh for every `Fⱼ` (Definition 4), and no `Fⱼ` can mention it, nor can any init-form see another `gᵢ`; (c) `B` mentions the `gᵢ` and never the `Fᵢ`, so no form is duplicated; and a caller variable mentioned in the user's body cannot be hidden by a `gᵢ`, because the `gᵢ` are fresh for everything the caller wrote (Definition 4). ∎ The only fact about `gensym` that the argument uses is that every call returns a new object; Section 17.9 shows how printing and reading an *expansion* back can destroy the sharing that the proof relies on inside a single expansion.
* **The property tests** compare a macro with the *function* it models, on values and on evaluation traces, for 200 random cases (`between-once`) and 200 random vectors and indexes (`swap-places`).
* **The checker** is tested on kept buggy and fixed macros, and its two blind spots are pinned by a test, so that they are documented behavior and not a surprise.
* **Mutation testing** (Verification Record): 13 deliberate bugs in the chapter code, each of which must be caught.
* **Not covered:** capture checking beyond `let` and `lambda`; multiple values returned by arguments (a binding in `once-only` keeps only the primary value, which is the right behavior for most macros and wrong for a macro that passes values through); `&environment` use beyond `get-setf-expansion`; compile-time warnings that other implementations might give; other implementations.

## 17.17 Complexity

`once-only` over *k* names costs O(*k*) at each expansion (one gensym and one binding each) and adds *k* bindings to the program; run-time cost is *k* variable bindings, which a compiler removes or keeps in registers. `swap-places` costs O(size of the two places) at expansion. `capture-violations` calls the expander 2·*b*·*v* + 1 times for *b* introduced binders and *v* free variables of the arguments, and each call is followed by an `alpha-rename` and an `equal-modulo-gensyms` comparison, both linear in the size of the expansion up to the number of distinct gensyms. `duplicated-arguments` is O(size of the expansion × number of arguments). These are read from the code and **not measured**.

## 17.18 Practical applications

Every macro that takes an expression and uses it twice: bounds tests (`between`), `min`/`max`-like forms, `incf`-like read-modify-write on places, loops that need a limit stored once, unwinding forms, and testing macros (the `check` of the harness evaluates its argument once and records it). Libraries ship `with-gensyms` and `once-only` for this purpose (Alexandria is the common one); their options differ from this chapter's, which I have not tested. Anaphoric macros appear in many libraries, usually exported with their anaphor. The place machinery is how `incf`, `push`, `pop`, `rotatef` and `setf` themselves are written.

## 17.19 Alternatives and comparisons

| Problem | Tool | Note |
|---|---|---|
| a temporary variable in an expansion | `gensym`, or `with-gensyms` | one per variable, made when the macro expands |
| a value used several times | `once-only`, or a function | if a function can do it, a function evaluates once, left to right, by itself |
| a modification of a place | `get-setf-expansion`, `define-modify-macro`, or `setf` functions | `define-modify-macro` is simplest when the update is a function of the old value and some arguments |
| a name the caller should see | an argument naming it (`if-let`), or an exported anaphor | explicit is better in shared code |
| a readable name for an uninterned symbol | `make-symbol` | exact name; no counter |
| a symbol that must persist | `intern` in a chosen package | not `gentemp` |
| hygiene by construction | Scheme-style `syntax-rules` | not part of Common Lisp; see the readings in 17.23 |
| a call that must not be capturable | global function object, or standard operators | Section 17.8 |

## 17.20 Common mistakes

* **A fixed temporary name** (`tmp`, `result`, `i`, `n`): captured by a caller who uses it (tested with `naive-repeat`, `naive-swap`).
* **Writing an argument form in the expansion twice**, or in an order other than the call's (tested with `naive-square`, `naive-max2`, `naive-between`).
* **Forgetting the comma** before a gensym variable in the template, which leaves a free variable in the expansion (tested with `half-fixed-swap`).
* **Binding the gensym and using the wrong variable**, which the compiler reports as an undefined variable only when the expansion is compiled.
* **Assuming `(let ((x ,a) (y ,b)) ...)` can see `x` in `b`.** It cannot; `let` is parallel in scope (Section 17.5). Use `let*` only when a later init-form must see an earlier variable, and then mind the capture.
* **Using `gentemp`**, which interns (tested).
* **Writing an expansion to text and reading it back**, which splits one gensym into several (tested).
* **Interning generated names in `*package*`** instead of the package of the name the caller gave (tested).
* **Assuming a place may be written twice**: `(setf (aref v (incf i)) (1+ (aref v (incf i))))` (tested for `my-swap` and `toggle`).
* **Skipping the binding for variable symbols** in `once-only` (Exercise 17.7).
* **Assuming a checker that sees `let` and `lambda` sees every binder** (tested: `dotimes` is invisible to it).
* **Relying on a library macro's exact expansion**, which is implementation-specific.

## 17.21 Macro Verdict

| Construct | Verdict |
|---|---|
| `once-only` | **Macro earns its keep**: it removes a repeated, error-prone pattern, and it binds names that the user's macro body supplies, which a function cannot do. Libraries already have one; this is for understanding. |
| `bind-once` (Exercise 17.7) | **A function** that does the form-building work; the usual shape is a function with a thin macro on top, and Exercise 17.7 shows the function. |
| `swap-places` | **`rotatef` is the right answer** in programs; this macro exists to show `get-setf-expansion`. |
| `aif`, `awhen` | **Marginal.** They work, they capture on purpose, and `if-let` is clearer in shared code; fine for short local idioms with the anaphor documented and exported. |
| `if-let` | **Macro earns its keep** (it binds a name the caller supplies), and is the explicit alternative to the anaphor. |
| `repeat-times`, `square-once`, `between-once` | **Teaching macros.** `dotimes`, `*` and `<=` with `let` do the same; `between-once` is justified only as the smallest example of `once-only`. |
| `naive-*`, `half-fixed-swap`, `blind-capture` | **Kept bugs**, for the tests. |
| `plus-alias` | **Demonstration** of nested backquote; not for use (a function alias, `(setf (fdefinition ...))`, or `define-compiler-macro`, is simpler). |
| `hygiene-report` and its helpers | **Functions**, a testing aid for the small language of Chapter 14; not a general macro checker. |
| `prefixed-symbol` | **Function** used at expansion time. |

## 17.22 Exercises

1. **(Beginner)** Four macros are given in the solutions: `ex17-abs-diff`, `ex17-with-counter`, `ex17-clamp` and `ex17-average`. For each, say whether it has the capture bug, the multiple-evaluation bug, the order bug, or no bug, and write a test that shows it. (One of them has no bug; one has a bug that `hygiene-report` cannot see.)
2. **(Beginner)** With `*gensym-counter*` bound to 40, predict the names of `(gensym)`, `(gensym "A")`, `(make-symbol "A")` and `(gensym)` in that order, and the final value of the counter. Check.
3. **(Intermediate)** Write `max-of (a b)` with `once-only`: each form is evaluated once, `a` first, and it returns `a` when they are equal. Test the shape, the order, the absence of capture, and agreement with `max` on random integers.
4. **(Intermediate)** Write `alambda`, an anaphoric `lambda` whose body can call itself through a local function `self`. Show that nesting hides the outer `self`, and what `hygiene-report` says.
5. **(Intermediate)** Write `toggle (place)` that sets a place to its logical negation, evaluating the place's subforms once. Show the bug that naming the place twice has, with `(aref flags (incf i))`.
6. **(Advanced)** Write `argument-order-preserved-p (expansion arguments)` that checks, by the identity of argument conses, that the arguments occur in the expansion in the order of the call. Test it on `naive-between`, `between-once`, `naive-pair-reversed` and `pair-reversed`.
7. **(Advanced)** Write `bind-once (forms function &key (skip #'constantp))`, the function underneath `once-only`, which does not bind forms for which `skip` is true. Show that skipping constants is safe and that skipping variable symbols is not, with a counterexample using `setq`.
8. **(Advanced)** Run `hygiene-report` on `my-or`, `my-and` and `while` from Chapter 16 and say what the reports mean. Then write one macro with a capture that the report **cannot** see, show that the report is clean, and show the capture with a test.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 17.23 Further reading

* *Common Lisp HyperSpec*: `gensym`, `gentemp`, `make-symbol`, `*gensym-counter*`, `*print-gensym*`, `*print-circle*`; `let`; `get-setf-expansion`; section 2.4.6 (backquote, including nested backquote); and section 11.1.2.1.2 (constraints on the `COMMON-LISP` package for conforming programs).
* Graham, *On Lisp*, Prentice Hall, 1993, chapter 9 (variable capture) and chapter 14 (anaphoric macros).
* Seibel, *Practical Common Lisp*, Apress, 2005, chapter 8 (`with-gensyms` and `once-only`).
* Hoyte, *Let Over Lambda*, 2008, chapter 3 (macro writing).
* Kohlbecker, Friedman, Felleisen, and Duba, "Hygienic macro expansion," *LFP 1986*, and Clinger and Rees, "Macros that work," *POPL 1991*: the systematic solution to capture that Scheme chose.
* Dybvig, Hieb, and Bruggeman, "Syntactic abstraction in Scheme," *Lisp and Symbolic Computation* 5(4), 1993: the `syntax-case` system, which gives hygiene with the ability to break it on purpose.

## 17.24 Chapter summary

* A macro takes over three jobs the compiler does for a function: evaluating arguments once, in order, in the caller's scope. Each can be done wrong, and each has a test (a counter, a trace, a caller variable with the macro's name).
* Capture runs both ways: the macro's binders hide the caller's variables, and the caller's `flet` or `macrolet` replaces the functions an expansion calls. Expanding into standard operators, or calling a global function object, avoids the second.
* `gensym` makes an uninterned symbol and increments a counter; `make-symbol` makes one with exactly the name given and no counter; `gentemp` interns, and should not be used for this. Printing a form and reading it back breaks the sharing of a gensym unless `*print-circle*` is on.
* `once-only` binds each argument form to a fresh variable with one `let`, so every form is evaluated once, in the order of the call, in the caller's scope. It runs at three times, and the proof uses two facts about `let` and one about gensyms.
* A macro that writes a place must use `get-setf-expansion`; `my-swap` is correct only for variables. `rotatef`, `incf`, `push` do this for you.
* An anaphoric macro captures on purpose: export the anaphor and document it, or let the caller choose the name.
* Generated names are interned in the package of the caller's own symbol, not in `*package*`.
* Two of the three bugs, capture and duplication, can be found without running the macro, on a small language; the third, order, needs a trace. The checker has known blind spots, and a test pins them.

---

# Chapter 18: Conditions and Restarts

## 18.1 Learning objectives

* explain why Common Lisp separates **signaling** a problem, **choosing** how to respond, and **recovering**, and what each of `signal`, `warn`, `error` and `cerror` does when nobody is listening;
* define condition classes with slots and reports, and read the data in the standard conditions instead of parsing messages;
* state the **handler search order** precisely, and check it against a small executable model;
* choose between `handler-case` and `handler-bind` by what each does to the stack, and say which can use a restart;
* write a library function that **offers restarts** and callers that **choose a policy**, without changing the library;
* use the standard restarts (`use-value`, `store-value`, `continue`, `muffle-warning`) and say why a restart name is a *symbol*;
* write a retry abstraction as a function with a thin macro over it, and explain why the handler binding is not evaluated;
* explain what a condition handler can see that a `handler-case` clause cannot, and why broad handlers hide bugs;
* signal and handle conditions **while a macro expands**, and say what `compile-file` does with them.

## 18.2 Motivation

Chapter 16 showed a macro that signaled an error while it expanded, and Chapter 17 used `handler-case` in nearly every test. We used a mechanism without explaining it. This chapter does, because it is the part of Common Lisp that most differs from other languages, and the part that most rewards understanding.

In many languages a failure does three things at once. It **announces** that something went wrong, it **selects** the code that will respond, and it **destroys** the stack between the failure and that code. By the time the response runs, everything that knew how to recover is gone. A library that reads a file full of rows has to choose, at the place where it finds a bad row, between giving up and guessing, because that is the last moment at which it can do anything else. But the *library* does not know whether the caller prefers to skip, to substitute, or to stop: the caller does.

Common Lisp separates the three jobs. The code that finds the problem **signals** a condition and may offer **restarts**, which are named ways of continuing. Code far above it **handles** the condition and chooses a restart. The stack has not been unwound when the handler runs, so the restart is still there. This is the division of labor that the chapter title names: the low-level code supplies the **mechanism** of recovery, the high-level code supplies the **policy**.

## 18.3 Intuitive explanation

Think of a hospital. A nurse who finds a patient in trouble raises an alarm (*signal*); she does not decide what happens, because she does not know the hospital's policies. The alarm goes up through the chain of people responsible, nearest first. Each one may act or may say "not mine" and let it pass on (*decline*). The nurse also knows what can be done at the bedside: call a doctor, move the patient, use the defibrillator. Those are the **restarts**, and the person who finally decides picks one of them. Nobody has left their post: the nurse is still standing at the bedside while the decision is made.

```mermaid
flowchart TD
    S["(signal c) or (error c)"] --> H{"next handler whose type fits c, innermost first"}
    H -- "none left" --> N["signal returns NIL; error enters the debugger"]
    H -- "found" --> R["call the handler, on top of the signaler's stack"]
    R -- "the handler returns" --> H
    R -- "invoke-restart" --> U["unwind to the restart-case and run its clause"]
    R -- "return-from or throw, which is what handler-case does" --> V["unwind to the handler-case and run its clause"]
```

The diagram has one thing to remember: **a handler runs before the stack is unwound.** It can look at the state at the moment of the failure and can invoke any restart that is still in scope. Unwinding happens when control transfers, either to a restart or to a `handler-case`.

| Function | When nobody handles it | Returns |
|---|---|---|
| `signal` | nothing happens | `NIL` |
| `warn` | prints the warning to `*error-output*` | `NIL` |
| `error` | the debugger is invoked | never returns normally |
| `cerror` | the debugger is invoked, with a `continue` restart | `NIL` if `continue` is used |

## 18.4 Formal definition

At every moment of a running program there are two stacks, and both follow the dynamic extent of the forms that created them.

* The **handler stack** *H = [K₁ … Kₘ]* lists *clusters*, innermost first. A cluster *K = [(τ₁, f₁) … (τⱼ, fⱼ)]* is the list of bindings of one `handler-bind`, in the order written; each *τ* is a type specifier and each *f* a function of one argument.
* The **restart stack** *R = [r₁ … rₙ]* lists restarts, innermost first. A restart has a name, a function, an optional applicability test, and a report.

**`signal(c)`** (HyperSpec, *signal*) runs this procedure. For *i* from 1 to *m*, and for each binding *(τ, f)* of *Kᵢ* in order: if *c* is of type *τ*, call *f(c)* **with the handler stack set to [Kᵢ₊₁ … Kₘ]**; if *f* returns, go on. When the stacks are exhausted, return `NIL`.

**`error(c)`** is `signal(c)` followed by the debugger, so it never returns. **`warn(c)`** is `signal(c)` inside a `muffle-warning` restart, then prints the warning and returns `NIL`. **`cerror`** is `error` inside a `continue` restart.

**`handler-bind`** pushes a cluster for the dynamic extent of its body. **`restart-case`** pushes restarts for the dynamic extent of its form; invoking one **unwinds** to its `restart-case` and returns the value of its clause as the value of the `restart-case`. **`handler-case`** is a derived form: a handler that transfers control. For one clause,

> (handler-case *form* (*τ* (*v*) *body*))  ≡  (block *b* (let ((*v* (block *h* (handler-bind ((*τ* (lambda (*c*) (return-from *h* *c*)))) (return-from *b* *form*))))) *body*))

so the clause runs *after* the unwinding done by `return-from`. A **restart is found by name**: `(find-restart 'name)` returns the innermost restart of that name (optionally one whose test accepts a given condition), and a restart object is valid only during the dynamic extent of its `restart-case`.

**Definition (policy and mechanism).** Code that detects a problem and knows the possible recoveries establishes restarts (the *mechanism*). Code that knows which recovery is appropriate establishes handlers that invoke them (the *policy*). A design is *separated* when changing the policy requires no change to the mechanism.

## 18.5 Mathematical foundations

Two facts about **dynamic extent** carry the chapter. First, stacks are last-in first-out: the innermost handler or restart is the most recently established. Second, control transfers unwind the stack in the same order, running the cleanup forms of `unwind-protect` from the inside out. A handler of `handler-bind` runs *before* a transfer, so before any cleanup between the signaler and the `handler-case`; a clause of `handler-case` runs *after* it.

The semantics above is a **model small enough to execute**, and Section 18.19 does so. The procedure for `signal` is a left-to-right scan of a list, and we can state its consequences as theorems.

**Theorem 1 (search order).** The functions called by `signal(c)`, if none transfers control, are exactly the bindings of *H* whose type fits *c*, innermost cluster first and in written order within a cluster. *Proof.* By the definition of `signal`. ∎

**Theorem 2 (a `handler-case` ends the search).** If the first applicable binding found is the handler of a `handler-case` clause, no binding of an outer cluster is called. *Proof.* That handler does `return-from`, which does not return to the scan. ∎

**Theorem 3 (a handler is not active inside itself).** While *f* of *Kᵢ* runs, the active handlers are *Kᵢ₊₁ … Kₘ* only; so a condition signaled by *f* is never offered to *f*, to a sibling binding, or to any inner cluster. *Proof.* By the definition. ∎ (This prevents a handler from recursing on the conditions it signals itself.)

Searching costs one type test per active binding in the worst case, and finding a restart one comparison per active restart. Both are linear in the number of active bindings or restarts. That is read from the definition and **not measured** here.

## 18.6 How it works: pseudocode

```text
signal(c):
    for each cluster K in handler-stack, innermost first:
        for each (type, f) in K, in order:
            if c is of type:
                with handler-stack := the clusters outside K:
                    f(c)                           ; may transfer control; if it returns, continue
    return nil

handler-case(form, clauses):                       ; handler-case as a transfer of control
    result := block h:
                  handler-bind each clause's type to: (return-from h (clause, condition))
                  return-from b: form              ; form completed normally
    run the matching clause's body on the condition, after the unwinding

mechanism and policy:
    parse-row(text):                               ; mechanism
        if malformed: restart-case (error 'malformed-row)
                         use-value(replacement) -> replacement
    parse-rows(lines):                             ; mechanism
        for each line: restart-case parse-row(line)  skip-row() -> skip
    policy-skip(lines):    handler-bind malformed-row -> invoke-restart skip-row;  parse-rows
    policy-strict(lines):  handler-case malformed-row -> report the row number;    parse-rows
```

## 18.7 Common Lisp implementation: conditions are objects

A condition is an instance of a class defined by `define-condition`. The slots carry the data a handler needs; the optional `:report` function says how the condition prints. A condition that is not an `error` can be signaled without any harm if nobody handles it.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(in-package :cs)
(define-condition import-failure (error)
  ((source :initarg :source :reader import-failure-source :initform "memory"))
  (:documentation "Base class of everything that can go wrong while importing rows."))

(define-condition malformed-row (import-failure)
  ((row-number :initarg :row-number :reader malformed-row-number)
   (text :initarg :text :reader malformed-row-text))
  (:report (lambda (condition stream)
             (format stream "Row ~D is malformed: ~S"
                     (malformed-row-number condition) (malformed-row-text condition)))))

(define-condition progress-notice (condition)
  ((percent :initarg :percent :reader notice-percent))
  (:documentation "Not an error: it reports progress, and nothing needs to handle it."))
```

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-condition-classes
  (let ((condition (make-condition 'malformed-row :row-number 3 :text "bad")))
    (check (typep condition 'import-failure))
    (check (typep condition 'error))
    (check (typep condition 'serious-condition))
    (check (string= (import-failure-source condition) "memory"))          ; the :initform
    (check (string= (princ-to-string condition) "Row 3 is malformed: \"bad\"")))
  (check (not (typep (make-condition 'progress-notice :percent 5) 'error)))
  (check (not (typep (make-condition 'progress-notice :percent 5) 'warning)))
  ;; the standard hierarchy, as the standard defines it
  (check (and (subtypep 'warning 'condition) (subtypep 'serious-condition 'condition)))
  (check (and (subtypep 'error 'serious-condition) (subtypep 'storage-condition 'serious-condition)))
  (check (not (subtypep 'storage-condition 'error)))                      ; serious, but not an ERROR
  (check (not (subtypep 'warning 'error)))
  (check (and (subtypep 'division-by-zero 'arithmetic-error) (subtypep 'arithmetic-error 'error)))
  (check (and (subtypep 'unbound-variable 'cell-error) (subtypep 'undefined-function 'cell-error)))
  (check (and (subtypep 'type-error 'error) (subtypep 'parse-error 'error)))
  (check (and (subtypep 'simple-error 'simple-condition) (subtypep 'simple-error 'error))))
```

Three habits follow from this. **Give each kind of problem its own class**, and put in slots what a handler might need (the row number), not only a message. **Handle the narrowest class** the code can deal with. And **read the data in the standard conditions** rather than parsing their text: the next test uses `arithmetic-error-operands`, `type-error-datum`, `cell-error-name` and the format control of a `simple-error`. (`ch18-opaque` is a test helper that returns its argument in a way the compiler cannot see through: without it SBCL proves at compile time that `(+ 1 "2")` is an error, and warns. The warning is correct, and it would be noise in a test that causes the error on purpose.)

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(declaim (notinline ch18-opaque))
(defun ch18-opaque (x)
  "Return X, in a way the compiler cannot see through: it keeps it from proving a type error at
compile time in the tests that deliberately cause one."
  x)
```

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-standard-condition-data
  ;; The standard conditions carry data in slots, so handlers need not parse messages.
  (check (equal (handler-case (/ 1 (parse-integer "0"))
                  (division-by-zero (condition)
                    (list (arithmetic-error-operation condition)
                          (arithmetic-error-operands condition))))
                '(/ (1 0))))
  (check (handler-case (+ 1 (ch18-opaque "2"))
           (type-error (condition)
             (and (equal (type-error-datum condition) "2")
                  (not (typep (type-error-datum condition) (type-error-expected-type condition)))))))
  (let ((name (make-symbol "NOPE")))
    (check (handler-case (funcall name)
             (undefined-function (condition) (eq (cell-error-name condition) name))))
    (check (handler-case (symbol-value name)
             (unbound-variable (condition) (eq (cell-error-name condition) name)))))
  (check (equal (handler-case (error "bad value ~D" 5)
                  (simple-error (condition)
                    (list (simple-condition-format-control condition)
                          (simple-condition-format-arguments condition))))
                '("bad value ~D" (5))))
  (check (handler-case (parse-integer "x") (parse-error () t)))
  ;; ERROR given a condition type and initargs makes the condition itself
  (check (eql (handler-case (error 'malformed-row :row-number 7 :text "x")
                (malformed-row (condition) (malformed-row-number condition)))
              7)))
```

## 18.8 `signal`, `warn`, `error`, `cerror`

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun long-job ()
  "Report progress as it goes. Nothing needs to be listening."
  (loop for percent in '(0 50 100)
        do (signal 'progress-notice :percent percent))
  :done)
```

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-signal-warn-error-cerror
  ;; SIGNAL with no handler returns NIL, and the job goes on
  (check (null (signal 'progress-notice :percent 1)))
  (check (eq (long-job) :done))
  ;; a handler that returns declines; the signaler continues
  (let ((seen '()))
    (handler-bind ((progress-notice (lambda (condition) (push (notice-percent condition) seen))))
      (check (eq (long-job) :done)))
    (check (equal (reverse seen) '(0 50 100))))
  ;; WARN prints (here: to a string) and returns NIL
  (let* ((out (make-string-output-stream))
         (value (let ((*error-output* out)) (warn "careful ~D" 7))))
    (check (null value))
    (check (search "careful 7" (get-output-stream-string out))))
  ;; a handler can silence a warning with the MUFFLE-WARNING restart
  (let* ((out (make-string-output-stream))
         (value (let ((*error-output* out))
                  (handler-bind ((warning #'muffle-warning)) (warn "silent")))))
    (check (null value))
    (check (string= (get-output-stream-string out) "")))
  ;; ERROR never returns normally: only a non-local exit leaves it
  (check (eq (block outer
               (handler-bind ((error (lambda (condition)
                                       (declare (ignore condition))
                                       (return-from outer :left))))
                 (error "boom")
                 :returned))
             :left))
  ;; CERROR is ERROR with a CONTINUE restart; when it is used, CERROR returns NIL
  (check (null (handler-bind ((error (lambda (condition)
                                       (declare (ignore condition))
                                       (invoke-restart 'continue))))
                 (cerror "Go on" "odd"))))
  ;; IGNORE-ERRORS returns NIL and the condition
  (multiple-value-bind (value condition) (ignore-errors (error "x"))
    (check (null value))
    (check (typep condition 'simple-error))))
```

`long-job` shows why `signal` exists next to `error`: a program can **announce** something (progress, a deprecation, a retry) and carry on, whether or not anything is listening. A handler that merely returns has *declined*, and the signaler continues. `warn` is `signal` of a `warning` plus a default action, printing, which a handler can suppress with the `muffle-warning` restart. `error` has no default action but the debugger; the only ways out of it are a transfer of control by a handler or the use of a restart, which is why the test leaves `error` with a `return-from`.

## 18.9 Handler search order

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-handler-search-order
  ;; inner handlers run first; returning declines and the search goes outward
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :outer nil))))
    (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :inner nil))))
      (signal 'progress-notice :percent 0)))
  (check (equal (reverse *ch17-trace*) '(:inner :outer)))
  ;; inside ONE handler-bind, the bindings are tried from top to bottom
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :first nil)))
                 (condition (lambda (c) (declare (ignore c)) (ch17-note :second nil))))
    (signal 'progress-notice :percent 0))
  (check (equal (reverse *ch17-trace*) '(:first :second)))
  ;; a handler runs with only the OUTER handlers active: a condition signaled inside it
  ;; reaches the outer handler, never the handler that is running
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c) (declare (ignore c)) (ch17-note :outer nil))))
    (handler-bind ((progress-notice (lambda (c)
                                      (declare (ignore c))
                                      (ch17-note :inner-start nil)
                                      (signal 'progress-notice :percent 1)
                                      (ch17-note :inner-end nil))))
      (signal 'progress-notice :percent 0)))
  (check (equal (reverse *ch17-trace*) '(:inner-start :outer :inner-end :outer)))
  ;; ...and not to a sibling binding of the same HANDLER-BIND either
  (setf *ch17-trace* '())
  (handler-bind ((progress-notice (lambda (c)
                                    (declare (ignore c))
                                    (ch17-note :a-start nil)
                                    (signal 'progress-notice :percent 1)   ; B is not active here
                                    (ch17-note :a-end nil)))
                 (progress-notice (lambda (c) (declare (ignore c)) (ch17-note :b nil))))
    (signal 'progress-notice :percent 0))
  (check (equal (reverse *ch17-trace*) '(:a-start :a-end :b))))
```

The first block is Theorem 1 observed: the inner handler runs first, declines by returning, and the outer one runs. The second is the order *within* a cluster. The third and fourth are Theorem 3: the handler that runs sees only the handlers outside its own `handler-bind`, so the condition it signals reaches `:outer` and neither itself nor, in the fourth block, its sibling `:b`, which runs once, after `:a-end`, as the continuation of the original search.

## 18.10 `handler-case` versus `handler-bind`

| | `handler-case` | `handler-bind` |
|---|---|---|
| The handler runs | **after** unwinding to the `handler-case` | **where the condition was signaled**, on top of the stack |
| Can use a restart established below it | no: those frames are gone | **yes** |
| Can see the dynamic state at the signal | no | **yes** |
| Can decline | no: running a clause is the exit | yes: return |
| Typical use | recover and continue after the form | choose a restart; log; observe |

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun signal-with-restart ()
  "Signal an error from a place that knows how to recover."
  (restart-case (error "x")
    (my-restart () :restarted)))

(deftest test-handler-case-versus-handler-bind
  ;; the order of events: handler (stack intact), cleanup (unwinding), clause (unwound)
  (setf *ch17-trace* '())
  (handler-case
      (handler-bind ((error (lambda (c) (declare (ignore c)) (ch17-note :handler nil))))
        (unwind-protect (error "boom")
          (ch17-note :cleanup nil)))
    (error () (ch17-note :clause nil)))
  (check (equal (reverse *ch17-trace*) '(:handler :cleanup :clause)))
  ;; a handler-bind handler can use a restart established below it...
  (check (eq (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'my-restart))))
               (signal-with-restart))
             :restarted))
  ;; ...and sees it with FIND-RESTART; a handler-case clause runs after the unwinding, and cannot
  (let ((seen-by-handler nil))
    (handler-case
        (handler-bind ((error (lambda (c)
                                (declare (ignore c))
                                (setf seen-by-handler (and (find-restart 'my-restart) t)))))
          (signal-with-restart))
      (error () nil))
    (check seen-by-handler))
  (check (null (handler-case (signal-with-restart) (error () (find-restart 'my-restart)))))
  ;; the first applicable clause, in the order written, is the one that runs
  (check (eq (handler-case (error 'malformed-row :row-number 1 :text "x")
               (error () :general)
               (malformed-row () :specific))
             :general))
  (check (eq (handler-case (error 'malformed-row :row-number 1 :text "x")
               (malformed-row () :specific)
               (error () :general))
             :specific))
  ;; :NO-ERROR runs, outside the handlers, when the form returns normally
  (check (eql (handler-case (+ 1 2) (error () :failed) (:no-error (value) (* value 10))) 30)))
```

The first test is the order of events: the `handler-bind` handler runs first, then the cleanup form of `unwind-protect` that lies between the signal and the `handler-case`, then the clause. The next two show what the stack buys: a `handler-bind` handler can invoke `my-restart` and can find it, while after a `handler-case` the restart has gone. The last tests are two small rules: the **first applicable clause in the order written** is the one that runs (so a broad clause before a narrow one hides it), and `:no-error` runs when the form returns normally, outside the handlers.

## 18.11 Restarts

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-restarts
  (check (null (find-restart 'my-restart)))                                ; none outside the extent
  (check (restart-case (typep (find-restart 'my-restart) 'restart) (my-restart () nil)))
  (check (eql (restart-case (invoke-restart 'twice 21) (twice (x) (* x 2))) 42))   ; arguments
  ;; the innermost restart of that name is found
  (check (eq (restart-case (restart-case (invoke-restart 'r) (r () :inner)) (r () :outer)) :inner))
  ;; COMPUTE-RESTARTS lists them innermost first
  (check (equal (restart-case
                    (restart-case
                        (loop for restart in (compute-restarts)
                              when (member (restart-name restart) '(ra rb))
                                collect (restart-name restart))
                      (ra () nil))
                  (rb () nil))
                '(ra rb)))
  ;; :REPORT describes the restart
  (check (search "skip it"
                 (restart-case (with-output-to-string (stream)
                                 (princ (find-restart 'skippable) stream))   ; inside its extent
                   (skippable () :report "skip it" nil))))
  ;; :TEST makes a restart applicable only to some conditions
  (restart-case
      (progn
        (check (find-restart 'only-malformed (make-condition 'malformed-row :row-number 1 :text "")))
        (check (null (find-restart 'only-malformed (make-condition 'progress-notice :percent 1)))))
    (only-malformed () :test (lambda (condition) (typep condition 'malformed-row)) nil))
  ;; WITH-SIMPLE-RESTART returns NIL and T when its restart is used
  (check (equal (multiple-value-list
                 (handler-bind ((error (lambda (c) (declare (ignore c)) (invoke-restart 'skip))))
                   (with-simple-restart (skip "Skip this") (error "boom"))))
                '(nil t))))
```

A restart has a name and is found by it, innermost first, which is why a `restart-case` inside another with the same name shadows it. `compute-restarts` lists them, innermost first. A restart may have a `:report` (what a debugger shows) and a `:test` that decides for which conditions it applies. `with-simple-restart` is the shortest: invoking it returns `NIL` and `T`.

> **A restart object has the dynamic extent of its `restart-case`.** In SBCL the object may be allocated on the stack. My first draft of the `:report` test above printed the restart *after* leaving the `restart-case`, and SBCL stopped with a memory fault, which is what "undefined" can look like. The test now prints the restart inside its extent. Use restart *names* (symbols), not restart objects, outside the code that established them.

## 18.12 Mechanism and policy: an importer

A function that reads rows has a real design problem. A row with the wrong number of fields can be skipped, replaced by a default, or can stop the whole import, and only the caller knows. The function offers what it can do and says nothing about what it should.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun parse-row (text number)
  "The two fields of the row TEXT, which must contain exactly one comma. A malformed row signals
MALFORMED-ROW and offers the restart USE-VALUE, which makes PARSE-ROW return a replacement."
  (let ((comma (position #\, text)))
    (if (and comma (= (count #\, text) 1))
        (list (subseq text 0 comma) (subseq text (1+ comma)))
        (restart-case (error 'malformed-row :row-number number :text text)
          (use-value (replacement) replacement)))))

(defun parse-rows (lines)
  "Parse every line. This is MECHANISM: it has no opinion on what to do about a bad row. It
offers the restart SKIP-ROW, around each row, because only it knows how to leave a row out."
  (loop for line in lines
        for number from 1
        for row = (restart-case (parse-row line number)
                    (skip-row () :skip))
        unless (eq row :skip)
          collect row))
```

The two restarts are established at **different levels**, each by the code that knows how to carry it out: `parse-row` can substitute a value for *its* result, `parse-rows` can leave a row out of *its* list. The policies live with the caller:

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun parse-rows-skipping (lines)
  "POLICY 1: leave bad rows out."
  (handler-bind ((malformed-row (lambda (condition)
                                  (declare (ignore condition))
                                  (invoke-restart 'skip-row))))
    (parse-rows lines)))

(defun parse-rows-substituting (lines replacement)
  "POLICY 2: replace each bad row by REPLACEMENT."
  (handler-bind ((malformed-row (lambda (condition)
                                  (declare (ignore condition))
                                  (invoke-restart 'use-value replacement))))
    (parse-rows lines)))

(defun parse-rows-strictly (lines)
  "POLICY 3: give up at the first bad row, reporting its number."
  (handler-case (parse-rows lines)
    (malformed-row (condition) (list :failed (malformed-row-number condition)))))
```

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-importer-and-policies
  (let ((lines '("a,b" "oops" "c,d" "e,f,g")))
    (check (equal (parse-rows-skipping lines) '(("a" "b") ("c" "d"))))
    (check (equal (parse-rows-substituting lines '("?" "?"))
                  '(("a" "b") ("?" "?") ("c" "d") ("?" "?"))))
    (check (equal (parse-rows-strictly lines) '(:failed 2)))
    (check (equal (parse-rows '("a,b" "c,d")) '(("a" "b") ("c" "d")))))   ; no bad rows: no policy needed
  (check (null (parse-rows '())))
  (check (null (parse-rows-skipping '("x" "y"))))
  (check (equal (handler-case (parse-row "bad" 9) (malformed-row (c) (malformed-row-number c))) 9))
  ;; inside a handler both restarts are visible, USE-VALUE (the innermost) first
  (check (equal (let ((names '()))
                  (handler-bind ((malformed-row
                                   (lambda (condition)
                                     (declare (ignore condition))
                                     (setf names (loop for restart in (compute-restarts)
                                                       when (member (restart-name restart)
                                                                    '(use-value skip-row))
                                                         collect (restart-name restart)))
                                     (invoke-restart 'skip-row))))
                    (parse-rows '("bad")))
                  names)
                '(use-value skip-row)))
  ;; the three policies agree with a model on random lines, with the library untouched
  (check (for-all ((lines (lambda (rng)
                            (loop repeat (random-below rng 7)
                                  collect (coerce (loop repeat (random-below rng 5)
                                                        collect (char "ab," (random-below rng 3)))
                                                  'string)))))
           (flet ((good-p (line) (= (count #\, line) 1))
                  (fields (line) (let ((p (position #\, line)))
                                   (list (subseq line 0 p) (subseq line (1+ p))))))
             (let* ((good (remove-if-not #'good-p lines))
                    (first-bad (position-if-not #'good-p lines)))
               (and (equal (parse-rows-skipping lines) (mapcar #'fields good))
                    (equal (parse-rows-substituting lines :bad)
                           (mapcar (lambda (line) (if (good-p line) (fields line) :bad)) lines))
                    (equal (parse-rows-strictly lines)
                           (if first-bad
                               (list :failed (1+ first-bad))
                               (mapcar #'fields good)))))))))
```

Three callers, three policies, **one unmodified library**. The test inside the handler shows the restarts in scope, `use-value` first because it is innermost. The property test is the evidence that the separation works: for 200 random lists of lines, each policy agrees with a model written without any conditions (a line is good when it has exactly one comma; skipping keeps the good ones; substituting keeps positions; the strict policy reports the first bad line).

## 18.13 Restart names are symbols

A restart is found by its **name**, a symbol, so everything Chapter 12 said about symbols and packages applies. A handler written in another package that says `'skip-row` has written a different symbol, and there is no such restart.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-restart-names-are-symbols
  ;; A restart is found by the SYMBOL that names it. A handler written in another package says
  ;; SKIP-ROW with a different symbol, and there is no such restart.
  (with-scratch-package (package :use '(:common-lisp))
    (let ((handler (let ((*package* package))
                     (eval (read-from-string
                            "(lambda (c) (declare (ignore c)) (invoke-restart 'skip-row))")))))
      (declare (ignorable handler))
      (check (eq (handler-case (handler-bind ((malformed-row handler)) (parse-rows '("bad")))
                   (control-error () :no-such-restart))
                 :no-such-restart))
      ;; with the symbol of the library, the same handler works
      (let ((right (let ((*package* package))
                     (eval (read-from-string
                            "(lambda (c) (declare (ignore c)) (invoke-restart 'cs::skip-row))")))))
        (check (null (handler-bind ((malformed-row right)) (parse-rows '("bad")))))))))
```

The first handler fails with a `control-error`, because `scratch::skip-row` names nothing. The second, which writes `cs::skip-row`, works. A library that offers restarts should therefore **export their names** and document them, as it documents its functions.

## 18.14 The standard restarts

The standard defines a few restart names that cooperating code agrees on, and functions of the same names that invoke them: `use-value`, `store-value`, `continue`, `muffle-warning`, `abort`. `check-type` establishes `store-value`; `assert` establishes `continue`; `warn` establishes `muffle-warning`. The functions return `NIL` when no such restart is in scope.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-standard-restarts
  ;; USE-VALUE as a function invokes the innermost USE-VALUE restart, and returns NIL if none
  (check (eql (handler-bind ((error (lambda (c) (declare (ignore c)) (use-value 9))))
                (restart-case (error "x") (use-value (v) v)))
              9))
  ;; with no such restart in scope they return NIL (a REPL may supply a CONTINUE restart, so ask first)
  (unless (find-restart 'use-value)
    (check (null (use-value 1))))
  ;; CHECK-TYPE offers STORE-VALUE; the replacement is checked again and the place is set
  (let ((x (ch18-opaque "five")))
    (check (eql (handler-bind ((type-error (lambda (c) (declare (ignore c)) (store-value 5))))
                  (check-type x integer)
                  x)
                5)))
  ;; ASSERT offers CONTINUE, which re-tests the assertion
  (let ((x (ch18-opaque -1)))
    (check (eql (handler-bind ((error (lambda (c) (declare (ignore c)) (setf x 5) (continue))))
                  (assert (plusp x))
                  x)
                5)))
  (unless (find-restart 'continue)
    (check (null (continue)))))
```

The tests use `(use-value 9)` inside a handler where `restart-case` offers `use-value`, repair a failed `check-type` with `(store-value 5)` (the place is set to 5, and the check is run again), and repair a failed `assert` by fixing the variable and invoking `continue`, which tests the assertion again. The two checks that "no restart gives `NIL`" are conditional on the restart being absent, because a REPL or a `load` may establish its own `continue` restart; they are part of the test only when the claim can be tested.

## 18.15 A restart-based utility: retries

A **retry** is the standard example of a policy that deserves its own abstraction. The function below calls another function and, if it signals a condition of a given type, invokes a `retry` restart, up to a limit; after the last attempt it declines, so the condition reaches the caller's handlers unchanged.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun call-with-retries (function &key (attempts 3) (on 'error))
  "Call FUNCTION. Whenever it signals a condition of type ON and fewer than ATTEMPTS calls
have been made, call it again. After the last attempt the condition is not handled here, so it
reaches the caller's handlers. A RETRY restart is offered to them while FUNCTION runs."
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
  "Evaluate BODY, retrying as CALL-WITH-RETRIES does. The thin macro over the function."
  `(call-with-retries (lambda () ,@body) :attempts ,attempts :on ,on))
```

Notice what the function does not do. It does not use `handler-case`, because that would unwind and then it would have nothing to retry from; it establishes the restart *outside* a `handler-bind` and invokes it from the handler. And the handler binds the type `condition` and tests `typep` itself, because **the type of a `handler-bind` binding is not evaluated**: a type that is a run-time value (`on`) cannot be written there.

`with-retries` is the usual shape of this book: a function does the work and a thin macro hides the `lambda`. The macro introduces no variable, so nothing can be captured (Chapter 17), and the values of `attempts` and `on` are passed to the function, so each is evaluated once, before the body runs.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun flaky-function (failures)
  "A function that signals an error on its first FAILURES calls and then returns :OK.
Also returns, through its second value, how many calls were made."
  (let ((calls 0))
    (lambda ()
      (incf calls)
      (if (<= calls failures) (error "flaky call ~D" calls) (values :ok calls)))))

(deftest test-retries
  (check (equal (multiple-value-list (call-with-retries (flaky-function 0))) '(:ok 1)))
  (check (equal (multiple-value-list (call-with-retries (flaky-function 2))) '(:ok 3)))
  ;; the last failure reaches the caller
  (check (eq (handler-case (call-with-retries (flaky-function 5) :attempts 2) (error () :gave-up))
             :gave-up))
  ;; only the requested type of condition is retried
  (check (eq (handler-case (call-with-retries (flaky-function 1) :on 'malformed-row)
               (error () :not-retried))
             :not-retried))
  ;; the macro is a thin wrapper
  (check (equal (macroexpand-1 '(with-retries (:attempts 4) (f) (g)))
                '(call-with-retries (lambda () (f) (g)) :attempts 4 :on 'error)))
  (check (eql (let ((n 0)) (with-retries (:attempts 3) (incf n) (when (< n 3) (error "again")) n)) 3))
  ;; a property: it succeeds exactly when the failures are fewer than the attempts
  (check (for-all ((spec (lambda (rng) (list (random-below rng 6) (1+ (random-below rng 4))))))
           (destructuring-bind (failures attempts) spec
             (let ((outcome (handler-case (multiple-value-list
                                           (call-with-retries (flaky-function failures)
                                                              :attempts attempts))
                              (error () :error))))
               (if (< failures attempts)
                   (equal outcome (list :ok (1+ failures)))
                   (eq outcome :error)))))))
```

The property test says exactly when it works: with *f* failures before success and *n* attempts, the call succeeds if and only if *f < n*, and then it has made *f + 1* calls.

## 18.16 What a handler can see: state at signal time

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defvar *context* '()
  "A stack of labels that say what the program is doing, innermost first.")

(defun call-in-context (label function)
  (let ((*context* (cons label *context*)))
    (funcall function)))

(defmacro in-context (label &body body)
  "Evaluate BODY with LABEL pushed on *CONTEXT*."
  `(call-in-context ,label (lambda () ,@body)))
```

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-state-at-signal-time
  (let ((seen-by-handler :unset) (seen-by-clause :unset))
    (handler-case
        (handler-bind ((error (lambda (c) (declare (ignore c)) (setf seen-by-handler *context*))))
          (in-context :outer
            (in-context :inner
              (error "boom"))))
      (error () (setf seen-by-clause *context*)))
    ;; HANDLER-BIND runs where the error was signaled, inside both bindings...
    (check (equal seen-by-handler '(:inner :outer)))
    ;; ...HANDLER-CASE runs after they have been undone
    (check (null seen-by-clause))))
```

A special variable (Chapter 14) bound by the code that signaled is **still bound** in a `handler-bind` handler, because the handler runs on top of that code; a `handler-case` clause runs after the bindings have been undone. This is why a logging or reporting policy that wants to say "what was the program doing" belongs in a `handler-bind` handler, and why a `handler-case` that wants the context has to find it in the condition's slots, which the signaler must have filled in.

## 18.17 Broad handlers hide bugs

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-broad-handlers-hide-bugs
  (flet ((add-one (line) (+ 1 line)))            ; a BUG: LINE is a string, not a number
    ;; a handler for ERROR swallows the bug together with the failure it meant to handle
    (check (eq (handler-case (add-one (ch18-opaque "1,2")) (error () :ignored)) :ignored))
    ;; a handler for the specific condition lets the bug through, where somebody can see it
    (check (eq (handler-case
                   (handler-case (add-one (ch18-opaque "1,2")) (malformed-row () :ignored))
                 (type-error () :bug-visible))
               :bug-visible))))
```

`(handler-case form (error () ...))` handles every `error`, including the `type-error` that a typo in your own code causes. The first check shows the bug disappearing; the second shows a handler for the condition the code means to handle, which lets the bug through to where somebody can see it. **Handle the narrowest type you can recover from**, and prefer a type of your own (`malformed-row`) over the general one. The standard `ignore-errors` is `handler-case` of `error` and has the same weakness: it returns `NIL` and the condition, and it is for cases where *any* failure really is acceptable.

## 18.18 Conditions while a macro expands

A macro function is an ordinary function that runs at compile time (Chapter 16), so it can signal conditions and offer restarts like any other. The macro below judges its literal argument at expansion time, and offers `use-value` so that a caller can say "expand into this instead".

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (define-condition bad-literal (error)
    ((form :initarg :form :reader bad-literal-form))
    (:report (lambda (condition stream)
               (format stream "~S is not a positive number" (bad-literal-form condition))))))

(defmacro positive-literal (form)
  "Expand into FORM. When FORM is a literal that is not a positive number, signal BAD-LITERAL
while the macro expands, offering USE-VALUE to expand into a replacement instead."
  (if (and (atom form) (not (symbolp form)) (not (and (realp form) (plusp form))))
      (restart-case (error 'bad-literal :form form)
        (use-value (replacement) replacement))
      form))
```

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(deftest test-conditions-at-expansion-time
  (check (eql (macroexpand-1 '(positive-literal 5)) 5))
  (check (eq (macroexpand-1 '(positive-literal x)) 'x))                     ; not a literal: not judged
  (check (equal (macroexpand-1 '(positive-literal (f))) '(f)))
  ;; the clause returns a marker: when nothing is signaled, MACROEXPAND-1 returns the literal
  ;; itself, and a clause that returned the literal too could not tell the two cases apart
  (check (equal (handler-case (macroexpand-1 '(positive-literal -3))
                  (bad-literal (condition) (list :signaled (bad-literal-form condition))))
                '(:signaled -3)))
  ;; any real number above zero is accepted (floats, ratios); anything else that is a literal is judged
  (check (eql (macroexpand-1 '(positive-literal 2.5)) 2.5))
  (check (eql (macroexpand-1 '(positive-literal 1/2)) 1/2))
  (check (equal (handler-case (macroexpand-1 '(positive-literal -1.5))
                  (bad-literal (condition) (list :signaled (bad-literal-form condition))))
                '(:signaled -1.5)))
  (check (equal (handler-case (macroexpand-1 '(positive-literal "x"))
                  (bad-literal (condition) (list :signaled (bad-literal-form condition))))
                '(:signaled "x")))
  ;; a caller chooses the policy: expand into a replacement
  (check (eql (handler-bind ((bad-literal (lambda (c) (declare (ignore c)) (use-value 1))))
                (macroexpand-1 '(positive-literal -3)))
              1))
  (check (eql (handler-bind ((bad-literal (lambda (c) (declare (ignore c)) (use-value 1))))
                (eval '(positive-literal 0)))
              1)))
```

`bad-literal` is defined inside `eval-when`, because the macro function needs the class at compile time (Chapter 16): the helper rule applies to conditions as it does to functions. The tests call `macroexpand-1` and `eval`, which run the macro function in the caller's dynamic extent, so a `handler-bind` around them does see the condition and `use-value` works.

`compile-file` is different, and the next test records what SBCL 2.2.9 does.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defparameter *bad-literal-source*
  "(in-package :cs)
(defun ch18-uses-bad-literal () (positive-literal -3))
"
  "A file whose only function contains a macro call that signals an error as it expands.")

(deftest test-expansion-error-during-compile-file
  (call-with-temporary-source
   *bad-literal-source*
   (lambda (source fasl)
     (let ((handler-ran nil))
       ;; Our handler is OUTSIDE COMPILE-FILE; the compiler has handlers of its own, inside.
       (multiple-value-bind (failure-p warnings-p)
           (handler-bind ((bad-literal (lambda (c) (declare (ignore c)) (setf handler-ran t))))
             (compile-file-quietly source fasl))
         (declare (ignore warnings-p))
         ;; the compile reports failure: SBCL turned the macro's error into a compile-time error
         (check failure-p)
         ;; and, in SBCL 2.2.9, did so before our outer handler was consulted
         (check (not handler-ran)))
       ;; loading the fasl succeeds; calling the function reports the error at run time
       (load-quietly fasl)
       (check (eq (handler-case (funcall 'ch18-uses-bad-literal) (error () :error-at-run-time))
                  :error-at-run-time)))))
  (fmakunbound 'ch18-uses-bad-literal))
```

**The compiler has handlers of its own, inside ours.** When the macro signals `bad-literal` during `compile-file`, SBCL's handler gets it first, turns it into a compile-time error, and compilation continues: `compile-file` reports failure, and our outer handler never ran. The fasl loads, and calling the function signals an error at run time, as if the form had been replaced by a call to `error`. A restart offered during macroexpansion is therefore a tool for `macroexpand`, tools that expand code, and tests; to let the caller choose a compile-time policy, one option (a sketch I have **not** tested) is for the macro to consult a special variable that the caller binds around `compile-file`. The behavior above is that of SBCL 2.2.9; the standard allows either choice.

## 18.19 The model against the real system

Section 18.4 gives a model of handler search that fits in ten lines. We now run it as code, and compare it with the real system on random programs.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(define-condition ch18-base (condition) ())
(define-condition ch18-mid (ch18-base) ())
(define-condition ch18-leaf (ch18-mid) ())
(define-condition ch18-other (condition) ())

(defun handler-stack-form (stack signaled)
  "STACK lists (ID KIND TYPE), outermost first. Build the form that nests the handlers and
signals a condition of type SIGNALED innermost. KIND is :BIND (log, then decline) or :CASE
(unwind, then log)."
  (if (null stack)
      `(signal ',signaled)
      (destructuring-bind (id kind type) (first stack)
        (ecase kind
          (:bind `(handler-bind ((,type (lambda (c) (declare (ignore c)) (ch17-note ,id nil))))
                    ,(handler-stack-form (rest stack) signaled)))
          (:case `(handler-case ,(handler-stack-form (rest stack) signaled)
                    (,type () (ch17-note ,id nil))))))))

(defun model-handler-trace (stack signaled)
  "The model: walk from the innermost handler outward; a :BIND handler whose type fits runs and
declines; the first :CASE handler whose type fits runs and ends the search."
  (let ((trace '()))
    (dolist (entry (reverse stack) (nreverse trace))
      (destructuring-bind (id kind type) entry
        (when (subtypep signaled type)
          (push id trace)
          (when (eq kind :case)
            (return (nreverse trace))))))))
```

`handler-stack-form` builds, from a list of `(id kind type)`, the nested form with `handler-bind` or `handler-case` at each level, and signals a condition of the given class innermost; every handler records its `id`. `model-handler-trace` predicts the trace by the rule of Section 18.4: walk from the innermost entry outward, a `:bind` entry whose type fits records and declines, and the first `:case` entry that fits records and ends the search.

```lisp
;;; [tested] lisp/ch18-conditions.lisp
(defun random-handler-stack (rng)
  (loop for id from 0 below (random-below rng 6)
        collect (list id
                      (if (zerop (random-below rng 2)) :bind :case)
                      (nth (random-below rng 5) '(ch18-base ch18-mid ch18-leaf ch18-other condition)))))

(deftest test-handler-search-against-a-model
  ;; one example by hand, then the model against the real thing on random stacks
  (check (equal (model-handler-trace '((0 :bind ch18-base) (1 :case ch18-mid) (2 :bind ch18-leaf))
                                     'ch18-leaf)
                '(2 1)))
  (check (equal (model-handler-trace '((0 :bind ch18-base) (1 :case ch18-leaf)) 'ch18-mid) '(0)))
  (check (for-all ((case-data (lambda (rng)
                                (list (random-handler-stack rng)
                                      (nth (random-below rng 4)
                                           '(ch18-base ch18-mid ch18-leaf ch18-other))))))
           (destructuring-bind (stack signaled) case-data
             (setf *ch17-trace* '())
             (safe-eval-outcome (lambda () (eval (handler-stack-form stack signaled))))
             (equal (reverse *ch17-trace*) (model-handler-trace stack signaled))))))

(deftest test-restart-search-against-a-model
  ;; COMPUTE-RESTARTS lists restarts innermost first; the model is the reversed stack
  (check (for-all ((names (lambda (rng)
                            (loop repeat (random-below rng 5)
                                  collect (nth (random-below rng 3) '(ch18-ra ch18-rb ch18-rc))))))
           (let ((form `(mapcar #'restart-name
                                (remove-if-not (lambda (r) (member (restart-name r)
                                                                   '(ch18-ra ch18-rb ch18-rc)))
                                               (compute-restarts)))))
             (dolist (name (reverse names))
               (setf form `(restart-case ,form (,name () nil))))
             (equal (second (safe-eval-outcome (lambda () (eval form)))) (reverse names))))))
```

The first checks are two cases computed by hand. Then 200 random stacks of up to five handlers, with types from a four-class hierarchy plus `condition`, and four signaled classes, are built, evaluated, and compared with the model. The second test does the same for the restart stack: `compute-restarts` lists restarts innermost first, which is the reversed nesting order. Passing is evidence for Theorems 1 and 2 in SBCL 2.2.9 on these programs; it is not a proof for the language.

## 18.20 Correctness

* **The model and the real system agree** on 200 random handler stacks and 200 random restart stacks, and on hand-computed cases (Theorems 1–3 are the statements being tested; Theorem 3 also by a direct test).
* **The separation of mechanism and policy** is tested by a property: three policies agree with a condition-free model on 200 random inputs, while the importer is not edited.
* **Order of events** (handler, then cleanup, then clause) is tested by a trace; **visibility** of restarts and of dynamic state is tested for `handler-bind` and the lack of it for `handler-case`.
* **`call-with-retries`** is tested on 200 random (failures, attempts) pairs against the rule *f < n*, and by cases for the type filter and the final failure reaching the caller.
* **The behavior of SBCL during `compile-file`** is tested with real temporary files (Chapter 16), and stated as SBCL's.
* **Not covered:** the debugger and `*break-on-signals*` (implementation-specific, untested); `restart-bind` and `with-condition-restarts`; interactive restarts (`:interactive`); threads (handler and restart stacks are per thread in implementations with threads, which the standard does not define); other implementations.

## 18.21 Complexity

`signal` costs one type test per active handler binding until a binding transfers control, so it is linear in the number of bindings, which is why deep stacks of handlers cost more, and why conditions are for exceptional situations and not for ordinary control flow. `find-restart` is linear in the number of active restarts. Making a condition object allocates. These costs are read from the definitions and **not measured** here.

## 18.22 Practical applications

Parsers and importers that skip, substitute or stop (the example). Retry and fallback around unreliable operations. Interactive debugging: a debugger lists the restarts that `compute-restarts` returns, and offering a good `use-value` or `retry` restart turns a crash into a menu. Test frameworks, including the harness of this book: `check` evaluates its form inside a `handler-case` so that an error in a test is a failed check, not a stop. Compilers: a macro that signals an error becomes a compile-time error with context (Section 18.18). Logging and metrics that must observe conditions without changing what happens, as `handler-bind` handlers that decline.

## 18.23 Alternatives and comparisons

| Approach | Strengths | Weaknesses |
|---|---|---|
| conditions and restarts | the mechanism of recovery stays where it is known, the policy where it is chosen; the stack is intact for the handler | more concepts; a restart nobody invokes is wasted code |
| `handler-case` only (the `try`/`catch` of most languages) | simple; recovery after the unwinding | no recovery at the point of failure; the information about how to recover is lost |
| return values (`NIL`, a second value, a result object) | the failure is visible in the data flow; no non-local control | every caller must check; nothing is offered for recovery |
| `catch`/`throw` or `block`/`return-from` | cheap non-local exit | no search, no types, no restarts |
| error codes in global state | none | easy to forget, hard to compose |

In languages whose exceptions run the catch clause after unwinding, the equivalent of a catch clause is `handler-case`. The combination of `handler-bind` and restarts has no counterpart there, and it is the part of the Common Lisp design that is hardest to retrofit.

## 18.24 Common mistakes

* **Handling `error` when a narrower type is meant**: the bug is swallowed with the failure (tested).
* **Using `handler-case` when a restart is needed**: the restart is gone after the unwinding (tested).
* **Writing a restart name in the wrong package**: `invoke-restart` signals a `control-error` (tested).
* **Keeping a restart object after its extent**: undefined behavior; in SBCL it crashed my first draft of a test (Section 18.11).
* **Putting a broad clause before a narrow one** in a `handler-case`: the first applicable clause wins (tested).
* **Expecting a handler to see itself**, or to be called for conditions it signals: it is not active inside itself (tested).
* **Using `error` for a condition that is not an error**: if nobody handles it, the debugger opens. `signal` returns `NIL` (tested).
* **Using a variable as the type in `handler-bind`**: the type is not evaluated. Bind `condition` and test `typep` (as `call-with-retries` does).
* **A handler that returns when it meant to recover.** Returning declines; the condition goes outward and may reach the debugger. To recover, transfer control: invoke a restart or use `handler-case`.
* **Expecting an outer handler to see a macro's error during `compile-file`** in SBCL: the compiler's handler is inside (tested, SBCL-specific).
* **Using conditions for ordinary control flow** (loop exits, lookups that often fail): handler search and condition allocation cost more than a conditional, and the code is harder to read.

## 18.25 Macro Verdict

| Construct | Verdict |
|---|---|
| `with-retries` | **Thin macro over a function.** It hides a `lambda`; `call-with-retries` is the abstraction and is what other code should call. |
| `in-context` | **Thin macro over `call-in-context`**, for the same reason. |
| `positive-literal` | **Macro earns its keep**: it must look at the *form* of its argument at compile time, which a function cannot. It also shows that macros can signal conditions. |
| the three policies, `parse-row`, `parse-rows` | **Functions.** Nothing here needs new syntax. |
| `handler-case`, `handler-bind`, `restart-case` | The standard's own macros: they must be macros, because they bind handlers and restarts around forms they do not evaluate until the binding exists. Exercise 18.6 writes `handler-case` from `block` and `handler-bind`. |

## 18.26 Exercises

1. **(Beginner)** Predict, then check with a test: what `signal`, `warn`, `error` and `cerror` do, and what each returns, when (a) nothing handles them, (b) a handler returns without transferring control. Use handlers that transfer control where a call would not return.
2. **(Beginner)** Define a condition `bad-quantity` with slots for the text and the reason, and a report, and a function `parse-quantity` that signals it for a string that is not a positive integer. Test the slot readers and the report.
3. **(Intermediate)** Write `parse-rows-collecting`, a policy that skips bad rows and returns **two values**: the parsed rows and the list of the bad row numbers, using only `handler-bind` and the restart `parse-rows` already offers.
4. **(Intermediate)** Write `first-successful (functions)`, which calls the functions in turn and returns the first result that does not signal an `error`; if all fail it signals `all-failed`, a condition with a slot for the list of conditions that were signaled.
5. **(Intermediate)** Add to `call-with-retries` an `:on-retry` function that is called with the attempt number and the condition *before* each retry. Test the order of calls and notifications.
6. **(Advanced)** Write `my-handler-case`, with any number of clauses (not `:no-error`), as a macro over `block`, `return-from` and `handler-bind`, with gensyms for its internal names. Test it against the model of Section 18.19 by substituting it for `handler-case`, and test that it captures nothing and passes multiple values through.
7. **(Advanced)** Write `call-with-condition-observer (function observer)`, which calls `observer` on every condition signaled during `function`, without changing what happens. Show that an observer *outside* a `handler-case` does not see the conditions the `handler-case` handles, an observer *inside* does, and an inner `handler-bind` that declines does not hide a condition from it.
8. **(Advanced)** Using `in-context`, write a version of `parse-rows` that records the row number in the context, a policy that skips bad rows and returns the contexts *as they were when each row failed*, and a `handler-case` version of the same policy. Explain the difference in what they can report.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 18.27 Further reading

* *Common Lisp HyperSpec*, chapter 9 (Conditions) and the entries for `handler-bind`, `handler-case`, `restart-case`, `signal`, `warn`, `error`, `cerror`, `invoke-restart`, `compute-restarts`, `use-value`, `store-value`, `check-type`, `assert`.
* Seibel, *Practical Common Lisp*, Apress, 2005, chapter 19 (conditions and restarts, with the log-parsing example).
* Steele, *Common Lisp the Language*, 2nd ed., chapter 29 (Conditions).
* Pitman, K. M., "Condition handling in the Lisp language family," in *Advances in Exception Handling Techniques*, Lecture Notes in Computer Science 2022, Springer, 2001.

## 18.28 Chapter summary

* A failure has three parts, announcing, choosing a response, and recovering, and Common Lisp lets different code do each: low-level code signals and offers restarts (mechanism), high-level code handles and chooses (policy).
* `signal` returns `NIL` when nothing handles it, `warn` prints and returns `NIL`, `error` never returns, and `cerror` is `error` with a `continue` restart.
* Handlers are searched innermost first, in written order within a cluster; a handler that returns declines; a handler is not active inside itself. A ten-line model of this agrees with SBCL on 200 random stacks.
* `handler-bind` runs where the condition was signaled, with the stack, the restarts and the dynamic bindings intact; `handler-case` runs after unwinding, and cannot use restarts established below it.
* Restarts are found by name, and the name is a symbol: export it. A restart object is valid only in its dynamic extent.
* The standard restarts `use-value`, `store-value`, `continue` and `muffle-warning` are offered by `check-type`, `assert` and `warn`.
* A retry is a handler that invokes a restart; the type of a handler binding is not evaluated, so a run-time type needs `condition` and `typep`.
* Handle the narrowest type you can recover from: `error` also catches your own bugs.
* A macro may signal conditions while it expands; under `compile-file`, SBCL's own handler is inside the caller's and turns the error into a compile error.

---

# Chapter 19: Structures, Classes, and Generic Functions

## 19.1 Learning objectives

* choose between a **structure**, a **class**, a closure and a property list for a piece of data, and say what each gives and costs;
* define structures with `defstruct` (constructors, predicates, copiers, `:include`, read-only slots) and classes with `defclass` (slots, initargs, initforms, accessors, class-allocated slots);
* state the **class precedence list** rule precisely and check an executable model of it against SBCL on random class hierarchies;
* explain how a generic function chooses and orders methods, for one argument and for several, and check an executable model of that against SBCL too;
* use `:before`, `:after`, `:around`, `call-next-method` and the other method combinations, and say what each does to the order of execution;
* follow the **initialization protocol** and the protocols for redefining a class and for changing the class of an instance;
* write a macro over CLOS that generates a class, its accessors, a printer and a generic function, and keep it hygienic (Chapter 17);
* say which parts of what you used are the standard and which are SBCL's Metaobject Protocol.

## 19.2 Motivation

Every program needs to say "a thing with these parts" and "an operation whose behavior depends on what kind of thing it is". Chapter 14 gave you closures for both, and a closure is often enough. It stops being enough when you want to ask what is inside a thing, print it usefully, give a new kind of thing an old operation without editing the old code, or give an operation different behavior for two arguments at once.

Common Lisp offers two ways to say "a thing with these parts", **structures** (`defstruct`) and **classes** (`defclass`), and one way to say "an operation chosen by kind", the **generic function**. The generic function is the feature that sets CLOS apart from the object systems of most languages: a method does not *belong* to a class, it belongs to a generic function and is chosen from **all** the arguments. That is a different design, and it needs rules for choosing and ordering methods. They are the rules most programmers take on trust and sometimes get wrong, and so, in this chapter, we will write them as small programs and check the programs against the real system.

## 19.3 Intuitive explanation

A **structure** is a fixed-shape record: the fields are known when the structure is defined, the accessors are ordinary functions, and the whole thing is meant to be simple and fast. A **class** is a more flexible record: slots can be added to a class that already has instances, instances can change class, and an accessor is a *generic* function, so subclasses and other code can change what it does.

A **generic function** is a name with a collection of methods. A call looks at the classes of its arguments, finds the **applicable** methods, puts them in order from the most specific to the least, and runs them as a chain in which each method may hand over to the next one (`call-next-method`). Two rules do all the work: how classes are ordered (the **class precedence list**), and how methods are ordered using those lists.

```mermaid
flowchart TD
    A["call (f x y)"] --> B["find the applicable methods: each specializer is in the class precedence list of its argument"]
    B --> C["order them: compare the arguments in turn, by position in the class precedence lists"]
    C --> D["combine: around methods, then before methods, then the primary chain, then after methods"]
    D --> E["run the effective method"]
```

A class with several superclasses, as in the diamond below, shows why the first rule needs care. `D` inherits from `B` and `C`, and both inherit from `A`. Which of `B` and `C` is more specific for `D`? The order in which they are written in `defclass`.

```mermaid
flowchart BT
    B["B"] --> A["A"]
    C["C"] --> A
    D["D (B C)"] --> B
    D --> C
```

The class precedence list of `D` is `(D B C A)`: `D` first, then its superclasses in the order written, and `A`, which both of them inherit from, after both.

## 19.4 Formal definition

**Class, subclass.** A class *C* has an ordered list of **direct superclasses** *S₁ … Sₙ*. *K(C)* is the set of classes reachable from *C* through direct superclasses, including *C*.

**Local precedence order** of a class *X* with direct superclasses *S₁ … Sₙ* is the chain *X < S₁ < … < Sₙ*: a class precedes its direct superclasses, and these keep the order in which they were written. Let *R* be the union of the local precedence orders of all *X ∈ K(C)*.

**Class precedence list** *CPL(C)* (HyperSpec, section 4.3.5): a linear ordering of *K(C)* that respects *R*, built by this procedure. Repeat until every class of *K(C)* is placed: let the **candidates** be the unplaced classes that have no unplaced predecessor in *R*; if there are none, the hierarchy is **inconsistent** and there is no list; otherwise choose the candidate that has a direct subclass **farthest to the right** in the list built so far.

**Generic function, method, specializer.** A generic function has *n* required parameters. A method has a specializer for each: a class, or `(eql object)`. A method is **applicable** to arguments *a₁ … aₙ* when for each *i* the specializer is in *CPL(class-of(aᵢ))*, or is `(eql aᵢ)`.

**More specific.** Compare two applicable methods at the first argument, in the **argument precedence order** (left to right by default), whose specializers differ; the one whose specializer comes first in that argument's class precedence list is more specific. An `eql` specializer is more specific than any class.

**Standard method combination** (HyperSpec, section 7.6). With the applicable methods ordered from the most specific to the least, the **effective method** is: the `:around` methods, most specific first, each able to call the rest with `call-next-method`; and, innermost, the `:before` methods (most specific first), then the **primary** methods as a chain of `call-next-method`, then the `:after` methods (most specific **last**). The value is that of the first `:around` method, or of the first primary method if there is none.

## 19.5 Mathematical foundations

The relation *R* is a **partial order** only when it has no cycles; the class precedence list is a **linear extension** of it, that is, a way to put its elements in a line so that every constraint is respected. Linear extensions of a partial order usually are not unique: for `D` above, `(D B C A)` and `(D C B A)` both respect "a class precedes its superclasses", and the written order is what chooses.

**Theorem 1 (existence).** *A linear extension of R exists if and only if R has no cycle, and the procedure of Section 19.4 finds one exactly when it exists.* *Proof.* This is topological sorting. The procedure fails when the set of candidates is empty while some class is unplaced; then every unplaced class has an unplaced predecessor, and following predecessors from any of them must revisit a class, which is a cycle. Conversely, if there is a cycle, no class on it is ever a candidate, so the procedure fails. ∎

**Theorem 2 (the tie-break always has an answer).** *If there are at least two candidates, some class already placed has one of them as a direct superclass, and at most one candidate is a direct superclass of any one placed class.* *Proof.* Let *x* be a candidate other than the first class placed. Some class *z* has *x* as a direct superclass, and *z* precedes *x* in *R*; since *x* is a candidate, *z* is placed. So the rule "a direct subclass farthest to the right" finds a placed class with a candidate among its direct superclasses. If two candidates *x* and *y* are both direct superclasses of the same *z*, the local precedence order of *z* puts one first, say *x < y*; then *y* has the unplaced predecessor *x* and is not a candidate. ∎ The model of Section 19.9 has a fallback for "no placed class has a candidate as a direct superclass", and by Theorem 2 it is unreachable; the model **signals an error** there instead, and the random tests of Section 19.9 would reveal it if the theorem were wrong.

**Consequence for definitions.** A class whose local precedence orders contradict each other (one class lists `B` before `C`, another lists `C` before `B`, and a third inherits from both) has no class precedence list, and SBCL says so when the class is **defined**, not when it is first used (tested below).

**Cost.** The procedure costs at most |K|² steps over the constraints. Computing the list is done once per class and kept; finding the applicable methods and ordering them is done per call signature and cached by implementations. Those costs are read from the definitions and **not measured** here.

## 19.6 How it works: pseudocode

```text
class-precedence-list(C):
    K := C and all its superclasses
    R := for each X in K: the chain  X < s1 < s2 < ... < sn   (s_i the direct superclasses, in order)
    result := []
    while some class of K is unplaced:
        candidates := unplaced classes with no unplaced predecessor in R
        if candidates is empty: fail (inconsistent hierarchy)
        choose x in candidates that is a direct superclass of the placed class farthest to the right
        append x to result
    return result

applicable-methods(f, args):
    all methods m of f such that for every i: the specializer of m at i is in class-precedence-list(class-of(args[i]))
                                              or is (eql args[i])

more-specific(m1, m2, args, order):
    for i in the argument precedence order:
        if the specializers of m1 and m2 at i differ:
            return whether m1's comes first in class-precedence-list(class-of(args[i]))

effective-method(f, args):                              ; standard method combination
    ms := applicable-methods sorted by more-specific
    arounds, befores, primaries, afters := the methods of ms by qualifier
    call arounds in order (each may call the next); innermost:
        run befores in order; run primaries as a chain; run afters in reverse order
```

## 19.7 Common Lisp implementation: structures

A structure is a record with a fixed shape, defined by `defstruct`. The definition makes a constructor (`make-vec2`, here with a positional argument list, a "BOA" constructor), a predicate (`vec2-p`), a copier (`copy-vec2`) and an accessor per slot. A slot can be **read-only**, which means it has no `setf` accessor. `:include` makes a structure that extends another, and inherits its slots and accessors.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(in-package :cs)
(defstruct (vec2 (:constructor make-vec2 (x y)))
  "A two-dimensional vector, an immutable value: its slots are read-only."
  (x 0 :type real :read-only t)
  (y 0 :type real :read-only t))

(defstruct employee
  (name "" :type string)
  (salary 0 :type integer)
  (skills '()))

(defstruct (manager (:include employee))
  (reports '()))
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-structures
  (let ((v (make-vec2 1 2)))
    (check (vec2-p v))
    (check (not (vec2-p 5)))
    (check (and (= (vec2-x v) 1) (= (vec2-y v) 2)))
    (check (typep v 'structure-object))
    (check (string= (prin1-to-string v) "#S(VEC2 :X 1 :Y 2)"))
    ;; EQUAL compares structures with EQ; EQUALP looks inside them
    (check (not (equal v (make-vec2 1 2))))
    (check (equalp v (make-vec2 1 2)))
    (check (and (not (eq (copy-vec2 v) v)) (equalp (copy-vec2 v) v)))
    ;; a read-only slot has no SETF accessor
    (check (equal (safe-eval-outcome (lambda () (eval '(let ((v (make-vec2 1 2))) (setf (vec2-x v) 5) v))))
                  '(:error))))
  ;; in SBCL the accessors of a structure are ordinary functions, not generic functions
  (check (not (typep #'vec2-x 'generic-function)))
  ;; :INCLUDE: a manager is an employee, and the accessors are inherited
  (let ((m (make-manager :name "Ann" :salary 10 :reports (list "Bob"))))
    (check (and (manager-p m) (employee-p m)))
    (check (not (manager-p (make-employee :name "Cy"))))
    (check (string= (employee-name m) "Ann"))
    (check (eq (type-of m) 'manager))
    (check (typep m 'employee))
    ;; the copier is shallow: the copy shares the list
    (let ((copy (copy-manager m)))
      (check (not (eq copy m)))
      (check (eq (manager-reports copy) (manager-reports m)))))
  ;; Slot types are checked by SBCL at its default safety; the standard does not require it
  (check (eq (handler-case (make-employee :salary (ch18-opaque "x")) (type-error () :rejected))
             :rejected)))
```

Notice what the tests show. `equal` compares structures with `eq`, and `equalp` looks inside; a copier is **shallow**, so a manager and its copy share the list of reports; a read-only slot cannot be set. The last check is **not** a guarantee of the standard: SBCL checks the declared type of a slot when it constructs an instance (at its default safety), while the standard leaves the consequences of a wrong type undefined, so write code that does not rely on it.

## 19.8 Classes and slots

A class is defined by `defclass`: a name, a list of direct superclasses, and slot descriptions. A slot has an `:initarg` (the keyword for `make-instance`), an `:initform` (the default, evaluated when the instance is made and no initarg was given), and `:accessor`, `:reader` or `:writer` options that define generic functions.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defclass account ()
  ((owner :initarg :owner :reader account-owner
          :initform (error "An account needs an owner"))
   (balance :initarg :balance :accessor account-balance :initform 0)))

(defclass savings-account (account)
  ((rate :initarg :rate :accessor savings-rate :initform 1/100)))

(defclass checking-account (account) ())

(defmethod print-object ((account account) stream)
  (print-unreadable-object (account stream :type t)
    (format stream "~A ~A" (account-owner account) (account-balance account))))

(defgeneric monthly-fee (account)
  (:documentation "The fee, in whole currency units, charged to ACCOUNT each month."))

(defmethod monthly-fee ((account account)) 5)
(defmethod monthly-fee ((account savings-account)) 0)
(defmethod monthly-fee ((account checking-account))
  (if (< (account-balance account) 1000)
      12
      (call-next-method)))                    ; the ACCOUNT method: 5

(defclass lazy-record ()
  ((cached :accessor lazy-cached)))           ; no :initform: the slot starts unbound
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-classes-and-slots
  (let ((s (make-instance 'savings-account :owner "Ann" :balance 10))
        (c (make-instance 'checking-account :owner "Bob" :balance 50))
        (rich (make-instance 'checking-account :owner "Cy" :balance 5000)))
    (check (and (string= (account-owner s) "Ann") (= (account-balance s) 10) (= (savings-rate s) 1/100)))
    (check (typep s 'account))
    (check (eq (class-of s) (find-class 'savings-account)))
    (check (= (monthly-fee s) 0))
    (check (= (monthly-fee c) 12))
    (check (= (monthly-fee rich) 5))                                 ; CALL-NEXT-METHOD reached ACCOUNT
    ;; the threshold is "below 1000": 999 pays the fee, 1000 does not
    (check (= (monthly-fee (make-instance 'checking-account :owner "d" :balance 999)) 12))
    (check (= (monthly-fee (make-instance 'checking-account :owner "d" :balance 1000)) 5))
    (check (string= (princ-to-string s) "#<SAVINGS-ACCOUNT Ann 10>"))
    (setf (account-balance s) 99)
    (check (= (slot-value s 'balance) 99))
    ;; SLOT-VALUE reaches any slot, even one with no accessor
    (check (eql (slot-value s 'rate) 1/100))
    ;; the accessors of a class are generic functions, the reader and the writer separately
    (check (typep #'account-balance 'generic-function))
    (check (typep #'(setf account-balance) 'generic-function)))
  ;; the initform of OWNER is evaluated only when no :OWNER is given
  (check (eq (handler-case (make-instance 'account) (error () :rejected)) :rejected))
  ;; an unbound slot signals UNBOUND-SLOT, with the slot name and the instance as data
  (let ((record (make-instance 'lazy-record)))
    (check (not (slot-boundp record 'cached)))
    (check (equal (handler-case (lazy-cached record)
                    (unbound-slot (condition)
                      (list (cell-error-name condition) (eq (unbound-slot-instance condition) record))))
                  '(cached t)))
    (setf (lazy-cached record) :now)
    (check (slot-boundp record 'cached)))
  ;; a slot that does not exist
  (check (eq (handler-case (slot-value (make-instance 'checking-account :owner "x") 'nope)
               (error () :no-such-slot))
             :no-such-slot))
  ;; an initarg nobody accepts is an error
  (check (eq (handler-case (make-instance 'checking-account :owner "x" :colour :red)
               (error () :rejected))
             :rejected)))
```

Four points. **Accessors are generic functions**, the reader and the writer separately, so a subclass can change what `account-balance` does; the accessors of a structure, in SBCL, are not. **The `:initform` of `owner` is `(error ...)`**, which makes the slot required: the form is evaluated only when no `:owner` is given. **An unbound slot** has no value until set, and reading it signals `unbound-slot`, whose slot name and instance are data (Chapter 18). And **`call-next-method`** in `monthly-fee` of `checking-account` reaches the method of `account` for a rich customer.

### Shared slots, and slots as variables

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defclass counted ()
  ((instances :allocation :class :initform 0 :accessor counted-instances)))

(defmethod initialize-instance :after ((object counted) &key)
  (incf (counted-instances object)))
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-class-allocation-and-slot-macros
  (let ((first (make-instance 'counted)))
    (make-instance 'counted)
    (make-instance 'counted)
    ;; one slot shared by every instance
    (check (= (counted-instances first) 3)))
  ;; WITH-SLOTS and WITH-ACCESSORS make slots look like variables, and SETF works through them
  (let ((a (make-instance 'savings-account :owner "Ann" :balance 10)))
    (with-slots (balance rate) a
      (incf balance 5)
      (check (= rate 1/100)))
    (check (= (account-balance a) 15))
    (with-accessors ((b account-balance)) a
      (setf b 99))
    (check (= (account-balance a) 99))))
```

A slot with `:allocation :class` is **one slot shared by every instance**, here a counter. `with-slots` and `with-accessors` make slots look like variables inside a body, and `setf` works through them, because they are symbol macros (Chapter 23 explains how).

## 19.9 Inheritance: the model of the class precedence list

Section 19.4 gives the rule in a form that fits in a screenful of code. The model takes a hierarchy as a list of `(id . direct-superclass-ids)` and returns the list, or `:inconsistent`.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defun random-supers (rng limit)
  "One to three distinct integers below LIMIT. Three times out of four they are listed from the
largest to the smallest, an order that can never contradict another class's (every constraint
then points from a larger id to a smaller one). Otherwise the order is random, and may
contradict: those are the inconsistent hierarchies."
  (let ((pool (loop for i below limit collect i))
        (count (1+ (random-below rng (min limit 3))))
        (result '()))
    (dotimes (k count)
      (let ((pick (nth (random-below rng (length pool)) pool)))
        (push pick result)
        (setf pool (remove pick pool))))
    (if (< (random-below rng 4) 3)
        (sort result #'>)
        (nreverse result))))

(defun random-hierarchy (rng)
  "A list of (ID . SUPER-IDS) of up to seven classes. Class 0 has no superclass; each later class
has one to three earlier classes, so class 0 is an ancestor of all of them."
  (let ((n (1+ (random-below rng 7))))
    (loop for id below n
          collect (cons id (when (> id 0) (random-supers rng id))))))

(defun model-cpl (start hierarchy)
  "The class precedence list of class START by the rule of the standard (HyperSpec 4.3.5.1):
each class must precede its direct superclasses, and they must keep the order in which they
were written; among the classes that may come next, choose the one with a direct subclass
farthest to the right in the list built so far. Returns ids, or :INCONSISTENT when no order
satisfies the constraints."
  (flet ((supers (id) (cdr (assoc id hierarchy))))
    (let* ((all (let ((seen '()))
                  (labels ((walk (id)
                             (unless (member id seen)
                               (push id seen)
                               (mapc #'walk (supers id)))))
                    (walk start))
                  (reverse seen)))
           (constraints (loop for id in all
                              append (loop for (before after) on (cons id (supers id))
                                           while after
                                           collect (cons before after))))
           (result '())
           (remaining all))
      (loop while remaining
            do (let ((candidates
                       (remove-if (lambda (x)
                                    (find-if (lambda (pair)
                                               (and (eql (cdr pair) x)
                                                    (member (car pair) remaining)))
                                             constraints))
                                  remaining)))
                 (when (null candidates)
                   (return-from model-cpl :inconsistent))
                 (let ((chosen (or (and (null (rest candidates)) (first candidates))
                                   (loop for placed in result            ; rightmost first
                                         for hit = (find-if (lambda (s) (member s candidates))
                                                            (supers placed))
                                         when hit return hit)
                                   ;; Unreachable: a candidate's direct subclasses are all placed,
                                   ;; because each precedes it, so some placed class has it as a
                                   ;; direct superclass. The tests would reveal it if this ran.
                                   (error "MODEL-CPL: no candidate has a placed direct subclass"))))
                   (unless (member chosen candidates)
                     (error "MODEL-CPL: ~S is not one of the candidates ~S" chosen candidates))
                   (push chosen result)
                   (setf remaining (remove chosen remaining)))))
      (nreverse result))))

(defun call-with-hierarchy (hierarchy function)
  "Define a real class for each entry of HIERARCHY (uninterned names, so nothing leaks into any
package), call FUNCTION with an alist (ID . CLASS-NAME), then forget the classes."
  (let ((names (loop for (id) in hierarchy
                     collect (cons id (make-symbol (format nil "K~D" id))))))
    (unwind-protect
         (let ((*error-output* (make-broadcast-stream)))
           (loop for (id . supers) in hierarchy
                 do (eval `(defclass ,(cdr (assoc id names))
                               ,(mapcar (lambda (s) (cdr (assoc s names))) supers)
                             ())))
           (funcall function names))
      (dolist (entry names)
        (setf (find-class (cdr entry)) nil)))))

(defun class-precedence-names (class)
  "The names of the classes in CLASS's precedence list. SBCL-SPECIFIC: it uses the Metaobject
Protocol (package SB-MOP), which is not part of ANSI Common Lisp."
  #+sbcl (progn (sb-mop:finalize-inheritance class)
                (mapcar #'class-name (sb-mop:class-precedence-list class)))
  #-sbcl (error "CLASS-PRECEDENCE-NAMES needs the MOP of this implementation"))

(defun hierarchy-consistent-p (hierarchy)
  "True when the model finds a class precedence list for every class of HIERARCHY."
  (every (lambda (entry) (not (eq (model-cpl (car entry) hierarchy) :inconsistent)))
         hierarchy))

(defun real-cpl (start hierarchy)
  "The ids of START's class precedence list in the real system. SBCL computes it when the class
is DEFINED, so one inconsistent class anywhere in HIERARCHY makes the definitions fail: then
the result is :INCONSISTENT."
  (handler-case
      (call-with-hierarchy
       hierarchy
       (lambda (names)
         (loop for name in (class-precedence-names (find-class (cdr (assoc start names))))
               for entry = (rassoc name names)
               when entry collect (car entry))))
    (error () :inconsistent)))
```

`call-with-hierarchy` defines a real class for each entry, with **uninterned names** so that nothing leaks into any package, and forgets them afterwards. `class-precedence-names` uses the Metaobject Protocol of SBCL (`sb-mop`), which is **not part of ANSI Common Lisp**; it is the only place in this chapter that does, and it sits behind `#+sbcl`. (The library `closer-mop` offers the same functions portably; I have not used it here.) `real-cpl` reports `:inconsistent` when the definitions fail, because SBCL computes the list when the class is defined.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-class-precedence-list-against-a-model
  ;; the diamond: D inherits from B and C, which inherit from A
  (check (equal (model-cpl 3 '((0) (1 0) (2 0) (3 1 2))) '(3 1 2 0)))
  (check (equal (real-cpl 3 '((0) (1 0) (2 0) (3 1 2))) '(3 1 2 0)))
  (check (equal (model-cpl 3 '((0) (1 0) (2 0) (3 2 1))) '(3 2 1 0)))     ; the written order decides
  ;; D wants B before C, E wants C before B, and F inherits from both: no order exists
  (let ((impossible '((0) (1 0) (2 0) (3 1 2) (4 2 1) (5 3 4))))
    (check (eq (model-cpl 5 impossible) :inconsistent))
    (check (eq (real-cpl 5 impossible) :inconsistent))
    ;; the failure is in the DEFINITION: the callback below does nothing with the classes
    (check (eq (handler-case (call-with-hierarchy impossible (lambda (names) names))
                 (error () :failed-while-defining))
               :failed-while-defining)))
  ;; two classes are ready at once (after 5 and 3, both 1 and 4), but here any sensible choice
  ;; gives the same list: this case has a tie that does not matter
  (check (equal (model-cpl 5 '((0) (1 0) (2 0) (3 1) (4 2) (5 3 4))) '(5 3 1 4 2 0)))
  (check (equal (real-cpl 5 '((0) (1 0) (2 0) (3 1) (4 2) (5 3 4))) '(5 3 1 4 2 0)))
  ;; a tie that DOES matter: after 5, 4 and 3 are placed, classes 1 and 2 are both ready. Class 3
  ;; is the placed class farthest to the right, and 1 is its superclass, so 1 comes first. (Taking
  ;; the first ready class in discovery order would give 2 first.) SBCL agrees with the rule.
  (check (equal (model-cpl 5 '((0) (1 0) (2 0) (3 1 0) (4 2 0) (5 4 3 2))) '(5 4 3 1 2 0)))
  (check (equal (real-cpl 5 '((0) (1 0) (2 0) (3 1 0) (4 2 0) (5 4 3 2))) '(5 4 3 1 2 0)))
  ;; the other half of the rule: after 5, 4 and 3, classes 1 and 2 tie again, but the placed
  ;; class farthest to the right, 3, has no ready superclass (its only superclass, 0, must wait
  ;; for 1 and 2), so the search goes on to the class before it, 4, whose superclass 1 is ready
  (check (equal (model-cpl 5 '((0) (1 0) (2 0) (3 0) (4 3 1 0) (5 4 2) (6 4 3 2))) '(5 4 3 1 2 0)))
  (check (equal (real-cpl 5 '((0) (1 0) (2 0) (3 0) (4 3 1 0) (5 4 2) (6 4 3 2))) '(5 4 3 1 2 0)))
  ;; the real list also holds STANDARD-OBJECT, an implementation class, and T, in that order
  (let ((names (class-precedence-names (find-class 'savings-account))))
    (check (equal (subseq names 0 2) '(savings-account account)))
    (check (member 'standard-object names))
    (check (eq (car (last names)) t)))
  ;; a class that is inconsistent makes the whole definition fail, even if the class we ask
  ;; about is not one of its ancestors
  (check (eq (real-cpl 1 '((0) (1 0) (2 0 1))) :inconsistent))
  (check (eq (model-cpl 2 '((0) (1 0) (2 0 1))) :inconsistent))
  (check (equal (model-cpl 1 '((0) (1 0) (2 0 1))) '(1 0)))
  ;; the generator must produce all the kinds of hierarchy the property needs, or the property
  ;; below would pass without testing them: consistent ones, inconsistent ones, and ones with
  ;; a class that has several superclasses (measured with this seed: 158, 42 and 122 of 200)
  (let ((rng (make-rng *property-seed*)) (consistent 0) (inconsistent 0) (multiple 0))
    (dotimes (i 200)
      (let ((hierarchy (random-hierarchy rng)))
        (if (hierarchy-consistent-p hierarchy) (incf consistent) (incf inconsistent))
        (when (some (lambda (entry) (rest (cdr entry))) hierarchy) (incf multiple))))
    (check (> consistent 100))
    (check (> inconsistent 10))
    (check (> multiple 40)))
  ;; the model against the real system on random hierarchies of up to seven classes: the
  ;; definitions fail exactly when some class is inconsistent, and otherwise the lists agree
  (check (let ((*property-trials* 80))
           (for-all ((case-data (lambda (rng)
                                  (let ((hierarchy (random-hierarchy rng)))
                                    (list hierarchy (random-below rng (length hierarchy)))))))
             (destructuring-bind (hierarchy start) case-data
               (if (hierarchy-consistent-p hierarchy)
                   (equal (model-cpl start hierarchy) (real-cpl start hierarchy))
                   (eq (real-cpl start hierarchy) :inconsistent)))))))
```

The hand cases include the diamond, the effect of writing the superclasses in another order, the impossible hierarchy of Section 19.5, a case with a tie that does not matter, and one where the "farthest to the right" rule **decides**: in `((0) (1 0) (2 0) (3 1 0) (4 2 0) (5 4 3 2))`, after `5`, `4` and `3` are placed, classes `1` and `2` are both ready; the placed class farthest to the right is `3`, and `1` is its superclass, so the list is `(5 4 3 1 2 0)`, where taking the first ready class in discovery order would give `(5 4 3 2 1 0)`. SBCL gives the first. A second case, `((0) (1 0) (2 0) (3 0) (4 3 1 0) (5 4 2) (6 4 3 2))`, tests the other half of the rule: after `5`, `4` and `3`, classes `1` and `2` tie, but `3`, the placed class farthest to the right, has no ready superclass (its only superclass, `0`, must wait for both), so the search goes on to the class before it, `4`, whose superclass `1` is ready; the list is again `(5 4 3 1 2 0)`. The random test then checks, on random hierarchies of up to seven classes, the property that is stronger than "the lists agree": **the definitions fail exactly when some class is inconsistent, and otherwise the lists agree.** (My first version compared only the class asked about, and failed in an instructive way: an inconsistent class that is *not* an ancestor of the one you ask about still makes the whole definition fail, because SBCL defines, and checks, each class as it goes.)

How much does the random test cover? The generator writes the superclasses in descending order three times out of four, which can never contradict another class, and in random order otherwise. With the seed of the tests, in the 80 trials **61 hierarchies were consistent (34 of them with a class that has several superclasses) and 19 were inconsistent**. But the random test is **weak on the "farthest to the right" rule**: in a separate run of 20,000 random hierarchies from the same generator (a throwaway script, seed 99), only **4** gave a different list than "take the first ready class in discovery order". The rule is rarely decisive, so 80 random trials essentially never see it, and a model that ignored it passed the random test (the Verification Record reports that this mutant survived until the hand case above was added). Random testing is good at finding broad disagreement, and a rule that matters only in rare configurations needs a hand-built case.

## 19.10 Generic functions

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defgeneric describe-quantity (x))
(defmethod describe-quantity ((x integer)) :integer)
(defmethod describe-quantity ((x (eql 0))) :zero)
(defmethod describe-quantity ((x real)) :real)

(defgeneric only-for-integers (x))
(defmethod only-for-integers ((x integer))
  (call-next-method))                          ; there is no next method
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-generic-functions
  ;; the most specific applicable method wins; an EQL specializer beats its class
  (check (eq (describe-quantity 0) :zero))
  (check (eq (describe-quantity 5) :integer))
  (check (eq (describe-quantity 2.5) :real))
  ;; no applicable method, and no next method, are errors
  (check (eq (handler-case (describe-quantity "x") (error () :no-method)) :no-method))
  (check (eq (handler-case (only-for-integers 1) (error () :no-next-method)) :no-next-method))
  ;; an :AROUND method decides whether the rest runs: without CALL-NEXT-METHOD nothing else does
  (defgeneric ch19-guarded (x))
  (defmethod ch19-guarded ((x integer)) :primary-ran)
  (defmethod ch19-guarded :around ((x integer)) (if (minusp x) :blocked (call-next-method)))
  (check (eq (ch19-guarded 5) :primary-ran))
  (check (eq (ch19-guarded -5) :blocked))
  ;; the form of an EQL specializer is EVALUATED: (EQL :RED) is fine, (EQL RED) looks for a variable
  (check (equal (safe-eval-outcome (lambda () (eval '(progn (defgeneric ch19-colour (x))
                                                           (defmethod ch19-colour ((x (eql :red))) :it-is-red)
                                                           (ch19-colour :red)))))
                '(:value :it-is-red)))
  (check (equal (safe-eval-outcome (lambda () (eval '(defmethod ch19-colour ((x (eql red))) :never)))) '(:error)))
  ;; a method with a different number of required arguments is not congruent
  (check (equal (safe-eval-outcome (lambda () (eval '(defmethod describe-quantity ((x integer) (y integer)) 1))))
                '(:error)))
  ;; defining a method with the same specializers and qualifiers replaces it
  (defgeneric ch19-replaceable (x))
  (defmethod ch19-replaceable ((x integer)) :first)
  (defmethod ch19-replaceable ((x integer)) :second)
  (check (eq (ch19-replaceable 1) :second))
  ;; FIND-METHOD and REMOVE-METHOD
  (defgeneric ch19-removable (x))
  (defmethod ch19-removable ((x integer)) :integer-method)
  (defmethod ch19-removable ((x number)) :number-method)
  (let ((method (find-method #'ch19-removable '() (list (find-class 'integer)))))
    (check (typep method 'method))
    (check (eq (ch19-removable 1) :integer-method))
    (remove-method #'ch19-removable method)
    (check (eq (ch19-removable 1) :number-method))))
```

The most specific method wins, and an `eql` specializer beats its class: `0` is `:zero` and not `:integer`. Calling with no applicable method, or `call-next-method` with no next method, signals an error. A new `defmethod` with the same specializers and qualifiers **replaces** the old one, and `find-method` and `remove-method` take methods in and out. A method must be **congruent** with its generic function: the same number of required parameters. An `:around` method decides whether the rest runs. And **the form in an `eql` specializer is evaluated**: `(eql :red)` is the keyword, and `(eql red)` looks for a variable called `red`, which is a classic mistake.

## 19.11 Method order: the standard method combination against a model

Which methods run, and in what order, when a class has `:around`, `:before`, primary and `:after` methods at several levels of a hierarchy? The answer of Section 19.4 is a short function.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defparameter *qualifiers* '(:around :before :primary :after))

(defun random-method-table (rng hierarchy)
  "For each class id, the list of qualifiers it has a method for. Class 0 always has a primary
method, and every class inherits from it, so some primary method is always applicable."
  (loop for (id) in hierarchy
        collect (cons id (remove-if-not (lambda (qualifier)
                                          (or (and (= id 0) (eq qualifier :primary))
                                              (zerop (random-below rng 3))))
                                        *qualifiers*))))

(defun model-method-trace (cpl table)
  "The standard method combination: AROUND methods, most specific first; then BEFORE methods,
most specific first; then the PRIMARY methods in the chain of CALL-NEXT-METHOD; then AFTER
methods, most specific LAST. Every method records itself when it starts."
  (flet ((having (qualifier)
           (loop for id in cpl
                 when (member qualifier (cdr (assoc id table)))
                   collect id)))
    (append (mapcar (lambda (id) (list :around id)) (having :around))
            (mapcar (lambda (id) (list :before id)) (having :before))
            (mapcar (lambda (id) (list :primary id)) (having :primary))
            (mapcar (lambda (id) (list :after id)) (reverse (having :after))))))

(defun method-definition-form (generic class-name id qualifier)
  (let ((note `(ch17-note '(,qualifier ,id) nil)))
    (ecase qualifier
      (:around `(defmethod ,generic :around ((x ,class-name)) ,note (call-next-method)))
      (:before `(defmethod ,generic :before ((x ,class-name)) ,note))
      (:after `(defmethod ,generic :after ((x ,class-name)) ,note))
      (:primary `(defmethod ,generic ((x ,class-name))
                   ,note
                   (when (next-method-p) (call-next-method)))))))

(defun real-method-trace (hierarchy table start)
  "Define the classes and the methods of TABLE on a fresh generic function, call it on an
instance of START, and return the trace of the methods that ran."
  (call-with-hierarchy
   hierarchy
   (lambda (names)
     (let ((generic (make-symbol "GENERIC")))
       (eval `(defgeneric ,generic (x)))
       (loop for (id . qualifiers) in table
             do (dolist (qualifier qualifiers)
                  (eval (method-definition-form generic (cdr (assoc id names)) id qualifier))))
       (setf *ch17-trace* '())
       (funcall generic (make-instance (cdr (assoc start names))))
       (prog1 (reverse *ch17-trace*)
         (fmakunbound generic))))))
```

`random-method-table` gives each class a random set of qualifiers, with a primary method on class 0, from which every class inherits, so some primary method always applies. `real-method-trace` defines a fresh generic function on the real classes, with one method for each entry of the table, each recording itself when it starts, and calls it on an instance.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-method-combination-against-a-model
  ;; one case by hand: the diamond, with a method of each kind on some classes
  (let ((table '((0 :primary :after) (1 :around :before :primary) (2 :before :after) (3 :around :primary))))
    (check (equal (model-method-trace '(3 1 2 0) table)
                  '((:around 3) (:around 1) (:before 1) (:before 2)
                    (:primary 3) (:primary 1) (:primary 0)
                    (:after 0) (:after 2))))
    (check (equal (real-method-trace '((0) (1 0) (2 0) (3 1 2)) table 3)
                  (model-method-trace '(3 1 2 0) table))))
  ;; the model against the real system on random hierarchies, tables and instances
  (check (let ((*property-trials* 40))
           (for-all ((case-data (lambda (rng)
                                  (let ((hierarchy (random-hierarchy rng)))
                                    (list hierarchy
                                          (random-method-table rng hierarchy)
                                          (random-below rng (length hierarchy)))))))
             (destructuring-bind (hierarchy table start) case-data
               (or (not (hierarchy-consistent-p hierarchy))
                   (equal (real-method-trace hierarchy table start)
                          (model-method-trace (model-cpl start hierarchy) table))))))))
```

The hand case is the diamond with a method of each kind on some classes; the expected trace, `:around` methods most specific first, then `:before` methods, then the primary chain, then `:after` methods with the *most specific last*, is written out, and both the model and SBCL produce it. The random test compares model and system on random hierarchies, tables and instances. Of the 40 trials with the seed of the tests, 35 ran (the others had inconsistent hierarchies), and the traces went from 1 to 8 methods.

## 19.12 Multiple dispatch: the order of arguments

A method can specialize on several arguments. Then "more specific" needs an order of arguments: by default the **leftmost** differing argument decides, and `:argument-precedence-order` changes it.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defun model-dispatch-trace (cpl1 cpl2 methods order)
  "METHODS lists (ID1 ID2), the classes each method is specialized on. A method is applicable
when its specializers are in the precedence lists of the two arguments. Methods are ordered by
the position of their specializer in the precedence list, comparing the first argument first
(ORDER :LEFT-TO-RIGHT) or the second argument first (:RIGHT-TO-LEFT)."
  (flet ((key (method)
           (let ((a (position (first method) cpl1)) (b (position (second method) cpl2)))
             (if (eq order :left-to-right) (list a b) (list b a)))))
    (let ((applicable (remove-if-not (lambda (method)
                                       (and (member (first method) cpl1)
                                            (member (second method) cpl2)))
                                     methods)))
      (mapcar (lambda (method) (list :method (first method) (second method)))
              (sort (copy-list applicable)
                    (lambda (m1 m2)
                      (destructuring-bind (a1 b1) (key m1)
                        (destructuring-bind (a2 b2) (key m2)
                          (or (< a1 a2) (and (= a1 a2) (< b1 b2)))))))))))

(defun real-dispatch-trace (hierarchy methods start1 start2 order)
  (call-with-hierarchy
   hierarchy
   (lambda (names)
     (let ((generic (make-symbol "GENERIC")))
       (eval `(defgeneric ,generic (x y)
                ,@(when (eq order :right-to-left) '((:argument-precedence-order y x)))))
       (loop for (id1 id2) in methods
             do (eval `(defmethod ,generic ((x ,(cdr (assoc id1 names))) (y ,(cdr (assoc id2 names))))
                         (ch17-note '(:method ,id1 ,id2) nil)
                         (when (next-method-p) (call-next-method)))))
       (setf *ch17-trace* '())
       (funcall generic
                (make-instance (cdr (assoc start1 names)))
                (make-instance (cdr (assoc start2 names))))
       (prog1 (reverse *ch17-trace*)
         (fmakunbound generic))))))
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-multiple-dispatch-against-a-model
  ;; by hand: with the first argument more significant, (1 0) runs before (0 1)
  (let ((methods '((0 0) (1 0) (0 1))) (cpl '(1 0)))
    (check (equal (model-dispatch-trace cpl cpl methods :left-to-right)
                  '((:method 1 0) (:method 0 1) (:method 0 0))))
    (check (equal (model-dispatch-trace cpl cpl methods :right-to-left)
                  '((:method 0 1) (:method 1 0) (:method 0 0)))))
  ;; the model against the real system, for both argument precedence orders
  (check (let ((*property-trials* 40))
           (for-all ((case-data (lambda (rng)
                                  (let* ((hierarchy (random-hierarchy rng))
                                         (n (length hierarchy))
                                         (pairs (remove-duplicates
                                                 (cons '(0 0)
                                                       (loop repeat (random-below rng 6)
                                                             collect (list (random-below rng n)
                                                                           (random-below rng n))))
                                                 :test #'equal)))
                                    (list hierarchy pairs
                                          (random-below rng n) (random-below rng n)
                                          (if (zerop (random-below rng 2))
                                              :left-to-right
                                              :right-to-left))))))
             (destructuring-bind (hierarchy pairs start1 start2 order) case-data
               (or (not (hierarchy-consistent-p hierarchy))
                   (equal (real-dispatch-trace hierarchy pairs start1 start2 order)
                          (model-dispatch-trace (model-cpl start1 hierarchy)
                                                (model-cpl start2 hierarchy)
                                                pairs order))))))))
```

The hand case has methods on `(1 0)` and `(0 1)`, both applicable to a pair of instances of class 1: with the first argument more significant, `(1 0)` runs first; with the second, `(0 1)` does. The random test generates up to six distinct pairs of specializers, always including `(0 0)`, a random pair of instances, and a random argument order, and compares the model with SBCL.

## 19.13 Other method combinations

The standard combination is not the only one. A generic function can be declared with `(:method-combination operator)`: all the applicable methods run, and their values are combined by the operator, most specific first (or last, with `:most-specific-last`). The built-in operators include `list`, `+`, `max`, `and`, `or`, `append`, `progn`. The short form of `define-method-combination` makes a new one from any function.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defclass tagged-base () ())
(defclass tagged-mid (tagged-base) ())
(defclass tagged-leaf (tagged-mid) ())

(defgeneric tags-of (x) (:method-combination list))
(defmethod tags-of list ((x tagged-base)) :base)
(defmethod tags-of list ((x tagged-mid)) :mid)
(defmethod tags-of list ((x tagged-leaf)) :leaf)

(defgeneric tags-of-reversed (x) (:method-combination list :most-specific-last))
(defmethod tags-of-reversed list ((x tagged-base)) :base)
(defmethod tags-of-reversed list ((x tagged-leaf)) :leaf)

(defgeneric total-cost (x) (:method-combination +))
(defmethod total-cost + ((x tagged-base)) 1)
(defmethod total-cost + ((x tagged-mid)) 10)
(defmethod total-cost + ((x tagged-leaf)) 100)

(defun slash-join (&rest parts)
  (format nil "~{~A~^/~}" parts))

;; A new combination from an operator: the short form of DEFINE-METHOD-COMBINATION.
(define-method-combination slash-join)

(defgeneric path-of (x) (:method-combination slash-join))
(defmethod path-of slash-join ((x tagged-base)) "base")
(defmethod path-of slash-join ((x tagged-mid)) "mid")
(defmethod path-of slash-join ((x tagged-leaf)) "leaf")
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-method-combinations
  (let ((leaf (make-instance 'tagged-leaf)) (mid (make-instance 'tagged-mid)))
    (check (equal (tags-of leaf) '(:leaf :mid :base)))                 ; most specific first
    (check (equal (tags-of mid) '(:mid :base)))
    (check (equal (tags-of-reversed leaf) '(:base :leaf)))             ; :MOST-SPECIFIC-LAST
    (check (= (total-cost leaf) 111))                                  ; all applicable methods, summed
    (check (= (total-cost mid) 11))
    (check (string= (path-of leaf) "leaf/mid/base"))
    (check (string= (path-of (make-instance 'tagged-base)) "base")))
  ;; with an operator combination, a method with no qualifier is an error
  (check (equal (safe-eval-outcome
                 (lambda ()
                   (eval '(progn (defgeneric ch19-plain (x) (:method-combination +))
                                 (defmethod ch19-plain ((x integer)) 1)
                                 (ch19-plain 1)))))
                '(:error))))
```

Methods of an operator combination carry the operator as their qualifier, and a method without it is an error (the last check). `slash-join` joins the results of the methods with slashes, most specific first.

## 19.14 The initialization protocol

`make-instance` allocates an instance and calls `initialize-instance`, whose primary method calls `shared-initialize`, which fills the slots from initargs and initforms. You customize an object by writing methods on these generic functions, most often an `:after` method on `initialize-instance`. `reinitialize-instance` does the same for an existing instance.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(defclass audited ()
  ((id :initarg :id :reader audited-id :initform 0)))

(defmethod initialize-instance :before ((object audited) &key)
  (ch17-note :init-before nil))
(defmethod initialize-instance :after ((object audited) &key)
  (ch17-note :init-after nil))
(defmethod shared-initialize :before ((object audited) slot-names &key)
  (declare (ignore slot-names))
  (ch17-note :shared-before nil))
(defmethod shared-initialize :after ((object audited) slot-names &key)
  (declare (ignore slot-names))
  (ch17-note :shared-after nil))
(defmethod reinitialize-instance :after ((object audited) &key)
  (ch17-note :reinit-after nil))
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-initialization-protocol
  (setf *ch17-trace* '())
  (let ((object (make-instance 'audited :id 7)))
    ;; MAKE-INSTANCE calls INITIALIZE-INSTANCE, whose primary method calls SHARED-INITIALIZE
    (check (equal (reverse *ch17-trace*) '(:init-before :shared-before :shared-after :init-after)))
    (check (= (audited-id object) 7))
    (setf *ch17-trace* '())
    (reinitialize-instance object :id 8)
    (check (equal (reverse *ch17-trace*) '(:shared-before :shared-after :reinit-after)))
    (check (= (audited-id object) 8)))
  ;; a method on INITIALIZE-INSTANCE must accept keyword arguments, because it is called with
  ;; the initargs; without &KEY it is not congruent with the generic function
  (check (equal (safe-eval-outcome (lambda () (eval '(defmethod initialize-instance :after ((object audited)) nil))))
                '(:error))))
```

The trace is the protocol: `:before` and `:after` methods of `initialize-instance` surround the whole, and those of `shared-initialize` surround the filling of the slots inside it. A method on `initialize-instance` **must accept keyword arguments**, because the initargs are passed to it; without `&key` the method is not congruent and `defmethod` signals an error (the last check).

## 19.15 Redefining a class, changing the class of an instance

Common Lisp lets you redefine a class while instances exist. The instances are **updated the next time they are used**, not when the class changes, and the update is itself a generic function (`update-instance-for-redefined-class`) that you can extend. `change-class` turns an instance into an instance of another class, keeping the slots with the same names, and calls `update-instance-for-different-class`.

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-class-redefinition-and-change-class
  ;; the classes are defined with EVAL, and removed afterwards, so that the test can be run again
  (unwind-protect
       (let ((*error-output* (make-broadcast-stream)))
         (eval '(defclass ch19-evolving () ((a :initarg :a))))
         (eval '(defclass ch19-other () ((a :initarg :a) (c :initform :fresh))))
         (eval '(defmethod update-instance-for-redefined-class :after
                    ((object ch19-evolving) added discarded plist &key)
                  (ch17-note (list :redefined added discarded plist) nil)))
         (eval '(defmethod update-instance-for-different-class :after
                    ((old ch19-evolving) (new ch19-other) &key)
                  (ch17-note :changed nil)))
         (let ((object (make-instance 'ch19-evolving :a 1)))
           ;; redefine the class: add a slot, drop none
           (eval '(defclass ch19-evolving () ((a :initarg :a) (b :initform 7))))
           (setf *ch17-trace* '())
           ;; the instance is updated when it is next used, not when the class changes
           (check (eql (slot-value object 'b) 7))
           (check (eql (slot-value object 'a) 1))
           (check (equal (reverse *ch17-trace*) '((:redefined (b) () ()))))
           ;; CHANGE-CLASS keeps the slots with the same name and initializes the new ones
           (setf *ch17-trace* '())
           (change-class object 'ch19-other)
           (check (eq (class-of object) (find-class 'ch19-other)))
           (check (eql (slot-value object 'a) 1))
           (check (eq (slot-value object 'c) :fresh))
           (check (equal (reverse *ch17-trace*) '(:changed)))))
    (setf (find-class 'ch19-evolving) nil
          (find-class 'ch19-other) nil)))
```

The test defines its classes with `eval` and removes them in an `unwind-protect`, so that it can run twice in one image. The trace shows the update being triggered by the first read of the new slot `b`, with the added slot list `(b)` and nothing discarded, and the `:changed` notification of the class change.

## 19.16 A macro over CLOS: `define-value-class`

A class with typed slots, accessors named after the class, a readable printed form, and an equality that compares slots is the same boilerplate over and over. This macro generates a class, the accessors, a `print-object` method and a method of a generic function `value=`. It follows the rules of Chapter 17: the names it introduces are gensyms, it checks its argument at expansion time, and it interns the accessor names in the package of the class name (and signals an error when there is none).

```lisp
;;; [tested] lisp/ch19-classes.lisp
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun accessor-name (class-name slot-name)
    "NAME-SLOT, interned in the package of CLASS-NAME, where whoever wrote the name will look."
    (let ((package (symbol-package class-name)))
      (unless package
        (error "ACCESSOR-NAME: ~S has no home package" class-name))
      (values (intern (format nil "~A-~A" class-name slot-name) package)))))

(defgeneric value= (a b)
  (:documentation "True when A and B are instances of the same value class with EQUALP slots."))

(defmethod value= (a b)
  (declare (ignore a b))
  nil)

(defmacro define-value-class (name &body slot-specs)
  "Define the class NAME with the slots (SLOT DEFAULT), the accessors NAME-SLOT, a PRINT-OBJECT
method, and a VALUE= method. The names the expansion introduces are gensyms."
  (let ((slots (mapcar #'first slot-specs)))
    (when (/= (length slots) (length (remove-duplicates slots)))
      (error "DEFINE-VALUE-CLASS ~S: duplicate slot names in ~S" name slots))
    (with-gensyms (object stream a b)
      `(progn
         (defclass ,name ()
           ,(mapcar (lambda (spec)
                      (destructuring-bind (slot default) spec
                        `(,slot :initarg ,(intern (symbol-name slot) :keyword)
                                :initform ,default
                                :accessor ,(accessor-name name slot))))
                    slot-specs))
         (defmethod print-object ((,object ,name) ,stream)
           (print-unreadable-object (,object ,stream :type t)
             (format ,stream "~{~S ~S~^ ~}"
                     (list ,@(loop for slot in slots
                                   append (list (intern (symbol-name slot) :keyword)
                                                `(slot-value ,object ',slot)))))))
         (defmethod value= ((,a ,name) (,b ,name))
           (and ,@(mapcar (lambda (slot)
                            `(equalp (slot-value ,a ',slot) (slot-value ,b ',slot)))
                          slots)))
         ',name))))

(define-value-class pixel (x 0) (y 0))

;; slots named like the macro's own variables, to show that nothing is captured
(define-value-class weird-record (a 1) (b 2) (object 3) (stream 4))
```

```lisp
;;; [tested] lisp/ch19-classes.lisp
(deftest test-define-value-class
  (let ((p (make-instance 'pixel :x 1 :y 2)))
    (check (and (= (pixel-x p) 1) (= (pixel-y p) 2)))
    (check (= (pixel-x (make-instance 'pixel)) 0))                   ; the default
    (check (string= (princ-to-string p) "#<PIXEL :X 1 :Y 2>"))
    (check (value= p (make-instance 'pixel :x 1 :y 2)))
    (check (not (value= p (make-instance 'pixel :x 1 :y 3))))
    (setf (pixel-y p) 5)
    (check (= (pixel-y p) 5)))
  ;; instances of different classes are never equal, whatever their slots hold
  (check (not (value= (make-instance 'pixel) (make-instance 'weird-record))))
  ;; the slots called A, B, OBJECT, STREAM work, and print
  (let ((w (make-instance 'weird-record :a 10 :object 30)))
    (check (equal (list (weird-record-a w) (weird-record-b w) (weird-record-object w) (weird-record-stream w))
                  '(10 2 30 4)))
    (check (string= (princ-to-string w) "#<WEIRD-RECORD :A 10 :B 2 :OBJECT 30 :STREAM 4>"))
    (check (value= w (make-instance 'weird-record :a 10 :object 30))))
  ;; the slots are compared with EQUALP, so equal strings that are different objects are equal
  (check (value= (make-instance 'weird-record :a (copy-seq "text"))
                 (make-instance 'weird-record :a (copy-seq "text"))))
  (check (not (value= (make-instance 'weird-record :a "text")
                      (make-instance 'weird-record :a "other"))))
  ;; the expansion is checked: a duplicate slot is an error while the macro expands
  (check (eq (handler-case (progn (macroexpand-1 '(define-value-class dup (a 1) (a 2))) :accepted)
               (error () :rejected))
             :rejected))
  (check (eq (first (macroexpand-1 '(define-value-class tiny (z 0)))) 'progn))
  ;; the accessor is interned in the package of the CLASS NAME, not in the current package
  (with-scratch-package (package :use '(:common-lisp))
    (let ((name (intern "THING" package)))
      (check (eq (symbol-package (accessor-name name 'size)) package))
      (check (string= (symbol-name (accessor-name name 'size)) "THING-SIZE"))))
  ;; a class name without a package has nowhere to put its accessors
  (check (eq (handler-case (progn (accessor-name (make-symbol "NOPKG") 'x) :accepted)
                (error () :rejected))
             :rejected)))
```

`weird-record` has slots named `a`, `b`, `object` and `stream`, the names of the macro's own variables; they work, because those variables are gensyms and the slots are referred to by quoted names. The tests also check that a duplicate slot is an error **at expansion** (a marker value tells "rejected" from "accepted") and that a class name without a package is refused.

## 19.17 Correctness

* **The two models are checked against the real system.** The class precedence list: hand cases and 80 random hierarchies, with the property "definitions fail exactly when some class is inconsistent, and otherwise the lists agree". Method order: one hand case and 40 random cases of the standard combination, and 40 of multiple dispatch with both argument orders.
* **Theorems 1 and 2 are proved by hand** (Section 19.5); Theorem 2's consequence, that the model's fallback is unreachable, is *tested* by making the fallback an error.
* **The protocols** (initialization, redefinition, `change-class`) are tested by traces.
* **The macro** is tested for the generated class, the accessors, printing, equality, no capture and expansion-time errors.
* **Not covered:** the full Metaobject Protocol; method combinations in the long form; `:argument-precedence-order` with more than two arguments; `eql` specializers in the random model (they are tested by hand); slots with `:type` (the standard does not require a check; I did not test SBCL's); `make-load-form`; class redefinition that discards slots; threads; other implementations.

## 19.18 Complexity

Computing a class precedence list costs at most the square of the number of classes in the hierarchy times the number of constraints, once per class. Dispatch, ordering and combination of methods are done per call signature and cached by implementations, so an individual call costs a lookup. Slot access through an accessor is a generic function call. These statements are about the definitions and about common implementation techniques; they are **not measured** here, and I have not benchmarked structures against classes.

## 19.19 Practical applications

Domain models (accounts, orders, documents) where kinds of thing share behavior; extensible frameworks, where others add methods to your generic functions without editing your code; printers and serializers (`print-object`), initialization hooks, and mixin classes that add one behavior to many classes through multiple inheritance and `:before`/`:after`/`:around` methods. Structures for small, fixed, performance-sensitive records. The condition types of Chapter 18 form the same kind of hierarchy, with inheritance between types.

## 19.20 Alternatives and comparisons

| | Structure | Class | Closure | Property list |
|---|---|---|---|---|
| Shape fixed at definition | yes | no: slots can be added, instances can change class | yes | no |
| Accessors | ordinary functions | generic functions | none (messages) | `getf` |
| Inheritance | single, `:include` | multiple | none | none |
| Introspection | `describe`, slot names | MOP and `slot-value` | none | all the data is visible |
| Add behavior for a new kind without editing | no | yes: new methods | no | no |
| Typical use | small records, value types | domain models, frameworks | private state, small objects | options, one-off data |

I have not measured their relative speeds; structures are commonly implemented as compact vectors with fast accessors, and that is why they are the usual choice for small records in hot code. Start with the simplest thing that works (a closure or a structure), and move to classes when you need generic functions, multiple inheritance, or redefinition.

## 19.21 Common mistakes

* **Listing superclasses in contradictory orders** across classes: the definition fails when the contradiction closes (tested).
* **Thinking the order of `defclass` superclasses does not matter**: it decides the class precedence list (tested).
* **Forgetting `call-next-method`** in an `:around` or primary method: nothing after it runs (tested for `:around`).
* **Expecting `:after` methods to run most specific first**: they run most specific **last**; `:before` methods run most specific first (tested by the model).
* **Writing `(eql red)` for `(eql :red)`**: the form is evaluated (tested).
* **Writing an `initialize-instance` method without `&key`**: not congruent (tested).
* **Assuming the leftmost argument is not special**: it is the most significant unless `:argument-precedence-order` says otherwise (tested by the model).
* **Relying on `defstruct` slot type checks**: SBCL checks them at default safety; the standard does not require it (tested as SBCL's behavior).
* **Treating an unbound slot as `nil`**: it signals `unbound-slot` (tested).
* **Modifying a class and expecting existing instances to change at once**: they change when next used (tested).
* **Expecting the structure copier to copy deeply**: it is shallow (tested).
* **Defining a method on a class that is not defined yet** in code that is compiled before it: the compiler warns about the unknown class; the tests that define classes at run time use `eval` for that reason.

## 19.22 Macro Verdict

| Construct | Verdict |
|---|---|
| `defstruct`, `defclass`, `defgeneric`, `defmethod` | The standard's own macros. They define things, which a function cannot do, and they should be used as they are. |
| `define-value-class` | **Macro earns its keep marginally**: it generates a class, accessors, a printer and a method from one description, so they cannot drift apart. The more options it grows, the closer it gets to `defclass` itself; at the third or fourth option, stop. |
| `accessor-name` | **A function** (a helper used while the macro expands, inside `eval-when`). |
| `model-cpl`, `model-method-trace`, `model-dispatch-trace` | **Functions**: models of the rules, used by the tests. |
| `call-with-hierarchy` | **A function** with a function argument, the shape of Chapter 18: a macro would only hide a `lambda`. |

## 19.23 Exercises

1. **(Beginner)** Define a structure `temperature` with a read-only slot for the degrees. Predict, then check: whether `equal` or `equalp` holds for two with the same value; what happens when you try to `setf` the slot; and how the copier treats a slot that holds a list.
2. **(Beginner)** Define classes `animal`, `dog` and `cat`, and a generic function `speak`, with a `:before` method on `animal` that records "an animal is about to speak". Check the order with a trace, for a dog.
3. **(Intermediate)** Use `model-cpl` and `real-cpl` to find the class precedence list of class 5 in `((0) (1 0) (2 0) (3 1) (4 2) (5 3 4))` and of class 4 in `((0) (1 0) (2 1) (3 1) (4 3 2))`, and explain in each case which classes were candidates at each step.
4. **(Intermediate)** Write `applicable-method-descriptions (generic instances)`, which uses the standard function `compute-applicable-methods` to list the applicable methods, most specific first, as `(qualifiers specializer-names)`. Test it on the `monthly-fee` generic function and on `tags-of`.
5. **(Intermediate)** Add an `:around` method to `monthly-fee` for `account` that returns 0 for accounts whose owner is `"staff"` *without* calling the other methods, and otherwise calls the next method. Show with a trace that no other method ran for staff.
6. **(Advanced)** Write a new method combination, with the short form of `define-method-combination`, that returns the **longest string** among the methods' results, and test the order in which the operator receives the values.
7. **(Advanced)** Write `define-record`, a macro like `define-value-class` whose slot specs are `(slot default &key read-only required)`. A read-only slot gets a `:reader`, not an `:accessor`; a required slot signals an error when no initarg is given; a spec with both `:required` and a non-`nil` default is an error at expansion.
8. **(Advanced)** Extend the model of Section 19.11 to methods that may **not** call `call-next-method`: each `:around` and primary method has a flag. Predict, then check against SBCL on random tables, what runs when an `:around` method stops, and when a primary method stops.

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 19.24 Further reading

* *Common Lisp HyperSpec*: the dictionary entries for `defstruct`, `defclass`, `defgeneric`, `defmethod`, `call-next-method`, `define-method-combination`, `initialize-instance`, `shared-initialize`, `change-class`, `update-instance-for-redefined-class`; section 4.3.5 (determining the class precedence list) and section 7.6 (generic functions and methods).
* Keene, S. E., *Object-Oriented Programming in Common Lisp: A Programmer's Guide to CLOS*, Addison-Wesley, 1989.
* Kiczales, G., des Rivières, J., and Bobrow, D. G., *The Art of the Metaobject Protocol*, MIT Press, 1991.
* Seibel, P., *Practical Common Lisp*, Apress, 2005, chapters 16 and 17 (classes and generic functions).
* Steele, G. L., *Common Lisp the Language*, 2nd edition, chapter 28 (the Common Lisp Object System).

## 19.25 Chapter summary

* A structure is a fixed record with function accessors, a copier that is shallow, and `:include` for extension; `equalp`, not `equal`, looks inside it. A class has generic-function accessors, can be redefined, and instances can change class.
* The class precedence list of a class puts it first, then its superclasses in the order written, with every superclass after all of its subclasses, and chooses by "a direct subclass farthest to the right". It exists exactly when the local precedence orders do not contradict each other; SBCL checks when the class is defined.
* A generic function runs the applicable methods, ordered by the position of their specializers in the class precedence lists of the arguments, the leftmost argument first by default. The standard method combination runs `:around` methods, then `:before` (most specific first), then the primary chain, then `:after` (most specific **last**).
* Both rules are short programs, and their agreement with SBCL on hundreds of random hierarchies is evidence that the programs say what the system does.
* Other method combinations combine all applicable methods with an operator; the initialization protocol is `make-instance` → `initialize-instance` → `shared-initialize`; redefinition and `change-class` update instances lazily and call generic functions you can extend.
* A macro over CLOS follows Chapter 17: gensyms for its own names, expansion-time checks, and accessor names interned in the package of the class name.

---

# Chapter 20: Streams and Input/Output

## 20.1 Learning objectives

* explain what a stream is, and use string streams, file streams (character and binary), and the standard streams;
* state precisely **what `read-line` returns**, including the line without a final newline, and check an executable model of it against real streams;
* say why the lines of two concatenated texts are not always the lines of each, and prove when they are;
* use `with-open-file` and its options (`:direction`, `:if-exists`, `:if-does-not-exist`, `:element-type`, `:external-format`), and say what is left behind when the body of a `with-open-file` **fails**;
* write a file safely, so that a failure leaves the old file intact;
* use the composite streams (broadcast, concatenated, echo, two-way, synonym);
* use the printer and the reader as an I/O pair, and say when `read` of `prin1` is **not** the identity;
* handle end of file and the other stream errors by condition type and slot;
* write a stream function with a thin macro over it, and keep it correct.

## 20.2 Motivation

Programs read and write: files, strings being assembled, the terminal, other programs. Common Lisp has one abstraction for all of it, the **stream**, and every operation (`read-char`, `read-line`, `write-string`, `print`, `format`, `read`) works on any stream. That uniformity is why a function that writes to a stream can be tested by giving it a string stream, and why the same code can write to a file, a terminal, or both at once.

The abstraction hides three places where programs go wrong, and this chapter is about them. **Lines** look simple and are not: what does a loop of `read-line` return for a text that ends without a newline, or is empty, or has blank lines? **Closing** looks simple and is not: what is in the file when the code that was writing it fails halfway? **Printing and reading** look like inverses and are only inverses under conditions: the same package, the same float format, no objects that cannot be read back. In each case we will state the rule, write it as a small program, and check the program against SBCL.

## 20.3 Intuitive explanation

A **stream** is a source or a sink of elements with a position: a hose with a cursor. You read the next element, or write the next one, and the stream remembers where it is. Elements are characters or small integers (bytes). What is at the other end varies: a file, a string, the terminal, or other streams.

```mermaid
flowchart LR
    F1["file"] --> R["input operations: read-char, read-line, read, read-sequence"]
    S1["string stream"] --> R
    C1["concatenated stream: several inputs, one after another"] --> R
    W["output operations: write-char, write-string, print, format"] --> F2["file"]
    W --> S2["string stream"]
    W --> B["broadcast stream: every component"]
```

A file is a resource: the operating system gives the program a handle and expects it back. The program must **close** the stream. The interesting question is what closing means when something went wrong while the file was being written, and the flow below is the decision that `with-open-file` makes for you.

```mermaid
flowchart TD
    A["open the file"] --> B["call the body with the stream"]
    B -->|"the body returns"| C["close normally: what was written is kept"]
    B -->|"an error, or a non-local exit"| D["close with :abort t: what was written is discarded"]
```

## 20.4 Formal definition

**Stream.** An object that is an *input stream*, an *output stream*, or both; has an **element type** (`character`, or `(unsigned-byte 8)`, and others); has a position; and is **open** until it is closed, after which operations on it are errors. `open` makes file streams; `make-string-input-stream` and `make-string-output-stream` make string streams; the composite streams are made from other streams.

**Lines.** For a string *s*, write *s = t₁ ⏎ t₂ ⏎ … ⏎ tₖ*, where *⏎* is the newline character and the *tᵢ* contain none (*k − 1* is the number of newlines in *s*, and *tₖ* is the text after the last one). Then

> lines(*s*) = (*t₁*, …, *tₖ₋₁*), each with the flag *false*, followed by *tₖ* with the flag *true* if *tₖ* is not empty.

The flag is `read-line`'s second value, **missing-newline-p**: whether the line ended at the end of the stream instead of at a newline. So `lines("")` is empty (there is no line), `lines("a")` is one line *a* flagged *true*, and `lines("a⏎")` is one line *a* flagged *false* (and *no* empty line after it).

**Resource bracket.** To use a resource, acquire it, run a body, and release it however control leaves the body. For files there is a refinement: the release is `close`, and `close` has an **abort** option for the case where the body did not finish, which discards what was written.

## 20.5 Mathematical foundations

Strings with concatenation form a **monoid**: concatenation is associative and the empty string is its identity. One would like `lines` to respect it: *lines(s₁ ++ s₂) = lines(s₁) ++ lines(s₂)*. It does not, and exactly when it fails is easy to state.

**Theorem 1 (lines and concatenation).** *lines(s₁ ++ s₂) = lines(s₁) ++ lines(s₂) if and only if s₁ is empty or ends in a newline, or s₂ is empty.* *Proof.* Write *s₁ = t₁⏎…⏎tₖ* and *s₂ = u₁⏎…⏎uₘ* as in the definition. Then *s₁ ++ s₂ = t₁⏎…⏎tₖ₋₁⏎(tₖu₁)⏎u₂…⏎uₘ*: the last piece of *s₁* and the first piece of *s₂* are joined. If *tₖ* is empty (*s₁* is empty or ends in a newline), the joined piece is just *u₁*, the pieces of the concatenation are those of *s₁* followed by those of *s₂*, and so are the lines. If *s₂* is empty, *s₁ ++ s₂ = s₁* and *lines(s₂)* is empty. Otherwise *tₖ* is not empty and *s₂* is not empty, so *s₂* has a first line (whose text is *u₁*). Then *lines(s₁) ++ lines(s₂)* has the line *tₖ* and the line *u₁* where *lines(s₁ ++ s₂)* has the single line *tₖu₁*, so the lists have different lengths. ∎ The model of Section 20.8 satisfies this, and a property test checks it on random pairs.

**Proposition 2 (writing lines).** *If none of the strings l₁ … lₙ contains a newline, then reading back the text l₁⏎l₂⏎…lₙ⏎ gives the lines l₁ … lₙ, all flagged false.* *Proof.* The text ends in a newline and its pieces are exactly the *lᵢ*, followed by an empty last piece, which is not a line; for *n = 0* the text is empty and has no lines. ∎ This is what `write-line` and `read-line` rely on, and it holds for empty lines too.

**The printer and the reader** are meant to be inverses, *read(print(x)) = x*, but both depend on a **context** (the current package, the default float format, the readtable, `*read-base*`, the settings of the printer), and the equation holds only when the context is the same at both ends and *x* is a datum that can be printed so that it can be read. The failures are all of these two kinds, and Section 20.14 shows each one. This statement is not a theorem about all of Common Lisp; it is a description of what the tests check.

**Costs.** Reading or writing *n* elements costs *O(n)*; buffered streams make a call cost a small constant on average. Reading a file by lines is linear in its size, and reading it in chunks with `read-sequence` lets a program control how much memory it uses. These are read from the definitions and **not measured** here.

## 20.6 How it works: pseudocode

```text
lines-of-stream(s):                              ; what a loop of read-line sees
    result := []
    loop:
        (line, missing-newline-p) := read-line(s, eof-error-p = false, eof-value = nil)
        if line is nil: return result
        append (line . missing-newline-p) to result

call-with-open-file(path, f, open-arguments):    ; the bracket, with abort
    stream := open(path, open-arguments)
    abort := true
    try:
        value := f(stream)
        abort := false
        return value
    finally:
        close(stream, abort)

write-file-atomically(path, writer):             ; a failure leaves the old file alone
    temporary := a new name next to path
    call-with-open-file(temporary, writer, output)
    rename temporary over path                   ; only reached if the writer returned
    (on failure: delete temporary)
```

## 20.7 Common Lisp implementation: standard streams and string streams

`*standard-output*`, `*error-output*` and `*standard-input*` are special variables that hold streams, and the operations that take no stream argument use them. **Rebinding the variable is how a program captures what another function writes**, which is the basis of testing output.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(in-package :cs)
(defun capture-output (function)
  "Call FUNCTION with *STANDARD-OUTPUT* bound to a string stream, and return what it wrote."
  (with-output-to-string (stream)
    (let ((*standard-output* stream))
      (funcall function))))
```

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-standard-streams-and-string-streams
  ;; rebinding *STANDARD-OUTPUT* captures everything written without a stream argument
  (check (string= (capture-output (lambda () (princ "hi") (terpri) (format t "~D" 5) (write-string "!")))
                  (format nil "hi~%5!")))
  ;; PRINT writes a newline first and a space after; PRIN1 is the readable form, PRINC the plain one
  (check (string= (capture-output (lambda () (print "a"))) (format nil "~%\"a\" ")))
  (check (and (string= (prin1-to-string "a") "\"a\"") (string= (princ-to-string "a") "a")))
  ;; FRESH-LINE writes a newline only when the stream is not at the start of a line
  (check (string= (with-output-to-string (s)
                    (write-string "a" s) (fresh-line s) (fresh-line s) (write-string "b" s))
                  (format nil "a~%b")))
  (check (string= (with-output-to-string (s) (terpri s) (fresh-line s) (write-char #\a s) (fresh-line s))
                  (format nil "~%a~%")))
  ;; the error output is a different stream; WARN writes there
  (let ((out (make-string-output-stream)) (err (make-string-output-stream)))
    (let ((*standard-output* out) (*error-output* err))
      (write-string "to out")
      (write-string "to err" *error-output*)
      (warn "careful"))
    (let ((err-text (get-output-stream-string err)))
      (check (string= (get-output-stream-string out) "to out"))
      (check (and (search "to err" err-text) (search "careful" err-text) t))))
  ;; string streams: :START and :END, the :INDEX variable, and GET-OUTPUT-STREAM-STRING clearing
  (check (string= (with-output-to-string (s) (write-string "abcdef" s :start 1 :end 3)) "bc"))
  (check (equal (with-input-from-string (s "abcdefgh" :start 2 :end 5)
                  (loop for c = (read-char s nil) while c collect c))
                '(#\c #\d #\e)))
  (check (eql (let (index) (with-input-from-string (s "abcdef" :index index) (read-char s) (read-char s)) index)
              2))
  (let ((out (make-string-output-stream)))
    (write-string "ab" out)
    (check (string= (get-output-stream-string out) "ab"))
    (write-string "c" out)
    (check (string= (get-output-stream-string out) "c")))
  ;; PEEK-CHAR looks without consuming: NIL is the next character, T skips white space first,
  ;; and a character skips everything before it
  (let ((s (make-string-input-stream "  x,y")))
    (check (eql (peek-char nil s) #\Space))
    (check (eql (peek-char t s) #\x))
    (check (eql (read-char s) #\x))
    (check (eql (peek-char #\y s) #\y))
    (check (eql (read-char s) #\y)))
  (let ((s (make-string-input-stream "ab")))
    (let ((c (read-char s)))
      (unread-char c s)
      (check (equal (list (read-char s) (read-char s)) '(#\a #\b)))))
  ;; READ-SEQUENCE into a longer string returns how many characters it read, and leaves the rest
  (let ((buffer (make-string 5 :initial-element #\-)))
    (check (eql (read-sequence buffer (make-string-input-stream "xyz")) 3))
    (check (string= buffer "xyz--"))))
```

The test shows the rules that are easiest to forget. `print` writes a newline *before* the text and a space after; `prin1` writes the readable form and `princ` the plain one; `fresh-line` writes a newline only when the stream is not already at the start of a line, where `terpri` always does; `warn` writes to the error output and not to the standard output. A string output stream collects text, and `get-output-stream-string` returns it **and clears it**. `with-input-from-string` takes `:start`, `:end` and an `:index` variable that is set to the position reached. `peek-char` looks without consuming: with `nil` it returns the next character, with `t` it skips white space first, and with a character it skips everything before that character. `read-sequence` returns the position of the first element it did not fill, which is the number of elements read when it starts at 0, and leaves the rest of the buffer alone.

## 20.8 Lines: a model of `read-line`

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defun model-lines (string)
  "What a loop of READ-LINE sees in STRING, as a list of (LINE . MISSING-NEWLINE-P). A line ends
at a newline; text after the last newline is a final line, flagged as missing its newline; an
empty string has no lines, and a string that ends in a newline has no empty line after it."
  (let ((lines '()) (start 0) (n (length string)))
    (loop while (< start n)
          do (let ((end (position #\Newline string :start start)))
               (cond (end (push (cons (subseq string start end) nil) lines)
                          (setf start (1+ end)))
                     (t (push (cons (subseq string start) t) lines)
                        (setf start n)))))
    (nreverse lines)))

(defun stream-lines (stream)
  "The lines a loop of READ-LINE reads from STREAM until the end, as (LINE . MISSING-NEWLINE-P)."
  (loop for (line missing) = (multiple-value-list (read-line stream nil nil))
        while line
        collect (cons line missing)))

(defun random-text (rng)
  "A string of up to eight characters, each a, b or a newline."
  (coerce (loop repeat (random-below rng 9)
                collect (nth (random-below rng 3) '(#\a #\b #\Newline)))
          'string))
```

`model-lines` is Section 20.4 as code, built from `position` and `subseq` and not from streams, so it is an independent description of what a loop of `read-line` should see. `stream-lines` is that loop, written once.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-line-reading-against-a-model
  ;; the cases that are easy to get wrong, by hand, in the model and in the real streams
  (flet ((lines-of (string) (stream-lines (make-string-input-stream string))))
    (dolist (case-data `(("" nil)
                         ("a" (("a" . t)))
                         (,(format nil "a~%") (("a" . nil)))
                         (,(format nil "~%") (("" . nil)))
                         (,(format nil "~%~%") (("" . nil) ("" . nil)))
                         (,(format nil "a~%~%b") (("a" . nil) ("" . nil) ("b" . t)))
                         (,(format nil "a~Cb~%" #\Return) ((,(format nil "a~Cb" #\Return) . nil)))))
      (destructuring-bind (string expected) case-data
        (check (equal (model-lines string) expected))
        (check (equal (lines-of string) expected)))))
  ;; the generator must produce the awkward cases, or the properties below would not test them
  (let ((rng (make-rng *property-seed*)) (empty 0) (ends-in-newline 0) (no-newline 0) (blank-line 0))
    (dotimes (i 200)
      (let ((text (random-text rng)))
        (when (zerop (length text)) (incf empty))
        (when (and (plusp (length text)) (char= (char text (1- (length text))) #\Newline)) (incf ends-in-newline))
        (when (and (plusp (length text)) (not (find #\Newline text))) (incf no-newline))
        (when (search (format nil "~%~%") text) (incf blank-line))))
    (check (> empty 5))
    (check (> ends-in-newline 20))
    (check (> no-newline 20))
    (check (> blank-line 5)))
  ;; the model against a string stream, on random text
  (check (for-all ((text #'random-text))
           (equal (stream-lines (make-string-input-stream text)) (model-lines text))))
  ;; Lines are NOT a homomorphism for concatenation: the lines of (s1 s2) are the lines of s1
  ;; followed by the lines of s2 exactly when s1 is empty or ends in a newline, or s2 is empty;
  ;; otherwise the last line of s1 and the first line of s2 are joined
  (check (for-all ((pair (lambda (rng) (list (random-text rng) (random-text rng)))))
           (destructuring-bind (s1 s2) pair
             (eq (and (equal (model-lines (concatenate 'string s1 s2))
                             (append (model-lines s1) (model-lines s2)))
                      t)
                 (and (or (zerop (length s1))
                          (zerop (length s2))
                          (char= (char s1 (1- (length s1))) #\Newline))
                      t)))))
  ;; WRITE-LINE then READ-LINE: lines without newlines come back, even empty ones
  (check (for-all ((lines (lambda (rng)
                            (loop repeat (random-below rng 5)
                                  collect (coerce (loop repeat (random-below rng 4)
                                                        collect (nth (random-below rng 3) '(#\a #\b #\Space)))
                                                  'string)))))
           (let ((text (with-output-to-string (out) (dolist (line lines) (write-line line out)))))
             (equal (mapcar #'car (stream-lines (make-string-input-stream text))) lines)))))
```

The hand cases are the ones people get wrong: the empty string (no lines), a text without a final newline (the last line is flagged), a text that ends with a newline (**no** empty last line), a single newline (one empty line), two newlines (two empty lines), a blank line between two lines, and a carriage return, which `read-line` keeps as part of the line (it only looks for `#\Newline`). Each is checked in the model and in the real stream. The generator produces the awkward cases often enough to matter: with the seed of the tests, of 200 random texts 23 are empty, 69 end in a newline, 37 have no newline, 44 contain a blank line and 14 consist only of newlines, and the test checks those counts itself, so that a change to the generator that stopped producing them would fail. The properties are Theorem 1 (the concatenation law, on random pairs, in the model) and Proposition 2 (`write-line` then `read-line` on random lists of lines, in the real streams), and the agreement of the model with a string stream on 200 random texts.

## 20.9 Files, and what closing means

A file stream is made by `open`, which takes `:direction` (`:input`, `:output`, `:io`, `:probe`), `:element-type`, `:external-format`, `:if-exists` (`:error`, `:supersede`, `:append`, `:overwrite`, and others) and `:if-does-not-exist` (`:error`, `:create`, `nil`). `with-open-file` opens a stream, runs a body, and closes it however control leaves the body. The helpers here use **UTF-8**, written `:utf-8`, a keyword that SBCL and most implementations accept but that the standard does not define.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defvar *ch20-temporary-counter* 0)

(defun call-with-temporary-file (function &key (type "txt"))
  "Call FUNCTION with the name of a temporary file that does not exist yet; delete the file
afterwards, if there is one, however control leaves."
  (let ((path (format nil "/tmp/cs-ch20-~D-~D.~A" (get-universal-time) (incf *ch20-temporary-counter*) type)))
    (unwind-protect (funcall function path)
      (when (probe-file path)
        (delete-file path)))))

(defun read-file-string (path)
  "The whole contents of PATH as a string (UTF-8), or NIL when there is no such file."
  (with-open-file (stream path :if-does-not-exist nil :external-format :utf-8)
    (when stream
      (let* ((buffer (make-string (file-length stream)))
             (count (read-sequence buffer stream)))
        (subseq buffer 0 count)))))

(defun write-file-string (path string)
  (with-open-file (stream path :direction :output :if-exists :supersede :external-format :utf-8)
    (write-string string stream))
  path)

(defun call-with-open-file (pathname function &rest open-arguments)
  "WITH-OPEN-FILE as a function: open PATHNAME with OPEN-ARGUMENTS and call FUNCTION with the
stream (or with NIL, when :IF-DOES-NOT-EXIST NIL found no file). Control leaves normally: the
stream is closed. Control leaves any other way: it is closed with :ABORT T, which discards
what was written, as the standard says WITH-OPEN-FILE does."
  (let ((stream (apply #'open pathname open-arguments))
        (abort t))
    (if (null stream)
        (funcall function nil)
        (unwind-protect (multiple-value-prog1 (funcall function stream)
                          (setf abort nil))
          (close stream :abort abort)))))

(defun naive-call-with-open-file (pathname function &rest open-arguments)
  "BUGGY: always closes normally, so what was written before an error is kept."
  (let ((stream (apply #'open pathname open-arguments)))
    (unwind-protect (funcall function stream)
      (when stream (close stream)))))

(defun write-file-atomically (pathname writer)
  "Call WRITER with a stream on a temporary file next to PATHNAME, and rename the file over
PATHNAME only when WRITER has returned. If WRITER fails, PATHNAME is not touched."
  (let ((temporary (format nil "~A.tmp~D" (namestring pathname) (incf *ch20-temporary-counter*)))
        (complete nil))
    (unwind-protect
         (progn (call-with-open-file temporary writer
                                     :direction :output :if-exists :supersede :external-format :utf-8)
                (rename-file temporary pathname)
                (setf complete t))
      (when (and (not complete) (probe-file temporary))
        (delete-file temporary)))
    pathname))
```

`call-with-open-file` is `with-open-file` as a function, with its one subtlety: **it closes with `:abort t` when control leaves any way other than a normal return.** The standard says that `with-open-file` aborts a file being written if control leaves abnormally. `naive-call-with-open-file` is the version most people would write, with `unwind-protect` and a plain `close`, kept as the bug. The tests settle what each does.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defun standard-open-file (path function &key direction if-exists)
  "The standard WITH-OPEN-FILE, with the same calling convention as CALL-WITH-OPEN-FILE."
  (with-open-file (stream path :direction direction :if-exists if-exists)
    (funcall function stream)))

(defun after-failure (opener path initial if-exists)
  "The contents of PATH (a string, or NIL when there is no file) after OPENER opened it for
output, wrote \"new\", and then signaled an error. INITIAL is what the file held before, or NIL
for no file."
  (when initial (write-file-string path initial))
  (handler-case (funcall opener path
                         (lambda (stream) (write-string "new" stream) (error "boom"))
                         :direction :output :if-exists if-exists)
    (error () nil))
  (read-file-string path))

(deftest test-files-and-closing
  ;; the temporary file is deleted afterwards, whether the function returns or fails
  (let ((saved nil))
    (call-with-temporary-file (lambda (path) (write-file-string path "x") (setf saved path)))
    (check (and saved (null (probe-file saved))))
    (ignore-errors (call-with-temporary-file (lambda (path) (write-file-string path "x") (setf saved path) (error "boom"))))
    (check (null (probe-file saved))))
  (call-with-temporary-file
   (lambda (path)
     ;; write, read back; a file that does not exist reads as NIL
     (check (null (read-file-string path)))
     (write-file-string path (format nil "one~%two~%"))
     (check (string= (read-file-string path) (format nil "one~%two~%")))
     ;; FILE-LENGTH counts bytes, so for UTF-8 text it can exceed the number of characters
     (let ((text (coerce (list #\h (code-char 233) #\l #\l #\o) 'string)))
       (write-file-string path text)
       (check (string= (read-file-string path) text))
       (check (eql (length text) 5))
       (check (eql (with-open-file (in path :external-format :utf-8) (file-length in)) 6)))
     (write-file-string path (format nil "one~%two~%"))
     ;; :IF-EXISTS :APPEND, :SUPERSEDE and :ERROR
     (with-open-file (out path :direction :output :if-exists :append) (write-string "three" out))
     (check (string= (read-file-string path) (format nil "one~%two~%three")))
     (write-file-string path "fresh")
     (check (string= (read-file-string path) "fresh"))
     (check (eq (handler-case (open path :direction :output :if-exists :error) (file-error () :exists))
                :exists))
     (check (string= (read-file-string path) "fresh"))))                ; the failed OPEN changed nothing
  ;; a missing file: an error by default, NIL on request, and the error knows the pathname
  (call-with-temporary-file
   (lambda (path)
     (check (null (open path :if-does-not-exist nil)))
     (check (eq (handler-case (open path) (file-error (condition)
                                            (and (equal (namestring (file-error-pathname condition)) path) :right-file)))
                :right-file))))
  ;; the stream is closed however control leaves WITH-OPEN-FILE, and a closed stream is unusable
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "x")
     (let ((captured nil))
       (with-open-file (in path) (setf captured in) (check (open-stream-p in)))
       (check (not (open-stream-p captured)))
       (check (eq (handler-case (read-char captured) (stream-error () :closed)) :closed)))
     (let ((captured nil))
       (ignore-errors (with-open-file (in path) (setf captured in) (error "boom")))
       (check (not (open-stream-p captured))))
     (let ((captured nil))
       (block escape (with-open-file (in path) (setf captured in) (return-from escape nil)))
       (check (not (open-stream-p captured))))))
  ;; CALL-WITH-OPEN-FILE closes in the same ways, and returns the values of FUNCTION
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "xyz")
     (check (equal (multiple-value-list
                    (call-with-open-file path (lambda (in) (values (read-char in) (open-stream-p in)))))
                   '(#\x t)))
     (let ((captured nil))
       (ignore-errors (call-with-open-file path (lambda (in) (setf captured in) (error "boom"))))
       (check (not (open-stream-p captured))))
     ;; with :IF-DOES-NOT-EXIST NIL and no such file, FUNCTION is called with NIL instead
     (delete-file path)
     (check (equal (call-with-open-file path (lambda (in) (list :called-with in)) :if-does-not-exist nil)
                   '(:called-with nil)))))
  ;; What is left behind when the body fails after writing. In SBCL 2.2.9, aborting a new file
  ;; leaves no file, aborting :SUPERSEDE leaves NO FILE AT ALL (the old contents are lost), and
  ;; aborting :APPEND leaves the old contents. The function does what WITH-OPEN-FILE does.
  (call-with-temporary-file
   (lambda (path)
     (flet ((outcomes (opener)
              (list (after-failure opener path nil :supersede)
                    (progn (when (probe-file path) (delete-file path))
                           (after-failure opener path "old" :supersede))
                    (progn (when (probe-file path) (delete-file path))
                           (after-failure opener path "old" :append)))))
       (check (equal (outcomes #'standard-open-file) '(nil nil "old")))
       (check (equal (outcomes #'call-with-open-file) '(nil nil "old")))
       ;; the naive version keeps what was written before the error
       (check (equal (outcomes #'naive-call-with-open-file) '("new" "new" "oldnew")))))))
```

Read the first test as a tour of `open`: a file that does not exist reads as `nil` here (`read-file-string` asks for `:if-does-not-exist nil`); `:append` adds, `:supersede` replaces, and `:if-exists :error` signals a `file-error` and leaves the file as it was. `file-length` counts **bytes**, so a UTF-8 text with an accented letter is longer on disk than as a string (6 bytes for 5 characters), which is why `read-file-string` makes its buffer from the length but returns only the characters actually read. A missing file is a `file-error`, whose `file-error-pathname` is the file. A stream is closed whether the body returns, signals an error, or leaves by `return-from`, and after that `open-stream-p` is false and reading is a `stream-error`.

The last test is the one to remember. After the body wrote `"new"` and then failed, **in SBCL 2.2.9**:

| What the file was | With `with-open-file` (and `call-with-open-file`) | With a plain `close` |
|---|---|---|
| no file (new file) | **no file** | a file holding `"new"` |
| `"old"`, opened `:supersede` | **no file at all** | `"new"` |
| `"old"`, opened `:append` | `"old"` | `"oldnew"` |

The abort does what the standard describes for a new file (it is as if the file had never been opened). For `:supersede` it does something that surprises people: the file the program meant to replace is **gone**; I checked that SBCL leaves no backup file in the directory. The lesson is that **writing in place is not safe against failure**: a program that supersedes its only copy of the data, and then fails, has lost the data. (The behavior of `:supersede` on failure is the implementation's: the standard does not say that the old file is restored.)

## 20.10 Writing a file safely

The usual remedy is to write the new contents to a **temporary file next to the target and rename it over the target when the write has succeeded.** The rename is a single operation of the file system, so the target is either the old file or the new one. That is `write-file-atomically` above.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-writing-a-file-atomically
  (call-with-temporary-file
   (lambda (path)
     (write-file-string path "old")
     ;; a writer that fails leaves the old file exactly as it was, and no temporary file
     (check (eq (handler-case (write-file-atomically path (lambda (s) (write-string "new" s) (error "boom")))
                  (error () :failed))
                :failed))
     (check (string= (read-file-string path) "old"))
     (check (null (directory (format nil "~A.tmp*" path))))
     ;; a writer that succeeds replaces it
     (write-file-atomically path (lambda (s) (write-string "new" s)))
     (check (string= (read-file-string path) "new"))
     (check (null (directory (format nil "~A.tmp*" path)))))))
```

The first test is the point: the writer fails, the old file is still there with its old contents, and no temporary file is left over; the second shows a successful write replacing the file. (This is *atomic* only as far as the file system's rename is; the function does not force the data to disk before renaming, so it does not protect against a power failure. It protects against a program that fails.)

## 20.11 Reading and writing lines: a function and a thin macro

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defun read-lines (pathname)
  "The lines of the UTF-8 file PATHNAME, as a list of strings."
  (call-with-open-file pathname
                       (lambda (stream)
                         (loop for line = (read-line stream nil nil)
                               while line collect line))
                       :external-format :utf-8))

(defun write-lines (lines pathname)
  "Write LINES, one per line, to the UTF-8 file PATHNAME, replacing it. Returns PATHNAME."
  (call-with-open-file pathname
                       (lambda (stream)
                         (dolist (line lines) (write-line line stream)))
                       :direction :output :if-exists :supersede :external-format :utf-8)
  pathname)

(defun map-lines (function pathname)
  "Call FUNCTION on each line of the UTF-8 file PATHNAME, closing the file however control leaves."
  (call-with-open-file pathname
                       (lambda (stream)
                         (loop for line = (read-line stream nil nil)
                               while line do (funcall function line)))
                       :external-format :utf-8))

(defmacro do-lines ((line pathname) &body body)
  "Evaluate BODY with LINE bound to each line of the file PATHNAME (evaluated once). (RETURN)
leaves the loop, and the file is closed."
  `(block nil
     (map-lines (lambda (,line) ,@body) ,pathname)))
```

`map-lines` is the real abstraction, a function that calls another function on each line; `do-lines` only hides the `lambda` and adds a `block nil`, so that `(return)` leaves the loop as in `dolist`, and the file is closed because `map-lines` goes through `call-with-open-file`. The macro introduces no variable (nothing to capture, Chapter 17), and evaluates the pathname form once, as an argument of the function.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-reading-and-writing-lines
  (call-with-temporary-file
   (lambda (path)
     (write-lines '("alpha" "" "beta") path)
     (check (string= (read-file-string path) (format nil "alpha~%~%beta~%")))
     (check (equal (read-lines path) '("alpha" "" "beta")))
     ;; non-ASCII text survives a round trip (built with CODE-CHAR: a Lisp string has no \u escape)
     (let ((lines (list (coerce (list #\h (code-char 233) #\l #\l #\o) 'string)
                        (coerce (list (code-char 955) #\x) 'string))))
       (write-lines lines path)
       (check (equal (read-lines path) lines)))
     ;; DO-LINES: the lines in order, an early (RETURN) that closes the file, no capture
     (write-lines '("a" "b" "c" "d") path)
     (let ((seen '()))
       (do-lines (line path) (push line seen))
       (check (equal (reverse seen) '("a" "b" "c" "d"))))
     (check (equal (do-lines (line path) (when (string= line "c") (return (list :found line)))) '(:found "c")))
     (let ((stream "mine") (pathname "also mine") (seen '()))
       (do-lines (line path) (push (list line stream pathname) seen))
       (check (equal (first seen) '("d" "mine" "also mine"))))
     ;; the pathname form is evaluated once
     (let ((evaluations 0))
       (do-lines (line (progn (incf evaluations) path)) line)
       (check (= evaluations 1)))))
  ;; a missing file is a FILE-ERROR, not an empty file
  (call-with-temporary-file
   (lambda (path)
     (check (eq (handler-case (read-lines path) (file-error () :no-such-file)) :no-such-file))))
  ;; the files of random lines read back as the model says
  (check (for-all ((text #'random-text))
           (call-with-temporary-file
            (lambda (path)
              (write-file-string path text)
              (equal (mapcar #'car (model-lines text)) (read-lines path)))))))
```

## 20.12 Binary I/O

A stream whose element type is `(unsigned-byte 8)` reads and writes bytes with `read-byte`, `write-byte`, `read-sequence` and `write-sequence`. Character operations on it are errors, and so are byte operations on a character stream.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defun write-bytes (bytes pathname)
  "Write the vector of integers BYTES (each 0-255) to PATHNAME."
  (with-open-file (stream pathname :direction :output :if-exists :supersede
                                   :element-type '(unsigned-byte 8))
    (write-sequence bytes stream))
  pathname)

(defun read-bytes (pathname)
  "The contents of PATHNAME as a vector of (UNSIGNED-BYTE 8)."
  (with-open-file (stream pathname :element-type '(unsigned-byte 8))
    (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
      (read-sequence bytes stream)
      bytes)))
```

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-binary-files
  (call-with-temporary-file
   (lambda (path)
     (write-bytes #(1 2 3 4 5 6 7 8 9 10) path)
     (check (equalp (read-bytes path) #(1 2 3 4 5 6 7 8 9 10)))
     ;; the result really is a vector of bytes, not a general vector that happens to hold them
     (check (typep (read-bytes path) '(vector (unsigned-byte 8))))
     ;; writing again replaces the file (:SUPERSEDE), it does not append
     (write-bytes #(9 9) path)
     (check (equalp (read-bytes path) #(9 9)))
     (write-bytes #(1 2 3 4 5 6 7 8 9 10) path)
     (with-open-file (stream path :element-type '(unsigned-byte 8))
       (check (eql (file-length stream) 10))
       (check (equal (stream-element-type stream) '(unsigned-byte 8)))
       ;; FILE-POSITION counts bytes, and can be set
       (check (eql (file-position stream) 0))
       (check (file-position stream 4))
       (check (eql (read-byte stream) 5))
       (check (eql (file-position stream) 5))
       ;; READ-SEQUENCE returns the position of the first element it did not fill
       (let ((buffer (make-array 20 :initial-element 0)))
         (check (eql (read-sequence buffer stream) 5))
         (check (equalp (subseq buffer 0 6) #(6 7 8 9 10 0))))
       ;; at the end: an error, or the value you asked for
       (check (eq (handler-case (read-byte stream) (end-of-file () :end)) :end))
       (check (eq (read-byte stream nil :none) :none)))
     ;; the same characters as bytes: UTF-8 uses two bytes for e-acute
     (write-lines (list (coerce (list #\h (code-char 233) #\l #\l #\o) 'string)) path)
     (check (equalp (read-bytes path) #(104 195 169 108 108 111 10)))
     ;; a character operation on a binary stream, and the reverse, are errors
     (check (eq (handler-case (with-open-file (s path :element-type '(unsigned-byte 8)) (read-char s))
                  (error () :wrong-kind))
                :wrong-kind))
     (check (eq (handler-case (with-output-to-string (s) (write-byte 65 s)) (error () :wrong-kind))
                :wrong-kind))))
  ;; any sequence of bytes, including none, comes back unchanged
  (check (for-all ((bytes (lambda (rng)
                            (coerce (loop repeat (random-below rng 20) collect (random-below rng 256))
                                    'vector))))
           (call-with-temporary-file
            (lambda (path)
              (write-bytes bytes path)
              (equalp (read-bytes path) bytes))
            :type "bin"))))
```

`file-position` counts and sets the position in elements (here bytes), `read-sequence` returns the position of the first element it did not fill (the chunk of 20 that was asked for after 5 bytes had been consumed got 5), and at the end of the stream `read-byte` signals `end-of-file` unless you give it an `eof-value`. The UTF-8 bytes of "héllo" are checked: the accented letter takes two (195 and 169). The property writes random byte vectors, including empty ones, and reads them back unchanged.

## 20.13 Composite streams

A stream can be built from other streams, and then every operation works on the composite. A **broadcast** stream writes to all its components (with none, output is discarded); a **concatenated** stream reads from its components in turn; an **echo** stream copies what is read to an output stream; a **two-way** stream pairs an input with an output; a **synonym** stream stands for whatever stream a special variable holds *at each operation*.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defvar *ch20-target* nil
  "The stream that a synonym stream made on this variable stands for.")
```

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-composite-streams
  ;; BROADCAST: everything written goes to every component; with none, it is discarded
  (let ((a (make-string-output-stream)) (b (make-string-output-stream)))
    (let ((tee (make-broadcast-stream a b)))
      (write-string "ab" tee) (write-char #\c tee) (format tee "~D" 7))
    (check (string= (get-output-stream-string a) "abc7"))
    (check (string= (get-output-stream-string b) "abc7")))
  (check (string= (write-string "x" (make-broadcast-stream)) "x"))
  ;; ECHO: what is read from the input is also written to the output
  (let* ((out (make-string-output-stream))
         (echo (make-echo-stream (make-string-input-stream "abcdef") out)))
    (read-char echo) (read-char echo) (read-char echo)
    (check (string= (get-output-stream-string out) "abc")))
  ;; TWO-WAY: reads come from one stream and writes go to the other
  (let* ((out (make-string-output-stream))
         (two-way (make-two-way-stream (make-string-input-stream "in") out)))
    (write-string "out" two-way)
    (check (eql (read-char two-way) #\i))
    (check (string= (get-output-stream-string out) "out")))
  ;; SYNONYM: it stands for whatever stream the variable holds at each operation
  (let ((a (make-string-output-stream)) (b (make-string-output-stream)))
    (let ((synonym (make-synonym-stream '*ch20-target*)))
      (let ((*ch20-target* a)) (write-string "x" synonym))
      (let ((*ch20-target* b)) (write-string "y" synonym))
      (let ((*ch20-target* a)) (write-string "z" synonym)))
    (check (string= (get-output-stream-string a) "xz"))
    (check (string= (get-output-stream-string b) "y")))
  ;; CONCATENATED: a line may span two components, and the last component ends the stream
  (let ((joined (make-concatenated-stream (make-string-input-stream "a")
                                          (make-string-input-stream (format nil "b~%c")))))
    (check (equal (stream-lines joined) '(("ab" . nil) ("c" . t)))))
  ;; the model: the lines of a concatenation are the lines of the concatenated text
  (check (for-all ((pieces (lambda (rng) (loop repeat (random-below rng 4) collect (random-text rng)))))
           (equal (stream-lines (apply #'make-concatenated-stream (mapcar #'make-string-input-stream pieces)))
                  (model-lines (apply #'concatenate 'string pieces)))))
  ;; when every piece ends in a newline, the lines of the whole are the lines of the pieces in turn
  (check (for-all ((pieces (lambda (rng) (loop repeat (random-below rng 4)
                                               collect (concatenate 'string (random-text rng) (string #\Newline))))))
           (equal (stream-lines (apply #'make-concatenated-stream (mapcar #'make-string-input-stream pieces)))
                  (apply #'append (mapcar (lambda (piece) (stream-lines (make-string-input-stream piece))) pieces)))))
  ;; the model: a broadcast stream gives each component everything that was written
  (check (for-all ((pieces (lambda (rng) (loop repeat (random-below rng 5) collect (random-text rng)))))
           (let* ((a (make-string-output-stream)) (b (make-string-output-stream)) (c (make-string-output-stream))
                  (tee (make-broadcast-stream a b c))
                  (expected (apply #'concatenate 'string pieces)))
             (dolist (piece pieces) (write-string piece tee))
             (and (string= (get-output-stream-string a) expected)
                  (string= (get-output-stream-string b) expected)
                  (string= (get-output-stream-string c) expected))))))
```

Three of the tests are models. A concatenated stream reads a line across the boundary of its components, exactly as Theorem 1 says it should: the lines of the stream are the lines of the concatenated text (`model-lines` of the concatenation), and when every piece ends in a newline they are the lines of the pieces in turn. A broadcast stream gives each component everything that was written.

## 20.14 The printer and the reader

`prin1` prints an object so that `read` can read it back; `princ` prints it for people; `print` is `prin1` with a newline before and a space after. `read` and `read-from-string` return the datum, and `read-from-string` also returns the position after it.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(defun random-datum (rng depth)
  "A random Lisp datum that the printer can print readably: numbers, strings (with quotes,
backslashes and newlines), characters, symbols, keywords, lists, dotted pairs and vectors."
  (let ((kind (random-below rng (if (plusp depth) 12 8))))
    (case kind
      (0 (- (random-below rng 2001) 1000))
      (1 (* (if (zerop (random-below rng 2)) 1 -1) (expt 10 (random-below rng 25))))
      (2 (/ (- (random-below rng 2001) 1000) (1+ (random-below rng 9))))
      (3 (float (/ (- (random-below rng 2001) 1000) 8) 1.0f0))
      (4 (float (/ (- (random-below rng 2001) 1000) 8) 1.0d0))
      (5 (coerce (loop repeat (random-below rng 6)
                       collect (nth (random-below rng 6) '(#\a #\b #\Space #\" #\\ #\Newline)))
                 'string))
      (6 (nth (random-below rng 6) '(#\a #\Space #\Newline #\" #\\ #\LATIN_SMALL_LETTER_E_WITH_ACUTE)))
      (7 (nth (random-below rng 6) '(alpha beta nil t :key :other)))
      (8 (loop repeat (random-below rng 4) collect (random-datum rng (1- depth))))
      (9 (cons (random-datum rng (1- depth)) (random-datum rng (1- depth))))
      (t (coerce (loop repeat (random-below rng 4) collect (random-datum rng (1- depth))) 'vector)))))

(defun same-datum-p (a b)
  "Are A and B the same datum: numbers and characters by EQL (so a single float is not a
double), strings by their characters, vectors and conses by their parts? EQUALP would not do:
it ignores case."
  (cond ((and (stringp a) (stringp b)) (string= a b))
        ((and (consp a) (consp b)) (and (same-datum-p (car a) (car b)) (same-datum-p (cdr a) (cdr b))))
        ((and (vectorp a) (vectorp b) (not (stringp a)) (not (stringp b)))
         (and (= (length a) (length b)) (every #'same-datum-p a b)))
        (t (eql a b))))

(defun read-back (datum)
  "Print DATUM with PRIN1 and read it back, with the settings that make this a fair test."
  (let ((*package* (find-package :cs)) (*print-pretty* nil) (*print-readably* nil)
        (*print-circle* nil) (*read-default-float-format* 'single-float))
    (values (read-from-string (prin1-to-string datum)))))
```

`random-datum` makes numbers (integers, bignums, ratios, single and double floats), strings that contain quotes, backslashes and newlines, characters, symbols, keywords, lists, dotted pairs and vectors, nested up to a depth. `same-datum-p` compares them: numbers and characters with `eql` (so a single float is not a double), strings by their characters, vectors and conses by their parts. It does not use `equalp`, which ignores case and would hide errors. `read-back` prints and reads with the settings that make the test fair: the package fixed, `*print-pretty*` off (so that no line breaks are added), and the default float format fixed.

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-printer-and-reader
  ;; PRIN1 then READ gives back the datum, for random data
  (check (for-all ((datum (lambda (rng) (random-datum rng 3))))
           (same-datum-p (read-back datum) datum)))
  ;; the generator makes every kind of datum (counted over 300 draws)
  (let ((rng (make-rng *property-seed*)) (strings 0) (floats 0) (doubles 0) (ratios 0) (lists 0) (vectors 0) (dotted 0))
    (dotimes (i 300)
      (let ((d (random-datum rng 3)))
        (typecase d
          (string (incf strings)) (single-float (incf floats)) (double-float (incf doubles))
          (ratio (incf ratios)) (cons (if (and (consp d) (cdr (last d))) (incf dotted) (incf lists)))
          (vector (incf vectors)))))
    (check (every (lambda (n) (> n 5)) (list strings floats doubles ratios lists vectors dotted))))
  ;; and it nests, for each kind of container separately (with the seed: 15 of 27 lists, 24 of 52
  ;; vectors and 7 of 18 dotted pairs have a container inside them)
  (let ((rng (make-rng *property-seed*)) (in-list 0) (in-vector 0) (in-pair 0))
    (flet ((container-p (x) (or (consp x) (and (vectorp x) (not (stringp x))))))
      (dotimes (i 300)
        (let ((d (random-datum rng 3)))
          (cond ((and (consp d) (null (cdr (last d))))
                 (when (some #'container-p d) (incf in-list)))
                ((consp d)
                 (when (container-p (car d)) (incf in-pair)))
                ((and (vectorp d) (not (stringp d)))
                 (when (some #'container-p d) (incf in-vector)))))))
    (check (> in-list 5))
    (check (> in-vector 5))
    (check (> in-pair 2)))
  ;; the comparison itself: case matters, a single float is not a double, parts are compared
  (check (and (same-datum-p "a" "a") (not (same-datum-p "a" "A"))))
  (check (not (same-datum-p 1.0f0 1.0d0)))
  (check (and (same-datum-p #(1 "x" (2 . 3)) #(1 "x" (2 . 3))) (not (same-datum-p #(1 "x") #(1 "y")))))
  (check (and (not (same-datum-p '(1 2) '(1 2 3))) (not (same-datum-p 'alpha 'beta))))
  ;; the generator makes the strings that are hard to print: with a quote, a backslash, a newline
  (let ((rng (make-rng *property-seed*)) (quote-count 0) (backslash-count 0) (newline-count 0))
    (dotimes (i 300)
      (let ((d (random-datum rng 3)))
        (when (stringp d)
          (when (find #\" d) (incf quote-count))
          (when (find #\\ d) (incf backslash-count))
          (when (find #\Newline d) (incf newline-count)))))
    (check (and (> quote-count 2) (> backslash-count 2) (> newline-count 2))))
  ;; PRIN1 escapes, PRINC does not
  (check (equal (list (write-to-string "a\"b" :escape nil) (write-to-string "a\"b" :escape t))
                (list "a\"b" "\"a\\\"b\"")))
  ;; READ-FROM-STRING returns the datum and the position after it
  (check (equal (multiple-value-list (let ((*package* (find-package :cs))) (read-from-string "alpha beta")))
                '(alpha 6)))
  (check (equal (multiple-value-list (read-from-string "a b" t nil :start 1)) (list (intern "B") 3)))
  ;; where the round trip is NOT the identity:
  ;; (1) a float printed under one default format and read under another changes type
  (check (and (string= (let ((*read-default-float-format* 'double-float)) (prin1-to-string 1.5d0)) "1.5")
              (typep (read-from-string "1.5") 'single-float)))
  ;; (2) an uninterned symbol comes back as another uninterned symbol
  (let ((g (make-symbol "X")))
    (let ((back (read-back g)))
      (check (and (string= (symbol-name back) "X") (not (eq back g)) (null (symbol-package back))))))
  ;; (3) *PRINT-READABLY* refuses what cannot be read back, in SBCL a function, a stream, a package
  (check (equal (mapcar (lambda (object)
                          (handler-case (let ((*print-readably* t)) (prin1-to-string object))
                            (print-not-readable () :refused)))
                        (list #'car (make-string-output-stream) (find-package :cl)))
                '(:refused :refused :refused)))
  ;; (4) a circular list needs *PRINT-CIRCLE* to print at all, and reads back circular
  (let* ((x (list 1 2)))
    (setf (cddr x) x)
    (let* ((text (let ((*print-circle* t)) (prin1-to-string x)))
           (back (let ((*read-eval* nil)) (read-from-string text))))
      (check (string= text "#1=(1 2 . #1#)"))
      (check (eq (cddr back) back))))
  ;; READ evaluates #. unless *READ-EVAL* is false: never read untrusted text with it true
  (check (eql (let ((*read-eval* t)) (read-from-string "#.(+ 1 2)")) 3))
  (check (eq (handler-case (let ((*read-eval* nil)) (read-from-string "#.(+ 1 2)")) (reader-error () :refused))
             :refused)))
```

The first property is the round trip on random data. The generator's coverage is checked too: the test requires each of seven kinds (strings, single and double floats, ratios, lists, vectors, dotted pairs) to occur more than five times in 300 draws. With the seed of the tests the counts are 52 vectors, 36 small integers, 32 single floats, 29 strings, 27 lists, 22 bignums, 22 characters, 20 doubles, 20 ratios, 18 dotted pairs and 16 symbols. The test also requires that some strings contain a quote, a backslash and a newline, and that **each kind of container nests separately** (15 of the 27 lists, 24 of the 52 vectors and 7 of the 18 dotted pairs contain another container): a single pooled count of nesting passed when one kind never nested, as a mutation probe showed. And `same-datum-p`, which is test infrastructure, has tests of its own: case matters, a single float is not a double, parts are compared. Then the **exceptions**, each demonstrated.

1. **The float format.** `1.5d0` printed while `*read-default-float-format*` is `double-float` is `"1.5"`, and read where the default is `single-float` it is a *single* float. Print and read in the same context.
2. **Uninterned symbols.** `#:X` reads back as a different uninterned symbol with the same name (Chapter 17 showed the same thing for gensyms).
3. **Unreadable objects.** With `*print-readably*` true, SBCL refuses to print a function, a stream or a package (`print-not-readable`).
4. **Circular data.** A circular list needs `*print-circle*` to print at all, as `#1=(1 2 . #1#)`, and reads back circular.
5. **`#.`.** `read` evaluates `#.(+ 1 2)` while `*read-eval*` is true, which is why **untrusted text must never be read with `*read-eval*` true** (Chapter 11); with it false the reader signals a `reader-error`.

## 20.15 End of file and the other stream errors

```lisp
;;; [tested] lisp/ch20-streams.lisp
(deftest test-end-of-file-and-stream-errors
  (let ((s (make-string-input-stream "")))
    ;; at the end of a stream READ-CHAR signals END-OF-FILE, which knows its stream...
    (check (equal (handler-case (read-char s) (end-of-file (c) (list :eof (eq (stream-error-stream c) s))))
                  '(:eof t)))
    ;; ...unless you say what to return instead
    (check (eq (read-char s nil :none) :none))
    (check (eq (read-line s nil :none) :none))
    (check (eq (peek-char nil s nil :none) :none)))
  ;; READ on text that stops in the middle of a form, or on no text at all
  (check (eq (handler-case (read-from-string "(1 2") (end-of-file () :incomplete)) :incomplete))
  (check (eq (handler-case (read-from-string "") (end-of-file () :empty)) :empty))
  (check (eq (read-from-string "" nil :nothing) :nothing))
  ;; a closed stream is a STREAM-ERROR
  (let ((s (make-string-input-stream "a")))
    (close s)
    (check (eq (handler-case (read-line s) (stream-error () :closed)) :closed))
    (check (not (open-stream-p s))))
  ;; the directions of a stream
  (check (and (input-stream-p (make-string-input-stream "")) (not (output-stream-p (make-string-input-stream "")))))
  (check (and (output-stream-p (make-string-output-stream)) (not (input-stream-p (make-string-output-stream)))))
  (check (eq (stream-element-type (make-string-input-stream "a")) 'character)))
```

At the end of a stream, `read-char` and `read-line` signal `end-of-file`, a `stream-error` that knows its stream (`stream-error-stream`); the optional arguments `eof-error-p` and `eof-value` turn that into a return value. Note the marker discipline of Chapter 18: the test that expects an end of file returns a list that only the handler can produce, not a value that the normal path could also return. `read` on a text that stops in the middle of a form, or on an empty text, also signals `end-of-file`. A closed stream is a `stream-error`. And `input-stream-p`, `output-stream-p` and `stream-element-type` say what a stream is.

## 20.16 Correctness

* **The line model** agrees with real streams on seven hand cases (each checked in model and stream) and 200 random texts for string streams, on random texts through real files (200 trials), and on random pieces for concatenated streams. Theorem 1 and Proposition 2 are proved by hand and tested as properties.
* **Closing** is tested by capturing the stream and asking `open-stream-p` after normal return, after an error, and after `return-from`; **what is left on disk** after failure is tested for three cases in three implementations of the bracket (the standard macro, ours, and the naive one).
* **Atomic writing** is tested for failure (old file intact, no temporary left) and for success.
* **Binary I/O** is tested for random byte vectors, for the position operations, and for UTF-8.
* **The printer and reader** are tested on 200 random data, with the exceptions demonstrated one at a time.
* **Not covered:** `:io` streams and `:overwrite`; `file-position` on character streams; other external formats and the `:replacement` options; line terminators other than newline (carriage return is kept in the line, tested); `directory`, `probe-file` and pathnames beyond what the tests need; terminal streams and `*terminal-io*`; Gray streams (user-defined stream classes, not part of ANSI); threads; other implementations; and the durability of a write (`finish-output` does not mean the data reached the disk).

## 20.17 Complexity

Reading or writing *n* elements is linear in *n*. `read-line` is linear in the length of the line; reading a file by lines is linear in its size. `tail-lines` of Exercise 20.4 keeps only *n* lines in memory whatever the file's size, where reading all the lines and taking the last *n* would keep them all. `write-file-atomically` writes the data once and renames. These are read from the definitions and **not measured**.

## 20.18 Practical applications

Importing and exporting data (the importer of Chapter 18 reads lines from a file in Exercise 20.6); logs; configuration files; capturing the output of a function in a test; copying and transforming files; saving and loading Lisp data with `prin1` and `read` (with `*read-eval*` false when the data is not yours); sending output to several places at once with a broadcast stream; and reading several sources as one with a concatenated stream.

## 20.19 Alternatives and comparisons

| Need | Tool | Note |
|---|---|---|
| a small text file, whole | read lines into a list, or read the characters into a string | simple; the whole file is in memory |
| a large file | `map-lines` or chunked `read-sequence` | one line or chunk at a time |
| exact bytes | a binary stream | no character decoding |
| data between Lisp programs | `prin1` and `read` | only for data you trust, and in one context |
| data between programs in general | a standard format and a library | not covered here |
| capturing output | rebinding `*standard-output*`, or `with-output-to-string` | the function must write to the stream variable or take a stream |
| a custom kind of stream | Gray streams (not ANSI; `sb-gray` in SBCL) | not covered here |
| conveniences for whole files | UIOP, which comes with ASDF | not used or tested here |

## 20.20 Common mistakes

* **Not closing a file**, or closing it by hand without `unwind-protect`: use `with-open-file`.
* **Closing normally when the write failed**, which keeps a partial file (tested with the naive function).
* **Superseding the only copy of data**: in SBCL, a failure after `:supersede` leaves no file at all (tested). Write to a temporary file and rename.
* **Expecting an empty line after a final newline**, or forgetting that a last line without a newline still counts (tested: `lines("a⏎")` is one line and `lines("a")` is one line).
* **Assuming `lines(s₁ ++ s₂)` is the lines of each**: the last line of the first text is joined with the first of the second (Theorem 1, tested).
* **Using `file-length` as a character count** for text: it counts bytes (tested).
* **Reading binary data with `read-char`**, or writing a byte to a character stream (tested).
* **Printing in one context and reading in another**: a different float format changes the type, a different package changes the symbol (tested).
* **Reading untrusted text with `*read-eval*` true** (tested).
* **Testing an end-of-file handler with a return value that the normal path can also return** (Chapter 18).
* **Writing a `\u` escape in a Lisp string**: there is none; `"h\u00e9llo"` is the characters `hu00e9llo`. My first draft of the UTF-8 test had exactly this mistake. Build non-ASCII text with `code-char`.
* **Using `print` where `format` or `write-line` is meant**: `print` adds a newline before and a space after (tested).

## 20.21 Macro Verdict

| Construct | Verdict |
|---|---|
| `with-open-file`, `with-output-to-string`, `with-input-from-string` | The standard's own macros: they bind a variable around a body and guarantee cleanup, which a function can only do with a `lambda`. |
| `do-lines` | **Thin macro over `map-lines`.** It hides a `lambda` and gives `(return)`; the function is the abstraction. |
| `call-with-open-file` | **A function**, the shape of Chapters 16-18: the bracket with the abort flag is logic, and a macro would only hide the `lambda`. |
| `capture-output`, `write-file-atomically`, `copy-file` | **Functions.** |

## 20.22 Exercises

1. **(Beginner)** Predict the result of a loop of `read-line` (the lines and their flags) for five strings of your choice, including `"   "` (only spaces) and a string with a blank line between two lines. Check with the model and with a real stream.
2. **(Beginner)** Write `count-lines (pathname)`, the number of lines `read-line` finds, using `do-lines`. Test it on the empty file, a file without a final newline, and files that end in one or two newlines, and against the model on random texts.
3. **(Intermediate)** Write `copy-file (from to &key chunk)`, a byte-for-byte copy in chunks, that does not create the destination when the source is missing. Test sizes on both sides of the chunk size.
4. **(Intermediate)** Write `tail-lines (pathname n)`, the last *n* lines, reading the file once and keeping only *n* lines at a time (a ring buffer). Test against `(last lines n)` on random texts, and for `n` of 0 and for `n` larger than the number of lines.
5. **(Intermediate)** Write `lines-of-output (function)`, the lines that `function` writes to the standard output, as `read-line` would read them, and test it on output with and without a final newline.
6. **(Advanced)** Write `import-file (pathname &key policy)` that reads a file and imports its rows with the importer of Chapter 18, with the policies `:skip` and `:strict`. A missing file must be a `file-error` and not a malformed row.
7. **(Advanced)** Demonstrate cases in which `read` of `prin1` output is **not** the datum, beyond those in the chapter: an infinity (SBCL-specific), and a symbol printed under one package and read under another; and two cases that look like failures and are not (a symbol that needs escaping, and `*print-case*`).
8. **(Advanced)** Write `read-in-chunks (stream sizes)`, which calls `read-sequence` once for each size, and a model of it, and compare them on random texts and random sizes (including 0).

*Solutions: [SOLUTIONS.md](SOLUTIONS.md).*

## 20.23 Further reading

* *Common Lisp HyperSpec*: chapter 21 (Streams), chapter 22 (Printer), chapter 23 (Reader), chapter 20 (Files); the dictionary entries for `open`, `close`, `with-open-file`, `read-line`, `read-sequence`, `file-position`, `make-broadcast-stream` and its relatives, and `*read-eval*`.
* Seibel, P., *Practical Common Lisp*, Apress, 2005, chapter 14 (files and file I/O).
* Steele, G. L., *Common Lisp the Language*, 2nd edition, chapters 21 (streams), 22 (input/output) and 23 (file system interface).
* The ASDF manual, for UIOP's file utilities (not used here).

## 20.24 Chapter summary

* A stream is a source or sink of elements with a position; every I/O operation works on any stream. Rebinding the standard-stream variables, or using string streams, captures output for tests.
* `read-line` returns a line and a flag that says it ended at the end of the stream; the empty text has no lines; a final newline does not start another line. The lines of a concatenation are the lines of the parts only when the first part is empty or ends in a newline, or the second is empty.
* `with-open-file` closes however control leaves, and aborts the file when control leaves by an error. In SBCL an aborted `:supersede` leaves **no file**, so writing in place can lose the old data; write a temporary file and rename it.
* `file-length` counts bytes. Binary streams use `read-byte` and `read-sequence`; UTF-8 uses more than one byte for non-ASCII characters.
* Composite streams are built from other streams; a concatenated stream reads lines across the boundaries of its components.
* `read` of `prin1` is the identity only in one context, for data that can be printed readably: float formats, packages, uninterned symbols, unreadable objects, circularity and `#.` are the exceptions, and untrusted text must be read with `*read-eval*` false.
* End of file is an `end-of-file` condition that knows its stream, or a value you chose.

---

# Verification Record

Produced by `sh tools/build.sh` on **SBCL 2.2.9.debian** (Ubuntu package), Linux.

```text
blocks extracted: 255   files generated: 41   (BOOK.md and SOLUTIONS.md)

mode load    : 298 tests, 8967 checks, 0 failures
mode compile : 298 tests, 8967 checks, 0 failures     (compile-file each file, then load the fasl)
```

Notes, for honesty:

* **No compiler warnings or errors** were printed during the final `compile-file` run (I searched the output for `warning` and `error`).
* **Installment 2 (chapters 4-5)** failed three times before passing, which is the process working as intended: (1) a missing parenthesis in `check-sentence`; (2) a test that assumed *which* countermodel enumeration would find first (rewritten to test the defining properties); (3) in `compile-file` mode only, `quantifier-variables` was missing from an `eval-when` although a macro helper called it at expansion time. Mode (3) is the failure that Chapters 1 and 24 warn about; `load` mode did not see it.
* Mutation checks on chapters 4-5 (no occurs check; `exists` evaluated as `forall`; wrong join in the closure; injectivity always true) were all detected.
* **Installment 3 (chapter 6)** and the checker's own tests: the first run passed everything except one threshold I had invented (rejections > 3x acceptances). Measuring instead of guessing showed that most *accepted* mutants were no-ops (mutating a line with no citations, or swapping a line with itself); the mutator now retries until it really changes the proof, which cut acceptance from about 26% to about 5%, and I inspected accepted mutants by hand: they are legitimate reorderings of independent lines. Zero unsound acceptances across three seeds.
* **Testing the tests.** Five hand-picked weakenings of the proof checker: three detected, **two survived every test** (`not-elim` and `implies-elim` side conditions), because a soundness fuzz over *claims* cannot see a wrong citation that leaves the claim true. I added one targeted rejection test per side condition, then neutralized each of the checker's 24 `need` calls one at a time: **24 of 24 detected**. I did not run that systematic analysis *before* adding the targeted tests, so I cannot say how many of the 24 would have survived then; the five-case result is the only before-measurement.
* **Installment 4 (chapter 7).** I wrote the chapter draft, then *re-read it before building*, which caught four problems that never reached a test run: a duplicate `carmichael-number-p` with a leftover placeholder line; a test block with a wrong second check; a test of `solve-linear-diophantine` that treated the one-element list `(NIL)` as a solution (a function that falls off a `cond` returns one value, `NIL`, so `multiple-value-list` gives a truthy list); and, the most important, that **Chapter 3's generator could not produce integers above 2^31**, because `random-below` took a 31-bit state modulo n. That silently weakened any property test over big ranges (the CRT test over a 60-bit modulus would have sampled only the bottom 31 bits). I fixed `random-below` to combine several draws, added a test that a 10^30 range reaches above 2^62, and confirmed by reverting the fix that the new test fails. The earlier chapters' properties use small ranges, so their results are unchanged, and the sequence for small `n` is identical.
* After the fix the first build of chapter 7 passed. Because that proves little, I mutation-tested it: **18 mutants** (wrong remainder, dropped quotient in extended Euclid, wrong update of t, inverse accepted for gcd 2, additive instead of multiplicative step in `mod-expt`, CRT without inverse or without the coprimality check, sieve starting at 3p, factoring that skips even candidates after 2, wrong Fermat exponent, Miller-Rabin rejecting base primes, a wrong -1 test, one squaring too few, a weakened default base set, and three versions of a broken `while-invariant`) plus the reverted generator fix: **all 18 detected**. One (the broken square-and-multiply) was detected by *hanging*, which my harness counts as a detection, so I rate it a weaker kind of evidence. A first attempt at this analysis ran past my tool's 300-second limit because mutants can loop forever; I reran it with a 20-second timeout per mutant. Five more mutants of the solutions code were all detected.
* What the Miller-Rabin tests do and do not establish: the default twelve bases are checked against a sieve for every n below 200,000, on named strong pseudoprimes (2047 and 3215031751, with their factorizations asserted), on Carmichael numbers, and on a handful of large known primes and composites. The *deterministic bound* 318,665,857,834,031,151,167,461 is a cited result (Sorenson and Webster), not something these tests re-derive.
* **Installment 5 (chapter 8).** The first build of the chapter and of its solutions passed. As before, that is not accepted as evidence on its own, so I mutation-tested it: **20 mutants of the chapter code** (a wrong factor in `binomial`; a permutation enumerator that repeats an item; a subset enumerator that drops the include-branch; over-pruning in `map-combinations`; stars-and-bars missing the case x = remaining; miscounted blocks in set partitions; unbalanced Dyck words; a `do-` macro without its `nil` block; flipped signs in inclusion-exclusion; wrong factorial in `permutation-rank`; an unrank that does not remove the chosen item; a wrong split in `dyck->tree`; polygon edges counted as diagonals; chords sharing an endpoint counted as crossing; a triangulation enumerator that drops a diagonal; a Stirling recurrence missing the factor k; a wrong derangement factor; an inverted `rgs->relation`; a wrong Pascal edge; a wrong Catalan divisor) and **6 mutants of the solutions code**: all 26 detected. One mutant (the permutation enumerator that repeats an item) was detected only as a crash, with no failing test named, so I rate it as weaker evidence than a named failing check. One mutant's pattern did not match my source text on the first run and was rerun with a corrected pattern. A control (deleting one test check) correctly reports SURVIVED, which shows the harness can distinguish the two outcomes.
* The Catalan family is validated against **independent** computations: `triangulations` (a recursion) against a brute-force search over all combinations of m-3 diagonals that shares no code with it; partitions against Chapter 5's equivalence relations *as sets*, not just by count; and Dyck words against binary trees by exhibiting the two inverse functions.
* **Installment 6 (chapter 9).** The first build of the chapter passed. I then mutation-tested it: **21 mutants of the chapter code** (counting instead of summing weights; conditional probability without the division; expectation ignoring weights; absolute deviation instead of squared; covariance with the wrong sign; product-space weights added instead of multiplied; `distribution-of` that does not merge equal values; Bayes' update ignoring the likelihood; the `probability` macro ignoring `:given`; an off-by-one in the birthday product; a Monty Hall host who may open the prize door; coupon-collector inclusion-exclusion without alternating signs; two different Welford errors; a sample variance dividing by n; a simulation tolerance that ignores the failure probability; a wrong simulation denominator; a harmonic number starting at 2; `valid-space-p` without the total check; an un-normalized `weighted-space`; a wrong uniform weight) and **5 of the solutions code** (the merge formula's correction term, the mean weighting, the empty case, the two-children condition, plus an edited expectation): all detected. Unlike the earlier chapters, *no* mutant needed a second look: every mutant was detected by a named failing test.
* **A measured fact in the text.** I wrote that the textbook variance formula is "wildly wrong" on data near 10^9. Measuring it gave a stronger statement, now in the chapter and in a test: on this SBCL it returns **-128.0**, a negative variance; shifting the data 4, 7, 13, 16 by 10^8 already gives 22.0, and by 10^9 gives -128.0. The test depends on IEEE binary64 arithmetic without extended-precision intermediates (true of SBCL on x86-64), and the text says so.
* A constant in the solutions, the probability of at least one double six in 24 rolls (0.4914038761), came from memory; the test checks it against the exact rational to 10^-9, and it holds.
* **What the simulation tests establish.** Each simulated frequency is compared with an exact answer using a tolerance derived from Chebyshev's inequality at a 1% failure probability, over three fixed seeds. That is statistical evidence about the generator and the code, and not a proof of either.
* **Installment 7 (chapter 10, which completes Part I).** This was the first chapter whose very first build *failed*, and the failures were instructive:
  1. A misplaced parenthesis in my exhaustive round-trip check closed the whole `deftest` early (a reader error at load time); fixed.
  2. **A genuine boundary case of a theorem.** My property test asserted the source-coding bound H <= L < H + 1 for Huffman codes on every random distribution, and it found a counterexample at once: a *one-symbol* alphabet, where the entropy is 0 but the convention codeword "0" costs 1 bit, so L = H + 1. The theorem holds for two or more symbols. I corrected the chapter text and the test (the test now asserts the strict bound for n >= 2 and L = 1 for n = 1).
  3. **A defect in my test, not the code.** The Hamming minimum-distance check nested `minimize` over an *empty* inner loop for the last codeword; the value of a `minimize` clause that never executes is unspecified, and SBCL gave 0. Fixed by iterating only while a tail remains.
* After those fixes the chapter passed. I mutation-tested it: **21 real mutants** (entropy with the sign flipped; unweighted conditional entropy; a doubled joint-entropy term; inverted KL ratio; a wrong base in Kraft's sum; prefix-freeness comparing one character; a canonical code whose lengths are not sorted; Huffman merging the *heaviest* trees; a single-symbol code that is empty; an expected length that ignores probabilities; a brute-force optimum with the length range capped too low; a decoder with an off-by-one boundary; Hamming syndrome with OR instead of XOR; a wrong parity bit; a wrong data position; a code-table checker that allows duplicate symbols; one that rejects only equal codes; a decoder without a clean end at the root; swapped bit branches in the decoder; a wrong joint entry in the channel; a wrong complement in the binary entropy) and **6 solution mutants** (no overall parity; a single error called double; a double error not detected; a rate that is not per symbol; a wrong erasure-channel entry; a cross-entropy using p twice). **All 27 were detected.** A no-op control (a mutation that changes nothing) correctly reported SURVIVED.
* **What is and is not established here.** (a) Information identities are checked to 10^-9 in double precision; only the logarithms are inexact (probabilities are exact rationals). (b) Huffman *optimality* is proved in the literature by an exchange argument; here its **conclusion** is checked *exactly* (rational arithmetic) against exhaustive search for alphabets of up to five symbols, not for larger ones. (c) The channel capacity formula is checked on a grid of 101 input distributions (the maximum is at the uniform input and equals 1 - H2(p)); that is numerical evidence, not a proof, and Shannon's noisy-channel coding theorem is stated and not tested. (d) The Hamming(7,4) claims are exhaustive: all 16 messages, all 128 single-error and 336 double-error cases, all 128 words for perfection.
* **Installment 8 (chapter 11, the first of Part II).** This chapter's first build had **12 failing checks**, and the investigation produced four lessons, three of which are now in the text:
  1. **The package trap, in my own tests.** The test runner runs in `CL-USER`, while the symbols in my expected values were read in `CS`, so a test comparing them compared different symbols (and `prin1` printed `CS::foo` where I expected `foo`). The fix is in the harness: `deftest` now binds `*package*` to `CS`, as if each test were written after `(in-package :cs)`. I re-ran Chapters 1 to 10 under the new harness: unchanged results. This is documented in the Preface and in the chapter's list of mistakes.
  2. **An implementation fact I had assumed.** `read-from-string` on `"(a b) (c d)"` returns position 6 on SBCL, not 5: it consumes the one whitespace character after the form. The test now accepts 5 or 6 and says why.
  3. **Another implementation fact.** I expected a hash table to be unprintable under `*print-readably*`. SBCL prints it as `#.(MAKE-HASH-TABLE)`, an extension that reads back only when `*read-eval*` is true. The test now says so and checks it; the "must refuse" examples are a function, a class instance, and a stream.
  4. **The compiler deleted my test.** `(handler-case (progn (prin1-to-string #'car) nil) (print-not-readable () t))` never signaled: the compiler knows `prin1-to-string` has no side effects and removes a call whose value is unused. Found by evaluating the same forms with the value used, in the loaded environment. The tests now return the value; the pitfall is in the chapter's list of mistakes.
* **A false claim in the chapter itself, found while writing a solution.** I had written that reading untrusted input with a scratch package interns no lasting symbols. Preparing the solution to Exercise 8, I realized keywords and `package::name` bypass the scratch package, and confirmed it by running it: reading `(:zz-kw-leak 1)` left `ZZ-KW-LEAK` interned permanently in `KEYWORD`, and `(cs::zz-qualified-leak 1)` left a symbol interned permanently in `CS`. The same experiment showed that `#100000(0)` allocated a 100,000-element vector *before* the size budget ran (with `#1000000000(0)` it would exhaust the heap). I rewrote section 11.9 with a restricted readtable (the colon is a terminating macro character that signals an error, `#S` is refused, and the numeric argument of `#(` and `#*` is capped), a single-form requirement, and tests for each. The chapter text was wrong; the tests I had written did not cover these cases, and no mutant of the old design would have shown it.
* **Mutation testing of this chapter.** 19 mutants of the first design (an `sexp-equal` that ignores vector lengths; an untrusted reader with `*read-eval*` left on, with no package cleanup, with no cleanup on error, with no node budget, with no depth limit, with symbols not converted, with no length limit; an alist literal accepting an odd count; a readtable that modifies the global table; and nine parser mutants: comments not skipped, trailing input accepted, a leading dot accepted, an escape that drops its character, a dropped quote, a dropped dotted tail, unsupported syntax accepted, `.b` taken for a dot, and a printer-side mutant): **18 detected and 1 survived**: the vector-length mutant, because every printed vector reads back at the same length. I added direct tests and it is now detected. Then 7 more mutants of the new defenses (the colon guard and the `#S` guard installed on the wrong character, `#*` left uncapped, the vector cap inverted, a cap that drops the numeric argument, trailing forms accepted, the restricted readtable never installed), run **under a 512 MB heap limit** because several would otherwise allocate gigabytes: all detected, but the `#S` mutant **survived the first time**, because SBCL's own error for an unknown structure quotes the text `#S`; the test now requires *my* message. Three of the memory-related mutants were detected by heap exhaustion rather than by a named failing check (this shows the defense is necessary, and is weaker evidence about the test).
* **Two defects in my own solutions, found by their tests.** (a) The quoted alist literal quoted every nesting level, so `{:a {:b 1}}` contained a `(quote ...)` form; fixed with a dynamic variable so that only the outermost literal is quoted. (b) I stated that `depth < size` for every S-expression; a random test found `#(#())` in under a hundred trials, where they are equal. The true statement is `depth <= size`, strict without vectors; the solution now states and proves both. Seven mutants of the solutions code were all detected (two by hang or heap exhaustion); the control correctly survived.
* **Not verified.** Behavior on other implementations (several facts above are explicitly SBCL's). Stack exhaustion on very deeply nested input: the depth limit applies after the reader has returned, and `read` itself recurses, so the input-length limit is the first defense; this was not tested to the point of exhaustion. Readtable case other than the default.
* A solutions test miscounted depth-1 formulas over two variables (24, not 51); fixed.
* One claim in `SOLUTIONS.md` (Warshall's loop order) was checked separately: with `k` innermost the chain `((0 3) (3 2) (2 1))` yields 5 of 6 pairs, while `0→1→2→3` happens to work.
* The first run of the suite passed. Because a suite that has never failed proves little, I **mutated the code on purpose** (broke the NNF constant case, the Fibonacci doubling formula, and a derivative rule) and confirmed that tests fail. That exercise exposed one real gap: the exhaustive formula universe contained only variables, so the constant cases of `nnf` were untested. I added a universe with `t` and `nil`; the mutation is now caught.
* During drafting I replaced a meaningless "inert macro" test in Chapter 2 with a real single-evaluation test that counts operand evaluations.
* **Installment 9 (chapter 12: evaluation, the REPL, symbols and packages).** Environment: SBCL 2.2.9 installed from the Ubuntu package in a fresh sandbox; the baseline (104 tests, 7,485 checks) was re-run green before any change. The chapter was developed in a scratch file, section by section, and spliced into `BOOK.md`; the spliced build then had **one failing check**, my own wrong expectation in a solution test (I had written that `-` evaluates to `((LIST -))` for the form `(progn (list -))`; `-` is the *whole* form, `((PROGN (LIST -)))`, and the real REPL agrees).
  1. **Facts found by running, now in the text and tests.** (a) `+` is updated *after* evaluation, `-` *before*; (b) a form that returns no values prints nothing, so the next REPL prompt shares its line, which broke my first output parser (three attempts: wrong end of the list dropped, then reversed order, then the shared-line case); (c) `*print-readably*`, which `with-standard-io-syntax` turns on, **overrides** `*print-gensym*`: my first test of gensym printing was wrong; (d) a keyword such as `:foo` is already interned in `KEYWORD` if any earlier code *read* it, which made a "not yet interned" test fail until I used a name nobody had written; (e) `/` is declared to hold a list, so my first draft's `(let ((/ 2)) ...)` was a compile-time type error.
  2. **A weak comparison, found by measuring.** The first random-form generator made 44% of its forms raise errors (275 of 400), because a keyword leaf was too likely, so the "agree with the real `eval`" test compared mostly error against error. I lowered the keyword probability; the fixed seed now gives 44 errors and 356 integer values, and the test asserts that both outcomes occur.
  3. **Noise from the oracle.** SBCL's `eval` compiles, so the deliberately bad forms printed 175 compile-time warnings; `safe-eval-outcome` now muffles them, and the final `compile-file` run prints **no** warnings, notes or errors (checked by searching the log for "caught"). One solution test mutated a quoted constant, which SBCL warned about and the standard leaves undefined; it now checks `eq` instead.
  4. **An editing accident.** My first attempt to move `safe-eval-outcome` deleted a block of text (the build showed 133 tests instead of 135). I restored the chapter from my backup and redid the edit with assertions that each replaced string occurs exactly once.
  5. **Real oracle used.** The REPL is compared with a fresh SBCL process's own REPL on a 14-form script (`sb-ext:*runtime-pathname*`, SBCL-specific). That oracle covers no error cases.
* **Mutation testing of chapter 12.** **38 mutants** were run (35 of the chapter and solutions code, 3 deliberately wrong *expectations* used as controls); each applies one textual change and runs the whole suite. First run: **5 survived**, and I examined each. (a) *Symbol macros ignored by `form-kind`*: a real gap; I added a test with a global symbol macro in a scratch package. (b) *The guard in `with-scratch-package` around `delete-package`*: **an equivalent mutant**, because the standard says `delete-package` on an already deleted package object returns `nil`; I removed the guard from the code. (c) *Function cell reading the value cell in `symbol-anatomy`*: a real gap (no test had a value without a function); added. (d) *`print-symbol-in` ignoring its package argument*: a real gap, because a qualified name reads back to the same symbol from anywhere; I added a property that the printed text differs between home and foreign package. (e) *A generator producing shorter names*: a weak mutant, and it showed that the generator itself was untested; I added a test that it produces every length 0 to 8 and every alphabet character, and two stronger generator mutants (always empty, truncated alphabet) are now detected. One further mutant, in the solutions (`when status` replaced by `when symbol`), is also **equivalent** (a symbol is non-nil exactly when its status is). After these changes, every non-equivalent mutant is detected. Two mutants (the scratch-name collision check removed, `import` instead of `shadowing-import`) were detected only as an unhandled error that stopped the run, which I rate as weaker evidence than a named failing check. The three controls (wrong expectations) all failed their tests, as they should.
* **What is and is not established in chapter 12.** (a) `spec-eval` agrees with `eval` on 400 random closed forms of one grammar (integers, five arithmetic operators, `if`, `progn`, `let`, `quote`, lambda calls); that is evidence for those rules, not for Lisp evaluation in general. (b) The REPL history is checked against SBCL's REPL for non-error input only. (c) Package behavior is shown for the operations listed, on scratch packages; nicknames, `rename-package`, `do-all-symbols` and `readtable-case` other than `:upcase` are not covered. (d) The package-lock facts are SBCL's. (e) The complexity table is stated from the standard data structures and **was not measured**.
* **Installment 10 (chapter 13: lists and cons cells).** Environment as in installment 9. Chapter code and tests were developed in a scratch file first (10 tests, 90 checks), then spliced into the book together with 8 solution tests; the first spliced build passed in `load` mode and **failed one check in `compile-file` mode**.
  1. **A difference between the two modes.** `(assoc "a" (list (cons "a" 1)))` returned a match when compiled: the file compiler merged the two identical string literals into one object, which is `eql` to itself. The test now builds its strings with `copy-seq`; the text records the failure and the rule (a test of identity must create its objects at run time). This is exactly the kind of difference that justifies running both modes.
  2. **Mistakes in my own tests, found by running them.** Two solution tests had wrong expectations (a check that two fresh cells are `eq`, and a leftover draft check comparing pairs with `<`); the printing test for exercise 13.1 fell into the package trap again (symbols printed as `CS::A` under `with-standard-io-syntax`); the `copy-list` property wrongly required `(cdr c)` and `(cdr l)` to differ for one-element lists, where both are `nil`.
  3. **A measurement.** Consing a 200,000-cell list grows SBCL's allocation counter by 15.93 bytes per cell (a 16-byte cell, with a slightly coarse counter), so the test accepts 15 to 17 and is labeled SBCL on x86-64. At 1,000 cells the counter is far too coarse (32.5), which is why the size is large.
* **Mutation testing of chapter 13.** **27 mutants** (22 of the chapter code, 5 of the solutions; 3 of the chapter mutants are deliberately wrong *expectations*, used as controls). First run: **3 survived**. (a) *A generator that always looped a cycle back to the first cell*: a real gap, since the oracle comparison agrees with any structure; the test now requires more than twenty cycles with μ > 0 and more than twenty with λ > 1. (b) *`common-tail` returning `a` unconditionally*: **an equivalent mutant**, because when the aligned lists never become `eq` they reach `nil` together, so the `if` was redundant; I simplified the code. (c) *`deletef` built on `remove` instead of `delete`*: a real gap, since both give the same value; a test of cell reuse (SBCL) now tells them apart. After the fixes all three are detected, and every control failed as intended. **Weaker evidence**, stated plainly: four mutants (the hare moving one step, a shifted meeting test, no circular check in `map-conses`, and two solution mutants that remove the cycle or sharing guard) were detected only by a **timeout** (an infinite loop), and one by heap exhaustion in the oracle; these show the tests do not pass, not that a named check failed.
* **What is and is not established in chapter 13.** (a) Floyd's algorithm is proved on paper (§13.5) and tested against a brute-force oracle on 500 random shapes, with the generator checked to reach cycles with a tail and cycles longer than one cell. (b) Statements about what happens to the *old variable* after `delete`, `nreverse`, and `nconc` are SBCL's behavior, not the standard's, and are labeled where they are tested. (c) The garbage-collection paragraph is an explanation and has **no test**, deliberately. (d) The complexity table is stated, not measured, apart from the one allocation measurement above.
* **Installment 11 (chapter 14: bindings, scope, and closures).** Environment as before. Code and tests were first written in a scratch file (11 tests, 88 checks), the solutions separately (8 tests, 39 checks), then spliced into the book.
  1. **A fact found by running.** SBCL 2.2.9 shares one binding in `dotimes`, `do` and `loop` (closures made in the body all return the final value, `(3 3 3)`) and makes a fresh binding per iteration in `dolist` (`(a b c)`). The standard permits either; the chapter states the results as SBCL's and tests the portable fix, which the standard does guarantee.
  2. **Mistakes of mine caught by running.** One `alpha-rename` check compared two results built with *different* gensyms and could never hold (removed); a `sublis` no-op was left in a test (removed). The first spliced build already passed, but its `compile-file` pass printed one compiler warning, from a test that deliberately `eval`s a form with an unbound variable; that test now goes through `safe-eval-outcome` and the log contains no warning, note or error (searched for "caught").
  3. **Properties tested on random programs.** Alpha-renaming preserves the outcome of 400 random closed forms, their free variables, and leaves only uninterned bound names; `clo-eval` agrees with `eval` on 300 random closed forms and four closure programs; the capture-avoiding substitution satisfies the substitution lemma on 300 forms, and the semantic meaning of "free" is tested on 400 bodies, with a counter that requires more than thirty bodies in which the variable really was not free (so the property cannot pass vacuously).
* **Mutation testing of chapter 14.** **30 mutants** (23 of the chapter code, 7 of the solutions; 3 are deliberately wrong *expectations or removed fixes* used as controls, and all failed their tests). First run: **2 survived**, both real gaps. (a) `alpha-rename` not renaming the variable of a `setq`: the random generator contains no `setq`, so only a dedicated test can see it; added. (b) `clo-eval` without the arity check: a call with too *few* arguments fails anyway (the missing parameter is unbound), so the existing test could not see the missing check; a too-*many*-arguments test was added. Both are now detected. **Every** mutant in this chapter was detected by a named failing check (none only by a timeout), and no equivalent mutants were found.
* **What is and is not established in chapter 14.** (a) The free-variable and renaming functions are tested for the language of `spec-eval` plus `lambda`, `setq` and `funcall`; they are not claimed for full Common Lisp (no `flet`, `labels`, `let*`, `function`, `block`, declarations, or macros). (b) The loop-variable results are SBCL's. (c) The statements about threads and `dynamic-extent` are explanations and have **no tests**, on purpose. (d) The complexity table is stated, not measured.
* **Installment 12 (chapter 15: functions and higher-order programming).** Environment as before. Code and tests were first written in a scratch file (11 tests, 138 checks), the solutions separately (8 tests, 40 checks), then spliced into the book. The first spliced build passed in `load` mode with 0 failures and in `compile-file` mode with 0 failures, but its log contained **two compiler warnings**, described below.
  1. **Facts found by running that I had not predicted.** (a) `memoize` returns **only the first value even on the call that computes it**, because the `setf` that stores the result returns one value; my first test expected both values on the first call and failed. (b) Replacing a global function's definition with its memoized version *does* reach the recursive calls in SBCL, in both load and compile-file modes (21 calls for `fib(20)`, against 21,891 unmemoized); I had expected the compiler to turn the self-calls into local calls. The standard allows it to, so the test is labeled SBCL's, and the portable alternative (open recursion) and the guaranteed failure for a local `labels` function are tested alongside. (c) `(multiple-value-call #'list ...)` returns a *list* and so one value; my first test wrapped it in `multiple-value-list` and failed.
  2. **An experiment that did not finish.** A first experiment in which a `mapcan` function returned the *same* list for two elements ran past a five-minute limit in SBCL. I did not investigate the cause, I did not include a test of it, and the text says so; the safe `mapcan` demonstration (two distinct lists, the first destroyed) is tested instead.
  3. **A compile-mode warning.** A solution defined a stream in terms of its own variable, `(defparameter *fibonacci-stream* ... *fibonacci-stream* ...)`; under `compile-file` SBCL warned that the variable was undefined inside its own initial form (the compiler has not processed the proclamation yet). A `declaim special` before the definition fixes it, and the log now contains no warning, note or error.
  4. **Mistakes of mine in expectations.** `compose-values` applied to `abs`, `1+`, `floor` on -7 gives `(8 0)`, not `(7 0)`: I had skipped one step.
* **Mutation testing of chapter 15.** **24 mutants** (17 of the chapter code including one deliberate wrong expectation as a control, 7 of the solutions). **None survived**; two patterns did not apply on the first try (the text had changed since I wrote them) and were rerun and detected. One new test was added *before* the run, after I noticed that releasing the thunk in `force` was observable only through the structure accessor. Detection quality: 20 mutants were detected by a named failing check; **one** (`memoize-open` not storing results) only by a **timeout**, because without a cache the recursion is exponential; and **one** (an eager `delay`) only by an unhandled error that stopped the run. Those two show that the tests fail, not which check failed, and I rate them as weaker evidence.
* **What is and is not established in chapter 15.** (a) The lambda-list rules, multiple-value behaviors, and mapping/reducing facts are tested on hand-computed cases, and the sequence functions and folds on 400 random lists against independent models. (b) The tail-call result is SBCL at the default policy only; I did not test other policies and did not include a stack-exhaustion test. (c) The SBCL self-call behavior of §15.12 is SBCL's. (d) `ftype` declarations, `inline`, `&environment`, and thread safety of `memoize` and `force` are **not covered**. (e) The complexity table is stated, and measured only for the call counts of `fib`.
* **Installment 13 (chapter 16: macros I, expansion and backquote).** Environment as before. Code and tests were first written in a scratch file (12 tests, 110 checks), the solutions separately (8 tests, 40 checks), then spliced in. The first spliced build had **one failing test and one compiler warning**, and both were informative.
  1. **A silent collision with an earlier chapter.** I had defined a helper `compile-quietly` taking a source file and a fasl; Chapter 11 already defines `compile-quietly` taking one form. The later definition silently replaced the earlier one, and Chapter 11's test `test-the-prefix-code-macro` failed with "invalid number of arguments". I renamed mine to `compile-file-quietly`. Because this kind of error can recur in any chapter, I added **`tools/check-duplicates.lisp`**, run by `tools/build.sh`, which fails if two different code files define the same name. Its first run also found a second collision, a `defvar` of `*fib-calls*` in both chapter 15 and the solutions of chapter 3 (harmless when it happened, since `defvar` does not reassign, but the two uses shared one counter); chapter 15's was renamed `*ch15-fib-calls*`. The checker deliberately ignores repeated names *within* one file, because tests that write temporary files contain definitions at the start of a line inside a string. It is a line-based scan, not a parser.
  2. **A compiler warning from a deliberate error.** A test `eval`ed a template that splices a non-list (`,@n` with `n` = 5); SBCL warns at compile time. The test now goes through `safe-eval-outcome` (Chapter 12), and the log contains no warning, note or error (searched for "caught").
  3. **Facts found by running.** (a) SBCL's package lock refuses `macrolet` of `when`: my first test of the environment argument tried it and failed with a compile-time error; it is now recorded as a test of the refusal. (b) `(eq (cdr `(a ,@tail)) tail)` is true in SBCL: the last spliced list is shared (the standard permits it); labeled. (c) `lambda` is itself a macro, so a first version of the solution `expand-all`, which treated `function` forms as opaque, left every `lambda` body unexpanded; the test caught it. (d) SBCL's `compile-file` does **not** set its second value (`warnings-p`) for a style warning such as a call to an undefined function: both values are false, so in the cases I could construct the two values coincide.
  4. **Tests that touch the file system.** Chapter 16 writes temporary files under `/tmp`, compiles them, and loads the fasl. A test checks that both files are deleted afterwards, including when the body signals an error. The tests assume a Unix-like `/tmp` and SBCL.
* **Mutation testing of chapter 16.** **25 mutants** (19 of the chapter code including one deliberately wrong expectation, 6 of the solutions). First run: **1 survived**, the swap of the two return values of `compile-file-quietly`; after investigating (finding 3d) I judge it **equivalent in SBCL for every case I could construct** (the two values are equal in all of them), and I recorded the finding as a test rather than force a distinction that does not exist. One *added* test came from an observation before the run: nothing checked that the temporary files were deleted, so the mutant that leaves the source file behind would have survived; the test `test-temporary-files-are-removed` was added and kills it. Everything else was detected, **22 by a named failing check**, and **three only by weaker means**: an inverted `until` by a timeout (it loops forever), a double-evaluating `my-or` by an unhandled error, and a `my-cond` that drops test-only clauses by an unhandled error. Those three show that the tests fail, not which check failed.
* **What is and is not established in chapter 16.** (a) The expansion shapes, the behavior of the macros, and their agreement with the standard `or`, `and`, `cond` on 300 random trace-recording programs each. (b) The compile/load/execute timing is tested on real files, in SBCL; other implementations may differ in details the standard leaves open. (c) Nested backquote, reader macros, compiler macros, `&whole` inside nested lists, symbol macros, and `declare` placement are **not covered**. (d) The complexity statements are from the code and **not measured**.
* **Installment 14 (chapter 17: macros II, capture, single evaluation, and hygiene).** Environment: SBCL 2.2.9 installed from the Ubuntu package in a fresh sandbox (`apt-get update` was needed first); the existing book was extracted from the zip and its baseline (213 tests, 8,319 checks) re-run green before any change. Code and tests were first written in a scratch file (16 tests), the solutions separately (8 tests), then spliced into the book by a script that slices the tested code into the text, so the book's code blocks are the tested code.
  1. **Mistakes of mine in my own tests, found by running.** The first scratch run had two failures, both expectations of mine: in `naive-max2` *both* argument forms occur twice in the text of the expansion (I expected one), and a `prefixed-symbol` check was meaningless and would have interned a symbol into `CS`. The first solutions run had three: the captured `count` of `ex17-with-counter` receives the caller's `incf` (result 1, caller's variable still 10); naming a place twice in `toggle` leaves the vector unchanged (it does not toggle another element, as I had written); and an `eval` of a form with an unbound variable.
  2. **A better exercise found by reading my own solution.** I had intended `ex17-clamp` to be the correct macro of the set; `(max low (min x high))` evaluates `low` before `x` although `x` comes first in the call, so it is an *order* bug. The exercise now has one bug of each kind and one correct macro (`ex17-average`).
  3. **A false claim in my draft, caught on review before the build.** The draft said that the `discard-then` test was added after a mutation run showed a gap; in fact I added it from reasoning (the temporaries are bound by a parallel `let`, so only the user's *body* can expose a capture), and the mutation run later showed that the shape test also catches that mutant. The text now says so. Two forward references were also wrong (I had cited Chapter 18 for a rule that lives in Chapter 16, and Chapter 24 for hygiene); I checked them against the table of contents and corrected them.
  4. **Facts confirmed by running** (not assumed): `gensym` with an integer argument leaves `*gensym-counter*` unchanged; `make-symbol` never touches it; `gentemp` interns (and the symbol is found by `intern`); a gensym printed twice and read back becomes two symbols unless `*print-circle*` is true; an `flet` or `macrolet` of a non-`COMMON-LISP` function name changes what `doubled` calls and `(funcall (symbol-function ...))` does not; `swap-places` and `rotatef` agree on the final vector and on the evaluation trace for 200 random cases, and `my-swap` does not (`#(2 2 1)`, `i` = 2). The nested-backquote `once-only` worked on its first run and expands like the `list` version.
  5. **Housekeeping.** An empty directory literally named `{tools,code,appendices}` (left by an old shell brace-expansion typo) was removed.
* **Mutation testing of chapter 17.** **27 mutants** were run against the code *extracted from the book* (19 of the chapter, 8 of the solutions), each applying one textual change and running the whole suite. First run: **4 survived**. (a) `prefixed-symbol` without its no-home-package error: a real gap, because `intern` into `nil` also signals an error and the test accepted any error; the test now checks the message. (b) `awhen` keeping only the first body form: a real gap, because every test had a one-form body. (c) `first-occurrence-order` using `push` instead of `pushnew`: a real gap, because no test used an argument that occurs twice. (d) `aif` whose else branch rebinds `it` to `nil`: an **equivalent mutant**, since in the else branch `it` already is `nil`; it is not counted as a gap. After the three fixes every other mutant is detected by a **named failing check** (no hangs, no crashes). Two predicted gaps were closed *before* this run (the default `:skip` of `bind-once` on a variable symbol, and `eq` versus `equal` in the order check). An earlier run of 13 mutants against the scratch file also caught all of them, once a mistyped pattern for the most important mutant (a `once-only` that reuses the parameter names) was corrected.
* **What is and is not established in chapter 17.** (a) The three bugs are each kept as a macro and exposed by a counter, a trace, or a caller variable with the macro's likely name; `once-only` agrees with the function it models on values *and* traces on 200 random triples; `swap-places` agrees with `rotatef` on 200 random cases; the proof in 17.16 is by hand and was not machine-checked. (b) The hygiene checker is tested on kept buggy macros and fixed ones, and its blind spots (binders introduced by `dotimes`, `do`, `loop`, `flet`, `labels`, symbol macros; capture in the other direction; order) are pinned by tests and stated in the text; it is a check on the *given arguments*, not a proof about a macro. It understands only the small language of Chapter 14. (c) The complexity statements of 17.17 are read from the code and **not measured**. (d) Statements about libraries (Alexandria's `once-only`) are from memory and were **not tested**. (e) The two Mermaid diagrams were written by hand and **not rendered** here. (f) `gentemp` is tested only for the properties stated (interned, not `eq` to a second call, name begins with the prefix); its exact naming is implementation-specific. (g) Everything is SBCL 2.2.9 only.
* **Installment 15 (chapter 18: conditions and restarts).** Environment: SBCL 2.2.9 (Ubuntu package). Code and tests were first written in a scratch file (16 tests) and the solutions separately (8 tests), then spliced into the book by the same script as before, and the real extract-and-build pipeline was run on the result.
  1. **Two defects in my own first draft, found by running.** (a) A compile-time **WARNING**: SBCL proves that `(+ 1 (princ-to-string 2))` is a type error; the tests now use an opaque identity function for values they want to be wrong at run time only. (b) An **SBCL memory fault** (the image reported possible corruption and exited): my `:report` test printed a restart object *after* its `restart-case` had exited. A restart has the dynamic extent of its `restart-case` and SBCL may stack-allocate it, so this is undefined behavior; the test now prints it inside the extent, and the chapter states the rule (18.11) without reproducing the crash in a test.
  2. **Other mistakes of mine, caught before or during the first runs.** The "returns `NIL` when there is no such restart" checks for `use-value` and `continue` depend on the environment (a REPL or `load` may establish `continue`), so they run only when the restart is absent. The 200-trial random tests call `eval`, so they go through `safe-eval-outcome` to keep compiler notes out of the output. In the first solutions run my observer test put the `handler-case` between the observer and the signal, so the clause legitimately took control first (my design error, not a code error). Theorem 3 says a running handler's *sibling bindings* are not active either, but only the outer-handler half was tested; a test was added.
  3. **Test strength, by mutation.** 30 mutants were run on the code extracted from the book (21 in the chapter, 9 in the solutions; two of the 21 are *controls* with a deliberately wrong expectation, to show the tests are sensitive to expectations): **all 30 were caught** by a named failing check on the first sweep. A clean sweep can mean easy mutants, so four hand-picked probes followed. **Two survived**: `positive-literal` ignoring string literals, and rejecting positive floats. Tracing why showed a *non-discriminating test pattern*: a `handler-case` clause that returned the literal from the condition, while `macroexpand-1` of a literal that is **not** judged also returns the literal, so the check could not tell "signaled" from "not signaled" (the `-3` check had the same flaw and was hidden by another test). The clauses now return a marker (`(:signaled form)`), floats, ratios, negative floats and strings are tested, and the four probes are caught (1, 4, 7 and 11 failing checks). The 30-mutant sweep ran before these last test edits; only the four probes were re-run afterwards. One mutation run was lost to the tool's time limit (31 mutants in one command) and was rerun in slices.
  4. **Facts confirmed by running, not assumed (SBCL 2.2.9).** The handler search order of the model (innermost first; a `handler-bind` handler that fits runs and declines; the first fitting `handler-case` clause ends the search) agrees with the real system on **200 random handler stacks** (up to five handlers, five type choices, four signaled classes) and on 200 random restart stacks; three importer policies agree with a condition-free model on 200 random inputs; `call-with-retries` succeeds exactly when failures < attempts on 200 random pairs; `my-handler-case` (Exercise 18.6) gives the model's traces when substituted for `handler-case` in the same 200 stacks. During `compile-file`, a macro's `bad-literal` error is handled by the **compiler's own inner handler** first: `compile-file` reports failure, a caller's outer `handler-bind` is **not** run, the fasl loads, and calling the function signals an error at run time. That is tested and stated as SBCL's behavior; the standard allows either.
* **What is and is not established in chapter 18.** (a) The formal definition (18.4) and Theorems 1-3 are a model proved by reading the definition; the *agreement of the model with SBCL* is evidence by random testing, not a proof about the language. (b) The equivalence of `handler-case` with a `block`/`handler-bind` form is a semantic argument, supported by the `my-handler-case` tests, not machine-checked. (c) Not covered and not tested: the debugger and `*break-on-signals*`, `restart-bind`, `with-condition-restarts`, interactive restarts, threads, `:no-error` in `my-handler-case`, and any implementation but SBCL 2.2.9. (d) The statement that a caller could choose a compile-time policy through a special variable is a sketch, marked untested in the text. (e) The cost statements of 18.5 and 18.21 are read from the definitions and **not measured**. (f) The Mermaid diagram of 18.3 was written by hand and **not rendered** here.
* **Installment 16 (chapter 19: structures, classes, and generic functions).** Environment: SBCL 2.2.9. Code and tests were written in a scratch file first, then spliced into the book (21 chapter blocks, 8 solution blocks) and run through the real extract-and-build pipeline: 280 tests, both modes, no duplicate names, no warnings in the log.
  1. **The central technique: two executable models checked against SBCL on random class hierarchies.** The class precedence list (the algorithm of HyperSpec 4.3.5, as a 40-line function) and method ordering (standard method combination with `:around`/`:before`/primary/`:after`, and multiple dispatch with the default and the reversed `:argument-precedence-order`). The first run failed 4 checks, all my model's scope: SBCL computes the precedence list **when the class is defined**, so one inconsistent class anywhere makes the whole definition fail, even when it is not an ancestor of the class being asked about. The property was restructured to the stronger form "the definitions fail exactly when some class is inconsistent, and otherwise the lists agree", and a separate check shows that failure is in the definition (the callback does nothing).
  2. **The random generator was measured, and it was bad.** The first generator made half of its hierarchies inconsistent (40 of 80), so the method-order test effectively ran 23 trials of 40 on traces of 1-6 methods. After changing it (superclasses mostly listed in an order that cannot contradict, up to seven classes): the 80 trials of the precedence-list test have **61 consistent (34 with multiple superclasses) and 19 inconsistent**; the 40 method-order trials ran **35** with traces of 1-8 methods; and a coverage test now checks that 200 draws contain consistent, inconsistent and multiple-inheritance hierarchies (measured with the seed: 158, 42 and 122). I first wrote "about 150, 47 and 85" in a comment *labelled measured*; those were scaled guesses, and I replaced them with the measured numbers.
  3. **A claim of mine in the draft was false, found by mutation.** The draft said that a model which always takes the first ready class "disagrees with SBCL on these trials". The mutant **survived**. A model-only search showed why: the "farthest to the right" rule is *rarely decisive* (4 of 20,000 random hierarchies differ from "first ready class"), so 80 random trials never see it, and my older hand case had a tie that both rules resolve the same way. I added a hand case where it is decisive (`((0) (1 0) (2 0) (3 1 0) (4 2 0) (5 4 3 2))`, class 5, SBCL agrees with the rule: `(5 4 3 1 2 0)`, not `(5 4 3 2 1 0)`) and rewrote the text to say that random testing is weak on this rule.
  4. **Mutation testing.** 33 mutants on the extracted code (23 chapter, 10 solutions). First sweep: 1 survived (the one above) and 1 was **invalid**: my replacement dropped a parenthesis, so the file failed to load, and my script reported "crash", which I had counted as detection; the script now reports "no summary line" as INVALID and the mutant was corrected and caught. Four hand-picked probes: 3 caught; 1 survived (a model that takes the rightmost placed class's first superclass even when it is not ready). A search found it differs on 3 of 30,000 random hierarchies, so a second decisive hand case was added (`((0) (1 0) (2 0) (3 0) (4 3 1 0) (5 4 2) (6 4 3 2))`: the class farthest to the right has no ready superclass, so the search goes to the one before it); that mutant then *hung* (an infinite loop), because it re-placed a placed class, so an invariant was added to the model ("the chosen class is one of the candidates"), and the mutant now fails by a named error. After all test edits, mutants 0-12 (precedence list, method order, dispatch) were re-run and all are caught; mutants 13-32 were run before the last edits, which did not touch the code they exercise, and were not re-run. Three gaps were predicted by reading before the sweep and closed with tests (the fee threshold at 999 and 1000; `value=` with strings, where `eq` and `equalp` differ; the package in which accessors are interned).
  5. **Other mistakes of mine.** `safe-eval-outcome` returns `(:value v)`, not `(:value (v))` (I assumed the Chapter 17 shape). A shallow-copy test mutated a list after `push` had replaced the slot, which proved nothing; it now shows both cases in the right order.
  6. **Facts confirmed by running (SBCL 2.2.9).** The precedence list is computed at `defclass`; a `defmethod` on `initialize-instance` without `&key` is rejected at definition; the form in an `eql` specializer is evaluated; `defstruct` checks slot types at construction at default safety (the standard does not require it); accessors of classes are generic functions and those of structures are not; class redefinition updates existing instances at their next use, and `change-class` keeps same-named slots; an `:around` method that does not call the next method stops everything, while a primary method that stops still lets the `:after` methods run (Exercise 19.8, tested against SBCL on 40 random tables).
* **What is and is not established in chapter 19.** (a) Theorems 1-2 (existence of the list; the tie-break always has an answer) are proved by hand; the second is *tested* only by making the model's fallback an error that never fires. (b) Agreement of the models with SBCL is evidence by random and hand-built testing, not a proof about the language, and on the tie-break rule the random part is weak (item 3). (c) `class-precedence-names` and `applicable-method-descriptions` use the Metaobject Protocol of SBCL (`sb-mop`), which is not ANSI; both are marked SBCL-specific and behind `#+sbcl`; `closer-mop` was not used. (d) Not covered: the rest of the MOP, long-form `define-method-combination`, `:argument-precedence-order` with more than two arguments, `eql` specializers in the random model, slot `:type` in classes, `make-load-form`, class redefinition that discards slots, threads, other implementations. (e) The cost statements (19.5, 19.18, 19.20) are read from the definitions and **not measured**, and nothing compares the speed of structures and classes. (f) The two Mermaid diagrams were written by hand and **not rendered** here.
* **Installment 17 (chapter 20: streams and input/output).** Environment: SBCL 2.2.9. Code and tests were written in a scratch file first (9 tests) and the solutions separately (8 tests), then spliced into the book (16 chapter blocks, 8 solution blocks) and run through the real extract-and-build pipeline.
  1. **Facts probed before they were written down (SBCL 2.2.9).** With `with-open-file` (and `close :abort t`), a failed body leaves *no file* for a new file, **no file at all for an aborted `:supersede`** (the old contents are gone; I checked that no backup file is left in the directory), and the old contents for an aborted `:append`. A plain `close` keeps what was written (`"new"`, `"new"`, `"oldnew"`). `file-length` of a UTF-8 file counts bytes. `*print-readably*` makes SBCL refuse a function, a stream or a package, but **not** a hash table, which I had assumed it would. A concatenated stream reads a line across the boundary of its components. These are tested and stated as SBCL's behavior; the standard does not say that an aborted `:supersede` restores the old file.
  2. **Mistakes of mine in the first drafts, found by running.** A misplaced parenthesis closed a `for-all` after its bindings (so `check` received two forms). A test of `call-with-open-file` with `:if-does-not-exist nil` used a file that *did* exist. **A Lisp string has no `\u` escape**: my first UTF-8 test wrote `"h\u00e9llo"`, which is the characters `hu00e9llo`, and failed; the tests now build non-ASCII text with `code-char`, so they do not depend on the encoding of the source file either. A solution test of mine also interned a symbol into `CS` permanently; it now uses a scratch package.
  3. **Generators were measured.** `random-text` (200 draws): 23 empty, 69 ending in a newline, 37 with no newline, 44 with a blank line, 14 made only of newlines; `random-datum` (300 draws): 52 vectors, 36 small integers, 32 single floats, 29 strings, 27 lists, 22 bignums, 22 characters, 20 doubles, 20 ratios, 18 dotted pairs, 16 symbols, 6 `nil`. The tests check these coverages themselves.
  4. **The harness was hardened because of a mutant.** Mutating `call-with-open-file` so that it always aborts made an error escape a test body *outside any `check`*; the runner had no handler, so the process died with a backtrace and no later test ran. A different mutant made the model's loop allocate without end. This closes the item open since Chapter 18: `run-one-test` now reports an escaped error as `ERROR escaped from TEST` and a time-out as `TIMEOUT in TEST`, counts each as a failure, and goes on; the limit (`*test-time-limit*`, default 120 seconds, SBCL only, via `sb-ext:with-timeout`) is checked by a self-test that interrupts a real infinite loop. The mutation runner sets the limit to 5 seconds, after checking that the unmutated suite passes under it. **One failure mode remains un-nameable:** an infinite loop that exhausts the heap kills the process before any timer can act (mutant 2 below).
  5. **Mutation testing.** 28 mutants on the extracted code (21 in the chapter, one of them a deliberate wrong-expectation control, and 7 in the solutions): **26 caught by a named failing check, 1 caught by a crash (heap exhaustion), 1 survived as an equivalent mutant** (`equal` instead of `eql` on numbers in `same-datum-p`: in Common Lisp `equal` compares numbers with `eql`). Seven hand-picked probes at suspected gaps: 2 caught at once (a `call-with-open-file` that does not call its function when there is no file; a `read-bytes` that returns a general vector), and **2 survived**: a datum generator that never nests lists, and one that never nests vectors and pairs. The cause was my coverage check, which pooled all kinds of container into one count, so one kind could stop nesting and another would satisfy it. It now counts per kind (15 of 27 lists, 24 of 52 vectors, 7 of 18 dotted pairs, measured), and three separate nesting probes are all caught. Gaps predicted by reading and closed before the sweep: rewriting a file with `write-bytes` (a mutant that appends survived the first tests), the comparator `same-datum-p` itself (it had no tests of its own), the special characters in generated strings, and the deletion of temporary files. The sweep ran before the last two additions (the type of the result of `read-bytes`, and the per-kind nesting); only the probes were rerun after them.
  6. **Not covered, stated plainly.** The cleanup of `write-file-atomically` after a failed *rename* is not exercised, because a writer that fails aborts the temporary file and leaves nothing to delete; a mutant that removes that branch would survive, and it is an uncovered path, not an equivalent mutant. Also: `:io` and `:overwrite`, other external formats, line terminators other than newline (a carriage return is kept in the line, tested), the durability of writes (`finish-output` does not mean the data reached the disk), terminal streams, Gray streams, threads, pathnames beyond what the tests use, and any implementation but SBCL 2.2.9. UIOP is mentioned and was not used. The proof of Theorem 1 and Proposition 2 is by hand; the statement about `read` and `prin1` is a description of what the tests check, not a theorem. The two Mermaid diagrams were written by hand and **not rendered** here. Cost statements (20.5, 20.17) are read from the definitions and **not measured**.
* **Not verified:** behavior on other Common Lisp implementations (claims rest on the ANSI standard); performance (no benchmarks yet); all text outside `[tested]` blocks (pseudocode, mathematical proofs). The proofs are written by hand and were not machine-checked; where tests accompany a proof they provide evidence, not certainty.

---

*End of installment 17. Next: Chapter 21 (testing, debugging, and profiling).*
