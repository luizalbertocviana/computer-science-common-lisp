# Progress

Status key: **verified** = code extracted and all tests pass in both `load` and `compile-file` modes (SBCL 2.2.9.debian); **drafted** = text written, not yet verified; **planned**.

## Phase status

| Phase | Status |
|---|---|
| 1 Architecture (TOC, dependencies, conventions, repository, tooling) | **done** |
| 2 Foundations | **Part I complete (10 of 10 chapters)**; Part II (Common Lisp as a language workbench) in progress: Chapters 11-15 of 11-26 done |
| 3 Core computer science | planned |
| 4 Advanced computer science | planned |
| 5 Integration | planned |
| 6 Final review | planned |

## Chapters

| Ch | Title | Text | Code | Tests | Exercises + solutions |
|---|---|---|---|---|---|
| 1 | What Is Computer Science? | done | verified | 3 test functions | 6 exercises; 1.4 tested |
| 2 | Propositional Logic | done | verified | exhaustive over 2,928 + 88 formulas | 7 exercises; 2.3 tested |
| 3 | Induction, Recursion, Recurrences | done | verified | property tests, reproducible seed | 7 exercises; 3.1, 3.7 tested |
| 4 | Predicate Logic and Quantifiers | done | verified | all models of sizes 0-3; unifier vs brute-force oracle | 7 exercises; 4.1, 4.2, 4.4 tested |
| 5 | Sets, Relations, Functions | done | verified | all 512 relations on 3 points; Bell, poset, surjection counts | 7 exercises; 5.2-5.7 tested |
| 6 | Proof Techniques | done | verified | proof checker: 12 valid proofs, 30+ targeted rejections, 4,800 mutants, 24/24 `need` weakenings detected | 8 exercises; 6.2-6.6 tested |
| 7 | Number Theory | done | verified | exhaustive over small moduli; `for-all` on big integers; 18 mutants + 5 solution mutants detected | 8 exercises; 7.1-7.8 tested |
| 8 | Combinatorics | done | verified | counts vs closed forms; Catalan family cross-validated; 26 mutants detected | 8 exercises; 8.1-8.8 tested |
| 9 | Probability and Statistics | done | verified | exact enumeration vs closed forms; 200 random spaces; Chebyshev-derived simulation tolerances; 26 mutants detected | 8 exercises; 9.1-9.8 tested |
| 10 | Information Theory | done | verified | identities on random distributions; Huffman optimality vs exhaustive search; Hamming exhaustive (128 + 336 cases); 27 mutants detected | 8 exercises; 10.1-10.8 tested |
| 11 | S-Expressions and the Reader | done | verified | print/read round trip on 300 random S-expressions (with and without pretty printing); our parser vs the real reader on 23 inputs + 600 random; untrusted reader against five attack classes; 26 mutants of the chapter code + 7 of the solutions detected | 8 exercises; 11.1-11.8 tested |
| 12 | Evaluation, the REPL, Symbols and Packages | done | verified | evaluator vs real `eval` on 400 random forms (356 values, 44 errors); REPL vs SBCL's own REPL on a 14-form script; package operations in scratch packages (verified not to leak); 7 properties x 400 random hostile names (intern idempotence, `find-symbol` agreement, print/read identity in 3 package situations); 38 mutants run, all non-equivalent ones detected | 8 exercises; 12.1-12.8 tested |
| 13 | Lists and Cons Cells | done | verified | Floyd (mu, lambda) vs brute-force oracle on 500 random shapes; sharing and destructive operations shown with `eq`; model properties for append/remove/reverse/sort (stability); 16-byte cons measured; 27 mutants run, all non-equivalent ones detected | 8 exercises; 13.1-13.8 tested |
| 14 | Bindings, Scope, and Closures | done | verified | lexical vs dynamic scope on twin programs; closures sharing/not sharing bindings; SBCL loop-variable behavior recorded and portable fix tested; `free-variables` and `alpha-rename` with 400-form meaning-preservation property; `clo-eval` (closures + mutable cells) vs real `eval` on 300 random forms; 30 mutants, all detected after two test additions | 8 exercises; 14.1-14.8 tested |
| 15 | Functions and Higher-Order Programming | done | verified | every lambda-list rule on hand-computed calls and program-errors; multiple-value losses tested at each construct; map/filter/reduce vs loop models and two fold models on 400 random lists; composition and currying laws on random functions; exact memoization call counts (21891, 21, 81); promises and streams by counting evaluations; 24 mutants, none survived | 8 exercises; 15.1-15.8 tested |

## Quality log

* Mutation check performed: deliberately breaking `nnf`, `fib-pair`, and a derivative rule makes tests fail. This exposed one gap (no constants in the exhaustive formula universe), now fixed.
* Chapter 4-5 build: `compile-file` mode caught a real bug that `load` mode hid (`quantifier-variables` used by a macro at expansion time but missing `eval-when`). Fixed and recorded.
* Chapter 4: a test claimed a *specific* countermodel would be found first; it was too specific (several qualify). Rewritten to check the defining properties.
* Mutation checks for chapters 4-5 (removing the occurs check, turning `exists` into `forall`, breaking the closure join, making injectivity always true): all caught.
* Chapter 6: *testing the tests.* Weakening the proof checker showed that a soundness fuzz over claims misses wrong-citation bugs; fixed with one rejection test per side condition, verified by neutralizing each of 24 `need` calls (all detected).
* Chapter 7: re-reading the draft before building caught four defects, including a **real bug in Chapter 3's generator** (integers capped at 2^31); fixed with a regression test confirmed to fail on the old code. 18 mutants of the chapter's code, all detected (one by hang/timeout).
* Chapter 8: first build passed; 20 chapter mutants and 6 solution mutants all detected (one only as a crash). Independent cross-validations: triangulations vs brute-force non-crossing sets; partitions vs Chapter 5's relations as sets.
* Chapter 9: first build passed; 21 chapter mutants and 5 solution mutants all detected by named failing tests. Measured (not assumed) that the naive variance formula returns -128.0 on the demonstration data.
* Chapter 10: the first build of a chapter that *failed*: a parenthesis error, a genuine boundary case of the source-coding bound (one-symbol alphabet; text corrected), and a test defect (nested `minimize` over an empty loop). After fixes: 21 chapter mutants and 6 solution mutants all detected.
* Chapter 11: the first build had 12 failing checks (package trap in the test runner, two SBCL behaviors I had assumed, and a test the compiler deleted); the harness now runs each test in package CS. **A false claim in the chapter was found** (the untrusted reader leaked keywords and package-qualified symbols, and allowed allocation by `#n(`), confirmed by running it, and fixed with a restricted readtable. 26 chapter mutants and 7 solution mutants detected after strengthening three tests.
* Chapter 12: the scratch-file approach (develop code and tests first, then splice into the book) found five facts about SBCL I had wrong (see the Verification Record, installment 9). A generator for the random-form comparison was 44% errors and had to be rebalanced; a mutation run showed four real test gaps (symbol macros, function-cell independence, package-sensitive printing, an untested generator), all fixed. Two equivalent mutants identified and explained.
* Chapter 13: `compile-file` mode caught a test that load mode passed (identical string literals merged into one object). A mutation run found a generator that did not exercise cycles with a tail and a delete/remove distinction the solution test could not see; both fixed. Four mutants were caught only by timeouts; a later hardening pass could give the harness a per-test time limit so such hangs become named failures.
* Chapter 14: all 30 mutants were caught by named failing checks (no timeouts); the two survivors of the first run were real gaps (no `setq` in the random generator, and a missing-arity check masked by an unrelated error). A reminder for later chapters: when a property test uses a generator, list what the generator cannot produce, and test that by hand.
* Chapter 15: three SBCL behaviors contradicted my expectations (memoize returns one value even on the first call; global-function memoization reaches self-calls; a `mapcan` experiment hung). Two mutants were caught only by a timeout or a crash; a per-test time limit in the harness would turn those into named failures. The compile-mode build again found something load mode did not (a self-referential `defparameter`).
* Not yet done: chapter-level cross-reference check; EXERCISE_INDEX generation; appendices.

## Next exact task

Write **Chapter 16: Macros I: Expansion and Backquote.** Plan: a macro as a function from forms to forms run at compile time; `defmacro`, `macroexpand-1`, `macroexpand`, `macro-function`, and the difference between macro functions, special operators, and functions (reusing Chapter 12's `form-kind`); **backquote** (`,` and `,@`) as a template, with the standard's guarantee that a backquoted form is *equal to* some `list`/`append` construction and no more; the shapes of expansions tested with `equal` (and with a modulo-gensym comparison, to be written in this chapter, because the gensym-comparing helper of the reference book is not yet in the project); `&body`, `&whole`, destructuring lambda lists, and `&environment` (and what `macrolet` and `symbol-macrolet` change); **the compile-time/run-time/load-time distinction** shown with `eval-when` in a *file compiled by `compile-file`* (the build already runs both modes: write a test that compiles a temporary file, loads the fasl, and checks what happened at which time; the temporary file approach was used in Chapter 12's `load` test); the idea that a macro cannot see run-time values, only forms (`constantp`); recursion in expansions (`my-or`, `my-cond`) and its termination argument; common first macros (`when`, `unless`, `while`, `until`, `my-swap` with its *wrong* version kept and tested to fail). The verdict for every macro must apply the book's test (could a function do it?). Mutation-test the macros: the expansion-shape tests and the behavior tests should each kill different mutants. Then Chapter 17 (capture, single evaluation, `once-only`).
