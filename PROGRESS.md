# Progress

Status key: **verified** = code extracted and all tests pass in both `load` and `compile-file` modes (SBCL 2.2.9.debian); **drafted** = text written, not yet verified; **planned**.

## Phase status

| Phase | Status |
|---|---|
| 1 Architecture (TOC, dependencies, conventions, repository, tooling) | **done** |
| 2 Foundations | **Part I complete (10 of 10 chapters)**; Part II (Common Lisp as a language workbench) in progress: Chapter 11 of 11-26 done |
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
* Not yet done: chapter-level cross-reference check; EXERCISE_INDEX generation; appendices.

## Next exact task

Write **Chapter 12: Evaluation, the REPL, Symbols and Packages.** Plan: the evaluation rules (self-evaluating objects, variables, `quote`, special forms, function calls, macro forms) as a *specification*, with `eval` examples; **a REPL written in about fifteen lines** (read, eval, print, with the history variables `*`, `**`, `***`, `+` and `/` made explicit and tested against a scripted session); symbols as objects with a name, home package, value cell, function cell, and property list (the Lisp-2 namespace split, tested); **packages**: `intern`, `find-symbol` and its second value (`:internal`, `:external`, `:inherited`), `import`, `export`, `shadow`, `use-package`, name conflicts, with every behavior *demonstrated* in a scratch package and the standard package-lock behavior of SBCL flagged as implementation-specific; **property tests** on random names (interning is idempotent; `find-symbol` agrees with `intern`; printing a symbol and reading it back finds the same symbol, building on Chapter 11). Macro candidate: a `define-package` wrapper that verifies at macroexpansion time that every exported name is defined after load, or a `with-scratch-package` scope macro that mirrors `with-untrusted-reader`; the Verdict must say honestly whether either earns its keep. Then Chapter 13 (lists and cons cells).
