# The Complete Computer Science Book in Common Lisp

A university-level computer science textbook that uses Common Lisp, and especially its **functions, closures, and macros**, as the vehicle for understanding computation: how algorithms are designed, how computation is modeled, how languages and systems are built.

* **Book:** [BOOK.md](BOOK.md) (source of truth)
* **Plan:** [TABLE_OF_CONTENTS.md](TABLE_OF_CONTENTS.md), with the rationale for every change from the original outline
* **Progress:** [PROGRESS.md](PROGRESS.md) (Part I, chapters 1-10, is complete and verified; Part II: chapters 11-26 done, capstone open)
* **Solutions:** [SOLUTIONS.md](SOLUTIONS.md) · **Glossary:** [GLOSSARY.md](GLOSSARY.md) · **References:** [REFERENCES.md](REFERENCES.md)

## Reproduce

Requires SBCL (developed and verified on SBCL 2.2.9.debian). No libraries.

```text
$ sh tools/build.sh
```

This (1) extracts every `;;; [tested path]` block from `BOOK.md` and `SOLUTIONS.md` into `code/path`, recording load order in `code/MANIFEST.sexp`; (2) loads the source and runs all tests; (3) runs `compile-file` on each file, loads the fasls, and runs all tests again. The second mode catches missing `eval-when` forms, which the REPL hides.

## Layout

```text
computer-science-common-lisp/
├── BOOK.md  TABLE_OF_CONTENTS.md  PROGRESS.md  SOLUTIONS.md
├── GLOSSARY.md  REFERENCES.md  README.md
├── tools/   extract.lisp  run.lisp  build.sh
└── code/    GENERATED from the book: foundations/ solutions/ (more per part later)
             MANIFEST.sexp
```

`code/` can be deleted and regenerated at any time. Edit the book, never the extracted files.

## Conventions

* One package, `CS`, so later chapters reuse earlier definitions.
* Names that would collide with `COMMON-LISP` symbols are never defined, and no name is defined in two different code files: `tools/build.sh` runs `tools/check-duplicates.lisp`, which fails otherwise.
* Helpers used by macros at expansion time are wrapped in `eval-when`.
* Every chapter has a **Macro Verdict** table.
* Verification claims are made only for code that was run; see the Verification Record at the end of `BOOK.md`.
