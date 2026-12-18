#!/bin/sh
# Extract code from the book and run all tests in both modes.
set -e
cd "$(dirname "$0")/.."
sbcl --noinform --non-interactive --load tools/extract.lisp \
  --eval '(multiple-value-bind (n files) (extract-book (list "BOOK.md" "SOLUTIONS.md") #p"code/") (format t "blocks: ~D, files: ~D~%" n (length files)))'
sbcl --script tools/run.lisp load
sbcl --script tools/run.lisp compile
sbcl --script tools/check-duplicates.lisp
sbcl --script tools/generate-asd.lisp
sbcl --script tools/asdf-test.lisp
