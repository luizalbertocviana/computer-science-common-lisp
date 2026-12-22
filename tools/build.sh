#!/bin/sh
# Extract code from the book, run all tests in all modes, then test the kit library in a fresh image.
set -e
cd "$(dirname "$0")/.."
sbcl --noinform --non-interactive --load tools/extract.lisp \
  --eval '(multiple-value-bind (n files) (extract-book (list "BOOK.md" "SOLUTIONS.md") #p"code/") (format t "blocks: ~D, files: ~D~%" n (length files)))'
sbcl --script tools/run.lisp load
sbcl --script tools/run.lisp compile
sbcl --script tools/check-duplicates.lisp
sbcl --script tools/generate-asd.lisp
sbcl --script tools/asdf-test.lisp
sbcl --script tools/kit-test.lisp asdf
sbcl --script tools/kit-test.lisp source
