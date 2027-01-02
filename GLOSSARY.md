# Glossary (grows with each chapter)

**Assignment.** A mapping from propositional variables to truth values (Ch. 2).
**Backquote.** Reader syntax for code templates; `,x` inserts a value, `,@xs` splices a list (Preface).
**Closure.** A function together with the environment (the bindings) in which it was created; the bindings are shared, not copied (Ch. 14).
**Compile time.** The phase in which macros expand and `compile-file` processes forms: it evaluates macro bodies and `eval-when (:compile-toplevel)` forms (Ch. 16).
**Environment (evaluation).** A mapping from variables to values (Ch. 1).
**`eval-when`.** Special operator controlling whether code runs at compile time, load time, or both (Ch. 1, 24).
**Exhaustive testing.** Checking a property for every element of a finite universe; a proof for that universe (Ch. 2).
**Functional completeness.** A set of connectives is functionally complete if every truth function is expressible with it (Ch. 2).
**Gensym.** A fresh uninterned symbol, used for macro temporaries that cannot be captured.
**Induction.** Proof principle for naturals; *structural induction* for inductively defined data (Ch. 3).
**Macro.** A function from code to code, run at compile time.
**Negation normal form (NNF).** A formula using only and/or, with negation applied only to variables (Ch. 2).
**Property-based testing.** Testing a statement "for all inputs" on randomly generated inputs (Ch. 3).
**Recurrence.** An equation defining a sequence in terms of earlier terms (Ch. 3).
**Structural recursion.** A recursion whose cases mirror the constructors of its input (Ch. 1).
**Tautology.** A formula true under every assignment (Ch. 2).
**Bell number.** The number of partitions of an n-set, equivalently of equivalence relations on it: 1, 2, 5, 15, 52, ... (Ch. 5).
**Bound / free variable.** A variable occurrence inside / outside a quantifier for that variable (Ch. 4).
**Equivalence relation.** A reflexive, symmetric, transitive relation; it partitions its domain into classes (Ch. 5).
**Injective, surjective, bijective.** One-to-one, onto, both (Ch. 5).
**Model.** A domain together with an interpretation of every predicate as a set of tuples (Ch. 4).
**Occurs check.** The unification test that a variable does not occur in the term it would be bound to (Ch. 4).
**Partial order.** A reflexive, antisymmetric, transitive relation (Ch. 5).
**Pigeonhole principle.** There is no injection from a larger finite set into a smaller one (Ch. 5).
**Sentence.** A formula with no free variables (Ch. 4).
**Transitive closure.** The smallest transitive relation containing a given relation (Ch. 5).
**Unification.** Finding a substitution that makes two terms identical (Ch. 4).
**Validity / satisfiability.** True in every model / in some model (Ch. 4).
**Contrapositive.** The implication not-Q implies not-P, equivalent to P implies Q (Ch. 6).
**Converse.** The implication Q implies P; independent of P implies Q (Ch. 6).
**Derived rule.** A rule defined as a function expanding into primitive rules, so the trusted core does not grow (Ch. 6).
**Discharge.** Removing an assumption from a line's dependencies, as `implies-intro` does (Ch. 6).
**Invariant.** A quantity or property preserved by every step; proves impossibility or correctness (Ch. 6).
**Natural deduction.** A proof system whose rules introduce and eliminate each connective (Ch. 6).
**Proof by exhaustion.** Checking every case of a finite universe; a proof only if the cases cover everything (Ch. 6).
**Sequent.** A claim Gamma entails phi, with assumptions on the left (Ch. 6).
**Soundness / completeness.** Provable implies true / true implies provable (Ch. 6).
**Bezout's identity.** For integers a and b there are x and y with ax + by = gcd(a, b) (Ch. 7).
**Carmichael number.** A composite n with a^(n-1) = 1 (mod n) for every a coprime to n; fools the Fermat test (Ch. 7).
**Chinese remainder theorem.** For pairwise coprime moduli, residues mod each uniquely determine a residue mod the product (Ch. 7).
**Congruence.** a = b (mod m) means m divides a - b (Ch. 7).
**Euler's totient.** phi(m): the number of a in 1..m coprime to m (Ch. 7).
**Loop invariant.** A statement about a loop's variables that is true before the loop and after every iteration (Ch. 7).
**Miller-Rabin test.** A primality test based on square roots of 1 modulo a prime; deterministic below a stated bound for a fixed base set (Ch. 7).
**Strong pseudoprime.** A composite that passes the Miller-Rabin round for a given base (Ch. 7).
**Variant.** A non-negative integer measure that strictly decreases each iteration; proves termination (Ch. 7).
**Witness.** A base that proves a number composite (Ch. 7).
**Bijection.** A one-to-one correspondence between two sets; proves they have equal size (Ch. 8).
**Binomial coefficient.** C(n, k), the number of k-element subsets of an n-element set (Ch. 8).
**Catalan number.** C(2n, n)/(n+1); counts Dyck words, binary trees with n nodes, and triangulations of an (n+2)-gon (Ch. 8).
**Derangement.** A permutation with no fixed point (Ch. 8).
**Double counting.** Proving an identity by counting one set in two ways (Ch. 8).
**Dyck word.** A balanced string of parentheses (Ch. 8).
**Inclusion-exclusion.** A formula for the size of a union (or of the complement of a union) as an alternating sum over intersections (Ch. 8).
**Stars and bars.** The count C(n+k-1, k-1) of non-negative integer solutions of x1+...+xk = n (Ch. 8).
**Stirling number of the second kind.** S(n, k): partitions of an n-set into k nonempty blocks (Ch. 8).
**Base-rate fallacy.** Ignoring the prior probability when interpreting evidence; a 99%-accurate test can still mean a positive result is mostly wrong (Ch. 9).
**Bayes' rule.** P(H | E) = P(E | H) P(H) / P(E) (Ch. 9).
**Catastrophic cancellation.** Loss of nearly all significant digits when subtracting two nearly equal floating-point numbers (Ch. 9).
**Chebyshev's inequality.** P(|X - mu| >= k) <= Var X / k^2 (Ch. 9).
**Conditional probability.** P(A | B) = P(A and B) / P(B) (Ch. 9).
**Expectation.** The weighted average E[X] = sum of P(w) X(w) (Ch. 9).
**Independence.** P(A and B) = P(A) P(B); pairwise independence does not imply mutual independence (Ch. 9).
**Linearity of expectation.** E[aX + bY] = aE[X] + bE[Y], with no independence needed (Ch. 9).
**Markov's inequality.** For X >= 0, P(X >= a) <= E[X] / a (Ch. 9).
**Probability space.** A set of outcomes with non-negative weights summing to 1 (Ch. 9).
**Random variable.** A number attached to each outcome (Ch. 9).
**Welford's algorithm.** A stable one-pass update of the running mean and sum of squared deviations (Ch. 9).
**Channel capacity.** The maximum over input distributions of the mutual information between a channel's input and output; for a binary symmetric channel with crossover p it is 1 - H2(p) (Ch. 10).
**Cross-entropy.** H(p, q) = -sum p log q = H(p) + D(p || q) (Ch. 10).
**Entropy.** The average surprise -sum p log2 p of a distribution, in bits; the lower bound on average code length (Ch. 10).
**Hamming code.** An error-correcting code in which the syndrome (XOR of the positions holding a 1) names a single flipped bit (Ch. 10).
**Huffman code.** An optimal prefix code built by repeatedly merging the two least probable trees (Ch. 10).
**KL divergence.** D(p || q) = sum p log2 (p/q); non-negative, zero only for p = q, and not symmetric (Ch. 10).
**Kraft's inequality.** A prefix code with lengths l1..ln exists iff the sum of 2^(-li) is at most 1 (Ch. 10).
**Mutual information.** I(X; Y) = H(X) + H(Y) - H(X, Y): how much one variable says about the other (Ch. 10).
**Perfect code.** A code whose decoding spheres tile the whole space, like Hamming(7,4): 16 codewords times 8 words within distance 1 equals 128 (Ch. 10).
**Prefix code.** A code in which no codeword is a prefix of another, so decoding is instantaneous (Ch. 10).
**Syndrome.** The value that reveals which bit of a Hamming codeword was flipped (Ch. 10).
**Dotted pair.** A cons whose cdr is not a list, written (a . b) (Ch. 11).
**Print/read round trip.** The property that reading what prin1 printed gives back an equivalent object, true only when printer and reader settings match (Ch. 11).
**Printer.** The function that turns objects into text (print, prin1, princ); prin1 is meant to be readable (Ch. 11).
**Reader.** The function that turns text into objects; part of the language, so powerful and dangerous on untrusted input (Ch. 11).
**Reader macro.** A function the reader calls when it meets a particular character; runs at read time, before any macro expansion (Ch. 11).
**Readtable.** The table mapping characters to reader behavior; copy it before changing it (Ch. 11).
**S-expression.** An atom or a pair of S-expressions; lists are chains of pairs ending in nil (Ch. 11).
**Terminating macro character.** A macro character that ends a token even in the middle of one; used to forbid package markers (Ch. 11).
**with-standard-io-syntax.** A macro that binds every printer and reader variable to its standard value (Ch. 11).
**Accessible (symbol).** A symbol that a package can name without a qualifier: present in it (internal or external) or inherited from a used package (Ch. 12).
**Environment.** The set of bindings visible to a form; `eval` uses the null lexical environment, so it sees only global and special bindings (Ch. 12). In an evaluator, a map from names to cells, extended by `let` and by function application (Ch. 14).
**Home package.** The package a symbol was first interned in; `import` does not change it (Ch. 12).
**Intern.** To find a symbol of a given name in a package, creating it if absent; the reader does this for every new name (Ch. 12).
**Name conflict.** The error of making two different symbols with the same name accessible in one package (Ch. 12).
**Shadowing symbol.** A symbol a package declares as its own, so that an inherited symbol of the same name does not conflict (Ch. 12).
**Special operator.** One of 25 primitive forms with their own evaluation rule (`if`, `let`, `quote`, ...); every other form is a macro or function call (Ch. 12).
**Symbol macro.** A symbol that, evaluated as a variable, expands into another form; `symbol-macrolet` defines one lexically and `define-symbol-macro` globally (Ch. 12, 23).
**Uninterned symbol.** A symbol with no home package, made by `make-symbol` or `gensym`; prints as `#:name` (Ch. 12).
**Circular list.** A list whose cdr chain returns to an earlier cell, so it never reaches `nil`; `equal`, `length`, and printing do not terminate on it (Ch. 13).
**Destructive operation.** An operation allowed to reuse or modify the cells of its arguments (`nconc`, `nreverse`, `delete`, `sort`); only its returned value may be relied on (Ch. 13).
**Dotted list.** A chain of cells ending in an atom other than `nil`, such as `(1 2 . 3)` (Ch. 13).
**Floyd's algorithm.** Cycle detection with a pointer moving one step and one moving two, in constant space; it also yields where the cycle starts and its length (Ch. 13).
**Persistent update.** An update that builds a new structure sharing the unchanged part with the old, leaving the old valid (Ch. 13).
**Proper list.** A chain of cells ending in `nil` (Ch. 13).
**Structure sharing.** Two structures containing the very same cell (`eq`); safe as long as no one mutates it (Ch. 13).
**Alpha-equivalence.** Two forms that differ only in the names of their bound variables; they have the same meaning (Ch. 14).
**Binding.** An association between a name and a cell holding a value, visible in some scope (Ch. 14).
**Capture (of a variable).** A binder accidentally giving a new meaning to a free variable of an inserted expression (Ch. 14).
**Dynamic extent.** The period during which a form is running; a special binding exists for exactly that period (Ch. 14).
**Free variable.** A variable that a form refers to but does not itself bind (Ch. 14).
**Indefinite extent.** A lexical binding lives as long as anything refers to it, which is what lets closures outlive their creator (Ch. 14).
**Lexical scope.** A variable means what it meant where it was written (Ch. 14).
**Special variable.** A variable proclaimed dynamic by `defvar`, `defparameter`, or a `special` declaration (Ch. 14).
**Call by need.** Lazy evaluation: an argument is evaluated when first used, and the value is remembered (Ch. 15).
**Curry / partial application.** Fixing some arguments of a function to obtain a function of the rest (Ch. 15).
**Fold.** Combining the elements of a sequence with a binary function, from the left or from the right; `reduce` (Ch. 15).
**Lambda list.** The parameter list of a function: required, `&optional`, `&rest`, `&key`, `&aux` (Ch. 15).
**Memoization.** Caching a pure function's results by argument (Ch. 15).
**Multiple values.** The several results a form can return; dropped by any construct that expects one (Ch. 15).
**Open recursion.** Writing a recursive function so that it receives the function to recurse through, which lets a wrapper such as a cache intercept every recursive call (Ch. 15).
**Promise.** A thunk with a cell: a delayed computation evaluated at most once (Ch. 15).
**Supplied-p variable.** A variable that says whether an optional or keyword argument was passed (Ch. 15).
**Tail call.** A call whose result the caller returns unchanged; the standard does not require it to use no stack (Ch. 15).
**Trampoline.** A loop that runs thunks returned by functions, so deep recursion needs no stack (Ch. 15).
**Backquote (quasiquote).** A template in which `,x` inserts a value and `,@x` splices the elements of a list (Ch. 16).
**Expansion.** The form a macro function returns, which replaces the macro call (Ch. 16).
**Load time.** The phase in which the top-level forms of a fasl or source file run as it is loaded (Ch. 16).
**Macro function.** The function of a form and an environment that implements a macro (Ch. 16).
**Macroexpansion time.** When a macro function runs: during compilation, before the program runs (Ch. 16).
**Anaphoric macro.** A macro that deliberately binds a conventional name, usually `it`, to the value of a subform; the capture is its interface (Ch. 17).
**Capture (variable capture).** A binding introduced by a macro hides a variable of the caller, or a local function of the caller replaces a function the expansion calls (Ch. 17).
**Hygiene.** The property that names introduced by a macro cannot capture the caller's names and vice versa; Common Lisp macros are not hygienic by default, and gensyms and `once-only` provide it by hand (Ch. 17).
**Multiple evaluation.** An argument form that occurs more than once in an expansion and is therefore evaluated more than once (Ch. 17).
**`once-only`.** A macro-writing macro that binds each argument form to a fresh variable with one `let`, so the form is evaluated once, in the order of the call (Ch. 17).
**Place.** A form that denotes a storage location and can be the target of `setf`, such as `(aref v i)` or `(gethash k table)` (Ch. 17, 23).
**Setf expansion.** The five values returned by `get-setf-expansion` (temporaries, their value forms, store variables, a writer form, a reader form) that let a macro evaluate a place's subforms once (Ch. 17, 23).
**Condition.** An object that represents a situation a program may need to respond to (an error, a warning, or any other event); it is an instance of a class defined with `define-condition` (Ch. 18).
**Handler.** A function that is called when a condition of a given type is signaled; it may decline by returning, or transfer control (Ch. 18).
**Restart.** A named, dynamically scoped way of continuing, established by `restart-case` and invoked by name; its name is a symbol, and the object is valid only in its dynamic extent (Ch. 18).
**Mechanism and policy.** Low-level code that knows how to recover offers restarts (mechanism); high-level code that knows which recovery is right chooses among them with handlers (policy) (Ch. 18).
**Declining.** A handler declines a condition by returning; the search for a handler then continues outward (Ch. 18).
**Class precedence list.** The ordering of a class and all its superclasses, from most to least specific, used to order methods; a class precedes its superclasses, which keep the order in which they were written (Ch. 19).
**Generic function.** A function whose behavior is chosen at call time from all of its arguments, by selecting and ordering methods (Ch. 19).
**Method.** One piece of the behavior of a generic function, with specializers (classes or `eql` objects) for the required parameters and an optional qualifier such as `:before` (Ch. 19).
**Method combination.** The rule that combines the applicable methods of a generic function into one effective method: the standard one runs `:around`, `:before`, the primary chain and `:after` methods; others combine results with an operator (Ch. 19).
**Multiple dispatch.** Choosing a method from the classes of several arguments; the leftmost differing argument decides unless `:argument-precedence-order` says otherwise (Ch. 19).
**Slot.** A named part of an instance of a class (or of a structure) (Ch. 19).
**Metaobject Protocol (MOP).** The classes and generic functions that CLOS is itself built from; it is not part of ANSI Common Lisp and is provided by implementations (SBCL: package `sb-mop`) (Ch. 19).
**Stream.** An object that is a source or sink of elements (characters or bytes) with a position; all input and output operations work on streams (Ch. 20).
**Missing newline.** The second value of `read-line`: true when the line ended at the end of the stream and not at a newline (Ch. 20).
**Abort (of a stream).** Closing a file stream with `:abort t`, which discards what was written; `with-open-file` does so when control leaves its body abnormally (Ch. 20).
**Atomic write.** Writing a file by writing a temporary file and renaming it over the target, so that a failure leaves the old file intact (Ch. 20).
**Composite stream.** A stream made from other streams: broadcast, concatenated, echo, two-way or synonym (Ch. 20).
**Mutant.** A program obtained from another by one small change, used to judge a test suite (Ch. 21).
**Equivalent mutant.** A mutant that behaves like the original on every input, so no test can detect it (Ch. 21).
**1-minimal.** A failing input from which no single element can be removed without the failure disappearing (Ch. 21).
**Model-based testing.** Comparing a program with a simpler program on the same inputs or operation sequences (Ch. 21).
**Stub.** A replacement for a function, installed for the duration of a test (Ch. 21).
**Profile.** A record of where a running program spends its time or allocation (Ch. 21).
**ASDF.** The system definition facility that SBCL ships; it builds, loads and tests systems (Ch. 22).
**System.** A named collection of files and modules with their dependencies (Ch. 22).
**Component.** A part of a system: a file or module (Ch. 22).
**Build order.** A listing in which every component follows what it depends on (Ch. 22).
**Stale compiled file.** A compiled file that no longer matches its source or the macros it was built with (Ch. 22).
**Setf function.** A function named `(setf name)` that stores a new value, given first, and returns it (Ch. 23).
**Top-level form.** A form processed directly by the file compiler: not nested in anything except `progn`, `locally`, `macrolet`, `symbol-macrolet` or `eval-when` (Ch. 24).
**Compiler macro.** A rewrite of calls to a function that the compiler may apply or ignore, and that must preserve the call's meaning (Ch. 24).
**`load-time-value`.** A form evaluated once when the compiled file is loaded, its value used as a constant (Ch. 24).
**Literal coalescing.** The merging of equal literal objects of one file into one object by the file compiler (Ch. 24).
**Type specifier.** A symbol or list that denotes a type, such as `(integer 0 9)` or `(or string null)` (Ch. 25).
**Subtype.** A type all of whose objects belong to another type; `subtypep` answers with a second value that says whether the answer is certain (Ch. 25).
**Declaration.** A statement to the compiler about a variable, expression or function, such as a type; a promise, not a check (Ch. 25).
**Safety (policy).** The compiler setting from 0 to 3 that decides how much it checks; at 0 it trusts declarations (Ch. 25).
**Upgraded element type.** The element type an implementation actually uses for an array when a type is requested (Ch. 25).
**Epilogue (of a `loop`).** The `finally` forms and the return of the accumulated value; skipped when the loop is left by `return`, a failed `always`/`never` or a successful `thereis` (Ch. 26).
**Feature expression.** A Boolean formula over the symbols in `*features*`, with `:and`, `:or` and `:not`; read in the keyword package after `#+` or `#-` (Ch. 26).
**Formatter.** The function made by the macro `formatter`: a control string parsed and compiled at macroexpansion time, which returns the arguments it did not use (Ch. 26).
**Directive (`format`).** A `~`, optional parameters, optional `:` and `@` modifiers and a character; the unit of a control string (Ch. 26).
**Prologue (of a `loop`).** The bindings, evaluated once and in textual order, that precede the first iteration (Ch. 26).
**`*read-suppress*`.** When true, the reader reads and discards: no symbols are interned, no package lookup fails, `#.` is not evaluated; used for the form that `#+` or `#-` skips (Ch. 26).
**Simple loop / extended loop.** A `loop` of only compound forms (an endless loop in a `nil` block) or one with keywords and clauses (Ch. 26).
**Consumer test.** A test written as a user of a library: a new package that `:use`s it (Capstone).
**Contract table.** The documentation of a library as a table: for each exported name, what it evaluates, returns, captures and signals; a test compares it to the real exports (Capstone).
**Fresh image.** A new Lisp process that has loaded only what the library itself needs, used so that nothing the book defined can hide a missing dependency (Capstone).
**Semantic versioning.** Version numbers read as patch (no change to the documented contract), minor (a name or permission added), major (a name or a contract removed or changed) (Capstone).
**Church-Turing thesis.** The claim that the formal models of computation capture exactly what is intuitively computable; a thesis, not a theorem (Ch. 27).
**Cost model.** The rule that says what each operation costs, such as unit cost or bit cost (Ch. 27).
**Inductive invariant.** An invariant preserved from every state that satisfies it and the loop guard, reachable or not (Ch. 28).
**Partial / total correctness.** Right answer if the program stops / right answer and it always stops (Ch. 28).
**Variant.** A value in a well-founded order that strictly decreases on each pass, proving termination (Ch. 28).
**Well-founded order.** An order with no infinite descending chain (Ch. 28).
**Big O, Omega, Theta.** Eventual upper bound, lower bound, and both, up to a constant factor (Ch. 29).
**Witness.** The constants c and n0 that show an asymptotic bound holds (Ch. 29).
**Amortized cost.** A per-operation charge whose total bounds the true total of every sequence of operations (Ch. 32).
**Average case.** Expected cost over inputs of a given size, under a stated distribution (Ch. 30).
**Indicator variable.** A variable that is 1 when an event happens and 0 otherwise (Ch. 30).
**Master theorem.** Solves T(n) = a T(n/b) + f(n) for suitable f by comparing a with b^d (Ch. 31).
**Potential function.** A non-negative measure of stored credit in amortized analysis (Ch. 32).
**Substitution method.** Guess a bound for a recurrence and prove it by induction (Ch. 31).
**Worst / best case.** The maximum / minimum cost over inputs of a given size (Ch. 30).
**Adversary argument.** A lower-bound proof that chooses answers to keep the algorithm uncertain as long as possible (Ch. 34).
**Auxiliary space.** Memory used beyond the input, including the control stack (Ch. 36).
**Cache line.** The block of adjacent data moved between memory levels together (Ch. 36).
**Decision tree.** The branching structure of a comparison-based algorithm for one input size (Ch. 34).
**Las Vegas / Monte Carlo.** Randomized algorithms with random running time / possibly wrong answers (Ch. 33).
**Median absolute deviation.** The median distance from the median; a robust measure of spread (Ch. 35).
**Abstract data type.** Operations and the laws relating them, independent of representation (Ch. 37).
**Abstraction function.** Maps a concrete representation state to the abstract value it stands for (Ch. 37).
**Circular buffer.** An array used as a ring, indexing modulo its capacity (Ch. 40).
**Deque.** A queue open at both ends (Ch. 40).
**Fill pointer.** The active length of a Common Lisp vector, possibly below its capacity (Ch. 38).
**Prefix sums.** Running totals that answer static range-sum queries in constant time (Ch. 38).
**Representation invariant.** The condition every legal concrete state satisfies (Ch. 37).
**Inversion.** A pair of elements standing in the wrong relative order (Ch. 56).
**Stable sort.** One that keeps equal keys in their original order (Ch. 56).
**h-sorted.** No element is less than the one h positions before it (Ch. 56).
**External sorting.** Sorting data too large for memory by merging sorted runs on storage (Ch. 57).
**Introsort.** Quicksort that switches to a guaranteed sort when recursion gets too deep (Ch. 58).
**Partitioning.** Rearranging a range into parts below and above a pivot (Ch. 58).
**Max-heap.** An array-shaped tree in which no element is less than its children (Ch. 59).
**Prefix sum.** The running total of a sequence; in counting sort it gives each key its starting position (Ch. 60).
**Bucket sort.** Dealing values into ranges, then sorting each range (Ch. 60).
**Radix sort.** Sorting by one digit at a time (Ch. 60).
**External path length.** The sum of the depths of a tree's leaves (Ch. 61).
**Order statistic.** The element at a given rank in sorted order (Ch. 62).
**Run.** A contiguous, already sorted part of a sequence (Ch. 57).
**Sentinel.** A dummy node that removes special cases at the ends of a linked structure (Ch. 39).
**Binary heap.** A complete binary tree, stored in a vector, in which no child is better than its parent (Ch. 43).
**Binary search tree.** A tree whose every left key is smaller, and every right key larger, than the node's (Ch. 44).
**Load factor.** Entries divided by slots in a hash table (Ch. 41).
**Linear probing.** Open addressing that tries successive slots (Ch. 41).
**Multiset.** A collection that records how often each element occurs (Ch. 42).
**Universal hashing.** Choosing the hash function at random from a family with few collisions for every pair of keys (Ch. 41).
**AVL tree.** A search tree whose subtree heights differ by at most one at every node (Ch. 45).
**B-tree / B+ tree.** A wide, level search tree / one keeping all keys in linked leaves (Ch. 47).
**Red-black tree.** A search tree balanced by node colours and equal black height (Ch. 46).
**Rotation.** A local restructuring that preserves in-order sequence (Ch. 45).
**Trie.** A tree with character-labelled edges that shares common prefixes (Ch. 48).
**Bloom filter.** A bit array for set membership with false positives but no false negatives (Ch. 53).
**Fenwick tree.** An array of block sums supporting updates and prefix sums in logarithmic time (Ch. 50).
**HAMT.** A trie over hash bits with bitmap-compressed branches (Ch. 54).
**Monoid.** A set with an associative operation and an identity (Ch. 50).
**Persistent structure.** One whose old versions stay usable after updates (Ch. 54).
**Segment tree.** A tree of combined blocks for range queries under updates (Ch. 50).
**Skip list.** Layered sorted linked lists with random levels (Ch. 51).
**Galloping (exponential) search.** Doubling the step to find a bound, then binary search (Ch. 55).
**Interpolation search.** Probing where the key's value suggests it lies (Ch. 55).
**Partition point.** The first position where a monotone predicate is true (Ch. 55).
**Sentinel.** A planted value that lets a loop drop its end test (Ch. 55).
**Union-find.** A structure maintaining a partition under merging (Ch. 49).
**Cursor.** An object or closure that yields the elements of a traversal one at a time, at the caller's request (Ch. 63).
**Fold (tree).** A function computed from a value for the empty tree and a combination of a node's key with the results of its subtrees (Ch. 63).
**Level order.** Visiting a tree by increasing depth, left to right within a depth (Ch. 63).
**Preorder, in-order, postorder.** Depth-first orders that visit a node before, between, or after its subtrees (Ch. 63).
**Threaded tree.** A tree whose empty child fields temporarily or permanently point to another node of the traversal, as in Morris's method (Ch. 63).
**Consistent hashing.** Assigning keys to nodes so that adding or removing a node moves only the keys that go to or come from it (Ch. 64).
**Cuckoo hashing.** Open addressing with two possible slots per key, moving occupants to make room (Ch. 64).
**k-independence.** A hash family's property that any k distinct keys get uniformly and independently distributed codes (Ch. 64).
**Perfect hash.** A hash function without collisions on a given set of keys (Ch. 64).
**Brute force (exhaustive search).** Examining every candidate that could be a solution (Ch. 65).
**Candidate space.** The set of possible solutions that a search examines (Ch. 65).
**Meet in the middle.** Splitting a search into two halves and matching their results, trading memory for time (Ch. 65).
**Divide and conquer.** Solving a problem by dividing it into smaller instances, solving them and combining the results (Ch. 66).
**Karatsuba multiplication.** Multiplying two-part numbers or polynomials with three recursive products instead of four (Ch. 66).
**Decrease and conquer.** Solving a problem by relating it to a single smaller instance (Ch. 67).
**Nim sum.** The exclusive or of the heap sizes in Nim; zero exactly in losing positions (Ch. 67).
