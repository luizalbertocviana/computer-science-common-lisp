# Table of Contents (Phase 1 architecture, revised)

Legend: ✅ written and verified · 📝 planned. Each part ends with a **language-embedded capstone**: a small DSL for the part's domain, built with the discipline "analysis in functions, thin macro on top".

## What changed from the original outline, and why

| Change | Reason |
|---|---|
| **294 chapters → about 180 substantive chapters.** Duplicates merged: suffix arrays/trees (were 52 and 133), B-trees (46 and 218), recursion (11 and 26), complexity theory (164–168 and 280), distributed computing (209 and 283), graph search chapters fused with their algorithms. | A single chapter on a topic can go deeper than two shallow ones. |
| **Algorithm analysis moved before data structures.** | You cannot compare structures without asymptotics, amortization, and invariants. |
| **Common Lisp is taught "just in time", not in one block.** Part I assumes only a one-page *survival kit*; Part II then teaches Lisp *as a language workbench* (reader, macros, conditions, CLOS, places, types), using the logic and math already built. | Part I's code needs only 12 forms; deferring Lisp avoids 34 chapters of preamble. |
| **The Common Lisp part is reshaped around metaprogramming** (macros, `eval-when`, conditions/restarts, places, compiler macros, types), not around language syntax tours. | The style guideline: functions abstract computation, macros abstract syntax. |
| **A "Macro Verdict" table in every chapter** and a rule that a macro must justify itself (control evaluation, bind caller names, establish scope, analyze at compile time, or generate definitions). | Teaches restraint; the best macro is often no macro. |
| **Testing is a spine, not an appendix:** exhaustive tests over finite universes, reproducible property tests (`for-all`), expansion tests for macros. | Spec §7 asks for properties; this makes them uniform. |
| **Survey chapters are labeled.** HoTT, graph neural networks, large language models, blockchain: cannot be honestly *implemented and verified* at textbook scale. They move to Part XVII as clearly marked surveys with small, tested toy models where possible. | Spec §10: separate established results from simplified explanations. |
| **New or expanded topics:** Hoare logic and program verification; automata minimization; parsing combinators and PEG; Hindley–Milner inference; HAMT/persistent maps; HyperLogLog and sketches; amortized and cache-oblivious analysis; SAT with DPLL implemented; Datalog; a measurement chapter. | Gaps in the original list. |
| **Code layout is generated:** `BOOK.md` is the source of truth; `;;; [tested path]` blocks are extracted into `code/`; `tools/build.sh` runs everything in load mode **and** compile-file mode. | Spec §9, "reproducible from the repository". |

## Dependency structure

```mermaid
flowchart TD
    I["I Foundations<br/>(logic, induction, math)"] --> II["II Lisp as a workbench<br/>(macros, conditions, types)"]
    I --> III["III Algorithm analysis"]
    II --> IV["IV Data structures"]
    III --> IV
    IV --> V["V Fundamental algorithms"]
    V --> VI["VI Paradigms"]
    VI --> VII["VII Graphs"]
    VI --> VIII["VIII Strings"]
    VII --> IX["IX Advanced algorithms"]
    VIII --> IX
    I --> X["X Theory of computation"]
    II --> XI["XI Programming languages"]
    X --> XI
    IV --> XII["XII Systems"]
    XI --> XII
    IV --> XIII["XIII Databases and IR"]
    VII --> XIV["XIV AI and ML"]
    IX --> XIV
    I --> XV["XV Cryptography"]
    IX --> XV
    XI --> XVI["XVI Software engineering"]
    XVI --> XVII["XVII Advanced and survey topics"]
    XIV --> XVII
    XV --> XVII
```

---

## Part I: Foundations of Computer Science (complete)

1 What Is Computer Science? ✅ · 2 Propositional Logic ✅ · 3 Induction, Recursion, Recurrences ✅ · 4 Predicate Logic and Quantifiers ✅ · 5 Sets, Relations, Functions ✅ · 6 Proof Techniques ✅ · 7 Number Theory ✅ · 8 Combinatorics ✅ · 9 Probability and Statistics ✅ · 10 Information Theory ✅

*Capstones (done):* `define-boolean-function` (Ch. 2) `define-sentence` (Ch. 4), and `defproof` (Ch. 6, proofs checked at compile time), `while-invariant` (Ch. 7, loop invariants checked at runtime, evaluated only on demand), and `define-prefix-code` (Ch. 10, a code table analyzed at compile time and compiled into a decoder state machine): logic compiled to native Lisp, with compile-time analysis. Chapter 5 reuses the second as an independent implementation to cross-check hand-written code.

## Part II: Common Lisp as a Language Workbench (complete: chapters 11-26 and the capstone)

11 S-Expressions and the Reader ✅ · 12 Evaluation, the REPL, Symbols and Packages ✅ · 13 Lists and Cons Cells ✅ · 14 Bindings, Scope, and Closures ✅ · 15 Functions and Higher-Order Programming ✅ · 16 Macros I: Expansion and Backquote ✅ · 17 Macros II: Capture, Single Evaluation, and Hygiene ✅ · 18 Conditions and Restarts ✅ · 19 Structures, Classes, and Generic Functions ✅ · 20 Streams and Input/Output ✅ · 21 Testing, Debugging, and Profiling ✅ · 22 ASDF and Project Organization ✅ · 23 Places, `setf`, and Symbol Macros ✅ · 24 Compile-Time Computation: `eval-when`, Compiler Macros ✅ · 25 The Type System and Declarations ✅ · 26 `loop` and `format` as Embedded DSLs ✅

*Capstone (done):* a published-quality mini-library (`csbook-kit`) loaded through ASDF, tested in a fresh image and by mutation.

## Part III: Algorithm Analysis

✅ 27-36 and the capstone

27 What Is an Algorithm? · 28 Correctness, Termination, Loop Invariants · 29 Asymptotics: O, Ω, Θ · 30 Best, Average, Worst Cases · 31 Recurrences and the Master Theorem · 32 Amortized Analysis (aggregate, accounting, potential) · 33 Randomized Analysis · 34 Lower Bounds · 35 Measuring: Benchmarks and Profiles · 36 Space, Memory Hierarchy, Cache Effects

*Capstone:* `define-algorithm` records a name, preconditions, invariants, and a cost model, and generates a tracing variant.

## Part IV: Data Structures

✅ 37-54 and the capstone

37 Abstract Data Types · 38 Arrays and Vectors · 39 Linked Lists · 40 Stacks, Queues, Deques · 41 Hash Tables · 42 Sets and Maps · 43 Heaps and Priority Queues · 44 Binary Search Trees · 45 AVL Trees · 46 Red-Black Trees · 47 B-Trees and B+ Trees · 48 Tries · 49 Disjoint-Set Union · 50 Segment and Fenwick Trees · 51 Skip Lists · 52 Graph Representations · 53 Bloom Filters and Sketches (Count-Min, HyperLogLog) · 54 Persistent and Immutable Structures (HAMT)

*Capstone:* `define-adt` generates constructor, predicate, accessors, invariant checker and a property-test hook from one declaration.

## Part V: Fundamental Algorithms

✅ 55-64

55 Linear and Binary Search · 56 Elementary Sorts · 57 Merge Sort · 58 Quicksort · 59 Heapsort · 60 Counting, Radix, Bucket Sort · 61 The Comparison-Sort Lower Bound · 62 Selection and Order Statistics · 63 Tree Traversals · 64 Hashing Algorithms

## Part VI: Algorithmic Paradigms

65 Brute Force · 66 Divide and Conquer · 67 Decrease and Conquer · 68 Greedy Algorithms · 69 Dynamic Programming (memoization and tabulation) · 70 Backtracking · 71 Branch and Bound · 72 Randomized Algorithms · 73 Approximation Algorithms · 74 Online Algorithms · 75 Streaming Algorithms · 76 Parallel Algorithms

✅ 65-66

*Capstone:* `define-dp` generates memoized and tabulated variants from a recurrence and cross-checks them.

## Part VII: Graph Algorithms

77 Graph Theory Foundations · 78 Breadth-First Search · 79 Depth-First Search and Topological Sort · 80 Connected and Strongly Connected Components · 81 Minimum Spanning Trees (Kruskal, Prim) · 82 Shortest Paths (Dijkstra, Bellman–Ford, Floyd–Warshall) · 83 A* and Heuristic Search · 84 Maximum Flow and Minimum Cut · 85 Bipartite Matching and Flow Applications

## Part VIII: String Algorithms

86 Strings and Encodings · 87 Naive, KMP, Boyer–Moore, Rabin–Karp, Z · 88 Aho–Corasick · 89 Edit Distance, LCS, Longest Common Substring · 90 Suffix Arrays and Trees · 91 Text Compression and Huffman Coding

## Part IX: Advanced Algorithms

92 Number-Theoretic Algorithms (Euclid, modular arithmetic, fast exponentiation) · 93 Primes and Sieves · 94 Fast Fourier Transform · 95 Computational Geometry (hull, intersection, nearest neighbor) · 96 Linear and Integer Programming · 97 Constraint Satisfaction · 98 SAT Solving (DPLL implemented) · 99 Quantum Algorithms: a state-vector simulator, Deutsch–Jozsa, Grover, and honest limits

## Part X: Theory of Computation

100 DFAs · 101 NFAs and Subset Construction · 102 Regular Expressions and Regular Languages · 103 Context-Free Grammars and Pushdown Automata · 104 Turing Machines · 105 Computability and Decidability · 106 The Halting Problem · 107 Complexity Classes: P, NP, PSPACE and beyond · 108 NP-Completeness and Reductions · 109 Parameterized Complexity

*Capstone:* `define-dfa` compiles a transition table to a `tagbody` function after checking completeness and reachability at expansion time.

## Part XI: Programming Language Theory

110 Paradigms · 111 Operational and Denotational Semantics · 112 Lambda Calculus and Church Encodings · 113 Evaluation Strategies · 114 Interpreters · 115 Lexing · 116 Parsing (recursive descent, combinators, PEG) · 117 ASTs and Intermediate Representations · 118 Type Systems and Hindley–Milner Inference · 119 Compilers and Code Generation · 120 Garbage Collection and Memory Management · 121 Metaprogramming and Homoiconicity · 122 Program Verification and Hoare Logic

*Capstone:* a small language with parser, type checker, and compiler to Lisp.

## Part XII: Computer Architecture and Systems

123 Boolean Algebra and Digital Logic · 124 Binary Representation, Integers, Floating Point · 125 CPU, Instruction Sets, Registers · 126 Caches and Virtual Memory · 127 Assembly Foundations (a VM simulator) · 128 Operating Systems, Processes, Threads · 129 Scheduling · 130 Synchronization, Mutexes, Semaphores, Deadlocks · 131 Filesystems and I/O · 132 Networking and TCP/IP · 133 Distributed Systems, Replication, Consensus, Fault Tolerance

## Part XIII: Databases and Information Retrieval

134 Relational Algebra · 135 Relational Engine and SQL Foundations · 136 Indexing · 137 Transactions, ACID, Concurrency Control · 138 Query Optimization · 139 Storage Engines and NoSQL · 140 Inverted Indexes and Search Engines · 141 Ranking (TF-IDF, BM25, PageRank)

*Capstone:* a relational query DSL that optimizes at macroexpansion time.

## Part XIV: Artificial Intelligence and Machine Learning

142 Search and State Spaces · 143 Knowledge Representation and Logic-Based AI · 144 Datalog and Rule Engines · 145 Decision Trees · 146 Bayesian Networks · 147 Linear and Logistic Regression · 148 k-NN, Clustering, k-Means · 149 Neural Networks and Backpropagation · 150 Automatic Differentiation · 151 Genetic Algorithms · 152 Reinforcement Learning · 153 NLP and Embeddings with Vector Search

## Part XV: Cryptography and Security

154 Security Fundamentals · 155 Symmetric Encryption · 156 Hash Functions · 157 RSA and Number-Theoretic Cryptography · 158 Elliptic Curves · 159 Signatures and Key Exchange · 160 Randomness · 161 Authentication and Protocol Design · 162 Common Vulnerabilities

*Every implementation here is educational and says so; none is production cryptography.*

## Part XVI: Software Engineering

163 Abstraction and Modularity · 164 Design Patterns, Functionally · 165 Functional Architecture · 166 Test-Driven and Property-Based Development · 167 Formal Verification in Practice · 168 Refactoring · 169 Performance Engineering · 170 Concurrent and Parallel Programming · 171 API Design and Documentation · 172 Reliability

## Part XVII: Advanced and Survey Topics

173 Complexity Theory Revisited · 174 Probabilistic Programming · 175 Program Synthesis · 176 Category Theory for Programmers · 177 Blockchain Fundamentals (survey) · 178 Graph Neural Networks (survey) · 179 Large Language Model Foundations (survey) · 180 Homotopy Type Theory (survey) · 181 Advanced Lisp Systems and the MOP

Chapter numbers are provisional beyond Chapter 10 and will be renumbered as chapters are merged during drafting; the part structure and dependency graph are stable.

## Appendices and apparatus

`GLOSSARY.md` · `REFERENCES.md` · `EXERCISE_INDEX.md` (generated) · `SOLUTIONS.md` · Mathematical notation · Common Lisp reference · Complexity cheat sheet · Algorithm cheat sheet · Recommended reading
