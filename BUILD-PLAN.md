# CL-POWER-SERIES build plan

This is the implementation plan for [PITCH.md](PITCH.md), laid out as a
hierarchy three levels deep:

1. **Milestones** (`M1`, `M2`, ...): each becomes a GitHub milestone.
2. **Features** (`F1.1`, `F1.2`, ...): each becomes an issue in its milestone.
3. **Tasks** (the bullets under a feature): each becomes a sub-issue of
   that feature's issue. A feature with only one task stays a single issue,
   with no sub-issue.

Each milestone starts only after Colin approves it, and is built on a draft
pull request opened at its start. The novelty survey is done; see
[SURVEY.md](SURVEY.md). This plan covers 0.1.0 and 0.2.0. "After 0.2" lists
what comes later.

## Order

M1 to M9 make the kernel, a modernized SERIES, and release it as 0.1.0. M10 to
M14 build power series on it and release 0.2.0. Each milestone waits for the
one before it, and each is one version and one pull request.

| Milestone | Version |
|---|---|
| M1, the original as the reference | 0.0.1 |
| M2, dead code out | 0.0.2 |
| M3, modules | 0.0.3 |
| M4, style and docstrings | 0.0.4 |
| M5, the graph in CLOS | 0.0.5 |
| M6, series objects in CLOS | 0.0.6 |
| M7, feedback | 0.0.7 |
| M8, interface and manual | 0.0.8 |
| M9, release of the kernel | 0.1.0 |
| M10, rings and series | 0.1.1 |
| M11, the algebra | 0.1.2 |
| M12, relaxed multiplication | 0.1.3 |
| M13, benchmark and documentation | 0.1.4 |
| M14, release of power series | 0.2.0 |

## The speed gate

Checked in SBCL at each step from M4 to M9, on medians of repeated runs:

- **Fused loops:** the same as the original's, apart from the names of gensyms.
  A loop may differ only for a stated reason, and then it may be at most 5%
  slower, with no more allocation.
- **Unfused series:** at most 25% slower.
- **Macro expansion:** at most three times as long, and compiling a whole file
  at most 10% longer.

## What would stop the plan

- The original's behaviour can't be matched on SBCL after the split without
  copying its internals.
- Feedback fails for definitions that refer to each other, or for an operator
  that skips or adds elements. Then only that part stays unfused.
- The speed gate still fails after M6.

In the first and last cases the plan returns to an earlier design: this
library's own coefficient vectors, with the original SERIES as an optional
bridge. Most of the algebra is the same under both.

## Settled at the approval

- **Order:** the kernel, then power series, then the polygon solver.
- **One repository,** with the kernel as its own system,
  `cl-power-series/kernel`, and its own package, `series-kernel`.
- **The replacement for SERIES** is a library of its own,
  [cl-modern-series](https://github.com/thephoeron/cl-modern-series). This
  repository defines no system and no package named `series`.
- **History:** the original's 174 commits are merged in, so that authorship
  stays on record.
- **Licence:** the kernel keeps M.I.T.'s own notice, in each file and in a
  `LICENSE` of its own. The rest is under the MIT licence.
- **The MOP** only for operators as funcallable objects.
- **0.2** has ordinary power series in one variable, over rationals, prime
  fields and floats.
- **`relaxed-expansion`** stays here, exported for other libraries.
- **Irrational leading coefficients** in the solver are computed in K[c]/(s),
  which splits when needed.
- **Generalized exponents** with left-finite supports only, in 0.6.

No decision is open.

## M1. The original as the reference

### F1.1 Repository and systems

- Merge SERIES's history, with its source under `kernel/` and M.I.T.'s notice
  in each file and in `kernel/LICENSE`.
- Add `cl-power-series.asd` with the system `cl-power-series/kernel`, Claude
  as `:author`, Colin as `:maintainer`, and the version.
- Name SERIES's authors in the README, next to this library's.

### F1.2 Comparison with the original

- Load the original from its Quicklisp release in an image of its own.
- Compare values, numbered warnings and errors, printed forms, and the
  generated loops with gensyms renumbered.
- Measure allocation, run time, macro expansion and compile time.

### F1.3 Tests for what the original's suite misses

- Run its 567 tests on every Lisp in CI and record the results, with the cause
  of each failure on ABCL and Clasp.
- Write tests for the branches that nothing exercises, 336 outcomes in SBCL at
  the time of the pitch.

### F1.4 Continuous integration

- Add a GitHub Actions workflow on Linux for SBCL, CCL, ECL, ABCL, Clasp, CLISP
  and CMUCL, with only SBCL required to pass and every result visible.
- List each implementation, version and result in the README.

## M2. Dead code out

### F2.1 Lisps that go

- Remove the code for Symbolics Genera and the older Lisp machines, GCL, MCL,
  Scieneer CL, CMUCL 18, Allegro 5 and 6.1, and Lisps from before the ANSI
  standard.
- Check first whether Scieneer CL is still maintained.

### F2.2 Switches that nothing turns on

- Remove `series-plain`, `cltl2-series`, `old-scan-range`, `extensions` and the
  code marked to be ignored.
- Show that the generated loops haven't changed.

## M3. Modules

### F3.1 The split

- Move the code, unchanged, into `package`, `conditions`, `utilities`, `types`,
  `fragments`, `walker`, `series-objects`, `graph`, `merge`, `codegen`,
  `definers` and `gatherers`.
- Move the function library into `scanners`, `transducers`, `collectors` and
  `alter`.
- Show that the files can be compiled one by one, in the order that the system
  states.

## M4. Style and docstrings

### F4.1 One consistent style

- Bring every file to the style guide of *Learn Lisp The Hard Way*, and check
  the loops after each file.
- Move the change log out of the code, into `kernel/HISTORY`.

### F4.2 Docstrings

- Write one for every definition, and check the existing ones against the code.

### F4.3 `compiler-let`

- Replace it with portable code, since the ANSI standard dropped it.
- Run the suite on Clasp, where its absence is the likely cause of failure.

## M5. The graph in CLOS

### F5.1 Fragments and ports

- Turn both structures into classes, as in the trial, with generic functions
  for the walks over them.

### F5.2 Operators

- Make each operator a funcallable object that carries its fragment, through
  `closer-mop`.
- Let users add an operator with a fused and an unfused form by methods.
- Pass the speed gate.

## M6. Series objects in CLOS

### F6.1 The vector-backed class

- Keep the elements in a growing vector, so that element n is read in constant
  time once known.
- Use unboxed storage for elements declared as double floats.
- Pass the speed gate, for reading in order as well.

### F6.2 The interface that users extend

- Generic functions for element n, for a generator, for scanning a collection
  and for collecting into one.
- Tests with a class of series and a collection defined outside the kernel.

### F6.3 Printing and types

- Keep the printed forms of the original.
- Keep `(series integer)` as a type specifier.

## M7. Feedback

### F7.1 The strict delay

- Add `feedback`, which delays a series by one element and may take its own
  result as input, fused and unfused.
- Signal `ill-founded-definition` with the index of an element that depends on
  itself.

### F7.2 Definitions that refer to each other

- Two or more series defined by each other, fused where possible.
- State which operators can't stand inside a feedback loop, with tests.

## M8. Interface and manual

### F8.1 Exported names

- Export every name of SERIES 2.2.11 from `series-kernel`, with the same
  meaning, and test the list against the original's.
- List the new names apart, so that a replacement can leave them out.
- Export the internal names that people reach with `series::`, such as
  `install` and the shadowing macros, from `series-kernel/compatibility`.
- Try all three with a stand-in for the replacement, kept in the tests.

### F8.2 Manual

- Rewrite it in our own words, with M.I.T.'s notice kept in the supporting
  documentation as the notice asks.
- Add the parts that are new: classes, methods, feedback.

## M9. Release of the kernel

### F9.1 Release 0.1.0

- Ask for a LispWorks run, and record its result in the README.
- Review the whole kernel.
- Write the change log and the release notes. Colin makes the tag.

## M10. Rings and series

### F10.1 The ring protocol

- `coefficient-ring` as a class, with the operations that a new ring must
  define.
- Rationals, a prime field and double floats, with one dispatch for each block
  of coefficients.

### F10.2 Expansions

- `relaxed-expansion`, a subclass of the kernel's series class, and its
  protocol: one method gives term n from the terms before it.
- `solve-expansion`, for definitions by an equation in the expansion itself.
- Try both on 7-adic integers with the simplest carry operator, in the tests
  only.

### F10.3 Power series

- `power-series`, `relaxed-power-series` and `truncated-power-series`, with
  `solve-power-series`.
- Sum, naive product, Hadamard product, derivative and integral.
- `equal-to-order-p`, and no predicate that claims full equality.

### F10.4 The causality test

- An input that signals an error when an operator reads a term too early,
  exported for other libraries' tests.

## M11. The algebra

### F11.1 Quotients and powers

- Reciprocal, quotient and integer powers, with a stated limit on the search
  for the first nonzero coefficient.
- Rational powers, by the differential equation.

### F11.2 exp, log, composition and reversion

- Each from its own recursive definition, and by Newton iteration for truncated
  series.
- Tests of the laws of calculus, and against known sequences.

### F11.3 Complex coefficients and evaluation

- Complex rationals and complex double floats.
- Horner evaluation of a truncation.

## M12. Relaxed multiplication

### F12.1 Reading

- Read van der Hoeven's paper of 2002 in full, and compare it with the
  algorithm reconstructed for the trial.

### F12.2 The block algorithm

- Relaxed products by blocks, with Karatsuba inside them, for exact rings.
- `relaxed-product` over the integers, exported, giving each coefficient before
  any carrying.
- Tests against the naive product on sizes around every block boundary.

### F12.3 Choosing the product

- Measure where each pays off, for small and large integers, rationals and
  prime fields.
- Keep the naive product for floats, with the reason in the documentation.

## M13. Benchmark and documentation

### F13.1 Benchmark

- Catalan and Bell numbers and the tree function, exp, log and reversion, and
  the growth of both products, in Lisp only.
- Reference figures from SageMath's lazy series, FLINT, PARI/GP and FriCAS,
  measured outside the repository, with links to their sources and instructions
  in prose.

### F13.2 Documentation

- Quick start, and experiments that a reader can repeat.
- A page on time series, limited to what the algebra gives.
- A page on building another kind of expansion on this library.

### F13.3 Coverage

- Branch coverage with sb-cover, and deliberate breaks that the suite must
  catch.

## M14. Release of power series

### F14.1 Release 0.2.0

- Ask for a LispWorks run, and record its result in the README.
- Review the changes since 0.1.0.
- Write the change log, the release notes, and notes for Colin on submitting to
  Quicklisp and Ultralisp. Colin makes the tag.

## After 0.2

- **0.3, Newton's polygon:** the valuation protocol and `newton-polygon`;
  Laurent and Puiseux series; coefficient rings K[c]/(s) that split;
  `puiseux-branches`; the hyperfield experiment.
- **0.4, rational functions:** Padé approximants and linear recurrences.
- **0.5, D-finite series.**
- **0.6, generalized exponents** with left-finite supports.
- **0.7, several variables.**
- **0.8, evaluation** with rigorous bounds on the tail.
- **Before 1.0.0:** a full code review of the whole library.

[PITCH.md](PITCH.md) has the details. Each release gets its own milestones here
before work on it starts.
