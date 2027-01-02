# CL-POWER-SERIES build plan

This is the implementation plan for [PITCH.md](PITCH.md), from the first commit
of code to a stable 1.0.0. It also says what each library that builds on this
one needs, and which release delivers it.

The plan has three levels: **milestones** (`M1`, `M2`, ...), the **features** in
each (`F1.1`, `F1.2`, ...), and their **tasks** (the bullets). Each milestone is
one pull request and one version. It starts as a draft only after Colin approves
it, and no second pull request is open in this repository meanwhile. The novelty
survey is done; see [SURVEY.md](SURVEY.md).

**Status: M1 to M5 are released as 0.0.1 to 0.0.5, M6 is built, and the rest is a
plan.** M1 to M15, but for M4, revise the plan approved with the pitch. M16 to M29 are new,
and replace its list of later releases. The changes to what was approved are under
[Choices](#choices). Colin settled them all on 2026-12-31 and approved M1, then had the split into modules moved forward from
M3 to M2. So the missing tests went from M2 to M3. Colin approved the layout of the modules
on the same day, and put a new M4, the faults that the missing tests showed, before
everything else. Style and docstrings, once M4, became M5, and each later milestone moved
up by one. Colin approved M5 on 2027-01-01 and M6 on 2027-01-02. Every later milestone waits
for his approval.

- [The releases](#the-releases)
- [What was wrong or missing](#what-was-wrong-or-missing)
- [Premises](#premises)
- [What the other libraries need](#what-the-other-libraries-need)
- [The interface, and when it freezes](#the-interface-and-when-it-freezes)
- [Choices](#choices)
- [The modules of the kernel](#the-modules-of-the-kernel)
- [How the tests are organized](#how-the-tests-are-organized)
- [At every release](#at-every-release)
- [The speed gate](#the-speed-gate)
- [What would stop the plan](#what-would-stop-the-plan)
- [Settled at the approval](#settled-at-the-approval)
- Milestones: [0.1.0](#release-010-the-kernel), [0.2.0](#release-020-power-series),
  [0.3.0](#release-030-newtons-polygon), [0.4.0](#release-040-rational-functions),
  [0.5.0](#release-050-d-finite-series), [0.6.0](#release-060-generalized-exponents),
  [0.7.0](#release-070-several-variables), [0.8.0](#release-080-evaluation),
  [1.0.0](#release-100-the-frozen-interface)
- [After 1.0.0](#after-100)
- [Trials for this plan](#trials-for-this-plan)
- [Not verified](#not-verified)
- [Sources](#sources)

## The releases

| Release | What it adds | Milestones | What can start then |
|---|---|---|---|
| Now | | | cl-time-series 0.1 and 0.2, and cl-changepoint after cl-time-series 0.1. They need nothing from here |
| **0.1.0** | The kernel: a modernized SERIES | M1 to M10 | cl-modern-series, all of it. cl-time-series' scanning of a time series (its F8.3) |
| **0.2.0** | Coefficient rings, polynomials, power series | M11 to M15 | cl-p-adic 0.1. cl-time-series 0.3, and its 0.5 |
| **0.3.0** | Newton's polygon, Laurent and Puiseux series, the branch solver | M16 to M19 | cl-p-adic 0.2 to 0.6, in its own order |
| **0.4.0** | Rational functions and Padé approximants | M20, M21 | cl-time-series can give up its own class of fractions |
| **0.5.0** | D-finite series | M22, M23 | No library waits for it |
| **0.6.0** | Generalized exponents | M24 | No library waits for it |
| **0.7.0** | Several variables, faster composition | M25, M26 | No library waits for it |
| **0.8.0** | Evaluation with rigorous bounds | M27 | No library waits for it |
| **1.0.0** | The full code review, then a frozen interface | M28, M29 | |

What waits for what is a partial order. In this Hasse diagram, later releases
stand higher.

<!-- diagrams.lisp: releases -->
![Hasse diagram of releases, each above those it waits for: cl-power-series 0.2 waits for cl-power-series 0.1; cl-power-series 0.3 waits for cl-power-series 0.2; cl-power-series 0.4 waits for cl-power-series 0.2; cl-power-series 0.6 waits for cl-power-series 0.2; cl-power-series 0.7 waits for cl-power-series 0.2; cl-power-series 0.8 waits for cl-power-series 0.2; cl-power-series 0.5 waits for cl-power-series 0.4; cl-power-series 1.0.0 waits for cl-power-series 0.3 and cl-power-series 0.5 and cl-power-series 0.6 and cl-power-series 0.7 and cl-power-series 0.8; cl-modern-series 0.1 waits for cl-power-series 0.1; cl-p-adic 0.1 waits for cl-power-series 0.2; cl-p-adic 0.2 to 0.6 waits for cl-power-series 0.3 and cl-p-adic 0.1; cl-time-series 0.2 waits for cl-time-series 0.1; cl-time-series 0.3 waits for cl-power-series 0.2 and cl-time-series 0.2; cl-changepoint 0.1 waits for cl-time-series 0.1](docs/assets/images/hasse/releases.svg)
<!-- end of releases -->

The numbers of 0.3.0 to 0.8.0 follow the order that was approved. Two releases can
change places when no upward path joins them. Only the releases have fixed
numbers. A fix that goes in between two milestones takes the next patch number,
and the later ones move up by one.

## What was wrong or missing

Each of these was found by reading the plans of all five libraries together, or by
a [trial](#trials-for-this-plan).

1. **A library can't pin our minor version.** The pitch tells libraries built on
   this one to do that while it is below 1.0, and cl-p-adic's F1.1 plans it. ASDF's
   `:version` is only a minimum: with 1.2.0 installed, a request for 0.2.0 was
   satisfied. A Quicklisp dist holds one version of each project. So a breaking
   change here breaks the released libraries on top of it at the next dist, whatever
   our version number says. *Instead,* the interface freezes in layers, long before
   1.0.0 (choice 1).
2. **`valuation` came one release too late.** cl-p-adic defines it in its first
   milestone, on 0.2. This library planned it for 0.3. The two would have been
   different functions, and cl-p-adic waits for 0.2 only so that the shared names
   are settled. It moves to M12.
3. **Nothing said how a ring answers "I can't tell whether this is zero".** An
   element of ℚ_p known to finite precision may be 0. Reciprocals, polygons and
   greatest common divisors all have to ask. A ring's zero test gets a second value
   from the start, as `valuation` has.
4. **There was no polynomial type.** The branch solver, Padé approximants, K[c]/(s),
   cl-p-adic's lifting and its extension fields, and cl-time-series' filters all
   need polynomials over a ring. Left out, each would be written with its own
   representation. M11 has one (choice 2).
5. **ℤ wasn't among the rings of 0.2,** though the relaxed product over ℤ was
   promised to cl-p-adic there.
6. **Matrix coefficients weren't thought of.** cl-time-series 0.5 applies matrices
   of operators, whose product depends on the order. Every product here keeps the
   order of its factors from M11 on, and a ring says whether it commutes.
7. **Definitions that refer to each other** were planned for the kernel and not for
   `solve-expansion`. Sine and cosine are the plainest example. They are one
   equation for a pair, so `solve-expansion` takes several unknowns. In a trial
   such a pair fused into a single loop.
8. **The kernel's benchmark and the way into Quicklisp came with 0.2.0.**
   cl-modern-series follows 0.1.0, links to the first and needs the second. Both
   move to M10 (choice 3).
9. **`foundation-series` wasn't named** among the internal names to keep. folio2
   uses it. SERIES's own suite calls seven internal functions, `make-frag` among them.
   cl-modern-series runs that suite, so M6 can't change those freely.
10. **Scanning was planned with one output.** A time series scans into times and
    values, and collects from both. M7 allows several.
11. **Two of the pitch's sources have moved on.** Poteaux and Weimann's paper was
    published in 2021, and Duval's was checked for this plan. Neither changes
    the design.

## Premises

| Premise | From | Result |
|---|---|---|
| Every one of the four other libraries depends on this one | Colin, implied | Partly. cl-modern-series and cl-p-adic do. cl-time-series does only in optional systems, from its 0.3. cl-changepoint needs nothing from here, directly or through cl-time-series: it reads that library's core, which has no dependencies |
| This library should come first | Colin | Agreed for cl-modern-series and cl-p-adic. The cores of cl-time-series and cl-changepoint lose nothing by going ahead beside it |
| Taking the replacement for SERIES out lets this library into Quicklisp | Colin | Verified for the pitch, in Quicklisp's public build code. Unverified: whether today's build runs that code |
| The kernel can be rewritten in CLOS at the same speed | Colin | Verified in the pitch's trial, in SBCL only. The changed copy wasn't available for this plan, so it wasn't run again |
| The kernel should use the MOP as well | Colin | Verified as possible: an operator as a funcallable instance that carries its fragment works in SBCL, ECL, CLISP, CCL and ABCL. Useful for operators only, as approved |
| The original has 174 commits and 567 tests, and exports a fixed set of names | Claude, in the pitch | Verified: 174 commits from 1997 to 2020, 567 tests, and 84 exported names. All 567 tests pass on SBCL, ECL and CLISP |
| The macros that replace `let`, `let*`, `multiple-value-bind`, `funcall` and `defun` are among the exports | Claude, implied by the pitch | Disputed: they are shadowed and not exported, and `series::install` brings them in. So they belong to the compatibility package |
| All the original tests can be ported to cl-falsify | Colin, implied | Verified in SBCL: it held all 567, with their forms and expected values unchanged, and all passed on the original |
| The original tests alone would not be comprehensive | Colin, implied | Verified: they leave out 12 of the 84 exported names, 3 of the 51 numbered messages and 336 of the 2040 branch outcomes in SBCL |
| A library built on this one can pin its minor version | Claude, in the pitch | Disputed: [ASDF can't, and Quicklisp doesn't](#what-was-wrong-or-missing) |
| `solve-expansion` needs one definition at a time | Claude, in the pitch | Disputed: pairs are ordinary, and in a trial one mechanism covered both |
| Series objects may stay structures if generalized-reference needs that | Claude, in cl-modern-series | Disputed: a standard class can't inherit from a structure class in any of the five Lisps tried, so `relaxed-power-series` couldn't be both a power series and a SERIES object, as approved |
| Duval's substitution avoids roots of leading coefficients | Claude, in the pitch | Verified in a summary of the paper, which writes uq + vm = 1 where the pitch has uq − vm = 1. The degrees add up as the tests expect: Σ eₖfₖ is the degree in y |
| The solver needs characteristic 0, or larger than the degree in y | Claude, in the pitch | Verified in the same summary. Poteaux and Weimann ask for more, larger than the total degree, for their faster algorithm |
| The block algorithm of the pitch's trial is van der Hoeven's | Claude, in the pitch | Partly verified: a summary of the paper of 2002 has the same blocks and the cost O(M(n) log n). M14 compares them line by line |

## What the other libraries need

**Old plan** says how the approved plan stood: *there*, *late* (promised for a later
release than the one that needs it) or *missing*. A milestone whose need was late
or missing would have been blocked, or would have built its own and changed it later.

### cl-modern-series

It starts after 0.1.0. The reference is its plan at commit `d84fa00`, on its open
pull request.

| Its milestone | What it needs from here | Interface | From | Old plan |
|---|---|---|---|---|
| M1, the package | Every name of SERIES 2.2.11, as the kernel's own symbols | The 84 exports, in `series-kernel` | 0.1.0, M9 | There |
| | New names listed apart, so that it can leave them out | `series-kernel:*new-names*`, a list | 0.1.0, M9 | There, with no name |
| | Internal names, for code that says `series::` | `series-kernel/compatibility`: the 23 names that its trial needed, `foundation-series` among them, and the `install` and shadowing macros of the pitch | 0.1.0, M9 | `foundation-series` missing |
| M2, the switch | No system and no package named `series` here | | 0.1.0, M1 | There |
| | The internal functions that SERIES's suite calls. The suite itself is in that library, not here | Seven of those 23 names | 0.1.0, M9 | There |
| M3, libraries that use SERIES | Series objects settled as classes or structures | [Choice 4](#choices) | Before M7 | Open |
| | Fixes for differences that it finds | A patch release between two milestones | After 0.1.0 | Missing |
| M4, documentation | The manual, and a kernel benchmark to link to | `docs/` | 0.1.0, M9 and M10 | The benchmark was late, with 0.2.0 |
| M5, release | This library in Quicklisp first | | 0.1.0, M10 | Late, with 0.2.0 |
| Its 1.0.0 | A frozen kernel interface | [The first layer](#the-interface-and-when-it-freezes) | 0.1.0 | Late, with 1.0.0 |

### cl-p-adic

It starts after 0.2.0, as approved.

| Its milestone | What it needs from here | Interface | From | Old plan |
|---|---|---|---|---|
| 0.1, M1, fields and balls | Rings whose elements aren't Lisp numbers, and may not be told from 0 | `coefficient-ring`, `ring-zero-p` with two values, `undecided-zero` | 0.2.0, M11 | The second value was missing |
| | A shared `valuation`, which says whether it is certain | `valuation` | 0.2.0, M12 | Late, with 0.3 |
| | A test for primes, the same as for `prime-field` | `prime-number-p` | 0.2.0, M11 | Missing |
| | Safety from breaking changes in a dist | The frozen layers | 0.3.0 | Impossible as planned |
| M2, lifting | Polynomials, their values and derivatives | `polynomial`, `polynomial-value`, `polynomial-derivative` | 0.2.0, M11 | Missing |
| M3, exp and log | Nothing | | | |
| M4, relaxed numbers | A class to subclass, and definitions by equations, also of several numbers at once | `relaxed-expansion`, `compute-term`, `expansion-term`, `solve-expansion`, `ill-founded-definition` | 0.2.0, M12 | Several at once were missing |
| | Products over ℤ before any carrying | `integer-ring`, `relaxed-product` | 0.2.0, M11 and M14 | `integer-ring` was missing |
| | A causality test that works with any test library | `check-causality`, in the system `cl-power-series/checks` | 0.2.0, M12 | There, with no home |
| | Printing that ends | Digits up to `*print-length*`, or a stated default when it is nil | 0.2.0, M12 | Missing: SERIES prints an endless series without end |
| M5 and M6 | Nothing more | | | |
| 0.2, polygons and roots | Polygons with coefficients known in part, and rational valuations | `newton-polygon`, `undetermined-polygon` | 0.3.0, M17 | Lower bounds were in cl-p-adic's pitch and not here |
| | Residues and lifts, and edge polynomials over the residue ring | `uniformizer`, `residue`, `lift-residue`, `residue-ring`, `edge-polynomial` | 0.3.0, M16 and M17 | There |
| | Greatest common divisors and squarefree parts | `polynomial-gcd`, `polynomial-squarefree-parts` | 0.2.0, M11 | Missing |
| 0.3, unramified extensions | Rings R[X]/(f), over ℚ_p and over a prime field | `quotient-ring` | 0.3.0, M18 | There inside the solver, not exported |
| 0.4, ramified extensions | The same, and polygons with fractional valuations | As above | 0.3.0 | Rational valuations were missing |
| 0.5, linear algebra | Nothing. It chooses pivots of least valuation, so it needs its own | | | |
| 0.6, factoring | Polygons from points that it computes itself, since the Montes algorithm repeats them with other valuations | `newton-polygon-from-points` | 0.3.0, M17 | Missing |

### cl-time-series

Its 0.1 and 0.2 need nothing from here, by its plan.

| Its milestone | What it needs from here | Interface | From | Old plan |
|---|---|---|---|---|
| M7 (0.3), operators | Truncated series over ℚ and double floats: products, reciprocals, expansions | `truncated-power-series` and M13's operations | 0.2.0, M13 | There |
| | Fractions of polynomials in the lag | `polynomial` | 0.2.0, M11 | Missing |
| | (1 − z)^d for a d that was estimated, so a float | `power-series-power`, with an exponent from the ring | 0.2.0, M13 | Rational exponents only |
| | Coefficients in and out as whole typed vectors, without one call for each | `make-truncated-power-series` with `:copy nil`, `coefficients`, `fill-coefficients` | 0.2.0, M12 | Missing |
| Its decision D1, before M7 | A fraction that is applied to a vector by recursion, not by expansion | `rational-function`, `apply-rational-function` | 0.4.0, M20 | The class was there, applying it was missing |
| M8 (0.4), F8.3, SERIES | A scan with several outputs, read by blocks, and a collector with several inputs | The kernel's scanning and collecting protocol | 0.1.0, M7 | Several were missing |
| M9 (0.5), several columns | Coefficients that don't commute | `ring-commutative-p`, and products that keep the order | 0.2.0, M11 | Missing |
| | Matrix fractions, and coefficients that change over time | Nothing: both stay in cl-time-series | | |

### cl-changepoint

**It needs nothing from here** in any of its nine milestones. It reads cl-time-series
0.1, whose core has no dependencies. Its online detectors take one observation at a
time, so a SERIES object can feed them without support on either side.

## The interface, and when it freezes

**Frozen** means that a name keeps its meaning until 2.0.0. It can gain optional
arguments and new methods. If a frozen name must go before 1.0.0, it stays for at
least one more release, with a warning. Everything else is marked
*provisional* in the manual. A provisional name that a released library already uses
goes the same slow way.

| Layer | Names | Arrives | Frozen | Tried first by |
|---|---|---|---|---|
| **1. SERIES** | The 84 names, the readers `#Z` and `#M`, `(series integer)`, and `series-kernel/compatibility` | 0.1.0 | **0.1.0** | The original tests, ported, and those added to them |
| **2. The kernel's new names** | `feedback`, the classes of series and operators, the protocol for elements, scanning and collecting. Since 0.0.6: `define-series-operator`, `series-operator`, `series-operator-class`, `find-series-operator`, `operator-name`, `operator-lambda-list`, `operator-fused-form` and `apply-operator` | 0.1.0 | **0.2.0** | Power series |
| **3. The base** | Rings, polynomials, expansions, `valuation`, `relaxed-product`, the checks | 0.2.0 | **0.3.0** | cl-p-adic 0.1, M1 to M4, or a stand-in in the tests if it hasn't got there |
| **4. Polygons and quotient rings** | The rest of the valuation protocol, polygons, `quotient-ring` | 0.3.0 | **0.4.0** | The branch solver. cl-p-adic 0.2, if it exists by then |
| **5. Everything else** | Operations on power series, branches, rational and D-finite functions, exponents, several variables, evaluation | 0.2.0 to 0.8.0 | **1.0.0** | The full review |

So each dependent library can reach its own 1.0.0 before this one does:
cl-modern-series on layer 1, cl-p-adic on layers 3 and 4. cl-time-series uses layer 5 as
well, in optional systems.

**Names.** Those in the pitch's part 6 are approved. The other names here are working
names, and each milestone's plan settles its own. 92 of them, and the five that M6 adds, were
compared with the exports of SERIES, alexandria, serapeum, closer-mop, iterate, cl-falsify, cl-isaac,
hyperlattices and generalized-reference. One clashed: `compose`, with alexandria and
serapeum, so composition is `compose-power-series`. A test repeats that comparison at
every release.

**Keyword arguments.** A frozen generic function has to be able to gain one without breaking a
caller or a method that somebody else wrote. So each generic function that users call or extend
with methods, except a reader or writer of a slot and the standard's own, has both `&key` and
`&allow-other-keys` in its definition from the start, and so has each of its methods.

- With it in the definition, a call may have a keyword argument that no method knows. Code written
  for a later version runs on methods written for an earlier one.
- With it in the methods, the definition can name a new keyword argument later. Otherwise the
  standard makes each older method that doesn't name it an error.
- It costs a check: a misspelled keyword argument goes unnoticed. So the docstring of the generic
  function lists the ones it takes, and methods check their values.
- Where a call is made for each element, as in reading element n, the milestone measures what the
  keyword arguments cost, and passes the speed gate with them.

A test goes through every exported generic function and its methods, and looks for both. It's
there since 0.0.6.

## Choices

**All six are settled.** Colin took each as proposed here, on 2026-12-31. The first four
change or add to what was approved with the pitch, or settle what it left open.

1. **When the interface freezes.** *Settled:* in the five layers above. The approved
   plan freezes everything at 1.0.0. With no way to pin a version, every breaking
   change until then could break cl-modern-series, cl-p-adic and cl-time-series in
   a Quicklisp dist. The price is less freedom to correct layers 1 to 4.
2. **A wider 0.2.** *Settled:* it gets points 2 to 7 of
   [what was wrong or missing](#what-was-wrong-or-missing), of which polynomials are the
   largest. My guess is that they make 0.2.0 larger by about half a milestone. Without
   them, cl-p-adic and cl-time-series would write their own and change later. The
   smaller step was to leave polynomials out and pass bare coefficient vectors.
3. **Quicklisp at 0.1.0.** *Settled:* yes, since cl-modern-series can't enter before
   the kernel does. The library is then in Quicklisp under its name with no
   power series in it, and its description has to say so. The request asks for the
   source type `latest-github-release`, so that a dist takes the newest release and never a
   milestone in between. That needs a GitHub release for each minor version, and none
   for the tags between them. The alternatives were to submit at 0.2.0, or to use the
   type `git`, as for the maintainer's other libraries, which takes whatever is on the
   main branch.
4. **How generalized-reference recognizes a series.** Due before M7.
   - *Settled:* change generalized-reference to specialize on the class
     `foundation-series` in place of `structure-object`. In the original that class is a structure
     class, so one change serves both libraries. It costs the kernel nothing.
   - *The alternative* was to keep series objects as structures. The kernel would lose
     multiple inheritance, and a relaxed power series could no longer be a SERIES object
     itself. It would have to be scanned into one each time. The approved design of
     `relaxed-expansion` would change, for cl-p-adic too.
5. **LispWorks.** *Settled:* a run at 0.1.0, 0.2.0 and 1.0.0. The first two were
   approved. 0.1.0 matters most, because the kernel has code for LispWorks alone. The
   releases between them say that they are untested there.
6. **How much comes before 1.0.0.** *Settled:* all of it, in the approved order. No
   library waits for 0.5.0 to 0.8.0, so 1.0.0 could come right after 0.4.0 and the
   rest as 1.1 to 1.4. But generalized exponents and several variables are the
   hardest test of the interface, since they change what an exponent is. A fault that
   they show is cheap to mend before 1.0.0 and needs 2.0.0 after it.

## The modules of the kernel

Colin asked for the kernel as logical ASDF modules, each of them one source file or a
folder of files. SERIES is one file of 9,941 lines, the first 763 of them its change log.
M2 split it into 12 modules with 45 files, after a file for the package.

The split follows the real dependencies. A script opened the file's 587 top-level forms
and listed what each one uses: functions, macros, variables, types, and the functions
that it names. Definitions that call each other in a circle are few, and each circle fits in
one file. So **no two modules depend on each other**, and neither do two files.

| Module | Files | What it holds | Lines |
|---|---|---|---|
| `settings` | 1 | The switches, the special variables that the phases share, and the names of the redefined forms | 100 |
| `utilities` | 7: `expansion`, `types`, `binding`, `sequences`, `forms`, `constants`, `declarations` | What knows nothing of series: number types, lists, taking code apart and building it, constant folding, declarations, and bindings that last while a form is expanded | 1060 |
| `conditions` | 1 | The numbered errors, warnings and restriction violations | 60 |
| `fragments` | 4: `structures`, `code`, `operations`, `operators` | The classes `frag` and `sym`, their code, and joining, copying and linking them. The class of operators | 840 |
| `walker` | 2: `macroexpansion`, `walk` | Macro expansion with renaming, and the walk over a form by templates | 310 |
| `series-objects` | 1 | Physical series, image series, generators, and printing | 240 |
| `graph` | 5: `types`, `fragmentation`, `special-forms`, `expressions`, `declarations` | Turning an expression into a graph of fragments, and the templates of the special forms | 490 |
| `code-generation` | 4: `types`, `variables`, `loops`, `physical` | Turning a fragment into a loop, with its variables and their types, and the unfused form | 570 |
| `merging` | 8: `coercion`, `substitution`, `dead-code`, `ports`, `on-line`, `off-line`, `splitting`, `phases` | The phases that make one fragment of a graph, and `mergify`, which runs them | 1220 |
| `definers` | 6: `defs`, `operators`, `defun`, `fragl`, `fragment-parts`, `series-operators` | `defS`, how an operator gets its name, the series `defun`, the forms that state a fragment, and the definer of users' operators | 410 |
| `library` | 10: `collectors`, `special-forms`, `mapping`, `iteration`, `alteration`, `scanners`, `transducers`, `gatherers`, `producing`, `literals` | Every series function and macro that users call | 3260 |
| `installation` | 1 | `install`, and the feature | 50 |

The lines are those of 0.0.2, without the notice at the head of each file. `expansion` is new in
0.0.5. The two files called `operators`, `fragment-parts` and `series-operators` are new in 0.0.6.
They aren't among them.

In this Hasse diagram a module stands above those it uses.

<!-- diagrams.lisp: modules -->
![Hasse diagram of the kernel's modules, each above those it uses: settings uses package; utilities uses package; conditions uses settings and utilities; fragments uses conditions; series-objects uses conditions; walker uses fragments; graph uses walker; code-generation uses fragments and series-objects; merging uses graph and code-generation; definers uses merging; library uses definers; installation uses library](docs/assets/images/hasse/modules.svg)
<!-- end of modules -->

The definition states each dependency that isn't implied by another, for modules and for
the files in them:

```lisp
:components
((:file "package")
 (:file "settings" :depends-on ("package"))
 (:module "utilities"
  :depends-on ("package")
  :components ((:file "types")
               (:file "expansion")
               (:file "binding")
               (:file "sequences" :depends-on ("binding"))
               (:file "forms" :depends-on ("sequences"))
               (:file "constants")
               (:file "declarations" :depends-on ("types" "sequences"))))
 (:file "conditions" :depends-on ("settings" "utilities"))
 (:module "fragments"
  :depends-on ("conditions")
  :components ((:file "structures")
               (:file "code" :depends-on ("structures"))
               (:file "operations" :depends-on ("structures"))
               (:file "operators")))
 (:module "walker"
  :depends-on ("fragments")
  :components ((:file "macroexpansion")
               (:file "walk" :depends-on ("macroexpansion"))))
 (:file "series-objects" :depends-on ("conditions"))
 (:module "graph"
  :depends-on ("walker")
  :components ((:file "types")
               (:file "fragmentation" :depends-on ("types"))
               (:file "special-forms" :depends-on ("fragmentation"))
               (:file "expressions" :depends-on ("fragmentation"))
               (:file "declarations" :depends-on ("expressions"))))
 (:module "code-generation"
  :depends-on ("fragments" "series-objects")
  :components ((:file "types")
               (:file "variables" :depends-on ("types"))
               (:file "loops" :depends-on ("variables"))
               (:file "physical" :depends-on ("loops"))))
 (:module "merging"
  :depends-on ("graph" "code-generation")
  :components ((:file "coercion")
               (:file "substitution")
               (:file "dead-code")
               (:file "ports")
               (:file "on-line" :depends-on ("ports"))
               (:file "off-line" :depends-on ("on-line"))
               (:file "splitting" :depends-on ("on-line"))
               (:file "phases"
                :depends-on ("coercion" "substitution" "dead-code" "splitting"))))
 (:module "definers"
  :depends-on ("merging")
  :components ((:file "defs")
               (:file "operators" :depends-on ("defs"))
               (:file "defun" :depends-on ("defs"))
               (:file "fragl")
               (:file "fragment-parts" :depends-on ("fragl"))
               (:file "series-operators" :depends-on ("operators" "fragment-parts"))))
 (:module "library"
  :depends-on ("definers")
  :components ((:file "collectors")
               (:file "special-forms")
               (:file "mapping")
               (:file "iteration" :depends-on ("special-forms" "mapping"))
               (:file "alteration" :depends-on ("mapping"))
               (:file "scanners" :depends-on ("mapping"))
               (:file "transducers" :depends-on ("special-forms" "scanners"))
               (:file "gatherers"
                :depends-on ("collectors" "special-forms" "scanners"))
               (:file "producing" :depends-on ("gatherers"))
               (:file "literals" :depends-on ("scanners"))))
 (:file "installation" :depends-on ("library")))
```

**What moves.** Each file keeps the order of the original. Nine definitions leave the code
that they stand with there, and `install` goes to the end:

- `yes` and `no` go to `utilities/forms`, and `not-contained` and `not-contained-twice` to
  `utilities/sequences`.
- `must-be-quoted` goes to `conditions`, `vars-of` to `walker/walk`, and `promote-series`
  to `series-objects`.
- `process-top`, which every series function calls when it is expanded, goes to
  `definers/defs`, and `mergify` to `merging/phases`.

**One use isn't a dependency.** The macro behind `encapsulated` puts a call of `scan` into the user's
code, so `mapping` names `scan` without needing it loaded.

**One package.** All modules stay in `series-kernel`. The walker's templates and the generated
code name internal functions by symbol, and 17 original tests call internals. M9 adds the
package for compatibility.

**What it prepares.** Each later change to classes has its own place:

- M4 changes only the definitions that a fault needs.
- M5 brings one file at a time to the style guide.
- M6 turns the two structures into classes in `fragments/structures`, and the operators in
  `fragments/operators` and `definers`.
- M7 replaces the series objects in `series-objects`, and touches `code-generation/physical`
  and `library/scanners`.
- M8 adds `feedback` as a file in `library`.

**How it is proved that nothing changed:**

1. Every top-level form that is left of the original is in exactly one file, equal to the
   form in SERIES's release. Every form or branch that is gone is on a list, with its
   reason. `tests/tools/forms.lisp` checked both until M5, which changes every file. In M4
   it also held that only the definitions listed for a fault differ. Since then the
   comparison of the loops does it.
2. Each file compiles in a new image that has loaded only what the definition says it needs,
   without a warning about anything undefined. `tests/tools/isolation.lisp` checks this.
3. The 569 tests pass on every Lisp where they pass now.
4. The comparison finds the same values, reports and loops in all 554 forms.

## How the tests are organized

Tests are written in [cl-falsify](https://github.com/thephoeron/cl-falsify), as approved,
with seeded trials for the algebraic laws. On 2026-12-31 Colin settled how SERIES's own
tests are split between two libraries:

- **This library** ports all 567 of them to cl-falsify, and adds tests until the whole
  kernel is covered.
- **cl-modern-series** includes the original tests themselves, and more in the same
  style, to show that it conforms to the original interface.

| System here | What it holds | Depends on |
|---|---|---|
| `cl-power-series/kernel/tests` | The ported tests from M1 on, the added ones from M3 on, and the comparison with the original | The kernel and cl-falsify |
| `cl-power-series/tests` | The tests of the algebra, from M11 on | The library, its checks and cl-falsify |
| `cl-power-series/checks` | The causality test, as functions that return what they found | The library, and no test library |

Other libraries load the third in whatever they test with. Our own tests call the same
functions from cl-falsify.

### The port

- **One for one.** Each original test becomes a test of its own in cl-falsify, written
  out in full, with the same form and the same expected values. Its name and claim say
  what it tests, where the original has only a number. The suites follow the subjects of
  the original file.
- **The ways of running a form come along.** 445 of the tests run their form both
  optimized and not, and the two results must agree. 25 define a series function first
  and then do the same. 81 expect a numbered error, warning or restriction violation, and
  the other 16 use rarer ways.
- **A record** lists each original test with its port, as Lisp data. A test reads the
  original file from SERIES's release in Quicklisp, and fails unless every original has
  exactly one port with an equal form and equal values, or a written reason for the
  difference.
- **The port runs on the classic SERIES as well,** in an image of its own, on every Lisp
  where the classic loads. A port that fails there is a mistake in the port.
- **The original file** comes in with the merged history. M1 removes it from the tree
  once the port has passed both checks. It stays in the history, in SERIES's release and
  in cl-modern-series.

### The reference

From M1 to M10 the reference is SERIES 2.2.11, loaded from its release in Quicklisp in an
image of its own. A test that is added for a feature of the original runs there first,
so it states what the original does and not what we assume. Where the original looks
wrong, the difference is written down and put to Colin. Once it's fixed, the tests state both
sides, and `kernel/changes.sexp` lists what differs. Only new features, such as
`feedback`, are tested on the kernel alone.

### What makes the tests comprehensive

Five measures, each with a list in the repository that a test or CI checks. M3 meets the
first four, and [MEASURES.md](kernel/tests/MEASURES.md) is the list. The fifth is met at
each release.

| Measure | The original tests | What it has to be | In 0.0.3 |
|---|---|---|---|
| Exported names that a test uses | 72 of 84 | All 84, the readers `#Z` and `#M`, and `(series integer)` | All |
| Situations for each name: optimized and not, no element, one, inputs of different lengths, an input that ends early, a declared type, off-line use | Not counted | Every one that applies to the name | All |
| Numbered messages that the code can give in SBCL | 48 of 51 | All, or a stated reason that no program can cause it | All 51 |
| Branch outcomes in SBCL, by sb-cover | 1704 of 2040, or 83.5% | All, or a stated reason for each that is left | 2024 of 2040, and 16 reasons |
| Deliberate breaks that the tests catch | Not tried | All, with at least one break in each file | 241 tried |

A later milestone keeps them met for what it adds. MEASURES.md has the present numbers.

0.0.3 was tried with two kinds of break in SBCL:

- **A test turned round,** 97 times: 60 anywhere, and one in each of the 37 files that have
  a function with a test in it. All but three are caught, one of them since a test was made
  stricter. Of the three, two change no value, and the comparison of the loops sees one of
  those. The last matters only to a macro that changes the form it's given, which Common
  Lisp doesn't allow.
- **A numeric comparison shifted by one,** such as `<=` for `<`, 144 times: every `<`, `>`,
  `<=`, `>=`, `plusp` and `minusp` in the kernel, and every `=` and `zerop` both ways.
  `kernel/tests/boundaries.lisp` has the 16 tests that this called for, and 102 are caught
  with them. The other 42 change no result that is defined. Most are of lengths, counts and
  positions, which never go past the boundary.

The 12 names that no test uses are `collect-ignore`, `collect-product`,
`collect-stream`, `scan-stream`, `gather-next`, `gather-result`, `gatherlet`,
`fgather-result`, `fgatherlet`, `*series-expression-cache*`, `*last-series-loop*` and
`*last-series-error*`. The original's test harness reads the last two. The messages that
no test expects are the errors 50, 99 and 100.

### Tests of internals

17 of the original tests (389 to 405) call seven internal functions, and four more (385
to 388) look into the generated loop. A comment in the original says that its tests of
internals would probably have to change with them. All 21 are ported with the rest, into a
suite of their own. They stay as they are for as long as M6 can keep those functions. If
it can't keep one, that goes to Colin first, because cl-modern-series runs the originals.

The comparison of all generated loops with the original's stays here and isn't
repeated in cl-modern-series.

### The notice

A ported test is a changed copy, and M.I.T.'s notice asks to appear in all copies. So
every file with ported tests keeps it. Added tests are in files of their own, under the
MIT licence. That reading of the notice is mine, not a lawyer's.

## At every release

Each of 0.1.0 to 1.0.0 has this in its last milestone, before the pull request is
called ready:

- **Tests:** all of them on SBCL, CCL, ECL, ABCL, Clasp, CLISP and CMUCL, in the most
  recent binary release of each (Clasp: the developers' nightly package). Only SBCL
  has to pass. Every result is in the README. Branch coverage with sb-cover, and
  deliberate breaks that the suite must catch.
- **The other libraries' tests,** run against the new version, for each that has a
  release.
- **Benchmark:** results and times, both measured for this very version, beside the
  last release and the reference implementations on the same machine. A difference in
  results stops the release. A slower time is reported and doesn't. The benchmark in
  the repository is Lisp only, and the others are described in prose with links to
  their sources.
- **Documentation:** a correct docstring on every definition, the manual, the change
  log, and the table of what is frozen.
- **Names:** the comparison with other libraries' exports.
- **A review** of everything changed since the last release.
- **For Colin:** the merge, the tag and the release, a LispWorks run where choice 5 has
  one, and any note to Quicklisp or Ultralisp, drafted for Colin to send.

## The speed gate

Checked in SBCL at each step from M4 to M10 with `tests/tools/compare.lisp`, on the least
times of runs in turns. M1 found that medians can't be used: with the same code, whole
images differed by up to 40% on a shared machine.

- **Fused loops:** the same as the original's, apart from the names of gensyms.
  A loop may differ only for a stated reason, and then it may be at most 5%
  slower, with no more allocation.
- **Unfused series:** at most 25% slower.
- **Macro expansion:** at most three times as long, and compiling a whole file
  at most 10% longer.

From M11 on, the kernel's benchmark runs again whenever a milestone touches the
kernel.

## What would stop the plan

- The original's behaviour can't be matched on SBCL after the split without
  copying its internals.
- Feedback fails for definitions that refer to each other, or for an operator
  that skips or adds elements. Then only that part stays unfused.
- The speed gate still fails after M7.

In the first and last cases the plan returns to an earlier design: this
library's own coefficient vectors, with the original SERIES as an optional
bridge. Most of the algebra is the same under both. cl-modern-series would then have no
kernel to stand on, and would be put to Colin again.

Later releases have stop conditions of their own, in their sections.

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
- **No GitHub Project** for this library or the four beside it.

# Release 0.1.0: the kernel

## M1. The original as the reference (0.0.1)

*Done when* every one of the 567 original tests has its port, the record shows no
difference that lacks a reason, and the ports pass in SBCL on the original and on its
copy here. They run on every Lisp in CI, with a cause recorded for each failure. The
comparison finds no difference between the original and its copy.

### F1.1 Repository and systems

- Merge SERIES's history, with its source under `kernel/` and M.I.T.'s notice
  in each file and in `kernel/LICENSE`. This pull request has to be merged with a
  merge commit: a squash would drop the 174 commits.
- Add `cl-power-series.asd` with the system `cl-power-series/kernel`, Claude
  as `:author`, Colin as `:maintainer`, and the version.
- Name SERIES's authors in the README, next to this library's.
- Add the front page of the library's site, in `docs/`, where the manual goes later.
  Diagrams are images drawn by a Lisp script, since the site shows Mermaid as code.

### F1.2 Comparison with the original

- Load the original from its Quicklisp release in an image of its own.
- Compare values, numbered warnings and errors, printed forms, and the
  generated loops with gensyms renumbered.
- Measure allocation, run time, macro expansion and compile time.

### F1.3 The port of the original tests

- Start `cl-power-series/kernel/tests` on cl-falsify, so that the same tests run on the
  kernel or on the classic, whichever the image holds.
- Port all 567 tests, with M.I.T.'s notice in each of their files.
- Write the record of originals and ports, and the test that checks it.
- Run the ports on the kernel and on the classic, on every Lisp in CI, and record the
  results, with the cause of each failure on CCL, ABCL and Clasp.
- Remove the original test file from the tree.

### F1.4 Continuous integration

- Add a GitHub Actions workflow on Linux for SBCL, CCL, ECL, ABCL, Clasp, CLISP
  and CMUCL, with only SBCL required to pass and every result visible. It runs only
  when Lisp source or the workflow itself changes.
- List each implementation, version and result in the README.

## M2. Dead code out, and the split into modules (0.0.2)

*Done when* the four checks under [The modules of the kernel](#the-modules-of-the-kernel) pass,
and every reader conditional that is left names a Lisp that stays. The code moves only after
Colin has seen the layout.

### F2.1 Lisps that go

- Remove the code for Symbolics Genera and the older Lisp machines, GCL, MCL,
  Scieneer CL, CMUCL 18, Allegro 5 and 6.1, and Lisps from before the ANSI
  standard.
- Check first whether Scieneer CL is still maintained.

### F2.2 Switches that nothing turns on

- Remove `series-plain`, `cltl2-series`, `old-scan-range`, `extensions` and the
  code marked to be ignored.
- Show that the generated loops haven't changed.

### F2.3 The split

- Move the code, unchanged, into the 12 modules, with M.I.T.'s notice in each file.
- Move the change log out of the code, into `kernel/HISTORY`.
- Add the tools for the first two checks, and run them in CI.

### F2.4 The system and CI

- Let `(asdf:test-system "cl-power-series")` run the kernel's tests.
- Run CI on pull requests as well as on pushes, for the same paths.

## M3. The missing tests (0.0.3)

*Done when* the first four measures of
[a comprehensive suite](#what-makes-the-tests-comprehensive) are met. The dead code is gone
by then, so no test is written for a branch that disappears, and each added test names the
module that it covers. *Risk:* this is a large pull request. If it grows too large to review,
it is divided by module, one version for each part.

### F3.1 The tests that the original lacks

- Test the 12 exported names that no original test uses, then the 8 that only one or two
  use, then every other name in the situations that apply to it.
- Cause each numbered message, or show that no program can.
- Test the branch outcomes that nothing exercises, 336 in SBCL before the dead code goes.
- Run each added test on the classic first.
- Where the original is at fault, leave the code as it is and describe the fault in
  [FAULTS.md](kernel/FAULTS.md). When each is fixed is Colin's to settle.

## M4. The faults of the original (0.0.4)

*Done when* each of the 20 faults that M3 found, and each that turns up while they are fixed,
gives the right result, optimized and not, the 567 original tests pass unchanged, and everything
that no fault touches gives the same values, reports and loops as before. *Risk:* some faults
lie in how loops are merged. A fix there changes loops, and may touch some that were right.

### F4.1 Checks for code that changes

- Keep one list, `kernel/changes.sexp`. For each fault it has the definitions that the fix
  changes or adds, and the forms in the tests whose value, report or loop then differs from
  the original's.
- Let the check of the forms accept only the listed definitions, and the comparison only the
  listed forms. An entry that no longer differs fails too, so the list can't grow stale.
- Let each test of a fault state both sides: the classic SERIES still has the fault, and the
  kernel gives the right result.

### F4.2 The fixes

- Fix the 20 faults of 0.0.3, one cause in each commit, and turn its tests from expected
  faults into ordinary ones.
- Fix the eleven faults that came to light on the way in the same release. Colin had the four
  that were left put here on 2027-01-01. The work on those showed four more, and the review of
  it the last three.
- Follow SERIES's documentation where it settles what is right. Where it doesn't, the choice
  goes to Colin.
- Run each fix on all of the tests, and on random expressions made up for it: series of any
  length with several readers, gatherers, and series functions. Compare the values with a
  separate model on plain lists too, and count how many of the expressions become loops.
- Pass the speed gate.

### F4.3 What stays

FAULTS.md also lists three weaknesses without a test. They aren't part of this milestone.

- `producing` reads every input off-line. A fix would change loops that give right results,
  so it goes with the operators in M6.
- `delete1a` doesn't stop when the item isn't in the list, and `defs-1` seemed to put a
  declaration in one list too many. Nothing in the kernel reaches either, so both went with the
  style in M5, where the second turned out to be right.

## M5. Style and docstrings (0.0.5)

*Done when* the tests run on Clasp and ABCL, or the reason that they can't is known, and no
definition lacks a docstring.

### F5.1 One consistent style

- Bring every file to the style guide of *Learn Lisp The Hard Way*, and check
  the loops after each file.
- Take the check of the forms out of CI, since every file changes. Before that, compare every
  definition and every loop with 0.0.4, file by file.
- Put a check of the layout and the docstrings in its place.
- Make `delete1a` stop at the end of its list, and test what `defs-1` does with a declaration.
- Give the constants plus signs, and mend a misspelt internal name. No exported name changes.

### F5.2 Docstrings

- Write one for every definition, and check the existing ones against the code.

### F5.3 Clasp and ABCL, where the tests don't load

- Replace `compiler-let` with portable code, since the ANSI standard dropped it. Clasp doesn't
  have it, which stops the original there. `expansion-let` binds special variables while the
  forms in it are expanded, through a symbol macro that the expanders look up.
- The original's test 491 calls `compiler-let`, so that stays a name of the package: the Lisp's
  own, or `expansion-let` on Clasp.
- Rewrite the calls in `destarrify-1` that ABCL's compiler gets wrong. After a call of
  the function itself inside `multiple-value-call`, compiled code passes the values of
  that call twice when another argument follows. With that function interpreted, all 569
  tests pass in ABCL 1.9.2.
- Run the tests on both, and list each fault of the Lisp itself with an example.

## M6. The graph in CLOS (0.0.6)

*Done when* the loops are the same as before, but for those of `producing`, and the speed gate
passes. *Risk:* 17 original tests call seven internal functions, `make-frag` and
`make-general-setq` among them, so these keep working on the new classes, or go to
[Colin](#tests-of-internals). They do keep working, unchanged.

### F6.1 Fragments and ports

- Turn both structures into classes, as in the trial, with generic functions
  for the walks over them. They were lists, and a substitution in one went through its links too.
  Now each method says which parts a walk goes through.
- Keep `find-alter-form`, `gather-sanitize`, `slet1` and `slet*`, which nothing uses, as Colin
  settled on 2027-01-02.

### F6.2 Operators

- Make each operator a funcallable object that carries its fragment, through
  `closer-mop`. It takes the place of two entries on the property list of its name. The collectors
  of SERIES stay macros, and their objects are the functions that `mapcar` can take.
- Let users add an operator with a fused and an unfused form by methods. These take
  [later keyword arguments](#the-interface-and-when-it-freezes).
- Give users a definer, `define-series-operator`, as Colin settled on 2027-01-02. Operators are
  first-class: each has a class of its own, with a metaclass, and each is a function. So they're a
  case where a definer is right, and not only shorter than a class and two methods. Its option
  `:fused` makes the loop from other operators. `:fragment` states a new one, with a name for each
  part that `fragl` takes by position. The code without a loop comes from the same option.
- Make a user's collector a function with a compiler macro that begins the loop, so its name can go
  to `mapcar`. Warning 28 isn't given for an argument of such a function.
- Let the first input of `producing` pass in step with the loop where it can, so that its
  loops get shorter. SERIES's documentation says that it does, so this is
  [a fault](kernel/FAULTS.md#producing-whose-first-inputs-are-off-line) too.
- Pass the speed gate. On 2027-01-02, in SBCL 2.7.0, the kernel took 0.87 to 1.01 times as long as
  the original for three of the fused loops, 0.98 to 1.00 for unfused ones, 1.36 for macro expansion
  and 1.01 for compilation. These compare the least times of three runs. The fourth fused loop, over
  a vector of floats, took 1.18 there. Its machine code is the same as the original's, but for the
  address of a function that it calls once before the loop. So ten compiled copies of it from each
  side were timed in turns, in one image, 300 times each, as `tests/tools/copies.lisp` does. The
  fastest copy took 2.63 ms on both sides, and the slowest 3.09 in the original and 3.12 in the
  kernel. Copies of the same code differ by more than the gate, most likely with where they land in
  memory, and the kernel's loop is as fast as the original's.

## M7. Series objects in CLOS (0.0.7)

Needs the change to generalized-reference from choice 4. *Done when* the speed gate
passes, reading in order included, and a class of series and a collection defined outside
the kernel work, fused and unfused.

### F7.1 The vector-backed class

- Keep the elements in a growing vector, so that element n is read in constant
  time once known.
- Use unboxed storage for elements declared as double floats. In a trial it made reading
  a whole block 3.7 times as fast, and nothing faster that read one element for each
  call.
- Pass the speed gate, for reading in order as well.

### F7.2 The interface that users extend

- Generic functions for element n, for reading and writing a block of elements, for a
  generator, for scanning a collection and for collecting into one. They take
  [later keyword arguments](#the-interface-and-when-it-freezes), and the test for that starts
  here.
- Let a scan have several outputs and a collector several inputs, as `scan-alist` and
  `collect-alist` do.
- Tests in cl-falsify, with a class of series and a collection defined outside the
  kernel, one of them with two outputs.

### F7.3 Printing and types

- Keep the printed forms of the original.
- Keep `(series integer)` as a type specifier.

## M8. Feedback (0.0.8)

*Done when* single and mutual definitions agree fused and unfused, and every ill-founded
one signals the condition.

### F8.1 The strict delay

- Add `feedback`, which delays a series by one element and may take its own
  result as input, fused and unfused.
- Signal `ill-founded-definition` with the index of an element that depends on
  itself.

### F8.2 Definitions that refer to each other

- Build them as one delay for several series: all the delayed values are read before
  any new one is stored. The graph then has no cycle, and the trial's pair fused. Two
  separate delays would need an order between them that the graph doesn't state.
- State which operators can't stand inside a feedback loop, with tests.

## M9. Interface and manual (0.0.9)

*Done when* a stand-in for cl-modern-series, kept in the tests, passes the original's
own suite, read from SERIES's release in Quicklisp.

### F9.1 Exported names

- Export every name of SERIES 2.2.11 from `series-kernel`, 84 in all, with the same
  meaning, and test the list against the original's.
- List the new names apart, so that a replacement can leave them out.
- Export from `series-kernel/compatibility` the internal names that people reach with
  `series::`: `install`, the shadowing macros, `foundation-series`, and the rest of
  the 23 that cl-modern-series' trial needed.
- Try all three with a stand-in for the replacement, kept in the tests.

### F9.2 Manual

- Rewrite it in our own words, with M.I.T.'s notice kept in the supporting
  documentation as the notice asks.
- Add the parts that are new: classes, methods, feedback.

## M10. Release of the kernel (0.1.0)

*Done when* everything under [At every release](#at-every-release) is, on LispWorks too.

### F10.1 The kernel's benchmark

- Fused and unfused loops, macro expansion and compiling a file, against the original,
  on every Lisp in CI, as a page that cl-modern-series can link to.

### F10.2 Release 0.1.0

- Ask for a LispWorks run, and record its result in the README.
- Review the whole kernel, and freeze layer 1.
- Write the change log, the release notes and the request to Quicklisp (choice 3).

# Release 0.2.0: power series

## M11. Rings and polynomials (0.1.1)

*Done when* every law below holds over each ring, and over two rings that only the tests
define: 2 × 2 matrices, which don't commute, and numbers in ℚ₅ known in part, which may
not be told from 0. *Risk:* generic arithmetic that is slow. *Stop* if one dispatch for
each block can't come within twice the time of a loop written for the type.

### F11.1 The ring protocol

- `coefficient-ring` as a class, with the operations that a new ring must
  define, and one dispatch for each block of coefficients. They take
  [later keyword arguments](#the-interface-and-when-it-freezes). A kernel for a block, which a
  dispatch picks, is an ordinary function without any.
- `ring-zero-p` returns whether an element counts as zero, and whether that is certain.
  What can't be decided signals `undecided-zero`.
- `ring-invert` signals `not-invertible`. A field of p elements meets it when it
  integrates the coefficient before zᵖ.
- `ring-commutative-p`, and no product that swaps its factors.
- `ring-exact-p`, so that algorithms can refuse floats or avoid subtraction.

### F11.2 The rings

- Integers, rationals, complex rationals, prime fields, double floats and complex
  double floats. The complex ones were in M12 of the approved plan.
- A test for primes, exact below a stated bound and documented above it.
  cl-primality, in Quicklisp, tests with random bases and has a licence of its own
  (LLGPL), so the plan is to write one.

### F11.3 The tests of the algebra

- Start `cl-power-series/tests` on cl-falsify, with the laws of a ring as seeded trials
  that any ring can be run through. Every later milestone adds its own laws there.

### F11.4 Polynomials

- `polynomial` over any ring, with its degree, value, derivative, sum and product.
- Division, greatest common divisor and squarefree parts over a field.

## M12. Expansions and power series (0.1.2)

*Done when* 7-adic integers and a pair of mutual definitions run through the same
protocol as power series. *Stop* if a subclass needs more than one method to work.

### F12.1 Expansions

- `relaxed-expansion`, a subclass of the kernel's series class, and its
  protocol: one method, `compute-term`, gives term n from the terms before it. It takes
  [later keyword arguments](#the-interface-and-when-it-freezes) too.
- `solve-expansion`, for definitions by an equation in the expansion itself, or by
  several equations in several expansions.
- Terms are computed upwards from the first unknown one, so asking for a late term
  first doesn't use up the stack.
- Printing that ends, also when `*print-length*` is nil.
- Try it on 7-adic integers with the simplest carry operator, in the tests
  only.

### F12.2 Power series

- `power-series`, `relaxed-power-series` and `truncated-power-series`, with
  `solve-power-series`.
- `valuation`, with a second value that says whether it is certain.
- `coefficient`, whose second argument is documented as an exponent and not an index, so
  that 0.3.0 and 0.6.0 can use the same function.
- Coefficients in and out as whole vectors, without copying when asked.
- Sum, naive product, Hadamard product, derivative and integral.
- `equal-to-order-p`, and no predicate that claims full equality.

### F12.3 The causality test

- An input that signals an error when an operator reads a term too early, in a system
  of its own, `cl-power-series/checks`, that depends on no test library.

## M13. The algebra (0.1.3)

*Done when* the laws of calculus hold over every ring where they should, to 200 terms
exactly, and within stated bounds in floats.

### F13.1 Quotients and powers

- Reciprocal, quotient and integer powers, with a stated limit on the search
  for the first nonzero coefficient.
- Powers with any exponent from the ring, rational or float, by the differential
  equation.

### F13.2 exp, log, composition and reversion

- Each from its own recursive definition, and by Newton iteration for truncated
  series.
- Tests of the laws of calculus, and against known sequences.

### F13.3 Evaluation of a truncation

- Horner evaluation, through the polynomial.

## M14. Relaxed multiplication (0.1.4)

*Done when* relaxed and naive products agree at every size around a block boundary, also
when both factors are still being computed. *Stop* if the relaxed product isn't faster
below 10⁵ terms for some exact ring: it then stays out of the defaults.

### F14.1 Reading

- Compare the algorithm reconstructed for the pitch's trial with van der Hoeven's
  paper of 2002, line by line.

### F14.2 The block algorithm

- Relaxed products by blocks, with Karatsuba inside them, for exact rings, keeping the
  order of the factors.
- `relaxed-product` over the integers, exported, giving each coefficient before
  any carrying.
- Tests against the naive product on sizes around every block boundary.

### F14.3 Choosing the product

- Measure where each pays off, for small and large integers, rationals and
  prime fields.
- Keep the naive product for floats, with the reason in the documentation.

## M15. Release of power series (0.2.0)

Two milestones of the approved plan, benchmark and release, are one here, so that no
pull request holds documents alone.

### F15.1 Benchmark

- Catalan and Bell numbers and the tree function, exp, log and reversion, and
  the growth of both products, in Lisp only.
- Reference figures from SageMath's lazy series, FLINT, PARI/GP and FriCAS,
  measured outside the repository, with links to their sources and instructions
  in prose.

### F15.2 Documentation

- Quick start, and experiments that a reader can repeat.
- A page on time series, limited to what the algebra gives.
- A page on building another kind of expansion on this library, and one on adding a ring.

### F15.3 Release 0.2.0

- Everything under [At every release](#at-every-release), with a LispWorks run.
- Freeze layer 2.

# Release 0.3.0: Newton's polygon

The solver works in characteristic 0, or larger than the degree in y, for exact
coefficients and equations without repeated solutions. *Stop* if splitting K[c]/(s) makes the
solver's code more than the solver: it then returns only solutions over the base field, and
names the others by their edge polynomial. That is the second option of the pitch's
question 8, so Colin decides it.

## M16. Valuations, Laurent and Puiseux series (0.2.1)

*Done when* K((x)) and the test ring for ℚ₅ pass one set of tests for the protocol.

### F16.1 The valuation protocol

- `uniformizer`, `residue`, `lift-residue` and `residue-ring`, beside `valuation`. All five
  take [later keyword arguments](#the-interface-and-when-it-freezes).
- Valuations are rational numbers, not only integers.

### F16.2 Series with other exponents

- `laurent-series`: a power series times a power of x.
- `puiseux-series`: a Laurent series in x^(1/q), with q carried through every operation.

## M17. The polygon (0.2.2)

*Done when* slopes and lengths match the roots' valuations for products of known factors,
over K((x)) and ℚ_p, and every polygon that depends on an unknown coefficient is reported.

### F17.1 `newton-polygon`

- Slopes, lengths and edge polynomials, for a polynomial over any ring with a valuation.
- Accept lower bounds for uncertain coefficients. Signal `undetermined-polygon` when one
  could lie below an edge.
- `newton-polygon-from-points`, for a caller that computes its own valuations.

### F17.2 The hyperfield experiment

- Slopes and multiplicities read both ways, as in the pitch, in the documentation and with
  no dependency.

## M18. Quotient rings that split (0.2.3)

*Done when* arithmetic in K[c]/(s) agrees with arithmetic in its factors, for products of
known factors.

### F18.1 `quotient-ring`

- R[X]/(f) for a monic f over any commutative ring here, itself a coefficient ring, exported
  for cl-p-adic's extensions.
- Signal `zero-divisor-found` with the factor that it exposes, and split the computation
  there.

## M19. The branch solver, and release 0.3.0

*Done when* every result, substituted into the equation, gives zero to the order asked for,
and ramification times conjugates adds up to the degree in y. *Risk:* coefficients that
grow fast. The benchmark states their size beside the time.

### F19.1 `puiseux-branches`

- The singular part by Duval's substitution, with the edge polynomial split by multiplicity
  only.
- The regular part through `solve-power-series`, and by Newton iteration for a truncation.
- Errors for floats, repeated solutions and too small a characteristic.

### F19.2 Release 0.3.0

- Tests: the pitch's seven equations, and random products of known branches, over ℚ and
  over prime fields.
- Reference figures from Singular, PARI/GP and FriCAS, as far as each offers the same.
- Everything under [At every release](#at-every-release). Freeze layer 3.

# Release 0.4.0: rational functions

## M20. Rational functions (0.3.1)

*Done when* a fraction, its expansion and its recursion agree exactly over ℚ.
Over floats the recursion is what a caller gets by default: in cl-time-series' trial the
expansion took about 1500 times as long on 10,000 points.

### F20.1 `rational-function`

- Two polynomials over a commutative field, reduced to lowest terms, with arithmetic.
- Expansion as a power series.
- `apply-rational-function`: a vector filtered by recursion, with given values for the
  past, in one typed loop.

### F20.2 The coefficient of zᴺ alone

- By Bostan and Mori's method, without the coefficients before it.

## M21. Padé approximants, and release 0.4.0

*Done when* every rational function within the bound comes back from its truncated
expansion, and one just outside it is refused.

### F21.1 Approximants and recurrences

- Padé approximants by the extended Euclidean algorithm, for exact coefficients.
- Recognizing a linear recurrence from enough terms, with the number of terms that a proof
  needs in the documentation. Floats are refused, since noise needs statistics.

### F21.2 Release 0.4.0

- Reference figures from FLINT and PARI/GP.
- Everything under [At every release](#at-every-release). Freeze layer 4.
- Put cl-time-series' own class of fractions to Colin: give way to this one, or wrap it.

# Release 0.5.0: D-finite series

## M22. Exact linear algebra, and the type (0.4.1)

*Done when* null spaces are right for random matrices of known rank over ℚ, prime fields and
rational functions.

### F22.1 A small exact solver

- Null space and solutions over a field, without fractions where the ring allows it.
  Internal, so that its later move to the EigenLisp standard libraries breaks nobody.

### F22.2 `differentially-finite-series`

- A series held as its recurrence and first values, or as its differential equation, and
  conversion between the two.
- Refuse a recurrence whose leading coefficient vanishes at a later index, unless the value
  there is given.

## M23. Closure, and release 0.5.0

*Done when* results agree term by term with the relaxed ones to several times the order of
the recurrence. *Risk:* recurrences grow fast under products. *Stop* if a product of two of
order 3 takes minutes: then only sums and products with a rational function stay.

### F23.1 Operations that stay D-finite

- Sum, Cauchy product, Hadamard product, derivative, integral, and composition with an
  algebraic series.
- Equality that is decided, not guessed, with the bound on the terms to compare.
- Coefficient N by splitting the product in halves.

### F23.2 Release 0.5.0

- Reference figures from an open-source system that has the same operations. Which one is
  settled when M23 is planned.
- Everything under [At every release](#at-every-release).

# Release 0.6.0: generalized exponents

## M24. Left-finite supports (0.6.0)

Exponents from any ordered commutative monoid, with finitely many below any bound.
*Done when* power, Laurent and Puiseux series are special cases that give the same results,
and Dirichlet series pass the known identities for ζ(s). *Risk:* the interface of 0.2.0 turns
out to assume whole numbers. *Stop* if that costs ordinary power series more than 10% of
their speed: the new type then stands beside them, with no shared parent but
`relaxed-expansion`.

### F24.1 The type

- Exponents as objects with a sum and an order, and terms listed in that order.
- Sum, product, reciprocal, and the operations that need no derivative.
- Refuse a support that isn't left-finite where it can be seen, and document where it can't.

### F24.2 Dirichlet series

- Positive integers under multiplication as exponents, with the Möbius and divisor functions
  as tests.

### F24.3 Release 0.6.0

- Everything under [At every release](#at-every-release).

# Release 0.7.0: several variables

## M25. Series in several variables (0.6.1)

*Done when* they agree with iterated power series, over a ring of power series, to the same
total degree.

### F25.1 The type

- Truncated and relaxed series by total degree, dense in each degree.
- Arithmetic, partial derivatives, substitution, and the implicit function theorem through
  `solve-expansion`.

## M26. Faster composition, and release 0.7.0

*Done when* the choice of method rests on measured crossovers on each Lisp. *Stop* if a
method isn't faster below 10⁵ terms on any Lisp in CI: it is then left out, and the
measurement is documented.

### F26.1 Composition

- Compare the recursive definition, Brent and Kung's method, and Kinoshita and Li's of
  2024.

### F26.2 Transforms for prime fields

- Number-theoretic transforms for suitable primes, inside relaxed blocks too, and other
  primes through several of them.

### F26.3 Release 0.7.0

- Reference figures from FLINT.
- Everything under [At every release](#at-every-release).

# Release 0.8.0: evaluation

## M27. Values with a proven bound (0.8.0)

Portable Common Lisp can't set how floats are rounded. So a bound is computed in exact rationals,
rounded outwards to a stated size. *Done when* the true value lies in every returned interval,
on functions with known values, and random majorants never fail. *Stop* if the intervals are too slow or
too wide to use: the bound is then returned as a number beside an exact partial sum.

### F27.1 Bounds on the tail

- A type for a bound: a majorant series, with its proof stated in the documentation.
- Bounds for the exponential, geometric and D-finite series, and through sums and
  products.

### F27.2 Evaluation

- An interval of rationals that holds the value, or an error when no bound is known.
- No float is ever returned as if it were the value.

### F27.3 Release 0.8.0

- Reference values from Arb, now part of FLINT.
- Everything under [At every release](#at-every-release).

# Release 1.0.0: the frozen interface

## M28. The full code review (0.9.0)

*Done when* every finding is fixed or written down with its reason.

### F28.1 Review

- Read the whole library against this plan and the pitch: code, docstrings, tests and manual.
- Look at every provisional name again. This is the last release that may change one.
- Run the tests of all the libraries built on this one.

## M29. Release 1.0.0

*Done when* the exported names are the list that Colin has seen, and nothing else differs from
0.9.0 but fixes.

### F29.1 The interface

- Put the list of exported names to Colin, and freeze it.
- Check once more that every exported generic function takes later keyword arguments.
- Ask for the last LispWorks run, and make the fixes that it needs.

### F29.2 Release 1.0.0

- Everything under [At every release](#at-every-release).

# After 1.0.0

These aren't milestones yet:

- The exact solver of M22 moves to the EigenLisp standard libraries once they offer linear
  algebra. It is internal, so the move is no breaking change, and no release waits for it.
- Sharing a partly computed series between threads.
- Symbolic general terms.
- Whatever cl-p-adic measures as missing for fast relaxed products of digits.

# Trials for this plan

Throwaway scripts, in no repository. All ran on Linux on 2026-12-31, in SBCL 2.7.0, and where it
says so in ECL 21.2.1, CLISP 2.49.93+, CCL 1.13 and ABCL 1.9.2.

| Question | Lisps | Result |
|---|---|---|
| Does the original pass its own suite outside SBCL? | SBCL, ECL, CLISP | Yes, all 567 tests. M1 has since found the same on CCL and CMUCL. On ABCL and Clasp it doesn't load, and F5.3 has the reasons. Since 0.0.5 all tests of the kernel pass there too |
| Does the split into 12 modules change anything? | SBCL, CCL, ECL, CLISP | No. In a throwaway copy, made by a script and with the dead code still in, all 569 tests pass on all four. In SBCL the values, reports and loops of all 554 forms are the original's, and each file compiles alone, with only what it depends on loaded, without a warning about anything undefined |
| Can cl-falsify hold the original tests? | SBCL | Yes. A script wrapped all 567, with their forms and values unchanged, and all passed on the original in 14 seconds |
| What do the original tests leave out? | SBCL | 12 of 84 exported names, 3 of 51 numbered messages, and 336 of 2040 branch outcomes, as in the pitch |
| Can a class be both a power series and a series object that is a structure? | SBCL, ECL, CLISP, CCL, ABCL | No, an error on all five. Between two standard classes it works on all five |
| Can an operator be called like a function and carry its fragment? | The same five | Yes. M6 has since found the same on Clasp, and on CMUCL with a lambda form of its own |
| Do definitions that refer to each other fuse? | SBCL | Yes: sine and cosine through one delay for both, written by hand on the original SERIES, gave one loop, no warning, and 60 right terms |
| Does one protocol serve all the needs above? | SBCL, ECL, CLISP, CCL | Yes, 13 checks of 13: mutual definitions, matrix coefficients, numbers that may be 0, a prime field's integral, a float exponent, √2 in ℤ₇ to 60 digits, causality, and polygons with lower bounds and rational valuations. Naive products only |
| What does unboxed storage save? | SBCL | Over 10⁶ double floats: a block read in 0.7 ms against 2.6, one element for each call no faster (17 ms against 13). Filling the vector allocated 33 MB either way, probably because a generic call boxes every float that it is given. So writing needs blocks as much as reading does |
| Can a dependency pin a minor version? | ASDF 3.3.1 | No. It asks for a minimum only |
| Do the planned names clash? | SBCL | One of 92 |

# Not verified

- **The pitch's changed copy of SERIES** wasn't available here, so its results (the same loops, the
  speed) are taken from the pitch. Mutual feedback was tried on the original SERIES, not through a
  `feedback` operator in the compiler.
- **LispWorks** wasn't run for this plan or for M1.
- **The port in the trial** was made by a script that evaluates each original form. The port
  itself is written out and compiled, which can bring up differences that the trial didn't.
- **A name counts as tested** when a test's form contains it. That says nothing about how well.
- **van der Hoeven's paper** was read as a tool's summary, of its first 100,000 characters of
  120,000. **Duval's** was read as a summary too, from a scan with damaged formulas.
- **Published versions.** arXiv lists no journal reference for Johansson's paper, for Kinoshita and Li's
  beyond FOCS 2024, or for Kedlaya's of 1998. Whether the texts differ from published ones isn't
  determined. Poteaux and Weimann's appeared in 2021, and I didn't compare it with the arXiv version.
- **From memory:** what Singular, PARI/GP, FriCAS and FLINT offer for M19 to M27, the bound below which
  a fixed set of bases proves a number prime, and that D-finite series are closed under composition with
  algebraic ones. Each is checked when its milestone is planned.
- **The limits in the stop conditions** (twice the time, 10⁵ terms, 10%, minutes) are my judgement,
  not measurements.
- **The size of M16 to M29** is a guess, and grows less certain with the number.
- **Quicklisp's build code** was read in its public copy, last changed in 2021.

# Sources

Beyond those in [PITCH.md](PITCH.md), which stay the main list:

- The build plans of [cl-modern-series](https://github.com/thephoeron/cl-modern-series),
  [cl-p-adic](https://github.com/thephoeron/cl-p-adic),
  [cl-time-series](https://github.com/thephoeron/cl-time-series) and
  [cl-changepoint](https://github.com/thephoeron/cl-changepoint), and their pitches, read in full
  on 2026-12-31.
- SERIES 2.2.11, Quicklisp release series-20131111-git, and its history at
  https://github.com/rtoy/cl-series
- D. Duval, "Rational Puiseux expansions", Compositio Mathematica 70 (1989) 119–154, as a summary:
  https://numdam.org/item/CM_1989__70_2_119_0/
- J. van der Hoeven, "Relax, but don't be too lazy", J. Symbolic Computation 34 (2002) 479–542, as a
  summary: https://www.texmacs.org/joris/relax/relax.pdf
- A. Poteaux and M. Weimann, "Computing Puiseux series: a fast divide and conquer algorithm",
  Annales Henri Lebesgue 4 (2021) 1061–1102, abstract: https://doi.org/10.5802/ahl.97
- J. Sorenson and J. Webster, "Strong pseudoprimes to twelve prime bases", abstract only:
  https://arxiv.org/abs/1509.00864
- GitHub's documentation on the latest release, which leaves out drafts and prereleases:
  https://docs.github.com/en/rest/releases/releases
- Quicklisp's build code and its list of projects: https://github.com/quicklisp/quicklisp-controller
  and https://github.com/quicklisp/quicklisp-projects
