# Novelty survey: CL-POWER-SERIES (working name)

Date: 2026-12-31, revised five times the same day · Written with the on-demand pitch, [PITCH.md](PITCH.md)
Author: Claude (generated on request) · Orchestrator: "the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com>

## Summary

This is a **metadata survey**: it searched names, descriptions, exported symbols, the dists' system indexes and code-search hits, then read the closest candidates. Name and description matching can miss a feature buried inside a larger library.

**Verdict: partly novel.** Power series exist in Common Lisp code, but nothing in the Quicklisp dist (2026-12-26) or Ultralisp (20261231012000) offers them, as far as this survey can tell.

- **Closest in features:** FriCAS, a computer algebra system built on Lisp. It has lazy, memoized Taylor, Laurent and Puiseux series and defines series recursively through a fixed-point operator. That covers most of the pitch's 0.2, but not as a Common Lisp library.
- **Closest as a library:** Weyl, on GitHub only: truncated series with fractional exponents, nothing lazy, under a custom licence.
- **Closest to series that extend themselves:** OlafMerkert/math-utils, on GitHub only: Laurent series over sequences that compute and remember their terms, found in the third revision.
- **Closest to the idea as asked:** `formal-power-series.lisp` in lpd3/rosetta, whose class keeps its coefficients in a SERIES object.

**Rare in Common Lisp outside FriCAS:** recursive definitions of series. Earlier versions of this survey said there were none. In math-utils the rule for a term may refer to earlier terms, so there is one, at a low level: it isn't an equation between series, and by my reading nothing reports an ill-founded definition. **Not found in any Lisp code searched:** relaxed multiplication, or a D-finite series type.

**p-adic numbers and Newton's polygon,** added in the first revision: no Common Lisp library was found for either. FriCAS has lazy p-adic numbers in its own language, and two Maxima-language packages cover the rest in part. p-adic numbers are now a library of their own, with a survey of its own in [cl-p-adic](https://github.com/thephoeron/cl-p-adic).

## What was searched

- **Quickdocs and Ultralisp**, the same words on both: power series, powerseries, taylor, laurent, puiseux, generating function, polynomial, polynomials, pade, composition, reversion, convolution, karatsuba, formal, hahn, dirichlet, lazy, infinite, stream, automatic differentiation, jet, jets, dual numbers, recurrence, computer algebra, symbolic, cas, maxima, weyl, fricas, axiom, reduce, holonomic, oeis, combinatorial, coalton, real numbers, series, flint, pari, athanor, truncated, rational function, transducer, hadamard, z-transform, autocorrelation, linear recurrence, newton. No hit was a power series library. Multi-word searches on Ultralisp match either word, so they are noisy.
- **Dist indexes:** Quicklisp `systems.txt` and Ultralisp `systems.txt` and `releases.txt`, names searched for the same ideas.
- **GitHub code search**, Common Lisp or `.lisp` files: "power series" (385 hits, mostly copies of Maxima), puiseux (128, mostly FriCAS's algebra compiled to Lisp), "formal power series" (7), "laurent series" (6), "lazy power series" (0), "relaxed multiplication" (0), "taylor series" (385), "power-series" (132), "cauchy product" (39), "generating-function" (34), power-series with defclass (34), "cl-power-series" in any language (0). Only the first 20 to 40 hits of each were looked at.
- **Web:** four searches for Common Lisp power series code and for the systems below.
- **Second round, for the revision:** on Quickdocs and Ultralisp, padic, p-adic, newton polygon, hensel, witt, valuation, hyperfield, tropical, algebraic number, root finding, factorization and newton-puiseux, with no relevant hit. GitHub code search: "p-adic" in Common Lisp (27 hits), padic in `.lisp` files (36), "newton polygon" (4) and "newton-puiseux" (8) in `.lisp` files, "tropical hyperfield" (0). All hits for the last two polygon searches come from one project, hydrastro/lizard, which is a Scheme written in C89 and not Common Lisp.
- **Third round, for a modernized SERIES:** GitHub code search for the names of SERIES's internal definers together (7 hits, all older copies of SERIES, mostly inside MCL), and one web search. Nothing newer turned up.
- **Fourth round, for p-adic numbers:** listed in their survey. It turned up math-utils, which the searches above had missed: its files are named for power series, but it was outside the hits looked at.
- **GitHub repository search failed** (HTTP 502 and 504). This lowers confidence: a repository of this kind with no code-search hit isn't ruled out.

## Closest candidates read

| Candidate | Where and licence | What it has | Overlap |
|---|---|---|---|
| FriCAS: `stream.spad`, `ystream.spad`, `sttaylor.spad`, `taylor.spad`, `laurent.spad`, `puiseux.spad`, `sups.spad`, `utsode.spad`, read in the parts that bear on this | github.com/fricas/fricas; modified BSD | Taylor series as lazy streams with naive on-line product, coefficientwise product, reciprocal, composition, Lagrange inversion, exp and log; fixed points by `Y`; Laurent and Puiseux domains; sparse series; Taylor solutions of ordinary differential equations | Large. No fast or relaxed product turned up in the files read. Written in Spad and used through FriCAS, not through ASDF |
| Axiom | From memory | FriCAS forked from it in 2007 (its README) | As FriCAS; not read |
| math-utils: `infinite-sequence.lisp`, `power-series.lisp`, `valuations.lisp`, `ultrametric-valuation-estimates.lisp`, read in part | github.com/OlafMerkert/math-utils; ASDF; no licence file seen; most work in 2016, last commit March 2026; in neither dist | Laurent series in 1/X over memoized infinite sequences; terms may refer to earlier terms; naive product, quotient, square and cube roots, reduction modulo a prime; valuations of rationals, polynomials and series; bounds by the ultrametric inequality; elliptic curves | Relaxed series with the naive product. No exp, log, composition or reversion found, equality compares a fixed number of terms, and coefficients follow its own generic arithmetic |
| Maxima: `hayat.lisp`, `series.lisp` | Read in a GitHub mirror; GPL | `taylor`: truncated series in one or several variables as exponent and coefficient pairs. `powerseries`: symbolic general terms. A Padé file exists (seen, not read) | Truncated arithmetic. Not lazy. Common Lisp throughout, with ASDF files in several copies, so it can be loaded whole, under the GPL |
| Weyl: `tpower.lisp`, `taylor.lisp` | github.com/OdonataResearchLLC/weyl; ASDF; custom Cornell licence | Truncated series with valuation, order and branch order (so Puiseux), any Weyl domain as coefficients, naive product, powers, quotient, reversion by a matrix inverse, substitution, Taylor expansion of expressions. A differential-equation solver is present but disabled | Truncated arithmetic over general coefficients. The licence asks for full redistribution, credit, best efforts to return improvements, and no use of Cornell's name in advertising |
| lpd3/rosetta, `src/formal-power-series.lisp` (480 lines) | GitHub; no licence file found | A CLOS class whose slot holds a SERIES object; arithmetic, reciprocal, integer powers, derivative, integral, sin and cos | The idea as asked. Every coefficient is read with `collect-nth`, so the product is cubic or worse. By my reading its reciprocal goes wrong from the coefficient of z² on; I didn't run it |
| Athanor, `math/finite-jet.lisp` (842 lines) | github.com/Aneesh495/athanor; MIT | Exact truncated series over ℚ to order 256: arithmetic, composition, reversion to order 32, Padé approximants, many combinatorial examples | Truncated arithmetic over ℚ, as one file of an optimizer |
| NeoGenera, `lisp/math/84-series.lisp` (267 lines) | github.com/jhbadger/NeoGenera; MIT | Truncated series with rational exponents and symbolic coefficients; residues | Truncated Puiseux series within an environment's algebra system |
| Rosetta Code, Common Lisp entry | Read in the RosettaCodeData mirror | Two short listings: the package and delay and force | Fragment |
| cl-competitive, `mod-polynomial.lisp` | GitHub; public domain, CC0 or MIT by file | Polynomials modulo a number; its division gives series quotients | One operation |

### For p-adic numbers and the polygon solver

| Candidate | Where and licence | What it has | Overlap |
|---|---|---|---|
| FriCAS: `padic.spad` | github.com/fricas/fricas; modified BSD | Lazy p-adic integers and rationals, also with balanced digits; square roots, with no case for p = 2; roots of polynomials lifted from simple residues | Large with the p-adic library's relaxed numbers. No polygon solver was found: "Newton polygon" appears only in a file on linear differential operators |
| jlapeyre/mext, package `implicit` | GitHub; Maxima language | `imp_taylor`, `imp_puiseux`, and `imp_newton` for all branches by Newton's diagram | The solver of 0.3, but as code for Maxima |
| josanvallejo/padics | GitHub; Maxima language | p-adic arithmetic with finite segments (Hensel codes). Its README describes it as slow | Finite precision only |
| CLISP's PARI module | CLISP; not loaded | Access to PARI's p-adic type | CLISP only, and needs PARI, a C library |

A p-adic hit in an ACL2 file, `legendre.lisp`, wasn't read. PARI/GP, SageMath and FLINT have p-adic numbers as well, from memory.

## Dist archives checked

Each was downloaded from its dist, checked against the index's MD5, searched for power series, Taylor, Laurent, Puiseux, generating function, Cauchy product and reversion, and deleted. None was loaded.

- **Quicklisp:** clml, computable-reals, folio2, generic-cl, math, kenzo, dual-numbers, gsll, generators, numerical-utilities, symath, cl-ana, mgl. Hits: gsll binds one GSL function that turns a divided-difference polynomial into Taylor form. The hits in clml, kenzo and cl-ana weren't about a power series type.
- **Ultralisp:** cl-polynomial (factorization of integer and finite-field polynomials, with a number-theoretic transform; BSD), cl-forward-diff, ratmath. No series.
- **CLML's time-series part** has autoregressive, state-space, exponential-smoothing and change-score code. No generating functions.

**SERIES itself** was read and tested; the pitch has the results. Copies of it exist on GitHub (rtoy/cl-series, tokenrove/series and older ones). None supports Clasp: the package imports `compiler-let` from each Lisp it names, and Clasp isn't named.

**A modernized SERIES,** the subject of the second revision: none was found. The two copies on GitHub with a history, rtoy/cl-series (last commit March 2020) and tokenrove/series (last commit November 2013), were cloned and compared. Their `s-code.lisp`, `s-package.lisp` and `s-test.lisp` are identical to the Quicklisp release. rtoy/cl-series adds a licence file, a README and a system definition for current ASDF, and its last commit is the same as the head of the author's copy on gitlab.common-lisp.net. SERIES's CLiki page names no fork or successor, and mentions taps, a small library of extra functions for it.

SERIES has 263 function definitions, 75 of its own operator definitions and about 100 reader conditionals after its change log. Its licence is M.I.T.'s own notice, not the text now called the MIT licence, though its system definition and CLiki say MIT. In Quicklisp, folio2, generalized-reference and periods depend on it. A replacement, CL-MODERN-SERIES, is a library of its own, with a survey of its own in [cl-modern-series](https://github.com/thephoeron/cl-modern-series).

REDUCE's truncated power series package appeared in search results but wasn't read. REDUCE runs on its own Lisp dialects.

## Outside Lisp

- **SageMath** (GPL): lazy series with caches, `define` for recursive definitions, `define_implicitly` for functional equations that needn't be in fixed-point form, Hadamard product, reversion, Laurent, Dirichlet and symmetric-function variants. The model for the interface. Source read in part.
- **FLINT** (LGPL 3 text read): truncated series in C over many rings. The reference for speed. Documentation not read.
- **PARI/GP:** from memory, truncated series as a basic type.
- **Haskell:** McIlroy's "Power series, power serious" (1999) and libraries after it, such as yap-examples, whose module covers composition, inversion, Padé approximants and Riordan arrays (read as a summary).

## Name

No system or code named cl-power-series was found in either dist or by code search. Repository search failed, so a repository of that name isn't ruled out.

## Refused sites and failed searches

- **Refused by the workspace's network settings:** www.texmacs.org (van der Hoeven's papers), hal.science, www.cs.dartmouth.edu, rosettacode.org, maxima.sourceforge.io, doc.sagemath.org, flintlib.org, fricas.github.io, www.jstor.org, api.ultralisp.org. Sources on GitHub stood in for the documentation of Maxima, SageMath and FriCAS.
- **Stopped by a bot check, left alone:** dblp.org, hal.archives-ouvertes.fr.
- **Failed:** GitHub repository search, both queries.
