# Pitch: CL-POWER-SERIES (working name) — formal power series that compute their own coefficients, on a modernized SERIES, in portable Common Lisp

Date: 2026-12-31, revised six times the same day · Status: **approved by Colin on 2026-12-31, with every pick below and with the replacement for SERIES moved to a library of its own; pitch only, no code yet; novelty survey done: partly novel (prior art note: FriCAS has lazy power series with a fixed-point operator and p-adic numbers, but inside its own system and language; Weyl and math-utils, Common Lisp libraries in neither Quicklisp nor Ultralisp, have truncated Puiseux-capable series and memoized Laurent series respectively; one Rosetta Code solution already keeps a power series in a SERIES object); no modernized SERIES was found either; its own library, not a fold-in**
Author: Claude (generated on request) · Orchestrator: "the Phoeron" Colin J.E. Lupton <thephoeron@me.com>

## In short

- **What:** power series that compute and remember their own coefficients, over any coefficient ring, on a SERIES rewritten in CLOS.
- **Order:** the new SERIES in 0.1, power series in 0.2, Newton's polygon solver in 0.3. p-adic numbers, time series and CL-MODERN-SERIES, a replacement for SERIES, are libraries of their own.
- **Why it should work:** in a trial, SERIES with CLOS graph nodes passed its whole test suite and generated the same loops, and recursive definitions fused.
- **The cost:** 0.1 is the largest version, and there are no power series before 0.2.

## How this idea was chosen

Colin asked for this pitch while weighing the CL-CHANGEPOINT pitch of the same day. He was asking how that library should represent a time series, and proposed the SERIES library, or a generalization of it that encodes power series. So no unrelated candidates were generated and the variety rule wasn't applied. The alternatives below are designs within the idea.

After reading the first version, Colin asked for Newton's way of working with series: treating them like decimals, the step from there to p-adic numbers, and Newton's polygon as an equation solver early in the roadmap. The section on Newton and parts 6 and 7 of the idea come from that.

After the second version, Colin proposed another way to build it: clean SERIES up, split its one source file into modules, rewrite it with CLOS and the MOP without losing speed, and make that the kernel of this library, both a drop-in replacement for SERIES and an extension of it. A trial says it is feasible, so it is now the plan, and it comes first in the roadmap.

After the third version, Colin asked for time series and p-adic numbers as libraries of their own, built on this one as algebraic data types. Each gets a pitch of its own. So this one now says what it offers them, in part 6, and leaves the rest to them.

On approving it, Colin asked for one more library: the package that can take the place of SERIES. It is CL-MODERN-SERIES, with a pitch of its own. Both that library and this one can go into Quicklisp beside the original. The kernel stays here, in a package of its own.

Earlier documents: the run searched the full text of every earlier pitch and survey and the seven existing libraries' documents for this idea's terms (power series, generating function, formal series, Laurent, Puiseux, Taylor, Padé, automatic differentiation, polynomial, SERIES library, Weyl, Maxima, FriCAS, recurrence). It didn't read them line by line. None pitched, dropped or planned this idea. The nearest pool entries are Chebyshev approximation and rigorous interval arithmetic, both about approximating functions rather than about series as algebraic objects.

Open standards: none applies, so this sits outside EigenLisp Open Standards.

## Can SERIES do it?

**Yes, once modernized.** As it stands, SERIES (Quicklisp release series-20131111-git) is a good source and sink for coefficients and a poor engine for the algebra. A trial on a scratch copy removed the three obstacles without changing the code it generates.

### What the two notions share

Give K[[z]] its z-adic ultrametric. A causal operator, whose output coefficient n depends only on input coefficients 0 to n, is exactly a 1-Lipschitz map. A SERIES transducer whose ports are all on-line reads element n of each input and then writes element n of each output, so with unrestricted internal state it computes exactly the causal operators. The two pictures agree that far.

A recursive definition F = Φ(F) needs more. Φ must be a strict contraction: coefficient n of Φ(F) may depend only on coefficients 0 to n−1 of F. Then F exists and is unique, by completeness. SERIES has no notation for that feedback. Its manual assumes that the data-flow graph is acyclic once loops are written as tail recursions.

### SERIES as it stands

Tested in SBCL 2.7.0:

- **On-line operators work.** Partial sums, term recurrences, and even the Cauchy product with growing state fuse into one loop.
- **Recursion works only unfused,** through `catenate` and a hand-made deferred generator. Through `scan-fn` or `previous`, which read one element ahead, it exhausts the control stack.
- **Reading by index is slow.** A series is a memoized list, so element n costs n steps: 1000 reads spread over 100,000 known elements took 1.6 to 2 s and allocated 1.6 GB.
- **It can't be extended.** `series` is a `satisfies` type and not a class, and the graph nodes are lists.
- **Fusion pays.** A dot product of 10⁶ doubles took 2.1 ms fused, 1.1 ms with `loop` and 0.35 to 0.5 s unfused.

### What the trial changed

All in one scratch copy of the source, about 270 lines added and 90 removed, with the original beside it in another image:

| Change | Result |
|---|---|
| The two graph structures, `frag` and `sym`, became CLOS classes, with generic functions for the walks over them | All 567 tests of SERIES's own suite pass, and all 477 loops it generates are the same as the original's, once gensyms are renumbered |
| Series objects became CLOS classes whose elements live in a growing vector | The suite still passes. The 1000 reads by index take 4 ms. Reading in order takes about as long as before, with about 40% more allocation |
| A strict-delay operator, `feedback`, that the compiler accepts | E = 1 + ∫E now fuses into one loop. Unfused, a definition that depends on itself is reported with the element's index |
| A power series on that kernel, unfused: C = 1 + zC² to n = 1000 | 74 to 87 ms, against 73 to 98 ms for the same sums on a plain vector |

- **Run time:** a fused loop is the same code as before, so it costs the same. Dispatch happens only while the macro expands.
- **Compile time:** expanding six typical expressions went from 0.3–0.5 ms to 0.4–0.7 ms. Compiling the loops takes about 10 ms either way.
- **Speed needed care once.** With the element vector in a CLOS instance, unfused reading was about twice as slow as the original. A structure for that one internal record, and fewer generic calls for each element, won it back.
- **Plain CLOS did all of it.** Nothing in the trial needed the MOP.

## Newton's idea, and how far it goes

Newton opens the *Method of Fluxions* with the idea this library rests on. Expressions in letters stand to algebra as decimals stand to arithmetic: the terms run on to the right, each smaller than the last, and one adds, multiplies, divides and extracts roots by the rules learned for decimals (Introduction, ¶2). His examples then set the two side by side.

A series that extends itself is that idea as a program. What decides whether it runs is the direction of the carries:

| Numbers | Carries go | Can the leading digits be computed first? |
|---|---|---|
| Power series | Nowhere | Yes: coefficient n needs only coefficients 0 to n |
| p-adic integers | Toward higher powers of p, the way the computation runs | Yes: digit n needs only digits 0 to n |
| Real decimals | Toward the larger places, against the computation | No |

For reals the obstacle is real, not a matter of speed. After any number of digits of 0.333… + 0.666…, the digit before the point can still turn out to be 0 or 1. Exact real arithmetic therefore uses redundant digits or approximations with an error bound, as `computable-reals` does. So Newton's analogy runs as a program for series and for p-adic numbers, and not for ordinary decimals.

His other method finds the first term of each solution of a polynomial equation from the lower edge of the polygon of its exponents, then continues term by term. That is part 7 below.

## The gap

Power series are standard equipment in computer algebra: SageMath's lazy series, FLINT, PARI/GP, FriCAS and Maxima all have them, and Haskell has a tradition of short lazy implementations after McIlroy (1999). They serve generating functions, recurrences, differential equations, Taylor-mode differentiation, Padé approximants, perturbation series and linear filters.

Common Lisp has pieces and no library to depend on:

- **Inside whole systems:** Maxima and FriCAS do this well, but as computer algebra systems with their own data types.
- **Weyl:** a real Common Lisp library with truncated series over its own coefficient domains. It is in neither dist and carries a custom Cornell licence.
- **math-utils:** a Common Lisp library for one person's number theory, with Laurent series whose terms are computed on demand, remembered, and may refer to earlier terms. It is in neither dist, and I found no licence file.
- **Single files:** a Rosetta Code solution, the finite-jet file of an e-graph optimizer, and a file in a Genera-like environment.

Nothing in Quicklisp or Ultralisp offers power series at all, as far as a metadata survey can tell.

## The idea

### 1. A modernized SERIES as the kernel

- **Graph nodes, ports and series operators** are CLOS classes. Generic functions build, merge and print the graph while macros expand, and none of them is left in a fused loop.
- **Series objects** are CLOS classes. The usual one keeps its elements in a growing vector, so element n is read in constant time once known.
- **`feedback`** delays a series by one element and may take its own result as input. That is the strict contraction the theory asks for.
- **What users can extend with ordinary methods:** new classes of series, through a method that gives element n or a generator; new things to scan, such as a collection class of their own; new collectors; and new operators, each with a fused and an unfused form. Operators have a definer as well. When a type is declared, the choice is made as the macro expands. Otherwise it costs one dispatch before the loop, and never one for each element.
- **The MOP, through `closer-mop`, in one place:** an operator as a funcallable instance, so that one object can be called like a function and also carries the fragment used for fusion. Today those are two entries on a symbol's property list. Everything else is plain CLOS.

**Beside the original, and never in its place:**

- **Names:** the kernel's package is `series-kernel` and its system is `cl-power-series/kernel`, which depends on nothing in the algebra. This library defines no system and no package named `series`. In the trial both were loaded in one image, and each worked.
- **What stays the same:** the names it exports, the macros that shadow `let`, `let*`, `multiple-value-bind`, `funcall` and `defun`, the readers `#Z` and `#M`, printed forms, and the numbered warnings and errors. `(series integer)` stays a type specifier, so the class has another name.
- **SERIES's own definers stay** where compatibility needs them. New code adds one, `define-series-operator`. Operators are first-class objects, each with a class and a metaclass of its own, so they're a case where a definer is right.

**What it exports for a replacement to build on.** Existing code that asks for `series` can get the kernel through a separate library, CL-MODERN-SERIES. That library needs three promises, and they are part of this library's interface under SemVer:

- `series-kernel` exports every name that SERIES 2.2.11 exports, with the same meaning.
- New names, such as `feedback`, are listed apart, so that a replacement can leave them out. Otherwise they could collide with names in old code that uses the whole package.
- `series-kernel/compatibility`, a second package, exports the few internal names that people reach with `series::`, such as `install` and the shadowing macros. Every other internal name may change at any time.

**Licence.** SERIES carries M.I.T.'s own notice, an older permissive text that isn't today's MIT licence. It must stay in every copy and in the supporting documentation, and M.I.T.'s name may not be used in advertising without written permission. So `kernel/` keeps that notice, in each file and in its own `LICENSE`, and changes to it are offered under the same terms. The rest of the repository is under the MIT licence. The original's history, 174 commits from 1997 to 2020, is merged into the repository, so that authorship stays on record.

### 2. Power series that extend themselves

- `power-series`, an abstract class with a `coefficient-ring` and a `valuation`.
- `relaxed-expansion`, the shared parent of everything that computes its terms in order, whatever its terms add up to. It is a subclass of the kernel's series class, so every SERIES function can read its terms.
- `relaxed-power-series`, a `power-series` built on it.
- `truncated-power-series`: known modulo z^n and immutable, with the order carried through every operation.
- `solve-power-series`, a function that takes a function Φ and returns the F with F = Φ(F). It is `solve-expansion`, which works for every relaxed expansion, applied to power series. No macro and no custom definer are needed:

```lisp
;; E = 1 + integral of E, so E is exp(z)
(solve-power-series (lambda (e) (series-integral e :constant 1)))
```

- A definition that isn't a contraction signals `ill-founded-definition` with the index of the coefficient that depends on itself. In the trial, F = F, F = 1 + F and F = F′ were each reported at coefficient 0.

Equality of two series given by arbitrary rules is undecidable, so there is no equality predicate that pretends otherwise. `equal-to-order-p` compares up to a given order. Dividing by a series whose valuation isn't known searches up to a stated limit and then signals an error.

### 3. Coefficient rings as CLOS objects

- A ring is an instance: exact rationals, complex rationals, a prime field, double floats and complex double floats in 0.2. Elements stay ordinary Lisp numbers.
- Users add a ring by subclassing `coefficient-ring` and writing methods for a few operations. A ring of power series over a ring is itself a ring, which gives iterated series in several variables. I haven't tried that yet.
- Generic functions dispatch once for each block of coefficients, not for each multiplication. In the trial, squaring a double-float series of 2048 terms took 39.7 ms with a generic call for each operation and 1.1 ms with a typed kernel.

### 4. Operations

- **0.2:** sum, difference, scaling, Cauchy and Hadamard products, reciprocal, quotient, powers, derivative, integral, exp, log, composition, reversion, multiplication by powers of z, and Horner evaluation of a truncation.
- **Later:** Laurent and Puiseux series, the equation solver, rational functions, Padé approximants, linear recurrences, D-finite series, generalized exponents and several variables, as in the roadmap.

### 5. Multiplication

- **Naive on-line product:** always available, and the default for floats.
- **Relaxed (on-line) product by blocks:** van der Hoeven's algorithm, with Karatsuba inside the blocks, for exact rings. It gives coefficient n as soon as the inputs' coefficients 0 to n are known, so it works within recursive definitions.
- **Newton iteration:** only for truncated series, where the whole input is known.

The trial's relaxed product agreed with the naive one on the Catalan series modulo 2³¹ − 1 at all five sizes tried, 256 to 32,768 terms:

| Terms | Naive | Relaxed | Fewer coefficient products by |
|---|---|---|---|
| 1024 | 1.1 ms | 1.7 ms | 0.94 times |
| 4096 | 17.6 ms | 16.8 ms | 1.6 times |
| 16,384 | 281 ms | 163 ms | 2.7 times |
| 32,768 | 1.12 s | 0.49 s | 3.6 times |

So the gain is real but starts only around 4000 terms for cheap coefficients. The crossover for large integers isn't measured.

**Floats need the naive product.** Squaring exp(z) modulo z⁶⁴ in double floats, the worst relative error of a coefficient was 4.7 × 10⁻¹⁶ with the naive product and 6.8 × 10⁹ with Karatsuba. Series with decaying coefficients are the normal case, and Karatsuba adds and subtracts the large terms. Johansson's Arb paper reports the same effect for Karatsuba and FFT products. 0.2 therefore never picks Karatsuba for floats by itself.

### 6. What other libraries can build on

Power series are one kind of expansion. p-adic integers are another, and they show what this library has to share.

ℤ_p is the quotient ℤ[[z]]/(z − p). A series over the integers becomes a p-adic integer by one operator, which reduces each coefficient to a digit from 0 to p − 1 and passes the rest on. That operator is causal, so everything above it keeps working: the memoized vector, recursive definitions, the causality test and the relaxed product over ℤ. But the result isn't a power series over some coefficient ring, because digits don't add one by one. Over 𝔽₇, 1/(1 + z) has coefficients 1, 6, 1, 6, …, while 1/(1 + 7) in ℤ₇ has digits 1, 6, 0, 6, 0, 6. So p-adic numbers need the parent class and not `power-series` itself.

They are pitched as a separate library, CL-P-ADIC. For it, and for others like it, this library exports:

| Export | What it promises | Version |
|---|---|---|
| `relaxed-expansion` and its protocol | A class to subclass. A subclass writes one method, which gives term n when terms 0 to n − 1 are known. Memory, reading by index, SERIES functions and printing come with the class | 0.2 |
| `solve-expansion`, `ill-founded-definition` | Definitions of an expansion by an equation in itself, for any subclass | 0.2 |
| The causality test | A check for tests that an operator reads no term too early | 0.2 |
| `relaxed-product` over ℤ | Coefficient n of the product as a plain integer, before any carrying, as soon as terms 0 to n of both inputs are known | 0.2 |
| The coefficient-ring protocol | So that ℚ_p can be a coefficient ring like any other | 0.2 |
| The valuation protocol: `valuation`, `uniformizer`, `residue`, `lift-residue`, `residue-ring` | Methods for K((x)) here. Another library adds its own. `valuation` returns a second value that says whether it is certain or only a lower bound, because a number known to a limited precision may be zero | 0.3 |
| `newton-polygon` | Slopes, their lengths and edge polynomials, for a polynomial over any ring with that protocol | 0.3 |

These names are part of the exported interface, so changing them is a breaking change under SemVer. While the version is below 1.0, a library built on them should pin the minor version.

Going through ℤ[[z]] is the simplest correct way to p-adic integers, not the fastest. Berthomieu, van der Hoeven and Lecerf (2011) report a large constant cost for it and give relaxed algorithms that keep the carries small. That is for the other library to measure.

A time series library needs less: truncated series, the products of part 4, and later rational functions. The section on time series lists what the algebra gives.

### 7. Newton's polygon: solving P(x, y) = 0

`puiseux-branches` takes a polynomial P in x and y and returns every solution y as a series in a fractional power of x:

1. **Polygon.** Plot (j, i) for each term xⁱyʲ and take the lower hull. An edge of slope −m/q gives solutions that begin like x^(m/q).
2. **Edge polynomial.** Its roots give the leading coefficients.
3. **Substitute and repeat** until a root of the edge polynomial is simple. This is the singular part, and it is finite.
4. **Lift.** From there y = y − P/P_y(0, 0) is a contraction, so `solve-power-series` gives every further term. A truncated series can use Newton iteration instead.

What it needs:

- **Exact coefficients.** Deciding whether a coefficient is zero shapes the polygon, so floats are refused.
- **P squarefree in y.** Repeated solutions would never separate. The solver first divides by gcd(P, P_y).
- **Characteristic 0, or larger than the degree in y.** Puiseux's theorem fails otherwise. In characteristic p, yᵖ − y = 1/x has no Puiseux series as a root.
- **No factoring, and no roots of leading coefficients.** Duval's substitution x = zᵛtᑫ, y = tᵐ(zᵘ + w), with uq − vm = 1, avoids taking q-th roots. Splitting the edge polynomial by multiplicity is enough, as described next.

**When a leading coefficient is irrational,** as in y² = 2x² + x³, my pick is to compute in K[c]/(s), where s is the squarefree part of the edge polynomial. If a zero divisor turns up, it exposes a factor of s, and the computation splits in two and goes on. One result then stands for all its conjugates. Poteaux and Weimann (2018) also replace factoring by this dynamic evaluation. Its limit: a result can stand for several conjugacy classes at once if nothing forced them apart.

The trial's solver, over ℚ, found every solution of seven equations and confirmed each by substituting it back:

| Equation | Solutions found |
|---|---|
| y² = x³ + x⁴ | x = t², y = t³ + ½t⁵ − ⅛t⁷ + … (both solutions, t and −t) |
| y³ − xy + x² = 0 | y = x + x² + 3x³ + 12x⁴ + …, and x = t², y = t − ½t² − ⅜t³ − … |
| y² = 2x² + x³ | y = c(x + ¼x² − (1/32)x³ + …) with c² = 2 |
| xy² − y + x = 0 | One solution regular at 0 and one with a pole |
| Newton's own example, y⁶ − 5xy⁵ + x³y⁴ − 7x²y² + 6x³ + x⁴ = 0, with his constants set to 1 | Three rational results covering all six solutions, beginning ±√x, ±√(2x), ±√(−3x); the first four are the ones Newton lists |

The other two were 2x³ = y², solved without √2, and an equation of degree 8 that forced a split.

**How far it generalizes.** Two parts of this have different reach:

- **The polygon works over any field with a valuation.** The slopes of the lower hull of the points (j, v(aⱼ)), with their signs changed, are the valuations of the roots, and their lengths are the multiplicities. So `newton-polygon` takes any ring with the valuation protocol, ℚ_p included.
- **The branch solver works only over K((x)),** in characteristic 0 or larger than the degree. Its substitution treats x as a variable, and its steps end because roots have fractional exponents with one denominator. Over ℚ_p neither holds. For √3 over ℚ₂ the exponents run 0, 1/2, 3/4, 7/8, … and pile up below 1, so the steps never reach a simple root. The same happens in characteristic p.

So `puiseux-branches` stays here and accepts only series fields of that kind. The p-adic library uses the polygon and lifts roots within extension fields instead. An earlier version of this plan assumed that the whole solver would carry over.

### 8. Formal first, analytic later

Until then the library is formal: a series is its coefficients, and convergence isn't discussed. Evaluation at a point is defined for a truncation, as a polynomial. Rigorous evaluation needs a bound on the tail, for example from a majorant series, and that is a later milestone with its own types, so that nobody mistakes a partial sum for a value.

## Time series as power series

This answers the question that started the pitch. Write X(z) = Σ xₜ zᵗ.

A separate library for time series is pitched on its own. This is only what the algebra offers it. Items marked ✓ were checked exactly in the trial.

- **Lag and prefix sums:** multiplication by z, and X/(1 − z). ✓
- **Segment costs:** the squared-error cost of any segment follows from X/(1 − z) and (X ⊙ X)/(1 − z), where ⊙ is the Hadamard product. ✓
- **ARMA models:** the transfer function θ(z)/φ(z) is rational, and its coefficients are the impulse response. ✓ The series itself is that function times the noise, and isn't rational.
- **Autocorrelation at every lag:** one product of X with its reversal. ✓
- **Recovering a recurrence:** by Padé approximation, from exact data only. ✓ Noisy data needs statistical estimation.

**The limits:** no faster segmentation, since prefix sums already cost linear time on a plain vector; no compression; and no way to tell a missing sample from a zero. So a time series type needs its own time index, and power series are one way to compute with it, not its representation. Whole-number ticks need only ordinary exponents.

**On generalized exponents:** the full field K((ℝ)) allows any well-ordered support, for example exponents 1 − 1/n with a limit at 1, and no program that lists terms in order gets past such a limit. The roadmap takes only left-finite supports, with finitely many exponents below any bound, as in the Levi-Civita field. Classical Dirichlet series fit too, with the positive integers under multiplication as exponents. One loss is worth knowing: in characteristic p the equation yᵖ − y = 1/x has the root x^(−1/p) + x^(−1/p²) + …, whose exponents pile up at 0, so it is a Hahn series but not a left-finite one.

## Other links that can be shown

- **Hyperlattices:** Baker and Lorscheid (2021) derive Newton's polygon rule from multiplicities of roots over the tropical hyperfield, whose elements are ℝ and ∞. I checked their definition against the hyperlattices library:
  - **Addition:** a ⊞ b is the smaller of the two when they differ, and everything from a up to ∞ when they are equal. This is Nakano's rule {x : min(a, b) = min(a, x) = min(b, x)}.
  - **Convention:** the library's `superposition-hyperlattice` uses joins, so its chain is this one upside down, with ∞ as the bottom element.
  - **Sums:** the valuation of f + g always lies in v(f) ⊞ v(g). I checked all 6561 pairs of series over the field with three elements modulo z⁴.
  - **Polygons:** for 100 monic cubics, the roots found by the hyperoperation alone were unique, and equal to the polygon's slopes with their multiplicities, as the paper's Theorem 4.1 says.

  The checks used my own few lines for the hyperoperation, not the library itself. This becomes an experiment in this library's documentation in 0.3, beside `newton-polygon`, reading slopes and multiplicities both ways, with no dependency either way. It belongs here because it is about polygons over any valuation. The p-adic library can add an example over ℚ_p and point to it.
- **BAPHOMET:** nothing to show yet. The types are ordinary CLOS classes, and a definer makes only those of operators, through the MOP. So a compatibility layer could be added from outside.
- **open-blackfire:** none claimed.

## Out of scope until after 0.2

- New features in the kernel, beyond the delay, the vector-backed series and the generic interface.
- Symbolic general terms, as Maxima's `powerseries` finds them.
- Laurent, Puiseux, Hahn or Dirichlet series, the equation solver, and series in several variables beyond iterated rings.
- Number-theoretic transforms and Kronecker substitution.
- p-adic numbers and time series at any version: they are libraries of their own.
- Safe sharing of a partly computed series between threads. Truncated series are immutable, so those can be shared.

## Who benefits

- Algebra and geometry of curves: the branches of a curve at a singular point.
- Combinatorics and algorithm analysis: generating functions and recurrences checked against exact counts.
- Scientific Lisp programs: Taylor solutions of differential equations, perturbation series, Taylor-mode derivatives of any order.
- Signal and time-series code: exact transfer functions and impulse responses.
- Libraries for other expansions, p-adic numbers first.
- Colin's quantum libraries, possibly: perturbation expansions come to mind, but I haven't identified a concrete use.

## Portability

- **The kernel** needs portable CL, ASDF and `closer-mop`. The algebra adds `alexandria` at most. No C sources, no CFFI and no CL-GNRM.
- **Lisps that go:** Symbolics Genera and the older Lisp machine forms, GCL, MCL, Scieneer CL, CMUCL 18, Allegro 5 and 6.1, and Lisps from before the ANSI standard. The switches that nothing turns on go too (`series-plain`, `cltl2-series`, `old-scan-range`, `extensions` and code marked to be ignored). I didn't check whether Scieneer CL is still maintained.
- **Lisps that stay:** LispWorks, current Allegro, and the seven in CI: SBCL, CCL, ECL, ABCL, Clasp, CLISP and CMUCL. Only SBCL has to pass.
- **Clasp:** SERIES imports `compiler-let` from each Lisp it names, and it doesn't name Clasp. Taking that import away in SBCL gives the same kind of failure as the one on Clasp: a call whose head is a list. Run on Clasp 3.0.1-432 since, SERIES stops with exactly that error. So the rewrite replaces `compiler-let`, which the ANSI standard dropped, with something portable. The changed copy hasn't been run there.
- **ABCL:** generalized-reference leaves out some SERIES declarations there. The first milestone finds out why.
- **The code walker** is SERIES's own, driven by a table of the special operators. Only `macrolet` relies on a Lisp's own walker, on LispWorks, CMUCL and CLISP. On the others it isn't handled.
- Padé approximants can use the extended Euclidean algorithm and need no matrices. The null spaces for D-finite closure do, so a small exact solver goes in the repository, with a roadmap line to move it to the EigenLisp standard libraries.
- Bignum speed differs between implementations, and exact series lean on it. That gets measured, not assumed.
- **LispWorks:** a run is asked for at 0.1.0, because LispWorks can't be tested in CI.
- Strict SemVer 2, a docstring on every definition, and Hasse diagrams only where an order is drawn, such as the chain of ideals (zⁿ).

## Tests

**The kernel is tested against the original,** loaded from its Quicklisp release in a separate image:

- **What is compared:** values, the numbered warnings and errors, the generated loops with gensyms renumbered, printed forms, and memory allocated.
- **SERIES's own suite** has 567 tests. All of them are ported to cl-falsify here, and the port runs on the original as well.
- **Added tests** make the suite comprehensive. The original tests cover 88.8% of the expressions and 83.5% of the branches in SBCL, and the first gap to close is the 336 branch outcomes that nothing exercises.
- **The original suite itself,** with more tests in the same style, and the real users of SERIES are in the repository of CL-MODERN-SERIES.

**The algebra** is tested in cl-falsify too, whose seeded trials suit algebraic laws well:

- **Ring laws** modulo zⁿ, for each coefficient ring, with floats compared within stated bounds.
- **Calculus:** (fg)′ = f′g + fg′, exp(f + g) = exp(f) exp(g), log(exp(f)) = f, and f composed with its reversion gives z.
- **Causality:** an instrumented input signals an error if coefficient n of a result reads any input coefficient beyond the declared one. This tests the on-line property itself.
- **Agreement** of the relaxed and naive products, on sizes around every block boundary.
- **Known sequences:** Catalan and Bell numbers and the tree function, whose coefficients nⁿ⁻¹/n! the trial confirmed to n = 30.
- **Binomial series:** (1 + z)^α from its differential equation, from the root-extraction recursion and from the binomial coefficients must agree.
- **The exported protocols:** a small test class that isn't a power series, 7-adic integers with the simplest carry operator, runs through `relaxed-expansion`, `solve-expansion` and `newton-polygon`. It lives in the tests only.
- **Solver (0.3):** every result is substituted back into P, and ramification times conjugates must add up to the degree in y.
- **Ill-founded definitions** always signal the condition and never exhaust the stack.
- Branch coverage with sb-cover, and deliberate breaks that the suite must catch.

## Benchmark

In the repository, Lisp only:

- **Kernel, against the original SERIES:** fused and unfused loops, macro expansion, and compiling a whole file. This is also the speed gate in [BUILD-PLAN.md](BUILD-PLAN.md).
- **Exact:** Catalan and Bell numbers, and the tree function, at 10³ and 10⁴ terms, over integers, rationals and a prime field.
- **Floats:** exp, log and reversion at 10² and 10³ terms, reporting the worst relative error beside the time.
- **Growth curves** for naive and relaxed products, to show the crossover on each Lisp.

Beside our figures stand those of SageMath's lazy series, FLINT, PARI/GP and FriCAS, measured on the same machine outside the repository, with links to their sources and prose instructions for repeating them. FLINT is written in C and will be faster. The fair comparison for the recursive definitions is SageMath's lazy series and FriCAS.

## Premises checked

| Premise | From | Result |
|---|---|---|
| SERIES could encode a power series | Colin | Verified, with the limits above; the trial removed them |
| A generalization of SERIES could encode power series | Colin | Verified; a strict delay fuses in the trial |
| Such an encoding suits time series | Colin, implied | Partly: useful algebra, no compression and no faster segmentation |
| Recursive definitions break SERIES's rule on cycles | Claude, earlier in the chat | Corrected: they fall outside its acyclic model, and some run unfused |
| ARMA models are rational functions | Claude, earlier in the chat | Corrected: their transfer functions are |
| Uneven sample times need real exponents | Claude, earlier in the chat | Corrected: whole-number ticks need only ordinary exponents |
| Squared terms need the Hadamard product | Claude, earlier in the chat | Verified |
| Newton treated series like decimals | Colin; Claude, from memory | Verified in his Introduction, ¶2 |
| That view carries over to p-adic numbers | Colin | Verified; it holds as a program for them, and not for real decimals |
| It carries over to his polygon method | Colin | Verified: after the first terms, both are the same contraction |
| p-adic numbers and time series deserve their own libraries | Colin | Agreed: each has a central problem that power series lack, precision for one and the time index for the other |
| The solver works over any field with a valuation | Claude, earlier in the chat | Corrected: the polygon does, the solver needs K((x)) |
| No Common Lisp code outside FriCAS defines series by themselves | Claude, in the survey | Corrected: math-utils lets a term refer to earlier ones |
| The solver needs root finding or factoring over the coefficients | Claude, earlier in the chat | Corrected: splitting by multiplicity is enough |
| Tropical addition is Nakano's hyperoperation | Claude, earlier in the chat | Verified, with the order reversed |
| SERIES is one messy source file | Colin | Verified: 9,941 lines, the first 763 of them the change log |
| It has code for dead Lisps | Colin | Verified: listed under Portability |
| It can be rewritten in CLOS without losing speed | Colin | Verified for the graph and the series objects, in SBCL only |
| It should use the MOP | Colin | Partly: useful for operators as funcallable objects, not needed elsewhere |
| It can replace SERIES in place | Colin | Verified in the trial, and moved to its own library |
| Quicklisp can't hold a second system named `series` beside the original | Colin | Verified in the public copy of Quicklisp's build code: two system files of the same name stop the build with an error. In the dist of 2026-12-26 no system file's name appears in two projects |
| Moving the replacement out frees this library to enter Quicklisp | Colin | Agreed. The build checks names of system files only, so the earlier design, a system called `cl-power-series/series`, wouldn't have been stopped. It had no home for its own tests and its own pace, though, and CL-MODERN-SERIES gives it one |
| A newer fork might be a better start | Claude, earlier in the chat | Corrected: the two forks found have the same code as the Quicklisp release |
| The code walker relies on each Lisp's own | Claude, earlier in the chat | Corrected: only for `macrolet` |
| Recursive definitions never fuse | Claude, earlier in the chat | Corrected: with a strict delay they do |

## Implementation plan

The implementation plan is in [BUILD-PLAN.md](BUILD-PLAN.md), as milestones, the features in each and the tasks in each feature. The kernel is 0.1.0 and power series are 0.2.0. Each milestone waits for the maintainer's approval.

### Roadmap after 0.2

- **0.3, Newton's polygon:** the valuation protocol and `newton-polygon`; Laurent and Puiseux series; coefficient rings K[c]/(s) that split; `puiseux-branches`; the hyperfield experiment.
- **0.4, rational functions:** Padé approximants; recognizing linear recurrences; the Nth coefficient of a rational function without the ones before it.
- **0.5, D-finite series** held as their recurrences, with sums, Cauchy and Hadamard products staying D-finite, and equality decidable.
- **0.6, generalized exponents** with left-finite support, Dirichlet series among them.
- **0.7, several variables** truncated by total degree; faster composition; transforms for prime fields.
- **0.8, evaluation** with rigorous tail bounds.
- **Later:** move the exact solver to the EigenLisp standard libraries.
- **Beside it:** CL-P-ADIC can start after 0.2, and its polygons need 0.3. The time series library's needs are in its own pitch. CL-MODERN-SERIES can start after 0.1.
- **Before 1.0.0:** a full code review of the whole library, then the exported interface is frozen.

## Questions, all settled with my picks on 2026-12-31

1. **Order.** The kernel as 0.1, power series as 0.2 and the solver as 0.3 (my pick, following your plan), or power series first on a small part of the kernel. The kernel is the largest version here, and no power series can be used before it's done.
2. **Repository.** One repository, with the kernel as its own system (my pick), or a repository of its own for the kernel. A separate one would suit people who want only SERIES, and could be split off later. Colin added that the replacement for SERIES gets its own, now CL-MODERN-SERIES.
3. **History.** Merge the original's 174 commits into the repository (my pick), or start from the release and credit its authors in a list.
4. **The MOP.** Only for operators as funcallable objects (my pick), or more widely.
5. **Scope of 0.2.** One variable, ordinary power series, rational, prime-field and float coefficients (my pick), or Laurent and Puiseux series from the start.
6. **After the solver.** Rational functions in 0.4 and D-finite series in 0.5 (my pick), or another order.
7. **The shared parent.** `relaxed-expansion` stays here, exported for other libraries (my pick), or goes into the kernel, so that a p-adic library could do without power series. The kernel would then hold something SERIES never had.
8. **Irrational leading coefficients in the solver.** Compute in K[c]/(s) and split when needed, so one result stands for its conjugates (my pick); or return only the solutions over the base field and report the others by their edge polynomial.
9. **Generalized exponents.** Left-finite supports only, in 0.6 (my pick), or leave them out.
10. **Name.** `cl-power-series` (my pick), or one of yours.

## Alternatives considered

Designs within the idea, ranked by novelty, the gap filled, usefulness and fit:

1. **A modernized SERIES as the kernel, with the algebra on top:** this pitch, from Colin's proposal. It costs the most work, and gives SERIES's users a maintained library as well.
2. **Our own vectors, with the original SERIES at the edges:** the earlier versions of this pitch. It reaches power series soonest, and is the fallback.
3. **D-finite series first, like Gfun:** store the recurrence and keep only what is closed under the operations. Equality becomes decidable and the storage finite. No Common Lisp library was found. It ranks below them because it can't hold an arbitrary series, so it needs one of them under it.
4. **Truncated series only, like FLINT's:** simpler and faster for fixed orders, but the caller must know the order in advance, and Weyl and Athanor already do it in Lisp.
5. **Reviving Weyl:** the most mathematics for the least new code, but its licence asks for full redistribution, credit and best efforts to return improvements, so the result couldn't be plain MIT.
6. **A SERIES object in every power series:** the Rosetta Code design. Random access makes its product cubic or worse.
7. **A binding to FLINT:** the fastest, but it isn't portable Lisp.

## Prior art

Full list in [SURVEY.md](SURVEY.md). The closest:

- **SERIES** (Common Lisp, M.I.T.'s notice): last code change in 2013. rtoy/cl-series was touched last in 2020 and tokenrove/series in 2013, and the source of both is identical to the Quicklisp release, so the release is the starting point. No modernized version or rewrite turned up.
- **FriCAS** (modified BSD): lazy memoized Taylor, Laurent and Puiseux series over general coefficient rings, recursive definitions through a fixed-point operator, Hadamard product, reversion by Lagrange inversion, and Taylor solutions of differential equations. It also has lazy p-adic integers and rationals, with roots lifted from simple residues and no square roots for p = 2. It overlaps with most of 0.2. It is written in Spad, runs as a system of its own, and I found no fast or relaxed product and no polygon solver in the files I read or searched.
- **Weyl** (Common Lisp, custom Cornell licence): truncated series with fractional exponents, powers, quotients, reversion and Taylor expansion over Weyl's domains. Nothing lazy.
- **math-utils** (Common Lisp, no licence file seen, GitHub only): Laurent series in 1/X over sequences that compute and remember their terms, with a naive product, quotient, square and cube roots, and reduction modulo a prime. A term's rule may refer to earlier terms, so it does define series by themselves, though only through that low-level rule. It has valuations and a class for ultrametric estimates as well. My first survey missed it.
- **Maxima** (GPL): truncated `taylor` series in several variables, and symbolic `powerseries`. Loadable from Lisp only as a whole system.
- **Maxima-language packages** (not Common Lisp, though they run on it): `imp_newton` in jlapeyre/mext finds all Puiseux branches by Newton's diagram, and josanvallejo/padics has p-adic arithmetic with finite segments.
- **lpd3/rosetta** (Common Lisp, no licence file found): an `fps` class whose slot holds a SERIES object, with arithmetic, derivative and integral. The same idea as Colin's, as an exercise.
- **Athanor's finite-jet** (Common Lisp, MIT): exact truncated series over ℚ up to order 256, with composition, reversion up to order 32 and Padé approximants.

**What would be new in Common Lisp:** a power series library in the dists; a SERIES that can be extended with classes and methods, and that fuses recursive definitions; ill-founded definitions reported; relaxed multiplication; a choice of product that respects float accuracy; Newton's polygon solver, which didn't turn up in Common Lisp; a class of expansions that other libraries can extend; and, later, D-finite and left-finite series.

## Fold-in verdict

Its own library, with SERIES taken in as its kernel. None of the seven existing libraries does algebra. The nearest is cl-falsify, which this library would use for its tests and which has no use for power series in return. CL-CHANGEPOINT shares an example with it and no code. CL-P-ADIC, the time series library and CL-MODERN-SERIES build on it, each in a repository of its own.

## Uncertainties

- **Van der Hoeven's 2002 paper wasn't read:** its site is refused in this workspace. The citation is checked. The block algorithm in the trial is my reconstruction, tested only against the naive product. Its O(M(n) log n) cost, and the constant factor for Karatsuba, are as reported by Berthomieu, van der Hoeven and Lecerf (2011), read in summary.
- **Published versions:** whether the arXiv texts of Johansson (1611.02831), Kinoshita and Li (2404.05177) and Bell, Chen and Hossain (2005.04281) match their published versions isn't determined. The first lists no journal reference on arXiv, and I didn't look further.
- **From memory:** Newton iteration for reciprocal and exp, the Levi-Civita field's closure properties, Bostan and Mori's method beyond its description in Kinoshita and Li, and what Gfun covers.
- **Prior art was read, not run.** Statements about FriCAS, Weyl, Maxima and the single files come from their sources.
- **The kernel trial ran in SBCL 2.7.0 only.** The generated loops should be the same elsewhere, since the same code makes them, but the speed of macro expansion and of unfused series on other Lisps is unknown.
- **The trial isn't the rewrite.** It changed the graph nodes and the series objects, and left the operators, the walker and the code generator as they were. Feedback was tried on single definitions only, not on ones that refer to each other. Its element vectors hold any object, so unboxed storage for floats is untested.
- **Warnings were compared only** as far as SERIES's own suite checks them. That suite also needs the `common-lisp` package unlocked in SBCL, because some of its tests declare standard variables special.
- **No real user of SERIES has been run on the changed one:** generalized-reference, folio2 and periods depend on it in Quicklisp. Their sources were searched, and none reaches an internal name of SERIES.
- **Quicklisp's build code** was read in its public copy, last changed in 2021. Whether the build runs exactly that code today isn't known. The current dist fits it.
- **The reading of the licence is mine,** not a lawyer's.
- **Timings** are single runs on a shared cloud machine, good for ratios of two or more and no finer.
- **Newton was read through a tool's summary** of the archive.org scan of Colson's 1736 translation, whose machine-read text is poor. The equation of his example matches what is legible there, but its exact coefficients are partly from memory. The Latin original wasn't seen.
- **The polygon solver was tried over ℚ only.** Its substitution is my reconstruction of Duval's (1989), whose paper wasn't read, only its citation. Prime fields, and the cost for large degrees, are untested.
- **The exported protocol** was tried on p-adic integers only, with naive products, on the trial copy of SERIES. No second kind of expansion has tested it.
- **math-utils was read in part,** not run.

## Trial

Ten throwaway scripts in SBCL 2.7.0, kept in the run's notes and in no repository: SERIES and feedback; SERIES costs; a relaxed representation with block multiplication, float accuracy and dispatch cost; the time-series identities; p-adic numbers and tropical roots; the polygon solver; the comparison of the changed SERIES with the original; feedback; a power series on the changed SERIES; and √3 over ℚ₂ in fractional powers of 2. The prototype solved exp, tan, sin, the Catalan series and the tree function T = z exp(T) from their defining equations.

## Sources

Read, in full or in the parts used:

- SERIES manual, source, release notes and tests, from the Quicklisp release series-20131111-git, compared with https://github.com/rtoy/cl-series and https://github.com/tokenrove/series
- Quicklisp's build code, `dist-cache.lisp` and `indexes.lisp`: https://github.com/quicklisp/quicklisp-controller
- X3J13 issue COMPILER-LET-CONFUSION, proposal ELIMINATE, by its title: https://www.lispworks.com/documentation/HyperSpec/Issues/iss066.htm
- FriCAS algebra sources and licence: https://github.com/fricas/fricas
- Weyl's series sources and README: https://github.com/OdonataResearchLLC/weyl
- math-utils, its sequences, series and valuations: https://github.com/OlafMerkert/math-utils
- Maxima's `hayat.lisp` and `series.lisp`, from a GitHub mirror: https://github.com/calyau/maxima
- SageMath's `lazy_series.py` and `lazy_series_ring.py`: https://github.com/sagemath/sage
- F. Johansson, "Arb: Efficient Arbitrary-Precision Midpoint-Radius Interval Arithmetic", section on polynomial multiplication: https://arxiv.org/abs/1611.02831
- Y. Kinoshita and B. Li, "Power Series Composition in Near-Linear Time", FOCS 2024, introduction: https://arxiv.org/abs/2404.05177
- J.-P. Allouche and M. Mendès France, "Hadamard grade of power series", J. Number Theory 131 (2011) 2013–2022, first sections: https://arxiv.org/abs/1101.0526
- J. Bell, S. Chen and E. Hossain, "Rational dynamical systems, S-units, and D-finite power series", Algebra & Number Theory 15 (2021) 1699–1728, for its statement that D-finite series are closed under Hadamard products: https://arxiv.org/abs/2005.04281
- M. Baker and O. Lorscheid, "Descartes' rule of signs, Newton polygons, and polynomials over hyperfields", J. Algebra 569 (2021) 416–441, sections 1 and 4, in arXiv version 4: https://arxiv.org/abs/1811.04966
- A. Poteaux and M. Weimann, "Computing Puiseux series: a fast divide and conquer algorithm" (2018), introduction: https://arxiv.org/abs/1708.09067
- K. S. Kedlaya, "The algebraic closure of the power series field in positive characteristic" (1998), introduction: https://arxiv.org/abs/math/9810142

Read as summaries of the page:

- I. Newton, *The Method of Fluxions and Infinite Series*, translated by J. Colson, London 1736, Introduction ¶2–30: https://archive.org/stream/methodoffluxions00newt/methodoffluxions00newt_djvu.txt
- J. Berthomieu, J. van der Hoeven and G. Lecerf, "Relaxed algorithms for p-adic numbers", J. Théorie des Nombres de Bordeaux 23 (2011) 541–577: https://www.numdam.org/item/10.5802/jtnb.777.pdf
- L. Lipshitz, "The diagonal of a D-finite power series is D-finite", J. Algebra 113 (1988) 373–378. It adds that the Hadamard result fails when one factor is only differentially algebraic.
- R. P. Brent and H. T. Kung, "Fast algorithms for manipulating formal power series", J. ACM 25 (1978) 581–595: https://maths-people.anu.edu.au/~brent/pub/pub045.html
- M. J. Fischer and L. J. Stockmeyer, "Fast on-line integer multiplication", J. Computer and System Sciences 9 (1974) 317–331, the origin of on-line block multiplication

Citation checked, text not read:

- J. van der Hoeven, "Relax, but don't be too lazy", J. Symbolic Computation 34 (2002) 479–542
- D. Duval, "Rational Puiseux expansions", Compositio Mathematica 70 (1989) 119–154: https://numdam.org/item/CM_1989__70_2_119_0/
- M. D. McIlroy, "Power series, power serious", J. Functional Programming 9 (1999) 325–337
