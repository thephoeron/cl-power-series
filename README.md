# CL-POWER-SERIES

A planned portable library of formal power series for Common Lisp: series that
compute and remember their own coefficients, over any coefficient ring. It is
to stand on a modernized SERIES, split into modules and rewritten with CLOS.

**Status: 0.0.2, the kernel in modules.** The kernel is SERIES 2.2.11 with its whole
history, in a package of its own. Its one source file is now 12 ASDF modules with 45
files, and the code for Lisps and switches that are gone is out. Every other form is the
original's, unchanged. All of its tests are ported to
[cl-falsify](https://github.com/thephoeron/cl-falsify). There are no power
series yet.

- [PITCH.md](PITCH.md): the approved pitch, with the design, the trials, the
  premises checked, and the sources.
- [BUILD-PLAN.md](BUILD-PLAN.md): the implementation plan as milestones,
  features and tasks.
- [SURVEY.md](SURVEY.md): the novelty survey (metadata only) of prior art in
  Common Lisp and other languages.
- [The library's site](https://thephoeron.github.io/cl-power-series/), where the
  manual goes when there is one.

## What it is to do

- **0.1, the kernel:** SERIES with the same generated loops, as classes and
  generic functions that users can extend, and with series defined by an
  equation in themselves. It has a package of its own and can be loaded beside
  the original.
- **0.2, power series:** arithmetic, exp, log, composition and reversion, over
  rationals, prime fields and floats, with products that work within recursive
  definitions.
- **0.3, Newton's polygon:** every solution y of P(x, y) = 0 as a series in
  fractional powers of x.

[cl-p-adic](https://github.com/thephoeron/cl-p-adic) is planned on top of it.
[cl-modern-series](https://github.com/thephoeron/cl-modern-series) is to give the
kernel the interface of SERIES, for existing code.

## Loading

The library isn't in Quicklisp yet. Clone it into Quicklisp's
`local-projects` folder, then:

```lisp
(ql:quickload "cl-power-series/kernel")
```

The package is `series-kernel`. It has the names of SERIES, and it can be loaded
beside SERIES in either order:

```lisp
(series-kernel:collect-sum (series-kernel:scan '(1 2 3)))
```

[s-doc.txt](kernel/s-doc.txt) is the original's own documentation, and
[HISTORY](kernel/HISTORY) has the change log that stood in its code.

## The modules of the kernel

A module stands above those it uses. The
[build plan](BUILD-PLAN.md#the-modules-of-the-kernel) says what is in each.

![Hasse diagram of the 12 modules of the kernel, each above those it uses](docs/assets/images/hasse/modules.svg)

## Tests

```lisp
(ql:quickload "cl-power-series/kernel/tests")
(asdf:test-system "cl-power-series")
```

They are the 567 tests of SERIES, one for one, and two more that compare each with
the original from SERIES's release. The same tests run on the classic SERIES as well.
These are the results of 2026-12-31 on Linux, in the most recent binary release of each
Lisp. For ECL and CLISP that is Ubuntu 24.04's package.

| Lisp | On the kernel | On the classic SERIES |
|---|---|---|
| SBCL 2.7.0 | All 569 pass | All 569 pass |
| Clozure CL 1.14 | All 569 pass | All 569 pass |
| CMUCL 21f | All 569 pass | All 569 pass |
| ECL 21.2.1 | All 569 pass | All 569 pass |
| CLISP 2.49.93+ | All 569 pass | All 569 pass |
| ABCL 1.10.0 | The tests don't load | The tests don't load |
| Clasp 3.0.1-432, nightly | The tests don't load | The tests don't load |

LispWorks and Allegro CL haven't been tried.

- **On ABCL** its compiler is at fault. Compiled there,
  `(defun f (n) (if (= n 0) (values 1 2) (multiple-value-call #'list (f (- n 1)) nil)))`
  returns `(1 2 1 2)` for `(f 1)` and not `(1 2 nil)`, tried in ABCL 1.9.2. The function
  `destarrify-1` of SERIES makes such calls. The library itself loads, and with
  that one function interpreted, all 569 tests pass in ABCL 1.9.2. M4 of the build plan
  goes round the fault.
- **On Clasp** there is no `compiler-let`, which SERIES uses and the ANSI standard
  dropped. M4 replaces it.

Four tools check the kernel against the original, and CI runs them all. The first three need
SERIES's release in Quicklisp:

- `tests/tools/classic.lisp` runs the tests on the classic SERIES.
- `tests/tools/compare.lisp` runs them in two SBCL images and compares the values, the
  reports and the generated loops. In SBCL 2.7.0, all 554 forms gave the same,
  with 451 loops. It also measures the speed of both.
- `tests/tools/forms.lisp` checks that each top-level form of the original is in exactly
  one file, unchanged, and that the rest is gone for a reason on its list. It finds all 592,
  and 59 forms and branches gone. With `REMOVED=1` it prints those.
- `tests/tools/isolation.lisp` compiles each file with only what its system definition says
  it needs, and finds no warning.

## About this library

The kernel is Richard C. Waters's SERIES. Fernando D. Mato Mira and Raymond Toy
developed it further, with fixes and tests by the people whom
[its release notes](kernel/RELEASE-NOTES.md) name. The original's 174 commits, from
1997 to 2020, are part of this repository's history.

The pitch, survey and build plan, the port of the tests, and the tools were written
by Claude (Anthropic), who will also make the changes to the kernel. "the Phoeron"
Colin J.E. Lupton <thephoeron@protonmail.com> proposed the library and its kernel,
approved the pitch and the plan, settled how the tests are split, and orchestrates
and maintains the project.

## License

MIT. See [LICENSE](LICENSE). The files of the kernel, and the tests that derive from
SERIES's, keep the notice of the Massachusetts Institute of Technology. It is in each
of those files and in [kernel/LICENSE](kernel/LICENSE).
