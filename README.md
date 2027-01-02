# CL-POWER-SERIES

A planned portable library of formal power series for Common Lisp: series that
compute and remember their own coefficients, over any coefficient ring. It is
to stand on a modernized SERIES, split into modules and rewritten with CLOS.

**Status: 0.0.6, the kernel with its graph and its operators as CLOS objects.** The kernel is
SERIES 2.2.11 with its whole history, in a package of its own and in 12 ASDF modules. 32 faults
of the original are fixed, and the loops that no fault touches are the original's. All of its
tests are ported to [cl-falsify](https://github.com/thephoeron/cl-falsify), and 227 more reach
what those leave out. There are no power series yet.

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

It uses [closer-mop](https://github.com/pcostanza/closer-mop) from Quicklisp, and nothing else.
The package is `series-kernel`. It has the names of SERIES, and it can be loaded
beside SERIES in either order:

```lisp
(series-kernel:collect-sum (series-kernel:scan '(1 2 3)))
```

[s-doc.txt](kernel/s-doc.txt) is the original's own documentation, and
[HISTORY](kernel/HISTORY) has the change log that stood in its code.

## Operators of your own

An operator of SERIES is an object that can be called like a function, and that becomes part of
the loop in a series expression. There are three ways to add one. The names here are those of
`series-kernel`, and can change until 0.2.0.

**A definer, for most of them.** `:fused` gives the form that stands for a call in a loop. It's
made of other operators, and its variables hold the forms in the call, as in a macro:

```lisp
(define-series-operator running-total (numbers &optional (start 0))
  (:documentation "The sums so far of the series NUMBERS, counted from START.")
  (:fused `(collecting-fn 'number (constantly ,start) #'+ ,numbers)))

(collect (running-total (scan '(1 2 3)))) ; => (1 3 6)
```

`:fragment` states a new loop, by its parts. This is `collect-sum`:

```lisp
(define-series-operator total (numbers &optional (type 'number))
  (:documentation "The sum of the series NUMBERS.")
  (:returns-series nil)
  (:fragment
   (:inputs numbers)
   (:outputs sum)
   (:variables (sum type (coerce 0 type)))
   (:body (setq sum (+ sum numbers)))))

(total (scan '(1 2 3)))                          ; => 6
(mapcar #'total (list (scan '(1 2)) (scan '(3)))) ; => (3 3)
```

- **Inputs:** a `:fragment` can't set a parameter, since the series may have other readers. It's an
  error in the definition.
- **Without a loop:** the code for a plain call comes from either option. `:unfused` takes your own,
  and with `&rest`, `:fused` needs it.
- **Collectors:** with `:returns-series nil`, a call begins a loop, as a call of `collect-sum` does.
  The name is a function all the same, so `mapcar` can take it. A call that the Lisp only
  interprets can give its value without a loop.
- **Classes:** the operator is the one instance of a class of its own name, whose metaclass is
  `series-operator-class`. So `find-class`, `typep` and `documentation` work on it. `:slots` and
  `:superclasses` are for that class.

The docstring of `define-series-operator` has all options and parts.
[defined-operators.lisp](kernel/tests/situations/defined-operators.lisp) has `positions` and `mask`
of SERIES written this way as well.

**SERIES's own `defun`, for a function of series.** A package gets it with
`(series-kernel::install)`, in the place of Common Lisp's. With the declaration
`optimizable-series-function`, the body becomes part of the loop where the function is called. It
has the restrictions that [s-doc.txt](kernel/s-doc.txt) describes, and makes no class:

```lisp
(defun sum-of-squares (numbers)
  (declare (optimizable-series-function))
  (collect-sum (map-fn 'number #'* numbers numbers)))

(sum-of-squares (scan '(1 2 3))) ; => 14
```

**A class and two methods, for the rest,** such as a form that depends on the lexical environment of
the call. `operator-fused-form` gives the form for a loop, and `apply-operator` is a call without
one:

```lisp
(eval-when (:compile-toplevel :load-toplevel :execute)

  (defclass doubled (series-operator)
    ()
    (:metaclass series-operator-class)
    (:documentation "Each number of a series, times two."))

  (defmethod operator-fused-form ((operator doubled) arguments
                                  &key environment &allow-other-keys)
    "The form for a loop."
    (declare (ignore environment))
    `(map-fn 'number #'(lambda (x) (* 2 x)) ,@arguments))

  (defmethod apply-operator ((operator doubled) arguments &key &allow-other-keys)
    "The series, without a loop."
    (map-fn 'number #'(lambda (x) (* 2 x)) (first arguments)))

  (setf (find-series-operator 'doubled) (make-instance 'doubled)))

(collect (doubled (scan '(1 2 3)))) ; => (2 4 6)
```

`:returns-series nil` among the class's `:default-initargs` makes it a collector. In
`apply-operator`, call the collectors of SERIES by their objects, as in
`(apply (find-series-operator 'collect-sum) arguments)`. Their names would give warning 28 there,
because only at run time is it known that an argument is a series.
[user-operators.lisp](kernel/tests/situations/user-operators.lisp) has one of each.

## The modules of the kernel

A module stands above those it uses. The
[build plan](BUILD-PLAN.md#the-modules-of-the-kernel) says what is in each.

![Hasse diagram of the 12 modules of the kernel, each above those it uses](docs/assets/images/hasse/modules.svg)

## Tests

```lisp
(ql:quickload "cl-power-series/kernel/tests")
(asdf:test-system "cl-power-series")
```

They are the 567 tests of SERIES, one for one, two that compare each with the original
from SERIES's release, and 227 more. The added tests use every exported name in each
situation that applies to it, cause every numbered message, and reach every branch in
SBCL that can be reached. [MEASURES.md](kernel/tests/MEASURES.md) lists all of it.

The same tests run on the classic SERIES as well, so they say what the original does. They
show 32 faults in it, from refused declarations to wrong results. In the kernel all of them
are fixed. [FAULTS.md](kernel/FAULTS.md) describes each, and
[changes.sexp](kernel/changes.sexp) lists every result in the tests that a fix changes.

These are the results of 2027-01-02 on Linux, in the most recent binary release of each
Lisp. For ECL and CLISP that is Ubuntu 24.04's package.

| Lisp | On the kernel | On the classic SERIES |
|---|---|---|
| SBCL 2.7.0 | All 796 pass | 765 pass, 31 skipped |
| Clozure CL 1.14 | All 796 pass | 760 pass, 36 skipped |
| CMUCL 21f | All 796 pass | 760 pass, 36 skipped |
| ECL 21.2.1 | All 796 pass | 760 pass, 36 skipped |
| CLISP 2.49.93+ | All 796 pass | 760 pass, 36 skipped |
| ABCL 1.10.0 | All 796 pass | The tests don't load |
| Clasp 3.0.1-432, nightly | All 796 pass | The tests don't load |

On the classic SERIES, 31 tests are skipped because they are about what only the kernel has.
The five that only SBCL runs are of loops that never end there, and need SBCL's time limit.
LispWorks and Allegro CL haven't been tried.

On ABCL and Clasp the tests load since 0.0.5. The classic SERIES doesn't load there in full:
its function `destarrify-1` makes calls that ABCL's compiler gets wrong, and it uses
`compiler-let`, which the ANSI standard dropped and Clasp doesn't have. One example is left
out on ABCL, for [a fault of its compiler](kernel/FAULTS.md#in-one-lisp).

Five tools check the kernel and its tests, and CI runs them all. The first two need
SERIES's release in Quicklisp:

- `tests/tools/classic.lisp` runs the tests on the classic SERIES.
- `tests/tools/compare.lisp` runs them in two SBCL images and compares the values, the
  reports and the generated loops. In SBCL 2.7.0 they are 1410 forms with 1108 loops. 236
  of the forms differ, each listed for a fault that is fixed. It also measures the speed
  of both.
- `tests/tools/style.lisp` checks that every definition in the kernel, the tests and the
  tools has a docstring, and that no line has a tab, a space at its end or more than 120
  characters.
- `tests/tools/isolation.lisp` compiles each file with only what its system definition says
  it needs, and finds no warning.
- `tests/tools/measures.lisp` finds each name, situation, message and branch that has
  neither a test nor a reason, and writes MEASURES.md.

Another one, `tests/tools/copies.lisp`, times copies of one loop from the kernel and from that
release. It shows how far the times of the same code differ on a machine. CI doesn't run it.

## About this library

The kernel is Richard C. Waters's SERIES. Fernando D. Mato Mira and Raymond Toy
developed it further, with fixes and tests by the people whom
[its release notes](kernel/RELEASE-NOTES.md) name. The original's 174 commits, from
1997 to 2020, are part of this repository's history.

The pitch, survey and build plan, the port of the tests, the added tests, and the tools
were written by Claude (Anthropic), who will also make the changes to the kernel. "the Phoeron"
Colin J.E. Lupton <thephoeron@me.com> proposed the library and its kernel,
approved the pitch and the plan, settled how the tests are split, and orchestrates
and maintains the project.

## License

MIT. See [LICENSE](LICENSE). The files of the kernel, and the tests that derive from
SERIES's, keep the notice of the Massachusetts Institute of Technology. It is in each
of those files and in [kernel/LICENSE](kernel/LICENSE).
