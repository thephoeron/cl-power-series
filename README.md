# CL-POWER-SERIES

A planned portable library of formal power series for Common Lisp: series that
compute and remember their own coefficients, over any coefficient ring. It is
to stand on a modernized SERIES, split into modules and rewritten with CLOS.

**Status: pitch only. No code yet.** The pitch is the starting point for
building the library later with Claude Code.

- [PITCH.md](PITCH.md): the approved pitch, with the design, the trials, the
  premises checked, and the sources.
- [BUILD-PLAN.md](BUILD-PLAN.md): the implementation plan as milestones,
  features and tasks.
- [SURVEY.md](SURVEY.md): the novelty survey (metadata only) of prior art in
  Common Lisp and other languages.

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

## About this library

The pitch, survey and build plan were written by Claude (Anthropic).
"the Phoeron" Colin J.E. Lupton <thephoeron@protonmail.com> proposed the
library and its kernel, approved the pitch, and orchestrates and maintains the
project.

## License

MIT. See [LICENSE](LICENSE). The kernel will contain code from SERIES, which
keeps its own notice from the Massachusetts Institute of Technology. That
notice comes into the repository together with the code.
