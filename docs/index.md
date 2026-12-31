# CL-POWER-SERIES documentation

CL-POWER-SERIES is to be a portable Common Lisp library of formal power series that
compute and remember their own coefficients, over any coefficient ring. It stands on a
modernized SERIES, split into modules and rewritten with CLOS.

**The kernel is there, and power series aren't yet.** The manual comes with 0.1.0. Until
then, these documents in the repository describe the library:

| Document | What it holds |
| --- | --- |
| [README](https://github.com/thephoeron/cl-power-series/blob/main/README.md) | What the library is to do, and where it stands |
| [Pitch](https://github.com/thephoeron/cl-power-series/blob/main/PITCH.md) | The approved design, the trials behind it, and its sources |
| [Build plan](https://github.com/thephoeron/cl-power-series/blob/main/BUILD-PLAN.md) | Every milestone to 1.0.0, and what other libraries need from each |
| [Survey](https://github.com/thephoeron/cl-power-series/blob/main/SURVEY.md) | What there already is, in Common Lisp and in other languages |

## The way to 1.0.0

Each release stands above those it waits for. The boxes of this library are blue, and
the gray ones belong to libraries that build on it or stand beside it.

[![Hasse diagram of releases, each above those it waits for](assets/images/hasse/releases.svg)](assets/images/hasse/releases.svg)
