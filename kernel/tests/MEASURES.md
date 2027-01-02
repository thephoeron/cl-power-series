# What the kernel's tests reach

`tests/tools/measures.lisp` writes this file, and CI checks that it's up to date. The
measures are those of [the build plan](../../BUILD-PLAN.md#what-makes-the-tests-comprehensive).

- 796 tests
- 92 exported names, `#Z` and `#M`, each with a test
- 6 situations, in which each operator has a test or a reason
- 53 numbered messages, each caused by a test
- 2463 of 2478 branch outcomes reached in SBCL, and a reason for each of the other 15
- 32 faults of the original that tests show, in [FAULTS.md](../FAULTS.md)

## Names and situations

*yes*: the test tries it. *n/a*: the situation isn't possible, and the test says why.
*fault*: the test shows a fault that the original has too. The tests are in `situations/`.

- **no-element**: every series is empty, or the operator gives none
- **one-element**: there is one element
- **lengths**: several series have different lengths
- **early-end**: something ends the series before its last element
- **declared-type**: a type is declared for the elements
- **off-line**: an input or an output is off-line, so elements don't pass in step

| Name | Test | no-element | one-element | lengths | early-end | declared-type | off-line |
|---|---|---|---|---|---|---|---|
| `*last-series-error*` | `last-series-error-is-the-report` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `*last-series-loop*` | `last-series-loop-is-the-loop` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `*series-expression-cache*` | `series-expression-cache-keeps-expansions` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `*suppress-series-warnings*` | `suppress-series-warnings-hides-warnings` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `alter` | `alter-situations` | yes | yes | yes | yes | yes | yes |
| `apply-operator` | `operators-that-a-user-adds` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `catenate` | `catenate-situations` | yes | yes | yes | yes | yes | yes |
| `choose` | `choose-situations` | yes | yes | yes | yes | yes | yes |
| `choose-if` | `choose-if-situations` | yes | yes | n/a | yes | yes | yes |
| `chunk` | `chunk-situations` | yes | yes | n/a | yes | yes | yes |
| `collect` | `collect-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-alist` | `collect-alist-situations` | yes | yes | yes | yes | yes | yes |
| `collect-and` | `collect-and-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-append` | `collect-append-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-file` | `collect-file-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-first` | `collect-first-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-fn` | `collect-fn-situations` | yes | yes | yes | yes | yes | yes |
| `collect-hash` | `collect-hash-situations` | yes | yes | yes | yes | yes | yes |
| `collect-ignore` | `collect-ignore-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-last` | `collect-last-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-length` | `collect-length-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-max` | `collect-max-situations` | yes | yes | yes | yes | yes | yes |
| `collect-min` | `collect-min-situations` | yes | yes | yes | yes | yes | yes |
| `collect-nconc` | `collect-nconc-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-nth` | `collect-nth-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-or` | `collect-or-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-plist` | `collect-plist-situations` | yes | yes | yes | yes | yes | yes |
| `collect-product` | `collect-product-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-stream` | `collect-stream-situations` | yes | yes | n/a | yes | yes | yes |
| `collect-sum` | `collect-sum-situations` | yes | yes | n/a | yes | yes | yes |
| `collecting-fn` | `collecting-fn-situations` | yes | yes | yes | yes | yes | yes |
| `cotruncate` | `cotruncate-situations` | yes | yes | yes | yes | yes | yes |
| `define-series-operator` | `operators-of-a-compiled-file` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `encapsulated` | `encapsulated-situations` | yes | yes | yes | yes | yes | yes |
| `expand` | `expand-situations` | yes | yes | yes | yes | yes | yes |
| `fgather-next` | `fgather-next-and-result-situations` | yes | yes | n/a | yes | yes | yes |
| `fgather-result` | `fgather-next-and-result-situations` | yes | yes | n/a | yes | yes | yes |
| `fgathering` | `fgathering-situations` | yes | yes | n/a | yes | yes | yes |
| `fgatherlet` | `fgatherlet-situations` | yes | yes | n/a | yes | yes | yes |
| `find-series-operator` | `operators-that-a-user-adds` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `gather-next` | `gather-next-and-result-situations` | yes | yes | n/a | yes | yes | yes |
| `gather-result` | `gather-next-and-result-situations` | yes | yes | n/a | yes | yes | yes |
| `gatherer` | `gatherer-situations` | yes | yes | n/a | yes | yes | yes |
| `gathering` | `gathering-situations` | yes | yes | n/a | yes | yes | yes |
| `gatherlet` | `gatherlet-situations` | yes | yes | n/a | yes | yes | yes |
| `generator` | `generator-situations` | yes | yes | n/a | yes | yes | yes |
| `indefinite-extent` | `indefinite-extent-lets-gatherers-escape` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `iterate` | `iterate-situations` | yes | yes | yes | yes | yes | yes |
| `latch` | `latch-situations` | yes | yes | n/a | yes | yes | yes |
| `make-series` | `make-series-situations` | n/a | yes | n/a | yes | yes | yes |
| `map-fn` | `map-fn-situations` | yes | yes | yes | yes | yes | yes |
| `mapping` | `mapping-situations` | yes | yes | yes | yes | yes | yes |
| `mask` | `mask-situations` | yes | yes | n/a | yes | yes | yes |
| `mingle` | `mingle-situations` | yes | yes | yes | yes | yes | yes |
| `next-in` | `next-in-situations` | yes | yes | n/a | yes | yes | yes |
| `next-out` | `next-out-situations` | n/a | yes | n/a | yes | yes | yes |
| `off-line-port` | `off-line-port-is-allowed` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `operator-fused-form` | `operators-that-a-user-adds` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `operator-lambda-list` | `class-of-an-operator` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `operator-name` | `name-of-an-operator` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `optimizable-series-function` | `optimizable-series-function-fuses` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `positions` | `positions-situations` | yes | yes | n/a | yes | yes | yes |
| `previous` | `previous-situations` | yes | yes | n/a | yes | yes | yes |
| `producing` | `producing-situations` | yes | yes | yes | yes | yes | yes |
| `propagate-alterability` | `propagate-alterability-lets-alter-through` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `result-of` | `result-of-situations` | yes | yes | n/a | yes | yes | yes |
| `scan` | `scan-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-alist` | `scan-alist-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-file` | `scan-file-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-fn` | `scan-fn-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-fn-inclusive` | `scan-fn-inclusive-situations` | n/a | yes | n/a | yes | yes | yes |
| `scan-hash` | `scan-hash-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-lists-of-lists` | `scan-lists-of-lists-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-lists-of-lists-fringe` | `scan-lists-of-lists-fringe-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-multiple` | `scan-multiple-situations` | yes | yes | yes | yes | yes | yes |
| `scan-plist` | `scan-plist-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-range` | `scan-range-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-stream` | `scan-stream-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-sublists` | `scan-sublists-situations` | yes | yes | n/a | yes | yes | yes |
| `scan-symbols` | `scan-symbols-situations` | yes | yes | n/a | yes | yes | yes |
| `series` | `series-situations` | n/a | yes | yes | yes | yes | yes |
| `series-element-type` | `series-element-type-names-the-type` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `series-operator` | `operator-in-a-loop` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `series-operator-class` | `class-of-an-operator` | not an operator | not an operator | not an operator | not an operator | not an operator | not an operator |
| `split` | `split-situations` | yes | yes | yes | yes | yes | yes |
| `split-if` | `split-if-situations` | yes | yes | n/a | yes | yes | yes |
| `spread` | `spread-situations` | yes | yes | yes | yes | yes | yes |
| `subseries` | `subseries-situations` | yes | yes | n/a | yes | yes | yes |
| `terminate-producing` | `terminate-producing-situations` | yes | yes | n/a | yes | yes | yes |
| `to-alter` | `to-alter-situations` | yes | yes | yes | yes | yes | yes |
| `until` | `until-situations` | yes | yes | yes | yes | yes | yes |
| `until-if` | `until-if-situations` | yes | yes | yes | yes | yes | yes |
| `#Z` | `literal-reader-situations` | yes | yes | n/a | yes | yes | yes |
| `#M` | `mapping-reader-situations` | yes | yes | yes | yes | yes | yes |

## Messages

The first test that causes each message.

| Number | Kind | Message | Test |
|---|---|---|---|
| 1 | restriction | The declaration | `special-declaration-in-let` |
| 2 | restriction | Non-quoted type | `map-fn-type-from-variable` |
| 3 | restriction | M argument | `chunk-width-from-variable` |
| 4 | restriction | N argument | `chunk-step-from-variable` |
| 5 | restriction | Alter applied to a series that is not known at compile time | `alter-series-from-unknown-function` |
| 6 | restriction | The form | `flet-around-series` |
| 7 | restriction | VALUES returns multiple series | `values-of-two-series` |
| 10 | restriction | Series value returned by | `series-as-function-argument` |
| 11 | restriction | series value assigned to free variable | `series-stored-in-variable` |
| 12 | restriction | Series var | `series-variable-set-in-mapped-function` |
| 13 | restriction | Series to non-series data flow from | `series-tested-by-null` |
| 14 | restriction | The optimizable series function input | `argument-used-both-ways` |
| 20 | restriction | Not straight-line code | `when-setq-to-series` |
| 21 | restriction | Constraint cycle passes through the non-series output at the beginning of the data flow from | `collected-value-in-mapped-function` |
| 22 | restriction | Constraint cycle passes through the off-line output at the start of the data flow from | `split-part-beside-whole` |
| 23 | restriction | Constraint cycle passes through the off-line input at the end of the data flow from | `chosen-beside-whole` |
| 24 | restriction | Using GENERATOR blocks optimization | `generator-and-sum-together` |
| 28 | warning | Non-series to series data flow from | `scan-in-unknown-function` |
| 29 | warning | Non-terminating series expression | `endless-expression-left-by-return` |
| 30 | warning | Series encountered where not expected | `series-declared-integer` |
| 31 | warning | Non-series value encountered where series expected | `non-series-declared-series` |
| 40 | warning | The input | `defun-off-line-not-declared` |
| 41 | warning | The input | `defun-off-line-declared-wrongly` |
| 42 | warning | The | `defun-off-line-output-not-declared` |
| 43 | warning | The | `defun-off-line-output-declared-wrongly` |
| 44 | warning | OPTIMIZABLE-SERIES-FUNCTION neither uses nor returns a series | `defun-without-series` |
| 50 | error | missing value in assignment | `producing-setq-without-a-value` |
| 51 | warning | The input | `defun-ignored-argument-used` |
| 53 | warning | The variable | `ignored-variable-used` |
| 60 | error | GENERATOR applied to something that is not a series | `generator-of-no-series` |
| 61 | error | Input to GATHERER fails to be one-input one-output collector | `gatherer-with-two-values` |
| 62 | error | The type (VALUES) specified where at least one value required | `map-fn-of-no-values` |
| 63 | error | M argument | `chunk-negative-width` |
| 64 | error | N argument | `chunk-negative-step` |
| 65 | error | Alter applied to an unalterable form | `alter-range` |
| 66 | error | Malformed binding pair | `let-binds-constant-t` |
| 67 | error | Wrong number of args to funcall | `funcall-too-few-arguments` |
| 68 | error | First ENCAPSULATING arg | `encapsulated-without-function` |
| 69 | error | Malformed second arg to ENCAPSULATING arg | `encapsulated-of-collecting-fn` |
| 70 | error | Function supplied where type expected | `map-fn-without-type` |
| 71 | error | Unsupported &-keyword | `defun-key-parameter` |
| 72 | error | Malformed OPTIMIZABLE-SERIES-FUNCTION argument | `defun-list-parameter` |
| 73 | error | PRODUCING body not of the form ({DECL}* (LOOP (TAGBODY ...))) | `producing-without-loop` |
| 74 | error | PRODUCING fails to have any outputs | `producing-without-outputs` |
| 75 | error | Malformed NEXT-IN call | `next-in-malformed` |
| 76 | error | Malformed NEXT-OUT call | `next-out-malformed` |
| 77 | error | Too many keywords specified in a call on SCAN-RANGE | `scan-range-two-limits` |
| 78 | error | SCAN-MULTIPLE: type and number of sequences conflict | `scan-multiple-too-few-types` |
| 79 | error | AFTER and :BEFORE both specified in a call on LATCH | `latch-after-and-before` |
| 80 | error | The type SEQUENCE doesn't say what to make. Give a proper subtype of it, such as LIST, to | `collect-types-with-faults` |
| 81 | error | PRODUCING can't pass on the alterability of what isn't a series input | `producing-declarations` |
| 99 | error | Implicit mapping cannot be applied to the special form | `implicit-mapping-of-a-special-form` |
| 100 | error | Infinite literal series not supported | `endless-literal-series` |

## Branch outcomes that no test reaches

From `unreached.sexp`. Each is one way out of a test in the code, in SBCL's count.

| File | In | Outcome | Of the test | Why nothing reaches it |
|---|---|---|---|---|
| `code-generation/variables` | `compute-binds-and-decls` | then | `(atom v)` | Just before, the function takes the CDR of every variable, so each is a list. |
| `code-generation/variables` | `lift-out-vars` | then | `(listp x)` | The keys that it tests are the names of the variables, which are symbols. |
| `definers/defs` | `defs-1` | then | `(symbolp body-code)` | The clause before this one has taken every symbol. |
| `definers/defs` | `defs-1` | else | `(not (symbolp body-code))` | The clause before this one has taken every symbol. |
| `definers/fragment-parts` | `expand-backquotes` | else | `(macro-function head)` | A backquote is a macro in SBCL. Where the reader makes a call of a function of it, there's nothing to expand. |
| `library/collectors` | `collect` | else | `(and (consp seq-type) (consp (cadr seq-type)))` | The optimizer gets a quoted type here, or else it wouldn't know the length. Unoptimized calls take it, but their function is a copy that SB-COVER doesn't count. |
| `library/collectors` | `collect` | else | `(consp seq-type)` | The optimizer gets a quoted type here, or else it wouldn't know the length. Unoptimized calls take it, but their function is a copy that SB-COVER doesn't count. |
| `library/gatherers` | `gatherlet-1` | else | `(listp f)` | GATHERERIFY always ends in a list, a FUNCTION or a LOCALLY form. |
| `library/gatherers` | `gatherlet-1` | else | `(listp f)` | GATHERERIFY always ends in a list, a FUNCTION or a LOCALLY form. |
| `library/mapping` | `basic-collect-fn` | then | `(symbolp fun)` | Only the quoted expression of a function gets here, and COLLECT-FN needs a function. |
| `library/mapping` | `basic-collect-fn` | else | `(symbolp fun)` | Only the quoted expression of a function gets here, and COLLECT-FN needs a function. |
| `library/scanners` | `scan` | else | `(eq *type* t)` | This part has the type SEQUENCE only, and DECODE-SEQ-TYPE gives that the element type T. |
| `merging/substitution` | `do-substitution` | then | `(and (symbolp code) (null (symbol-package code)))` | Only constants and functions get here, and a symbol without a package is neither. |
| `merging/substitution` | `do-substitution` | else | `(symbol-package code)` | Only constants and functions get here, and a symbol without a package is neither. |
| `merging/substitution` | `do-substitution` | else | `(constantp code)` | Only constants and functions get here, and the clause before this one takes the functions. |
