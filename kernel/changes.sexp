;;;; kernel/changes.sexp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; What the kernel's code and results have that SERIES 2.2.11 doesn't, for each fault of
;;;; kernel/FAULTS.md that is fixed.  Each entry is the name of the fault, and then:
;;;;
;;;;   :changed  the definitions of the original that differ, as lists of the file and the name;
;;;;   :added    the definitions that the original doesn't have, in the same way;
;;;;   :removed  the definitions of the original that are gone, in the same way;
;;;;   :results  the forms in the tests that give something else than in the original, as lists
;;;;             of the test, the number of the form among those that it runs with optimization,
;;;;             and what differs: :value, :loop or :report.
;;;;
;;;; tests/tools/forms.lisp checks the definitions, and tests/tools/compare.lisp the results.
;;;; Both fail for a difference that isn't here, and for an entry that no longer differs.

(("BIND-IF* with one other form"
  :changed
  (("utilities/binding" "bind-if*"))
  :results
  (("bind-if-forms" 1 :value)))

 ("COMPILER-LET inside a series expression"
  :removed
  (("s-code.lisp" "compiler-let"))
  :results
  (("compiler-let-in-an-expression" 2 :value :loop)))

 ("LAMBDA forms with more than required parameters"
  :changed
  (("walker/walk" "m-&-r1"))
  :results
  (("lambda-form-with-a-wrong-number-of-arguments" 1 :loop)
   ("lambda-form-with-a-wrong-number-of-arguments" 2 :loop)
   ("call-of-a-lambda-expression" 2 :value :loop)
   ("call-of-a-lambda-expression" 3 :value :loop)
   ("call-of-a-lambda-expression" 4 :loop)))

 ("SCAN of what COLLECT gives"
  :changed
  (("utilities/forms" "lister-p"))
  :results
  (("forms-that-give-lists" 1 :value :loop)))

 ("a sequence type that a call of LIST computes"
  :changed
  (("utilities/forms" "decode-seq-type"))
  :results
  (("collect-types-with-faults" 6 :loop)
   ("collect-types-with-faults" 7 :value :loop)
   ("collect-types-with-faults" 8 :value :loop)
   ("collect-types-with-faults" 9 :value :loop)))

 ("COLLECT with the type SIMPLE-VECTOR"
  :changed
  (("library/collectors" "collect"))
  :results
  (("collect-types-with-faults" 2 :value :loop)
   ("collect-types-with-faults" 3 :value :loop)
   ("collect-types-with-faults" 4 :value :loop)))

 ("COLLECT with an array type of rank 1"
  :changed
  (("utilities/forms" "compute-total-size"))
  :results
  (("collect-types-with-faults" 5 :value :loop)
   ("collect-types-with-faults" 10 :value :loop)
   ("collect-types-with-faults" 11 :value :loop)))

 ("SCAN of a vector with a fill pointer"
  :changed
  (("library/scanners" "scan")))

 ("COLLECT with the type SEQUENCE"
  :changed
  (("library/collectors" "collect-append"))
  :added
  (("library/collectors" "check-collected-type"))
  :results
  (("collect-types-with-faults" 1 :loop)
   ("collect-types-with-faults" 12 :loop)))

 ("a declared number type without 0"
  :changed
  (("code-generation/types" "init-elem"))
  :added
  (("code-generation/types" "zero-of-type"))
  :results
  (("number-types-without-zero" 1 :value :loop)
   ("number-types-without-zero" 2 :value :loop)
   ("number-types-without-zero" 3 :value :loop)
   ("number-types-without-zero" 4 :value :loop)))

 ("AND in the declared type of a series"
  :changed
  (("graph/types" "deserialize-type"))
  :results
  (("combined-series-types" 7 :value :loop)))

 ("readers of files and streams with a declared type"
  :changed
  (("library/scanners" "scan-file")
   ("library/scanners" "scan-stream"))
  :results
  (("file-round-trip" 1 :loop)
   ("file-round-trip-with-functions" 1 :loop)
   ("gatherer-of-file" 1 :loop)
   ("gathering-file" 1 :loop)
   ("fgathering-file" 1 :loop)
   ("collect-file-situations" 1 :loop)
   ("collect-file-situations" 2 :loop)
   ("collect-file-situations" 3 :loop)
   ("collect-file-situations" 4 :loop)
   ("collect-file-situations" 5 :loop)
   ("scan-file-situations" 1 :loop)
   ("scan-file-situations" 2 :loop)
   ("scan-file-situations" 3 :loop)
   ("scan-file-situations" 4 :value :loop)
   ("scan-file-situations" 5 :loop)
   ("scan-stream-situations" 1 :loop)
   ("scan-stream-situations" 2 :loop)
   ("scan-stream-situations" 3 :loop)
   ("scan-stream-situations" 4 :value :loop)
   ("scan-stream-situations" 5 :loop)
   ("physical-fragments-with-wrappers" 2 :loop)))

 ("gatherers of collectors that end early"
  :changed
  (("library/gatherers" "gathererify"))
  :results
  (("gatherer-situations" 3 :value)
   ("next-out-situations" 2 :value)
   ("result-of-situations" 3 :value)
   ("gather-next-and-result-situations" 3 :value)
   ("fgather-next-and-result-situations" 3 :value)
   ("gatherlet-situations" 3 :value)
   ("fgatherlet-situations" 3 :value)
   ("gathering-situations" 3 :value)
   ("fgathering-situations" 3 :value)
   ("gatherers-that-end-early" 1 :value)
   ("gatherers-that-end-early" 2 :value)
   ("gatherers-that-end-early" 3 :value)
   ("gatherers-that-end-early" 4 :value)
   ("gatherers-that-end-early" 5 :value)))

 ("PRODUCING that passes on the alterability of no input"
  :changed
  (("library/producing" "optimize-producing")
   ("library/producing" "non-opt-producing"))
  :added
  (("library/producing" "check-propagations"))
  :results
  (("producing-declarations" 5 :value :loop)
   ("producing-declarations" 6 :value :loop)))

 ("unoptimized ENCAPSULATED of a scanner without elements"
  :changed
  (("library/mapping" "encapsulated-macro")))

 ("FUNCALL of a collector by name"
  :changed
  (("library/special-forms" "funcall"))
  :added
  (("library/special-forms" "funcall-by-name")))

 ("MULTIPLE-VALUE-BIND of a series to no variable"
  :changed
  (("library/special-forms" "normalize-pair")
   ("library/special-forms" "multiple-value-bind"))
  :results
  (("multiple-value-bind-of-no-variable" 2 :value :loop :report)))

 ("optimizable functions whose last form is a variable"
  :changed
  (("code-generation/loops" "codify")
   ("definers/defun" "compute-optimizable-series-fn"))
  :results
  (("optimizable-function-of-a-variable" 3 :value :report)
   ("optimizable-function-of-a-variable" 4 :value :loop)
   ("optimizable-function-of-a-variable" 5 :value :loop)))

 ("a series whose readers end at different times"
  :changed
  (("merging/on-line" "check-termination"))
  :results
  (("several-readers-of-a-series" 4 :value :loop)
   ("several-readers-of-a-series" 5 :value :loop)
   ("several-readers-of-a-series" 6 :value :loop)
   ("several-readers-of-a-series" 7 :value :loop)
   ("several-readers-of-a-series" 8 :value :loop)))

 ("a choice from two series that others read too"
  :results
  (("split-parts-with-whole" 1 :loop)
   ("endless-choice-between-readers" 1 :value :loop)
   ("endless-choice-between-readers" 2 :value :loop)
   ("endless-choice-between-readers" 3 :value :loop)))

 ("several readers that end together"
  :changed
  (("merging/on-line" "make-test"))
  :results
  (("readers-that-end-together" 1 :value :loop)
   ("readers-that-end-together" 2 :value :loop)))

 ("an unbounded series whose readers all end"
  :changed
  (("merging/on-line" "on-line-merge")
   ("merging/off-line" "make-read-arg-completely")
   ("merging/off-line" "off-line-merge")
   ("merging/phases" "mergify"))
  :added
  (("merging/on-line" "*goals*")
   ("merging/on-line" "graph-needs")
   ("merging/on-line" "frag-goals")
   ("merging/on-line" "can-be-met-p")
   ("merging/on-line" "ends-later-p")
   ("merging/on-line" "can-be-met-later-p")
   ("merging/on-line" "add-late-flag")
   ("merging/on-line" "go-when-needs-are-met")
   ("merging/off-line" "merge-goals"))
  :results
  (("split-beside-short-series" 1 :loop)
   ("catenate-twice-from-one" 1 :loop)
   ("two-parts-of-endless-series" 1 :loop)
   ("split-first-of-second-part" 1 :loop)
   ("several-readers-of-a-series" 1 :loop)
   ("several-readers-of-a-series" 3 :loop)
   ("unbounded-series-with-several-readers" 1 :value :loop :report)
   ("unbounded-series-with-several-readers" 2 :value :loop :report)
   ("unbounded-series-with-several-readers" 3 :value :loop :report)
   ("unbounded-series-with-several-readers" 4 :value :loop :report)
   ("unbounded-series-with-several-readers" 5 :value :loop :report)
   ("unbounded-series-with-several-readers" 6 :value :loop)
   ("unbounded-scanners-with-several-readers" 1 :value :loop :report)
   ("unbounded-scanners-with-several-readers" 2 :value :loop :report)
   ("unbounded-scanners-with-several-readers" 3 :value :loop :report)
   ("unbounded-scanners-with-several-readers" 4 :value :loop :report)
   ("unbounded-scanners-with-several-readers" 5 :value :loop :report)
   ("unbounded-scanners-with-several-readers" 6 :value :loop :report)
   ("unbounded-series-through-a-choice" 1 :loop)
   ("unbounded-series-through-a-choice" 2 :value :loop :report)
   ("unbounded-series-before-others" 1 :value :loop)
   ("unbounded-series-before-others" 2 :value :loop)
   ("unbounded-series-before-others" 3 :value :loop :report)
   ("unbounded-series-before-others" 4 :value :loop :report)
   ("unbounded-series-before-others" 5 :value :loop)
   ("unbounded-series-before-others" 6 :value :loop)
   ("unbounded-series-before-others" 7 :value :loop :report)))

 ("readers that put elements before an empty series"
  :changed
  (("merging/off-line" "convert-to-reducer"))
  :added
  (("merging/off-line" "falls-through-p"))
  :results
  (("previous-situations" 5 :loop)
   ("latch-situations" 5 :loop)
   ("readers-with-elements-before-a-series" 1 :value :loop)
   ("readers-with-elements-before-a-series" 2 :value :loop)
   ("readers-with-elements-before-a-series" 3 :value :loop)
   ("readers-with-elements-before-a-series" 4 :value :loop)
   ("readers-with-elements-before-a-series" 5 :value :loop)
   ("readers-with-elements-before-a-series" 6 :loop)
   ("readers-with-elements-before-a-series" 7 :loop)
   ("readers-with-elements-before-a-series" 8 :loop)
   ("readers-with-elements-before-a-series" 9 :value :loop :report)
   ("readers-with-elements-before-a-series" 10 :value)))

 ("a gatherer of a collector that goes on after its input"
  :added
  (("library/gatherers" "goes-beyond-input-p")
   ("library/gatherers" "gatherer-with-ends"))
  :results
  (("gatherer-that-goes-on-after-its-input" 1 :value)
   ("gatherer-that-goes-on-after-its-input" 2 :value)
   ("gatherer-that-goes-on-after-its-input" 3 :value)
   ("gatherer-that-goes-on-after-its-input" 4 :value)
   ("gatherer-that-goes-on-after-its-input" 5 :value)
   ("gatherer-that-goes-on-after-its-input" 6 :value)
   ("gatherer-that-goes-on-after-its-input" 8 :value)
   ("gatherer-that-goes-on-after-its-input" 9 :value)))

 ("a warning for each unoptimized COLLECT"
  :added
  (("library/collectors" "any-type")
   ("library/collectors" "make-sequence-form")))

 ("a SCAN-RANGE whose type leaves out a number beside the range"
  :changed
  (("library/scanners" "scan-range"))
  :added
  (("library/scanners" "wider-number-type")
   ("library/scanners" "narrow-range-frag"))
  :results
  (("scan-range-situations" 4 :loop)
   ("range-of-a-narrow-type" 1 :value :loop)
   ("range-of-a-narrow-type" 2 :value :loop)
   ("range-of-a-narrow-type" 3 :value :loop)
   ("range-of-a-narrow-type" 4 :value :loop)
   ("range-of-a-narrow-type" 5 :value :loop)
   ("range-of-a-narrow-type" 6 :value :loop)
   ("range-of-a-narrow-type" 7 :value :loop)
   ("range-of-a-narrow-type" 8 :value :loop)
   ("range-of-a-narrow-type" 9 :value :loop)
   ("range-of-a-narrow-type" 10 :value :loop)
   ("range-of-a-narrow-type" 11 :value :loop)
   ("range-of-a-narrow-type" 12 :value :loop)
   ("range-of-a-narrow-type" 13 :value :loop)
   ("range-of-a-narrow-type" 14 :value :loop)
   ("range-of-a-narrow-type" 15 :value :loop)
   ("range-of-a-narrow-type" 16 :value :loop)
   ("range-of-a-narrow-type" 17 :value :loop)
   ("range-of-a-narrow-type" 18 :value :loop)
   ("range-of-a-narrow-type" 19 :value :loop)
   ("range-of-a-narrow-type" 20 :value :loop)))

 ("a SCAN-RANGE of floats from an integer"
  :added
  (("library/scanners" "number-of-type"))
  :results
  (("range-of-floats-from-an-integer" 3 :value :loop)
   ("range-of-floats-from-an-integer" 5 :value :loop)
   ("range-of-floats-from-an-integer" 6 :value :loop)
   ("range-of-floats-from-an-integer" 7 :loop)
   ("range-of-floats-from-an-integer" 8 :loop)
   ("range-of-floats-from-an-integer" 9 :loop)
   ("range-of-floats-from-an-integer" 10 :loop)
   ("range-of-floats-from-an-integer" 11 :loop)
   ("range-of-floats-from-an-integer" 12 :loop)
   ("range-of-floats-from-an-integer" 13 :loop)
   ("scan-each-type" 30 :loop)
   ("range-of-floats-from-an-integer" 15 :value :loop)
   ("range-of-floats-from-an-integer" 16 :value :loop)))

 ("the order of the values of a series function"
  :changed
  (("definers/defun" "preprocess-body"))
  :results
  (("order-of-values" 1 :value :loop)
   ("order-of-values" 2 :value :loop)
   ("order-of-values" 3 :value :loop)
   ("order-of-values" 4 :value :loop)))

 ("a series that is read beside one that ends first"
  :results
  (("defun-catenate-off-line" 2 :loop)
   ("series-read-beside-one-that-ends-first" 1 :value :loop)
   ("series-read-beside-one-that-ends-first" 2 :value :loop)
   ("series-read-beside-one-that-ends-first" 3 :value :loop)
   ("series-read-beside-one-that-ends-first" 4 :value :loop)
   ("series-read-beside-one-that-ends-first" 5 :value :loop)
   ("series-read-beside-one-that-ends-first" 6 :value :loop)
   ("series-read-beside-one-that-ends-first" 7 :value :loop)
   ("series-read-beside-one-that-ends-first" 8 :value :loop)
   ("series-read-beside-one-that-ends-first" 9 :value :loop)
   ("series-read-beside-one-that-ends-first" 14 :loop)))

 ("COLLECT of an empty list beside another value"
  :changed
  (("code-generation/variables" "find-initializers")
   ("code-generation/variables" "remove-initializers"))
  :results
  (("collect-of-an-empty-list" 1 :value :loop)
   ("collect-of-an-empty-list" 2 :value :loop)
   ("collect-of-an-empty-list" 3 :value :loop)
   ("collect-of-an-empty-list" 4 :value :loop)
   ("collect-of-an-empty-list" 5 :value :loop)))

 ("a default that isn't of the type of the elements"
  :changed
  (("series-objects" "series-element-type")
   ("code-generation/variables" "propagate-types")
   ("library/collectors" "collect-last")
   ("library/collectors" "collect-first")
   ("library/collectors" "collect-nth")
   ("library/collectors" "collect-max")
   ("library/collectors" "collect-min")
   ("library/transducers" "previous")
   ("library/transducers" "expand")
   ("library/transducers" "spread"))
  :added
  (("code-generation/variables" "padded-type"))
  :results
  (("defaults-of-another-type" 1 :value :loop)
   ("defaults-of-another-type" 2 :value :loop)
   ("defaults-of-another-type" 3 :value :loop)
   ("defaults-of-another-type" 4 :value :loop)
   ("defaults-of-another-type" 5 :value :loop)
   ("defaults-of-another-type" 6 :value :loop)
   ("defaults-of-another-type" 7 :value :loop)
   ("defaults-of-another-type" 8 :value :loop)
   ("defaults-of-another-type" 9 :value :loop)
   ("defaults-of-another-type" 10 :value :loop)
   ("defaults-of-another-type" 11 :value :loop)
   ("defaults-of-another-type" 12 :value :loop)
   ("defaults-of-another-type" 13 :value :loop)
   ("defaults-of-another-type" 16 :loop)
   ("defaults-of-another-type" 20 :value :loop)
   ("defaults-of-another-type" 21 :value :loop)
   ("defaults-of-another-type" 22 :value :loop))))
