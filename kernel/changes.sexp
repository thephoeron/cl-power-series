;;;; kernel/changes.sexp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The results of the tests that aren't those of SERIES 2.2.11, for each fault of
;;;; kernel/FAULTS.md whose fix changes any.  Each entry is the name of the fault, and then
;;;; :RESULTS and a list with the forms in the tests that give something else, each as a list
;;;; of the test, the number of the form among those that it runs with optimization, and what
;;;; differs: :value, :loop or :report.
;;;;
;;;; tests/tools/compare.lisp fails for a difference that isn't here, and for an entry that no
;;;; longer differs.  Which definitions a fix changed is in the history of the repository.

(("BIND-IF* with one other form"
  :results
  (("bind-if-forms" 1 :value)))

 ("COMPILER-LET inside a series expression"
  :results
  (("compiler-let-in-an-expression" 2 :value :loop)))

 ("LAMBDA forms with more than required parameters"
  :results
  (("lambda-form-with-a-wrong-number-of-arguments" 1 :loop)
   ("lambda-form-with-a-wrong-number-of-arguments" 2 :loop)
   ("call-of-a-lambda-expression" 2 :value :loop)
   ("call-of-a-lambda-expression" 3 :value :loop)
   ("call-of-a-lambda-expression" 4 :loop)))

 ("SCAN of what COLLECT gives"
  :results
  (("forms-that-give-lists" 1 :value :loop)))

 ("a sequence type that a call of LIST computes"
  :results
  (("collect-types-with-faults" 6 :loop)
   ("collect-types-with-faults" 7 :value :loop)
   ("collect-types-with-faults" 8 :value :loop)
   ("collect-types-with-faults" 9 :value :loop)))

 ("COLLECT with the type SIMPLE-VECTOR"
  :results
  (("collect-types-with-faults" 2 :value :loop)
   ("collect-types-with-faults" 3 :value :loop)
   ("collect-types-with-faults" 4 :value :loop)))

 ("COLLECT with an array type of rank 1"
  :results
  (("collect-types-with-faults" 5 :value :loop)
   ("collect-types-with-faults" 10 :value :loop)
   ("collect-types-with-faults" 11 :value :loop)))

 ("COLLECT with the type SEQUENCE"
  :results
  (("collect-types-with-faults" 1 :loop)
   ("collect-types-with-faults" 12 :loop)))

 ("a declared number type without 0"
  :results
  (("number-types-without-zero" 1 :value :loop)
   ("number-types-without-zero" 2 :value :loop)
   ("number-types-without-zero" 3 :value :loop)
   ("number-types-without-zero" 4 :value :loop)))

 ("AND in the declared type of a series"
  :results
  (("combined-series-types" 7 :value :loop)))

 ("readers of files and streams with a declared type"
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
  :results
  (("producing-declarations" 5 :value :loop)
   ("producing-declarations" 6 :value :loop)))

 ("MULTIPLE-VALUE-BIND of a series to no variable"
  :results
  (("multiple-value-bind-of-no-variable" 2 :value :loop :report)))

 ("optimizable functions whose last form is a variable"
  :results
  (("optimizable-function-of-a-variable" 3 :value :report)
   ("optimizable-function-of-a-variable" 4 :value :loop)
   ("optimizable-function-of-a-variable" 5 :value :loop)))

 ("a series whose readers end at different times"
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
  :results
  (("readers-that-end-together" 1 :value :loop)
   ("readers-that-end-together" 2 :value :loop)))

 ("an unbounded series whose readers all end"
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
  :results
  (("gatherer-that-goes-on-after-its-input" 1 :value)
   ("gatherer-that-goes-on-after-its-input" 2 :value)
   ("gatherer-that-goes-on-after-its-input" 3 :value)
   ("gatherer-that-goes-on-after-its-input" 4 :value)
   ("gatherer-that-goes-on-after-its-input" 5 :value)
   ("gatherer-that-goes-on-after-its-input" 6 :value)
   ("gatherer-that-goes-on-after-its-input" 8 :value)
   ("gatherer-that-goes-on-after-its-input" 9 :value)
   ("gatherer-that-goes-on-after-its-input" 10 :value)))

 ("a SCAN-RANGE whose type leaves out a number beside the range"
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

 ("PRODUCING whose first inputs are off-line"
  :results
  (("producing-transducer" 1 :loop)
   ("producing-collector-with-declarations" 1 :loop)
   ("producing-value-and-series" 1 :loop)
   ("producing-with-go" 1 :loop)
   ("producing-side-effect" 1 :loop)
   ("producing-list" 1 :loop)
   ("producing-catenate" 1 :loop)
   ("producing-split" 1 :loop)
   ("producing-choose" 1 :loop)
   ("producing-alterable" 1 :loop)
   ("producing-alterable-chosen" 1 :loop)
   ("producing-values-unused" 1 :loop)
   ("catenate-producing" 1 :loop)
   ("producing-ends-by-second-input" 1 :loop)
   ("producing-ends-before-first-input" 1 :loop)
   ("producing-ends-by-element" 1 :loop)
   ("producing-situations" 1 :loop)
   ("producing-situations" 2 :loop)
   ("producing-situations" 3 :loop)
   ("producing-situations" 4 :loop)
   ("producing-situations" 5 :loop)
   ("producing-situations" 6 :loop)
   ("terminate-producing-situations" 1 :loop)
   ("terminate-producing-situations" 2 :loop)
   ("producing-assignments" 1 :loop)
   ("producing-assignments" 2 :loop)
   ("producing-assignments" 3 :loop)
   ("producing-assignments" 4 :loop)
   ("producing-assignments" 5 :loop)
   ("producing-over-outer-variables" 1 :loop)
   ("producing-over-outer-variables" 2 :loop)
   ("producing-with-two-outputs" 1 :loop)
   ("producing-with-two-outputs" 2 :loop)
   ("producing-declarations" 1 :loop)
   ("producing-declarations" 2 :loop)
   ("producing-declarations" 3 :loop)
   ("producing-declarations" 4 :loop)
   ("producing-declarations" 7 :loop)
   ("producing-inputs-in-step" 1 :value :loop :report)
   ("producing-inputs-in-step" 2 :value :loop :report)))

 ("COLLECT of an empty list beside another value"
  :results
  (("collect-of-an-empty-list" 1 :value :loop)
   ("collect-of-an-empty-list" 2 :value :loop)
   ("collect-of-an-empty-list" 3 :value :loop)
   ("collect-of-an-empty-list" 4 :value :loop)
   ("collect-of-an-empty-list" 5 :value :loop)))

 ("a default that isn't of the type of the elements"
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
