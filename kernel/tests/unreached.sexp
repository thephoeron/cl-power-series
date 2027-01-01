;;;; kernel/tests/unreached.sexp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; The branch outcomes of the kernel that no test reaches, and why nothing can.  Each entry
;;;; has the file, the definition, the outcome, the test in the code, and the reason.
;;;; tests/tools/measures.lisp checks that these are the ones, and no others.

(("code-generation/variables" "compute-binds-and-decls" :then "(atom v)"
  "Just before, the function takes the CDR of every variable, so each is a list.")
 ("code-generation/variables" "lift-out-vars" :then "(listp x)"
  "The keys that it tests are the names of the variables, which are symbols.")
 ("definers/defs" "defs-1" :then "(symbolp body-code)"
  "The clause before this one has taken every symbol.")
 ("definers/defs" "defs-1" :else "(not (symbolp body-code))"
  "The clause before this one has taken every symbol.")
 ("library/collectors" "collect" :else "(and (consp seq-type) (consp (cadr seq-type)))"
  "The optimizer gets a quoted type here, or else it wouldn't know the length. Unoptimized calls take it, but their function is a copy that SB-COVER doesn't count.")
 ("library/collectors" "collect" :else "(consp seq-type)"
  "The optimizer gets a quoted type here, or else it wouldn't know the length. Unoptimized calls take it, but their function is a copy that SB-COVER doesn't count.")
 ("library/gatherers" "gatherlet-1" :else "(listp f)"
  "GATHERERIFY always ends in a list, a FUNCTION or a LOCALLY form.")
 ("library/gatherers" "gatherlet-1" :else "(listp f)"
  "GATHERERIFY always ends in a list, a FUNCTION or a LOCALLY form.")
 ("library/mapping" "basic-collect-fn" :then "(symbolp fun)"
  "Only the quoted expression of a function gets here, and COLLECT-FN needs a function.")
 ("library/mapping" "basic-collect-fn" :else "(symbolp fun)"
  "Only the quoted expression of a function gets here, and COLLECT-FN needs a function.")
 ("library/producing" "protect-from-setq" :then "(not (off-line-spot in))"
  "PRODUCING reads every input off-line; see its entry in FAULTS.md.")
 ("library/producing" "protect-from-setq" :else "(off-line-spot in)"
  "PRODUCING reads every input off-line; see its entry in FAULTS.md.")
 ("library/producing" "basic-prod-form->frag-body" :then
  "(and (eq state :prolog) (equal actions '((terminate-producing))))"
  "The function has already replaced every (TERMINATE-PRODUCING); see its entry in FAULTS.md.")
 ("library/scanners" "scan" :else "(eq *type* t)"
  "This part has the type SEQUENCE only, and DECODE-SEQ-TYPE gives that the element type T.")
 ("merging/substitution" "do-substitution" :then "(and (symbolp code) (null (symbol-package code)))"
  "Only constants and functions get here, and a symbol without a package is neither.")
 ("merging/substitution" "do-substitution" :else "(symbol-package code)"
  "Only constants and functions get here, and a symbol without a package is neither.")
 ("merging/substitution" "do-substitution" :else "(constantp code)"
  "Only constants and functions get here, and the clause before this one takes the functions."))
