;;;; kernel/package.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors, for the changes since SERIES 2.2.11.
;;;; The code is from s-package.lisp of SERIES, whose notice is:
;;;;
;;;; Copyright Massachusetts Institute of Technology, Cambridge, Massachusetts.
;;;;
;;;; Permission to use, copy, modify, and distribute this software and its
;;;; documentation for any purpose and without fee is hereby granted,
;;;; provided that this copyright and permission notice appear in all
;;;; copies and supporting documentation, and that the name of M.I.T. not
;;;; be used in advertising or publicity pertaining to distribution of the
;;;; software without specific, written prior permission. M.I.T. makes no
;;;; representations about the suitability of this software for any
;;;; purpose.  It is provided "as is" without express or implied warranty.
;;;;
;;;;     M.I.T. DISCLAIMS ALL WARRANTIES WITH REGARD TO THIS SOFTWARE, INCLUDING
;;;;     ALL IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS, IN NO EVENT SHALL
;;;;     M.I.T. BE LIABLE FOR ANY SPECIAL, INDIRECT OR CONSEQUENTIAL DAMAGES OR
;;;;     ANY DAMAGES WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS,
;;;;     WHETHER IN AN ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION,
;;;;     ARISING OUT OF OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS
;;;;     SOFTWARE.

;;;; The package, with the names of SERIES 2.2.11.

;;;; It is defined in a file of its own, which is loaded before anything else, as Bruno
;;;; Haible advised for SERIES: the package has to be the same when a file is compiled
;;;; and when it is loaded.

#+sbcl
(eval-when (:execute :load-toplevel :compile-toplevel)
  (require :sb-cltl2))

(defpackage #:series-kernel
  (:use #:cl)
  (:documentation "SERIES: series expressions, and what makes loops of them.")
  (:export
   ;; declarations and types (SERIES is one too)
   #:optimizable-series-function #:off-line-port
   #:series-element-type #:propagate-alterability
   #:indefinite-extent
   ;; special functions
   #:alter #:to-alter #:encapsulated #:terminate-producing
   #:next-in #:next-out
   #:generator
   #:gatherer #:result-of
   #:gather-next #:gather-result #:gatherlet #:gathering
   #:fgather-next #:fgather-result #:fgatherlet #:fgathering
   ;; main line functions
   #:make-series #:series #:scan #:scan-multiple #:scan-range
   #:scan-sublists #:scan-fn #:scan-fn-inclusive #:scan-lists-of-lists
   #:scan-lists-of-lists-fringe #:scan-file #:scan-stream #:scan-hash #:scan-alist
   #:scan-plist #:scan-symbols #:collect-fn #:collect #:collect-append
   #:collect-nconc #:collect-file #:collect-alist #:collect-plist
   #:collect-hash #:collect-length #:collect-stream
   #:collect-sum #:collect-product #:collect-max #:collect-min
   #:collect-last #:collect-first #:collect-nth
   #:collect-and #:collect-or #:collect-ignore
   #:previous #:map-fn #:iterate #:mapping
   #:collecting-fn #:cotruncate #:latch #:until #:until-if #:positions
   #:choose #:choose-if #:spread #:expand #:mask #:subseries #:mingle
   #:catenate #:split #:split-if #:producing #:chunk
   ;; operators as objects, which aren't in SERIES 2.2.11
   #:define-series-operator #:series-operator #:series-operator-class
   #:find-series-operator #:operator-name #:operator-lambda-list
   #:operator-fused-form #:apply-operator
   ;; variables
   #:*series-expression-cache*
   #:*last-series-loop*
   #:*last-series-error*
   #:*suppress-series-warnings*)
  (:shadow
   #:let #:let* #:multiple-value-bind #:funcall #:defun
   #+cmu #:collect #+cmu #:iterate)
  #+Harlequin-Common-Lisp
  (:import-from "LISPWORKS" "COMPILER-LET")
  #+abcl
  (:import-from "LISP" "COMPILER-LET")
  #+allegro
  (:import-from #:excl #:compiler-let)
  #+CLISP
  (:import-from "EXT" "COMPILER-LET")
  #+cmu
  (:import-from :ext #:compiler-let)
  #+ccl
  (:import-from "CCL" "COMPILER-LET")
  #+sbcl
  (:import-from "SB-CLTL2" "COMPILER-LET")
  #+ecl
  (:import-from "SI" "COMPILER-LET"))
