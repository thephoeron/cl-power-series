;;;; kernel/settings.lisp

;;;; Copyright (c) 2026 the cl-power-series Authors, for the changes since SERIES 2.2.11.
;;;; The code is from s-code.lisp of SERIES, whose notice is:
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

;;;; The switches that users set, the special variables that the phases of an expansion
;;;; share, and the names of the forms that SERIES defines anew.

(in-package #:series-kernel)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *suppress-series-warnings* nil
    "Suppress warnings when the restrictions are violated.")

  (defvar *series-expression-cache* t
    "Avoids multiple expansions")

  (defvar *last-series-loop* nil
    "Loop most recently created by SERIES.")

  (defvar *last-series-error* nil
    "Info about error found most recently by SERIES.")

  ;; END OF TUNABLES

  (defmacro defconst-once (name value &optional documentation)
    "Like `defconstant' except that if the variable already has a
value, the old value is not clobbered."
    `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)
       ,@(when documentation (list documentation))))

  ;; SERIES::INSTALL changes this
  (defvar *series-implicit-map* nil
    "T enables implicit mapping in optimized expressions")

  (defconst-once /ext-conflicts/
    #+cmu '(collect iterate)
    #-cmu '())

  (defconst-once /series-forms/
    '(let let* multiple-value-bind funcall defun)
    "Forms redefined by Series.")

  (declaim (declaration indefinite-extent))

  (declaim (declaration optimizable-series-function off-line-port
                        propagate-alterability))

  ;; Internally used special variables.  Every one is collected here except some
  ;; scan templates used in macro expansion.

  (defvar *optimize-series-expressions* t)

  (defvar *in-series-expr* nil
    "the topmost series expression")

  (defvar *testing-errors* nil
    "Used only be the file of tests")

  (defvar *not-straight-line-code* nil
    "not-nil if nested in non-straight-line code")

  (declaim (special *graph* ; list of frags in expression
                    *renames* ; alist of variable renamings
                    *user-names* ; series::let var names used by user
                    *env* ; environment of containing series macro call
                    *call* ; bound to whole form when running optimizer
                    *being-setqed* ; T if in the assignment part of a setq
                    *fn* ; FN being scanned over code
                    *type* ; Communicates types to frag instantiations
                    *limit* ; Communicates limits to frag instantiations
                    *frag-arg-1* ; Communicates arg to frag instantiations
                    *frag-arg-2*)) ; Communicates arg to frag instantiations

  ;; DEBUG
  ;;
  ;; With these two assigments you can use (SERIES::PROCESS-TOP <quoted form>)
  ;; to view series expansions:
  ;; (setq series::*renames* nil) (setq series::*env* nil)

  ;; *renames* has three kinds of entries on it.  Each is a cons of a
  ;; variable and something else: (type 1 cannot ever be setqed.)
  ;;
  ;; 1- a ret, var is a series::let var or a series::lambda var.  You
  ;; can tell between the two because series::lambda var frags are not
  ;; in *graph*.
  ;;
  ;; 2- a new var, var is an aux var.
  ;;
  ;; 3- nil, var is rebound and protected from renaming.

  (defconst-once /short-hand-types/
    '(array atom bignum bit bit-vector character common compiled-function
      complex cons double-float fixnum float function hash-table integer
      keyword list long-float nil null number package pathname random-state
      ratio rational readtable sequence short-float simple-array
      simple-bit-vector simple-string simple-vector single-float standard-char
      stream string string-char symbol t vector series)
    "table 4.1 from CLTL")

  (defvar *standard-function-reader* (get-dispatch-macro-character #\# #\')))
