;;;; kernel/settings.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors, for the changes since SERIES 2.2.11.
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
    "True if warnings and reports of restriction violations are left out.")

  (defvar *series-expression-cache* t
    "True if a series expression is expanded once only, and the expansion used again after that.")

  (defvar *last-series-loop* nil
    "The loop that SERIES made last.")

  (defvar *last-series-error* nil
    "What SERIES reported last, as a list of format strings and objects.")

  (defmacro defconst-once (name value &optional documentation)
    "Like DEFCONSTANT, but when NAME already has a value, it keeps that and VALUE isn't used."
    `(defconstant ,name (if (boundp ',name) (symbol-value ',name) ,value)
       ,@(when documentation (list documentation))))

  (defvar *series-implicit-map* nil
    "True if a function that isn't of SERIES is mapped over the series that it's called with, in an
expression that is made a loop. INSTALL sets it.")

  (defconst-once +ext-conflicts+
    #+cmu '(collect iterate)
    #-cmu '()
    "The names of SERIES that the Lisp's own extensions define too.")

  (defconst-once +series-forms+
    '(let let* multiple-value-bind funcall defun)
    "The names of Common Lisp that SERIES defines anew.")

  (declaim (declaration indefinite-extent))

  (declaim (declaration optimizable-series-function off-line-port
                        propagate-alterability))

  ;; The special variables that are for the kernel alone.

  (defvar *optimize-series-expressions* t
    "True if series expressions are made into loops. When false, each operator makes a series at run
time.")

  (defvar *in-series-expr* nil
    "The topmost series expression that is being processed, or NIL outside of one.")

  (defvar *series-from-function-p* nil
    "True while the call of a function is made a loop, where any argument can be a series that only
run time shows. Then there's no warning 28.")

  (defvar *testing-errors* nil
    "True while a test runs that expects an error. Then ERS throws the number of the error to the
tag :TESTING-ERRORS in place of signaling it.")

  (defvar *not-straight-line-code* nil
    "The expression in a series expression whose parts don't all run, or run more than once, such as
a LOOP or an IF with a series inside. NIL in straight-line code.")

  ;; These have no value until an expansion binds them.
  (declaim (special *graph* *renames* *user-names* *env* *call* *being-setqed* *fn* *type* *limit*
                    *frag-arg-1* *frag-arg-2*))

  (setf (documentation '*graph* 'variable)
        "The fragments of the expression that is being processed, in the order of its parts."
        (documentation '*renames* 'variable)
        "What stands for each variable of the user's, as conses of the variable and one of these:
1. a ret, for a variable of SERIES's LET or LAMBDA. Only the fragments of the first kind are in
   *GRAPH*. Neither kind can be set.
2. another variable, for one that became an auxiliary variable of the loop.
3. NIL, for one that is bound again, and keeps its name."
        (documentation '*user-names* 'variable)
        "An alist from the variables of the loop to the names that the user gave them in a LET."
        (documentation '*env* 'variable)
        "The environment of the macro call that is being expanded."
        (documentation '*call* 'variable)
        "The whole form of the operator whose optimizer runs."
        (documentation '*being-setqed* 'variable)
        "True while the variables that a SETQ sets are being processed."
        (documentation '*fn* 'variable)
        "The function that the walk calls on each form."
        (documentation '*type* 'variable)
        "A type that goes into the next fragment in the place of the symbol *TYPE*."
        (documentation '*limit* 'variable)
        "A limit that goes into the next fragment in the place of the symbol *LIMIT*."
        (documentation '*frag-arg-1* 'variable)
        "An argument for the code that makes the next fragment."
        (documentation '*frag-arg-2* 'variable)
        "A second argument for the code that makes the next fragment.")

  ;; To see what an expression becomes, set *RENAMES* and *ENV* to NIL, and evaluate
  ;; (PROCESS-TOP '<form>).

  (defconst-once +short-hand-types+
    '(array atom bignum bit bit-vector character common compiled-function
      complex cons double-float fixnum float function hash-table integer
      keyword list long-float nil null number package pathname random-state
      ratio rational readtable sequence short-float simple-array
      simple-bit-vector simple-string simple-vector single-float standard-char
      stream string string-char symbol t vector series)
    "The type specifiers that are symbols, from table 4-1 of Common Lisp the Language, and SERIES.")

  (defvar *standard-function-reader* (get-dispatch-macro-character #\# #\')
    "The reader of #' that was there when this file was loaded."))
