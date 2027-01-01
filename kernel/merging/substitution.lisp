;;;; kernel/merging/substitution.lisp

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

;;;; Phase 2: putting values in the place of variables.

(in-package #:series-kernel)

;; This is very conservative.  Note if you substitute variables too
;; freely, you can run into troubles with binding scopes and setqs of
;; the variables in other places, but just using temporary vars is
;; guaranteed to have the right semantics all of the time.  Any decent
;; compiler will then minimize the number of variables actually used
;; at run time.

;; This is only called from mergify
(cl:defun do-substitution (&aux code ret killable)
  "Take fragments that only return a constant out of the graph, and put the constant in the place of
the variables that it goes to, where that's sure to mean the same."
  (dofrags (f)
    (when (and (= (length (rets f)) 1)
               (not (off-line-spot (car (rets f))))
               (null (args f))
               (null (epilog f))
               (= 1 (prolog-length (setq code (prolog-append (prolog f) (body f)))))
               (eq (var (setq ret (car (rets f))))
                   (setq-p (setq code (car (first-prolog-block code)))))
               (or (constantp (setq code (caddr code)))
                   (and (eq-car code 'function) (symbolp (cadr code)))))
      (setq killable (not (null (nxts ret))))
      (dolist (arg (nxts ret))
        (cond ((and (not (off-line-spot arg))
                    (not (contains-p (var arg) (rets (fr arg))))
                    (cond ((or (and (eq-car code 'function) (symbolp (cadr code)))
                               (and (symbolp code) (null (symbol-package code))) ; gensyms
                               (keywordp code) ; keywords
                               (characterp code)
                               (numberp code) (null code) (eq code t)) t)
                          ((constantp code)
                           (and (null (cdr (nxts (car (rets f)))))
                                (not-contained-twice (list (var arg))
                                                     (list (prolog (fr arg))
                                                           (body (fr arg))
                                                           (epilog (fr arg))))))))
               (nsubst code (var arg) (fr arg))
               (-dflow ret arg)
               (-arg arg))
              (t (setq killable nil))))
      (when killable
        (-frag f)))))
