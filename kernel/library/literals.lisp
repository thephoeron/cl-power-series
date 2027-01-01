;;;; kernel/library/literals.lisp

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

;;;; SERIES, MAKE-SERIES, literal series, and the reader for #Z.

(in-package #:series-kernel)

;; API
(defS series (expr &rest expr-list)
  "(series arg &rest args)

Creates an infinite series that endlessly repeats the given items in
the order given."
  (cond ((null expr-list)
         (fragl ((expr)) ((expr t)) () () () () () () :args))
        (t (cl:let ((full-expr-list
                     (optif `(,expr ,@expr-list)
                            (cons expr (copy-list expr-list)))))
             (fragl ((full-expr-list)) ((items t))
                    ((items t)
                     (lst list (copy-list full-expr-list)))
                    ()
                    ((setq lst (nconc lst lst)))
                    ((setq items (car lst)) (setq lst (cdr lst)))
                    ()
                    ()
                    :args))))
  :optimizer
  ;; This is essentially identical to the above code except that
  ;; FULL-EXPR-LIST is (LIST <items>).  Not 100% sure about this, but
  ;; unexpected things happen if we don't.
  ;;
  ;; Some examples (noted on comp.lang.lisp by Szymon 'tichy' on Sat,
  ;; Jul 7, 2007):
  ;; (positions (series t nil)) -> #z(0 1 2 3 4 6 7 10 12 13 ...)
  ;; (series t nil) -> #z(list t nil list t nil ...)
  ;;
  ;; I believe these are wrong.  (How can I add such tests to the test
  ;; scripts?)  The first test should return #z(0 2 4 6 8 10 ...) and
  ;; the second should return #z(t nil t nil ...)
  ;;
  (cond ((null expr-list)
         (fragl ((expr)) ((expr t)) () () () () () () :args))
        (t (cl:let ((full-expr-list
                     (optif `(list ,expr ,@expr-list)
                            (cons expr (copy-list expr-list)))))
             (fragl ((full-expr-list)) ((items t))
                    ((items t)
                     (lst list (copy-list full-expr-list)))
                    ()
                    ((setq lst (nconc lst lst)))
                    ((setq items (car lst)) (setq lst (cdr lst)))
                    ()
                    ()
                    :args)))))

;; API
(defS literal-series (seq) ""
  (make-phys :data-list seq)
  :optimizer
  (+frag
   (cl:let ((frag (literal-frag
                   '(() ((elements t)) ((listptr list) (elements t)) ()
                     () ((if (endp listptr) (go end))
                         (setq elements (car listptr))
                         (setq listptr (cdr listptr)))
                     ()
                     ()
                     nil)))) ; pure because seq is literal
     (add-prolog frag `(setq ,(car (first-aux (aux frag))) ,seq))
     frag)))

;; put on #Z

(cl:defun series-reader (stream subchar arg)
  (declare (ignore subchar arg))
  (cl:let ((items (read stream t nil t)))
    (cl:unless (list-length items)
      ;; We have some kind of infinite list.
      (ers 100 "~&Infinite literal series not supported"))
    `(literal-series ',items)))

;; API
(defS make-series (item &rest item-list)
  "Creates a series of the items."
  (make-phys :data-list (cons item (copy-list item-list)))
  :optimizer
  (macroexpand `(scan (list ,item ,@(copy-list item-list)))))
