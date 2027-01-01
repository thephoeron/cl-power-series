;;;; kernel/library/iteration.lisp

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

;;;; ITERATE and MAPPING.

(in-package #:series-kernel)

(defmacro iterate-mac (var-value-list &rest body)
  "What ITERATE becomes: BODY applied to each element of the series, for its side effects."
  `(collect-ignore (mapping ,var-value-list ,@body)))

;; API
(defS iterate (var-value-list &rest body)
  "(iterate ({({var | ({var}*)} value)}*) {declaration}* {form}*)

Applies BODY to each element of the series, like MAPPING, but results are discarded, and NIL is
returned."
  iterate-mac
  :optimizer
  `(iterate-mac ,var-value-list ,@body)
  :trigger t)

;; API
(defS mapping (var-value-list &rest body)
  "(mapping ({({var | ({var}*)} value)}*) {declaration}* {form}*)

The macro MAPPING makes it easy to specify uses of MAP-FN where TYPE is T and the FUNCTION is a
literal lambda.  The syntax of MAPPING is analogous to that of LET.  The binding list specifies
zero or more variables that are bound in parallel to successive values of series.  The value part
of each pair is an expression that must produce a series.  The declarations and forms are treated
as the body of a lambda expression that is mapped over the series values.  A series of the first
values returned by this lambda expression is returned as the result of MAPPING."
  mapping-mac
  :optimizer
  (cl:let* ((bindings (mapcan #'(lambda (p) (process-let-series-pair p nil t))
                              var-value-list))
            (*renames* (revappend bindings *renames*)))
    (process-let-series-body nil
                             `((map-fn t #'(lambda ,(mapcar #'car bindings) ,@body)
                                       ,@(mapcar #'car bindings)))
                             bindings)))

(defmacro mapping-mac (var-value-list &body body)
  "MAPPING where it isn't optimized."
  (setq var-value-list (mapcar #'(lambda (p) (normalize-pair p t)) var-value-list))
  (cond ((every #'(lambda (p) (null (cdar p))) var-value-list)
         `(map-fn t
                  #'(lambda ,(mapcar #'caar var-value-list) ,@body)
                  ,@(mapcar #'cadr var-value-list)))
        ((null (cdr var-value-list))
         `(multiple-value-bind ,@(car var-value-list)
              (map-fn t #'(lambda ,(copy-list (caar var-value-list)) ,@body)
                      ,@(copy-list (caar var-value-list)))))
        (t `(apply #'map-fn t
                   #'(lambda ,(apply #'append (mapcar #'car var-value-list))
                       ,@body)
                   (nconc ,@(mapcar #'(lambda (p)
                                        (if (null (cdar p))
                                            `(list ,(cadr p))
                                            `(forceL ,(length (car p))
                                                     (multiple-value-list
                                                      ,(cadr p)))))
                                    var-value-list))))))
