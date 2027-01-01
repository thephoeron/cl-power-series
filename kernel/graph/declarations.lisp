;;;; kernel/graph/declarations.lisp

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

;;;; Reading the declarations and the docstring of a body.

(in-package #:series-kernel)

;; This takes a list of forms that may have documentation and/or
;; declarations in the initial forms.  It parses the declarations and
;; returns the remaining forms followed by the parsed declarations.
;; The list allowed-dcls specifies what kinds of declarations are
;; allowed. Error messages are given if any other kind of declaration
;; is found. Each allowed-dcl must be one of the symbols declared
;; special below.
(cl:defun decode-dcls (forms allowed-dcls)
  "FORMS without the docstring and the declarations at their start, and what these say for each
symbol of ALLOWED-DCLS, as more values. The symbols are DOC, IGNORES, TYPES, PROPS, OPTS,
OFF-LINE-PORTS, NO-COMPLAINTS, for declarations that are kept as they are, and GENERIC-OPTS, for
those of /ALLOWED-GENERIC-OPTS/. Any other declaration blocks optimization."
  (cl:let ((doc nil) (ignores nil) (types nil) (props nil)
           (opts nil) (off-line-ports nil) (no-complaints nil)
           (generic-opts nil))
    (declare (special doc ignores types props opts off-line-ports no-complaints generic-opts))
    (loop
      (when (and (member 'doc allowed-dcls)
                 (null doc) (stringp (car forms)) (cdr forms))
        (setq doc (pop forms)))
      (when (not (eq-car (car forms) 'declare)) (return nil))
      (dolist (d (cdr (pop forms)))
        (cond ((and (eq (car d) 'type)
                    (member 'types allowed-dcls))
               (dolist (v (cddr d)) (push (cons v (cadr d)) types)))
              ((and (or (member (car d) /short-hand-types/)
                        (and (listp (car d)) (member (caar d) /short-hand-types/)))
                    (member 'types allowed-dcls))
               (dolist (v (cdr d)) (push (cons v (car d)) types)))
              ((and (eq (car d) 'optimizable-series-function)
                    (member 'opts allowed-dcls))
               (setq opts (cond ((cadr d)) (t 1))))
              ((and (eq (car d) 'ignore)
                    (member 'ignores allowed-dcls))
               (setq ignores (append (cdr d) ignores)))
              ((and (eq (car d) 'propagate-alterability)
                    (member 'props allowed-dcls))
               (push (cdr d) props))
              ((and (eq (car d) 'off-line-port)
                    (member 'off-line-ports allowed-dcls))
               (setq off-line-ports (append off-line-ports (cdr d))))
              ((not (member 'no-complaints allowed-dcls))
               (if (member (car d) /allowed-generic-opts/)
                   (setq generic-opts (nconc generic-opts (list d)))
                   (rrs 1 "~%The declaration " d " blocks optimization.")))
              (t (setq no-complaints (nconc no-complaints (list d)))))))
    (values-list (cons forms (mapcar #'symbol-value allowed-dcls)))))
