;;;; kernel/installation.lisp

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

;;;; INSTALL, which makes SERIES usable in a package, and the feature.

(in-package #:series-kernel)

(cl:defun install (&key (pkg *package*) (macro t) (shadow t) (implicit-map nil)
                   (remove nil) (shadow-extensions shadow))
  "Make SERIES usable in the package PKG, and return T. With MACRO, define the reader macros #Z and
#M in the current readtable. With SHADOW, let the names of SERIES take the place of those of
Common Lisp that it defines anew, and with SHADOW-EXTENSIONS those of the Lisp's own extensions.
IMPLICIT-MAP says whether functions are mapped implicitly. With REMOVE, take SERIES out of PKG
again."
  (setq *series-implicit-map* implicit-map)
  (when (not (packagep pkg)) (setq pkg (find-package pkg)))
  (cl:let ((spkg (find-package :series-kernel)))
    (when (not remove)
      (when macro
        (set-dispatch-macro-character #\# #\Z (cl:function series-reader))
        (set-dispatch-macro-character #\# #\M (cl:function abbreviated-map-fn-reader)))
      (when (not (eq pkg spkg))
        ;; This is here because UNTIL and COLLECT are loop clauses.
        (cl:multiple-value-bind (sym code) (find-symbol (symbol-name '#:until) pkg)
          (when (and sym (eq code :internal)
                     (not (boundp sym)) (not (fboundp sym)) (null (symbol-plist sym)))
            (unintern sym pkg)))
        (cl:multiple-value-bind (sym code) (find-symbol (symbol-name '#:collect) pkg)
          (when (and sym (eq code :internal)
                     (not (boundp sym)) (not (fboundp sym)) (null (symbol-plist sym)))
            (unintern sym pkg)))
        #+ (or cmu harlequin-common-lisp)
        (unintern 'series :common-lisp-user)
        (shadowing-import /ext-conflicts/ pkg)
        (use-package :series-kernel pkg)
        (when shadow (shadowing-import /series-forms/ pkg))
        (unless shadow-extensions
          (when /ext-conflicts/
            (cl:let* ((ext (find-package :extensions))
                      (syms (mapcar #'(lambda (s)
                                        (find-symbol (symbol-name s) ext))
                                    /ext-conflicts/)))
              (shadowing-import syms pkg))))))
    (when (and remove (member spkg (package-use-list pkg)))
      (unuse-package :series-kernel pkg)
      (dolist (sym (intersection (union /series-forms/ /ext-conflicts/)
                                 (package-shadowing-symbols pkg)))
        (unintern sym pkg))))
  t)

(pushnew :series-kernel *features*)

(provide "SERIES-KERNEL")
