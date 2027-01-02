;;;; tests/tools/isolation.lisp

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.

;;;; Checks that each file of the kernel needs only what its system definition says.  Each
;;;; is compiled in a new image, where only the files that it depends on are loaded, and
;;;; those that they depend on.  A warning there, such as one about an undefined function,
;;;; variable or macro, means that a dependency is missing.  The libraries that the kernel
;;;; uses are loaded in all of them.  With Quicklisp loaded, from
;;;; the root of the repository:
;;;;   sbcl --non-interactive --load tests/tools/isolation.lisp
;;;; It prints ISOLATION-PASSED when no file has a warning, and exits with 1 otherwise.
;;;; SBCL only, since it's SBCL that warns about everything undefined, and the new images
;;;; are started with its options.

(defpackage #:cl-power-series/tools/isolation
  (:use #:cl)
  (:documentation "The check that each file of the kernel needs only what it says."))

(in-package #:cl-power-series/tools/isolation)

(defparameter *this-file* *load-truename* "This file, which every image loads.")

(pushnew (merge-pathnames "../../" (make-pathname :name nil :type nil :defaults *this-file*))
         asdf:*central-registry* :test #'equal)

(defun load-libraries ()
  "Load the systems that the kernel depends on."
  (handler-bind ((warning #'muffle-warning))
    (dolist (name (asdf:system-depends-on (asdf:find-system "cl-power-series/kernel")))
      (uiop:symbol-call '#:ql '#:quickload name :silent t))))

(defun files (component)
  "The source files in COMPONENT, in the order of the system definition."
  (if (typep component 'asdf:parent-component)
      (mapcan #'files (asdf:component-children component))
      (list component)))

(defun kernel-files ()
  "Every source file of the kernel."
  (files (asdf:find-system "cl-power-series/kernel")))

(defun file-name (file)
  "The name of FILE with its module's, such as merging/ports."
  (format nil "~{~a~^/~}" (rest (asdf:component-find-path file))))

(defun needed-files (file)
  "The files that have to be loaded before FILE is compiled, in order."
  (remove file (remove-if-not (lambda (component) (typep component 'asdf:cl-source-file))
                              (asdf:required-components file :goal-operation 'asdf:compile-op
                                                             :keep-operation 'asdf:load-op))))

(defun warnings-of (file)
  "The warnings of compiling FILE in this image, as lines of text."
  (let ((warnings '())
        (silence (make-broadcast-stream)))
    (uiop:with-temporary-file (:pathname output :type "fasl")
      (let ((*standard-output* silence)
            (*error-output* silence))
        (handler-bind ((warning (lambda (warning)
                                  (pushnew (substitute #\Space #\Newline (princ-to-string warning))
                                           warnings :test #'string=)
                                  (muffle-warning warning))))
          (compile-file (asdf:component-pathname file) :output-file output))))
    (nreverse warnings)))

(defun check-file (name)
  "Load what the file called NAME needs, compile it, and exit with 1 if there are warnings."
  (let* ((file (or (find name (kernel-files) :key #'file-name :test #'string=)
                   (error "The kernel has no file ~a." name)))
         (needed (needed-files file)))
    (dolist (other needed)
      (load (first (asdf:output-files 'asdf:compile-op other))))
    (let ((warnings (warnings-of file)))
      (format t "~&~a, with ~d files loaded: ~:[~{~%  ~a~}~;no warning~]~%"
              name (length needed) (null warnings) warnings)
      (finish-output)
      (uiop:quit (if warnings 1 0)))))

(defun passes-p (file)
  "Check FILE in a new image, print what that prints, and return true if it has no warning."
  (multiple-value-bind (output errors code)
      (uiop:run-program (list sb-ext:*runtime-pathname* "--noinform" "--no-sysinit" "--no-userinit"
                              "--non-interactive" "--eval" "(require :asdf)"
                              "--load" (uiop:native-namestring
                                        (merge-pathnames "setup.lisp" (symbol-value
                                                                       (find-symbol "*QUICKLISP-HOME*" '#:ql))))
                              "--load" (uiop:native-namestring *this-file*))
                        :output :string :error-output :output :ignore-error-status t
                        :environment (append (list (format nil "ISOLATED_FILE=~a" (file-name file)))
                                             (sb-ext:posix-environ)))
    (declare (ignore errors))
    (write-string output)
    (finish-output)
    (zerop code)))

(defun main ()
  "Check every file, or the one that ISOLATED_FILE names in this image."
  (load-libraries)
  (let ((name (uiop:getenvp "ISOLATED_FILE")))
    (if name
        (check-file name)
        (let ((files (kernel-files)))
          ;; The new images load what is compiled here.
          (handler-bind ((warning #'muffle-warning))
            (let ((*standard-output* (make-broadcast-stream)))
              (asdf:compile-system "cl-power-series/kernel")))
          (let ((failed (count-if-not #'passes-p files)))
            (format t "~&~d files of the kernel checked, and ~d need more than they say.~%"
                    (length files) failed)
            (format t "ISOLATION-~:[FAILED~;PASSED~]~%" (zerop failed))
            (finish-output)
            (uiop:quit (if (zerop failed) 0 1)))))))

(main)
