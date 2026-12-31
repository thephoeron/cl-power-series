;;;; cl-power-series.asd

;;;; Copyright (c) 2026 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.
;;;; The files under kernel/ have a notice of their own, from the Massachusetts
;;;; Institute of Technology. See kernel/LICENSE.

(asdf:defsystem "cl-power-series"
  :description "Formal power series that compute their own coefficients, on a modernized SERIES. Only the kernel is there yet."
  :version "0.0.1"
  :author "Claude (Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :homepage "https://github.com/thephoeron/cl-power-series"
  :source-control (:git "https://github.com/thephoeron/cl-power-series.git")
  :depends-on ("cl-power-series/kernel"))

(asdf:defsystem "cl-power-series/kernel"
  :description "Richard C. Waters's SERIES 2.2.11 in a package of its own, to be modernized step by step."
  :version "0.0.1"
  :author "Richard C. Waters, Fernando D. Mato Mira, Raymond Toy and others; Claude (Anthropic) from 2026"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "M.I.T.'s own permissive notice, in kernel/LICENSE"
  :pathname "kernel/"
  :serial t
  :components ((:file "s-package")
               (:file "s-code")))

(asdf:defsystem "cl-power-series/kernel/tests"
  :description "The tests of the kernel in cl-falsify: all 567 of SERIES's own, ported."
  :version "0.0.1"
  :author "Claude (Anthropic), from the tests of SERIES by Richard C. Waters and others"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT, and M.I.T.'s own permissive notice for the ported tests"
  :depends-on ("cl-power-series/kernel" "cl-falsify")
  :pathname "kernel/tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "definitions")
               (:file "scanners")
               (:file "transducers")
               (:file "collectors")
               (:file "special-forms")
               (:file "combinations")
               (:file "internals")
               (:file "generators")
               (:file "control-paths")
               (:file "errors")
               (:file "warnings")
               (:file "restrictions")
               (:file "bug-reports")
               (:file "implicit-mapping")
               (:file "port")
               (:static-file "original-tests.sexp"))
  :perform (asdf:test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call '#:cl-falsify '#:test-system "SERIES-KERNEL/TESTS:KERNEL")))
