;;;; cl-power-series.asd

;;;; Copyright (c) 2026-2027 the cl-power-series Authors.
;;;; Released under the MIT License. See LICENSE for more information.
;;;; The files under kernel/ have a notice of their own, from the Massachusetts
;;;; Institute of Technology. See kernel/LICENSE.

(asdf:defsystem "cl-power-series"
  :description "Formal power series on a modernized SERIES. Only the kernel is there yet."
  :version "0.0.6"
  :author "Claude (Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@me.com>"
  :license "MIT"
  :homepage "https://github.com/thephoeron/cl-power-series"
  :source-control (:git "https://github.com/thephoeron/cl-power-series.git")
  :depends-on ("cl-power-series/kernel")
  :in-order-to ((asdf:test-op (asdf:test-op "cl-power-series/kernel/tests"))))

(asdf:defsystem "cl-power-series/kernel"
  :description "Richard C. Waters's SERIES 2.2.11 in a package of its own, to be modernized step by step."
  :version "0.0.6"
  :author "Richard C. Waters, Fernando D. Mato Mira, Raymond Toy and others; Claude (Anthropic) from 2026"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@me.com>"
  :license "M.I.T.'s own permissive notice, in kernel/LICENSE"
  :depends-on ("closer-mop")
  :pathname "kernel/"
  :in-order-to ((asdf:test-op (asdf:test-op "cl-power-series/kernel/tests")))
  :components
  ((:file "package")
   (:file "settings" :depends-on ("package"))
   (:module "utilities"
    :depends-on ("package")
    :components ((:file "types")
                 (:file "expansion")
                 (:file "binding")
                 (:file "sequences" :depends-on ("binding"))
                 (:file "forms" :depends-on ("sequences"))
                 (:file "constants")
                 (:file "declarations" :depends-on ("types" "sequences"))))
   (:file "conditions" :depends-on ("settings" "utilities"))
   (:module "fragments"
    :depends-on ("conditions")
    :components ((:file "structures")
                 (:file "code" :depends-on ("structures"))
                 (:file "operations" :depends-on ("structures"))
                 (:file "operators")))
   (:module "walker"
    :depends-on ("fragments")
    :components ((:file "macroexpansion")
                 (:file "walk" :depends-on ("macroexpansion"))))
   (:file "series-objects" :depends-on ("conditions"))
   (:module "graph"
    :depends-on ("walker")
    :components ((:file "types")
                 (:file "fragmentation" :depends-on ("types"))
                 (:file "special-forms" :depends-on ("fragmentation"))
                 (:file "expressions" :depends-on ("fragmentation"))
                 (:file "declarations" :depends-on ("expressions"))))
   (:module "code-generation"
    :depends-on ("fragments" "series-objects")
    :components ((:file "types")
                 (:file "variables" :depends-on ("types"))
                 (:file "loops" :depends-on ("variables"))
                 (:file "physical" :depends-on ("loops"))))
   (:module "merging"
    :depends-on ("graph" "code-generation")
    :components ((:file "coercion")
                 (:file "substitution")
                 (:file "dead-code")
                 (:file "ports")
                 (:file "on-line" :depends-on ("ports"))
                 (:file "off-line" :depends-on ("on-line"))
                 (:file "splitting" :depends-on ("on-line"))
                 (:file "phases"
                  :depends-on ("coercion" "substitution" "dead-code" "splitting"))))
   (:module "definers"
    :depends-on ("merging")
    :components ((:file "defs")
                 (:file "operators" :depends-on ("defs"))
                 (:file "defun" :depends-on ("defs"))
                 (:file "fragl")
                 (:file "fragment-parts" :depends-on ("fragl"))
                 (:file "series-operators" :depends-on ("operators" "fragment-parts"))))
   (:module "library"
    :depends-on ("definers")
    :components ((:file "collectors")
                 (:file "special-forms")
                 (:file "mapping")
                 (:file "iteration" :depends-on ("special-forms" "mapping"))
                 (:file "alteration" :depends-on ("mapping"))
                 (:file "scanners" :depends-on ("mapping"))
                 (:file "transducers" :depends-on ("special-forms" "scanners"))
                 (:file "gatherers"
                  :depends-on ("collectors" "special-forms" "scanners"))
                 (:file "producing" :depends-on ("gatherers"))
                 (:file "literals" :depends-on ("scanners"))))
   (:file "installation" :depends-on ("library"))))

(asdf:defsystem "cl-power-series/kernel/tests"
  :description "The tests of the kernel in cl-falsify: all 567 of SERIES's own, ported, and those that they leave out."
  :version "0.0.6"
  :author "Claude (Anthropic), from the tests of SERIES by Richard C. Waters and others"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@me.com>"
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
               (:module "situations"
                :serial t
                :components ((:file "names")
                             (:file "collectors")
                             (:file "scanners")
                             (:file "transducers")
                             (:file "mapping")
                             (:file "alteration")
                             (:file "generators")
                             (:file "literals")
                             (:file "operators")
                             (:static-file "user-operators.lisp")
                             (:file "definer")
                             (:static-file "defined-operators.lisp")))
               (:file "messages")
               (:file "boundaries")
               (:module "branches"
                :serial t
                :components ((:file "utilities")
                             (:file "conditions")
                             (:file "fragments")
                             (:file "walker")
                             (:file "series-objects")
                             (:file "graph")
                             (:file "code-generation")
                             (:file "merging")
                             (:file "definers")
                             (:file "library")
                             (:file "installation")))
               (:static-file "original-tests.sexp")
               (:static-file "unreached.sexp")
               (:static-file "MEASURES.md"))
  :perform (asdf:test-op (operation system)
             (declare (ignore operation system))
             (uiop:symbol-call '#:cl-falsify '#:test-system "SERIES-KERNEL/TESTS:KERNEL")))
