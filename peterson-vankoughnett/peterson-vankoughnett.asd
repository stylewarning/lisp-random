(cl:defpackage #:peterson-vankoughnett/system
  (:documentation "ASDF definitions for the cochain engine and its test system.")
  (:use #:cl))

(cl:in-package #:peterson-vankoughnett/system)

(asdf:defsystem "peterson-vankoughnett"
  :description "Bounded cochain calculations for the height-two v1-Bockstein."
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("coalton/xmath")
  :serial t
  :components ((:ct-file "action")
               (:ct-file "lift")
               (:ct-file "height-two")
               (:ct-file "cobar")
               (:ct-file "crystalline")
               (:ct-file "families")
               (:ct-file "one-line")
               (:ct-file "witness-search")
               (:ct-file "two-line")
               (:ct-file "transport")
               (:ct-file "positive")
               (:ct-file "symbolic")
               (:file "api"))
  :in-order-to ((asdf:test-op (asdf:test-op "peterson-vankoughnett/tests"))))

(asdf:defsystem "peterson-vankoughnett/tests"
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("peterson-vankoughnett")
  :components ((:ct-file "tests"))
  :perform (asdf:test-op (op system)
             (declare (ignore op system))
             (uiop:symbol-call '#:peterson-vankoughnett/tests '#:run-tests)))

(asdf:defsystem "peterson-vankoughnett/cli"
  :description "Standalone command-line interface for the cochain engine."
  :defsystem-depends-on ("coalton-asdf")
  :depends-on ("peterson-vankoughnett")
  :components ((:ct-file "cli"))
  :build-operation "program-op"
  :build-pathname "build/pv"
  :entry-point "peterson-vankoughnett/cli:entry-point"
  :perform (asdf:program-op (op system)
             (setf uiop:*lisp-interaction* nil)
             (uiop:dump-image (asdf:output-file op system) :executable t
                              #+sb-core-compression :compression #+sb-core-compression t)))
