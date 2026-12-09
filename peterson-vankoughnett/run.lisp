(cl:defpackage #:peterson-vankoughnett/run
  (:documentation "Start the cochain CLI directly from a source checkout.")
  (:use #:cl))

(cl:in-package #:peterson-vankoughnett/run)

(load (merge-pathnames "load.lisp" *load-truename*))
(asdf:load-system "peterson-vankoughnett/cli")
(peterson-vankoughnett/cli:entry-point)
