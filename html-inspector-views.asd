;;;; System definitions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(asdf:defsystem #:html-inspector-views
  :description "Infrastructure for defining views for moldable HTML-based inspectors"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:cl-markup)
  :components ((:file "package")
               (:file "html-inspector-views")
               (:file "view-support")))

(asdf:defsystem #:html-inspector-views/standard
  :description "HTML inspector views for standard Common Lisp objects"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:html-inspector-views
               #:alexandria
               #:arrows
               #:str
               #:cl-markup
               #:closer-mop
               #:cl-base64)
  :components ((:file "package-standard")
               (:file "utils")
               (:file "basic")
               (:file "pathnames")
               (:file "numbers")
               (:file "symbols")
               (:file "lists")
               (:file "hash-tables")
               (:file "functions")
               (:file "classes")
               (:file "packages")
               (:file "systems")
               (:file "image")
               (:file "conditions")))

(asdf:defsystem #:html-inspector-views/quicklisp
  :description "HTML inspector views for Quicklisp"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:quicklisp
               #:html-inspector-views
               #:html-inspector-views/standard
               #:alexandria
               #:arrows
               #:str
               #:cl-markup)
  :components ((:file "package-quicklisp")
               (:file "quicklisp")))
