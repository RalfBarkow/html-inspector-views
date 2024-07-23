;;;; System definitions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(asdf:defsystem #:html-inspector-views
  :description "Infrastructure for defining views for moldable HTML-based inspectors"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:cl-who)
  :components ((:file "package")
               (:file "thunks")
               (:file "html")
               (:file "title-bar")
               (:file "views")
               (:file "view-support")
               (:file "gui-class")))

(asdf:defsystem #:html-inspector-views/standard
  :description "HTML inspector views for standard Common Lisp objects"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:html-inspector-views
               #:alexandria
               #:arrows
               #:cl-base64
               #:cl-dot
               #:cl-who
               #:closer-mop
               #:fset
               #:local-time
               #:plump #:plump-sexp
               #:str
               #:swank
               #:trivial-clipboard
               #:asdf #:uiop)
  :components ((:file "package-standard")
               (:file "utils")
               (:file "basic")
               (:file "pathnames")
               (:file "numbers")
               (:file "characters")
               (:file "symbols")
               (:file "lists")
               (:file "hash-tables")
               (:file "swank")
               (:file "functions")
               (:file "classes")
               (:file "packages")
               (:file "systems")
               (:file "image")
               (:file "conditions")
               (:file "views-on-views")
               (:file "graphviz")
               (:file "svg")
               #+quicklisp (:file "quicklisp")))

(asdf:defsystem #:html-inspector-views/fset
  :description "HTML inspector views for FSet objects"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:fset
               #:html-inspector-views
               #:alexandria
               #:arrows
               #:cl-who)
  :components ((:file "package-fset")
               (:file "fset")))
