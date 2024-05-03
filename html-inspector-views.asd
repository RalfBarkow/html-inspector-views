;;;; System definitions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(asdf:defsystem #:html-inspector-views
  :description "Infrastructure for defining views for moldable HTML-based inspectors"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:cl-markup #:cl-who)
  :components ((:file "package")
               (:file "html-inspector-views")
               (:file "thunks")
               (:file "view-support")
               (:file "views")

               (:file "html")
               (:file "title-bar")))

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
               (:file "conditions")
               #+quicklisp (:file "quicklisp")))
