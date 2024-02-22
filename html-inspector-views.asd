;;;; System definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(asdf:defsystem #:html-inspector-views
  :description "Describe html-inspector-views here"
  :author "Konrad Hinsen <konrad.hinsen@fastmail.net>"
  :license  "GPL"
  :version "0.0.1"
  :serial t
  :depends-on (#:alexandria
               #:arrows
               #:str
               #:cl-markup
               #:closer-mop)
  :components ((:file "package")
               (:file "html-inspector-views")
               (:file "pathnames")
               (:file "lists")
               (:file "numbers")
               (:file "symbols")
               (:file "slots")
               (:file "functions")
               (:file "classes")
               (:file "packages")
               (:file "conditions")))
