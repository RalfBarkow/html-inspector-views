;;;; Package definition
;;
;;;; Copyright (c) 2024-2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views/standard
  (:use :cl :html-inspector-views)
  (:import-from :alexandria
   :if-let :when-let :compose)
  (:import-from :arrow-macros
   :-> :-<> :->> :-<>> :<> :some-> :some->>)
  (:import-from :cl-who :esc :fmt :htm :str)
  (:export #:👀representations
           #:👀slots #:slot-names
           #:👀error-message
           #:👀symbols
           #:👀use-list
           #:👀content
           #:👀repository
           #:dimmed
           #:file-content-view
           #:file-content-action-buttons
           #:mime-type
           #:*image*
           #:make-web-page #:make-graphviz-page
           #:source-view #:source-code-view #:source-as-html
           #:var-definition
           #:parse-lisp-code
           #:source-of #:top-level-forms-of
           #:cst-of #:package-of
           #:s-exp
           #:render-as-html
           #:render-one-form-as-html
           #:render-toplevel-cst
           #:find-linked-object
           #:*current-source-code-file*
           #:get-playground-content #:store-playground-content
           #:initial-playground-content
           #:playground-package
           #:playground-cache-directory
           #:playground-eval
           #:json-wrap #:json-unwrap #:json-data
           #:*icon-copy* #:*icon-eval* #:*icon-open-external*
            #:replace-cst-source
            #:replace-cst-source-in-file
           #+quicklisp #:*quicklisp*))
