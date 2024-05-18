;;;; Views on view objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Source code
;;

(defview source (object view)
  (-> object
      view-method
      source
      (rename-view :title "Source code" :priority 1)))

;;
;; HTML code
;;

(defview html-code (object view)
  (lazy-html-view :title "HTML" :priority 2
    (html
      (:code
       (:pre (esc (view-html object)))))))

;;
;; References
;;

(defview references (object view)
  (-> object
      view-references
      (multi-column-list-view
       :title "References"
       :priority 3
       :columns '("Id" "Object")
       :display (list #'(lambda (pair) (car pair))
                      #'(lambda (pair) (cdr pair))))))
