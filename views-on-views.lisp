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

(defview html-sexp (object view)
  (lazy-html-view :title "HTML/sexp" :priority 3
    (html
      (:code
       (:pre (esc (with-output-to-string (s)
                    (-> object
                        view-html
                        plump:parse
                        plump-sexp:serialize
                        cdr
                        (pprint s)))))))))

(defview scripts (object view)
  (when-let (scripts (view-scripts object))
    (lazy-html-view :title "Scripts" :priority 4
      (html
        (:small :class "inspector-index"
                (fmt "~a item(s)" (length scripts)))
        (:table :class "inspector-table"
                (loop for url in scripts do
                  (html
                    (:tr (:td (:a :href url :target "_blank" (esc url)))))))))))

;;
;; References and actions
;;

(defview references (object view)
  (reference-view object "inspect" "References" 5))

(defview actions (object view)
  (reference-view object "action" "Actions" 6))

(defun reference-view (object reftype title priority)
  (when-let (refs (->> object
                       view-references
                       (remove-if-not #'(lambda (pair)
                                          (string= reftype
                                                   (->> pair
                                                        car
                                                        (str:split "-")
                                                        first))))))
    (multi-column-list-view refs
                            :title title
                            :priority priority
                            :columns '("Id" "Object")
                            :display (list #'(lambda (pair) (car pair))
                                           #'(lambda (pair) (cdr pair))))))

