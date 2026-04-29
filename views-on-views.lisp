;;;; Views on view objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Source code
;;

(defview 👀source (object view)
  (-> object
      view-method
      👀source
      (rename :title "Source code" :priority 2)))

;;
;; The view itself
;;

(defview 👀view (object view)
  ;; The funcall makes a copy of the view if it has a registered
  ;; generating method. This is necessary because the slot view-method
  ;; of the view is modified by an :around method.
  (-> (handler-case
          (funcall (c2mop:method-generic-function (view-method object))
                   (view-object object))
        (unbound-slot (c) (declare (ignore c)) object))
      (rename :title "View" :priority 1)))

;;
;; HTML code
;;

(defview 👀assets (object view)
  (when-let (assets (view-assets object))
    (let ((js-assets (select-assets assets :js))
          (css-assets (select-assets assets :css))
          (path-assets (select-assets assets :path)))
      (html-view :title "Assets" :priority 4
        (when js-assets
          (html
            (:h4 "JavaScript")
            (asset-table js-assets)))
        (when css-assets
          (html
            (:h4 "CSS")
            (asset-table css-assets)))
        (when path-assets
          (html
            (:h4 "Paths")
            (html-table path-assets
                        :inspect-items :by-column
                        :display (list #'first #'second))))))))

(defun select-assets (all-assets type)
  (mapcar #'rest
          (remove-if-not #'(lambda (asset)
                             (eq type (first asset)))
                         all-assets)))

(defun asset-table (assets)
  (html
    (:table :class "inspector-table"
      (loop for url in assets do
        (html
          (:tr
           (:td (:a :href url :target "_blank" (esc (text-representation url))))))))))

;;
;; References and actions
;;

(defview 👀references (object view)
  (reference-view object "inspect" "References" 5))

(defview 👀actions (object view)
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

