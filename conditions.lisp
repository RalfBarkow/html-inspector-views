;;;; Views for conditions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Render conditions in CSS class "inspector-error"
;;

(defmethod html-representation ((object condition) &optional id)
  (let ((text (text-representation object)))
    (if id
        (markup (:span :id id :class "inspector-error" text))
        (markup (:span :class "inspector-error" text)))))
