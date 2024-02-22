;;;; Views for conditions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defmethod html-representation ((object condition))
  (markup:markup (:span :class "inspector-error" (text-representation object))))
