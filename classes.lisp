;;;; Views for classes
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defmethod text-representation ((object class))
  (if-let ((symbol (class-name object)))
    (-> symbol symbol-package-qualified-name str:downcase)
    (call-next-method)))
