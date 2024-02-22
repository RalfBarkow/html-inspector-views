;;;; Views for packages
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defmethod text-representation ((object package))
  (-> object package-name str:downcase))
