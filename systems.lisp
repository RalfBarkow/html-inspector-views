;;;; Views for ASDF systems
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Text representation: just the system name
;;

(defmethod text-representation ((object asdf/system:system))
  (asdf:component-name object))

;;
;; Dependency view
;;

(defview dependencies
  :documentation "Show the dependencies of a system")

(defmethod dependencies ((object asdf/system:system))
  (let ((view (items (asdf:system-depends-on object))))
    (when view
      (setf (title view) "Dependencies")
      (setf (priority view) 5))
    view))

;;
;; Source code view (ASD file)
;;

(defview source
  :documentation "Show the source code file defining the system")

(defmethod source ((object asdf/system:system))
  (let ((view (content (asdf:system-source-file object))))
    (when view
      (setf (title view) "Source")
      (setf (priority view) 1))
    view))
