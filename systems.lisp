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

(defmethod dependencies ((system asdf/system:system))
  (let ((view (items (mapcar #'asdf:find-system (asdf:system-depends-on system)))))
    (when view
      (setf (title view) "Dependencies")
      (setf (priority view) 5))
    view))

;;
;; Dependendee view
;;

(defview dependees
  :documentation "Show the dependees of a system")

(defmethod dependees ((object asdf/system:system))
  (let ((view (items (dependees-of object))))
    (when view
      (setf (title view) "Dependendees")
      (setf (priority view) 6))
    view))

(defun dependees-of (system)
  (remove-if-not #'(lambda (s) (member (asdf:component-name system)
                                       (asdf:system-depends-on s)
                                       :test #'equal))
                 (loaded-systems)))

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
