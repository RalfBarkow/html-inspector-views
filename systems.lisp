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
  (multiple-value-bind (html references)
      (->> system dependency-tree cdr (cons nil) tree)
    (unless (str:empty? html)
      (html-view html
                 references
                 :title "Dependencies"
                 :priority 5))))

(defun dependency-tree (system)
  (cons system
        (mapcar #'dependency-tree (system-dependencies system))))

(defun system-dependencies (system)
  (->> system
      asdf:system-depends-on
      (remove-if-not #'stringp)
      (mapcar #'asdf:find-system)))

;;
;; Dependendee view
;;

(defview dependees
  :documentation "Show the dependees of a system")

(defmethod dependees ((system asdf/system:system))
  (multiple-value-bind (html references)
      (->> system dependee-tree cdr (cons nil) tree)
    (unless (str:empty? html)
      (html-view html
                 references
                 :title "Dependees"
                 :priority 6))))

(defun system-dependees (system)
  (remove-if-not #'(lambda (s) (member (asdf:component-name system)
                                       (asdf:system-depends-on s)
                                       :test #'equal))
                 (loaded-systems)))

(defun dependee-tree (system)
  (cons system
        (mapcar #'dependee-tree (system-dependees system))))

;;
;; Source code view (ASD file)
;;

(defview source
  :documentation "Show the source code file defining the system")

(defmethod source ((system asdf/system:system))
  (let ((view (content (asdf:system-source-file system))))
    (when view
      (setf (title view) "Source")
      (setf (priority view) 1))
    view))
