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

(defview dependencies (system asdf/system:system)
  (when (system-dependencies system)
    (-<> system
         dependency-tree
         cdr 
         (cons nil <>)
         thunk
         tree-view
         (rename-view :title "Dependencies"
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

(defview dependees (system asdf/system:system)
  (when (system-dependees system)
    (-<> system
         dependee-tree
         cdr
         (cons nil <>)
         thunk
         tree-view
         (rename-view :title "Dependees"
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

(defview source (system asdf/system:system)
  (-> (content (asdf:system-source-file system))
      (rename-view :title "Source"
                   :priority 1)))

;;
;; Files view (directory containing the ASD file)
;;

(defview files (system asdf/system:system)
  (when-let (source-file (asdf:system-source-file system))
    (-<> source-file
         pathname-directory
         (make-pathname :directory <>)
         items
         (rename-view :title "Files"
                      :priority 2))))
