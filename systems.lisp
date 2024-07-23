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

(defview dependency-graph (system asdf/system:system)
  (when (system-dependencies system)
    (-<> system
         list
         (cl-dot:generate-graph-from-roots 'system-dependencies <>)
         rendered
         (rename-view :title "Dependency graph"
                      :priority 6))))

(defun dependency-tree (system)
  (cons system
        (mapcar #'dependency-tree (system-dependencies system))))

(defun system-dependencies (system)
  (->> system
       asdf:system-depends-on
       (remove-if-not #'stringp)
       (mapcar #'asdf:find-system)))

(defmethod cl-dot:graph-object-node ((graph (eql 'system-dependencies))
                                     (object asdf:system))
  (make-instance 'cl-dot:node
                 :attributes `(:label ,(asdf:component-name object)
                               :shape :box)))

(defmethod cl-dot:graph-object-points-to ((graph (eql 'system-dependencies))
                                          (object asdf:system))
  (system-dependencies object))

(defmethod cl-dot:graph-object-cluster ((graph (eql 'system-dependencies))
                                        (object asdf:system))
  (make-instance 'cl-dot:cluster
                 :id 
                 (fset:lookup (slot-value *image* 'system-layer) object)
                 :attributes '(:color "white")))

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
                      :priority 7))))

(defview dependee-graph (system asdf/system:system)
  (when (system-dependees system)
    (-<> system
         list
         (cl-dot:generate-graph-from-roots 'system-dependees <>)
         rendered
         (rename-view :title "Dependee graph"
                      :priority 8))))

(defun system-dependees (system)
  (->> system
       (fset:lookup (slot-value *image* 'system-dependees))
       (fset:convert 'list)))

(defun dependee-tree (system)
  (cons system
        (mapcar #'dependee-tree (system-dependees system))))

(defmethod cl-dot:graph-object-node ((graph (eql 'system-dependees))
                                     (object asdf:system))
  (make-instance 'cl-dot:node
                 :attributes `(:label ,(asdf:component-name object)
                               :shape :box)))

(defmethod cl-dot:graph-object-pointed-to-by ((graph (eql 'system-dependees))
                                              (object asdf:system))
  (fset:convert 'list (fset:lookup (slot-value *image* 'system-dependees) object)))

(defmethod cl-dot:graph-object-cluster ((graph (eql 'system-dependees))
                                        (object asdf:system))
  (make-instance 'cl-dot:cluster
                 :id 
                 (fset:lookup (slot-value *image* 'system-layer) object)
                 :attributes '(:color "white")))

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
