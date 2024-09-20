;;;; Views for the image
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; The singleton image object stores information about systems
;; and packages that are used by various views.
;;

(defclass image (gui-class)
  ((system-layer :reader image-system-layer :initform nil)
   (system-dependees :reader image-system-dependees :initform nil)))

(defmethod image-system-layer :before ((image image))
  (unless (slot-value image 'system-layer)
    (precompute-dependency-data image)))

(defmethod image-system-dependees :before ((image image))
  (unless (slot-value image 'system-dependees)
    (precompute-dependency-data image)))

(defvar *image* (make-instance 'image :pane-title "Image"))

(defmethod text-representation ((image image))
  "Image")

;;
;; Precompute dependency information on all systems, to speed up view
;; generation.
;;

(defun precompute-dependency-data (image)
  (setf (slot-value image 'system-layer) (precompute-layers))
  (setf (slot-value image 'system-dependees) (precompute-dependees))
  ;; Recompute every time a system is loaded.
  (defmethod asdf:perform :after ((op asdf:load-op) component)
    (declare (ignore op) (ignore component))
    (precompute-dependency-data *image*)))

(defun precompute-layers ()
  (let ((layers (fset:empty-map 0))) ;; Default of 0 for missing systems
    (labels ((find-layer (system)
               (let ((layer (fset:@ layers system)))
                 (if (= layer 0)
                     (progn
                       (setf layer (compute-layer system))
                       (fset:adjoinf layers system layer)))
                 layer))
             (compute-layer (system)
               (+ 1
                  (reduce #'max
                          (system-dependencies system)
                          :key #'(lambda (s) (find-layer s))
                          :initial-value 0))))
      (dolist (system (loaded-systems))
        (find-layer system))
      layers)))

(defun precompute-dependees ()
  (let ((dependees (fset:empty-map (fset:empty-seq))))
    (dolist (system (loaded-systems))
      (dolist (dep (system-dependencies system))
        (fset:push-last (fset:@ dependees dep) system)))
    (fset:image #'(lambda (key seq)
                    (values key (fset:sort seq #'string<
                                           :key #'asdf:component-name)))
                dependees)))

;;
;; A view for all packages
;;

(defview package-view (object image)
  (-> (list-all-packages)
      (sort #'string< :key #'package-name)
      thunk
      (list-view :title "Packages"
                 :priority 2)))

;;
;; A view for all loaded ASDF systems
;;

(defview loaded-system-view (object image)
  (-> (loaded-systems)
      (sort #'string< :key #'asdf:component-name)
      thunk
      (list-view :title "Loaded systems"
                 :priority 1)))

(defun loaded-systems ()
  (->> (asdf:already-loaded-systems)
       (mapcar #'asdf:find-system)))

;;
;; A view for *features*
;;

(defview feature-view (object image)
  (-<> *features*
       copy-list
       (sort #'string<)
       (mapcar #'str:downcase <>)
       thunk
       (list-view :title "Features"
                  :priority 3)))

;;
;; A view for version numbers
;;

(defview version-view (object image)
  (lazy-html-view :title "Versions" :priority 4
    (html
      (:div
       (:h4 "Machine and supporting software")
       (:p (esc (machine-type)) (esc " ") (esc (or (machine-version) "(unknown version)")))
       (:p (esc (software-type)) (esc " ") (esc (or (software-version) "(unknown version)"))))
      (:div 
       (:h4 (esc "Lisp implementation"))
       (:p (esc (lisp-implementation-type)) (esc " ") (esc (lisp-implementation-version))))
      (:div
       (:h4 (esc "ASDF"))
       (:p (esc (asdf:asdf-version))))
            (:div
       (:h4 (esc "UIOP"))
       (:p (esc uiop:*uiop-version*))))))

;;
;; A view for all registered but not loaded ASDF systems
;;

(defview registered-system-view (object image)
  (-<> (set-difference (asdf:registered-systems) (asdf:already-loaded-systems))
       (sort #'string<)
       (mapcar #'asdf:find-system <>)
       (list-view :title "Registered unloaded systems"
                  :priority 5)))
