;;;; Views for Quicklisp
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/quicklisp)

;;
;; GUI class for inspecting Quicklisp
;;

(defclass quicklisp (gui-class) ())

(defvar *quicklisp* (make-instance 'quicklisp :pane-title "Quicklisp"))

(defview releases (object (eql *quicklisp*))
  (-> t
      ql-dist:provided-releases
      thunk
      (multi-column-list-view
       :title "Releases"
       :priority 1
       :columns '("Name" "Distribution")
       :display (list #'identity
                      (alexandria:compose #'ql-dist:name #'ql-dist:dist)))))

(defview systems (object (eql *quicklisp*))
  (-> t
      ql-dist:provided-systems
      thunk
      (multi-column-list-view
       :title "Systems"
       :priority 2
       :columns '("Name" "Distribution")
       :display (list #'identity
                      (alexandria:compose #'ql-dist:name #'ql-dist:dist)))))

(defview distributions (object (eql *quicklisp*))
  (-> (ql-dist:all-dists)
      items
      (rename-view :title "Distributions" :priority 5)))

;;
;; Distributions
;;

(defmethod text-representation ((dist ql-dist:dist))
  (format nil "~a ~a"
          (ql-dist:name dist)
          (ql-dist:version dist)))

(defmethod html-representation ((dist ql-dist:dist) &optional id)
  (let ((standard (call-next-method)))
    (if (ql-dist:enabledp dist)
        standard
        (str:concat standard
                    " "
                    (markup:markup
                     (:span :class "inspector-error" "(disabled)"))))))

(defview releases (dist ql-dist:dist)
  (-> dist
      ql-dist:provided-releases
      copy-list
      (sort #'string< :key #'ql-dist:prefix)
      items
      (rename-view :title "Releases" :priority 1)))

(defview systems (dist ql-dist:dist)
  (-> dist
      ql-dist:provided-systems
      copy-list
      (sort #'string< :key #'ql-dist:name)
      items
      (rename-view :title "Systems" :priority 2)))

;;
;; Releases
;;

(defmethod text-representation ((release ql-dist:release))
  (ql-dist:prefix release))

(defview systems (release ql-dist:release)
  (-> release
      ql-dist:provided-systems
      items
      (rename-view :title "Systems" :priority 1)))

(defview system-files (release ql-dist:release)
  (-> release
      ql-dist:system-files
      items
      (rename-view :title "System files" :priority 5)))

;;
;; Systems
;;

(defmethod text-representation ((system ql-dist:system))
  (ql-dist:name system))

(defview dependencies (system ql-dist:system)
  (-> system
      ql-dist:required-systems
      items
      (rename-view :title "Dependendies" :priority 1)))
