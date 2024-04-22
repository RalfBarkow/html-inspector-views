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
       :columns '("Name" "Installed" "Distribution")
       :display (list #'identity
                      #'(lambda (release)
                          (if (ql-dist:installedp release) "✓" ""))
                      (alexandria:compose #'ql-dist:name #'ql-dist:dist)))))

(defview systems (object (eql *quicklisp*))
  (-> t
      ql-dist:provided-systems
      thunk
      (multi-column-list-view
       :title "Systems"
       :priority 2
       :columns '("Name" "Installed" "Distribution")
       :display (list #'identity
                      #'(lambda (system)
                          (if (ql-dist:installedp system) "✓" ""))
                      (alexandria:compose #'ql-dist:name #'ql-dist:dist)))))

(defview distributions (object (eql *quicklisp*))
  (-> (ql-dist:all-dists)
      thunk
      (list-view :title "Distributions" :priority 5)))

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
      thunk
      (multi-column-list-view
       :title "Releases"
       :priority 1
       :columns '("Name" "Installed")
       :display (list #'identity
                      #'(lambda (release)
                          (if (ql-dist:installedp release) "✓" ""))))))

(defview systems (dist ql-dist:dist)
  (-> dist
      ql-dist:provided-systems
      copy-list
      (sort #'string< :key #'ql-dist:name)
      thunk
      (multi-column-list-view
       :title "Systems"
       :priority 2
       :columns '("Name" "Installed")
       :display (list #'identity
                      #'(lambda (system)
                          (if (ql-dist:installedp system) "✓" ""))))))

(defview versions (dist ql-dist:dist)
  (when-let ((versions (ql-dist:available-versions dist)))
    (lazy-html-view :title "Versions" :priority 3
     (markup:markup
        (:small :class "inspector-index"
                (format nil "~a items" (length versions)))
        (:table :class "inspector-table"
                (loop for (date . url) in versions
                      collect
                      (markup:markup
                          (:tr (:td (:a :href url :target "_blank" date))))))))))

;;
;; Releases
;;

(defmethod text-representation ((release ql-dist:release))
  (ql-dist:prefix release))

(defview systems (release ql-dist:release)
  (-> release
      ql-dist:provided-systems
      thunk
      (list-view :title "Systems" :priority 1)))

(defview system-files (release ql-dist:release)
  (when-let (sysfiles (ql-dist:system-files release))
    (if (ql-dist:installedp release)
        (if (= 1 (length sysfiles))
            (system-file-view (first sysfiles) (ql-dist:base-directory release))
            (system-file-list-view sysfiles (ql-dist:base-directory release)))
        (system-filename-list-view sysfiles))))

(defun system-file-view (sysfile basedir)
  (-> sysfile
      (merge-pathnames basedir)
      content
      (rename-view :title "System file" :priority 3)))

(defun system-file-list-view (sysfiles basedir)
  (-<> sysfiles
       (mapcar #'(lambda (f) (merge-pathnames f basedir)) <>)
       thunk
       (list-view :title "System files" :priority 3
                  :display #'file-namestring)))

(defun system-filename-list-view (sysfiles)
  (-<> sysfiles
       (mapcar #'parse-namestring <>)
       thunk
       (list-view :title "System files" :priority 3)))

(defview files (release ql-dist:release)
  (when (ql-dist:installedp release)
    (-> release
        ql-dist:base-directory
        items
        (rename-view :title "Files" :priority 5))))

;;
;; Systems
;;

(defmethod text-representation ((system ql-dist:system))
  (ql-dist:name system))

(defview dependencies (system ql-dist:system)
  (when-let (deps (ql-dist:required-systems system))
    (list-view (thunk deps) :title "Dependendies" :priority 1)))
