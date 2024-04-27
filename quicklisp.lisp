;;;; Views for Quicklisp
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; GUI class for inspecting Quicklisp
;;

(defclass quicklisp (gui-class) ())

(defvar *quicklisp* (make-instance 'quicklisp :pane-title "Quicklisp"))

;; Available releases, installed ones show a checkmark
(defview releases (object (eql *quicklisp*))
  (-> t
      ql-dist:provided-releases
      thunk
      (multi-column-list-view
       :title "Releases"
       :priority 1
       :columns '(" " "Name" "Distribution")
       :display (list #'(lambda (release)
                          (if (ql-dist:installedp release) "✓" ""))
                      #'identity
                      (alexandria:compose #'ql-dist:name #'ql-dist:dist)))))

;; Available systems, installed ones show a checkmark
(defview systems (object (eql *quicklisp*))
  (-> t
      ql-dist:provided-systems
      thunk
      (multi-column-list-view
       :title "Systems"
       :priority 2
       :columns '(" " "Name" "Distribution")
       :display (list #'(lambda (system)
                          (if (ql-dist:installedp system) "✓" ""))
                      #'identity
                      (alexandria:compose #'ql-dist:name #'ql-dist:dist)))))

;; Available distributions with their preference values
(defview distributions (object (eql *quicklisp*))
  (-> (ql-dist:all-dists)
      thunk
      (multi-column-list-view
       :title "Distributions"
       :priority 5
       :columns '("Name" "Preference" "Updatable to")
       :display (list #'identity
                      #'ql-dist:preference
                      #'(lambda (dist)
                          (if-let (update (ql-dist:available-update dist))
                            (ql-dist:version update)
                            ""))))))

;;
;; Distributions
;;

;; Text representation is name + version
(defmethod text-representation ((dist ql-dist:dist))
  (format nil "~a ~a"
          (ql-dist:name dist)
          (ql-dist:version dist)))

;; HTML represation adds "disabled" in red for disabled distributions,
(defmethod html-representation ((dist ql-dist:dist) &optional id)
  (declare (ignore id))
  (let ((standard (call-next-method)))
    (if (ql-dist:enabledp dist)
        standard
        (str:concat standard
                    (markup:markup
                     (:span :class "inspector-error" " (disabled)"))))))

;; Add an enable/disable button to the title bar
(defmethod title-bar ((dist ql-dist:dist))
  (html-and-references
   (markup:markup
    (:span (insert-html-and-references (call-next-method))
           (if (ql-dist:enabledp dist)
               (markup:raw
                (action-button "Disable"
                               (thunk (ql-dist:disable dist)
                                      t)))
               (markup:raw
                (action-button "Enable"
                               (thunk (ql-dist:enable dist)
                                      t))))))))

;; Releases, in alphabetical order
(defview releases (dist ql-dist:dist)
  (-> dist
      ql-dist:provided-releases
      copy-list
      (sort #'string< :key #'ql-dist:prefix)
      thunk
      (multi-column-list-view
       :title "Releases"
       :priority 1
       :columns '(" " "Name")
       :display (list #'(lambda (release)
                          (if (ql-dist:installedp release) "✓" ""))
                      #'identity))))

;; Systems, in alphabetical order
(defview systems (dist ql-dist:dist)
  (-> dist
      ql-dist:provided-systems
      copy-list
      (sort #'string< :key #'ql-dist:name)
      thunk
      (multi-column-list-view
       :title "Systems"
       :priority 2
       :columns '(" " "Name")
       :display (list #'(lambda (system)
                          (if (ql-dist:installedp system) "✓" ""))
                      #'identity))))

;; The versions that are available locally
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

;; Update view if an update is available
(defview update (dist ql-dist:dist)
  (when-let (update (ql-dist:available-update dist))
    (multiple-value-bind (new updated removed)
        (ql-dist:update-release-differences dist update)
      (lazy-html-view :title "Update" :priority 5
       (markup:markup
        (:span
         (markup:raw
          (action-button (format nil "Install update to ~a" (ql-dist:version update))
                         (thunk (ql-dist:update-in-place dist update)
                                nil))))
        (:h4 "New")
        (:table :class "inspector-table"
                (map 'list
                     #'(lambda (item)
                         (markup:markup
                          (:tr
                           (:td
                            (markup:raw
                             (object-ref item :display #'ql-dist:prefix))))))
                     new))
        (:h4 "Updated")
        (:table :class "inspector-table"
                (:tr (:th "Old") (:th "New"))
                (map 'list
                     #'(lambda (item)
                         (markup:markup
                          (:tr (:td (markup:raw
                                     (object-ref (first item)
                                                 :display #'ql-dist:prefix)))
                               (:td (markup:raw
                                     (object-ref (second item)
                                                 :display #'ql-dist:prefix))))))
                     updated))
        (:h4 "Removed")
        (:table :class "inspector-table"
                (map 'list
                     #'(lambda (item)
                         (markup:markup
                          (:tr
                           (:td
                            (markup:raw
                             (object-ref item :display #'ql-dist:prefix))))))
                     removed)))))))
;;
;; Releases
;;

;; The text representation is the name of the release
(defmethod text-representation ((release ql-dist:release))
  (ql-dist:name release))

;; Add the distribution and an (un)install butto to the titlebar
(defmethod title-bar ((release ql-dist:release))
  (html-and-references
   (markup:markup
    (:span (insert-html-and-references (call-next-method))
           (:small " from " (ql-dist:name (ql-dist:dist release)))
           " "
           (if (ql-dist:installedp release)
               (markup:raw
                (action-button "Uninstall"
                               (thunk (ql-dist:uninstall release)
                                      t)))
               (markup:raw
                (action-button "Install"
                               (thunk (ql-dist:install release)
                                      t))))))))

;; The systems defined in the release
(defview systems (release ql-dist:release)
  (-> release
      ql-dist:provided-systems
      thunk
      (list-view :title "Systems" :priority 1)))

;; System (.asd) files. For installed releases, make the list point
;; to the actual pathnames for easy browsing. And if there is only one
;; system file, show it immediately.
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

;; For installed releases, show the top-level directory
(defview files (release ql-dist:release)
  (when (ql-dist:installedp release)
    (-> release
        ql-dist:base-directory
        items
        (rename-view :title "Files" :priority 5))))

;; Other releases with the same name
(defview alternatives (release ql-dist:release)
  (let ((releases (ql-dist::find-releases-named (ql-dist:name release))))
    (if (> (length releases) 1)
        (multi-column-list-view (thunk releases)
         :title "Alternatives"
         :priority 5
         :columns '("Preference" "Distribution")
         :display (list #'ql-dist:preference
                        (alexandria:compose #'ql-dist:name #'ql-dist:dist)))
        nil)))

;;
;; Systems
;;

;; The text representation is the name of the system
(defmethod text-representation ((system ql-dist:system))
  (ql-dist:name system))

;; Add the distribution/release and an (un)install butto to the titlebar
(defmethod title-bar ((system ql-dist:system))
  (html-and-references
   (markup:markup
    (:span (insert-html-and-references (call-next-method))
           (:small " from "
                   (ql-dist:name (ql-dist:dist system))
                   ":"
                   (ql-dist:name (ql-dist:release system)))
           " "
           (if (ql-dist:installedp system)
               (markup:raw
                (action-button "Uninstall"
                               (thunk (ql-dist:uninstall system)
                                      t)))
               (markup:raw
                (action-button "Install"
                               (thunk (ql-dist:install system)
                                      t))))))))

;; Dependency system as they are resolved by Quicklisp
(defview dependencies (system ql-dist:system)
  (when-let (deps (ql-dist:required-systems system))
    (-<> deps
         (mapcar #'ql-dist:find-system <>)
         thunk
         (list-view :title "Dependencies" :priority 1))))

;; Other systems with the same name
(defview alternatives (system ql-dist:system)
  (let ((systems (ql-dist::find-systems-named (ql-dist:name system))))
    (if (> (length systems) 1)
        (multi-column-list-view (thunk systems)
         :title "Alternatives"
         :priority 5
         :columns '("Preference" "Distribution" "Release")
         :display (list #'ql-dist:preference
                        (alexandria:compose #'ql-dist:name #'ql-dist:dist)
                        #'ql-dist:release))
        nil)))
