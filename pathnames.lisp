;;;; Views for pathname objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Components view
;;

(defview components (object pathname)
  (-> object
      pathname-components
      thunk
      key-value-table-view
      (rename-view :title "Components"
                   :priority 5)))

(defun pathname-components (p)
  (list (cons "Host" (pathname-host p))
        (cons "Device" (pathname-device p))
        (cons "Directory" (pathname-directory p))
        (cons "Name" (pathname-name p))
        (cons "Type" (pathname-type p))
        (cons "Version" (pathname-version p))))

;;
;; Directory view
;;

(defview items (object pathname)
  (unless (or (pathname-name object)
              (zerop (+ (length (uiop:subdirectories object))
                        (length (uiop:directory-files object)))))
    (-> (lazy-html-view (directory-items object))
        (rename-view :title "Items"
                     :priority 1))))

(defun directory-items (pathname)
  (let* ((html1 (subdirectories pathname))
         (html2 (files pathname)))
    (markup:markup
     (:details :open nil
               (:summary "Directories")
               (:table :class "inspector-table" (identity html1)))
     (:details :open nil
               (:summary "Files")
               (:table :class "inspector-table" (identity html2))))))

(defun subdirectories (pathname)
  (loop for dir in (uiop:subdirectories pathname)
        and i from 0
        with display
        collect (progn
                  (setf display (car (last (pathname-directory dir))))
                  (markup:markup
                   (:tr (:td (:small :class "inspector-index"
                                     (princ-to-string i)))
                        (:td (markup:raw
                              (object-ref dir :display display))))))))

(defun files (pathname)
  (loop for file in (uiop:directory-files pathname)
        and i from 0
        with display
        collect (progn
                  (setf display (-> (make-pathname :name (pathname-name file)
                                                   :type (pathname-type file))
                                    princ-to-string))
                  (markup:markup
                   (:tr (:td (:small :class "inspector-index"
                                     (princ-to-string i)))
                        (:td (:td (markup:raw
                                   (object-ref file :display display)))))))))

;;
;; Content view
;;

(defview content (object pathname)
  (when (and (pathname-name object)        ; test for file
             (uiop:file-exists-p object))  ; test for existence
    (file-content (-> object pathname-type str:upcase alexandria:make-keyword) object)))

;; Dispatch by pathname-type

(defgeneric file-content (type pathname))

(defmethod file-content ((type t) pathname)
  nil)

(defmethod file-content ((type (eql :nil)) pathname)
  nil)

(defmethod file-content ((type (eql :jpg)) pathname)
  (image-view pathname))

(defmethod file-content ((type (eql :jpeg)) pathname)
  (image-view pathname))

(defmethod file-content ((type (eql :png)) pathname)
  (image-view pathname))

(defmethod file-content ((type (eql :gif)) pathname)
  (image-view pathname))

;; Images are rendered directly by the browser

(defgeneric mime-type (type))

(defmethod mime-type ((type (eql :jpg)))
  "image/jpeg")

(defmethod mime-type ((type (eql :jpeg)))
  "image/jpeg")

(defmethod mime-type ((type (eql :png)))
  "image/png")

(defmethod mime-type ((type (eql :gif)))
  "image/gif")

(defun image-view (pathname)
  (make-lazy-html-view
   #'(lambda ()
       (let* ((bytes (alexandria:read-file-into-byte-vector pathname))
              (encoded (base64:usb8-array-to-base64-string bytes))
              (mime (mime-type (-> pathname pathname-type str:upcase alexandria:make-keyword)))
              (data-url (str:concat "data:" mime ";base64," encoded)))
         (values (markup:markup (:img :src data-url :width "100%"))
                 nil)))
   :title "Image"
   :priority 1))
