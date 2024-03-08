;;;; Views for pathname objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Components view
;;

(defun pathname-components (p)
  (list (cons "Host" (pathname-host p))
        (cons "Device" (pathname-device p))
        (cons "Directory" (pathname-directory p))
        (cons "Name" (pathname-name p))
        (cons "Type" (pathname-type p))
        (cons "Version" (pathname-version p))))

(defmethod components ((object pathname))
  (lazy-html-view #'(lambda ()
                      (-> object pathname-components key-value-table))
                  :title "Components"
                  :priority 5))

;;
;; Directory view
;;

(defmethod items ((object pathname))
  (unless (or (pathname-name object)
              (zerop (+ (length (uiop:subdirectories object))
                        (length (uiop:directory-files object)))))
    (lazy-html-view #'(lambda ()
                        (directory-items object))
                    :title "Items"
                    :priority 1)))

(defun directory-items (pathname)
  (let* ((references (make-accumulator))
         (html1
           (loop for dir in (uiop:subdirectories pathname)
                 and i from 0
                 collect (markup:markup
                          (:tr (:td (:small :class "inspector-index"
                                            (princ-to-string i)))
                               (:td (markup:raw (clickable-element dir references
                                                                   :show (car (last (pathname-directory dir))))))))))
         (html2
           (loop for file in (uiop:directory-files pathname)
                 and i from 0
                 collect (markup:markup
                          (:tr (:td (:small :class "inspector-index"
                                            (princ-to-string i)))
                               (:td (:td (markup:raw (clickable-element file references
                                                                        :show (-> (make-pathname :name (pathname-name file)
                                                                                                 :type (pathname-type file))
                                                                                  princ-to-string)))))))))
         (html
           (str:concat
            (unless (null html1)
              (markup:markup
               (:details :open nil
                         (:summary "Directories")
                         (:table 
                          (markup:raw (apply #'str:concat html1))))))
            (unless (null html2)
              (markup:markup
               (:details :open nil
                         (:summary "Files")
                         (:table 
                          (markup:raw (apply #'str:concat html2)))))))))
    (values html (accumulator-items references))))

;;
;; Content view
;;

(defview content
  :documentation "Show the content of a file")

(defmethod content ((object pathname))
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
  (lazy-html-view #'(lambda ()
                      (let* ((bytes (alexandria:read-file-into-byte-vector pathname))
                             (encoded (base64:usb8-array-to-base64-string bytes))
                             (mime (mime-type (-> pathname pathname-type str:upcase alexandria:make-keyword)))
                             (data-url (str:concat "data:" mime ";base64," encoded)))
                        (values (markup:markup (:img :src data-url :width "100%"))
                                nil)))
                  :title "Image"
                  :priority 1))
