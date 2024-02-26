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
  (multiple-value-bind (html-trs references)
      (-> object pathname-components key-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Components"
                 :priority 5))))

;;
;; Directory view
;;

(defmethod items ((object pathname))
  (unless (pathname-name object)        ; test for directory
    (let ((references '())
          (html1 '())
          (html2 '()))
      (loop for i from 0 and dir in (uiop:subdirectories object) do
        (let ((html-id (symbol-name (gensym "inspect"))))
          (push (markup:markup
                 (:tr (:td (:small (princ-to-string i)))
                      (:td (:button :id html-id :class "view-button"
                                    (last (pathname-directory dir))))))
                html1)
          (push (cons html-id dir)
                references)))
      (loop for i from 0 and file in (uiop:directory-files object) do
        (let ((html-id (symbol-name (gensym "inspect"))))
          (push (markup:markup
                 (:tr (:td (:small (princ-to-string i)))
                      (:td (:button :id html-id :class "view-button"
                                    (-> (make-pathname :name (pathname-name file)
                                                       :type (pathname-type file))
                                        princ-to-string)))))
                html2)
          (push (cons html-id file)
                references)))
      (let ((html
              (str:concat
               (unless (null html1)
                 (markup:markup
                  (:details :open nil
                            (:summary "Directories")
                            (:table 
                             (markup:raw (apply #'str:concat (nreverse html1)))))))
               (unless (null html2)
                 (markup:markup
                  (:details :open nil
                            (:summary "Files")
                            (:table 
                             (markup:raw (apply #'str:concat (nreverse html2))))))))))
        (unless (str:empty? html)
          (html-view html
                     references
                     :title "Items"
                     :priority 1))))))

