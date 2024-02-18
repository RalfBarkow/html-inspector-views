;;;; Views for pathname objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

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
                 :priority 1))))

;;
;; Directory view
;;

(defmethod items ((object pathname))
  (unless (pathname-name object) ; test for directory
    (items (concatenate 'vector
                        (uiop:subdirectories object)
                        (uiop:directory-files object)))))
