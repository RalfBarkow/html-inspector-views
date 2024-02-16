;;;; Views for pathname objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defun pathname-components (p)
  (list (cons "Host" (pathname-host p))
        (cons "Device" (pathname-device p))
        (cons "Directory" (pathname-directory p))
        (cons "Name" (pathname-name p))
        (cons "Type" (pathname-type p))
        (cons "Version" (pathname-version p))))

(defmethod components ((object pathname))
  (multiple-value-bind (html-tree references)
      (-> object pathname-components key-value-table)
    (let* ((spinneret:*html-style* :tree)
           (*print-pretty* nil)
           (html (with-output-to-string (spinneret:*html*)
                   (spinneret:interpret-html-tree `(:table ,@html-tree)))))
      (make-instance 'html-view
                     :title "Components"
                     :priority 1
                     :references references
                     :html html))))

;;
;; Directory view
;;

(defmethod items ((object pathname))
  (unless (pathname-name object) ; test for directory
    (items (concatenate 'vector
                        (uiop:subdirectories object)
                        (uiop:directory-files object)))))
