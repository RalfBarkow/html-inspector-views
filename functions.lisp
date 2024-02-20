;;;; View showing the source code of a function
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defview source
  :documentation "Show source code of a function")

#+sbcl
(defun source-code (function)
  (let* ((fn-info (sb-introspect:find-definition-source function))
         (pathname (sb-introspect:definition-source-pathname fn-info))
         (offset (sb-introspect:definition-source-character-offset fn-info))
         (code (with-open-file (input pathname
                                      :direction :input
                                      :if-does-not-exist nil)
                 (when input
                   (loop for i from 0 below offset do (read-char input))
                   (read input)))))
    (values code pathname offset)))

#+sbcl
(defmethod source ((object function))
  (multiple-value-bind (code pathname offset)
      (source-code object)
    (html-view (markup:markup
                (:p (princ-to-string pathname))
                (:br)
                (:p (princ-to-string offset))
                (:br)
                (:br)
                (:pre (:code code)))
               nil
               :title "Source code"
               :priority 1)))


