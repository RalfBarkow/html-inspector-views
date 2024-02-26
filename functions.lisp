;;;; View showing the source code of a function
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defview source
  :documentation "Show source code of a function")

#+sbcl
(defun source-code (function)
  (let* ((fn-info (sb-introspect:find-definition-source function))
         (pathname (sb-introspect:definition-source-pathname fn-info))
         (offset (sb-introspect:definition-source-character-offset fn-info))
         (code (when (and pathname offset)
                 (with-open-file (input pathname
                                        :direction :input
                                        :if-does-not-exist nil)
                   (when input
                     (loop for i from 0 below offset do (read-char input))
                     (read input))))))
    (if code
      (values code pathname offset)
      (values nil nil nil))))

#+sbcl
(defmethod source ((object function))
  (multiple-value-bind (code pathname offset)
      (source-code object)
    (when code
      (html-view (markup:markup
                  (:p (princ-to-string pathname))
                  (:br)
                  (:p (princ-to-string offset))
                  (:br)
                  (:br)
                  (:pre (:code code)))
                 nil
                 :title "Source code"
                 :priority 1))))

#+sbcl
(setf (fdefinition 'function-name) #'sb-impl::%fun-name)

#-sbcl
(defun function-name (function)
  (let ((portable-fn (or (some->> (find-package :slynk-backend)
                                  (find-symbol "FUNCTION-NAME"))
                         (some->> (find-package :swank-backend)
                                  (find-symbol "FUNCTION-NAME")))))
    (when portable-fn
      (funcall portable-fn function))))

(defmethod text-representation ((object function))
  (if-let ((name (function-name object)))
    (if (symbolp name)
        (-> name symbol-package-qualified-name str:downcase)
        (-> name princ-to-string))
    (call-next-method)))
