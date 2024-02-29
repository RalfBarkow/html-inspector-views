;;;; View showing the source code of a function
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Source code view
;;
(defview source
  :documentation "Show source code of a function")

(defmethod source ((object function))
  (when-let ((code (source-code function)))
    (html-view (markup:markup
                (:pre (:code code)))
               nil
               :title "Source code"
               :priority 1)))

(defun source-code (function)
  (multiple-value-bind (pathname offset)
      (source-code-location object)
    (when (and pathname offset)
      (with-open-file (input pathname
                             :direction :input
                             :if-does-not-exist nil)
        (when input
          (loop for i from 0 below offset do (read-char input))
          (read input))))))

;; For now, only SBCL is supported

#+sbcl
(defun source-code-location (function)
  (let* ((fn-info (sb-introspect:find-definition-source function))
         (pathname (sb-introspect:definition-source-pathname fn-info))
         (offset (sb-introspect:definition-source-character-offset fn-info)))
    (values pathname offset)))

#-sbcl
(defun source-code-location (function)
  (values nil nil))

;;
;; Function name as text representation
;;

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
