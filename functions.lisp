;;;; View showing the source code of a function
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Function name as text representation
;;

(defmethod text-representation ((object function))
  (if-let ((name (function-name object)))
    (if (symbolp name)
        (-> name symbol-package-qualified-name str:downcase)
        (-> name princ-to-string))
    (call-next-method)))

;;
;; Source code view
;;

(defview source (object function)
  (when-let ((code (source-code object)))
    (html-view :title "Source code" :priority 1
      (html (:pre (:code (esc code)))))))

(defun source-code (object)
  (multiple-value-bind (pathname offset)
      (source-code-location object)
    (when (and pathname offset)
      (with-open-file (input pathname
                             :direction :input
                             :if-does-not-exist nil)
        (when input
          (loop for i from 0 below (- offset 1) do (read-char input))
          (princ-to-string (read input)))))))

;; Methods of a generic function

(defview methods (fn standard-generic-function)
  (list-view (c2mop:generic-function-methods fn)
             :title "Methods"
             :priority 3))

;;
;; Callers
;;

(defview callers (fn function)
  (when-let (callers (find-callers fn))
    (list-view callers
               :title "Callers"
               :priority 11
               :display #'text-representation)))

;;
;; Methods
;;

(defmethod text-representation ((method method))
  (format nil "~a ~a"
          (-> method
              c2mop:method-generic-function
              text-representation)
          (->> method
              c2mop:method-specializers
              (mapcar #'text-representation))))

(defmethod text-representation ((eqs c2mop:eql-specializer))
  (format nil "(eql ~a)"
          (text-representation (c2mop:eql-specializer-object eqs))))

;; The generic function and its specializers

(defview generic (method method)
  (lazy-html-view :title "Generic" :priority 2
    (html
     (:h4 (esc "Generic function"))
     (:div (object-ref (c2mop:method-generic-function method)))
     (:h4 (esc "Specializers"))
     (html-table (c2mop:method-specializers method)))))

;; Source code

(defview source (object method)
  (when-let ((code (source-code object)))
    (html-view :title "Source code" :priority 1
      (html (:pre (:code (esc code)))))))

;;
;; Thunks
;;

(defview source (object thunk)
  (source (html-inspector-views::fn object)))
