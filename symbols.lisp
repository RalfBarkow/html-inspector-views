;;;; Views for symbols
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defun symbol-package-qualified-name (symbol)
  (let* ((package (symbol-package symbol))
         (type (nth-value 1 (find-symbol (symbol-name symbol) package))))
    (case type
      (:external (format nil "~a:~a" (package-name package) symbol))
      (:internal (format nil "~a::~a" (package-name package) symbol))
      (otherwise (symbol-name symbol)))))

(defun symbol-components (s)
  (list (cons "Name" (symbol-name s))
        (cons "Package" (symbol-package s))
        (cons "Value" (handler-case (symbol-value s) (unbound-variable (c) c)))
        (cons "Function" (handler-case (symbol-function s) (undefined-function (c) c)))
        (cons "Plist" (symbol-plist s))))

(defmethod components ((object symbol))
  (multiple-value-bind (html-trs references)
      (-> object symbol-components key-value-table)
    (unless (str:empty? html-trs)
      (html-view (markup:markup (:table (markup:raw html-trs)))
                 references
                 :title "Components"
                 :priority 1))))
