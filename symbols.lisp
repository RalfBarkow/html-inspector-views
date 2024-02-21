;;;; Views for symbols
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defun symbol-package-qualified-name (symbol)
  (let* ((package (symbol-package symbol))
         (type (nth-value 1 (find-symbol (symbol-name symbol) package))))
    (case type
      (:external (format nil "~a:~a" (package-name package) symbol))
      (:internal (format nil "~a::~a" (package-name package) symbol))
      (otherwise (symbol-name symbol)))))
