;;;; Views for packages
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defmethod text-representation ((object package))
  (-> object package-name str:downcase))

;;
;; The package's symbols
;;

(defview external-symbols
  :documentation "Show the package's external symbols and their attributes")

(defmethod external-symbols ((object package))
  (let ((symbols (loop for s being each external-symbol of object collect s)))
    (when symbols
      (let ((view (package-symbol-view symbols)))
        (setf (title view) "External symbols")
        (setf (priority view) 1)
        view))))

(defview present-symbols
  :documentation "Show the package's present symbols and their attributes")

(defmethod present-symbols ((object package))
  (let ((symbols (loop for s being each present-symbol of object collect s)))
    (when symbols
      (let ((view (package-symbol-view symbols)))
        (setf (title view) "Present symbols")
        (setf (priority view) 2)
        view))))

(defun package-symbol-view (symbols)
  (let ((html-trs '())
        (references '())
        (sorted-symbols (sort symbols #'string<)))
    (dolist (s sorted-symbols)
      (let* ((symbol-id (gensym "inspect"))
             (value-id (gensym "inspect"))
             (function-id (gensym "inspect"))
             (plist-id (gensym "inspect"))
             (html-tr
               (str:concat
                "<tr>"
                (progn
                  (push (cons symbol-id s) references)
                  (markup:markup
                   (:td (:span :id symbol-id :class "view-button" (symbol-name s)))))
                (if (boundp s)
                    (progn
                      (push (cons value-id (symbol-value s)) references)
                      (markup:markup
                       (:td (:span :id value-id :class "view-button" "✓"))))
                    (markup:markup (:td "-")))
                (if (fboundp s)
                    (progn
                      (push (cons function-id (symbol-function s)) references)
                      (markup:markup
                       (:td (:span :id function-id :class "view-button" "✓"))))
                    (markup:markup (:td "-")))
                (if (symbol-plist s)
                    (progn
                      (push (cons plist-id (symbol-plist s)) references)
                      (markup:markup
                       (:td (:span :id plist-id :class "view-button" "✓"))))
                    (markup:markup (:td "-")))
                "</tr>")))
        (push html-tr html-trs)))
    (html-view (markup:markup
                (:table
                 (:tr (:th :style "text-align: left;"  "Symbol")
                      (:th :style "text-align: left;"  "Value")
                      (:th :style "text-align: left;"  "Function")
                      (:th :style "text-align: left;"  "Plist"))
                 (markup:raw (apply #'str:concat (nreverse html-trs)))))
               references)))

;;
;; The package's use-list
;;

(defview use-list
  :documentation "Show the packages used by this one")

(defmethod use-list ((object package))
  (when-let ((view (-> object
                       package-use-list
                       (sort #'string< :key #'package-name)
                       items)))
    (setf (title view) "Use list")
    (setf (priority view) 5)
    view))
