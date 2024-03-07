;;;; Views for packages
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defmethod text-representation ((object package))
  (-> object package-name str:downcase))

;;
;; The package's symbols
;;

(defview symbols
  :documentation "Show the package's present symbols")

(defmethod symbols ((object package))
  (let ((symbols (loop for s being each present-symbol of object collect s)))
    (when symbols
      (let ((view (package-symbol-view symbols)))
        (setf (title view) "Symbols")
        (setf (priority view) 1)
        view))))

(defview external-symbols
  :documentation "Show the package's external symbols")

(defmethod external-symbols ((object package))
  (let ((symbols (loop for s being each external-symbol of object collect s)))
    (when symbols
      (let ((view (package-symbol-view symbols)))
        (setf (title view) "External symbols")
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
             (class-id (gensym "inspect"))
             (plist-id (gensym "inspect"))
             (html-tr
               (str:concat
                "<tr>"
                (progn
                  (push (cons symbol-id s) references)
                  (markup:markup
                   (:td (:span :id symbol-id :class "inspector-clickable" (symbol-name s)))))
                (if (boundp s)
                    (let ((value (symbol-value s)))
                      (push (cons value-id value) references)
                      (markup:markup
                       (:td (:span :id value-id :class "inspector-clickable"
                                   (str:downcase (class-name (class-of value)))))))
                    (markup:markup (:td "-")))
                (if (fboundp s)
                    (progn
                      (push (cons function-id (symbol-function s)) references)
                      (markup:markup
                       (:td (:span :id function-id :class "inspector-clickable"
                                   (if (macro-function s) "macro" "fun")))))
                    (markup:markup (:td "-")))
                (if-let (class (find-class s nil))
                    (progn
                      (push (cons class-id class) references)
                      (markup:markup
                       (:td (:span :id class-id :class "inspector-clickable"
                                   (str:downcase (class-name (class-of class)))))))
                    (markup:markup (:td "-")))
                (if (symbol-plist s)
                    (progn
                      (push (cons plist-id (symbol-plist s)) references)
                      (markup:markup
                       (:td (:span :id plist-id :class "inspector-clickable" "✓"))))
                    (markup:markup (:td "-")))
                "</tr>")))
        (push html-tr html-trs)))
    (html-view (markup:markup
                (:table
                 (:tr (:th :style "text-align: left;"  "Symbol")
                      (:th :style "text-align: left;"  "Value")
                      (:th :style "text-align: left;"  "Function")
                      (:th :style "text-align: left;"  "Class")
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
