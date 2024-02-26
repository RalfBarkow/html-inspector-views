;;;; Utility functions for view functions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Simple tables
;;
(defun key-value-table (kv-pairs)
  (let ((html-trs '())
        (references '()))
    (dolist (kv kv-pairs)
      (let ((html-id (symbol-name (gensym "inspect"))))
        (push (markup:markup
               (:tr (:td (car kv))
                    (:td (:span :id html-id :class "view-button"
                                (markup:raw (html-representation (cdr kv)))))))
              html-trs)
        (push (cons html-id (cdr kv))
              references)))
    (values (apply #'str:concat (nreverse html-trs)) references)))

(defun index-value-table (items)
  (declaim (type (vector) items))
  (let ((html-trs '())
        (references '()))
    (loop for i from 0 and item across items do
      (let ((html-id (symbol-name (gensym "inspect"))))
        (push (markup:markup
               (:tr (:td (:small :class "light" (princ-to-string i)))
                    (:td (:span :id html-id :class "view-button"
                                (markup:raw (html-representation item))))))
              html-trs)
        (push (cons html-id item)
              references)))
    (values (apply #'str:concat (nreverse html-trs)) references)))

