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

;;
;; Trees
;;

(defclass accumulator ()
  ((items :accessor accumulator-items :initarg :items)))

(defun make-accumulator ()
  (make-instance 'accumulator :items '()))

(defun tree (cons-tree)
  (let* ((a (make-accumulator))
         (html (tree* cons-tree a t)))
    (values html (accumulator-items a))))

(defun tree* (cons-tree references root?)
  (if (consp cons-tree)
      (let ((head (some-> (car cons-tree) (view-button references))))
        (cond
          ((null (cdr cons-tree)) head)
          (t (let* ((ul-classes (if root? "inspector-tree" ""))
                    (subtree (loop for item in (cdr cons-tree)
                                   collect (markup:markup
                                            (:li (markup:raw (tree* item references nil)))))))
               (if head
                   (markup:markup (:details :open nil
                                            (:summary (markup:raw head))
                                            (:ul :class ul-classes
                                                 (markup:raw (apply #'str:concat subtree)))))
                   (markup:markup (:ul :class ul-classes
                                       (markup:raw (apply #'str:concat subtree)))))))))
      (view-button cons-tree references)))

(defun view-button (object references)
  (let ((html-id (symbol-name (gensym "inspect"))))
    (push (cons html-id object) (accumulator-items references))
    (markup:markup (:span :class "view-button"
                          (markup:raw (html-representation object html-id))))))
