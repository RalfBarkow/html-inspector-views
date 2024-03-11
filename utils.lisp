;;;; Utility functions for view functions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Accumulator for object references
;;

(defclass accumulator ()
  ((items :accessor accumulator-items :initarg :items)))

(defun make-accumulator ()
  (make-instance 'accumulator :items '()))

;;
;; Clickable element with an object reference
;;

(defun clickable-element (object references &key (show nil show?))
  (let ((html-id (symbol-name (gensym "inspect"))))
    (push (cons html-id object) (accumulator-items references))
    (markup:markup (:span :class "inspector-clickable"
                          (markup:raw (html-representation (if show?
                                                               show
                                                               object)
                                                           html-id))))))

;;
;; Simple tables
;;

(defun key-value-table (kv-pairs)
  (let* ((references (make-accumulator))
         (html-trs
           (loop for (key . value) in kv-pairs
                 collect (markup:markup
                          (:tr (:td key)
                               (:td (markup:raw (clickable-element value references))))))))
    (values (markup:markup (:table :class "inspector-table"
                                   (markup:raw (apply #'str:concat html-trs))))
            (accumulator-items references))))

(defun index-value-table (items)
  (declaim (type (vector) items))
  (let* ((references (make-accumulator))
         (html-trs
           (loop for i from 0
                 and item across items
                 collect (markup:markup
                          (:tr (:td (:small :class "inspector-index" (princ-to-string i)))
                               (:td (markup:raw (clickable-element item references))))))))
    (values (markup:markup (:table :class "inspector-table"
                                   (markup:raw (apply #'str:concat html-trs))))
            (accumulator-items references))))

;;
;; Trees
;;

(defun tree (cons-tree)
  (let* ((a (make-accumulator))
         (html (tree* cons-tree a t)))
    (values html (accumulator-items a))))

(defun tree* (cons-tree references root?)
  (if (consp cons-tree)
      (let ((head (some-> (car cons-tree) (clickable-element references))))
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
      (clickable-element cons-tree references)))
