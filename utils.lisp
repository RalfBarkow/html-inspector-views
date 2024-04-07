;;;; Utility functions for view functions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Simple tables
;;

(defmacro thunk (&rest body)
  `#'(lambda () ,@body))

(defun key-value-table-view (kv-pairs-thunk)
  (lazy-html-view
   (markup:markup
    (:table :class "inspector-table"
            (loop for (key . value) in (funcall kv-pairs-thunk)
                  collect (markup:markup
                           (:tr (:td key)
                                (:td (markup:raw (object-ref value))))))))))

(defun index-value-table-view (items-thunk)
  (lazy-html-view
   (let ((items (funcall items-thunk)))
     (markup:markup
      (:small :class "inspector-index"
              (format nil "~a items" (length items)))
      (:table :class "inspector-table"
              (loop for i from 0
                    and item across items
                    collect (markup:markup
                             (:tr (:td (:small :class "inspector-index"
                                               (princ-to-string i)))
                                  (:td (markup:raw (object-ref item)))))))))))

;;
;; Trees
;;

(defun tree-view (cons-tree-thunk)
  (lazy-html-view (tree (funcall cons-tree-thunk) t)))

(defun tree (cons-tree root?)
  (if (consp cons-tree)
      (let ((head (some-> (car cons-tree) object-ref)))
        (cond
          ((null (cdr cons-tree)) head)
          (t (let* ((ul-classes (if root? "inspector-tree" ""))
                    (subtree (loop for item in (cdr cons-tree)
                                   collect (markup:markup
                                            (:li (markup:raw (tree item nil)))))))
               (if head
                   (markup:markup
                    (:details :open nil
                              (:summary (markup:raw head))
                              (:ul :class ul-classes
                                   (markup:raw (apply #'str:concat subtree)))))
                   (markup:markup
                    (:ul :class ul-classes
                         (markup:raw (apply #'str:concat subtree)))))))))
      (object-ref cons-tree)))
