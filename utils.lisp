;;;; Utility functions for view functions
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Trees
;;

(defun tree-view (cons-tree-or-thunk)
  (lazy-html-view (tree (eval-thunk cons-tree-or-thunk) t)))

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
