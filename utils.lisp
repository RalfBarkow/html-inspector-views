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
      (let ((head (some-> (car cons-tree))))
        (cond
          ((null (cdr cons-tree)) (object-ref head))
          (t (let* ((ul-classes (if root? "inspector-tree" "")))
               (if head
                   (html
                    (:details :open t
                              (:summary (object-ref head))
                              (:ul :class ul-classes
                                   (loop for item in (cdr cons-tree)
                                         do (html
                                              (:li (tree item nil)))))))
                   (html
                    (:ul :class ul-classes
                         (loop for item in (cdr cons-tree)
                               do (html
                                    (:li (tree item nil)))))))))))
      (object-ref cons-tree)))
