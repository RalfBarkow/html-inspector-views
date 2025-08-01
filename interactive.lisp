;;;; Interactive inspector views
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/interactive)

;;
;; Auto-updating subviews
;;
;; A subview has a list of cells as dependencies. Whenever one of these
;; cells changes, the subview is re-generated and the new version replaces
;; the old one. This is done by the inspector.
;;

(defclass subview ()
  ((thunk :reader subview-thunk :initarg :thunk)
   (dependencies :reader subview-dependencies :initarg :dependencies)))

(defmacro subview (cells &body body)
  (let ((cells-symbol (gensym))
        (dependencies-symbol (gensym))
        (html-id-symbol (gensym))
        (snippet-symbol (gensym)))
    `(let* ((,cells-symbol ,cells)
            (,dependencies-symbol (if (consp ,cells-symbol)
                                      ,cells-symbol
                                      (list ,cells-symbol)))
            (,snippet-symbol (make-instance 'subview
                                               :thunk (thunk ,@body)
                                               :dependencies ,dependencies-symbol))
            (,html-id-symbol (symbol-name (gensym "subview-"))))
       (html
         (:div :id ,html-id-symbol))
       (push (cons ,html-id-symbol ,snippet-symbol)
             (accumulator-references *view-accumulator*)))))

;;
;; A test view
;;

(defclass view-test () ())

(defview 👀test (test view-test)
  (html-view :title "Test" :priority 1
    (let* ((cell (lwcells:cell "1"))
           (input-html-id (input-id cell)))
      ;; (lwcells:add-observer cell #'render-cell-value)
      (html
        (:div
         (:label :for input-html-id (esc "Input: "))
         (:input :type "text" :id input-html-id) :value (lwcells:cell-ref cell))
        (subview (list cell)
         (html-view
          (html-representation (lwcells:cell-ref cell))))
        (:div :class "inspector-inspect"
              :id (inspect-id cell)
              (html-representation cell))))))
