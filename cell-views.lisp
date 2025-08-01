;;;; Views on cells from package lwcells
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/interactive)

;;
;; The current value of the cell. It is shown in red if it requires
;; updating.
;;

(defview 👀value (cell lwcells:cell)
  (let* ((value (lwcells::cell-value cell))
         (css-class (if (and (lwcells::lazy-cell-p cell)
                             (not (lwcells::lazy-cell-clean cell)))
                        "inspector-error"
                        "")))
    (html-view :title "Value" :priority 1
      (html
        (:div :class "inspector-inspect"
              :id (inspect-id value)
              (:span :class css-class
               (html-representation value)))))))

;; For observer cells, the value is always nil
(defview 👀value (cell lwcells::observer-cell)
  nil)

;;
;; The function for updating the value of the cell (if any)
;;

(defview 👀function (cell lwcells:cell)
  (when-let (function (lwcells::cell-function cell))
    (html-view :title "Function" :priority 2
      (html
        (:div :class "inspector-inspect"
              :id (inspect-id function)
              (html-representation function))))))

;; For observer cells, the function is a named closure wrapping the
;; observer function.

(defview 👀function (cell lwcells::observer-cell)
  (when-let (function (lwcells::cell-observer-function cell))
    (html-view :title "Observer function" :priority 2
      (html
        (:div :class "inspector-inspect"
              :id (inspect-id function)
              (html-representation function))))))

;;
;; The cells on which the current cell depends
;;

(defview 👀ins (cell lwcells:cell)
  (when-let (ins (lwcells::cell-ins cell))
    (-> ins
        👀items
        (rename :title "Ins" :priority 5))))

;;
;; The cells that depend on the current cell
;;

(defview 👀outs (cell lwcells:cell)
  (when-let (outs (lwcells::cell-outs cell))
    (-> outs
        👀items
        (rename :title "Outs" :priority 6))))

;;
;; A somewhat cleaner text representation
;;

(defmethod text-representation ((cell lwcells:cell))
  (format nil "Cell with value: ~A" (lwcells::cell-value cell)))

(defmethod text-representation ((cell lwcells::observer-cell))
  "Observer cell")

;;
;; For lazy cells, a button to force evaluation
;;

(defmethod title-bar-action-buttons ((cell lwcells::lazy-cell))
  (unless (lwcells::lazy-cell-clean cell)
    (action-button "Evaluate"
                   (thunk (lwcells::evaluate cell)
                     t))))
