;;;; Interactive inspector views
;;
;;;; Copyright (c) 2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/reactive)

;;
;; HTML ID of types "input" and "change" have a cell argument.
;;

(defun input-id (cell &key (event :change))
  (ccase event
    (:change (html-id "change-" cell))
    (:input (html-id "input-" cell))))

;;
;; Input fields
;;

(defun input (&key (label nil) (initial-value "") (size "20")
                (type :text) (min nil) (max nil) (step nil)
                (event :change))
  (assert (member type
                  '(:text :search :number :range :email :password
                    :date :datetime-local :color)
                  :test #'eq))
  (when (or min max step)
    (assert (eq type :range)))
  (let* ((cell (lwcells:cell initial-value))
         (input-html-id (input-id cell :event event)))
    (when label
      (html
        (:label :for input-html-id (esc label))))
    (if (eq type :range)
        (html
          (:input :type (symbol-name type)
                  :id input-html-id
                  :size size
                  :value initial-value
                  :min (or min "0")
                  :max (or max "100")
                  :step (or step "1")))
        (html
          (:input :type (symbol-name type)
                  :id input-html-id
                  :size size
                  :value initial-value)))
    cell))

;;
;; Selection from menu
;;

(defun select (choices &key (label nil) (event :change))
  (let* ((first-choice (elt choices 0))
         (initial-value (if (consp first-choice) (cdr first-choice) first-choice))
         (cell (lwcells:cell initial-value))
         (html-id (input-id cell :event event)))
    (when label
      (html
        (:label :for html-id (esc label))))
    (html
      (:select :id html-id
        (loop for c across (coerce choices 'vector)
              do (if (consp c)
                     (html
                       (:option :value (cdr c) (esc (car c))))
                     (html
                       (:option (esc c)))))))
    cell))

;;
;; Checkboxes
;;

(defun checkboxes (choices &key (label nil) (checked nil) (event :change))
  (let* ((choices (coerce choices 'list))
         (values (loop for c in choices
                       collect (if (consp c) (cdr c) c)))
         (labels (loop for c in choices
                       collect (if (consp c) (car c) c)))
         (checked (loop for v in values
                        collect (and (member v checked :test #'string=)
                                     t)))
         (cells (loop for c in checked
                      collect (let ((local-c c)) (lwcells:cell local-c)))))
    (html
      (:fieldset
       (when label
         (html
           (:legend (esc label))))
       (loop for v in values
             for l in labels
             for c in cells
             for ch in checked
             do (let ((html-id (input-id c :event event)))
                  (html
                    (:div
                     (:input :type "checkbox"
                             :id html-id
                             :value v
                             :checked ch)
                     (:label :for html-id (esc l))))))))
    (lwcells:cell (loop for c in cells
                        for v in values
                        when (lwcells:cell-ref c)
                          collect v))))

;;
;; Radio buttons
;;

(defun radio-buttons (choices &key (label nil) (event :change))
  (let* ((choices (coerce choices 'list))
         (values (loop for c in choices
                       collect (if (consp c) (cdr c) c)))
         (labels (loop for c in choices
                       collect (if (consp c) (car c) c)))
         (cells (loop for v in values
                      collect (lwcells:cell nil)))
         (name (symbol-name (gensym)))
         (output-cell (lwcells:cell nil)))
    (html
      (:fieldset
       (when label
         (html
           (:legend (esc label))))
       (loop for v in values
             for l in labels
             for c in cells
             do (progn
                  (lwcells:add-observer c #'(lambda (c)
                                              (setf (lwcells:cell-ref output-cell)
                                                    (lwcells:cell-ref c))))
                  (let ((html-id (input-id c :event event)))
                    (html
                      (:div
                       (:input :type "radio"
                               :id html-id
                               :name name
                               :value v)
                       (:label :for html-id (esc l)))))))))
    output-cell))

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
    (let ((text-input-cell (input :label "Input: " :initial-value "1")))
      (html
        (subview (list text-input-cell)
          (html-view
           (html
             (esc "The input value is: "))
           (html-representation (lwcells:cell-ref text-input-cell))))))
    (html (:hr))
    (let ((selection-cell (select '("x" "y" "z") :label "Select: ")))
      (html
        (subview (list selection-cell)
          (html-view
           (html
             (esc "The selected entry is: "))
           (html-representation (lwcells:cell-ref selection-cell))))))
    (html (:hr))
    (let ((checkbox-cell (checkboxes '("x" "y" "z") :label "Check: ")))
      (html
        (subview (list checkbox-cell)
          (html-view
           (html
             (esc "The checked items are: "))
           (html-representation (lwcells:cell-ref checkbox-cell))))))))
