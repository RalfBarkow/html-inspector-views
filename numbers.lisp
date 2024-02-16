;;;; Views for numbers
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defview representations
  :documentation "Show different representations of an integer")

(defun integer-representations (n)
  (list (cons "Decimal" (princ-to-string n))
        (cons "Hex" (format nil "#x~x" n))
        (cons "Octal" (format nil "#o~o" n))
        (cons "Binary" (format nil "#b~b" n))))

(defmethod representations ((object integer))
  (multiple-value-bind (html-tree references)
      (-> object integer-representations key-value-table)
    (let* ((spinneret:*html-style* :tree)
           (*print-pretty* nil)
           (html (with-output-to-string (spinneret:*html*)
                   (spinneret:interpret-html-tree `(:table ,@html-tree)))))
      (make-instance 'html-view
                     :title "Representations"
                     :priority 1
                     :references references
                     :html html))))

(defun rational-representations (n)
  (list (cons "Fraction" (princ-to-string n))
        (cons "Float" (format nil "~10$" 2/3))))

(defmethod representations ((object rational))
  (multiple-value-bind (html-tree references)
      (-> object rational-representations key-value-table)
    (let* ((spinneret:*html-style* :tree)
           (*print-pretty* nil)
           (html (with-output-to-string (spinneret:*html*)
                   (spinneret:interpret-html-tree `(:table ,@html-tree)))))
      (make-instance 'html-view
                     :title "Representations"
                     :priority 1
                     :references references
                     :html html))))

