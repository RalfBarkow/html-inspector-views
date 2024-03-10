;;;; Views for numbers
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defun integer-representations (n)
  (list (cons "Decimal" (princ-to-string n))
        (cons "Hex" (format nil "#x~x" n))
        (cons "Octal" (format nil "#o~o" n))
        (cons "Binary" (format nil "#b~b" n))))

(defview representations (object integer)
  (lazy-html-view #'(lambda ()
                      (-> object integer-representations key-value-table))
                  :title "Representations"
                  :priority 1))

(defun rational-representations (n)
  (list (cons "Fraction" (princ-to-string n))
        (cons "Float" (format nil "~10$" 2/3))))

(defview representations (object rational)
  (lazy-html-view #'(lambda ()
                      (-> object rational-representations key-value-table))
                  :title "Representations"
                  :priority 1))


