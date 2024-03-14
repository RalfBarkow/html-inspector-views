;;;; Views for hash tables
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Text representation
;;

(defmethod text-representation ((ht hash-table))
  (format nil "hash-table :count ~a :test ~a"
          (hash-table-count ht)
          (hash-table-test ht)))

;;
;; Items (key-value pairs)
;;

(defview items (ht hash-table)
  (unless (zerop (hash-table-count ht))
    (lazy-html-view #'(lambda ()
                        (-> ht hash-table-as-html-table))
                    :title "Items"
                    :priority 1)))

(defun hash-table-as-html-table (ht)
  (let* ((references (make-accumulator))
         (html-trs
           (loop for key being the hash-keys in ht
                 using (hash-value value)
                 collect (markup:markup
                          (:tr (:td (markup:raw (clickable-element key references)))
                               (:td (markup:raw (clickable-element value references))))))))
    (values (markup:markup (:table :class "inspector-table"
                                   (markup:raw (apply #'str:concat html-trs))))
            (accumulator-items references))))


;;
;; Description (count, equality test)
;;

(defview description (ht hash-table)
  (lazy-html-view #'(lambda ()
                      (key-value-table
                       `(("Count" . ,(hash-table-count ht))
                         ("Size" . ,(hash-table-size ht))
                         ("Test" . ,(hash-table-test ht))
                         ("Rehash size" . ,(hash-table-rehash-size ht))
                         ("Rehash threshold" . ,(hash-table-rehash-threshold ht)))))
                  :title "Description"
                  :priority 2))
