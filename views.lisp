;;;; Commonly used configurable views
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

(defun list-view (items-or-thunk &key title priority (display #'identity))
  (lazy-html-view :title title :priority priority
    (let ((items (eval-thunk items-or-thunk)))
      (markup
       (:small :class "inspector-index"
               (format nil "~a items" (length items)))
       (:table :class "inspector-table"
               (map 'list
                    #'(lambda (item)
                        (markup
                         (:tr :id (object-id item)
                              :class "inspector-inspect"
                              (:td (raw
                                    (html-representation
                                     (funcall display item)))))))
                    items))))))

(defun enumerated-list-view (items-or-thunk &key title priority (display #'identity))
  (lazy-html-view :title title :priority priority
    (let ((items (coerce (eval-thunk items-or-thunk) 'vector)))
      (markup
       (:small :class "inspector-index"
               (format nil "~a items" (length items)))
       (:table :class "inspector-table"
              (loop for i from 0
                    and item across items
                    collect (markup
                             (:tr :id (object-id item)
                                  :class "inspector-inspect"
                                  (:td (:small :class "inspector-index"
                                               (princ-to-string i)))
                                  (:td (raw (html-representation
                                             (funcall display item))))))))))))

(defun multi-column-list-view (items-or-thunk &key title priority columns display)
  (lazy-html-view :title title :priority priority
    (let ((items (eval-thunk items-or-thunk)))
      (markup
       (:small :class "inspector-index"
               (format nil "~a items" (length items)))
       (:table :class "inspector-table"
               (:tr (loop for label in columns
                          collect (markup (:th label))))
               (map 'list
                    #'(lambda (item)
                        (markup
                         (:tr :id (object-id item)
                              :class "inspector-inspect"
                              (loop for fn in display
                                    collect (markup
                                             (:td (raw
                                                   (html-representation 
                                                    (funcall fn item)))))))))
                    items))))))

(defun key-value-table-view (kv-pairs-or-thunk
                             &key title priority (display #'identity))
  (lazy-html-view :title title :priority priority
   (markup
    (:table :class "inspector-table"
            (loop for (key . value) in (eval-thunk kv-pairs-or-thunk)
                  collect (markup
                           (:tr (:td key)
                                (:td (raw (object-ref (funcall display value)))))))))))
