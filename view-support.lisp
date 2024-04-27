;;;; Support code for writing views
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

;;
;; Lazy views require a lot of thunks.
;;

(defmacro thunk (&rest body)
  `#'(lambda () ,@body))

;;
;; A view consists of two parts: HTML code and a map from HTML ids to
;; Lisp objects. Both need to be constructed in parallel. The following
;; support code hides the generation of the object map. The HTML-generating
;; code can use '(object-id object)' to register the object and retrieve
;; its HTML id, or '(object-ref object)' to retrieve a complete span
;; element with a reference to the object.
;;

(defclass accumulator ()
  ((items :accessor accumulator-items :initarg :items)))

(defun make-accumulator ()
  (make-instance 'accumulator :items '()))

(defvar *object-references*)

(defun object-id (object)
  (let ((html-id (symbol-name (gensym "inspect-"))))
    (push (cons html-id object) (accumulator-items *object-references*))
    html-id))

(defun object-ref (object &key (display nil display?))
  (let* ((html-id (object-id object))
         (html-for-object (html-representation
                           (if display?
                               (funcall display object)
                               object)
                           html-id)))
    (markup:markup (:span :class "inspector-inspect"
                          (markup:raw html-for-object)))))

(defun action-id (thunk)
  (let ((html-id (symbol-name (gensym "action-"))))
    (push (cons html-id thunk) (accumulator-items *object-references*))
    html-id))

(defun action-button (label thunk)
  (let* ((html-id (action-id thunk)))
    (markup:markup (:button :id html-id :class "inspector-action" label))))

(defmacro html-and-references (&rest body)
  `(let ((*object-references* (make-accumulator)))
     (values ,@body
             (accumulator-items *object-references*))))

(defmacro insert-html-and-references (&rest body)
  (let ((html-sym (gensym))
        (ref-sym (gensym)))
    `(multiple-value-bind (,html-sym ,ref-sym)
         ,@body
       (setf (accumulator-items *object-references*)
             (concatenate 'list (accumulator-items *object-references*) ,ref-sym))
       (markup:raw ,html-sym))))

(eval-when (:compile-toplevel :load-toplevel :execute)
    (defun kwargs-then-body (body)
      (let ((kwargs))
        (loop while (and (member (car body) '(:title :priority)) (cadr body))
              do (let* ((keyword (pop body))
                        (value (pop body)))
                   (push value kwargs)
                   (push keyword kwargs)))
        (values kwargs body))))

(defmacro html-view (&rest args-and-body)
  (multiple-value-bind (kwargs body)
      (kwargs-then-body args-and-body)
    `(multiple-value-bind (html refs)
         (html-and-references ,@body)
       (make-html-view html refs ,@kwargs))))

(defmacro lazy-html-view (&rest args-and-body)
  (multiple-value-bind (kwargs body)
      (kwargs-then-body args-and-body)
    `(make-lazy-html-view (thunk (html-and-references ,@body))
                          ,@kwargs)))

;;
;; Configurable standard views
;;

(defun list-view (items-thunk &key title priority (display #'identity))
  (lazy-html-view :title title :priority priority
    (let ((items (funcall items-thunk)))
      (markup:markup
       (:small :class "inspector-index"
               (format nil "~a items" (length items)))
       (:table :class "inspector-table"
               (map 'list
                    #'(lambda (item)
                        (markup:markup
                         (:tr :id (object-id item)
                              :class "inspector-inspect"
                              (:td (markup:raw
                                    (html-representation
                                     (funcall display item)))))))
                    items))))))

(defun enumerated-list-view (items-thunk &key title priority (display #'identity))
  (lazy-html-view :title title :priority priority
    (let ((items (coerce (funcall items-thunk) 'vector)))
      (markup:markup
       (:small :class "inspector-index"
               (format nil "~a items" (length items)))
       (:table :class "inspector-table"
              (loop for i from 0
                    and item across items
                    collect (markup:markup
                             (:tr :id (object-id item)
                                  :class "inspector-inspect"
                                  (:td (:small :class "inspector-index"
                                               (princ-to-string i)))
                                  (:td (markup:raw (html-representation
                                                    (funcall display item))))))))))))

(defun multi-column-list-view (items-thunk &key title priority columns display)
  (lazy-html-view :title title :priority priority
    (let ((items (funcall items-thunk)))
      (markup:markup
       (:small :class "inspector-index"
               (format nil "~a items" (length items)))
       (:table :class "inspector-table"
               (:tr (loop for label in columns
                          collect (markup:markup (:th label))))
               (map 'list
                    #'(lambda (item)
                        (markup:markup
                         (:tr :id (object-id item)
                              :class "inspector-inspect"
                              (loop for fn in display
                                    collect (markup:markup
                                             (:td (markup:raw
                                                   (html-representation 
                                                    (funcall fn item)))))))))
                    items))))))

(defun key-value-table-view (kv-pairs-thunk
                             &key title priority (display #'identity))
  (lazy-html-view :title title :priority priority
   (markup:markup
    (:table :class "inspector-table"
            (loop for (key . value) in (funcall kv-pairs-thunk)
                  collect (markup:markup
                           (:tr (:td key)
                                (:td (markup:raw (object-ref
                                                  (funcall display value)))))))))))
