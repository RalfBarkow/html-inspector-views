;;;; Support code for writing views
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views)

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
    (markup (:span :class "inspector-inspect"
                   (raw html-for-object)))))

(defun action-id (thunk)
  (let ((html-id (symbol-name (gensym "action-"))))
    (push (cons html-id thunk) (accumulator-items *object-references*))
    html-id))

(defun action-button (label thunk)
  (let* ((html-id (action-id thunk)))
    (markup (:button :id html-id :class "inspector-action" label))))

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
       (raw ,html-sym))))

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
;; Reusable HTML snippets
;;

(defun html-table (items &key (columns nil) (display (list #'identity)))
  (macrolet ((rows ()
               `(map 'list
                     #'(lambda (item)
                         (markup
                          (:tr :id (object-id item)
                               :class "inspector-inspect"
                               (loop for fn in display
                                     collect (markup
                                              (:td (raw
                                                    (html-representation
                                                     (funcall fn item)))))))))
                     items)))
    (if columns
        (markup (:table :class "inspector-table"
                        (:tr (mapcar #'(lambda (label) (markup (:th label))) columns))
                        (rows)))
        (markup (:table :class "inspector-table"
                        (rows))))))
