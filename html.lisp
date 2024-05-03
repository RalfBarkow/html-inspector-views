;;;; Generation of HTML with object references
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views/test
  (:use :cl)
  (:import-from  :html-inspector-views
   :text-representation :thunk)
  (:import-from :alexandria
   :if-let :when-let :compose)
  (:import-from :arrows
   :-> :-<> :->> :-<>> :some-> :some->>)
  (:import-from :cl-who :esc :fmt :htm :str))

(in-package #:html-inspector-views/test)

;;
;; HTML streams with an associated map from HTML ids to objects
;;

(defclass reference-accumulator ()
  ((items :accessor accumulator-items :initarg :items)))

(defun make-reference-accumulator ()
  (make-instance 'reference-accumulator :items '()))

(defvar *html-stream*)
(defvar *object-references*)

(defmacro html (&body body)
  `(cl-who:with-html-output (*html-stream*)
    ,@body))

(defmacro html-and-references (&body body)
  (let ((html-mode-sym (gensym))
        (html-sym (gensym)))
    `(let ((*object-references* (make-reference-accumulator))
           (,html-mode-sym (cl-who:html-mode)))
       (setf (cl-who:html-mode) :html5)
       (let ((,html-sym (with-output-to-string (*html-stream*)
                          (html ,@body))))
         (setf (cl-who:html-mode) ,html-mode-sym)
         (values ,html-sym
                 (accumulator-items *object-references*))))))

;;
;; The HTML representation of an object defaults to its text representation
;;

(defgeneric html-representation (object &optional id)
  (:documentation "Generate an HTML string representing the object. The default
is a <span> containing the object's text-representation. If id is given, it
becomes the HTML element's id.")
  (:method ((object t) &optional id)
    (let ((text (text-representation object)))
      (if id 
          (html (:span :id id (esc text)))
          (html (:span (esc text)))))))

;;
;; Generate object references and embedding HTML
;;

(defun html-id (prefix object)
  (let ((html-id (symbol-name (gensym prefix))))
    (push (cons html-id object) (accumulator-items *object-references*))
    html-id))

(defun inspect-id (object)
  (html-id "inspect-" object))

(defun action-id (thunk)
  (html-id "action-" thunk))

(defun object-ref (object &key (display nil display?))
  (let ((html-id (inspect-id object)))
    (html
      (:span :class "inspector-inspect"
             (html-representation
              (if display? (funcall display object) object)
              html-id)))))

(defun action-button (label thunk)
  (html
    (:button :id (action-id thunk)
             :class "inspector-action"
             (esc label))))

