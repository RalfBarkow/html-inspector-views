;;;; View showing the source code of a function
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Function name as text representation
;;

(defmethod text-representation ((object function))
  (if-let ((name (function-name object)))
    (let ((*package* (find-package 'common-lisp)))
      (-> name prin1-to-string str:downcase))
    (call-next-method)))

;;
;; Source code view
;;

(defview 👀source (object function)
  (source-view object))

(defun source-view (object)
  (multiple-value-bind (source before after)
      (source-code object)
    (when source
      (lazy-html-view :title "Source code" :priority 1
        (include-lisp-highlight-assets)
        (html
          (:div :style "padding: 0px 2px;"
           (lisp-snippet before))
          (:div :style "border: 3px solid #ccc; padding: 0px 1px;"
           (lisp-snippet source))
          (:div :style "padding: 0px 1px;"
           (lisp-snippet after)))))))

(defun source-code (object)
  (multiple-value-bind (pathname offset)
      (source-code-location object)
    (when (and pathname offset)
      (with-open-file (input pathname
                             :direction :input
                             :if-does-not-exist nil)
        (when input
          (let* ((before (make-string (- offset 1)))
                 (_ (read-sequence before input))
                 (source (princ-to-string (read input)))
                 (after (with-output-to-string (s)
                          (loop for char = (read-char input nil)
                                while char
                                do (write-char char s)))))
            (declare (ignore _))
            (values source before after)))))))

;; Methods of a generic function

(defview 👀methods (fn generic-function)
  (list-view (c2mop:generic-function-methods fn)
             :title "Methods"
             :priority 3))

;;
;; Callers
;;

(defview 👀callers (fn function)
  (when-let (callers (find-callers fn))
    (-> callers
        (sort #'string< :key #'text-representation)
        (list-view :title "Callers"
                   :priority 4
                   :display #'text-representation))))

;;
;; Methods
;;

(defmethod text-representation ((method method))
  (let ((*package* (find-package 'common-lisp)))
    (method-text-representation method)))

(defun method-text-representation (method)
  (format nil "~a ~{~a ~} ~a"
          (method-fn-name method)
          (->> method
               method-qualifiers
               (mapcar #'(lambda (s)
                           (->> s symbol-name str:downcase (str:concat ":")))))
          (->> method
               c2mop:method-specializers
               (mapcar #'text-representation))))

(defun method-fn-name (method)
  (-> method
      c2mop:method-generic-function
      function-name
      prin1-to-string
      str:downcase))

(defmethod text-representation ((eqs c2mop:eql-specializer))
  (format nil "(eql ~a)"
          (text-representation (c2mop:eql-specializer-object eqs))))

;; The generic function and its specializers

(defview 👀generic (method method)
  (lazy-html-view :title "Generic" :priority 2
    (html
     (:h4 (esc "Generic function"))
     (:div (object-ref (c2mop:method-generic-function method)))
     (when-let (qs (method-qualifiers method))
       (html
         (:h4 (esc "Qualifiers"))
         (html-table qs :display (list #'(lambda (s)
                                           (->> s
                                                symbol-name
                                                str:downcase
                                                (str:concat ":")))))))
     (:h4 (esc "Specializers"))
     (html-table (c2mop:method-specializers method)))))

;; Source code

(defview 👀source (object method)
  (source-view object))

;;
;; Thunks
;;

(defview 👀source (object thunk)
  (👀source (html-inspector-views::fn object)))
