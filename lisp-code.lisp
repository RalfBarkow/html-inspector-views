;;;; Views for Lisp source code
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Eclector interface
;;
;; The concrete-syntax-tree variant of Eclector does most of what we need.
;;
;; We extend the client with a slot that stores the current package,
;; which is updated with every "in-package" form found at the top level.
;; This is a decent heuristic for assigning packages to symbols, but
;; it is not perfect. Lisp code can change *package* in many ways that are
;; not detectable by static code analysis.
;;

(defclass client (eclector.concrete-syntax-tree::cst-client)
  ((current-package :initform (find-package "CL-USER") :accessor current-package)))

(defmethod eclector.reader:state-value ((client client) (aspect (eql '*package*)))
  (current-package client))

(defmethod eclector.parse-result:make-expression-result
    ((client client) expression children source)
  (when (and (consp expression)
             (consp (cdr expression))
             (null (cddr expression))
             (eq (car expression) 'cl:in-package))
    (let ((package-name (cadr expression)))
      (setf (current-package client) (find-package package-name))))
  (call-next-method))

;; The standard client interns symbols as it encounters them. This is undesirable
;; in general because a code view shouldn't modify packages. But it also fails
;; for packages that are locked. We thus replace the symbol generation code
;; in such a way that non-existing symbols are replaced by a symbol-proxy
;; object that stores symbol name and package name.

(defclass symbol-proxy ()
  ((name :initarg :name)
   (package-name :initarg :package-name)))

(defmethod eclector.reader:interpret-symbol
    ((client client) input-stream (package-indicator t) symbol-name internp)
  (let* ((package (case package-indicator
                    (:current (current-package client))
                    (:keyword (find-package "KEYWORD"))
                    (t        (find-package package-indicator)))))
    (multiple-value-bind (symbol status)
        (find-symbol symbol-name package)
      (if status
          symbol
          (make-instance 'symbol-proxy
                         :name symbol-name
                         :package-name (package-name package))))))

;; A nil value for package-indicator stands for uninterned symbols.

(defmethod eclector.reader:interpret-symbol
    ((client client) input-stream (package-indicator null) symbol-name internp)
  (declare (ignore client input-stream internp))
  (make-symbol symbol-name))

;; A view on concrete syntax trees for use in development.

(defview 👀items (cst cst:cons-cst)
  (-> (loop for item = cst then (cst:rest item)
            while (cst:consp item)
            collect (cst:first item))
    (multi-column-list-view :title "Items" :priority 1
                            :columns '("Source" "Raw")
                            :display (list #'cst:source #'cst:raw))))

;;
;; Class holding the source code and the concrete syntax tree
;;

(defclass lisp-code ()
  ((source :reader source :initarg :source)
   (concrete-syntax-tree :reader concrete-syntax-tree :initform nil)))

(defgeneric parse-lisp-code (input))

(defmethod parse-lisp-code ((input pathname))
  (parse-lisp-code (alexandria:read-file-into-string input)))

(defmethod parse-lisp-code ((input string))
  (let* ((client (make-instance 'client))
         (code (make-instance 'lisp-code
                              :source input))
         (eclector.reader:*client* client))
    (with-input-from-string (input (source code))
      (setf (slot-value code 'concrete-syntax-tree)
            (loop for top-level-form = (restart-case (eclector.parse-result:read
                                                      client input nil '#1=#.(make-symbol "EOF"))
                                         (continue ()
                                           :report "Skip the top-level form"
                                           nil))
                  until (eq top-level-form '#1#)
                  collect top-level-form))
      code)))

(defview 👀source (code lisp-code)
  (-> code
    source
    (lisp-code-view :title "Source" :priority 1)))

(defview 👀read (code lisp-code)
  (-> code
    concrete-syntax-tree
    👀items
    (rename :title "CST" :priority 3)))

(defview 👀render (code lisp-code)
  (lazy-html-view :title "Rendered" :priority 5
    (render-as-html code)))

;;
;; Render code as HTML with syntax highlighting and embedded links
;;

(defun render-as-html (code &optional highlight-offset)
  (with-slots (source concrete-syntax-tree) code
    (html
      (:pre
       (:code
        (let ((position 0))
          (dolist (toplevel-cst concrete-syntax-tree)
            (destructuring-bind (start . end) (cst:source toplevel-cst)
              (esc (str:substring position start source))
              (let ((highlight? (and highlight-offset
                                     (>= highlight-offset start)
                                     (< highlight-offset end)
                                     t)))
                (html
                  (:lisp-toplevel :highlight highlight?
                                  (setf position
                                        (render-cst toplevel-cst source start)))))
              (assert (eql position end))))
          (esc (str:substring position nil source))))))))

;; render-cst takes the source position up to which the code has
;; already been rendered, and returns the position up to which it
;; has progressed. Before rendering any part of the cst, the
;; text up to its start is rendered without annotations. That takes
;; care of whitespace and comments, but also source elements without
;; a source reference, such as quotes.

(defgeneric render-cst (cst source position))

(defmethod render-cst ((cst cst:cst) source position)
  (error "Unhandled CST subclass: ~a" cst))

(defmethod render-cst ((cst cst:cons-cst) source position)
  (destructuring-bind (start . end) (cst:source cst)
    (html (esc (str:substring position start source)))
    (let ((position start))
      (loop for item = cst then (cst:rest item)
            while (cst:consp item)
            do (setf position
                     (render-cst (cst:first item) source position)))
      (html (esc (str:substring position end source))))
    end))

(defmethod render-cst ((cst cst:atom-cst) source position)
  (if (cst:source cst)
    (destructuring-bind (start . end) (cst:source cst)
      (when position
        (html (esc (str:substring position start source))))
      (let ((raw (cst:raw cst))
            (text (str:substring start end source)))
        (render-atom raw text))
      end)
    ;; An atom-cst without source reference occurs e.g. for a a
    ;; quoting apostrophe. We ignore it and return the current
    ;; position, to ensure that the next render-cst call outputs the
    ;; missing text.
    position))

(defgeneric render-atom (atom text))

(defmethod render-atom ((atom t) text)
  (html (esc text)))

(defmethod render-atom ((atom symbol) text)
  (let ((package (symbol-package atom)))
    (cond
      ((null package)
       (html
         (:lisp-uninterned-symbol :name (symbol-name atom) (esc text))))
      ((eq package (find-package "KEYWORD"))
       (html
         (:lisp-keyword :name (symbol-name atom) (esc text))))
      ((eq package (find-package "COMMON-LISP"))
       (let ((url (str:concat "http://l1sp.org/cl/" (str:downcase (symbol-name atom)))))
         (html
           (:lisp-symbol :package "CL" :name (symbol-name atom)
                         (:a :target "_blank" :href url (esc text))))))
      (t
       (if-let (refs (symbol-refs atom))
         (html
           (:lisp-symbol :package (package-name package)
                         :name (symbol-name atom)
                         :id (eval-id refs)
                         (esc text)))
         (html
           (:lisp-symbol :package (package-name package)
                         :name (symbol-name atom)
                         (esc text))))))))

(defmethod render-atom ((atom symbol-proxy) text)
  (with-slots (name package-name) atom
    (html
      (:lisp-symbol :package package-name
                    :name name
                    (esc text)))))

(defmethod render-atom ((atom number) text)
  (html
    (:lisp-number (esc text))))

(defmethod render-atom ((atom string) text)
  (html
    (:lisp-string (esc text))))

(defmethod render-atom ((atom array) text)
  (html
    (:lisp-array (esc text))))

(defmethod render-atom ((atom character) text)
  (html
    (:lisp-character (esc text))))

(defmethod render-atom ((atom pathname) text)
  (html
    (:lisp-pathname (esc text))))

;;
;; Get the object that a symbol refers to. If there are several such
;; objects, return a reference object that groups them together.
;;

(defclass symbol-refs ()
  ((symbol :initarg :symbol)
   (refs :initarg :refs)))

(defun symbol-refs (symbol)
  (let ((refs '()))
    (when (fboundp symbol)
      (push (cons :function (symbol-function symbol)) refs))
    (when (boundp symbol)
      (push (cons :value (symbol-value symbol)) refs))
    (when-let (class (find-class symbol nil))
      (push (cons :class class) refs))
    (when-let (plist (symbol-plist symbol))
      (push (cons :plist plist) refs))
    (cond
      ((null refs) nil)
      ((eql 1 (length refs)) (cdar refs) )
      (t (make-instance 'symbol-refs :symbol symbol :refs (reverse refs))))))

(defmethod text-representation ((refs symbol-refs))
  (-> refs
    (slot-value 'symbol)
    symbol-name
    str:downcase))

(defview 👀references (refs symbol-refs)
  (with-slots (refs) refs
    (multi-column-list-view refs
                            :title "References" :priority 1
                            :columns '("Type" "Object")
                            :display (list #'(lambda (r) (symbol-name (car r))) #'cdr)
                            :inspect-items :by-column)))

(defview 👀function (refs symbol-refs)
  (with-slots (refs) refs
    (when-let (pair (assoc :function refs))
      (-> pair
        cdr
        👀source
        (rename :title "Function" :priority 5)))))

(defview 👀class (refs symbol-refs)
  (with-slots (refs) refs
    (when-let (pair (assoc :class refs))
      (-> pair
        cdr
        👀source
        (rename :title "Class" :priority 6)))))

(defview 👀plist (refs symbol-refs)
  (with-slots (refs) refs
    (when-let (pair (assoc :plist refs))
      (-<> pair
        cdr
        (loop for (p v) on <> by #'cddr collect (cons p v))
        (multi-column-list-view :title "Plist" :priority 7
                                :columns '("Property" "Value")
                                :display (list #'car #'cdr))))))

;;
;; Future source view
;;

(defview 👀source-next (object function)
  (source-next object))

(defview 👀source-next (object method)
  (source-next object))

(defview 👀source-next (object class)
  (source-next object))

;; (defview 👀source-next (object package)
;;   (source-next object))

(defun source-next (object)
  (multiple-value-bind (pathname offset)
      (source-code-location object)
    (when pathname
      (lazy-html-view :title "Source code+" :priority 2
        (include-js "/html-inspector-views/js/scroll-into-view.js")
        (include-script "scrollHighlightIntoView(window.currentInspectorView)")
        (-> pathname
          parse-lisp-code
          (render-as-html offset))))))
