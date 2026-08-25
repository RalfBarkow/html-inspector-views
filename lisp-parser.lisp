;;;; Parser for Lisp code
;;
;;;; Copyright (c) 2024-2025 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Use Eclector to parse Lisp code, with the following modifications:
;; 
;;  - Construct a concrete syntax tree rather than a plain s-expression,
;;    i.e. attach positions in the source file to each form.
;;
;;  - Keep track of in-package forms while parsing, in order to attribute
;;    symbols to the right packages.
;;
;;  - Don't intern symbols automatically. If a symbol is not yet
;;    interned, replace it by an instance of a class (symbol-proxy)
;;    that stores symbol name and package. The goal is not to
;;    modify any packages as a side effect of parsing, and also to
;;    avoid errors when parsing code from locked packages.
;;
;; The concrete-syntax-tree variant of Eclector does most of what we need.
;;
;; We extend the client with a slot that stores the current package,
;; which is updated with every "in-package" form found at the top level.
;; This is a decent heuristic for assigning packages to symbols, but
;; it is not perfect. Lisp code can change *package* in many ways that are
;; not detectable by static code analysis.
;;

;; A package-proxy stands for a package that does not exist.

(defclass package-proxy ()
  ((name :initarg :name)
   (symbols :initform nil)))

;; A symbol-proxy stands for a symbol that does not exist.

(defclass symbol-proxy ()
  ((name :initarg :name)
   (package-name :initarg :package-name)))

(defgeneric find-symbol* (symbol-name package)
  (:method (symbol-name (package package))
    (find-symbol symbol-name package))
  (:method (symbol-name (package package-proxy))
    (values (make-instance 'symbol-proxy
                           :name symbol-name
                           :package-name (slot-value package 'name))
            t)))

(defclass code-view-client (eclector.concrete-syntax-tree::cst-client)
  ((current-package :initarg :current-package :accessor current-package)))

(defmethod eclector.parse-result:make-expression-result
    ((client code-view-client) expression children source)
  (when (and (consp expression)
             (consp (cdr expression))
             (null (cddr expression))
             (eq (car expression) 'cl:in-package))
    (let ((package-name (cadr expression)))
      (setf (current-package client) (or (find-package package-name)
                                         (make-instance 'package-proxy
                                                        :name package-name)))))
  (call-next-method))

(defmethod eclector.reader:state-value ((client code-view-client)
                                        (aspect (eql '*package*)))
  (current-package client))

(defmethod eclector.reader:interpret-symbol
    ((client code-view-client) input-stream (package-indicator t) symbol-name internp)
  (let* ((kw-package (find-package "KEYWORD"))
         (current-package (if (typep (current-package client) 'package)
                              (current-package client)
                              (find-package "CL-USER")))
         (package (case package-indicator
                    (:current (current-package client))
                    (:keyword kw-package)
                    (t        (let ((*package* current-package))
                                ;; We bind *package* to the current package,
                                ;; if there is one, in order to resolve
                                ;; nicknames correctly.
                                (find-package package-indicator))))))
    (if package
        (multiple-value-bind (symbol status)
            (find-symbol* symbol-name package)
          (cond
            (status symbol)
            ((eq package kw-package) (intern symbol-name package))
            (t (make-instance 'symbol-proxy
                              :name symbol-name
                              :package-name (package-name package)))))
        (make-instance 'symbol-proxy
                       :name symbol-name
                       :package-name (princ-to-string package-indicator)))))

;; A nil value for package-indicator stands for uninterned symbols.

(defmethod eclector.reader:interpret-symbol
    ((client code-view-client) input-stream (package-indicator null) symbol-name internp)
  (declare (ignore client input-stream internp))
  (make-symbol symbol-name))

;; The parser reads a single source code file or string, and returns
;; an instance of:

(defclass lisp-code ()
  ((source :reader source-of :initarg :source)
   (top-level-forms :reader top-level-forms-of :initarg :top-level-forms)))

;; Each item of the list top-level-forms is an instance of:

(defclass toplevel-form ()
  ((cst :reader cst-of :initarg :cst)
   (package :reader package-of :initarg :package)))

;; where "cst" holds the concrete syntax tree produced by Eclector, and
;; "package" holds the value of cl:*package* at the time the top-level
;; form was parsed.


;;
;; Parse a string or a file
;;

(defgeneric parse-lisp-code (input &optional package))

(defmethod parse-lisp-code ((input pathname) &optional package)
  (parse-lisp-code (alexandria:read-file-into-string input) package))

(defmethod parse-lisp-code ((input string) &optional package)
  (let* ((client (make-instance 'code-view-client
                                :current-package (or package
                                                     (find-package "CL-USER"))))
         (eclector.reader:*client* client)
         (eof-value (make-symbol "EOF")))
    (with-input-from-string (input-stream input)
      (let ((tlfs (loop for package = (current-package client)
                        for form = (read-with-recovery client input-stream eof-value)
                        until (eq form eof-value)
                        collect (make-instance 'toplevel-form
                                               :cst form
                                               :package package))))
        (make-instance 'lisp-code
                       :source input
                       :top-level-forms tlfs)))))

(defun replace-source-range
    (source source-range replacement)
  (unless
      (stringp source)
    (error
     "SOURCE must be a string, got ~S."
     source))
  (unless
      (stringp replacement)
    (error
     "REPLACEMENT must be a string, got ~S."
     replacement))
  (unless
      (and
       (consp source-range)
       (integerp (car source-range))
       (integerp (cdr source-range))
       (<=
        0
        (car source-range)
        (cdr source-range)
        (length source)))
    (error
     "Invalid source range ~S for source of length ~D."
     source-range
     (length source)))
  (concatenate
   'string
   (subseq
    source
    0
    (car source-range))
   replacement
   (subseq
    source
    (cdr source-range))))

(defun replace-cst-source
    (code cst replacement)
  (replace-source-range
   (source-of code)
   (concrete-syntax-tree:source cst)
   replacement))

(defun replace-cst-source-in-file
    (pathname code cst replacement &optional package)
  (let* ((path
           (truename pathname))
         (original-source
           (source-of code))
         (current-source
           (alexandria:read-file-into-string
            path))
         (new-source
           (replace-cst-source
            code
            cst
            replacement)))
    (unless
        (string=
         original-source
         current-source)
      (error
       "Source file ~A changed since the LISP-CODE object was parsed."
       path))
    (let* ((new-code
             (parse-lisp-code
              new-source
              package))
           (directory
             (uiop:pathname-directory-pathname
              path))
           (temporary-pathname
             (merge-pathnames
              (make-pathname
               :name
               (format
                nil
                ".~A.~A"
                (pathname-name path)
                (symbol-name
                 (gensym "SOURCE-EDIT-")))
               :type
               (pathname-type path))
              directory))
           (temporary-created-p
             nil))
      (unwind-protect
          (progn
            (with-open-file
                (stream
                 temporary-pathname
                 :direction :output
                 :if-exists :error
                 :if-does-not-exist :create)
              (setf
               temporary-created-p
               t)
              (write-string
               new-source
               stream))
            (uiop/filesystem:rename-file-overwriting-target
             temporary-pathname
             path)
            (setf
             temporary-created-p
             nil)
            new-code)
        (when
            (and
             temporary-created-p
             (probe-file
              temporary-pathname))
          (delete-file
           temporary-pathname))))))


(defun read-with-recovery (client input-stream eof-value)
  (handler-bind
      ((reader-error #'(lambda (c)
                         (declare (ignore c))
                         (invoke-restart 'eclector.reader:recover))))
    (eclector.parse-result:read client input-stream nil eof-value)))

;;
;; Convert a concrete syntax tree into a standard s-expression, as returned
;; by the standard Lisp reader. This involves stripping away the source
;; code positions, and replacing symbol-proxy instances by interned symbols.
;;

(defgeneric s-exp (cst)
  (:method ((object t))
    object)
  (:method ((proxy symbol-proxy))
    (with-slots (name package-name) proxy
      (intern name (find-package package-name))))
  (:method ((cst cst:cst))
    (error "Unexpected cst"))
  (:method ((cst cst:atom-cst))
    (s-exp (cst:raw cst)))
  (:method ((cst cst:cons-cst))
    (cons (s-exp (cst:first cst))
          (s-exp (cst:rest cst))))
  (:method ((form toplevel-form))
    (s-exp (cst-of form)))
  (:method ((code lisp-code))
    (mapcar #'s-exp (top-level-forms-of code))))

;;
;; Views on data returned by the parser, for use in development
;;

;; Item view on non-atomic csts

(defview 👀items (cst cst:cons-cst)
  (-> (loop for item = cst then (cst:rest item)
            while (cst:consp item)
            collect (cst:first item))
    (multi-column-list-view :title "Items" :priority 1
                            :columns '("Source" "Raw")
                            :display (list #'cst:source #'cst:raw))))

;; Three views on lisp-code instances

(defview 👀source (code lisp-code)
  (-> code
    source-of
    (lisp-code-view :title "Source" :priority 1)))

(defview 👀cst (code lisp-code)
  (-> code
    top-level-forms-of
    👀items
    (rename :title "CST" :priority 3)))

(defview 👀render (code lisp-code)
  (html-view :title "Rendered" :priority 5
    (render-as-html code)))
