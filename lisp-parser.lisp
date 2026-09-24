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
;; We extend the client with a slot that stores the current package. It
;; advances between top-level forms, never inside one, by the "in-package"
;; forms that COMPILE-FILE would process at top level (see
;; TOP-LEVEL-PACKAGE-DESIGNATOR). This is a decent heuristic for assigning
;; packages to symbols, but it is not perfect. Lisp code can change
;; *package* in many ways that are not detectable by static code analysis.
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

;; Package state follows COMPILE-FILE's top-level processing. Expressions
;; are built recursively, and an expression that merely looks like
;; (in-package ...) -- quoted data, a function body, a LET -- is data and
;; changes nothing. An IN-PACKAGE that COMPILE-FILE does process at top
;; level takes effect for the next top-level form, never for the rest of
;; the form it occurs in: the form itself, or one reached through the
;; bodies of PROGN, LOCALLY, MACROLET, SYMBOL-MACROLET, and EVAL-WHEN when
;; it names :COMPILE-TOPLEVEL or :LOAD-TOPLEVEL. Each case was measured
;; with COMPILE-FILE. Nothing is evaluated or macroexpanded here.

(defun top-level-package-designator (expression)
  "The designator of the last IN-PACKAGE that EXPRESSION, a complete
top-level form, leaves in effect for the next top-level form, or NIL."
  (flet ((last-in (forms)
           (let ((designator nil))
             (loop for tail on forms
                   while (consp tail)
                   do (let ((found (top-level-package-designator (car tail))))
                        (when found (setf designator found))))
             designator)))
    (when (consp expression)
      (let ((operator (car expression))
            (arguments (cdr expression)))
        (cond ((eq operator 'cl:in-package)
               (when (and (consp arguments) (null (cdr arguments)))
                 (car arguments)))
              ((member operator '(cl:progn cl:locally))
               (last-in arguments))
              ((member operator '(cl:macrolet cl:symbol-macrolet))
               (when (consp arguments) (last-in (cdr arguments))))
              ((eq operator 'cl:eval-when)
               (when (and (consp arguments)
                          (listp (car arguments))
                          (intersection '(:compile-toplevel :load-toplevel)
                                        (car arguments)))
                 (last-in (cdr arguments)))))))))

(defun advance-top-level-package (client form)
  "After the whole top-level FORM has been read, set the package in which
the next top-level form will be read."
  (let* ((designator (top-level-package-designator
                      (concrete-syntax-tree:raw form)))
         (name (typecase designator
                 ((or string symbol character) designator)
                 (symbol-proxy (slot-value designator 'name)))))
    (when name
      (setf (current-package client)
            (or (find-package name)
                (make-instance 'package-proxy :name name))))))

(defmethod eclector.reader:state-value ((client code-view-client)
                                        (aspect (eql '*package*)))
  (current-package client))

(defmethod eclector.reader:call-with-state-value
           ((client code-view-client) thunk (aspect (eql '*package*)) value)
  (declare (ignore thunk aspect))
  (let ((previous-package (current-package client))
        (package
         (or (find-package value)
             (error "Unknown package designator: ~S" value))))
    (unwind-protect
        (progn (setf (current-package client) package) (call-next-method))
      (setf (current-package client) previous-package))))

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
  (LET* ((CLIENT
        (MAKE-INSTANCE 'CODE-VIEW-CLIENT :CURRENT-PACKAGE
                       (OR PACKAGE (FIND-PACKAGE "CL-USER"))))
       (ECLECTOR.BASE:*CLIENT* CLIENT)
       (EOF-VALUE (MAKE-SYMBOL "EOF"))
       (TOP-LEVEL-FORMS 'NIL)
       (RECOVERED-P NIL))
  (WITH-INPUT-FROM-STRING (INPUT-STREAM INPUT)
    (LOOP
     (LET ((FORM-PACKAGE (CURRENT-PACKAGE CLIENT)))
       (MULTIPLE-VALUE-BIND (FORM FORM-RECOVERED-P)
           (READ-WITH-RECOVERY CLIENT INPUT-STREAM EOF-VALUE)
         (WHEN FORM-RECOVERED-P (SETF RECOVERED-P T))
         (WHEN (EQ FORM EOF-VALUE) (RETURN))
         (PUSH (MAKE-INSTANCE 'TOPLEVEL-FORM :CST FORM :PACKAGE FORM-PACKAGE)
               TOP-LEVEL-FORMS)
         (ADVANCE-TOP-LEVEL-PACKAGE CLIENT FORM)))))
  (VALUES
   (MAKE-INSTANCE 'LISP-CODE :SOURCE INPUT :TOP-LEVEL-FORMS
                  (NREVERSE TOP-LEVEL-FORMS))
   RECOVERED-P)))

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
    (MULTIPLE-VALUE-BIND (NEW-CODE RECOVERED-P)
    (PARSE-LISP-CODE NEW-SOURCE PACKAGE)
  (WHEN RECOVERED-P
    (ERROR
     "Refusing to persist Lisp source for ~A because parsing required recovery."
     PATH))
  (LET* ((DIRECTORY (UIOP/PATHNAME:PATHNAME-DIRECTORY-PATHNAME PATH))
         (TEMPORARY-PATHNAME
          (MERGE-PATHNAMES
           (MAKE-PATHNAME :NAME
                          (FORMAT NIL ".~A.~A" (PATHNAME-NAME PATH)
                                  (SYMBOL-NAME (GENSYM "SOURCE-EDIT-")))
                          :TYPE (PATHNAME-TYPE PATH))
           DIRECTORY))
         (TEMPORARY-CREATED-P NIL))
    (UNWIND-PROTECT
        (PROGN
         (WITH-OPEN-FILE
             (STREAM TEMPORARY-PATHNAME :DIRECTION :OUTPUT :IF-EXISTS :ERROR
              :IF-DOES-NOT-EXIST :CREATE)
           (SETF TEMPORARY-CREATED-P T)
           (WRITE-STRING NEW-SOURCE STREAM))
         (UIOP/FILESYSTEM:RENAME-FILE-OVERWRITING-TARGET TEMPORARY-PATHNAME
                                                         PATH)
         (SETF TEMPORARY-CREATED-P NIL)
         NEW-CODE)
      (WHEN (AND TEMPORARY-CREATED-P (PROBE-FILE TEMPORARY-PATHNAME))
        (DELETE-FILE TEMPORARY-PATHNAME)))))))


(defgeneric WRITE-CST-SOURCE (cst source stream))

(defmethod WRITE-CST-SOURCE :AROUND ((cst cst:cst) source stream) (let ((RANGE (concrete-syntax-tree:source cst))) (if RANGE (write-string source stream :START (car RANGE) :END (cdr RANGE)) (call-next-method))))

(defmethod WRITE-CST-SOURCE ((cst cst:atom-cst) source stream) (declare (ignore source)) (PRIN1 (cst:raw cst) stream))

(defmethod write-cst-source ((cst concrete-syntax-tree:cons-cst) source stream)
  (let ((operator-p
         (symbolp (concrete-syntax-tree:raw (concrete-syntax-tree:first cst)))))
    (pprint-logical-block (stream nil :prefix "(" :suffix ")")
      (write-cst-source (concrete-syntax-tree:first cst) source stream)
      (pprint-indent
       (if operator-p
           :current
           :block)
       (if operator-p
           1
           0)
       stream)
      (labels ((write-rest (rest)
                 (cond
                  ((concrete-syntax-tree:consp rest) (write-char #\  stream)
                   (pprint-newline
                    (if operator-p
                        :fill
                        :linear)
                    stream)
                   (write-cst-source (concrete-syntax-tree:first rest) source
                                     stream)
                   (write-rest (concrete-syntax-tree:rest rest)))
                  ((null (concrete-syntax-tree:raw rest)))
                  (t (write-string " . " stream)
                   (write-cst-source rest source stream)))))
        (write-rest (concrete-syntax-tree:rest cst))))))

(defun source-position-column (source position)
  (let ((newline (position #\Newline source :end position :from-end t)))
    (- position
       (if newline
           (1+ newline)
           0))))

(defun write-cst-source-at-column (cst source stream column)
  (let ((rendered
         (with-output-to-string (context-stream)
           (write-string (make-string column :initial-element #\ )
                         context-stream)
           (write-cst-source cst source context-stream))))
    (write-string (subseq rendered column) stream)))

(defun cst-source-symbol-print-case (cst source)
  (labels ((source-backed-symbol (node)
             (cond
              ((concrete-syntax-tree:consp node)
               (or (source-backed-symbol (concrete-syntax-tree:first node))
                   (source-backed-symbol (concrete-syntax-tree:rest node))))
              ((and (concrete-syntax-tree:raw node)
                    (symbolp (concrete-syntax-tree:raw node))
                    (concrete-syntax-tree:source node))
               node)))
           (token-print-case (token)
             (unless (or (find #\| token) (find #\\ token))
               (let ((letters (remove-if-not #'alpha-char-p token)))
                 (cond ((zerop (length letters)) nil)
                       ((every #'lower-case-p letters) :downcase)
                       ((every #'upper-case-p letters) :upcase))))))
    (let ((symbol-cst (source-backed-symbol cst)))
      (when symbol-cst
        (let ((range (concrete-syntax-tree:source symbol-cst)))
          (token-print-case (subseq source (car range) (cdr range))))))))

(defun replace-cst-expression (code cst expression &optional package)
  (let* ((source (source-of code))
         (replacement-cst
          (concrete-syntax-tree:reconstruct nil expression cst :default-source
                                            nil))
         (range (concrete-syntax-tree:source cst))
         (column
          (if range
              (source-position-column source (car range))
              0))
         (replacement-source
          (let ((*package* (or package *package*))
                (*print-case*
                              (or (cst-source-symbol-print-case cst source)
                                  *print-case*)))
            (with-output-to-string (stream)
              (write-cst-source-at-column replacement-cst source stream
               column)))))
    (values (replace-cst-source code cst replacement-source) replacement-cst
            replacement-source)))

(defun REPLACE-CST-EXPRESSION-IN-FILE (pathname code cst expression &optional package) (multiple-value-bind (new-source REPLACEMENT-CST REPLACEMENT-SOURCE) (REPLACE-CST-EXPRESSION code cst expression package) (declare (ignore new-source)) (values (replace-cst-source-in-file pathname code cst REPLACEMENT-SOURCE package) REPLACEMENT-CST REPLACEMENT-SOURCE)))

(defun insert-toplevel-expression-before (code target-form expression)
  (let* ((source (source-of code))
         (target-cst (cst-of target-form))
         (context-csts (mapcar #'cst-of (top-level-forms-of code)))
         (insertion-cst
          (concrete-syntax-tree:reconstruct nil expression context-csts
                                            :default-source nil))
         (replacement-source
          (let ((*package* (package-of target-form))
                (*print-case*
                 (or (cst-source-symbol-print-case target-cst source)
                     *print-case*)))
            (with-output-to-string (stream)
              (write-cst-source-canonically insertion-cst stream *package*)
              (terpri stream)
              (terpri stream)
              (write-cst-source target-cst source stream))))
         (new-source (replace-cst-source code target-cst replacement-source)))
    (multiple-value-bind (new-code recovered-p)
        (parse-lisp-code new-source (package-of target-form))
      (when recovered-p
        (error "Top-level structural insertion required reader recovery."))
      (values new-code insertion-cst replacement-source))))

(defun INSERT-TOPLEVEL-EXPRESSION-BEFORE-IN-FILE (pathname code TARGET-FORM expression &optional package) (multiple-value-bind (new-code INSERTION-CST REPLACEMENT-SOURCE) (INSERT-TOPLEVEL-EXPRESSION-BEFORE code TARGET-FORM expression) (declare (ignore new-code)) (values (replace-cst-source-in-file pathname code (cst-of TARGET-FORM) REPLACEMENT-SOURCE (or package (package-of TARGET-FORM))) INSERTION-CST REPLACEMENT-SOURCE)))

(defun materialize-lisp-source (pathname forms &optional package)
  (with-open-file
      (stream pathname :direction :output :if-exists :error :if-does-not-exist
       :create)
    (let ((*package* (or package *package*))
          (*print-pretty* t)
          (*print-readably* t))
      (dolist (form forms) (pprint form stream) (terpri stream))))
  (parse-lisp-code pathname package))

(defun WRITE-CST-SOURCE-CANONICALLY (cst stream &optional package) (let ((*package* (or package *package*)) (*PRINT-PRETTY* t) (*PRINT-RIGHT-MARGIN* 80)) (WRITE (cst:raw cst) :STREAM stream :ESCAPE t :PRETTY t) stream))

(defun read-with-recovery (client input-stream eof-value)
  (LET ((RECOVERED-P NIL))
  (VALUES
   (HANDLER-BIND ((READER-ERROR
                   (LAMBDA (CONDITION)
                     (DECLARE (IGNORE CONDITION))
                     (SETF RECOVERED-P T)
                     (INVOKE-RESTART 'ECLECTOR.BASE:RECOVER))))
     (ECLECTOR.PARSE-RESULT:READ CLIENT INPUT-STREAM NIL EOF-VALUE))
   RECOVERED-P)))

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
