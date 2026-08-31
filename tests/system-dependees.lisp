
(DEFPACKAGE #:HTML-INSPECTOR-VIEWS/STANDARD/TESTS
  (:USE #:CL)
  (:EXPORT #:RUN-TESTS))

(IN-PACKAGE #:HTML-INSPECTOR-VIEWS/STANDARD/TESTS)

(DEFUN run-system-dependees-test ()
  (LET* ((ASD-PATHNAME
          (MERGE-PATHNAMES "hiv-system-dependees-test.asd"
                           (UIOP/STREAM:TEMPORARY-DIRECTORY)))
         (BASE-NAME "hiv-system-dependees-test")
         (DEPENDEE-NAME "hiv-system-dependees-test/dependee"))
    (IGNORE-ERRORS (ASDF/SYSTEM-REGISTRY:CLEAR-SYSTEM DEPENDEE-NAME))
    (IGNORE-ERRORS (ASDF/SYSTEM-REGISTRY:CLEAR-SYSTEM BASE-NAME))
    (UNWIND-PROTECT
        (PROGN
         (WITH-OPEN-FILE
             (STREAM ASD-PATHNAME :DIRECTION :OUTPUT :IF-EXISTS :SUPERSEDE
              :IF-DOES-NOT-EXIST :CREATE)
           (PPRINT
            '(ASDF/PARSE-DEFSYSTEM:DEFSYSTEM #:HIV-SYSTEM-DEPENDEES-TEST)
            STREAM)
           (TERPRI STREAM)
           (PPRINT
            '(ASDF/PARSE-DEFSYSTEM:DEFSYSTEM #:HIV-SYSTEM-DEPENDEES-TEST/DEPENDEE
               :DEPENDS-ON
               (#:HIV-SYSTEM-DEPENDEES-TEST))
            STREAM)
           (TERPRI STREAM))
         (ASDF/FIND-SYSTEM:LOAD-ASD ASD-PATHNAME)
         (LET ((BASE (ASDF/SYSTEM-REGISTRY:REGISTERED-SYSTEM BASE-NAME))
               (DEPENDEE
                (ASDF/SYSTEM-REGISTRY:REGISTERED-SYSTEM DEPENDEE-NAME)))
           (ASSERT BASE)
           (ASSERT DEPENDEE)
           (ASSERT
            (NOT
             (MEMBER BASE-NAME (ASDF/OPERATE:ALREADY-LOADED-SYSTEMS) :TEST
                     #'STRING=)))
           (ASSERT
            (NOT
             (MEMBER DEPENDEE-NAME (ASDF/OPERATE:ALREADY-LOADED-SYSTEMS) :TEST
                     #'STRING=)))
           (ASSERT
            (FIND DEPENDEE-NAME
                  (HTML-INSPECTOR-VIEWS/STANDARD::SYSTEM-DEPENDEES BASE) :TEST
                  #'STRING= :KEY #'ASDF/COMPONENT:COMPONENT-NAME))))
      (IGNORE-ERRORS (ASDF/SYSTEM-REGISTRY:CLEAR-SYSTEM DEPENDEE-NAME))
      (IGNORE-ERRORS (ASDF/SYSTEM-REGISTRY:CLEAR-SYSTEM BASE-NAME))
      (WHEN (PROBE-FILE ASD-PATHNAME) (DELETE-FILE ASD-PATHNAME))))
  T)

(defun run-cst-expression-package-context-test ()
  (let* ((package (find-package "HTML-INSPECTOR-VIEWS/STANDARD/TESTS"))
         (source
          "(in-package #:html-inspector-views/standard/tests)

(defun runner ()
  (old-test))
")
         (code (html-inspector-views/standard:parse-lisp-code source))
         (runner
          (find 'runner (html-inspector-views/standard:top-level-forms-of code)
                :key
                (lambda (form)
                  (let ((expression (html-inspector-views/standard:s-exp form)))
                    (and (eq (first expression) 'defun)
                         (second expression))))))
         (runner-cst (html-inspector-views/standard:cst-of runner))
         (target-cst
          (concrete-syntax-tree:first
           (concrete-syntax-tree:rest
            (concrete-syntax-tree:rest
             (concrete-syntax-tree:rest runner-cst)))))
         (replacement
          (let ((*package* package))
            (read-from-string "(and (new-test) (old-test))"))))
    (multiple-value-bind (new-code replacement-cst replacement-source)
        (html-inspector-views/standard::replace-cst-expression code target-cst
                                                               replacement
                                                               package)
      (declare (ignore new-code replacement-cst))
      (assert
       (not
        (search "HTML-INSPECTOR-VIEWS/STANDARD/TESTS::"
                (string-upcase replacement-source))))
      (assert
       (let ((*package* package))
         (equal replacement (read-from-string replacement-source))))
      t)))

(defun run-cst-expression-layout-context-test ()
  (let* ((package (find-package "HTML-INSPECTOR-VIEWS/STANDARD/TESTS"))
         (source
          "(in-package #:html-inspector-views/standard/tests)

(defun runner ()
  (and
   (old-test)))
")
         (code (html-inspector-views/standard:parse-lisp-code source))
         (runner
          (find 'runner (html-inspector-views/standard:top-level-forms-of code)
                :key
                (lambda (form)
                  (let ((expression (html-inspector-views/standard:s-exp form)))
                    (and (eq (first expression) 'defun)
                         (second expression))))))
         (body-cst
          (concrete-syntax-tree:first
           (concrete-syntax-tree:rest
            (concrete-syntax-tree:rest
             (concrete-syntax-tree:rest
              (html-inspector-views/standard:cst-of runner))))))
         (target-cst
          (concrete-syntax-tree:first (concrete-syntax-tree:rest body-cst)))
         (replacement
          (let ((*package* package))
            (read-from-string "(and (new-test) (old-test))"))))
    (let ((*print-pretty* t) (*print-right-margin* 20) (*print-case* :downcase))
      (multiple-value-bind (new-code replacement-cst replacement-source)
          (html-inspector-views/standard::replace-cst-expression code
                                                                 target-cst
                                                                 replacement
                                                                 package)
        (declare (ignore new-code replacement-cst))
        (assert
         (string= replacement-source "(and (new-test)
        (old-test))"))
        t))))

(defun run-cst-expression-source-case-context-test ()
  (let* ((package (find-package "HTML-INSPECTOR-VIEWS/STANDARD/TESTS"))
         (source
          "(in-package #:html-inspector-views/standard/tests)

(defun runner ()
  (old-test))
")
         (code (html-inspector-views/standard:parse-lisp-code source))
         (runner
          (find 'runner (html-inspector-views/standard:top-level-forms-of code)
                :key
                (lambda (form)
                  (let ((expression (html-inspector-views/standard:s-exp form)))
                    (and (eq (first expression) 'defun)
                         (second expression))))))
         (runner-cst (html-inspector-views/standard:cst-of runner))
         (target-cst
          (concrete-syntax-tree:first
           (concrete-syntax-tree:rest
            (concrete-syntax-tree:rest
             (concrete-syntax-tree:rest runner-cst)))))
         (replacement
          (let ((*package* package))
            (read-from-string "(and (new-test) (old-test))"))))
    (let ((*print-case* :upcase))
      (multiple-value-bind (new-code replacement-cst replacement-source)
          (html-inspector-views/standard::replace-cst-expression code
                                                                 target-cst
                                                                 replacement
                                                                 package)
        (declare (ignore new-code replacement-cst))
        (assert (string= replacement-source "(and (new-test) (old-test))"))
        t))))

(defun run-cst-non-operator-list-layout-test ()
  (let* ((package (find-package "HTML-INSPECTOR-VIEWS/STANDARD/TESTS"))
         (source
          "(in-package #:html-inspector-views/standard/tests)

(defun runner ()
  (let ((a b))
    nil))
")
         (code (html-inspector-views/standard:parse-lisp-code source))
         (runner
          (find 'runner (html-inspector-views/standard:top-level-forms-of code)
                :key
                (lambda (form)
                  (let ((expression (html-inspector-views/standard:s-exp form)))
                    (and (eq (first expression) 'defun)
                         (second expression))))))
         (runner-cst (html-inspector-views/standard:cst-of runner))
         (let-cst
          (concrete-syntax-tree:first
           (concrete-syntax-tree:rest
            (concrete-syntax-tree:rest
             (concrete-syntax-tree:rest runner-cst)))))
         (bindings-cst
          (concrete-syntax-tree:first (concrete-syntax-tree:rest let-cst)))
         (replacement
          (let ((*package* package))
            (read-from-string "((a b) (c d))")))
         (replacement-cst
          (concrete-syntax-tree:reconstruct nil replacement bindings-cst
                                            :default-source nil))
         (rendered
          (let ((*package* package)
                (*print-pretty* t)
                (*print-right-margin* 10)
                (*print-case* :downcase))
            (with-output-to-string (stream)
              (html-inspector-views/standard::write-cst-source replacement-cst
                                                               source
                                                               stream)))))
    (assert
     (string= rendered "((a b)
 (c d))"))
    t))

(defun run-toplevel-expression-insertion-context-test ()
  (let* ((package (find-package "HTML-INSPECTOR-VIEWS/STANDARD/TESTS"))
         (source
          "(in-package #:html-inspector-views/standard/tests)

(defun target () 2)
")
         (code (html-inspector-views/standard:parse-lisp-code source))
         (target
          (find 'target (html-inspector-views/standard:top-level-forms-of code)
                :key
                (lambda (form)
                  (let ((expression (html-inspector-views/standard:s-exp form)))
                    (and (consp expression) (eq 'defun (first expression))
                         (second expression))))))
         (target-cst (html-inspector-views/standard:cst-of target))
         (range (concrete-syntax-tree:source target-cst))
         (target-source (subseq source (car range) (cdr range)))
         (expression
          (let ((*package* package))
            (read-from-string "(defun inserted ()
  (mapcar #'identity '(1 2)))"))))
    (let ((*print-case* :upcase))
      (multiple-value-bind (new-code insertion-cst replacement-source)
          (html-inspector-views/standard::insert-toplevel-expression-before
           code target expression)
        (declare (ignore insertion-cst))
        (assert (search "(defun inserted" replacement-source))
        (assert (search "#'identity" replacement-source))
        (assert (search "'(1 2)" replacement-source))
        (assert
         (let ((start (- (length replacement-source) (length target-source))))
           (and (not (minusp start))
                (string= target-source replacement-source :start2 start))))
        (assert
         (equal expression
                (html-inspector-views/standard:s-exp
                 (find 'inserted
                       (html-inspector-views/standard:top-level-forms-of
                        new-code)
                       :key
                       (lambda (form)
                         (let ((candidate
                                (html-inspector-views/standard:s-exp form)))
                           (and (consp candidate) (eq 'defun (first candidate))
                                (second candidate))))))))
        t))))

(defun run-package-state-reader-conditional-test ()
  (let* ((initial-package (find-package "HTML-INSPECTOR-VIEWS/STANDARD/TESTS"))
         (keyword-package (find-package "KEYWORD"))
         (client
          (make-instance 'html-inspector-views/standard::code-view-client
                         :current-package initial-package))
         (eclector.base:*client* client)
         (inside
          (eclector.reader:call-with-state-value client
                                                 (lambda ()
                                                   (list *package*
                                                         (eclector.reader:state-value
                                                          client '*package*)
                                                         (html-inspector-views/standard::current-package
                                                          client)))
                                                 '*package* '#:keyword)))
    (assert (every (lambda (package) (eq package keyword-package)) inside))
    (assert
     (eq initial-package (eclector.reader:state-value client '*package*)))
    (assert
     (eq initial-package
         (html-inspector-views/standard::current-package client)))
    (multiple-value-bind (code recovered-p)
        (html-inspector-views/standard:parse-lisp-code "(in-package #:cl-user)

#+sbcl
(defparameter *hiv-reader-conditional-probe* :sbcl)

#-sbcl
(defparameter *hiv-reader-conditional-probe* :other)
"
                                                       initial-package)
      (assert (null recovered-p))
      (let* ((forms (html-inspector-views/standard:top-level-forms-of code))
             (sexp (html-inspector-views/standard:s-exp (second forms)))
             (expected
              (if (member :sbcl
                          (eclector.reader:state-value client '*features*)
                          :test #'eq)
                  :sbcl
                  :other)))
        (assert (= 2 (length forms)))
        (assert (eq 'defparameter (first sexp)))
        (assert (eq expected (third sexp)))))
    t))

(defun run-source-edit-tests ()
  (flet ((find-defun (name code)
           (find name (html-inspector-views/standard:top-level-forms-of code)
                 :key
                 (lambda (candidate)
                   (let ((sexp (html-inspector-views/standard:s-exp candidate)))
                     (and (consp sexp) (eq 'defun (first sexp))
                          (second sexp)))))))
    (let* ((source
            "(in-package #:cl-user)

(defun alpha () 1)

(defun beta () 2)
")
           (code (html-inspector-views/standard:parse-lisp-code source))
           (form (find-defun 'common-lisp-user::beta code))
           (cst (html-inspector-views/standard:cst-of form))
           (range (concrete-syntax-tree:source cst))
           (replacement "(defun beta () 3)")
           (new-source
            (html-inspector-views/standard:replace-cst-source code cst
                                                              replacement))
           (new-code
            (html-inspector-views/standard:parse-lisp-code new-source)))
      (assert
       (string= (subseq source 0 (car range))
                (subseq new-source 0 (car range))))
      (assert
       (string= (subseq source (cdr range))
                (subseq new-source (+ (car range) (length replacement)))))
      (assert
       (equal '(defun common-lisp-user::beta () 3)
              (html-inspector-views/standard:s-exp
               (find-defun 'common-lisp-user::beta new-code))))
      (assert
       (handler-case
        (progn
         (html-inspector-views/standard::replace-source-range source '(-1 . 0)
                                                              "")
         nil)
        (error nil t))))
    (let* ((pathname
            (merge-pathnames
             (make-pathname :name
                            (format nil "hiv-source-edit-~A"
                                    (symbol-name (gensym "TEST-")))
                            :type "lisp")
             (uiop/stream:temporary-directory)))
           (source
            "(in-package #:cl-user)

(defun alpha () 1)

(defun beta () 2)
")
           (changed-source
            "(in-package #:cl-user)

(defun alpha () 1)

(defun beta () 4)
"))
      (unwind-protect
          (progn
           (with-open-file
               (stream pathname :direction :output :if-exists :supersede
                :if-does-not-exist :create)
             (write-string source stream))
           (let* ((code
                   (html-inspector-views/standard:parse-lisp-code pathname))
                  (form (find-defun 'common-lisp-user::beta code))
                  (new-code
                   (html-inspector-views/standard:replace-cst-source-in-file
                    pathname code (html-inspector-views/standard:cst-of form)
                    "(defun beta () 3)"))
                  (persisted (alexandria:read-file-into-string pathname)))
             (assert
              (string= persisted
                       (html-inspector-views/standard:source-of new-code)))
             (assert
              (equal '(defun common-lisp-user::beta () 3)
                     (html-inspector-views/standard:s-exp
                      (find-defun 'common-lisp-user::beta new-code))))
             (assert
              (handler-case
               (progn
                (html-inspector-views/standard:replace-cst-source-in-file
                 pathname new-code
                 (html-inspector-views/standard:cst-of
                  (find-defun 'common-lisp-user::beta new-code))
                 "(defun beta () 5")
                nil)
               (error nil t)))
             (assert
              (string= persisted (alexandria:read-file-into-string pathname)))
             (with-open-file
                 (stream pathname :direction :output :if-exists :supersede
                  :if-does-not-exist :error)
               (write-string changed-source stream))
             (assert
              (handler-case
               (progn
                (html-inspector-views/standard:replace-cst-source-in-file
                 pathname new-code
                 (html-inspector-views/standard:cst-of
                  (find-defun 'common-lisp-user::beta new-code))
                 "(defun beta () 5)")
                nil)
               (error nil t)))
             (assert
              (string= changed-source
                       (alexandria:read-file-into-string pathname)))))
        (when (probe-file pathname) (delete-file pathname)))))
  (let* ((pathname
          (merge-pathnames
           (make-pathname :name
                          (format nil "hiv-materialize-~A"
                                  (symbol-name (gensym "TEST-")))
                          :type "lisp")
           (uiop/stream:temporary-directory)))
         (forms
          '((defparameter *materialized-source-probe* 41)
            (defun materialized-source-probe (x) (+ x 1)))))
    (unwind-protect
        (multiple-value-bind (code recovered-p)
            (html-inspector-views/standard::materialize-lisp-source pathname
                                                                    forms
                                                                    (find-package
                                                                     "CL-USER"))
          (assert (null recovered-p))
          (assert
           (equal forms
                  (mapcar #'html-inspector-views/standard:s-exp
                          (html-inspector-views/standard:top-level-forms-of
                           code))))
          (let ((persisted (alexandria:read-file-into-string pathname)))
            (assert
             (handler-case
              (progn
               (html-inspector-views/standard::materialize-lisp-source pathname
                                                                       forms
                                                                       (find-package
                                                                        "CL-USER"))
               nil)
              (error nil t)))
            (assert
             (string= persisted (alexandria:read-file-into-string pathname)))))
      (when (probe-file pathname) (delete-file pathname))))
  (progn
     (assert
      (run-package-state-reader-conditional-test))
     t))

(defun run-tests ()
  (and (run-system-dependees-test) (run-cst-expression-package-context-test)
       (run-cst-expression-layout-context-test)
       (run-cst-expression-source-case-context-test)
       (run-cst-non-operator-list-layout-test)
       (run-toplevel-expression-insertion-context-test)
       (run-source-edit-tests)))
