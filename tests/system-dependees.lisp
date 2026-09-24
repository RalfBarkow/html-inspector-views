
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

;;; Package state across top-level forms
;;;
;;; Every expected package below was measured with COMPILE-FILE, not read
;;; off this parser. An IN-PACKAGE changes the package for the next
;;; top-level form when COMPILE-FILE processes it at top level -- directly,
;;; or in the body of PROGN, LOCALLY, MACROLET, SYMBOL-MACROLET, or an
;;; EVAL-WHEN naming :COMPILE-TOPLEVEL or :LOAD-TOPLEVEL -- and never while
;;; the form containing it is still being read. Quoted data, a function
;;; body or a LET is not processed at top level and changes nothing.

(defun ensure-package-state-fixture-packages ()
  "The fixtures read into packages that exist, which is the image state in
which the defect was observed."
  (dolist (name '("HIV-PACKAGE-STATE-A" "HIV-PACKAGE-STATE-B"))
    (or (find-package name) (make-package name :use '("COMMON-LISP")))))

(defun symbol-home (object)
  "The package a parsed symbol was read into, found without interning it."
  (if (symbolp object)
      (package-name (symbol-package object))
      (string (slot-value object 'html-inspector-views/standard::package-name))))

(defun check-package-state (label source probes)
  "Parse SOURCE and check PROBES, each (FORM-INDEX ACCESSOR EXPECTED-HOME),
where ACCESSOR finds one symbol in the raw form."
  (multiple-value-bind (code recovered-p)
      (html-inspector-views/standard:parse-lisp-code source)
    (assert (null recovered-p))
    (let ((forms (html-inspector-views/standard:top-level-forms-of code)))
      (dolist (probe probes t)
        (destructuring-bind (index accessor expected) probe
          (let ((actual
                 (symbol-home
                  (funcall accessor
                           (concrete-syntax-tree:raw
                            (html-inspector-views/standard:cst-of
                             (nth index forms)))))))
            (assert (string= expected actual) ()
                    "~A: expected ~A, parsed ~A" label expected actual)))))))

(defun package-state-source (middle)
  (format nil "(in-package #:hiv-package-state-a)~%~%~A~%~%(defun after () (bare-symbol))~%"
          middle))

(defparameter +after+ (list 2 #'second))
(defparameter +bare-symbol+ (list 2 (lambda (form) (first (fourth form)))))

(defun run-nested-in-package-is-data-test ()
  "Quoted data, a function body and a LET: nothing changes, neither in the
rest of the form nor in the next one."
  (ensure-package-state-fixture-packages)
  (let ((a "HIV-PACKAGE-STATE-A"))
    (check-package-state
     "quoted data"
     (package-state-source "'(some-data (in-package #:cl-user) more-data)")
     (list (list 1 (lambda (form) (third (second form))) a)
           (append +after+ (list a)) (append +bare-symbol+ (list a))))
    (check-package-state
     "function body"
     (package-state-source "(defun sets () (in-package #:cl-user) (still-here))")
     (list (list 1 (lambda (form) (first (fifth form))) a)
           (append +after+ (list a)) (append +bare-symbol+ (list a))))
    (check-package-state
     "LET"
     (package-state-source "(let () (in-package #:cl-user) (still-here))")
     (list (list 1 (lambda (form) (first (fourth form))) a)
           (append +after+ (list a)) (append +bare-symbol+ (list a)))))
  t)

(defun run-package-effect-waits-for-next-form-test ()
  "The temporal property on its own: an effect found while processing
top-level form N does not reach inside N, and does reach N+1."
  (ensure-package-state-fixture-packages)
  (check-package-state
   "top-level IN-PACKAGE"
   (package-state-source "(in-package #:cl-user)")
   (list (append +after+ (list "COMMON-LISP-USER"))
         (append +bare-symbol+ (list "COMMON-LISP-USER"))))
  (check-package-state
   "PROGN"
   (package-state-source
    "(progn (in-package #:cl-user) (defun inside () (inner-symbol)))")
   (list (list 1 (lambda (form) (second (third form))) "HIV-PACKAGE-STATE-A")
         (list 1 (lambda (form) (first (fourth (third form))))
               "HIV-PACKAGE-STATE-A")
         (append +after+ (list "COMMON-LISP-USER"))))
  t)

(defun run-top-level-wrappers-test ()
  "Which wrappers pass an IN-PACKAGE on to the next form, as measured."
  (ensure-package-state-fixture-packages)
  (let ((a "HIV-PACKAGE-STATE-A") (u "COMMON-LISP-USER")
        (inner (lambda (form) (first (fourth form)))))
    (check-package-state
     "two in one PROGN, the last wins"
     (package-state-source
      "(progn (in-package #:cl-user) (in-package #:hiv-package-state-b))")
     (list (append +after+ (list "HIV-PACKAGE-STATE-B"))))
    (check-package-state
     "PROGN inside PROGN"
     (package-state-source "(progn (progn (in-package #:cl-user)))")
     (list (append +after+ (list u))))
    (dolist (case (list (list "LOCALLY" "(locally (in-package #:cl-user) (inner-symbol))"
                              (list 1 (lambda (form) (first (third form))) a))
                        (list "MACROLET" "(macrolet () (in-package #:cl-user) (inner-symbol))"
                              (list 1 inner a))
                        (list "SYMBOL-MACROLET"
                              "(symbol-macrolet () (in-package #:cl-user) (inner-symbol))"
                              (list 1 inner a))))
      (destructuring-bind (label middle inside) case
        (check-package-state label (package-state-source middle)
                             (list inside (append +after+ (list u))))))
    (dolist (case '(("(:compile-toplevel :load-toplevel :execute)" t)
                    ("(:load-toplevel :execute)" t)
                    ("(:load-toplevel)" t)
                    ("(:compile-toplevel)" t)
                    ("(:execute)" nil)
                    ("()" nil)))
      (destructuring-bind (situations changes) case
        (check-package-state
         (format nil "EVAL-WHEN ~A" situations)
         (package-state-source
          (format nil "(eval-when ~A (in-package #:cl-user) (inner-symbol))"
                  situations))
         (list (list 1 inner a)
               (append +after+ (list (if changes u a))))))))
  t)

(defun run-tests ()
  (and (run-system-dependees-test) (run-cst-expression-package-context-test)
       (run-cst-expression-layout-context-test)
       (run-cst-expression-source-case-context-test)
       (run-cst-non-operator-list-layout-test)
       (run-toplevel-expression-insertion-context-test)
       (run-source-edit-tests)
       (run-nested-in-package-is-data-test)
       (run-package-effect-waits-for-next-form-test)
       (run-top-level-wrappers-test)))
