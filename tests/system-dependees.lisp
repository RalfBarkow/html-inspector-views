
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

(defun run-source-edit-tests ()
  (flet ((find-defun
             (name code)
           (find
            name
            (html-inspector-views/standard:top-level-forms-of
             code)
            :key
            (lambda (candidate)
              (let ((sexp
                      (html-inspector-views/standard:s-exp
                       candidate)))
                (and
                 (consp sexp)
                 (eq 'defun
                     (first sexp))
                 (second sexp)))))))
    (let* ((source
             "(in-package #:cl-user)

(defun alpha () 1)

(defun beta () 2)
")
           (code
             (html-inspector-views/standard:parse-lisp-code
              source))
           (form
             (find-defun
              'cl-user::beta
              code))
           (cst
             (html-inspector-views/standard:cst-of
              form))
           (range
             (concrete-syntax-tree:source
              cst))
           (replacement
             "(defun beta () 3)")
           (new-source
             (html-inspector-views/standard:replace-cst-source
              code
              cst
              replacement))
           (new-code
             (html-inspector-views/standard:parse-lisp-code
              new-source)))
      (assert
       (string=
        (subseq source 0 (car range))
        (subseq new-source 0 (car range))))
      (assert
       (string=
        (subseq source (cdr range))
        (subseq
         new-source
         (+ (car range)
            (length replacement)))))
      (assert
       (equal
        '(defun cl-user::beta () 3)
        (html-inspector-views/standard:s-exp
         (find-defun
          'cl-user::beta
          new-code))))
      (assert
       (handler-case
           (progn
             (html-inspector-views/standard::replace-source-range
              source
              '(-1 . 0)
              "")
             nil)
         (error ()
           t))))

    (let* ((pathname
             (merge-pathnames
              (make-pathname
               :name
               (format
                nil
                "hiv-source-edit-~A"
                (symbol-name
                 (gensym "TEST-")))
               :type
               "lisp")
              (uiop:temporary-directory)))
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
                (stream
                 pathname
                 :direction :output
                 :if-exists :supersede
                 :if-does-not-exist :create)
              (write-string
               source
               stream))
            (let* ((code
                     (html-inspector-views/standard:parse-lisp-code
                      pathname))
                   (form
                     (find-defun
                      'cl-user::beta
                      code))
                   (new-code
                     (html-inspector-views/standard:replace-cst-source-in-file
                      pathname
                      code
                      (html-inspector-views/standard:cst-of
                       form)
                      "(defun beta () 3)"))
                   (persisted
                     (alexandria:read-file-into-string
                      pathname)))
              (assert
               (string=
                persisted
                (html-inspector-views/standard:source-of
                 new-code)))
              (assert
               (equal
                '(defun cl-user::beta () 3)
                (html-inspector-views/standard:s-exp
                 (find-defun
                  'cl-user::beta
                  new-code))))

              (ASSERT
               (HANDLER-CASE
                (PROGN
                 (HTML-INSPECTOR-VIEWS/STANDARD:REPLACE-CST-SOURCE-IN-FILE
                  PATHNAME NEW-CODE
                  (HTML-INSPECTOR-VIEWS/STANDARD:CST-OF
                   (FIND-DEFUN 'COMMON-LISP-USER::BETA NEW-CODE))
                  "(defun beta () 5")
                 NIL)
                (ERROR NIL T)))
              (ASSERT
               (STRING= PERSISTED (ALEXANDRIA:READ-FILE-INTO-STRING PATHNAME)))
              (with-open-file
                  (stream
                   pathname
                   :direction :output
                   :if-exists :supersede
                   :if-does-not-exist :error)
                (write-string
                 changed-source
                 stream))

              (assert
               (handler-case
                   (progn
                     (html-inspector-views/standard:replace-cst-source-in-file
                      pathname
                      new-code
                      (html-inspector-views/standard:cst-of
                       (find-defun
                        'cl-user::beta
                        new-code))
                      "(defun beta () 5)")
                     nil)
                 (error ()
                   t)))

              (assert
               (string=
                changed-source
                (alexandria:read-file-into-string
                 pathname)))))
        (when
            (probe-file pathname)
          (delete-file pathname)))))
  t)

(defun run-tests ()
  (and
   (run-system-dependees-test)
   (run-source-edit-tests)))
