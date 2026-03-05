;;;; Per-class playground code management
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; A generic package that returns the package in which playground code
;; for an object is evaluated by default. Defaults to the package in which
;; the object's class is defined, except if that package is CL, in which case
;; it is replaced by CL-USER.
;;

(defgeneric playground-package (object))

(defmethod playground-package ((object t))
  (playground-package-for-class (class-of object)))

(defun playground-package-for-class (class)
  (let* ((name (class-name class))
         (package (symbol-package name)))
    (if (system-package? package)
        (find-package "CL-USER")
        package)))

(defun system-package? (package)
  (member (package-name package)
          '("COMMON-LISP" #+sbcl "SB-KERNEL")
          :test #'equal))

;; Use generic playgrounds for all subtypes of string, all non-string vectors, etc.

(defmethod playground-package ((object string))
  (playground-package-for-class (find-class 'string)))

(defmethod playground-package ((object vector))
  (playground-package-for-class (find-class 'vector)))

(defmethod playground-package ((object array))
  (playground-package-for-class (find-class 'array)))

;;
;; A generic function that returns the initial playground
;; contents for an object. The default is a file that
;; contains just an in-package form for the class.
;;

(defgeneric initial-playground-content (object))

(defmethod initial-playground-content ((object t))
  (let* ((class (class-of object))
         (name (class-name class))
         (package (playground-package object)))
    (format nil ";; Playground for class ~a~%~%(in-package #:~a)~%~%~
                 ;; Inspect the package~%~
                 (find-package \"~a\")~%~%~
                 ;; Work with the slot values~%~
                 ~@[(with-slots (~{~a~^ ~}) *~%  )~%~]"
            (symbol-name name) (package-name package)
            (package-name package)
            (let ((*package* package))
              (->> object
                slot-names
                (mapcar #'prin1-to-string)
                (mapcar #'str:downcase))))))

;;
;; Compute the file name for persistent storage of the playground
;; code for the object's class. The file name is composed of a hash
;; plus a slug, both computed from the package-qualified class name.
;; This makes it both unique and human-readable.
;;

(defun playground-pathname (class)
  (-<> class
    playground-filename
    (str:concat <> ".lisp")
    (merge-pathnames (playground-cache-directory))))

(defun playground-filename (class)
  (let ((full-name (text-representation class)))
    (str:concat
     (str:substring 0 5
                    (sha1:sha1-hex (babel:string-to-octets full-name)))
     "-"
     (str:substring 0 30
                    (slug:slugify full-name)))))

(defun playground-cache-directory ()
  (-> (merge-pathnames #P".cache/html-inspector-views/"
                       (user-homedir-pathname))
      ensure-directories-exist))

;;
;; Store and retrieve the playground content for an object.
;;

(defun get-playground-content (object)
  (let* ((class (class-of object))
         (pathname (playground-pathname class)))
    (if (probe-file pathname)
        (alexandria:read-file-into-string pathname)
        (initial-playground-content object))))

(defun store-playground-content (object string)
  (alexandria:write-string-into-file string
                                     (-> object class-of playground-pathname)
                                     :if-exists :supersede))

;;
;; Evaluate a code selection in a playground
;;

(defun playground-eval (object position1 position2)
  (when-let (forms (playground-selection object position1 position2))
    (let ((results
            (loop for cst-form in forms
                  collect (let ((package (package-of cst-form))
                                (form (s-exp cst-form)))
                            (-> form
                                (add-object-bindings object package)
                                (eval-or-error package)
                                (tweak-result form))))))
      (if (null (cdr results))
          ;; only one result - unwrap
          (car results)
          ;; multiple results
          results))))

(defun playground-selection (object position1 position2)
  (let* ((content (get-playground-content object))
         (tlfs (top-level-forms-of (parse-lisp-code content)))
         (mfs? nil) (mfs nil))
    (dolist (form tlfs)
      (let* ((source (cst:source (cst-of form)))
             (start (car source))
             (end (cdr source)))
        (cond
          ((and (<= start position1)
                (>= end position2))
           ;; Selection or cursor is entirely within form
           (if (= position1 position2)
               ;; No selection -> plain cursor
               (return (list form))
               ;; Find subform that includes selection
               (return (-> form
                           (narrow-to-subform position1 position2)
                           list))))
          ((and (<= start position1)
                (>= end position1)
                (<= end position2))
           ;; Selection starts in form but goes beyond it
           ;; --> multi-form selection
           (setf mfs? t)
           (push form mfs))
          ((and mfs?
                (<= start position2)
                (>= end position2))
           ;; Last form of a multi-form selection
           (push form mfs)
           (return (reverse mfs)))
          ((and mfs?
                (>= start position2))
           ;; First form after a multi-form selection
           (return (reverse mfs)))
          (mfs?
           ;; Inside a multi-form selection
           (push form mfs)))))))

(defgeneric narrow-to-subform (form position1 position2)
  (:method ((form toplevel-form) position1 position2)
    (make-instance 'toplevel-form
                   :cst (narrow-to-subform (cst-of form) position1 position2)
                   :package (package-of form)))
  (:method ((form cst:cst) position1 position2)
    form)
  (:method ((form cst:cons-cst) position1 position2)
    (loop for item = form then (cst:rest item)
          while (cst:consp item)
          do (let ((subform (cst:first item)))
               (when (and (<= (car (cst:source subform)) position1)
                          (>= (cdr (cst:source subform)) position2))
                 (return subform)))
          finally (return form))))

(defun add-object-bindings (s-exp object package)
  (let ((star-symbol (intern "*" package)))
    `(let ((,star-symbol ,object))
       ,s-exp)))

;; For forms such as defvar, return the value for inspection
;; rather than the symbol.
(defun tweak-result (value form)
  (if (and (consp form)
           (consp (rest form)))
      (let ((first (-> form first))
            (second (-> form second)))
        (if (and (symbolp second) (eq value second))
            (check-for-def-form value first)
            value))
      ;; Definitely not a def... form
      value))

(defun check-for-def-form (value first)
  (case first
    ((defvar defparameter defconstant)
     (symbol-value value))
    ((defun defgeneric defmethod) (symbol-function value))
    ((defclass) (find-class value))
    (otherwise value)))

;;
;; Code evaluation with error and stack trace display
;;

(defclass eval-error ()
  ((condition :initarg :condition)
   (stack :initarg :stack)
   (form :initarg :form)))

(defun eval-or-error (form package)
  (handler-case (let ((*package* package)) (eval form))
    (error (c) (make-instance 'eval-error
                              :condition c
                              :stack (truncate-stack (dissect:stack)
                                                     '(eval-or-error playground-eval))
                              :form form))))

(defun truncate-stack (stack fn-symbols)
  (loop for item in stack
        until (member (dissect:call item) fn-symbols :test #'eq)
        collect item))

(defmethod html-representation ((object eval-error) &optional id)
  (let ((error (slot-value object 'condition)))
    (html (:span :class "inspector-error"
                 (:i (esc (-> error type-of symbol-name str:downcase))
                     (esc ": "))))
    (html-representation error id)))

(defview 👀error (error eval-error)
  (👀error-message (slot-value error 'condition)))

(defview 👀stack (error eval-error)
  (-> (slot-value error 'stack)
      👀items
      (rename :title "Stack" :priority 3)))

(defview 👀restarts (error eval-error)
  (-> (slot-value error 'condition)
      dissect:restarts
      👀items
      (rename :title "Restarts" :priority 5)))
