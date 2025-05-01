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
    (format nil ";; Playground for class ~a~%~%(in-package #:~a)~%~%"
            (symbol-name name) (package-name package))))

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
