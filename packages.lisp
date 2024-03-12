;;;; Views for packages
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defmethod text-representation ((object package))
  (-> object package-name str:downcase))

;;
;; Functions, macros, classes, values, plists
;;

(defview functions (package package)
  (when-let (function-symbols (symbols-satisfying #'(lambda (s) (and (fboundp (car s))
                                                                (not (macro-function (car s)))))
                                                  package))
    (lazy-html-view #'(lambda ()
                        (symbol-value-list function-symbols
                                           #'symbol-function))
                    :title "Functions"
                    :priority 1)))

(defview macros (package package)
  (when-let (macro-symbols (symbols-satisfying #'(lambda (s) (and (fboundp (car s))
                                                                  (macro-function (car s))))
                                               package))
    (when macro-symbols
      (lazy-html-view #'(lambda ()
                          (symbol-value-list macro-symbols
                                             #'symbol-function))
                      :title "Macros"
                      :priority 2))))

(defview classes (package package)
  (when-let (class-symbols (symbols-satisfying #'(lambda (s) (find-class (car s) nil))
                                               package))
    (lazy-html-view #'(lambda ()
                        (symbol-value-list class-symbols
                                           #'(lambda (s) (find-class s nil))))
                    :title "Classes"
                    :priority 3)))

(defview symbol-values (package package)
  (when-let (value-symbols (symbols-satisfying #'(lambda (s) (boundp (car s)))
                                               package))
    (lazy-html-view #'(lambda ()
                        (symbol-value-list value-symbols
                                           #'symbol-value))
                    :title "Values"
                    :priority 4)))

(defview plists (package package)
  (when-let (plist-symbols (symbols-satisfying #'(lambda (s) (symbol-plist (car s)))
                                               package))
    (lazy-html-view #'(lambda ()
                        (symbol-value-list plist-symbols
                                           #'symbol-plist))
                    :title "Plists"
                    :priority 5)))

(defun symbols-satisfying (predicate package)
  (remove-if-not predicate
                 (loop for s being each present-symbol of package
                       collect (multiple-value-list 
                                (find-symbol (symbol-name s)
                                             package)))))

(defun symbol-value-list (symbols object-fn)
  (let* ((references (make-accumulator))
         (sorted (sort symbols #'string< :key #'first))
         (external (loop for (s kind) in sorted
                         when (equal kind :external)
                           collect s))
         (internal (loop for (s kind) in sorted
                         when (equal kind :internal)
                           collect s)))
    (values (str:concat
             (symbol-list-section external "External" object-fn references)
             (symbol-list-section internal "Internal" object-fn references))
            (accumulator-items references))))

(defun symbol-list-section (symbols title object-fn references)
  (let ((rows
          (mapcar #'(lambda (s)
                      (markup:markup
                       (:tr (:td (markup:raw (clickable-element s references)))
                            (:td (markup:raw (clickable-element (funcall object-fn s)
                                                                references))))))
                  symbols)))
    (if rows
        (markup:markup
         (:details :open nil
                   (:summary title)
                   (:table :class "inspector-table"
                           (markup:raw (apply #'str:concat rows)))))
        "")))

;;
;; Unbound symbols
;;

(defview undefined (package package)
  (when-let (unbound-symbols
             (symbols-satisfying #'(lambda (sk)
                                     (let ((s (car sk)))
                                       (not (or (boundp s)
                                                (fboundp s)
                                                (find-class s nil)))))
                                 package))
    (lazy-html-view #'(lambda ()
                        (symbol-value-list unbound-symbols #'(lambda (s) "")))
                    :title "Undefined"
                    :priority 6)))

;;
;; The package's use-list
;;

(defview use-list (object package)
  (when-let ((view (-> object
                       package-use-list
                       (sort #'string< :key #'package-name)
                       items)))
    (setf (title view) "Use list")
    (setf (priority view) 7)
    view))
