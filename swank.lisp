;;;; Interface to swank or slynk
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

;;
;; Function name
;;

#+swank
(defun function-name (fn)
  (swank-backend:function-name fn))

#-swank
#+slynk
(defun function-name (fn)
  (slynk-backend:function-name fn))

;;
;; Source code location for functions (including generic)
;;

#+swank
(defun find-source-location (object)
  (swank-backend:find-source-location object))

#-swank
#+slynk
(defun find-source-location (object)
  (slynk-backend:find-source-location object))

;;
;; Callers
;;

#+swank
(defun find-callers (fn)
  (->> fn
       function-name
       swank-backend:who-calls
       (mapcar #'car)
       (remove-if-not #'symbolp) ;; only plain functions for now
       (mapcar #'symbol-function)))

;;;; Example 1

;; > (swank-backend:who-calls 'html-inspector-views::html-id)
;; ((INSPECT-ID
;;   (:LOCATION (:FILE "/home/hinsen/common-lisp/html-inspector-views/html.lisp")
;;    (:POSITION 2184)
;;    (:SNIPPET "(html-id \"inspect-\" object))

;; (defun action-id (thunk)
;;   (html-id \"action-\" thunk))

;; (defun object-ref (object &key (display nil display?))
;;   (let ((html-id (inspect-id object)))
;;     (html
;;       (:span :class \"inspector-inspect\"
;;              (html-represen")))
;;  (ACTION-ID
;;   (:LOCATION (:FILE "/home/hinsen/common-lisp/html-inspector-views/html.lisp")
;;    (:POSITION 2241)
;;    (:SNIPPET "(html-id \"action-\" thunk))

;; (defun object-ref (object &key (display nil display?))
;;   (let ((html-id (inspect-id object)))
;;     (html
;;       (:span :class \"inspector-inspect\"
;;              (html-representation
;;               (if display? (funcall display object"))))

;;;; Example 2

;; > (swank-backend:who-calls 'HTML-INSPECTOR-VIEWS/STANDARD:list-view)

;; A proper list:
;; 0: ((DEFMETHOD SLOTS (CLASS)) ..)
;; 1: ((DEFMETHOD USE-LIST (PACKAGE)) ..)
;; 2: ((DEFMETHOD DEPENDENCIES (QL-DIST:SYSTEM)) ..)
;; 3: ((DEFMETHOD PACKAGES ((EQL #<IMAGE {10056E8EE3}>))) ..)
;; 4: ((DEFMETHOD SYSTEMS ((EQL #<IMAGE {10056E8EE3}>))) ..)
;; 5: ((DEFMETHOD SYSTEMS (QL-DIST:RELEASE)) ..)
;; 6: (SYSTEM-FILE-LIST-VIEW ..)
;; 7: ((DEFMETHOD LOCAL-PROJECTS ((EQL #<QUICKLISP {10056E8DE3}>))) ..)
;; 8: (SYSTEM-FILENAME-LIST-VIEW ..)
;; 9: ((DEFMETHOD CALLERS (FUNCTION)) (:ERROR "Error: DEFINITION-SOURCE of function (FAST-METHOD CALLERS (FUNCTION)) did not contain meaningful information."))
;; 10: ((DEFMETHOD FEATURES ((EQL #<IMAGE {10056E8EE3}>))) ..)

