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
