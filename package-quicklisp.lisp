;;;; Package definition
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(defpackage :html-inspector-views/quicklisp
  (:use :cl :html-inspector-views :html-inspector-views/standard)
  (:import-from :alexandria
   :if-let :when-let)
  (:import-from :arrows
   :-> :-<> :->> :-<>> :some-> :some->>)
  (:export #:*quicklisp*))
