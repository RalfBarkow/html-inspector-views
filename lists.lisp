;;;; View showing the elements of a list or vector
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defview items (object vector)
  (unless (zerop (length object))
    (enumerated-list-view (thunk object) :title "Items" :priority 5)))

(defview items (object cons)
  (unless (zerop (length object))
    (enumerated-list-view (thunk object) :title "Items" :priority 5)))

