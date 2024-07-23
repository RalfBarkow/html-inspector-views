;;;; Views for Graphviz/cl-dot objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/standard)

(defview rendered (graph cl-dot:graph)
  (graphviz-view (thunk (with-output-to-string (s)
                          (cl-dot:print-graph graph
                                              :stream s
                                              :directed t)))
                 :title "Rendered"
                 :priority 1))
