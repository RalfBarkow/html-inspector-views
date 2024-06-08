;;;; Views for FSet objects
;;
;;;; Copyright (c) 2024 Konrad Hinsen <konrad.hinsen@fastmail.net>

(in-package #:html-inspector-views/fset)

(defview items (object fset:bag)
  (unless (fset:empty? object)
    (list-view (thunk (fset:convert 'list object)) :title "Items" :priority 5)))

(defview items (object fset:map)
  (unless (fset:empty? object)
    (lazy-html-view :title "Items" :priority 5
      (html
        (:small :class "inspector-index"
                (fmt "~a items" (fset:size object)))
        (:table :class "inspector-table"
                (:tr (:th "Key") (:th "Value"))
                (fset:do-map (key value object)
                  (html
                    (:tr :class "inspector-inspect"
                         (:td (object-ref key))
                         (:td (object-ref value))))))))))

(defview items (object fset:seq)
  (unless (fset:empty? object)
    (enumerated-list-view (thunk (fset:convert 'vector object)) :title "Items" :priority 5)))

(defview items (object fset:set)
  (unless (fset:empty? object)
    (list-view (thunk (fset:convert 'list object)) :title "Items" :priority 5)))
