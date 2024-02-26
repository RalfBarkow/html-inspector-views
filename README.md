# html-inspector-views

Infrastructure for defining inspector views in terms of HTML snippets. Requires an inspector implementation that can use these views, such as [clog-inspector](https://codeberg.org/khinsen/clog-inspector).

This repository contains two systems:
 - `html-inspector-views` is a very small and zero-dependency system. It contains only
   what is required to define your own views.
 - `html-inspector-views/standard` contains views for objects that are part of the
   Common Lisp standard: numbers, symbols, lists, functions, etc.

Rule of thumb: Use `html-inspector-views` in systems that define views, use `html-inspector-views/standard` in inspector implementations.

Implementing a view requires two parts: a `defview` form that defines the view and documents it, and a `defmethod` form that provides an implementation for some class. See [basic.lisp](basic.lisp) for two examples.

A view contains four pieces of information:
 - a title, which is shown in the view's tab in an inspector pane
 - a priority, which is a number that defines the view's place in the pane (the views are
   simply sorted by priority)
 - an HTML snippet defining the view
 - an [Alist](https://lispcookbook.github.io/cl-cookbook/data-structures.html#alist) mapping HTML element ids starting with "object" to Lisp objects
 
Any HTML element in the view whose id has an entry in the Alist is associated with a mouse click action that inspects the object referenced in the Alist.
 

## License

GPL 3.0
