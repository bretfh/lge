(defpackage #:lge2/ui/widget
  (:use #:cl)
  (:local-nicknames (#:d #:lge2/data)
                    (#:registry #:lge2/gl/registry))
  (:documentation "What a widget is: a tag, a list of props declared once, and
children.

ONE LIST IS THE WHOLE IDEA. A widget declares its props in exactly one place and
everything else is derived from that list: the constructor's lambda list, which
is closed and therefore refuses a prop nobody declared; the reader per prop,
which is a function and therefore refuses a name nobody declared; and the
registry, which is what lets a test walk every prop and ask whether anything
reads it. ~/git/cl/lge got the first two right and had no third, so its thirty
prop vocabulary was transcribed by hand into %APPLY-STYLE and nothing anywhere
compared the two lists. A prop added to one and forgotten in the other
serialised perfectly and did nothing at all. See lge2/test/widget, which asserts
that every prop in this registry is read by the files that lay out and draw.

NOT THE DOM AND NOT CSS. There is no browser here to defer to, so the values are
Lisp -- pixels are numbers, directions and alignments are keywords, colours are
four numbers -- and lge2/ui/layout does the layout with the font metrics that
are already in this image. CSS strings would be a notation for a layout engine
that is not present.

ON AND ARG ARE HOW A WIDGET BECOMES A BUTTON, and nothing else in the tree is
pressable. A widget that names a message can be found by a hit test; every other
widget is scenery. That is lge's arrangement and it is right: clickability is
opt-in, so a panel cannot swallow a press by accident.

POINTER IS HOW A WIDGET DECLINES THE MOUSE. A layer stretched over the whole
viewport to position one menu inside it would otherwise be a button covering the
screen the moment somebody gave it an ON. :NONE says it is not. It is per widget
and not inherited, because there is no overlapping here for a decline to fall
through to: what a declining layer is for is letting its own children stay
pressable, which inheritance would take away.

CHILDREN IS NOT A PROP. It is the tree's shape rather than a value on a node,
and keeping it out of the list means the registry is exactly the vocabulary a
drawing side has to cover.")
  (:export #:defwidget #:widgets #:props-of #:own-props-of #:reader-of
           #:declaredp #:sharedp #:+props+
           #:node #:nodep #:node-tag #:node-props #:node-children #:prop
           #:widget-id #:widget-dir #:widget-gap #:widget-pad #:widget-w
           #:widget-h #:widget-align #:widget-justify #:widget-bg #:widget-fg
           #:widget-on #:widget-arg #:widget-pointer
           #:box #:label #:image
           #:label-text #:label-size #:label-wrap
           #:image-pass #:image-region))
(in-package #:lge2/ui/widget)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter +props+
    '(id dir gap pad w h align justify bg fg on arg pointer)
    "The vocabulary every widget carries, and the only place it is written down.

Small on purpose. This is a box model and not flexbox: a direction, a gap, a
padding, a size that is a number or :GROW, an alignment on each axis, two
colours, a message and its argument, and whether the mouse is taken. Everything
a menu needs and nothing that would want a second layout engine.

EVAL-WHEN because DEFWIDGET expands against this list. lge wrote its vocabulary
out literally inside its macro to dodge exactly this, which is why the list
could be transcribed a second time without anything noticing.")

  (defun sharedp (prop)
    "Whether PROP is in the shared vocabulary, BY NAME AND NOT BY IDENTITY.

A game writes DEFWIDGET in its own package, so its prop symbols are its own, and
two symbols spelled the same are two different symbols. It is the NAME that has
to be unique, because a lambda list matches a keyword argument by name: a
declaration carrying both its own GAP and the shared one would be two parameters
answering to :GAP, and the DEFUN would be an error about a duplicate nobody
wrote.

Beside +PROPS+ inside the EVAL-WHEN, because DEFWIDGET calls it while it is
expanding and a function defined later in this file is not there yet."
    (and (find (symbol-name prop) +props+ :key #'symbol-name :test #'string=) t)))

(defvar *widgets* (d:table))

(defstruct (node (:constructor %node (tag props children)))
  "One widget in a tree: what it is, what it carries, and what is inside it.

PROPS is a plist keyed by the declaration's own symbols, so a reader is a GETF
and nothing anywhere spells a prop as a string. TAG is a string because it is
what a laid-out tree is dispatched on and what a registry is keyed by."
  (tag "" :type string)
  (props '() :type list)
  (children '() :type list))

(defun nodep (x)
  "Whether X is a widget node.

DEFSTRUCT NAMES THIS NODE-P AND THE PACKAGE PROMISED NODEP, which is the spelling
every other predicate in this tree uses -- LARGEP, HASP, EMPTYP, MAPP. The export
was written and the function was not, so a caller reaching for it got an
undefined function out of a package that says it has one. Spelled here rather
than by renaming the export, because the name in the export list is the right
name and the generated one is an accident of DEFSTRUCT."
  (node-p x))

(defun prop (node name)
  (getf (node-props node) name))

(defmacro %shared-readers ()
  "A reader per shared prop, from the same list the constructors are built from."
  `(progn
     ,@(loop :for p :in +props+
             :collect `(defun ,(intern (concatenate 'string "WIDGET-"
                                                    (symbol-name p)))
                           (node)
                         (prop node ',p)))))

(%shared-readers)

(defun %register (tag props)
  (d:keep! *widgets* tag props)
  (registry:changed :widget tag)
  tag)

(defun widgets ()
  (sort (d:keys (d:all *widgets*)) #'string<))

(defun declaredp (tag)
  (and (d:at (d:all *widgets*) tag) t))

(defun props-of (tag)
  "Every prop the widget called TAG carries, shared vocabulary first."
  (or (d:at (d:all *widgets*) tag)
      (error "no widget called ~a is declared; there are ~{~a~^ ~}"
             tag (widgets))))

(defun own-props-of (tag)
  (nthcdr (length +props+) (props-of tag)))

(defun reader-of (tag prop)
  "The function that reads PROP off a widget of TAG.

Derived and not looked up, so a test can ask for the reader of every prop in the
registry without a table pairing the two. A shared prop reads through WIDGET-;
a widget's own prop reads through its own tag, which is what keeps LABEL-TEXT
from being answerable by a box, and lands in the package the prop was written
in, which is where DEFWIDGET put it."
  (if (sharedp prop)
      (intern (concatenate 'string "WIDGET-" (symbol-name prop))
              (find-package '#:lge2/ui/widget))
      (intern (concatenate 'string (string-upcase tag) "-" (symbol-name prop))
              (symbol-package prop))))

(defmacro defwidget (name &rest own)
  "Declare NAME as a widget carrying OWN on top of the shared vocabulary.

What comes out is a constructor taking one keyword per prop plus :CHILDREN, a
reader for each of OWN, and a registry entry naming the whole list. The lambda
list is closed, so a prop that was not declared is a compile-time warning and a
run-time error rather than a key that serialises and is never read.

A widget may not redeclare a shared prop. Two readers answering one plist entry
would be two names for one thing with nothing saying they are the same, which is
how a vocabulary starts drifting."
  (let ((tag (string-downcase (symbol-name name)))
        (all (append +props+ own)))
    (dolist (p own)
      (when (sharedp p)
        (error "widget ~a declares ~a, which every widget already carries. ~
                Drop it, or name it something this vocabulary has not got"
               tag p)))
    `(progn
       (defun ,name (&key ,@all children)
         (%node ,tag
                (list ,@(loop :for p :in all :append (list `',p p)))
                children))
       ,@(loop :for p :in own
               :collect `(defun ,(intern (concatenate 'string
                                                      (symbol-name name) "-"
                                                      (symbol-name p)))
                             (node)
                           (prop node ',p)))
       (%register ,tag ',all)
       ',name)))

(defparameter +primitives+ '("box" "label" "image")
  "The three widgets this engine ships, and what each is for.

A BOX is layout and a background: a direction, a gap, a padding and a colour. A
panel is a box, a row of buttons is a box, and a button is a box that named a
message. There is no button widget and there is no panel widget, because either
would be a box with a name on it and a second place to change when a box changes.

A LABEL is text. TEXT is what it says, SIZE is what one line is to be in target
pixels -- NIL for the font's own -- and WRAP breaks it to the width the label
was offered. The engine measures it: lge2/gl/font has the advances, so a label's
size is a sum rather than a guess, which is the thing a server laying out DOM
text cannot do.

An IMAGE is a rectangle of a texture. PASS names the pass that draws it, because
a pass is what binds a texture and the tree is the only place that knows which
picture this is; REGION is (u0 v0 u1 v1) and defaults to the whole sheet. An
image has no natural size and takes the W and H it is given.

lge got by with seven widgets and used three, and its other four -- a bar, a
grid, a feed, a slot -- are all compositions of these plus a game's own
DEFWIDGET.")

(defwidget box)

(defwidget label text size wrap)

(defwidget image pass region)
