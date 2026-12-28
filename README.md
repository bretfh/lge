# LGE

Make games, tools and windows in Common Lisp, and change them while they run.

One program runs in a window, in a browser or with no screen at all, from the same source.
**Studio** comes with it: an editor for windows, code, scenes, art and sound that works on any
Common Lisp system.

![Studio editing a scene](docs/studio.png)

## Start

~~~sh
git clone https://github.com/bretfh/lge && cd lge
./lge new harbor 3d     # or window, 2d, console, illustration, blank
./lge run harbor
./lge studio harbor     # open it in Studio
./lge build harbor      # a program that needs no Lisp
~~~

You need [ocicl](https://github.com/ocicl/ocicl), which fetches the Lisp libraries.
[Guix](https://guix.gnu.org) brings everything else. Without it, install SBCL, SDL3, Cairo, Pango,
glslang and SPIRV-Cross. The first run compiles for a few minutes.

## What a program looks like

A window is a class. Its view is drawn from its state, and an action changes the state.

~~~lisp
(defclass tally (ui:component) ((total :initform 0 :accessor total)))

(defmethod ui:view ((self tally))
  (ui:column (list (ui:label (format nil "~D fish" (total self)))
                   (ui:button "Catch one" :id "catch" :on-activate :catch))
             :padding 24 :gap 12))

(defmethod ui:handle-action ((self tally) (action (eql :catch)) event)
  (declare (ignore event))
  (incf (total self)))

(app:run (lambda () (make-instance 'tally)) :backend :sdl :title "Tally")
~~~

[Egg](examples/egg/egg.lisp) is a timer in 54 lines and [Snake](examples/snake/snake.lisp) a game
in 92. [Courtyard](examples/courtyard) is a 3D scene you can open in Studio.

## Learn it

- `./lge help` lists the commands. `./lge help camera` searches every call by word, and
  `./lge help ui:button` says what one does.
- The [manual](docs/Studio.org) covers every page of Studio, as does F1 inside it.
- Working with a coding agent? [AGENTS.md](AGENTS.md) points it at the skills.

## Give it to people

`./lge build` uses the libraries of your own computer. A program built in the packaged Studio carries
its libraries with it, and Studio's **Release** page makes the archive to hand out.

[Miser](https://github.com/coalton-lang/miser) makes much smaller programs, about 9 MB instead of 68.
Put `miser` on your `PATH` and use `./lge build harbor --miser`.

## Work on LGE

~~~sh
./lge check                   # every test, or name some: ./lge check engine
tools/workflow check engine   # the same in a clean Debian, as GitHub does
tools/workflow release 1.0    # Studio for Linux
tools/mac 1.0                 # Studio for macOS, on a Mac
~~~

`tools/workflow` needs [Dagger](https://dagger.io) and
[misericorde](https://github.com/bretfh/misericorde) beside this folder. A `v*` tag publishes both
Studios.

LGE is also a Guix channel, with `sbcl-lisp-graphics`, `sbcl-lisp-graphics-sdl` and
`lisp-graphics-embed`, for editors such as [Symacs](https://github.com/bretfh/symacs) that run
their own event loop.
