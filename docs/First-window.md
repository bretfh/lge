# Make a window in LGE

Build a counter, drive it from the command line and turn it into a program.
Start with the [checkout and dependencies](../README.md#try-the-scene).
Run the following commands from the LGE checkout so that `cd ..` places the
project beside it. The other templates are `2d`, `3d`, `console`, `illustration`
and `blank`.

~~~sh
cd ..
./lge/lge new tally window
./lge/lge studio tally
~~~

The project starts with two files, `tally.asd` and `tally.lisp`.
In Studio, select **Start** on the canvas and open its handler. You’ll see the
method that prints `Hello from tally`. Choose **Run app** to try it.

## Count clicks

To turn that button into a counter, replace the generated `main` class and its
two methods in `tally.lisp`. Keep the package, stylesheet and `start` function.

~~~lisp
(defclass main (ui:component)
  ((total :initform 0 :accessor total)))

(defmethod ui:view ((self main))
  (ui:column
   (list (ui:button (format nil "Count ~D" (total self))
                    :id "start" :class "primary" :on-activate :start
                    :width 182 :height 42))
   :class "window" :stylesheet *styles* :align :center :justify :center
   :width :grow :height :grow))

(defmethod ui:handle-action ((self main) (action (eql :start)) event)
  (declare (ignore event))
  (incf (total self)))
~~~

The button sends `:start` each time it’s pressed. The handler changes the
count, and `ui:view` draws the new label. The button’s ID stays the same.
Close Studio to return to your shell. Two clicks should print
`"start" button "Count 2"`.

~~~sh
./lge/lge look tally click:start click:start controls
./lge/lge test tally
~~~

For a REPL with the libraries on its path, run `./lge/lge lisp`. Use
`./lge/lge help ui:button` to inspect a call or `./lge/lge help camera` to
search by topic.

## Build and test

From the same directory, build with SBCL and start the executable in
self-test mode. Use a fresh output directory for each build.

~~~sh
./lge/lge build tally tally-sbcl
./tally-sbcl/tally --self-test
~~~

To use [Miser](https://github.com/coalton-lang/miser), put the full distribution
on your `PATH` and install `patch`. Then use the same project.

~~~sh
./lge/lge build tally tally-miser --miser
./tally-miser/tally --self-test
~~~

The program runs without a Lisp installation. A command-line build uses native
libraries on the target machine. To distribute an application with its libraries,
build it in packaged Studio and use the **Release** page.

See the [Studio manual](Studio.org) for the designer, debugger and release
tools. [Designing applications in LGE](UI.org) explains the design decisions
behind the UI library.
