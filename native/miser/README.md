# Building with Miser

Miser is another Common Lisp for the same code. It makes small programs without
SBCL. Nothing in a project changes for it.

~~~sh
./lge build harbor --miser
harbor-build/harbor-guix --self-test
~~~

`harbor-guix` uses the libraries of the Guix profile it was built in.
`harbor-linux-x86_64` uses the system's: SDL3, libffi, libgcc, Vulkan, Cairo, Pango
and fonts. No Lisp or compiler is needed to run either.

The first build needs x86-64 Linux with Guix and Git, and a Miser checkout at
`../miser` or `MISER_SRC` that has the commit pinned in [bootstrap](bootstrap). It
builds Miser with threads, gray streams and libffi under `output/miser-cl/`, and an
image with the engine under `output/kit/`. The [library ports](libraries.patch) change
copies of the dependencies there and leave the installed ones alone.

`LGE_LISP=miser ./lge lisp -i` starts Miser with the engine on its path. Resources
registered with `resource:register` go into the program. A file that a running program
opens by path has to be there. Random numbers repeat within one Lisp, not across two.
