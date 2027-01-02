# Working on LGE

Start with [AGENTS.md](AGENTS.md) for the engine and Studio conventions.
Run `./lge check check` for the repository checks. Add the suites that cover
your change, for example `./lge check widget page app-parity` for controls.

## Public API

LGE is preparing for 1.0. When adding a public call, choose the smallest
ASDF system that can load it. Document the arguments, units, return values,
side effects and failure cases that matter to a caller. Add an example
that runs using exported names from a separate package. The
[project help example](test/examples/project-help.lisp) shows how to
describe an extension without changing LGE's catalog.

Check the call with `./lge help --json PACKAGE:CALL` and search for the
task in Studio. Keep examples in tests and page guidance in
[the live guide](src/studio/guide.lisp). Regenerate the Studio manual
with `./lge lisp --script tools/manual.lisp`. Run
`./lge check api compatibility documentation guide skills` before sharing the change.

When a name, default, saved format or command output changes, include a
test using an existing consumer. Explain the migration and identify any
incompatibility. Use `./lge help --stable --json` to find the supported calls and
their owning systems. Other engine exports are experimental.

The [v1 baseline](test/fixtures/api-v1.sexp) records positional parameters,
keywords, defaults and operation descriptions as used by saved requests.
`./lge check compatibility` checks that file and loads each owning system in
a fresh process. Additive keyword arguments are allowed. A changed operation
fingerprint needs an explicit replay compatibility decision, even when
only the help text changed. Preserve existing entries for the 1.x series.

To propose additions, generate a candidate in a new file and compare it
with the reviewed baseline. Keep behavior examples in the test suite.

~~~sh
./lge lisp --non-interactive --load tools/api-baseline.lisp \
  --eval '(lge-api-baseline::write-snapshot "output/api-candidate.sexp")'
diff -u test/fixtures/api-v1.sexp output/api-candidate.sexp
~~~

## Tests and continuous integration

Run these commands **inside** the engine checkout. The Linux jobs in
[CI](.github/workflows/ci.yml) use the same [Common Lisp workflow](.dagger/main.lisp)
as `tools/workflow`. It needs Dagger 1.0, a running engine or Docker, and
[Misericorde](https://github.com/bretfh/misericorde) in `../misericorde`
or at `$MISERICORDE`.

| Command | What it checks |
| --- | --- |
| `./lge check` | All local suites. Add a suite name to narrow the run. |
| `tools/workflow check engine` | Engine tests on Debian. Also accepts `browser` and `studio`. |
| `tools/workflow miser` | Build Egg with Miser, then start the executable in a separate container. |
| `tools/workflow try` | Run packaged Studio, build an application with it and start that application. |

## Packaging Studio

[Release automation](.github/workflows/release.yml) builds Linux and macOS
archives. Use `tools/workflow release 1.0` for Linux or `tools/mac 1.0` on a Mac.
The [Guix channel](guix/lge/packages/) also provides `sbcl-lisp-graphics`,
`sbcl-lisp-graphics-sdl` and `lisp-graphics-embed`.
