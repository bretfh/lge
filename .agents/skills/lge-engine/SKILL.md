---
name: lge-engine
description: Maintain LGE or Studio itself, its public Common Lisp API, host implementations, test suites and release tooling. Use for engine changes. Project extensions belong in the project's own ASDF systems.
---

# Maintain LGE and Studio

Start with the public behavior to preserve. Find the current contract
through `./lge help`, inspect the affected implementation and consumers,
then reproduce a bug with a failing test. Keep project-specific rules in
their own project. Studio should use the same public UI, project and
application APIs as its users.

## Place a change

| Responsibility | Start here |
| --- | --- |
| System boundaries and independent loads | `lisp-graphics.asd`, `test/api.lisp` |
| Lifecycle, input and hosts | `src/core.lisp`, `src/app.lisp`, `src/app/` |
| Controls, layout and drawing | `src/ui/`, `src/canvas.lisp`, `src/render.lisp` |
| World and resource data | `src/scene/`, `src/resource.lisp` |
| Window and GPU | `src/app-sdl.lisp`, `src/window/`, `src/sdl/`, `src/gpu/` |
| Browser host, client and server | `src/app-browser.lisp`, `src/client/`, `src/serve/` |
| Source edits and project history | `src/builder/`, `src/studio/` |
| Studio pages and contextual help | `src/studio/app/`, `src/studio/guide.lisp` |
| Shell and API discovery | `tools/lge.lisp`, `src/help.lisp`, `tools/help.lisp` |
| Packaging and delivery | `src/packaging.lisp`, `src/deploy.lisp`, `tools/miser/` |

## Keep the API discoverable

Use `./lge help --stable --json` for calls covered by the reviewed
baseline. Preserve supported behavior and demonstrate compatibility with
existing project data and recorded operations. See CONTRIBUTING.md for
the baseline review process.

- Choose the narrowest system that owns the behavior. Verify its load
  independently. Avoid bringing Studio, a window or a network server into
  code that previously ran without them.
- Prefer methods on an existing CLOS generic to flags or dispatch by kind.
  Check callers before changing a signature, default or saved representation.
  Add readers for historical formats only when requested.
- Use Common Lisp and the existing vocabulary, including “color” except for
  established client or file spellings. Keep packages named for their paths.
  In `src/` use ASCII, no comments, a maximum of 400 lines per file and
  concise docstrings for exported calls. Pin Lisp libraries in `ocicl.csv`
  with `ocicl install NAME` when adding a dependency.
- Explain arguments, units, return values, ownership and failure modes where
  they change a caller's decisions. Put a working example in the relevant
  tests. Check both the exact public name and a topic a newcomer would try
  with `./lge help`. Keep contextual guidance in sync with visible changes.

## Verify the affected boundary

| Change | Checks |
| --- | --- |
| Every engine change | `./lge check check` |
| Public names, systems or docstrings | `./lge check api compatibility documentation` |
| UI and host behavior | `./lge check widget page app-parity` |
| Window, SDL or Studio | `./lge check studio` |
| Browser client or server | `./lge check browser` |
| Agent workflows | `./lge check skills` |
| Export and archives | `./lge check export packed release` |

`test/run.lisp` lists suites and individual tests. Add a standalone test
there. Run fixtures via the test that loads them. Use a fresh
`LGE_TEST_ROOT` directory to keep logs and pictures. Preserve existing
compiled caches and other sessions. Confirm UI parity across SDL and
browser, and check headless behavior where applicable.

For the CI environment and packaging Studio itself, see
[Contributing](../../../CONTRIBUTING.md). Report the checks run and any
compatibility or platform gaps.
