---
name: lge-deploy
description: Build, smoke-test and release an LGE application or game from the command line or Studio. Use for native executables, resource packaging, local release archives and delivery checks.
---

# Ship a project

Build from the intended ASDF system and its exported entry point. The
builder loads project code. Use a trusted checkout with saved changes,
a separate fresh output folder per build and an isolated test profile.
Ensure required assets are registered when the system loads so the
builder's `resource:pack` can include them.

## Choose the output

From the engine checkout, substitute the real project and output paths.

```sh
./lge test ../lantern
./lge build ../lantern ../lantern-build
```

The build prints the executable path. SBCL is the default. To request
Miser, pass `--miser` with a separate output folder. Use the printed path
even when the binary is inside a macOS application bundle.

For a local release archive and checksum, choose a version and a folder
that does not exist yet.

```sh
./lge release ../lantern 0.1.0 ../lantern-release
```

The release command builds again and prints the resulting paths. It
does not upload anything. Command-line builds can rely on native libraries
from the target system. For a build with bundled libraries, use packaged
Studio's Build and Release workflow. Preserve the full bundle layout.
Use browser mode for a live session. The release command targets native applications.

## Drive the same workflow from Lisp

Load `lisp-graphics/studio` and use `studio:open-project` on the folder.
For a build, `studio:export` returns a job. Use `provider:wait`, then
`provider:status`. For `:finished`, inspect `provider:result`. On failure
read the file named by `studio:build-log`. For a release use
`(studio:release project folder version)`. The Lisp call takes the folder
before the version.

## Verify delivery

- Run the actual executable outside the checkout. For unattended SDL
  startup use `SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy "$program" --self-test`
  with `program` set to its absolute path. This exercises startup briefly.
- Test a real first interaction, a required asset and a save or reopen
  when applicable. Check audio separately if the smoke test muted it.
- Verify the checksum against the archive. Unpack into a fresh folder and
  repeat startup there. Check `MANIFEST.txt`, `COMPONENTS.txt` and any
  `NOTICES.txt`. Resolve missing declarations and review the
  licenses for the code, fonts and media being distributed.
- Report the archive and executable paths, tested OS and architecture,
  remaining native dependencies and any untested targets. Build, signing,
  installation and publication are separate actions.
