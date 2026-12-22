# SuperCollider in native Studio

**Only SuperCollider preview, WAV rendering and Freeze require
`scsynth` and its standard plug-ins.** Both editions of Studio can edit
patterns, play the native synth, open frozen cues and export Canvas games
without a server. Players need neither SuperCollider nor PipeWire.
The browser editor and JSCL client are unchanged.

## Try the mixer

Open the collider edition of Studio, then **LGE Studio → Sound**. Choose a cue
or create one and put notes on a few steps.

1. **Play pattern** auditions the native synth. **SuperCollider preview** plays
   one stereo pass with a three-second tail, respecting the current mute and
   solo settings. A preview makes no project files. Stop or cancel it to
   discard playback.
2. Adjust **Room** for the reverb mix, **Echo** for tempo-synced delays and
   **Width** for instrument panning. Preview again to hear the changes.
   These controls affect the SC mix only.
3. **Freeze** renders all parts, including muted ones. **Play frozen**
   checks exactly the stored loop. **Use live notes** switches that cue back.
   Changes to notes, tempo, instruments, levels, parts or SC mix settings
   automatically return the cue to native synthesis. Undo restores the edit
   and its previous recording.
4. In **Canvas**, run trusted code that calls `(music 0)` for the first cue.
   **Export Canvas** includes the selected recordings in the generated
   Miser player. Other cues and real-time effects use the native bank.

Each frozen cue costs roughly 1.8 MiB at 96 BPM. Its exact size is
`4 × 32 × floor(1440000 / BPM)` bytes. The player reads PCM directly from
the executable. Freeze only the cues worth that cost.

Keep the project's `audio/objects/` directory with the JSON files when moving
a project. Save As and Canvas export copy the referenced objects automatically.
A cue stores a lowercase SHA-256 key in `loop`. Missing or damaged media falls
back to native playback in Studio. Restore it and reload the Workshop, or
choose **Use live notes** before exporting. Unreferenced objects may still be
needed for recovery and undo. Studio leaves those objects in place.

## Build on Guix

From the engine root, run the following commands.

```sh
guix build -L guix sbcl-cl-collider-headless scsynth-headless
make studio-collider-release-check
LGE_PROJECT=/absolute/path/to/project.json output/lisp-distribution/lge-studio-collider-guix
```

`make studio-collider` builds and launches the Guix edition directly.
It prefers the configured Guix store server and its plug-ins. Its host,
fonts and libraries reference local store paths. If those paths were
collected, rebuild the editor. The [Guix module](../../../guix/lge2/packages/collider.scm)
builds the headless server and standard plug-ins, configures cl-collider
and delays plug-in unloading on SC 3.14.0 until nodes are destroyed.

## Use on a conventional Linux desktop

`make studio-collider-linux-package` produces
`output/lisp-distribution/lge-studio-collider-linux-x86_64`. Copy that
executable to an x86-64 Linux system with glibc 2.38 or newer and grant it execute permission.
See [Studio packaging](../../../STUDIO.org) for system libraries and graphics
requirements. The editor embeds SBCL, cl-collider, the mixer bank and a
Miser/SDL Canvas build kit. Install the distro's SuperCollider server and
standard plug-ins separately if you want to render new audio. Studio looks
for `scsynth` on absolute PATH entries. Restart Studio after installing it.

* `LGE_SCSYNTH=/absolute/path/to/scsynth` explicitly selects a server.
* `LGE_SC_PLUGINS=/absolute/path/to/plugins` overrides plug-in discovery.
* `LGE_SCSYNTH=off` disables SC. A missing or invalid override also disables it.

A server with missing plug-ins or a failed render reports an error and
leaves the previous cue intact. No live server, JACK connection, network
or audio hardware is required to render. To write a stereo WAV, use a
zero-based track number and a new output filename.

```sh
./lge-studio-collider-linux-x86_64 --render-cue project.workshop.json 0 preview.wav
```

## Implementation and tests

Trusted startup code registers the optional [renderer](../cue.lisp).
The [bank](score.lisp) uses cl-collider to encode SynthDefs and timed OSC
bundles. Each part feeds a stereo room with a limiter. A worker runs
`scsynth -N` with Linux memfd and procfs for score and output. The SDL
thread handles playback. Freezing warms the effects for one pass and
blends the loop seam over 10 ms. It saves 48 kHz stereo signed 16-bit PCM.
A render that finishes after another Workshop edit cannot replace that edit.

`make studio-collider-release-check` checks preview and stop, freezes a cue
in a disposable Guix project, then reopens it in the Linux editor in a
Guix FHS container without SC, a checkout or a compiler. It exercises the
SBCL preview and both Miser exports, compares their stereo samples and
checks mono downmix. Set `LGE_TEST_ROOT` to keep the exported test projects and audio.
Studio packages stay under `output/lisp-distribution/`.
`sh native/studio/collider/isolated-check` checks the Guix preview separately.
Test on the intended desktop distribution before redistribution.

`make studio-collider-live-check` is a separate workstation experiment for
a PipeWire JACK bridge with `pw-jack`. A short-lived loopback server meters
a sine internally while Lisp changes the gain. It makes no hardware connections.
