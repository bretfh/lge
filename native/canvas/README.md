# Native canvas player

Studio and the offline player share `canvas.h`. A trusted project supplies its Miser simulation and assets. No project-specific drawing, input or game rules belong in this host.

## Packaging

In packaged Studio use **Game → Export trusted game**. The SBCL editor runs
the included Miser VM on the game scripts, strips the game image and
appends it to a prelinked SDL host. The player maps the executable and
reads sprites, scores and optional stereo recordings outside the Lisp heap.
The final 24 bytes hold the image offset, asset offset and LGECAN01 tag.
No server, Lisp installation or external assets are required to play.

For the same build from a checkout, use a fresh output folder.

~~~sh
native/studio/bake project.json project.workshop.json dist my-game
~~~

Legacy builds with game.mir and assets.h can still use the C linker directly.

```sh
native/canvas/package /path/to/build /path/to/dist my-game
/path/to/dist/my-game-guix --standby
/path/to/dist/my-game-guix --licenses
```

The Guix editor and source builds produce both targets. A Linux editor produces only the Linux target. Both formats embed the image, SDL3, sprites, scores and credits. The Guix build uses Guix library paths. The `-linux-x86_64` build uses the system loader and needs glibc 2.38 or newer, GLES, display and audio stack. The interactive window requires GLES 3. Audio is optional. Even headless replay needs the linked GLES library installed.

Interactive launches choose a seed from 1 through 999999. Pass `--seed N` for reproducibility. With `--standby`, the initial frame stays visible while SDL waits for the first button or key. No simulation or audio runs during this wait. The wake input is delivered to the game. Focus loss suspends play. F11 toggles fullscreen and M toggles audio. `--mute` skips opening audio.

## Reproduction

```sh
dist/my-game-guix --seed 127 --record inputs.txt
dist/my-game-guix --seed 127 --test inputs.txt --capture 0 reset.png --capture 30 second.png
dist/my-game-guix --test inputs.txt --seed 127 --expect HEX
```

Recording replaces the named file, writes one decimal input per tick and prints its seed separately. Use the same seed and build for replay. The trace omits pauses, timing and the initial reset. Headless `--test` reads a file or `-` for stdin, opens no window or audio device and reports the 64-bit FNV-1a hash of the last raw RGBA image. Replace `HEX` with that hash to assert the final image. An empty trace tests tick zero. A visual match alone cannot verify hidden simulation state. Repeat `--capture TICK PATH` to save selected 480×270 PNGs.

`--self-test` runs the actual SDL/GLES presenter for eight ticks. Combining it with `--standby` injects Space to exercise the wake path. Both test modes default to seed 1.

```sh
SDL_VIDEO_DRIVER=offscreen EGL_PLATFORM=surfaceless SDL_AUDIO_DRIVER=dummy dist/my-game-guix --self-test --standby
```

## Wire contract

The game runs at 30 Hz. Operation 0 resets with n=1, x=seed. Operation 13 supplies `x + (y << 9) + (buttons << 18)` as n. Top-left is (0,0), bottom-right is (479,269). Operation 20 returns a 65,536-byte vector containing one terminated frame. A press and release between steps still registers for one tick.

| Mask | Held input |
| ---: | --- |
| 1, 2, 4, 8 | Up, right, down, left via arrows or WASD |
| 16 | Space, Enter, Z or left click |
| 32 | Shift or right click |
| 64 | X or Tab |
| 128 | Escape |
| 256, 512 | Q or C, E or V |
| 1024 | Pointer in use |

Each operation begins with a byte. All coordinates and numeric parameters below use signed little-endian 16-bit words unless otherwise stated. Colors are four bytes in RGBA order. Each frame starts with opaque black. Invalid or truncated commands stop decoding. Keep within the fixed frame budget including the end byte.

| Op | Payload | Effect |
| ---: | --- | --- |
| 0 | Empty | End frame |
| 1 | x, y, width, height, color | Filled rectangle |
| 2 | x, y, end x, end y, color | Inclusive one-pixel line |
| 3 | x, y, sprite index, frame, scale, flip | Top-left sprite, positive integer scale. Flip bits 1 horizontal, 2 vertical |
| 4 | x, y, scale, color, byte length, ASCII bytes | Uppercase 5×7 glyphs with 6×8 advance. LF starts a line |
| 5 | song, voice, MIDI, gain | Last song selection wins. Up to 64 effects per frame. Song -1 stops music. MIDI 0 skips the effect |

Indices start at zero. Nonnegative sprite frames wrap. `assets.h` defines `sprites` as CanvasSprite entries with width, height, frame count, fps and a contiguous row-major array of RGBA32 frames, plus `songs` as LgeScore entries, `SPRITE_COUNT`, `SONG_COUNT`, `title` and `credits`. The Lisp side selects animation frames. The renderer is independent of wall-clock time.

For Studio, `canvas_draw` composites a frame, `canvas_cue` scans audio alone, and `canvas_process` draws and returns the cue together. Initialize CanvasAudio to zero, call `canvas_trigger` once per simulation step, then pull pairs of 48 kHz floats with `canvas_stereo`. A missing loop selects the native synth. An unchanged track continues playing. No cue keeps the current track. The effect bank supports voice 0–5, MIDI 1–127, gain 0–100.

## Frame and audio streams

With `--test`, choose one of the following streams. The report goes to stderr. Each stream starts at reset and includes one entry per subsequent tick.

* `--hashes` writes the tick and the image hash on each line for comparison with the Studio preview.
* `--video` sends raw RGBA frames at 480 by 270 and 30 fps to stdout.
* `--audio-stereo` sends 1,600 interleaved left/right float32 pairs per frame at 48 kHz, including frozen cues and native effects.
* `--audio` sends 1,600 downmixed mono float32 samples per frame, 48 kHz in host byte order. This is a deterministic offline mix. Device buffering in interactive playback can change timing.

To reproduce a player report inside Studio, open the Game tab, set the seed, run the trusted code, pause and load the recording. See [Canvas](../../STUDIO-CANVAS.org).
