# Canvas applications

Studio previews and exported games share the Lisp command stream, input
handling, Cairo drawing and mixer. The [application](application.lisp)
runs on the same SDL host as other LGE controls. Studio includes a saved
Common Lisp environment so a trusted board can be compiled without a checkout.

Use **Game → Export trusted game** or run this from the engine directory
with a fresh output folder. Only export scripts you trust. They run with
your local permissions.

~~~sh
native/studio/bake project.json project.workshop.json dist my-game
dist/my-game-guix --standby
~~~

Guix builds produce both executables. The Linux editor produces the Linux
executable. See the [runtime requirements](../miser/README.md#distribution).

Interactive launches choose a seed from 1 through 999999. Pass `--seed N` for reproducibility. With `--standby`, the initial frame stays visible while SDL waits for the first button or key. No simulation or audio runs during this wait. The wake input is delivered to the game. Focus loss suspends play. F11 toggles fullscreen and M toggles audio. `--mute` skips opening audio.

## Reproduction

```sh
dist/my-game-guix --seed 127 --record inputs.txt
dist/my-game-guix --seed 127 --test inputs.txt --capture 0 reset.png --capture 30 second.png
dist/my-game-guix --test inputs.txt --seed 127 --expect HEX
```

Recording replaces the named file, writes one decimal input per tick and prints its seed separately. Use the same seed and build for replay. The trace omits pauses, timing and the initial reset. Headless `--test` reads a file or `-` for stdin, opens no window or audio device and reports the 64-bit FNV-1a hash of the last raw RGBA image. Replace `HEX` with that hash to assert the final image. An empty trace tests tick zero. A visual match alone cannot verify hidden simulation state. Repeat `--capture TICK PATH` to save selected 480×270 PNGs.

`--self-test` runs the SDL application for nine frames. Combining it with `--standby` injects Space to exercise the wake path. Both test modes default to seed 1.

```sh
SDL_VIDEO_DRIVER=offscreen EGL_PLATFORM=surfaceless SDL_AUDIO_DRIVER=dummy dist/my-game-guix --self-test --standby
```

## Input and drawing

The game runs at 30 Hz. Each tick receives `x + (y << 9) + (buttons << 18)`. Top-left is (0,0), bottom-right is (479,269). RENDER-CANVAS returns a 65,536-byte vector containing one terminated frame. A press and release between steps still registers for one tick.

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
| 4 | x, y, scale, color, byte length, ASCII bytes | Monospace text drawn with the preview font |
| 5 | song, voice, MIDI, gain | Last song selection wins. Up to 64 effects per frame. Song -1 stops music. MIDI 0 skips the effect |

Indices start at zero. The application retains the sprite frames, palettes,
tracks and optional frozen recordings from the exported board.

## Frame and audio streams

With `--test`, choose one of the following streams. The report goes to stderr. Each stream starts at reset and includes one entry per subsequent tick.

* `--hashes` writes the tick and the image hash on each line for comparison with the Studio preview.
* `--video` sends raw RGBA frames at 480 by 270 and 30 fps to stdout.
* `--audio-stereo` sends 1,600 interleaved left/right float32 pairs per frame at 48 kHz, including frozen cues and native effects.
* `--audio` sends 1,600 downmixed mono float32 samples per frame, 48 kHz in host byte order. This is a deterministic offline mix. Device buffering in interactive playback can change timing.

To reproduce a player report inside Studio, open the Game tab, set the seed, run the trusted code, pause and load the recording.
