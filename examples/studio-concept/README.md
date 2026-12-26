# Studio Scene and Playtest walkthrough

The expanded layout ships in the native Studio source. Run `make studio-lisp` from the engine checkout for the project chooser. To try the same editor on a copy of Courtyard with Gate A selected, run

```sh
sh native/lisp --script examples/studio-concept/run.lisp
```

The walkthrough opens a persistent working copy of Courtyard in `output/studio-concept-project/courtyard.json`. Saving the demo leaves the bundled example alone. Use **F4** on Scene to compare layouts while keeping your selection, draft and replay position.

## Find the right tool

The top row selects a workspace. The row below it shows the tools for the current task. Art, Audio and Code remember the last tool you used in this project.

| Workspace | Tools |
| --- | --- |
| Project | Projects, assets, changes, checks, actions, notes, handover, recovery and release |
| Interface | Window editor and running application |
| Scene | Edit, walk, takes, drafts and generators |
| Art | Layered drawings, animated sprites, tile stages, reference images and a shortcut to maps |
| Audio | Cue patterns, mixer and a shortcut to scores |
| Code | Lisp, game scripts, parameters, Studio console and API search |

A standalone scene opens Art on Sprites and Code on Game scripts. A Lisp project with a window opens Art on Drawings and Code on Lisp. Maps and scores live in the project asset library. The shortcuts filter that library and let you return to the tool you left.

## Try one edit

1. Select Gate A. Turn **Links** off and on. The pins locate its input and output. Click an **Event links** row to select that node. **Find a node** searches by name.
2. Look at **Speed** and **Color**. Gate A has a local speed. The source scene supplies its color. **Reset** beside Speed removes the override, and **Undo** restores it.
3. Enter `2` in Speed and press Enter. The full travel estimate becomes 0.50 s. Leave the scene unsaved and press **F6**.
4. Trigger Switch A, then Switch B. These controls directly activate the named switch, bypassing distance checks. Click the gate-open event to pause when the counter advances. Click a trace to inspect another tick. **Resume** continues from the end of the recording.
5. **F8** discards simulation state and returns to the edited draft. **Undo** restores the previous speed.

## Design choices

- Amber follows the selected object from the hierarchy through the viewport to the inspector. Blue shows active tools and navigation. Named inputs and outputs remain readable without relying on color.
- The inspector gives more room to instance settings, links and the effect of an edit. Expand **Moves with it** to see the engine consumers. At 1440 × 900 the viewport changes from 962 × 679 to 904 × 723. **Focus** hides both side panels for a 1440 × 723 viewport.
- Play uses the draft revision, recorded actor states and Studio’s existing seek operation. The switch, gate and counter display is specific to those actor kinds. The chart shows the first two gates on windows at least 740 pixels high. The event list keeps the latest 50 transitions visible for navigation.
- Widths below 1180 pixels and recorded pose playback use the compact Scene layout. Appearance switches between the light and dark themes. Pins show the first incoming link and the outgoing link. The inspector lists all direct links. Dense scenes can produce overlapping labels.

## Reproduce the comparison

```sh
SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy MESA_SHADER_CACHE_DISABLE=true \
  sh native/lisp --script examples/studio-concept/run.lisp --check
```

Open `output/studio-concept/compare.html` next to the four PNGs. It switches between the compact and expanded layouts of the native editor. The test uses the original example in memory, makes no project save, and checks search, selection, source navigation, override reset, undo, playback, event and trace seeking, and the narrower layouts.
