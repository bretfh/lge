# Studio Scene and Playtest walkthrough

In Studio, open Courtyard and choose **Scene**. Use **F4** to compare layouts while keeping your selection, draft and replay position. The walkthrough uses an unsaved edit that you undo at the end.

## Find the right tool

The top row selects a workspace. The row below it shows the tools for the current task. Art, Audio and Code remember the last tool you used in this project.

| Workspace | Tools |
| --- | --- |
| Project | Projects, assets, changes, checks, actions, notes, handover and release |
| Interface | Window editor and running application |
| Scene | Edit, walk, takes, drafts and generators |
| Art | Layered drawings, animated sprites and tile maps |
| Audio | Scores |
| Code | Lisp, Studio console and API search |

Sprites, tile maps and scores are files of the project. Their tools show the asset library with that kind chosen.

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
