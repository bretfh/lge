---
name: lge-audio
description: Integrate sound, spatial emitters, score playback and mixing in LGE. Use for Studio voice edits, recorded takes, score arrangements, live playback, synchronization and export.
---

# Make a sound respond to an event

## Choose the playback lifetime

- For a simple synthesized cue in a canvas application use `canvas:tone`
  from an action or update. See `examples/snake/snake.lisp`.
- For a named effect, declare `audio:sound` with encoded clip bytes from
  `audio:file-octets` and a matching MIME type. Call `audio:play` at the
  triggering event. The interval is in milliseconds per source. Pass
  `:viewer` for private feedback. Repainting a view must not retrigger it.
- For continuous sound declare a looping clip. In `core:render` or
  `app:render-view`, call `audio:emit` with the same node-local ID while
  it should sound. Omit it on the next render to stop it. Check the
  listener from both sides and beyond the full-volume radius.
- Inspect `./lge help audio:level audio:play audio:emit`. Set levels by
  bus. Exercise the master mute while multiple sources overlap.

## Edit, listen and keep the result

1. In Studio's Audio workspace open Sounds. Keep the original recording
   and edit ranges, fades and layers nondestructively. Audition the loop
   seam. Compare a variation at matched loudness before adopting it.
   Check for circular layer references with `score:check-mix`.
2. In Scores, distinguish placement in beats from clip offsets and fades
   in seconds. Check tempo changes and pattern repeats. When capturing
   a take, audition the transition into and out of the chosen beat range.
3. For native interactive playback see
   `./lge help score:make-player canvas:music score:change-music`.
   Schedule part or section changes on the player's beat clock. Verify a
   transition near a loop boundary with `score:music-frames`.
4. SuperCollider playback needs scsynth and JACK or PipeWire. If using
   it, keep the editable instrument source. Freeze the approved result
   for playback without that service. Re-freeze after changes. WAV is
   available directly. OGG and FLAC encoding use FFmpeg.
5. For synchronized visuals, use Art → Films. Inspect
   `./lge help film:write-frames` to export a beat range to a new folder
   with its stereo mix. Compare a visible impact to its cue.

Listen to the actual project and exported audio. Check peak levels,
the quietest cue, simultaneous triggers, stop and restart. Verify play
with sound disabled. A dummy audio driver can test event delivery only.
Say when listening or hardware checks were unavailable.
