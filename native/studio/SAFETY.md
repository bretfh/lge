# Native Studio saves and recovery

**Save a copy** in Projects copies the current scene draft and the saved Workshop into a new pair such as `reef.json` and `reef.workshop.json`. A project with no saved Workshop creates its sidecar on the first Workshop edit. Workshop controls save immediately. Use Ctrl+S to save a script or handler before copying.

Design projects also get a sibling `reef.ui/` directory. The copy retains the original ASDF system name, editable view, handlers, layout and exported Studio PNGs. Studio adjusts links to these images. Keep custom modules and other assets under version control. If copying fails midway, preserve the incomplete folder and retry with a fresh name.

Use the same folder to keep relative art references working. To move folders, preserve those relative paths by copying the referenced files too. Embedded assets, scripts, stages, tuning and music travel with the Workshop. Launcher hooks, history and external art files stay with the original.

**New project** and **Save a copy** require unused project, sidecar and recovery names. A sidecar left behind by itself is protected. If another editor changed the Workshop on disk, reopen the project before editing or copying it. Preserve any unsaved scene edits before reloading.

## Recover a Workshop

1. Open the project and select **Recovery** in LGE Studio. Use **Check for saved Workshop versions** to rescan.
2. Select a save by local time and content counts. Newest saves appear first.
3. Check the replacement confirmation and click **Continue**. Recovery stops Canvas preview, resets Workshop undo and redo, and leaves the scene alone. Preview recovered scripts only if you trust them.
4. To reverse the recovery, refresh the list and restore the displaced save.

The hidden sibling `.reef.workshop.recovery` stores up to eight distinct previous Workshop revisions. Recovery verifies the record and the on-disk revision again before replacement. This also works when the current Workshop contains malformed JSON. Invalid snapshots cannot be selected. A first save has no previous file to recover. Keep separate backups for scene files, external art and longer history.

Studio uses local directory locks and requires a filesystem with hard links for new files. Name creation is exclusive. If a paired save fails, Studio rolls back its incomplete sidecar when it still owns that file. A power loss between publishing two files can leave the sidecar alone. Preserve it and choose a fresh name for the next copy.

Run `make studio-ui-check` from the repository root to exercise save, conflict detection and recovery. Set `LGE_TEST_ROOT` to keep the test projects for inspection.
