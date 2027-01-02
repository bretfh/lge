---
name: lge-assets
description: Manage LGE project resources, dependencies, imports, generated assets and provider jobs. Use for live rebuilds, revision conflicts, preserving edits and packing assets for release.
---

# Follow a resource from source to shipped program

## Register and inspect

Give artwork, sound and data stable project-specific names. Register the
source relative to its ASDF system using `lisp-graphics/resource`. For a
system named `harvest` with its own `art/field.png`, for example,

```lisp
(resource:register :harvest-field "art/field.png" :system "harvest")
```

Record known attribution and license in `:notes`. Reserve `:keep nil`
for files that the finished program can do without. Keep player saves
outside the resource tree. For a new format use `resource:register-kind`
with a reader and declare referenced names through `:needs`.

Inspect `./lge help resource:needs resource:uses resource:read-as`.
Follow both the inputs and consumers. Try an edited file with the kind
reader before publishing. In Studio use Assets → Review uses and inspect
names computed in code too. Compare the candidate before adopting it.
Files on disk lists stored versions and generated products.

## Rebuild without losing hand edits

- For a conversion from one source use `resource:from`. Keep its inputs
  and options explicit. Confirm the expected product with `resource:as`.
  Keep stable part IDs across reordering, renaming and regeneration.
- `resource:poll` notices disk changes. Subscribe once per owner using
  `resource:subscribe` and retain the callback for `resource:unsubscribe`.
  Apply changes on the application's thread through `app:post`. Check
  the owner is still active and the revision still applies.
- `resource:rebuild` returns a job. Compare `resource:revision` with
  `resource:published-revision` and inspect `resource:state` and
  `resource:problem` before reporting success. The last usable product
  may still be visible when a new build fails.
- For a longer operation ask `./lge help provider:operations provider:submit`.
  Inspect the connected provider's input and output contract. Submit
  a preview and follow `provider:status` off the UI thread. Read
  `provider:result` after success. Reject a stale result. In Generators
  review matched edits and any losses before accepting a replacement.
  Use `provider:cancel` for work you own that is no longer needed.

## Verify the result

Change one dependency and inspect its consumers. Try invalid input and
recover. Reopen the accepted source and check a hand edit, a referenced
part and its placement. For a packaged program, test from outside the
source tree with the original generator unavailable. See `lge-deploy`
for the build and release checks.
