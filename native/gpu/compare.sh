#!/bin/sh
# Compare the development compiler path to the packaged shader cache.
set -eu
out="${LGE_TEST_DIR:?run via make or sbcl --script native/test-run.lisp}"
export SDL_VIDEO_DRIVER=offscreen SDL_AUDIO_DRIVER=dummy MESA_SHADER_CACHE_DISABLE=true
export LGE_STUDIO_PLUGIN="$PWD/native/gpu/compare.lisp"
export LGE_PROJECT="$PWD/examples/courtyard/project.json"
LGE_RESULTS="$out/source" sh native/lisp --script native/studio/start.lisp
LGE_RESULTS="$out/saved" output/lisp-distribution/lge-studio-guix
cmp "$out/source.png" "$out/saved.png"
echo "PASS source and packaged Studio have identical full-frame captures"
