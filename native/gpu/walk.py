"""Bake the Lisp editor's default Walk material for the standalone player."""
import json
from pathlib import Path
import subprocess
import sys

root = Path(__file__).resolve().parents[2]
# Ask Lisp for the evaluated source strings so this follows changes in Studio.
studio = subprocess.run([
    "sh", "native/lisp", "--non-interactive",
    "--eval", "(asdf:load-system :lisp-graphics/studio)",
    "--eval", "(in-package #:lisp-graphics/studio/native)",
    "--eval", '(format t "~&LGE-WALK ~A~%" (json:stringify (vector *walk-vertex* *walk-fragment*)))',
], cwd=root, stdout=subprocess.PIPE, check=True)
payload = studio.stdout.decode().rsplit("LGE-WALK ", 1)[-1]
sources, _ = json.JSONDecoder().raw_decode(payload)
vs, fs = (s.encode() for s in sources)
subprocess.run([sys.executable, "-I", "-B", str(root / "native/gpu/bake.py"), "vulkan"],
               input=f"{len(vs)} {len(fs)}\n".encode()+vs+fs,
               stdout=subprocess.DEVNULL, check=True)
