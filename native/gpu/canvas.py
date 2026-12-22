"""Bake the Canvas player shaders from the declarations in its C host."""
import ast
import os
from pathlib import Path
import re
import subprocess
import sys

root = Path(__file__).resolve().parents[1]
src = (root/'canvas/main.c').read_text()
def stage(kind):
    group = src.split('shader(GL_'+kind+'_SHADER,', 1)[1]
    match = re.match(r'(\s*(?:"(?:\\.|[^"\\])*"\s*)+)\);', group)
    return ast.literal_eval('('+match[1]+')').encode()

v, f = stage('VERTEX'), stage('FRAGMENT')
os.environ['LGE_SHADER_HEADER'] = str(Path(sys.argv[1], 'programs.inc'))
Path(os.environ['LGE_SHADER_HEADER']).write_text('')
subprocess.run([sys.executable, '-I', '-B', str(root/'gpu/bake.py'), 'vulkan'],
               input=f'{len(v)} {len(f)}\n'.encode()+v+f,
               stdout=subprocess.DEVNULL,check=True)
