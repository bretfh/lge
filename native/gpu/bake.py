"""Compile the stage pairs requested by a build-time run into a C header."""
import io
import os
import contextlib
import sys
import json
sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
from shaders import compile_pair

size1, size2 = map(int, sys.stdin.buffer.readline().split())
vertex = sys.stdin.buffer.read(size1).decode()
fragment = sys.stdin.buffer.read(size2).decode()
data = io.BytesIO()
stream = io.TextIOWrapper(data, encoding='utf8')
with contextlib.redirect_stdout(stream):
    compile_pair(vertex, fragment, sys.argv[1]=='metal')
stream.flush()
binary = data.getvalue()
with open(os.environ['LGE_SHADER_HEADER'], 'a') as f:
    f.write('if (!strcmp(p->src[0],' + json.dumps(vertex) + ') && !strcmp(p->src[1],' + json.dumps(fragment) + ')) {\n')
    f.write('static const unsigned char bytes[]={' + ','.join(map(str,binary))+'};\n')
    f.write('*length=sizeof bytes; return bytes;}\n')
sys.stdout.buffer.write(binary)
