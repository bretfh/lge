"""Translate the exact programs collected during the Linux package tests."""
import contextlib
import io
import json
import sys
from pathlib import Path
from shaders import compile_pair

seen = set()
prefix = 'if (!strcmp(p->src[0],'
middle = ') && !strcmp(p->src[1],'
decoder = json.JSONDecoder()
for header in sys.argv[1:]:
    for line in Path(header).read_text().splitlines():
        if not line.startswith(prefix):
            continue
        vs, pos = decoder.raw_decode(line, len(prefix))
        if not line.startswith(middle, pos):
            raise ValueError('Invalid vertex stage in ' + header)
        fs, pos = decoder.raw_decode(line, pos + len(middle))
        if line[pos:] != ')) {':
            raise ValueError('Invalid fragment stage in ' + header)
        if (vs, fs) in seen:
            continue
        seen.add((vs, fs))
        data = io.BytesIO()
        with io.TextIOWrapper(data) as stream, contextlib.redirect_stdout(stream):
            compile_pair(vs, fs, True)
            stream.flush()
            if data.getvalue().count(b'main0(') != 2:
                raise ValueError('Both MSL stages must have main0 entry points')
if not seen:
    raise ValueError('Missing shader pairs')
print('PASS translated', len(seen), 'shader pairs to Metal source')
