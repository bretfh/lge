"""Compile one LGE program. No shader source or asset names enter a shell."""
import os
import re
import subprocess
import sys
import tempfile
from pathlib import Path

# Existing declarations use scalar, vector or matrix uniforms, sometimes
# comma-separated. Reserve a whole std140 slot per column or array element.
uniform = re.compile(r'\buniform\s+(?:(?:lowp|mediump|highp)\s+)?(\w+)\s+([^;]+);')
sizes = dict(float=16, int=16, uint=16, bool=16, vec2=16, vec3=16, vec4=16,
             ivec2=16, ivec3=16, ivec4=16, mat2=32, mat3=48, mat4=64)


def translate(src, stage):
    fields, slots, names = [], [], []
    size = 0

    def declare(match):
        nonlocal size
        kind, group = match.groups()
        for declaration in group.split(','):
            match = re.fullmatch(r'(\w+)(?:\s*\[\s*(\d+)\s*\])?', declaration.strip())
            if not match:
                raise ValueError(f"Unsupported LGE uniform {declaration}")
            name, count = match.groups()
            if 'sampler' in kind and count is None:
                binding = len(slots)
                slots.append(f'layout(set={stage*2},binding={binding}) uniform {kind} {name};')
                names.append((name, -binding-1, int(kind.endswith('Array'))))
            else:
                stride = sizes[kind]
                n = int(count or 1)
                if not 1 <= n <= 1024 or size + n*stride > 16384:
                    raise ValueError("Uniform block exceeds 16 KiB")
                fields.append(f'layout(offset={size}) {kind} {declaration.strip()};')
                for i in range(n):
                    names.append((f'{name}[{i}]' if count else name, size + i*stride, 0))
                    size += stride
        return ''

    src = re.sub(r'/\*.*?\*/|//[^\n]*', ' ', src, flags=re.S)
    src = re.sub(r'(?m)^\s*#version[^\n]*', '', src)
    src = re.sub(r'\bprecision\s+\w+\s+\w+\s*;', '', src)
    src = uniform.sub(declare, src)
    src = re.sub(r'\bgl_VertexID\b', 'gl_VertexIndex', src)
    src = re.sub(r'\bgl_InstanceID\b', 'gl_InstanceIndex', src)
    if stage == 0:
        # Store the scene bottom row first, as required by graph textures,
        # scene readback and Walk. Invert once for the final display blit.
        src = re.sub(r'\bvoid\s+main\s*\(', 'void lge_vertex(', src)
        src += '\nvoid main(){lge_vertex();gl_Position.y=-gl_Position.y;gl_Position.z=(gl_Position.z+gl_Position.w)*0.5;}'
    header = ['#version 450', *slots]
    if fields:
        header += [f'layout(std140,set={stage*2+1},binding=0) uniform Stage{stage} {{', *fields, '};']
    return '\n'.join(header+['#line 1',src]), (size, len(slots), names)


# glslang assigns missing locations independently for each stage, even
# with -l. Walk exports two values its default fragment shader skips.
# Split declarations such as "out vec3 pos, colour;" and give both
# stages the same location for each named varying.
varying = re.compile(
    r'(?m)(?:^|(?<=[;}]))[ \t]*'
    r'(?P<qual>(?:(?:flat|smooth|centroid|noperspective)\s+)*)'
    r'(?P<io>in|out)\s+(?P<type>(?:(?:lowp|mediump|highp)\s+)?\w+)\s+'
    r'(?P<group>\w+(?:\s*,\s*\w+)*\s*);')


def match_varyings(vertex, fragment):
    locations = {}
    slot = 0

    def bind(match):
        nonlocal slot
        qual, direction, kind, group = match.groups()
        if direction != target:
            return match[0]
        result = []
        for name in map(str.strip, group.split(',')):
            if direction == 'out':
                locations[name] = slot
                columns = re.search(r'mat(\d)',kind)
                slot += int(columns[1]) if columns else 1
            if name not in locations:
                raise ValueError(f"Fragment input {name} has no matching vertex output")
            result.append(f'layout(location={locations[name]}) {qual}{direction} {kind} {name};')
        return ' '.join(result)

    target = 'out'
    vertex = varying.sub(bind, vertex)
    target = 'in'
    return vertex, varying.sub(bind, fragment)


def compile_pair(vs, fs, metal):
    with tempfile.TemporaryDirectory(prefix='lge-shader-') as tmp:
        inputs, layouts = [], []
        vertex, vlayout = translate(vs, 0)
        fragment, flayout = translate(fs, 1)
        sources = match_varyings(vertex, fragment)
        for code, layout, suffix in zip(sources,(vlayout,flayout),('vert','frag')):
            path = Path(tmp, 'program.' + suffix)
            path.write_text(code)
            inputs.append(path.name)
            layouts.append(layout)
        # Link both stages to validate types before either goes to SDL.
        subprocess.run(['glslang', '-V', '--auto-map-locations', '-l', *inputs],
                       cwd=tmp, stdout=sys.stderr, check=True, timeout=15)
        for suffix, (size, count, names) in zip(('vert','frag'), layouts):
            path = Path(tmp, suffix+'.spv')
            data = subprocess.check_output(['spirv-cross',str(path),'--msl','--msl-version','20100'],
                                           timeout=15) if metal else path.read_bytes()
            print(len(data),size,count,len(names))
            for name, offset, array in names:
                print(name,offset,array)
            sys.stdout.flush()
            sys.stdout.buffer.write(data)


if __name__ == '__main__':
    a, b = map(int, sys.stdin.buffer.readline().split())
    vertex = sys.stdin.buffer.read(a).decode()
    fragment = sys.stdin.buffer.read(b).decode()
    try:
        compile_pair(vertex,fragment,sys.argv[1]=='metal')
    except (ValueError, KeyError, OSError, subprocess.SubprocessError) as error:
        sys.exit(f"Shader compilation failed: {error}")
