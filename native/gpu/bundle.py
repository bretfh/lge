"""Copy the native tools and relocate their non-system dylibs before signing."""
from pathlib import Path
import plistlib
import shutil
import subprocess
import sys

root = Path(sys.argv[1])
frameworks = root/'Frameworks'
copied = {}

def output(*cmd):
    return subprocess.check_output(cmd, text=True).splitlines()

def run(*cmd):
    subprocess.run(cmd, check=True)

def include(src, dst):
    src = Path(src).resolve(strict=True)
    if dst in copied:
        if copied[dst] != src:
            raise ValueError(f"Two libraries named {dst}")
        return
    copied[dst] = src
    shutil.copyfile(src, dst)
    dst.chmod(0o755)
    location = '@loader_path/' if dst.parent == frameworks else '@loader_path/../Frameworks/'
    identity = output('otool', '-D', src)[1:] if dst.parent == frameworks else []
    if identity:
        run('install_name_tool','-id','@rpath/'+dst.name,dst)
    for line in output('otool','-L',src)[1:]:
        name = line.strip().split(' (compatibility version')[0]
        if name in identity or name.startswith(('/usr/lib/', '/System/Library/')):
            continue
        dep = Path(name.replace('@loader_path',str(src.parent)))
        if name.startswith('@rpath/'):
            paths = output('otool','-l',src)
            search = [paths[i+2].strip()[5:].split(' (offset')[0]
                      for i,v in enumerate(paths) if v.strip()=='cmd LC_RPATH']
            candidates = [Path(p.replace('@loader_path',str(src.parent)))/name[7:]
                          for p in search + ['/opt/homebrew/lib', '/usr/local/lib']]
            dep = next((p for p in candidates if p.is_file()),dep)
        include(dep,frameworks/dep.name)
        run('install_name_tool','-change',name,location+dep.name,dst)
    run('codesign','--force','--sign','-',dst)

for tool in ('sbcl','glslang','spirv-cross'):
    include(shutil.which(tool), root/'MacOS'/tool)
for source in sys.argv[2:]:
    include(source, frameworks/Path(source).name)
with (root/'Info.plist').open('wb') as file:
    plistlib.dump(dict(CFBundleExecutable='Studio', CFBundleName='LGE Studio',
                       CFBundleIdentifier='org.lge.studio', CFBundlePackageType='APPL',
                       CFBundleVersion='1', NSHighResolutionCapable=True), file)
