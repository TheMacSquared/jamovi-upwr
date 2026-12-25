"""Stage the same Lab client and pure Python server for Windows and macOS."""
from pathlib import Path
import shutil
import tempfile

lab = Path(__file__).resolve().parent
repo = lab.parent
client = repo / 'client/dist'
server = repo / 'server/jamovi/server'
for file in (client / 'index.html', client / 'resultsview.html',
             server / 'enginemanager.py', server / 'compute/functions.py',
             server / 'utils/latexify.py'):
    if not file.is_file():
        raise SystemExit(f'Missing {file}. Run npm run build in client first.')

# Use the host's jamovi.core, protobuf bindings and binary dependencies.
namespace = 'from pkgutil import extend_path\n__path__ = extend_path(__path__, __name__)\n'
target = lab / 'shared'
if target.is_symlink() or (target.exists() and not (target / '.lab-stage').is_file()):
    raise SystemExit(f'Refusing to overwrite an unmanaged directory: {target}')
with tempfile.TemporaryDirectory(dir=lab) as temp:
    root = Path(temp) / 'shared'
    shutil.copytree(client, root / 'client')
    shutil.copy2(repo / 'version', root / 'client/version')
    package = root / 'server/jamovi'
    # Keep the host's format handlers and any platform-specific modules.
    for name in ['compute', 'utils']:
        (package / 'server' / name).mkdir(parents=True)
    for folder in (package, package / 'server'):
        (folder / '__init__.py').write_text(namespace, encoding='utf8')
    for name in ['compute', 'utils']:
        init = (server / name / '__init__.py').read_text(encoding='utf8')
        (package / 'server' / name / '__init__.py').write_text(namespace + init, encoding='utf8')
    for name in ['enginemanager.py', 'compute/functions.py', 'utils/latexify.py']:
        shutil.copy2(server / name, package / 'server' / name)
    (root / '.lab-stage').write_text('LOS-stat Lab\n', encoding='utf8')
    old = Path(temp) / 'previous'
    if target.exists():
        target.rename(old)
    try:
        root.rename(target)
    except OSError:
        if old.exists():
            old.rename(target)
        raise
print(target)

