"""Create a source test kit without copying any installed runtime."""
from pathlib import Path
import hashlib
import sys
import zipfile

lab = Path(__file__).resolve().parent
fixtures = Path(sys.argv[1]).resolve()
out = fixtures / 'LOS-stat-Lab-macOS-etap7.zip'
root = 'LOS-stat-Lab-macOS/'
files = {name: lab / name for name in (
    'Cargo.toml', 'Cargo.lock', 'tauri.conf.json', 'build.rs', 'test_shared.py',
    'run-macos.sh', 'MACOS.md', 'icons/icon.ico', 'icons/icon.png')}
for folder in ('src', 'shared'):
    for path in (lab / folder).rglob('*'):
        if path.is_file() and '__pycache__' not in path.parts:
            files[path.relative_to(lab).as_posix()] = path
files['LICENSE.md'] = lab.parent / 'LICENSE.md'
for name in ['Raport100.omv', 'pomiar.csv']:
    files[name] = fixtures / name
for key in ['shared/client/index.html', 'shared/server/jamovi/server/enginemanager.py',
            'shared/server/jamovi/server/compute/functions.py']:
    assert key in files
with zipfile.ZipFile(out, 'w', compression=zipfile.ZIP_DEFLATED) as z:
    for name, f in sorted(files.items()):
        if f.is_symlink() or f.suffix.lower() in {'.dll', '.exe', '.pyd', '.dylib', '.so', '.pyc'}:
            raise ValueError(f)
        info = zipfile.ZipInfo(root + name)
        info.create_system = 3
        info.external_attr = (0o100755 if name.endswith('.sh') else 0o100644) << 16
        data = f.read_bytes()
        if name.endswith('.sh'):
            data = data.replace(b'\r\n', b'\n')
        z.writestr(info, data, compress_type=zipfile.ZIP_DEFLATED)
with zipfile.ZipFile(out) as z:
    assert z.testzip() is None
    print(len(z.namelist()), 'files', out.stat().st_size, 'bytes')
digest = hashlib.sha256(out.read_bytes()).hexdigest()
out.with_suffix('.zip.sha256').write_bytes(f'{digest}  {out.name}\n'.encode())
print(digest)

