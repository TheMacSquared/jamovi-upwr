
import os
import os.path
import errno
import re
import importlib
import logging
import stat
from tempfile import mkstemp

from collections import OrderedDict

from .exceptions import FileReadError
from .exceptions import FileWriteError

from . import omv
from . import blank
from .naming import make_unique


__all__ = ('FileReadError', 'FileWriteError')  # prevent flake whining F401


readers = OrderedDict()
writers = OrderedDict()

plugins = os.listdir(os.path.dirname(__file__))
plugins_py = list(filter(lambda x: x.endswith('.py'), plugins))
if len(plugins_py) > 0:
    plugins = plugins_py
    plugins = filter(lambda x: x != '__init__.py', plugins)
    plugins = map(lambda x: '.' + x[:-3], plugins)
else:
    plugins = filter(lambda x: x.endswith('.pyc'), plugins)
    plugins = filter(lambda x: x != '__init__.pyc', plugins)
    plugins = map(lambda x: '.' + x[:-4], plugins)

plugins = list(sorted(plugins))

for plugin in plugins:
    module = importlib.import_module(plugin, 'jamovi.server.formatio')
    if hasattr(module, 'get_readers'):
        module_readers = module.get_readers()
        module_readers = map(lambda x: (x[0], x), module_readers)
        readers.update(module_readers)
    if hasattr(module, 'get_writers'):
        module_writers = module.get_writers()
        module_writers = map(lambda x: (x[0], x), module_writers)
        writers.update(module_writers)


def read(project, path, prog_cb, settings, *, is_temp=False, title=None, ext=None):
    """Read a file into a project, creating the data set(s) it contains."""

    if title:
        project.title = title
    else:
        project.title, _ = os.path.splitext(os.path.basename(path))

    if ext is None:
        ext = os.path.splitext(path)[1].lower()
        if ext != '':
            ext = ext[1:]

    prog_cb(0)

    if path == '':
        blank.read(project)
    elif not os.path.exists(path):
        raise FileNotFoundError(errno.ENOENT, os.strerror(errno.ENOENT), None if is_temp else path)
    elif ext == 'omv':
        omv.read(project, path, prog_cb)
        if not is_temp:
            project.path = path
            project.save_format = 'jamovi'
    elif ext == 'omt':
        omv.read(project, path, prog_cb)
    else:
        dataset = project.add_dataset()
        _import(dataset, path, prog_cb, settings, ext)
        if dataset.has_weights:
            # single-table formats (i.e. .sav) can specify a weights
            # variable, which is represented in jamovi by a weights analysis
            weights_analysis = project.analyses.create(id=0, name='weights', ns='jmv')
            weights_analysis.set_weights(dataset.weights_name)

    for dataset in project.datasets:
        fix_column_names(dataset)
        dataset.setup()


def read_dataset(dataset, path, prog_cb, settings, *, ext=None):
    """Read a single-table file into a stand-alone data set (i.e. for import)."""

    if ext is None:
        ext = os.path.splitext(path)[1].lower()
        if ext != '':
            ext = ext[1:]

    prog_cb(0)

    if not os.path.exists(path):
        raise FileNotFoundError(errno.ENOENT, os.strerror(errno.ENOENT), path)

    if ext == 'omv' or ext == 'omt':
        # jUPWR: the backstage offers .omv/.omt for import, as 28.2 did
        omv.read(None, path, prog_cb, dataset=dataset)
    else:
        _import(dataset, path, prog_cb, settings, ext)

    fix_column_names(dataset)
    dataset.setup()


def _import(data, path, prog_cb, settings, ext):

    if ext is None:
        ext = os.path.splitext(path)[1].lower()[1:]

    if ext in readers:
        readers[ext][1](data, path, prog_cb, settings=settings)
    else:
        raise RuntimeError('Unrecognised file format')


def _current_umask():
    # read without changing it: os.umask() alone sets it process-wide, which
    # is not safe with saves running in threads
    try:
        with open('/proc/self/status') as status:
            for line in status:
                if line.startswith('Umask:'):
                    return int(line.split()[1], 8)
    except (OSError, ValueError):
        pass
    mask = os.umask(0o022)
    os.umask(mask)
    return mask


def write(project, path, prog_cb, content=None, cancelled=None):
    """Write beside the destination and publish only a complete, flushed file."""
    path = os.fspath(path)
    directory = os.path.dirname(os.path.abspath(path))
    fd, temp_path = mkstemp(prefix='.' + os.path.basename(path) + '.', suffix='.tmp', dir=directory)
    os.close(fd)
    try:
        ext = os.path.splitext(path)[1].lower()[1:]
        if ext == 'omv' or ext == 'omt':
            omv.write(project, temp_path, prog_cb, content, is_template=(ext == 'omt'))
        elif ext in writers:
            writers[ext][1](project.get_dataset(), temp_path, prog_cb)
        else:
            raise RuntimeError('Unrecognised file format')
        if os.path.exists(path):
            os.chmod(temp_path, stat.S_IMODE(os.stat(path).st_mode))
        elif os.name != 'nt':
            # jUPWR: mkstemp creates 0600; a new file gets the mode a plain
            # open() would (0666 & ~umask), so in Docker (root) the host user
            # can still read the file just saved
            os.chmod(temp_path, 0o666 & ~_current_umask())
        # jUPWR: on Windows os.fsync is _commit(), which needs a writable
        # descriptor; a read-only one fails with EBADF ("Bad file descriptor")
        with open(temp_path, 'r+b') as stream:
            os.fsync(stream.fileno())
        if cancelled is not None and cancelled.is_set():
            raise RuntimeError('Save cancelled')
        os.replace(temp_path, path)
        # The replace has committed. Directory flush is best-effort on filesystems
        # which do not support it; never report a committed save as a failure.
        if os.name != 'nt':
            try:
                fd = os.open(directory, os.O_RDONLY | os.O_DIRECTORY)
                try:
                    os.fsync(fd)
                finally:
                    os.close(fd)
            except OSError:
                logging.getLogger(__name__).warning('Unable to flush save directory', exc_info=True)
    finally:
        _remove_temp(temp_path)


def _remove_temp(path):
    # LOS-stat: the staging file takes on the mode of the document it replaces,
    # and Windows refuses to delete a read-only file. A file that can't be
    # removed is logged, so that the error reported is that of the save itself
    try:
        try:
            os.remove(path)
        except PermissionError:
            os.chmod(path, stat.S_IREAD | stat.S_IWRITE)
            os.remove(path)
    except FileNotFoundError:
        pass
    except OSError:
        logging.getLogger(__name__).warning('Unable to remove %s', path, exc_info=True)


def is_supported(path):
    ext = os.path.splitext(path)[1].lower()[1:]
    return (ext in ('omv', 'omt')
            or ext in readers
            or ext in ('pdf', 'html', 'htm'))


def fix_column_names(dataset):

    dataset = dataset._dataset

    column_names = map(lambda column: column.name, dataset)
    column_names = list(column_names)

    for i, name in enumerate(column_names):
        name = re.sub(r'[\s]+', ' ', name)
        column_names[i] = name.strip()

    for i, orig in enumerate(column_names):
        used = column_names[:i]
        if orig == '':
            orig = gen_column_name(i)
        else:
            orig = re.sub(r'`',   '_', orig)
            orig = re.sub(r'^\.', '_', orig)

        column_names[i] = make_unique(orig, used)

    for i, name in enumerate(column_names):
        column = dataset[i]
        if column.name != name:
            column.name = name
            column.import_name = name


def gen_column_name(index):
    name = ''
    while True:
        i = index % 26
        name = chr(i + 65) + name
        index -= i
        index = int(index / 26)
        index -= 1
        if index < 0:
            break
    return name


# def _should_embed(path):
#     import_cond = settings.get('embedCond')
#
#     if import_cond == 'never':
#         return False
#     elif import_cond == 'always':
#         return True
#     else:
#         m = re.compile(r'^\< ([1-9][0-9]*) ([KMB])b$', re.IGNORECASE).match(import_cond)
#         if m is None:
#             return False
#
#         num = int(m.group(1))
#         mul = m.group(2).upper()
#         if mul == 'K':
#             max_embed = num * 1024
#         elif mul == 'M':
#             max_embed = num * 1024 * 1024
#         elif mul == 'G':
#             max_embed = num * 1024 * 1024 * 1024
#         else:
#             max_embed = 0
#
#         return os.path.getsize(path) < max_embed
