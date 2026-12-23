"""Start the LOS-stat server for Lab: own settings file, private control pipe."""
import functools
import os
import runpy
import sys

from aiohttp import web

if sys.platform == "win32":
    # The server reads sys.stdin to detect Lab shutdown. A synchronous read
    # blocks PeekNamedPipe in the Rlapack runtime inherited by child processes.
    sys.stdin = os.fdopen(os.dup(0), encoding="utf-8")
    with open(os.devnull, "rb") as null:
        os.dup2(null.fileno(), 0)

settings_file = os.environ.get("JAMOVI_LAB_SETTINGS")
if settings_file:
    # The server keeps settings.json in the directory of the installed
    # LOS-stat. Lab must not overwrite the settings of that program.
    from jamovi.server import session

    class LabBackend(session.FileSystemBackend):
        def __init__(self, *, settings_path):
            super().__init__(settings_path=settings_file)

        def read_settings_nowait(self):
            if not os.path.exists(settings_file):
                return {}
            return super().read_settings_nowait()

    session.FileSystemBackend = LabBackend

# On shutdown aiohttp waits up to a minute for each open document. Lab closes
# its documents first, so a connection still open then has nothing to finish.
web.AppRunner = functools.partial(web.AppRunner, shutdown_timeout=1)

runpy.run_module("jamovi.server", run_name="__main__", alter_sys=True)
