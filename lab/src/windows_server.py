"""Start the Windows server without passing its control pipe to R."""
import os
import runpy
import sys

# The server reads sys.stdin to detect Lab shutdown. A synchronous read
# blocks PeekNamedPipe in the Rlapack runtime inherited by child processes.
sys.stdin = os.fdopen(os.dup(0), encoding="utf-8")
with open(os.devnull, "rb") as null:
    os.dup2(null.fileno(), 0)

runpy.run_module("jamovi.server", run_name="__main__", alter_sys=True)
