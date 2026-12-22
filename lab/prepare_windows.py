"""Compatibility entry point for older Windows build instructions."""
import runpy
from pathlib import Path

runpy.run_path(str(Path(__file__).with_name("prepare_shared.py")), run_name="__main__")
