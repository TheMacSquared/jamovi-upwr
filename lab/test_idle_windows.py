"""Backwards-compatible runner for the shared tests."""
from test_shared import IdleTests, SharedTests
import unittest

if __name__ == '__main__':
    unittest.main()
