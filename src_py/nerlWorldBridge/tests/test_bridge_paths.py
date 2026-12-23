################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""The bridge finds the checkout from NERLNET_HOME, NERLNET_PATH or its own location."""

import os
import sys
import unittest
from unittest import mock

sys.path.insert(0, os.path.abspath(os.path.join(os.path.dirname(__file__), "..")))

import bridge  # noqa: E402


class DefaultNerlnetPathTests(unittest.TestCase):
    def _env(self, **values):
        env = {k: v for k, v in os.environ.items() if k not in ("NERLNET_HOME", "NERLNET_PATH")}
        env.update(values)
        return mock.patch.dict(os.environ, env, clear=True)

    def test_nerlnet_home_first(self):
        with self._env(NERLNET_HOME="/a/home", NERLNET_PATH="/a/path"):
            self.assertEqual(bridge.default_nerlnet_path_from_env(), "/a/home")

    def test_nerlnet_path_second(self):
        with self._env(NERLNET_PATH="/a/path"):
            self.assertEqual(bridge.default_nerlnet_path_from_env(), "/a/path")

    def test_own_checkout_last(self):
        with self._env():
            self.assertEqual(bridge.default_nerlnet_path_from_env(), bridge.default_nerlnet_path())
            self.assertTrue(os.path.isdir(os.path.join(bridge.default_nerlnet_path(), "src_py", "apiServer")))


if __name__ == "__main__":
    unittest.main()
