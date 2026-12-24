################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
A fake ApiServer for end-to-end tests of NerlWorld against a real bridge process
(src_rs/nerl_world remote controller tests). The bridge loads it only with the
test hook: NERLWORLD_BRIDGE_TESTING=1 and NERLWORLD_BRIDGE_API_FACTORY=fake_api:make.
It runs two phases without any device, like tests/test_bridge.py's fake;
NERLWORLD_FAKE_PHASE_S makes each phase take that many seconds (detach / reconnect tests).
"""

import os
import sys
import time

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))

from test_bridge import FakeApiServer  # noqa: E402


class RemoteFakeApiServer(FakeApiServer):
    def send_jsons_to_devices(self):
        dc = self.getUserJsons()[0]
        if not os.path.isfile(dc):
            raise FileNotFoundError(dc)
        self.jsons_sent = True

    def run_current_experiment_phase(self):
        time.sleep(float(os.environ.get("NERLWORLD_FAKE_PHASE_S", "0") or 0))
        super().run_current_experiment_phase()


def make(dc_path):
    return RemoteFakeApiServer()
