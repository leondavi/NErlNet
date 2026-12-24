"""Router policies statistics reach NerlWorld through the bridge's comm record."""
import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

from results import merge_routing_stats, raw_entities_stats_of  # noqa: E402


class FakeDB:
    def __init__(self, raw):
        self._raw = raw

    def get_raw_entities_stats(self):
        return dict(self._raw)


class FakeStats:
    def __init__(self, raw):
        self.nerl_comm_db = FakeDB(raw)


class MergeRoutingStatsTest(unittest.TestCase):
    def comm(self):
        return {
            "main_server": {"messages_sent": 5},
            "routers": {"router_1": {"messages_sent": 10}, "router_2": {"messages_sent": 7}},
            "clients": {"client_1": {"messages_received": 3}},
        }

    def test_router_route_and_link_keys_are_added(self):
        raw = {
            "router_1": {"messages_sent": 10, "router.forwarded": 120, "router.policy": 1,
                         "route.client_1.router_2": 60, "route.client_2.router_4": 58,
                         "link.router_2.down": 0, "bytes_sent": 999},
            "client_1": {"link.router_3.msgs_sent": 4},
            "mainServer": {"link.router_1.down_events": 1},
        }
        comm = merge_routing_stats(self.comm(), raw)
        r1 = comm["routers"]["router_1"]
        self.assertEqual(r1["router.forwarded"], 120)
        self.assertEqual(r1["router.policy"], 1)
        self.assertEqual(r1["route.client_1.router_2"], 60)
        self.assertEqual(r1["route.client_2.router_4"], 58)
        self.assertEqual(r1["link.router_2.down"], 0)
        self.assertNotIn("bytes_sent", r1)  # only routing keys are merged
        self.assertEqual(comm["clients"]["client_1"]["link.router_3.msgs_sent"], 4)
        self.assertEqual(comm["main_server"]["link.router_1.down_events"], 1)
        self.assertNotIn("router.forwarded", comm["routers"]["router_2"])

    def test_existing_keys_win_and_unknown_entities_are_ignored(self):
        comm = self.comm()
        comm["routers"]["router_1"]["router.forwarded"] = 1
        merge_routing_stats(comm, {"router_1": {"router.forwarded": 99}, "router_9": {"router.forwarded": 3}})
        self.assertEqual(comm["routers"]["router_1"]["router.forwarded"], 1)
        self.assertNotIn("router_9", comm["routers"])

    def test_no_raw_stats_changes_nothing(self):
        self.assertEqual(merge_routing_stats(self.comm(), {}), self.comm())
        self.assertEqual(merge_routing_stats(self.comm(), None), self.comm())

    def test_raw_stats_of_tolerates_missing_db(self):
        self.assertEqual(raw_entities_stats_of(object()), {})
        self.assertEqual(raw_entities_stats_of(FakeStats({"router_1": {"router.forwarded": 2}})),
                         {"router_1": {"router.forwarded": 2}})


if __name__ == "__main__":
    unittest.main()
