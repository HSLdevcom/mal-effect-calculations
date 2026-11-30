"""Run: python tests/test-station-activity.py"""

import importlib.util
from pathlib import Path
import unittest

import pandas as pd


spec = importlib.util.spec_from_file_location(
    "station_activity", Path(__file__).resolve().parents[1] /
    "scripts/diagnose_inactive_stations.py")
activity = importlib.util.module_from_spec(spec)
spec.loader.exec_module(activity)


def network():
    rows = []
    for i, j, volume in [(1, 2, 10), (2, 3, 10), (3, 2, 20), (2, 1, 20)]:
        rows.append(dict(Link=f"LINESTRING ({i} 0, {j} 0)", node_i=i,
                         node_j=j, type=4, **{v: float(volume) for v in activity.VOLUMES}))
    return pd.DataFrame(rows)


def center(links, tolerance=0.001):
    return activity.diagnose(links, tolerance).set_index("node").loc[2]


class StationActivityTests(unittest.TestCase):
    def test_through_flow_and_endpoints(self):
        result = activity.diagnose(network(), 0.001).set_index("node")
        self.assertTrue(result.loc[2, "blacklist_candidate"])
        self.assertEqual(result.loc[1, "status"], "endpoint_review")

    def test_opposite_directions_do_not_cancel(self):
        links = network()
        links.loc[1, activity.VOLUMES] += 5
        links.loc[3, activity.VOLUMES] -= 5
        self.assertEqual(center(links).status, "passenger_change")

    def test_classes_do_not_cancel(self):
        links = network()
        links.loc[1, "@transit_work_iht"] += 5
        links.loc[1, "@transit_leisure_iht"] -= 5
        self.assertEqual(center(links).status, "passenger_change")

    def test_zero_demand_is_only_review(self):
        links = network()
        links[activity.VOLUMES] = 0
        self.assertEqual(center(links).status, "zero_flow_review")
        self.assertFalse(center(links).blacklist_candidate)

    def test_missing_direction_is_review(self):
        self.assertEqual(center(network().iloc[:-1]).status, "incomplete_pairs_review")

    def test_junction_is_review(self):
        links = network()
        extra = links.iloc[[1]].copy()
        extra.node_j = 4
        extra.Link = "LINESTRING (2 0, 4 0)"
        self.assertEqual(center(pd.concat([links, extra])).status, "junction_review")

    def test_tolerance_and_missing_values(self):
        links = network()
        links.loc[1, "@transit_work_pt"] += 0.0001
        self.assertTrue(center(links).blacklist_candidate)
        self.assertFalse(center(links, 0).blacklist_candidate)
        links.loc[1, "@transit_work_pt"] = float("nan")
        with self.assertRaises(ValueError):
            center(links)


if __name__ == "__main__":
    unittest.main()
