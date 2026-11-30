"""Propose scenario-specific exclusions; never change station coverage.

Run: python scripts/diagnose_inactive_stations.py
Use --all-scenarios to include enabled sensitivity runs from scenarios.tsv.
Inputs default to results/; --network-root overrides this (config.yml helmet_data).
Outputs: results/station_activity/{nodes,blacklist_candidates,summary}.tsv.

A through-node is a candidate only when both directed continuations exist and
each work/leisure passenger count agrees within --tolerance in aht, pt and iht.
Zero-volume nodes are reported separately. Junctions and incomplete directed
pairs require review. Link flows cannot prove absence of stops: boarding and
alighting passengers can cancel even within one assignment class.
"""

import argparse
from pathlib import Path

import numpy as np
import pandas as pd


PERIODS = ("aht", "pt", "iht")
VOLUMES = [f"@transit_{kind}_{period}"
           for period in PERIODS for kind in ("work", "leisure")]
MAIN = ("2023", "2045_ve0", "2045_tavoiteverkko", "2045_suunnitelma")


def diagnose(links, tolerance):
    links = links.loc[links.type.isin([3, 4])].copy()
    if links.empty:
        raise ValueError("No heavy-rail links")
    if links[["node_i", "node_j", "type"]].duplicated().any():
        raise ValueError("Duplicate directed links within a rail type")
    if links[["node_i", "node_j"]].isna().any().any():
        raise ValueError("Missing node IDs")
    if (links.node_i == links.node_j).any():
        raise ValueError("Self-loop rail links require manual review")
    if not np.isfinite(links[VOLUMES].to_numpy()).all():
        raise ValueError("Missing/nonfinite passenger counts")
    if (links[VOLUMES] < 0).any().any():
        raise ValueError("Negative passenger counts")
    edges = {}
    incident = {}
    coordinates = {}
    for _, row in links.iterrows():
        i, j, rail_type = int(row.node_i), int(row.node_j), int(row.type)
        edges[i, j, rail_type] = row[VOLUMES].to_numpy(dtype=float)
        incident.setdefault(i, []).append((i, j, rail_type))
        incident.setdefault(j, []).append((i, j, rail_type))
        # WKT intermediate vertices are track geometry, not station nodes.
        points = row.Link.removeprefix("LINESTRING (").removesuffix(")").split(",")
        for node, point in ((i, points[0]), (j, points[-1])):
            xy = np.array([float(v) for v in point.split()])
            if len(xy) != 2 or not np.isfinite(xy).all():
                raise ValueError("Expected finite 2D LINESTRING coordinates")
            if node in coordinates and np.max(abs(coordinates[node] - xy)) > 1:
                raise ValueError(f"Inconsistent coordinates for node {node}")
            coordinates[node] = xy

    rows = []
    for node, keys in sorted(incident.items()):
        neighbors = sorted({j if i == node else i for i, j, _ in keys})
        types = sorted({t for _, _, t in keys})
        maximum = max(float(edges[k].max()) for k in keys)
        delta = np.full(len(VOLUMES), np.nan)
        status = "junction_review" if len(neighbors) > 2 else "endpoint_review"
        if len(neighbors) == 2:
            a, b = neighbors
            pairs = [(edges.get((a, node, t)), edges.get((node, b, t)))
                     for t in types]
            pairs += [(edges.get((b, node, t)), edges.get((node, a, t)))
                      for t in types]
            if all(x is not None and y is not None for x, y in pairs):
                delta = np.max([abs(x - y) for x, y in pairs], axis=0)
                status = ("unchanged_through_flow" if delta.max() <= tolerance
                          else "passenger_change")
            else:
                status = "incomplete_pairs_review"
        # Exact zero: a tiny positive flow is not silently treated as no demand.
        if maximum == 0:
            status = "zero_flow_review"
        row = dict(node=node, x=coordinates[node][0], y=coordinates[node][1],
                   rail_types=",".join(map(str, types)), degree=len(neighbors),
                   neighbors=",".join(map(str, neighbors)), status=status,
                   max_link_passengers=maximum,
                   max_directional_change=float(delta.max()),
                   blacklist_candidate=status == "unchanged_through_flow")
        for index, period in enumerate(PERIODS):
            row[f"max_change_{period}"] = float(delta[2*index:2*index+2].max())
        rows.append(row)
    return pd.DataFrame(rows)


def main():
    root = Path(__file__).resolve().parents[1]
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--network-root", type=Path, default=root / "results")
    parser.add_argument("--output-dir", type=Path, default=root / "results/station_activity")
    parser.add_argument("--all-scenarios", action="store_true")
    parser.add_argument("--tolerance", type=float, default=0.001,
                        help="Absolute passenger-count tolerance, default 0.001")
    args = parser.parse_args()
    if not np.isfinite(args.tolerance) or args.tolerance < 0:
        parser.error("--tolerance must be finite and nonnegative")
    scenarios = pd.read_csv(root / "scenarios.tsv", sep="\t", comment="#")
    if not args.all_scenarios:
        scenarios = scenarios.loc[scenarios.scenario.isin(MAIN)]
        if set(scenarios.scenario) != set(MAIN):
            raise ValueError("Missing main scenarios in scenarios.tsv")
    if scenarios.scenario.duplicated().any():
        raise ValueError("Duplicate scenario IDs")
    frames = []
    for scenario in scenarios.itertuples(index=False):
        path = args.network_root / scenario.results / "links.txt"
        links = pd.read_csv(path, sep="\t", usecols=["Link", "node_i", "node_j", "type"] + VOLUMES)
        result = diagnose(links, args.tolerance)
        result.insert(0, "scenario", str(scenario.scenario))
        result["source"] = str(path)
        result["tolerance"] = args.tolerance
        frames.append(result)
        print(scenario.scenario, result.status.value_counts().to_dict(), flush=True)
    nodes = pd.concat(frames, ignore_index=True)
    summary = nodes.pivot_table(index="node", columns="scenario", values="status", aggfunc="first")
    summary = summary.reindex(columns=scenarios.scenario.astype(str)).fillna("absent_from_network")
    args.output_dir.mkdir(parents=True, exist_ok=True)
    nodes.to_csv(args.output_dir / "nodes.tsv", sep="\t", index=False)
    nodes.loc[nodes.blacklist_candidate].to_csv(
        args.output_dir / "blacklist_candidates.tsv", sep="\t", index=False)
    summary.to_csv(args.output_dir / "summary.tsv", sep="\t")
    print("Outputs:", args.output_dir)


if __name__ == "__main__":
    main()
