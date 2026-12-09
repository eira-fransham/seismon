#!/usr/bin/env python3
"""Summarise a Tracy trace: the zones that take the most time, per frame.

Usage:

    python3 -I scripts/tracy-top.py <trace.tracy> [--top N] [--sort total|self|count]
                                    [--filter TEXT] [--per FRAME_SET] [--csv OUT]

Needs `tracy-csvexport` (Tracy 0.15, matching Bevy 0.20's `tracy-client`) on the `PATH`.

Zones with the same name are merged, ignoring their fields (e.g. `snapshot{client_id=0}`), except
for `name` fields, which tell systems and named QuakeC calls apart. Times are shown in
milliseconds per frame of the frame set given by `--per` (by default `server tick` if the trace has
one and Bevy's `Frame` doesn't have more frames, otherwise `Frame`).
"""

import argparse
import csv
import io
import re
import subprocess
import sys

FIELDS = re.compile(r"\{(.*)\}$")
NAME_FIELD = re.compile(r'name="([^"]*)"')


def export(trace, *flags):
    try:
        out = subprocess.run(
            # Zone names can contain commas (e.g. spans with several fields), and aren't quoted.
            ["tracy-csvexport", "-s", "\t", *flags, trace],
            check=True,
            capture_output=True,
            text=True,
        ).stdout
    except FileNotFoundError:
        sys.exit("error: tracy-csvexport isn't on the PATH")
    except subprocess.CalledProcessError as e:
        sys.exit(f"error: tracy-csvexport failed: {e.stderr.strip()}")
    return list(csv.DictReader(io.StringIO(out), delimiter="\t", quoting=csv.QUOTE_NONE))


def zone_key(name):
    """The name to merge a zone under: its name, with its `name` field if it has one."""
    match = FIELDS.search(name)
    if not match:
        return name
    base = name[: match.start()]
    named = NAME_FIELD.search(match.group(1))
    if named:
        short = named.group(1)
        if base == "system":
            return f"sys {short}"
        return f"{base}[{short}]"
    return base


def merge(rows):
    zones = {}
    for row in rows:
        key = zone_key(row["name"])
        zone = zones.setdefault(key, {"total_ns": 0, "counts": 0, "max_ns": 0})
        zone["total_ns"] += int(row["total_ns"])
        zone["counts"] += int(row["counts"])
        zone["max_ns"] = max(zone["max_ns"], int(row["max_ns"]))
    return zones


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("trace")
    parser.add_argument("--top", type=int, default=40)
    parser.add_argument("--sort", choices=["total", "self", "count"], default="self")
    parser.add_argument("--filter", help="only zones whose name contains this")
    parser.add_argument("--per", help="the frame set to divide by (e.g. 'Frame' or 'server tick')")
    parser.add_argument("--csv", help="also write every merged zone to this CSV file")
    args = parser.parse_args()

    frames = {row["frame_set"]: row for row in export(args.trace, "-F")}
    print("Frame sets:")
    for name, row in frames.items():
        print(
            f"  {name:<20} {int(row['frames']):>8} frames  mean {float(row['mean_ns']) / 1e6:8.3f} ms"
            f"  p90 {float(row['p90_ns']) / 1e6:8.3f}  p99 {float(row['p99_ns']) / 1e6:8.3f}"
            f"  max {float(row['max_ns']) / 1e6:8.3f}"
        )

    per = args.per
    if per is None:
        counts = {name: int(row["frames"]) for name, row in frames.items()}
        if "server tick" in counts and counts["server tick"] >= counts.get("Frame", 0):
            per = "server tick"
        else:
            per = "Frame"
    if per not in frames:
        sys.exit(f"error: no frame set {per!r} (have {', '.join(frames)})")
    frame_count = max(int(frames[per]["frames"]), 1)

    totals = merge(export(args.trace))
    selfs = merge(export(args.trace, "-e"))
    for key, zone in totals.items():
        zone["self_ns"] = selfs.get(key, {}).get("total_ns", 0)

    zones = sorted(
        ((key, zone) for key, zone in totals.items() if not args.filter or args.filter in key),
        key=lambda item: item[1][{"total": "total_ns", "self": "self_ns", "count": "counts"}[args.sort]],
        reverse=True,
    )

    print(f"\nZones by {args.sort} time, per frame of '{per}' ({frame_count} frames):")
    print(f"  {'total ms':>9} {'self ms':>9} {'count':>9} {'mean us':>9} {'max ms':>8}  zone")
    for key, zone in zones[: args.top]:
        print(
            f"  {zone['total_ns'] / frame_count / 1e6:9.3f} {zone['self_ns'] / frame_count / 1e6:9.3f}"
            f" {zone['counts'] / frame_count:9.2f}"
            f" {zone['total_ns'] / max(zone['counts'], 1) / 1e3:9.2f} {zone['max_ns'] / 1e6:8.2f}  {key}"
        )

    if args.csv:
        with open(args.csv, "w", newline="") as f:
            writer = csv.writer(f)
            writer.writerow(["zone", "total_ms_per_frame", "self_ms_per_frame", "count_per_frame", "mean_us", "max_ms"])
            for key, zone in zones:
                writer.writerow([
                    key,
                    zone["total_ns"] / frame_count / 1e6,
                    zone["self_ns"] / frame_count / 1e6,
                    zone["counts"] / frame_count,
                    zone["total_ns"] / max(zone["counts"], 1) / 1e3,
                    zone["max_ns"] / 1e6,
                ])
        print(f"\nWrote {args.csv}")


if __name__ == "__main__":
    main()
