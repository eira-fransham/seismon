#!/usr/bin/env python3
"""Summarise a samply profile: the functions that use the most CPU time.

Record a profile with symbols alongside it:

    samply record -s --unstable-presymbolicate -o target/bench/samply/run.json.gz -- \\
        ./target/profiling/seismon-bench server ...

Then:

    python3 -I scripts/samply-top.py target/bench/samply/run.json.gz [--threads] [--thread NAME]
        [--top N] [--short] [--focus FUNCTION] [--sort self|total]

Samples are weighted by the CPU time that their thread used since the previous sample, so idle
threads don't count. `--focus` only counts samples whose stack contains a function matching the
given text, to break down where that function's time goes. `--short` strips generic parameters,
so that e.g. every `Query::get::<...>` counts as one function.
"""

import argparse
import gzip
import json
import re
import sys
from collections import defaultdict


def load(path):
    opener = gzip.open if path.endswith(".gz") else open
    with opener(path, "rt") as f:
        profile = json.load(f)
    syms_path = re.sub(r"\.gz$", "", path)
    syms_path = re.sub(r"\.json$", "", syms_path) + ".json.syms.json"
    try:
        with open(syms_path) as f:
            syms = json.load(f)
    except FileNotFoundError:
        sys.exit(f"error: no symbols at {syms_path} (record with --unstable-presymbolicate)")
    return profile, syms


def symbolicator(profile, syms):
    strings = syms["string_table"]
    by_lib = {}
    for lib in syms["data"]:
        table = lib["symbol_table"]
        by_lib[lib["debug_name"]] = {
            address: strings[table[index]["symbol"]] for address, index in lib["known_addresses"]
        }
    lib_names = [lib.get("debugName") or lib.get("name") for lib in profile["libs"]]
    return by_lib, lib_names


SHORTEN = re.compile(r"<[^<>]*>")


def shorten(name):
    # Remove generic parameters, innermost first.
    previous = None
    while previous != name:
        previous = name
        name = SHORTEN.sub("", name)
    return name


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("profile")
    parser.add_argument("--threads", action="store_true", help="list the threads and their CPU time")
    parser.add_argument("--thread", help="only threads whose name contains this")
    parser.add_argument("--top", type=int, default=40)
    parser.add_argument("--sort", choices=["self", "total"], default="self")
    parser.add_argument("--short", action="store_true", help="strip generic parameters")
    parser.add_argument("--focus", help="only samples with a function matching this on the stack")
    parser.add_argument("--width", type=int, default=140)
    args = parser.parse_args()

    profile, syms = load(args.profile)
    by_lib, lib_names = symbolicator(profile, syms)

    if args.threads:
        for thread in profile["threads"]:
            cpu = sum(d or 0 for d in thread["samples"].get("threadCPUDelta") or [])
            print(f"{cpu / 1e6:10.3f} s  {thread['name']} (tid {thread['tid']})")
        return

    self_time = defaultdict(float)
    total_time = defaultdict(float)
    all_time = 0.0

    for thread in profile["threads"]:
        if args.thread and args.thread not in thread["name"]:
            continue
        strings = thread["stringArray"]
        frames = thread["frameTable"]
        funcs = thread["funcTable"]
        resources = thread["resourceTable"]
        stacks = thread["stackTable"]
        samples = thread["samples"]

        frame_names = []
        for i in range(frames["length"]):
            func = frames["func"][i]
            resource = funcs["resource"][func]
            name = None
            if resource is not None and resource >= 0:
                lib = resources["lib"][resource]
                if lib is not None:
                    name = by_lib.get(lib_names[lib], {}).get(frames["address"][i])
            if name is None:
                name = strings[funcs["name"][func]]
            if args.short:
                name = shorten(name)
            frame_names.append(name)

        # Each stack's function names, leaf first, computed on demand.
        stack_names = {}

        def names_of(stack):
            if stack in stack_names:
                return stack_names[stack]
            out = []
            s = stack
            while s is not None:
                out.append(frame_names[stacks["frame"][s]])
                s = stacks["prefix"][s]
            stack_names[stack] = out
            return out

        weights = samples.get("threadCPUDelta") or samples.get("weight") or [1] * samples["length"]
        for stack, weight in zip(samples["stack"], weights):
            if stack is None or not weight:
                continue
            names = names_of(stack)
            if args.focus and not any(args.focus in name for name in names):
                continue
            all_time += weight
            self_time[names[0]] += weight
            for name in set(names):
                total_time[name] += weight

    if not all_time:
        sys.exit("error: no samples")

    key = self_time if args.sort == "self" else total_time
    print(f"{all_time / 1e6:.3f} s of CPU time" + (f" in stacks with {args.focus!r}" if args.focus else ""))
    print(f"{'self %':>7} {'total %':>8}  function")
    for name, _ in sorted(key.items(), key=lambda item: item[1], reverse=True)[: args.top]:
        print(
            f"{self_time[name] / all_time * 100:7.2f} {total_time[name] / all_time * 100:8.2f}  "
            f"{name[: args.width]}"
        )


if __name__ == "__main__":
    main()
