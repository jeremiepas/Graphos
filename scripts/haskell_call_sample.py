#!/usr/bin/env python3
"""Haskell call-edge statistics and precision sample (haskell-call-edges 1.3).

Usage:
  haskell_call_sample.py GRAPH_JSON ROOT [--seed N] [--size N] [--stats]

GRAPH_JSON is a graph built by graphos; ROOT is the directory the graph was
built from (node source files are relative to it). Without --stats, draws
SIZE (default 50) `calls` edges whose caller is a Haskell declaration, at
random with a fixed seed, and prints for each one the callee and the caller's
body, for manual labelling. With --stats, prints the edge counts only.
"""

import argparse
import json
import os
import random
import sys


def load(path):
    with open(path, encoding="utf-8") as f:
        g = json.load(f)["graph"]
    nodes = g["nodes"]
    if isinstance(nodes, list):
        nodes = {n["id"]: n for n in nodes}
    return nodes, g["edges"]


def meta(node, key):
    return node.get("metadata", {}).get(key)


def is_haskell(node):
    sf = meta(node, "source_file") or ""
    return sf.endswith(".hs") or sf.endswith(".lhs")


def haskell_calls(nodes, edges):
    return [
        e for e in edges
        if e["relation"] == "calls"
        and e["source"] in nodes and e["target"] in nodes
        and is_haskell(nodes[e["source"]])
    ]


def read_lines(root, source_file, cache={}):
    path = os.path.join(root, source_file)
    if path not in cache:
        try:
            with open(path, encoding="utf-8", errors="replace") as f:
                cache[path] = f.read().splitlines()
        except OSError:
            cache[path] = []
    return cache[path]


def where(node):
    return "%s:%s-%s" % (meta(node, "source_file"), meta(node, "line_start"), meta(node, "line_end"))


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("graph")
    ap.add_argument("root")
    ap.add_argument("--seed", type=int, default=297)
    ap.add_argument("--size", type=int, default=50)
    ap.add_argument("--stats", action="store_true")
    args = ap.parse_args()

    nodes, edges = load(args.graph)
    calls = haskell_calls(nodes, edges)
    same = [e for e in calls
            if meta(nodes[e["source"]], "source_file") == meta(nodes[e["target"]], "source_file")]
    print("nodes=%d edges=%d haskell_calls=%d same_file=%d cross_file=%d"
          % (len(nodes), len(edges), len(calls), len(same), len(calls) - len(same)))
    if args.stats:
        return 0

    calls.sort(key=lambda e: (e["source"], e["target"]))
    sample = random.Random(args.seed).sample(calls, min(args.size, len(calls)))
    for i, e in enumerate(sample, 1):
        src, tgt = nodes[e["source"]], nodes[e["target"]]
        print("=" * 78)
        print("#%d  %s  ->  %s" % (i, src["label"], tgt["label"]))
        print("caller: %s" % where(src))
        print("callee: %s   %s" % (where(tgt), meta(tgt, "signature") or ""))
        lines = read_lines(args.root, meta(src, "source_file") or "")
        s, t = meta(src, "line_start"), meta(src, "line_end")
        if s and t and lines:
            for n in range(s, min(t, s + 39) + 1):
                print("  %5d | %s" % (n, lines[n - 1]))
            if t > s + 39:
                print("  ... (%d more lines)" % (t - s - 39))
    return 0


if __name__ == "__main__":
    sys.exit(main())
