"""The Bunch hierarchy of a Graphos build: cluster the files (level 1, already done by the build),
then cluster the clusters with Graphos again, level after level, until a level has few clusters.

    python3 -I bunch_levels.py OUT_DIR GRAPHOS_BINARY [STOP_AT]

At each level the clusters of the level below become the files of a synthetic corpus; two of them are
linked with a weight equal to the number of file pairs of the real corpus that import one another
across them. Graphos runs Bunch on it with --bunch-weighted. Writes OUT_DIR/decoupage.json.
"""
import collections
import json
import os
import shutil
import subprocess
import sys

out, graphos = sys.argv[1], sys.argv[2]
stop_at = int(sys.argv[3]) if len(sys.argv) > 3 else 8
here = os.path.dirname(os.path.abspath(__file__))


def load(path):
    graph = json.load(open(path, encoding="utf-8"))["graph"]
    nodes = graph["nodes"]
    file_of = {i: n["metadata"].get("source_file", "") for i, n in nodes.items()}
    community = {}
    for node in nodes.values():
        meta = node["metadata"]
        if meta.get("kind") == "Module" and meta.get("line_start"):
            community[meta["source_file"]] = meta.get("community_id")
    pairs = collections.Counter()
    for edge in graph["edges"]:
        if edge["relation"] != "imports":
            continue
        a, b = file_of.get(edge["source"]), file_of.get(edge["target"])
        if a in community and b in community and a != b:
            pairs[(a, b)] += edge.get("metadata", {}).get("weight", 1)
    return community, pairs


def report_line(path):
    for line in open(path, encoding="utf-8"):
        if line.startswith("Partition quality"):
            return line.strip()
    return ""


community, pairs = load(os.path.join(out, "graph.json"))
# members[c] = the real files of cluster c at the current level
members = collections.defaultdict(list)
for path, c in community.items():
    members[c].append(path)
members = {str(c): sorted(fs) for c, fs in members.items()}
file_pairs = {(a, b) for (a, b) in pairs}   # real file pairs, direction kept
levels = [{"level": 1, "quality": report_line(os.path.join(out, "GRAPH_REPORT.md")),
           "clusters": members}]

level = 1
while len(members) > stop_at:
    level += 1
    cluster_of = {f: c for c, fs in members.items() for f in fs}
    weights = collections.defaultdict(collections.Counter)
    for a, b in file_pairs:
        ca, cb = cluster_of[a], cluster_of[b]
        if ca != cb:
            weights["c%s.py" % ca]["c%s.py" % cb] += 1
    work = os.path.join(out, "level%d" % level)
    shutil.rmtree(work, ignore_errors=True)
    os.makedirs(os.path.join(work, "corpus"))
    for c, fs in members.items():
        with open(os.path.join(work, "corpus", "c%s.py" % c), "w", encoding="utf-8") as handle:
            handle.write("# cluster %s of level %d\n" % (c, level - 1) + "".join("# %s\n" % f for f in fs))
    json.dump({k: dict(v) for k, v in weights.items()}, open(os.path.join(work, "edges.json"), "w"), indent=1)
    with open(os.path.join(work, "graphos.yaml"), "w", encoding="utf-8") as handle:
        handle.write('granularity: file\nextractors:\n  ".py":\n    mode: command\n'
                     '    command: ["python3", "-I", "%s", "{file}"]\n    batch: false\n    timeout: 60\n'
                     % os.path.join(here, "quotient_extractor.py"))
    subprocess.run([graphos, "corpus", "-o", "graph", "--directed", "--no-viz", "--fresh", "--no-semantic-edges",
                    "--no-observability", "--cluster-algorithm", "bunch", "--bunch-weighted", "--seed", "0"],
                   cwd=work, check=True, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    upper, _ = load(os.path.join(work, "graph", "graph.json"))
    grouped = collections.defaultdict(list)
    for path, c in upper.items():
        grouped[c].append(os.path.basename(path)[1:-3])
    merged = {str(c): sorted(f for below in belows for f in members[below]) for c, belows in grouped.items()}
    quality = report_line(os.path.join(work, "graph", "GRAPH_REPORT.md"))
    if len(merged) >= len(members):
        levels.append({"level": level, "quality": quality, "clusters": merged, "note": "no coarser partition found"})
        break
    levels.append({"level": level, "quality": quality, "clusters": merged,
                   "from": {str(c): sorted(belows, key=int) for c, belows in grouped.items()}})
    members = merged

json.dump({"levels": levels, "file_pairs": len(file_pairs)}, open(os.path.join(out, "decoupage.json"), "w"), indent=1)
for entry in levels:
    print("level %d: %d clusters  %s" % (entry["level"], len(entry["clusters"]), entry["quality"]))
