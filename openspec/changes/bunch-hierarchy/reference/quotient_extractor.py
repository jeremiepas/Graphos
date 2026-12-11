"""Graphos command extractor for one level of the Bunch hierarchy: each file of the synthetic corpus
stands for one cluster of the level below; its `imports` edges, with their weights, are read from
edges.json beside the corpus (written by bunch_levels.py).

    python3 -I quotient_extractor.py FILE
"""
import json
import os
import sys

path = os.path.normpath(sys.argv[1])
name = os.path.basename(path)
with open(os.path.join(os.path.dirname(path), "..", "edges.json"), encoding="utf-8") as handle:
    edges_of = json.load(handle)
nodes = [{"id": "Module:" + name, "label": name, "kind": "Module", "file_type": "code", "line_start": 1, "line_end": 1}]
edges = []
for target, weight in sorted(edges_of.get(name, {}).items()):
    target_path = os.path.join(os.path.dirname(path), target)
    node_id = "External:" + target
    nodes.append({"id": node_id, "label": target, "kind": "External", "file_type": "code", "source_file": target_path})
    edges.append({"source": "Module:" + name, "target": node_id, "relation": "imports", "weight": weight})
print(json.dumps({"nodes": nodes, "edges": edges}))
