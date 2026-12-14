# Route 1 of design D1: can the production ids of an ABI-14 parser.c be renumbered
# into the 8-bit production id of an ABI-11 parse action? Prints the field-map
# conflict graph, a DSatur colouring and a greedy clique (lower bound).
# Usage: python3 production_ids.py <tree-sitter-cobol>/src/parser.c
import re, sys, collections
src = open(sys.argv[1]).read()
# field enum
m = re.search(r'enum ts_field_identifiers \{(.*?)\};', src, re.S)
fid = {}
for name, val in re.findall(r'(field_\w+) = (\d+)', m.group(1)):
    fid[name] = int(val)
# slices
m = re.search(r'ts_field_map_slices\[PRODUCTION_ID_COUNT\] = \{(.*?)\n\};', src, re.S)
slices = {int(p): (int(i), int(l)) for p, i, l in re.findall(r'\[(\d+)\] = \{\.index = (\d+), \.length = (\d+)\}', m.group(1))}
m = re.search(r'ts_field_map_entries\[\] = \{(.*?)\n\};', src, re.S)
entries = [(fid[f], int(c), bool(inh)) for f, c, inh in re.findall(r'\{(field_\w+), (\d+)(, \.inherited = true)?\}', m.group(1))]
print('entries', len(entries))
E = {}
for p, (i, l) in slices.items():
    E[p] = entries[i:i+l]
    assert E[p] == sorted(E[p]), p
cmax = collections.defaultdict(int)
for sym, c, p in re.findall(r'REDUCE\((\w+), (\d+), \.production_id = (\d+)\)', src):
    cmax[int(p)] = max(cmax[int(p)], int(c))
dead = sum(1 for p in E for e in E[p] if e[1] >= cmax[p])
print('productions with fields', len(E), 'dead entries', dead, 'unused prod ids', [p for p in range(2,558) if p not in cmax])
# greedy packing
def eff(p): return frozenset(e for e in E.get(p, []) if e[1] < cmax[p])
groups = []  # list of (dict idx->frozenset entries, list of members with c)
order = sorted([p for p in range(2, 558)], key=lambda p: -cmax[p])
assign = {}
for p in order:
    ep = eff(p); cp = cmax[p]
    placed = False
    for gi, g in enumerate(groups):
        ok = True
        for (q, cq, eq) in g:
            if {e for e in eq if e[1] < cp} != {e for e in ep if e[1] < cq}:
                ok = False; break
        if ok:
            g.append((p, cp, ep)); assign[p] = gi; placed = True; break
    if not placed:
        groups.append([(p, cp, ep)]); assign[p] = len(groups) - 1
print('groups', len(groups))
P = list(range(2, 558))
effs = {p: eff(p) for p in P}
def compat(p, q):
    cp, cq = cmax[p], cmax[q]
    return {e for e in effs[q] if e[1] < cp} == {e for e in effs[p] if e[1] < cq}
adj = {p: set() for p in P}
for i, p in enumerate(P):
    for q in P[i+1:]:
        if not compat(p, q):
            adj[p].add(q); adj[q].add(p)
print('edges', sum(len(v) for v in adj.values())//2)
# DSatur
color = {}
while len(color) < len(P):
    best = max((p for p in P if p not in color), key=lambda p: (len({color[q] for q in adj[p] if q in color}), len(adj[p])))
    used = {color[q] for q in adj[best] if q in color}
    c = 0
    while c in used: c += 1
    color[best] = c
print('dsatur colors', max(color.values()) + 1)
# greedy clique lower bound
best = []
for s in P:
    cl = [s]
    for q in sorted(adj[s], key=lambda q: -len(adj[q])):
        if all(q in adj[r] for r in cl): cl.append(q)
    if len(cl) > len(best): best = cl
print('clique lb', len(best))
print('cmax dist', collections.Counter(cmax[p] for p in P).most_common(8))
