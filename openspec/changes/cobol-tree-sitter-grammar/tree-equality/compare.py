# Compare the S-expressions of graphos_side (prefixed runtime, flat walk) and
# reference_side (ts_node_string of an unprefixed runtime): files given as
# alternating "path" / "s-expression" lines. MISSING leaves of anonymous or
# hidden tokens are dropped from the reference (the flat walk prints named
# nodes only).
import re, sys
tot = same = removed = 0
for mine, ref in zip(sys.argv[1::2], sys.argv[2::2]):
    a = open(mine).read().split('\n'); b = open(ref).read().split('\n')
    pa = dict(zip(a[0::2], a[1::2])); pb = dict(zip(b[0::2], b[1::2]))
    for k, y in pb.items():
        y2, n = re.subn(r' ?\(MISSING (?:"[^"]*"|_\w+)\)', '', y); removed += n
        tot += 1; same += pa.get(k) == y2
        if pa.get(k) != y2: print('DIFF', k)
print('identical', same, 'of', tot, '; MISSING leaves of unnamed tokens dropped:', removed)
