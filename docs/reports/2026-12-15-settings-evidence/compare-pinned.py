import json
import sys
from math import ceil
from pathlib import Path
from statistics import median
root = Path(__file__).resolve().parent
rows = [json.loads(line) for line in (root / sys.argv[1]).read_text().splitlines()]
pairs = int(sys.argv[2])
assert len(rows) == pairs * 10, len(rows)
assert all(row['gcCount'] == 0 and row['gcSeconds'] == 0 for row in rows)
summary = []
for workload in dict.fromkeys(row['workload'] for row in rows):
    groups = {variant: {row['pair']: row for row in rows if row['workload'] == workload and row['variant'] == variant}
              for variant in ['baseline', 'candidate']}
    assert len(groups['baseline']) == len(groups['candidate']) == pairs
    item = {'workload': workload, 'unit': 'us/op', 'pairs': pairs}
    for metric in ['wall', 'cpu']:
        before = [groups['baseline'][pair][metric] for pair in range(pairs)]
        after = [groups['candidate'][pair][metric] for pair in range(pairs)]
        changes = [100 * (b/a - 1) for a, b in zip(before, after)]
        item[metric] = dict(baselineP50=median(before), candidateP50=median(after),
                            baselineP95=sorted(before)[ceil(.95 * len(before))-1],
                            candidateP95=sorted(after)[ceil(.95 * len(after))-1],
                            pairedMedianDelta=median([b-a for a,b in zip(before, after)]),
                            pairedMedianPercent=median(changes),
                            candidateSlowerPairs=sum(b>a for a,b in zip(before, after)))
    summary.append(item)
print(json.dumps(summary, indent=2))
