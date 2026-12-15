import json
from math import ceil
from pathlib import Path
from statistics import median
root = Path(__file__).resolve().parent
data = {'baseline': {}, 'candidate': {}}
fingerprints = set()
for group, runs in [('baseline', ['a1', 'a2']), ('candidate', ['b1', 'b2'])]:
    for run in runs:
        for line in (root / f'{run}.jsonl').read_text().splitlines():
            record = json.loads(line)
            fingerprints.add((record['cacheKey'], record['presentationKey']))
            data[group].setdefault(record['workload'], []).extend(record['samples'])
assert len(fingerprints) == 1, fingerprints
output = []
for name, values in data['baseline'].items():
    after = data['candidate'][name]
    before_p95, after_p95 = sorted(values)[ceil(.95 * len(values))-1], sorted(after)[ceil(.95 * len(after))-1]
    before, candidate = median(values), median(after)
    output.append(dict(workload=name, unit='us/op', baselineP50=before, candidateP50=candidate,
                       deltaPercent=100 * (candidate / before - 1), baselineP95=before_p95,
                       candidateP95=after_p95))
print(json.dumps(output, indent=2))
