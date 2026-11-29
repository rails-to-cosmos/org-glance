"""Compare explicit cache rebuilds after a settings edit."""

import importlib.util
import json
import os
from pathlib import Path
import statistics
import tempfile

HERE = Path(__file__).resolve().parent
ROOT = next(parent for parent in HERE.parents if (parent / "Eask").is_file())
SPEC = importlib.util.spec_from_file_location("bench", ROOT / "tools/bench.py")
BENCH = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(BENCH)
BASELINE = "681ff1d048fb7f46ac7f5ea4ae41e37ab191d1a5"
SAMPLES = 3
PAIRS = 3

runs = {"baseline": [], "candidate": []}
with tempfile.TemporaryDirectory(prefix="org-glance-rebuild-") as temporary:
    sources = {}
    for label, revision in (("baseline", BASELINE), ("candidate", None)):
        target = Path(temporary) / label
        target.mkdir()
        sources[label] = BENCH.prepare(target, revision)
    for pair in range(PAIRS):
        labels = tuple(sources) if pair % 2 == 0 else tuple(reversed(sources))
        for label in labels:
            output = BENCH.command(
                sources[label] + ["-l", str(HERE / "rebuild.el")],
                env=dict(os.environ, OG_BENCH_QUICK="1", OG_BENCH_SAMPLES=str(SAMPLES)),
            )
            records = [
                json.loads(line.removeprefix("OG_REBUILD_JSON "))
                for line in output.splitlines()
                if line.startswith("OG_REBUILD_JSON ")
            ]
            if len(records) != 1:
                raise RuntimeError(output)
            runs[label].extend(records)

result = {
    "baseline": BASELINE,
    "size": 101,
    "samples_per_pair": SAMPLES,
    "pairs": PAIRS,
    "runs": runs,
    "median_ms": {
        label: statistics.median(
            sample for record in records for sample in record["samples-ms"]
        )
        for label, records in runs.items()
    },
}
print(json.dumps(result, indent=2))
