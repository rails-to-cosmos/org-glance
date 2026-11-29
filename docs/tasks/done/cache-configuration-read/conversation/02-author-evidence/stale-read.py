"""Run the configuration-stale cache fixture against compiled baseline and current sources."""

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

result = {
    "baseline": BASELINE,
    "size": 100,
    "samples_per_pair": SAMPLES,
    "pairs": PAIRS,
    "runs": {"baseline": [], "candidate": []},
}
with tempfile.TemporaryDirectory(prefix="org-glance-stale-read-") as temporary:
    sources = {}
    for label, revision in (("baseline", BASELINE), ("candidate", None)):
        target = Path(temporary) / label
        target.mkdir()
        sources[label] = BENCH.prepare(target, revision)
    for pair in range(PAIRS):
        labels = tuple(sources) if pair % 2 == 0 else tuple(reversed(sources))
        for label in labels:
            output = BENCH.command(
                sources[label] + ["-l", str(HERE / "stale-read.el")],
                env=dict(os.environ, OG_BENCH_QUICK="1", OG_BENCH_SAMPLES=str(SAMPLES)),
            )
            records = [
                json.loads(line.removeprefix("OG_STALE_JSON "))
                for line in output.splitlines()
                if line.startswith("OG_STALE_JSON ")
            ]
            if len(records) != 2:
                raise RuntimeError(output)
            result["runs"][label].append(records)
for label, runs in result["runs"].items():
    result[label] = {
        workload: statistics.median(
            sample
            for records in runs
            for record in records
            if record["workload"] == workload
            for sample in record["samples-ms"]
        )
        for workload in ("queue-worker", "active-worker")
    }
print(json.dumps(result, indent=2))
