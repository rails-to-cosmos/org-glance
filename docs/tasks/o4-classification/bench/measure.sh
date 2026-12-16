#!/usr/bin/env bash
set -euo pipefail
scratch=$1
export OG_O4_TREE="$scratch/tree"
export GLANCE_CONFIG_FILE="$OG_O4_TREE/.org-glance/config.json"
export OG_O4_ID
OG_O4_ID=$(python3 - "$OG_O4_TREE/.org-glance/cache/org-glance.sqlite3" <<'PY'
import sqlite3, sys
with sqlite3.connect(sys.argv[1]) as db:
    count, receipts = db.execute("SELECT COUNT(*),COUNT(json_extract(record_payload,'$._orgHeading')) FROM headline_projection").fetchone()
    assert count == receipts == 10000, (count, receipts)
    print(db.execute("SELECT logical_id FROM headline_projection WHERE json_extract(record_payload,'$._orgHeading[0]') LIKE '* Fixture %' ORDER BY logical_id LIMIT 1").fetchone()[0])
PY
)
i=0
for mode in off on on off; do
    i=$((i + 1))
    OG_O4_MODE="$mode" \
      taskset -c 7 eask emacs --batch -L . -L src/data -L src/view -l "$scratch/measure.el" \
      > "$scratch/measure-$i-$mode.jsonl" 2> "$scratch/measure-$i-$mode.err"
done
