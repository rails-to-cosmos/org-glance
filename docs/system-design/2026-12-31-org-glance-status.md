# Following maintenance in org-glance-status

Published 2026-12-31.

## Follow an active rebuild

Open `M-x org-glance-status` in the same Emacs that runs a rebuild.
The table highlights the current phase and shows the number of families,
headlines or events it has processed. The mode line carries the same phase
progress and links to the graph's report. A rate and an estimated remaining
time appear after enough counted work. Unknown totals show activity and
elapsed time.

The worker reports phase boundaries before entering costly operations such
as inbound relation lookup and SQLite publication. A worker can report a
heartbeat inside a loop without advancing the phase count. The run details
show both ages, the trigger, PID, attempts, counts and completed phases.
The report stops showing an estimate when the last count is too old.

The worker sends structured progress alongside diagnostic text. The parent
assembles complete records and stores progress in memory by canonical graph
directory. A closed log leaves the job running. Press `c` to withdraw the
worker's ticket. The report shows cancelling until the worker reaches a
checkpoint and exits. Staged rebuild changes roll back before publication.
Reindex keeps any metadata batches that committed earlier.

After completion, the table keeps the latest meaningful result and its
completed count. Press `h` to see recent runs, including quiet checks.
Press `l` to open a run's log. Older runs age out of the report.

## Examine unresolved families

Open the report after an incomplete sync. It shows the last observed local
session owner and the committed cache's unresolved families. The report can
open before graph initialization. It uses a read-only SQLite snapshot of the
live cache and keeps unpublished staged rows out of diagnostics. A missing,
incompatible or unavailable cache has an explicit status.

Select a family and press `RET` to see its complete title, ID and reason.
Press `h` for the committed event History. An available snapshot can open
through the verified read-only preview. After source repair, press `r` to
request a complete family recheck in the owning session. The user request
can bypass automatic backoff. It still shares an active reconciliation and
respects local worker admission.

The [status table](../../src/view/org-glance-status.el) uses the existing
table-view renderer and preserves the selected row, cell and sort as it
refreshes. The [job records](../../src/data/org-glance-job.el) also follow
foreground migrations and manual maintenance workers.
The [status tests](../../test/test-status.el) cover fragmented output, passive
cache inspection, failed lookups, retries, cancellation and table navigation.
