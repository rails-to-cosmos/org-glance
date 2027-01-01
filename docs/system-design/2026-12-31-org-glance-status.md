# Following maintenance in org-glance-status

Published 2026-12-31.

## Diagnose a mixed Emacs installation

Suppose Emacs loaded Org Glance 1.73.3 before a package upgrade and then
loads the status command from Org Glance 1.75. The report opens on a Runtime
row that asks you to restart Emacs. Press `RET` to see the loaded library
paths, the package on the current load path, and any missing status APIs.

The [runtime observation](../../src/data/org-glance-health.el) groups loaded
definitions by their canonical installation directory. The source checkout's
`src/data` and `src/view` directories belong to the same installation.
Package origins are retained while the load history and load path agree.
Capability tests also check whether the status functions are callable.

When the runtime needs attention, the report limits itself to that
observation. It checks compatibility again when a user invokes a backing
action, including one attached to an already-open History table. After
restarting with one installation, reopen the report to see the committed
cache and maintenance rows for the same graph.

## Check a pending rebuild and retained settings

Open the report after another device publishes the next cache epoch.
Rebuild request shows Pending request while the committed receipt still
names the earlier epoch. Press `RET` to see both IDs. A malformed marker
or a missing marker with an applied receipt gives a separate recovery
instruction. The report validates marker content passively. Reconciliation
checks the Git index before using the marker.

The cache schema, applied epoch, parsing dependency and unresolved families
come from one committed SQLite snapshot. A visible marker remains pending
when the cache file is absent. An unreadable cache leaves the receipt
unconfirmed. When there is no local verification for
the current database stamp, Cache shows Sources unverified. A recorded
source check ages out after one refresh interval. Its timestamp describes
the worker's observation at that time.

If you edit the shared configuration, its row shows Unaccepted file changes
until the owning session observes the new bytes. A rejected reload records
Last good settings and compares that accepted key with the cache receipt.
When the accepted parsing key differs from the cache receipt, the report
shows Cache settings stale. The status timer checks the file stamps and
reuses unchanged evidence. Reading the table leaves the settings and
reconciliation timers in charge of their usual updates.

Scheduler and Session show work and ownership already observed by this
Emacs. The scheduler records a retry boundary after cancellation or failure.
If another session takes ownership, the older session displays Paused for
owner and continues to show committed evidence.

## Check drafts and synchronization before maintenance

Suppose a Material save writes its Snapshot and then stops before the
editor can finish publication. Undo can leave the buffer clean while the
editor still holds its pending receipt. Workspace shows Pending publication
and Transactions shows Publication incomplete. Press `RET` to see the
counts and the next step. Save in the affected editor to resume publication.
The report leaves its buffer and pending receipt in place.

Workspace counts logical Material editors once, even when an indirect
buffer shows the same text. It also reads in-memory Settings drafts and
stale flags on views of the same canonical graph. It leaves view refresh
callbacks alone. Transactions shows the presence of the shared settings
lock and the storage migration lock. Either lock can outlast the operation
that created it. The report leaves both locks in place.

For legacy EXTERNAL delivery, the synchronization row shows whether the
existing inventory poll observed spendable notices. For change-log delivery,
it shows pending bytes and held segments from the existing log poll.
A segment with an unusable cursor remains blocked if a later poll visits
its unchanged stamp. Other segments can continue to advance. Inspect the
row to see when the distinct observation was recorded. Quiet at last poll
describes that observation. Status display never launches a delivery poll.

## Explain a suppressed request and repeated checks

Suppose a routine request arrives before the refresh interval has elapsed.
Scheduler shows Waiting for interval. Press `RET` to see Routine interval
as the last decision and scheduled as its trigger. The source scheduler
records the branch that actually ran. A busy host guard, a guard error and
a worker launch error have separate labels. The row can mark a routine
check overdue after its interval and an inventory polling interval have
elapsed. The recorded decision remains visible with its own timestamp.

After a configuration change launches a worker, the table shows the
active trigger. A later request can be deferred by that worker while the
active trigger still describes what started it. On completion, the latest
meaningful result stays visible through quiet follow-up checks.

Recent work counts retained reconciliation runs for this graph. Its details
list outcomes, triggers, reported work, elapsed time and runs with a
publication retry. Repeated triggers with work or failure appear separately
from quiet scheduled checks. When an operation fails while processing a
known family, the worker can record that family as context. A progress
sample alone provides no evidence that the sampled family failed.

## Check committed evidence and share a report

Press `C` in the status table or run `M-x org-glance-status-check`.
The background worker opens the committed cache read-only and compares its
directory inventory with current directory stamps. It checks projection
consistency and the committed receipt for any rebuild request. The worker
takes no graph ownership lease or writer lock.

On an unchanged graph with a complete proof, Verification shows Inventory
check passed and the finish time. Add a new source under a recorded
directory and rerun the check. Verification now shows Last check found
issues. Press `RET` to see which evidence failed. Review the sources before
reconciling. Pressing `r` on the Verification row repeats the read-only check.
Use `c` to cancel an active check.

The check scope is directory inventory, committed projection and rebuild
request. Payload bytes and live settings are outside this scope. A missing
inventory proof yields Evidence unavailable. Verification records a past
observation. Source edits can make the historical result out of date before
a new cache generation appears.

Press `R` or run `M-x org-glance-status-report` to open a read-only Org text
buffer with fixed field labels and next actions. It includes available
package versions, component states, bounded counts and recent outcomes.
The projection does not include graph paths, identifiers, authored text,
error messages or log contents. No file or clipboard changes happen when
the report opens.

## Diagnose damaged sources and switch graphs

Take a disposable copy of a graph with a complete cache. Modify the bytes
of an immutable Snapshot in place. The directory inventory can still pass
its check. Press `D` or run `M-x org-glance-doctor`. The worker reads
SQLite integrity, foreign keys and committed event evidence in one snapshot.
It checks the storage schema and traverses portable and machine-local
families. It compares actual payload digests to immutable envelopes and
checks those envelopes and their ancestry against the committed evidence.

Doctor findings now shows the issue. Press `RET` to see which checks failed.
Press `l` for the local log with affected sources. For a known-good Snapshot
available from trusted storage or history, review that exact event before
restoring its bytes. Repair remains an explicit operation. A failed
SQLite integrity check calls for reviewing canonical sources before using
the cache rebuild command. Doctor acquires no graph session lease or writer
lock. Select its active row and press `c` to cancel.

The Verification row describes the inventory, projection and rebuild
request from the most recent applicable check, including Doctor's scoped
result. Doctor findings records the broader result and its time. Statistics
uses the recorded counts of live and archived headlines, events, resolved
relations and collection tags. It includes SQLite and WAL bytes plus
inspected canonical envelope and source bytes. Unavailable counts remain
explicit. The table refresh reads these recorded values without scanning.

Health summary counts observed problems and incomplete evidence. Open
Plugins to see locally configured libraries, loading evidence and any
published observations. A loaded, enabled plugin can call
`org-glance-health:publish-plugin-health` with its plugin name, graph root,
one of service, storage, synchronization or configuration, a state of
ready, attention or unavailable, and an optional bounded count. Status
holds a bounded set of recent observations and invokes no plugin callbacks.
The shareable report includes aggregate counts and known states.

With multiple registered graphs, press `G` for a summary of local
ownership, active jobs and last rendered dashboard evidence. Press
`RET` on a graph to open its status table. The selector leaves graphs and
their caches alone until the selected dashboard reads its own diagnostics.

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
