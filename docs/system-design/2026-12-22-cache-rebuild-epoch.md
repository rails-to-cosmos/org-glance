# Applying a graph-wide cache rebuild request

Published 2026-12-22.

Each graph can carry one version 1 cache rebuild request in
`.org-glance/cache-epoch.json`. Its opaque UUID is shared by Glance and
org-glance. The receipt lives in each client's private SQLite generation.

## Open a warm graph after a remote migration

1. A migration on another computer publishes an immutable source and a fresh
   graph epoch. The files arrive together through graph synchronization.
2. org-glance compares the requested UUID with its own receipt before cache
   reconciliation and external notice replay. A missing marker is compatible
   with a graph that has no receipt. A malformed record, an unmerged marker,
   or a missing marker with a receipt needs operator recovery.
3. If the UUID differs, org-glance creates a staged cache with its admitted
   events, Snapshot observations and recovery rows. It reconstructs the
   searchable projection through the complete family census and records the
   requested UUID in the stage.
4. Before SQLite commits the staged generation, org-glance checks the source
   inventory, observed payload stamps, configuration, WAL snapshot and latest
   marker. A changed marker or source invalidates the attempt. A bounded retry
   can pick up the newer request. Any failed publication leaves the prior
   generation and its receipt available for recovery.
5. Successful publication releases stale readers. The next reconciliation
   uses its usual warm cache checks and can replay later notices with the
   existing cursor rules.

Run `M-x org-glance-migrate-versions` to migrate legacy Headline families
with org-glance. A successful migration that converted a family publishes a
new UUID with reason `migration`. Each family finishes its publication and
retirement before accepting a quit. If migration stops after source retirement
and before marker publication, the log reports the remaining cache invalidation.
After recovery, run `glance cache invalidate DIR`.
The same command publishes a fresh epoch for restored files after rollback.

[org-glance-graph.el](../../src/data/org-glance-graph.el) owns the shared marker.
[org-glance-cache.el](../../src/data/org-glance-cache.el) owns staged publication
and the private receipt.

In the publication test, Headline `cached` already has receipt
`12345678-2222-4333-8444-555566667777`. A rebuild for the next epoch pauses
at the publication hook, where a new Snapshot titled “Second” arrives with
another epoch. The first attempt rolls back. The next commits “Second” with
receipt `12345678-2222-4333-8444-555566667779`.
[Publication test](../../test/test-cache.el#L2552)

Interactive startup queues the batch worker. The worker applies the request
before reconciling external notices. The pilot also checks for changed
requests in its poll and waits for the worker before advancing cursors.
A later startup can still discover an unannounced Snapshot after applying the
epoch. The worker keeps verified cursor progress when the expected source is
present. [Interactive startup test](../../test/test-cache.el#L2587)
[Pilot reopen test](../../test/test-cache.el#L2603)
[Live pilot worker test](../../test/test-change-log.el#L280)

## Rebuild a family with 31 Snapshots

A full rebuild reads all 31 envelopes and verifies their parent links and
payload bytes. For a healthy linear family the current view needs Org metadata
from the newest Snapshot. Earlier Snapshots retain their IDs, parents, paths
and verified digests in the staged generation. The same projection step
parses each readable structural leaf when a family branches, including a
rejected leaf that remains visible for recovery.

Open the oldest Snapshot by ID to verify its current bytes against the stored
digest and parse the requested Org content. A digest match still leaves the
Snapshot unavailable if its bytes cannot produce a Headline. A delayed
change-log notice for that Snapshot also needs readable content before
either cursor path can advance past the notice.

At the default interval of 25, the worker shows event counts for a 31-event
family while it reads envelopes, observes Snapshots and prepares projection
rows. The outer counts track completed families. See the [cold rebuild
tests](../../test/test-cache.el#L1794).

## Stop a pending reconciliation

Suppose the cache has accepted request A and the background worker is
projecting families for B. The worker reports counts to its process buffer.
The parent retains the latest complete progress line for
`M-x org-glance-cache-status`. It also records structured phases and results
for the current Emacs session. Closing the log leaves the job running.
Press `C-c C-k` in the log or `C-g` while a foreground command waits for
this worker.

The parent removes a temporary file unique to the worker. The worker checks
for cancellation while it works through a family's events, between families
and before committing the replacement.
A quit unwinds the SQLite transaction and removes the stage. If B was still
pending, A remains visible and B stays available for retry. A commit that
already passed its last check can finish. The parent reports cancellation
separately from failure and defers automatic retries for one refresh interval.
The [worker tests](../../test/test-cache.el) exercise cancellation, cleanup
and retry against a private graph.

Manual rebuild uses the same generation checkpoints from its own worker.
Reindex checks cancellation between Headlines and before appending each WAL
batch. The caller retains the counts and log of each job after it exits.

## Refresh cost

For 100 families in batch Emacs, median ordinary warm refresh increased
from 0.69 ms at `611ebb65` to 0.99 ms. A new request caused 100 payload
reads and took 247.46 ms. Reusing the receipt took 1.23 ms with no
payload reads. These [12 paired runs](../invariants.org) measure refresh
inside Emacs and exclude launching the worker and displaying the result.
