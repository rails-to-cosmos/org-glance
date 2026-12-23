# Saving and restoring a retained Snapshot

Published 2026-12-23.

Open a Headline with ten Snapshots in a virtual editor, change the title and
save. org-glance publishes a new Snapshot above the captured structural
frontier. It checks the edited family against
`tree.headlineRetentionDepth`, which defaults to ten generations including
the current Snapshot. The oldest Snapshot's bytes move from `data.org` to
`data.archive` within the same event directory. Its envelope, ID and parents
stay in place.

[Graph publication](../../src/data/org-glance-graph.el) reuses the captured
family observation and verifies the event inventory before it archives old
content. It commits the compatibility WAL and private projection through the
usual save path. [Version observation](../../src/data/org-glance-version.el)
resolves the selected file and verifies its digest. An exact History preview
opens the old Snapshot by its original ID, and restoring from that preview
seeds a virtual editor. Saving the editor publishes a new version.
An exact Row already in the cache still resolves the event's current payload
location. It opens a newly arrived archive, and a newly arrived purge receipt
blocks the bytes even before reconciliation.

## Whole-graph migration and recovery

`glance history-retention DIR` previews a whole-graph archive. Add
`--apply` to change eligible payload paths and request a cache rebuild from
both clients. To undo archives, use `--restore --apply`. Set the retention
depth to zero to keep later edits from archiving older content again.
`tree.headlineHistoryDepth` continues to control the History display.
Archiving waits for an interrupted legacy migration to retire the
family-level `data.org` file. A later save can retire an offline copy of that
file after checking its matching archived root. If the root has a purge
receipt, the save reports the conflict and preserves the returned file.
If another storage root holds a legacy Headline with the same ASCII
comparison name, a save to a distinct owner can still succeed. Retention
leaves the older payloads active until the storage locations are resolved.

An explicit Glance purge can remove old bytes while keeping event envelopes.
The same event directory then holds a `payload-purged.json` receipt tied to
the original digest. A returning offline copy remains physically present and
the receipt keeps it unavailable to the editor. A delayed notice can advance
after verifying the receipt and the current frontier. A malformed receipt or
a missing payload without a valid receipt fails that proof. A portable
checkpoint includes archived payloads and purge receipts in its source
manifest.

Upgrade both graph clients before moving existing Snapshots. [Virtual save
tests](../../test/test-material-virtual.el) and [checkpoint
tests](../../test/test-checkpoint.el) cover save, preview, delayed delivery and
portable evidence. See [cache epoch publication](2026-12-22-cache-rebuild-epoch.md)
for rebuild and cancellation behavior.
