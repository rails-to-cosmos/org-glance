# Managed-family change-log wire

Glance and org-glance share a wire format for hints that identify managed
Headline families for re-observation. The [codec](../../src/data/org-glance-change-log.el)
works on unibyte strings. It accepts a segment and the byte offset where
reading resumes, then returns complete notices and the next byte offset.

For example, the UTF-8 JSON record `["1","put","café-β","root"]` plus LF
occupies 30 bytes. Scanning the first record yields a `put` notice with offset
30. If a second record is missing its final LF, the scanner retains offset 30.
When the final LF arrives, a subsequent call can resume there. Duplicate
notices remain in input order. History determines the visible family state.

The scanner reports malformed UTF-8, unsafe family or event identifiers and
unknown effects. An unsupported version in a four-string array has its own
result. Lines are bounded at 4,096 bytes including LF, and segments at
65,536 bytes. Writer
names use lowercase UUID spellings. Segment filenames use eight decimal
digits and the `.jsonl` extension. Both clients read the same golden files
through Glance's `make interop-change-log-wire OG_HOME=…` target.
The standard org-glance suite runs codec checks with inline cases.

## Observe authoritative History

The shared v2 fixture supplies a root Snapshot, two sibling Snapshots and
a Tombstone that names both siblings as parents. The interop tests scan
the v1 hints and call the production History reader as each fixture file
arrives. The child Leaf is identifiable as invalid before its content bytes
arrive. Re-observation then validates the same Leaf. Both delivery orders
produce the same siblings, and duplicate or early delete hints preserve the
observed conflict. After the Tombstone arrives, a stale child hint observes
the deleted family.

The relocation fixture supplies a local `put` and a portable `delete`
for the same Snapshot. The tests observe each storage authority before
and after a fixture rename. The live Snapshot is visible in the portable
directory before relocation and in the local directory afterward. The tests
control the filesystem delivery and use the same direct History observation
for both paths.

## Commit rows and position together

The [private cache publisher](../../src/data/org-glance-cache.el) uses the
same immediate SQLite transaction for the row callback and the offset. It
keys the offset by storage scope, writer incarnation and segment name. An
absent position and a committed zero are distinct. When an observer reads
an offset that another publisher subsequently advances, the stale observer
must retry the whole operation. An error or interruption in the row callback
rolls back both changes and leaves the connection ready to retry.
[Interrupted publication regression](../bugs/fixed/2026-12-16-cache-interrupted-publication.org).

Explicit cursor publication creates the private table. Staged replacements
and legacy imports discard cursor progress, and portable checkpoints
exclude the table. Hydration publishes portable rows without inheriting
the previous private positions. A later consumer will need a source-verified
frontier when it installs a replacement generation with offsets.

On macOS arm64 with Emacs 31.2 and SQLite 3.54, a cursor publication with one
row update took 41.04 µs at the median. An ordinary immediate transaction
performing the same update took 11.58 µs. Each path ran seven batches of
100 operations. The measurement exercises the private publication transaction
used by the explicit segment reader.

## Consume a verified prefix

The [explicit segment consumer](../../src/data/org-glance-cache.el) accepts
bounded unibyte input and a scoped segment key. It scans from the committed
position and checks each notice against the production History observations.
A `put` needs the named Snapshot and its verified payload in that scope. A
`delete` needs the named Tombstone there or the same verified Snapshot in the
opposite scope after the source has disappeared. Previously accepted immutable
events must agree, and all current candidates must verify. The consumer holds its
position if an authority is unreadable or aliased, or the family is present
in both scopes.

The consumer applies the prepared family projection and record end offset in
one transaction. If a record is unresolved, later records in that segment
wait. A different segment can advance independently. An interrupted write
rolls back both changes and the next call can retry. The tests read the SQLite
rows and cursor across both relocation directions and arrival orders.
[Arrival race](../bugs/fixed/2026-12-16-relocation-arrival.org),
[immutable event identity](../bugs/fixed/2026-12-16-relocation-event-identity.org),
[missing current Snapshot](../bugs/fixed/2026-12-16-relocation-partial-leaf.org),
[linked authority](../bugs/fixed/2026-12-16-relocation-symlink.org),
[occupied legacy path](../bugs/fixed/2026-12-16-relocation-legacy-source.org).

On macOS arm64 with Emacs 31.2 and SQLite 3.54, one prepared family and
one 30-byte `put` took 6.705 ms median across fourteen fresh processes.
Sixteen appended duplicate `put` notices in one call took 44.610 ms and
prepared the family sixteen times. An already drained segment took
1.122 ms, and a missing named event took 2.591 ms. Neither prepared a
projection. In an interleaved comparison with 24 samples per function,
sixteen ordinary family reconciliations took 58.984 ms before and
59.269 ms after, with identical preparation and SQLite call counts.
These measurements cover the explicit cache paths. Per-pause GC and full
startup latency were outside the sample.

## Cache startup

The existing background worker continues to reconcile the private cache using
its [inventory and generation checks](../invariants.org). The explicit
consumer runs only when supplied segment bytes. A staged replacement clears
private offsets. If a family has already moved, replay from zero can stop at
an earlier `put` in its old scope. Cache integration needs a verified census
frontier before it can resume segment consumption after a replacement.
[Replacement and relocation gap](../bugs/2026-12-16-relocation-census-reset.org).

An offset records consumed bytes in one segment. A shrink can place it beyond
the available bytes. A same-size replacement can preserve it, and an offline
edit can occur without a hint. The [rollout proposal](../proposals/2026-11-29-one-change-log-with-committed-offsets.draft.org)
keeps source reconciliation responsible for these cases.

Glance leaves Main empty until its startup rows are verified. org-glance
serves its committed rows while reconciliation runs.
