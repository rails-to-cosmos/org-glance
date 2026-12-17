# Managed-family change-log wire

History determines visible Headline versions. A hint tells a reader which
family to check. Both clients currently consume only caller-supplied segments.

## You save a headline while a peer edits it

Press `RET` on “Book train”, change the title to “Book night train” and
press `C-x C-s`. A successful [editor save](../guide.org) publishes an
immutable child and advances the editor’s base. If a peer independently
saved “Book morning train” from the same parent while offline, both children
are Leaves after sync. Receiving the night train hint last cannot choose it
as the winner. If the frontier changes before you save a dirty draft,
the editor preserves the draft and refuses an unsafe save.

## Trace a segment

The [codec](../../src/data/org-glance-change-log.el) scans unibyte strings.
In UTF-8 JSONL, `["1","put","café-β","root"]` including LF occupies 30 bytes.
From byte 0 the scanner returns the hint and byte 30. A torn second line
leaves the reader at 30 until its LF arrives. Preserve duplicates in order.

| Input | Scanner result |
| --- | --- |
| Complete v1 `put` or `delete` | Return the hint and next byte offset |
| Invalid UTF-8, unsafe family or event ID, unknown effect | Stop at that record |
| Unsupported version in a four-string array | Report unsupported version separately |
| Offset beyond EOF or inside a record | Report invalid offset |
| Line over 4,096 bytes including LF or segment over 65,536 bytes | Report the exceeded limit |

Use lowercase UUIDs for writer directories and eight decimal digits plus
`.jsonl` for segments. Glance’s
`make interop-change-log-wire OG_HOME=…` runs both clients on shared byte
fixtures. The ordinary org-glance suite also tests the codec inline.

## Observe authoritative History

The shared v2 fixture delivers a root Snapshot, two children in either
order and a Tombstone naming both children as parents. Both production
readers check History after each delivery. A child with metadata alone
is damaged until its payload arrives. Both complete siblings remain Leaves
through early or duplicate delete hints. Once the Tombstone arrives,
even a stale child hint observes deletion.

## Consume a verified prefix

The [reader](../../src/data/org-glance-cache.el) scans bounded input from the committed
offset. For each hint, verify History before advancing.

| Hint | Required evidence |
| --- | --- |
| `put` | Named Snapshot and verified payload in the named scope |
| `delete` | Named Tombstone there, or source absent and the same verified Snapshot in the opposite scope |

For a move, verify every current candidate and match all previously accepted
immutable events. Hold the record if authority is unreadable, aliased or
occupied in both scopes. Later records in this segment wait. Other segments
can advance.

## You move a Headline from portable to local storage

The fixture moves `café-β` from the portable directory to the empty local
directory. The example supplies the proposed hints directly. The portable
segment already contains the 30-byte `put` above.

```mermaid
sequenceDiagram
    actor U as User
    participant P as Portable segment
    participant R as Reader
    participant H as History
    participant C as Private cache
    U->>H: Move the Headline to local storage
    P->>R: Read delete hint at byte 30
    R->>H: Check both scopes
    H-->>R: Source gone, local payload missing
    R->>C: Keep prior evidence and offset 30
    Note over R,C: Other verified changes can publish
    Note over H: Local payload arrives
    P->>R: Retry the same delete
    R->>H: Verify restored local Snapshot and ancestry
    H-->>R: Local root verified, portable source absent
    R->>C: Commit local projection and portable offset 63 together
```

The 33-byte `["1","delete","café-β","root"]` line ends at byte 63.
The local segment has its own cursor. Both move directions and both arrival
orders must yield the same authoritative family. While the move waits,
Overview hides the disputed Headline and portable checkpoints omit it.
After recovery the Headline opens from local storage.

[Arrival race](../bugs/fixed/2026-12-16-relocation-arrival.org),
[immutable event identity](../bugs/fixed/2026-12-16-relocation-event-identity.org),
[missing current Snapshot](../bugs/fixed/2026-12-16-relocation-partial-leaf.org),
[linked authority](../bugs/fixed/2026-12-16-relocation-symlink.org),
[occupied legacy path](../bugs/fixed/2026-12-16-relocation-legacy-source.org).

## Commit rows and position together

The [publisher](../../src/data/org-glance-cache.el) keys each private offset by
scope, writer incarnation and segment, for example
`portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl`.
An absent cursor differs from committed zero.

1. In one immediate SQLite transaction, check the expected offset.
   Reject a stale expectation, rewind or out-of-range position.
   A stale reader must retry the whole operation.
2. Publish the prepared rows and record end offset atomically.
   On error or interruption, roll back both and retry the same bytes
   on a subsequent call. The connection remains usable.

[Interrupted publication regression](../bugs/fixed/2026-12-16-cache-interrupted-publication.org).

Explicit publication creates the private cursor table. A same-cache census
preserves positions under the generation fence. Generic staged replacements and legacy
imports clear them. Portable checkpoints exclude cursors.
Hydration inherits no private position.

## Cache startup

The worker uses [inventory and generation checks](../invariants.org).
While Glance waits for verification before showing Main, org-glance
serves committed rows during reconciliation. A clean Git delta reads all
accepted families’ cached evidence and reopens only touched families.
If a previously live or conflicted family fails verification, the census
retains immutable evidence privately, clears its inventory proof and
compatibility shadow, and publishes unrelated verified changes.

[Same-cache relocation repair](../bugs/fixed/2026-12-16-relocation-census-reset.org).

A new cache has no positions. Replay from zero can stall on an old `put`
after a move. Bootstrap needs starting positions verified against source.
Size checks can detect shrinkage. Source reconciliation must catch missed
hints and same-size replacements that preserve line boundaries. See the
[rollout proposal](../proposals/2026-11-29-one-change-log-with-committed-offsets.draft.org).

## Measurements

macOS arm64, Emacs 31.2, SQLite 3.54. Median timings cover explicit cache
operations. Startup latency and individual GC pauses were outside the sample.

| Operation | Median | Work |
| --- | --- | --- |
| One row update, 7 batches of 100 per path | 11.58 µs ordinary, 41.04 µs with cursor | Immediate transaction |
| One 30-byte `put`, 14 fresh processes | 6.705 ms | One family preparation |
| 16 duplicate puts in one call | 44.610 ms | 16 preparations |
| Drained segment / missing event | 1.122 / 2.591 ms | Zero preparations |
| 16 ordinary reconciliations, 24 interleaved samples per function | 58.984 → 59.269 ms | Equal preparation and SQLite counts |

Nine families, ten alternating samples per build, no GC during measurement.

| Census | Before (ms) | After (ms) |
| --- | ---: | ---: |
| Ordinary forced | 42.559 | 42.072 |
| Ordinary idle | 20.345 | 20.497 |
| Saved position, healthy forced | 42.549 | 45.819 |
| Saved position, partial move | 36.427 | 39.633 |
| Saved position, idle | 20.953 | 28.459 |

Neither idle path prepared projections or encoded envelopes. With a saved
position the reader made four extra SQLite selects, compared nine sets of
fields and rechecked payloads to detect changes under unchanged event IDs.
The user accepted this idle cost for the explicit reader. Measure again
before default rollout.
