# Managed-family change-log wire

History determines which Headline versions appear. Hints identify families
to check. Both clients accept caller-supplied segments and support the title
delivery pilot per graph.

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

If “Book night train” and its parent occupy two case variants in one
root, the [split reader](2026-12-21-family-path-spelling.md#one-history-across-two-paths)
checks both locations. A verified put advances the cursor with its Row.
A damaged parent holds the cursor and leaves the previous Row available.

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
directory. The example supplies the hints directly. The portable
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

### Rebuild a cold private cache with captured segments

A caller on a disposable tree invokes `org-glance-cache:bootstrap-log-cache` after moving `café-β` to
local storage. The portable segment contains the 30-byte root `put` and
the 33-byte move `delete`. An untouched neighbor was saved before logging.
The caller supplies scoped, bounded segment snapshots before the complete
census. The census includes the neighbor through its ordinary source path.

The census finds the moved root in local History. For a historical `put`,
it checks that portable authority is absent, that the named local Snapshot
and current candidates verify, and that this evidence matches the new
projection. The cold transaction publishes the neighbor, the local family
and portable byte 63 together. The same transaction records the verified
prefix of each supplied segment, including zero when its first record waits.
An empty capture still publishes the private cursor table. Its presence
activates retained-evidence checks on subsequent ordinary censuses, even
before the first segment arrives.

If another save appends a notice during bootstrap, the callback's second
snapshot supplies the full extended segment. The ordinary reader starts
at the committed offset and verifies the later edit. It can also read a
segment first supplied after publication. The resulting title is available
in the private projection read by Overview.

| Observation | Outcome |
| --- | --- |
| Missing payload or an unreadable record | The segment holds at its last verified boundary. Other segments can advance. |
| Duplicate storage authorities found by the inventory | The census aborts and leaves the prior generation in place. Resolve the duplicate before retrying. |
| Inventory or checked History changes before publication | The census aborts. Repeat the explicit call with a new capture. |
| Interruption before SQLite commits | The cold caller can retry from the original bytes. |
| Interruption after commit | Resume through `org-glance-cache:consume-log-segment` with the latest supplied bytes. |
| Complete History arrives for a blocked historical `put` | Run `org-glance-cache:reconcile-log-cache` to check both scopes in a fresh census. It carries forward committed positions and admitted event envelopes even when a previous census lost source verification. |
| Captured segment shrinks or changes bytes between the two supplied snapshots | Skip its automatic drain. Replacement recovery still requires source reconciliation. |

An explicit recovery census and any later ordinary census of the opted-in
cache preserve the same admitted History. For example, an older census
could mark a live family unverified when its root envelope disappeared.
If the root returns with a changed producer at the same event ID, the
census retains the prior envelope and holds the segment. Source
verification can resume when the matching envelope returns. The same
rule applies to a deleted family's admitted Tombstone.
For an unchanged, verified deletion, the ordinary census compares event
envelopes and checks that the Tombstone still has no payload. Historical
Snapshot contents do not affect that deleted projection. Explicit prefix
checks still verify the named Snapshot when a notice requires it.
Ordinary incremental `put` notices still require the named Snapshot in the
notice's scope. The APIs take explicit segment snapshots. The title pilot
captures those snapshots on startup. Ordinary startup uses existing source
and cache checks. See the [change-log proposal](../proposals/2026-11-29-one-change-log-with-committed-offsets.draft.org).

## Change a title with compatibility delivery

Start Glance with `GLANCE_LEGACY_DELIVERY=1` and set the managed Headline
“Book train” to “Book night train” with `set-title`. The new Snapshot commits
before Glance appends its `put` and EXTERNAL notices. An ordinary org-glance
session follows EXTERNAL. Glance's filesystem and WAL watchers follow
changes from that session, and its log consumer can also verify peer
notices when an opted-in writer supplies them. The autosync,
configuration and inventory watchers continue to run.

If the next EXTERNAL batch includes an unchanged relay hint for a Headline
with two current Snapshots, reconciliation keeps both exact branches in
SQLite. The compatibility fold appends no logical WAL record for that
Headline. If another Snapshot's heading starts with an asterisk and a
nonbreaking space, Org cannot parse it as a heading. A valid child heading
later in the file does not replace the malformed root. Reconciliation
preserves its event and exposes recovery. The compatibility fold leaves its previous
WAL metadata in place. A healthy title update in the same batch still
appends, and the cursor advances past the bytes the fold surveyed.

A missing current payload or an incomplete family leaves the batch pending.
Reconciliation keeps the previous committed projection if it cannot prepare
the family. When the current payload returns, retry folds that Snapshot and
advances the cursor only after the compatibility append.
If the whole family is absent from both roots, its previously admitted
events remain in SQLite as unverified. The fold spends the hint without
appending a WAL record for it.

## Paired Linux gate

Leave Glance on its defaults. Select the disposable graph only in org-glance.
Save “Material to ordinary Glance” in Material. Main must show that title
and Glance must commit the peer byte offset with the verified version.
Now send “Glance on defaults” from Glance. Material refreshes automatically
from the change-log hint and the EXTERNAL ledger stays unchanged.

Restart Glance with `GLANCE_LEGACY_DELIVERY=1` and reopen org-glance without
selecting the graph. The next Glance edit
marks Material stale. The display hook shows the committed title without
advancing the editor’s log cursor. Saving from that buffer updates Main
through ordinary delivery and leaves the segments unchanged.

Run `make pre-merge` with `GLANCE_HOME` pointing to the matching checkout.
Read the numbered actions in Glance’s `test/interop/change-log-title.mjs`.

## Try a paired title edit on a disposable graph

In Emacs, set `org-glance-change-log-pilot-directory` to the disposable
graph’s absolute directory before `org-glance-init`. The timer uses the
verified graph’s canonical registry key. Open “Book train” in
Emacs Material and Main. In Glance send `set-title` for that managed
Headline with the title “Book night train”. Glance commits a child
Snapshot, then adds a bounded `put` notice. The next Emacs poll verifies
the advertised Snapshot and current History, commits its private Rows
and byte position, then refreshes the open clean Material. A dirty
Material keeps its draft and becomes stale through the usual graph
commit notification.

Change the title to “Book morning train” in Material and save with
`C-x C-s`. The save commits a child Snapshot and appends its own notice.
Glance's next poll verifies the family and commits its Rows and byte
position, then publishes Main. The native save receipts and local
projections remain part of each write.

The writer incarnation is unique to the writer process. Each scope
stores segments below `.org-glance/log` or `.org-glance/local/log`.
The first segment is `00000000.jsonl`. A writer rolls to a new segment
before adding bytes past 65,536. Emacs polls every 65 ms (`org-glance-cache--change-log-poll-seconds`). Readers
skip settled file identities and revisit held records on later ticks.
They skip their current writer incarnation during steady polling
because each save publishes its own local changes. Startup still
checks prior incarnations. An explicit org-glance cache replacement
retires its writer incarnations so their earlier notices can replay.
A torn tail or missing payload holds its segment while other segments
can advance. If a replacement leaves the saved offset past the end or
between records, fast polling skips that file stamp after the first read.
A changed stamp or cache recovery permits another read at the saved offset.

Emacs bypasses legacy external notification polling for the selected graph.
The inventory timer queues the existing batch worker when the refresh is due.
The default interval is 60 seconds after a successful pilot verification.
Failure and cancellation share the existing cooldown.
The local org-glance metadata WAL
continues to record its own commits. The exercised directions are Glance's
managed `set-title` and the existing Material save path. To restore
defaults, set `org-glance-change-log-pilot-directory` to `nil` and restart Emacs.

Start or restart through source verification. Glance builds Main from
the verified census rows. If the startup drain advanced a position,
Glance reloads the committed projection before publishing Main.

Emacs opens the pilot graph and queues a batch worker for both cold and
warm caches. The editor can read committed rows while the worker verifies
History and segment positions. The timer holds new notices until the
worker succeeds. A synchronous startup error releases the graph registration.

Recovery can advance the cursor past a title update while its editor is
already open. On publication, Emacs checks the selected graph’s open
Material editors and reloads clean ones. Drafts and pending saves stay
intact. Subsequent polls refresh only the IDs they consume.

Suppose Glance saves “Book night train” while the pilot worker stages
“Book train”. Before publishing, both a cold start and a warm refresh
recheck the source inventory and the History that supports the captured
notices. A failed proof or a concurrent SQLite commit discards the stage
and leaves the live rows and offsets in place. The worker checks the live
schema again and captures fresh segment bytes and source evidence.
After a successful retry, the committed row shows “Book night train” and
the committed cursor covers its notice. A clean open editor reloads the
new title, and an editor with unsaved edits keeps its draft.

The worker shares one budget of three attempts with any requested epoch
rebuild. If all attempts race, the worker reports failure and holds polling
until verification succeeds. The next pilot tick can start one prompt retry.
If that worker also fails, retries wait for the usual refresh interval.
Cancellation and unrelated errors go directly to that interval.
The [pilot tests](../../test/test-change-log.el) exercise cold and warm saves
during staging and the epoch budget. The [worker tests](../../test/test-cache-coordination.el)
exercise prompt retry, repeated races and recovery of the held cursor.

A fresh source census can recover a missed best-effort append.
If Glance saves “Book night train” and its notice never arrives, the next
due census reads the Snapshot from History and publishes the new title.
The same recovery works when the peer segment disappears or is replaced.
The worker retains already committed offsets and leaves segment bytes
alone. A restored append can resume at its accepted record boundary.
If SQLite committed before a reader
exited, the next reader starts at the saved byte position. When SQLite
had not committed, retry starts at the previous position.

Use Node 22.13 or newer with `node:sqlite`, a SQLite-enabled Emacs,
and matching Glance and org-glance checkouts. Run `eask install-deps`
in the org-glance checkout and `cabal build exe:glance` in Glance.
In the Glance checkout, run the disposable [paired process exercise](https://gitlab.com/rails-to-cosmos/glance/-/tree/master/test/interop):

```sh
GLANCE_BIN="$(cabal list-bin exe:glance)" OG_HOME=/path/to/org-glance node test/interop/change-log-title.mjs
```

## Prepare an existing store copy

The first migration rehearsal uses org-glance `6c26ccb` and Glance
`aa42006c` as legacy writers. Use the same supported store formats and cache
event columns on a stopped copy. Abort on a missing admitted event or disputed
source and recover the original bytes before proceeding.

1. Stop both clients, editors that can save to the graph, and sync writers.
   Back up the entire graph, including `.org-glance/local/data`, SQLite
   databases and their WAL files, portable checkpoints, `meta/MANIFEST`, listed
   compatibility WAL segments, EXTERNAL generations and cursors, and the
   completion and operation journals. Verify the backup can be restored.
   Use a separate working copy with enough free space for both private SQLite
   files and their WALs in a temporary directory, plus the receipt and each
   new event in the graph. The importer accepts files in a stopped, local copy.
2. In the candidate org-glance checkout, preview the working copy. Review
   every reported headline ID before applying to the same copy.

   ```sh
   eask exec emacs -Q --batch -L . -L src/data -L src/view \
     --eval '(setq load-prefer-newer t)' -l org-glance-store-import \
     -f org-glance-store-import:batch "$COPY"
   eask exec emacs -Q --batch -L . -L src/data -L src/view \
     --eval '(setq load-prefer-newer t)' -l org-glance-store-import \
     -f org-glance-store-import:batch "$COPY" --apply
   ```

3. Reapply on the stopped copy after an interrupted run. The receipt at
   `.org-glance/meta/legacy-store-import.json` binds source evidence and the
   prepared event IDs before any event publication. The importer verifies
   each already-published envelope and reuses the saved ID for outstanding
   work. A matching hidden staging directory left by an interrupted event
   write can stay in place while the importer publishes the reserved event.
   If an abruptly terminated process left an empty
   `legacy-store-import.json.lock` directory beside the receipt, confirm both
   clients and every importer are stopped and remove that empty directory
   with `rmdir` before retrying. Keep the receipt and any published events.
   After an out-of-space error, restore free space and retry on the same
   stopped copy. For a changed or unverified input, restore the backup to a
   fresh copy and resolve the reported discrepancy first.
4. Save the verification report and retain both original private databases
   and their WALs. After evidence import and backup, set the two disposable
   cache generations aside. Use ordinary org-glance refresh with the pilot
   directory unset to drain legacy EXTERNAL records, then bootstrap the pilot
   and Glance at the working copy's canonical path. Private source paths are
   bound to the old location, so a warm open of a relocated database can hide
   recovery while the path proof is unresolved. Each new private cache
   establishes its own offsets.
5. On separate cold copies, verify each imported deletion has one current
   Tombstone with the reserved ID. Compare existing event IDs, parents,
   conflicting Leaves, visible recovery state, current rows, and unknown IDs
   on both clients. Run normal refresh and catch-up. Before cutover, a failed
   rehearsal can be rolled back by discarding the working copy and restoring
   the verified backup.

Use the current graph for rollback after new writes. Stop both clients,
back up that graph, then disable the Emacs pilot selection and enable Glance
legacy delivery with `GLANCE_LEGACY_DELIVERY=1` on the updated clients.
Reconcile from the intact current source and History and check that every
post-cutover Snapshot and Tombstone remains visible. Keep both compatibility
frontiers and the updated private evidence during the rollback window.
Restoring only the pre-import backup would omit later writes.
The rehearsal with org-glance `6c26ccb` and Glance `aa42006c` preserves
new edits and deletions under legacy delivery. Both older clients can hide a
previously admitted missing-payload recovery row on subsequent warm opens.
Use the updated clients when verifying recovery visibility in rollback.

| Rehearsal | Store and delivery | Check |
| --- | --- | --- |
| Legacy baseline | org-glance `6c26ccb` and Glance `aa42006c` populate the stopped fixture | Capture original WAL/EXTERNAL, source, checkpoint and private evidence before changing the copy. |
| Offline preparation | Updated importer, no clients running | Preview is read-only. Apply publishes each attested legacy-only deletion once, including after an interrupted receipt. |
| Cold and warm verification | Updated clients on the imported copy, with private caches rebuilt after evidence capture | Retain History and distinguish deletion from unknown. Show admitted missing recovery on warm and cold opens. Hold unresolved offsets. |
| Legacy delivery rollback | Updated clients on the latest post-write graph, with legacy delivery enabled | Keep new edits and deletions visible. Preserve both frontiers and the private evidence. The older writer pair provides a separate compatibility control for those writes. |

An initial tmpfs trial with 1,008 families took 8.474 seconds for preview and
15.977 seconds for apply. The sampled logical bytes across the working
copy and scratch files rose from 12,508,699 to a peak of 20,757,787.
Budget for the stopped backup, the working copy and temporary copies of
the SQLite inputs. The measured peak covers the working copy and scratch
files in this trial. Larger databases or uncheckpointed SQLite WAL files
need additional space.

Suppose the ordered WAL ends with a deletion of `onlywal` whose source was
removed by an older writer. Its lower sequence number has no ordering effect.
The importer rechecks both roots, both available private databases and retained
checkpoints to rule out an authored file or missing admitted History.
A pending EXTERNAL deletion can also finish a known legacy WAL family.
The receipt records the attesting file, its digest and the WAL record ordinal
or the EXTERNAL byte position. The new `org-glance-legacy-import` Tombstone
has the assigned publication ID and time and no parents. Both cold readers can
then tell `onlywal` from an unknown ID. A WAL compaction that already dropped
the only deletion record leaves no fact to recover from source absence.

An existing Tombstone, readable legacy root or admitted Snapshot with its
missing payload retains its original identity and source state. An older
checkpoint adds evidence for events it had already admitted, while later
source History can still add descendants. A residual authored file for a
deleted ID, disagreement about its physical owner, or a missing admitted
envelope stops verification before any publication. A live WAL headline
requires recoverable source or an attested pending deletion. The EXTERNAL
cursor requires a decimal byte offset, boundary and matching digests.
WAL, EXTERNAL cursors,
checkpoints and the original private caches remain available for independent
checks and rollback.

A warm Emacs pilot census also retains the recovery row for an already
admitted missing current Snapshot if the current event, location and
complete envelope set still match. The pending notice waits for its
payload. A previously readable source that disappears loses its visible
projection while the accepted event identities remain private.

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
