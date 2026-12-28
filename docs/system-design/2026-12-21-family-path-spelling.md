# Recovering a Headline from a case-variant directory

Glance can convert a legacy `data.org` under `data/ar/ticle-case` into an
immutable Snapshot with the exact owner `Article-case`. When org-glance
rebuilds its SQLite cache, it lists the existing directory, reads the
event envelope and records `Article-case` against the physical path.
The old path-derived ID caused the exact envelope check to reject this
event and hide the Headline.

## Allocate a Headline ID

When Capture needs an ID or Material duplicates a Headline, the
[allocator](../../src/data/org-glance-graph.el) validates the provider’s
UUIDv4 before looking up a path. It accepts ASCII hex digits in either
case and folds letters to lowercase. It retries an occupied path and
rejects malformed output. Import and replay retain the supplied spelling.
The [capture tests](../../test/test-graph.el) cover both cases.

## Open and save

The [cache census](../../src/data/org-glance-cache.el) uses the directory
inventory to identify one owner per family. The [graph lookup](../../src/data/org-glance-graph.el)
compares path components using only ASCII letter case, separately beneath
`.org-glance/data` and `.org-glance/local/data`. Metadata can supply the owner
only if its ID matches the physical event directory and its owner matches the
family comparison name. [Event admission](../../src/data/org-glance-version.el)
still checks the exact owner, event ID, event shape and parent closure.

Opening the projected Headline follows the Snapshot's recorded physical
path. Saving `Article-case` appends a child beside the original Snapshot
and retains both the logical ID and parent. A request to publish
`article-case` to that directory fails the owner check. The location
snapshot used during reindex belongs to one graph. If an append hook opens
the same Headline ID in a second graph, the hook resolves the second
graph's physical location.

Change-log records retain their original owner and verify their event
against that exact owner. When another root contains a different exact
owner with the same comparison name, replay observes only the notice's
owner. A duplicate exact owner or an unresolved or linked authority
holds the cursor.

## Convert or retry a legacy root

`org-glance-graph:migrate-versions` reads the first Headline's
`ORG_GLANCE_ID`, then verifies its ASCII comparison name against the path.
It preserves the stored spelling when they match and uses the physical
spelling when the property is absent. An unrelated ID or an unreadable,
unsupported or foreign event envelope stops conversion before the legacy
file is claimed.
If a malformed root has a valid descendant heading, conversion refuses
to take the descendant's ID. A retry can still finish removing residue
that matches an already verified deterministic root.

If an earlier conversion left `data.org` or a pending migration claim
beside a case-variant immutable History, org-glance checks the exact
owner and root ID derived from the residue's SHA-256 digest. It also checks
the published root's payload digest. A retry retires a matching residue
through the existing migration check. The writer verifies the digest of
the bytes it actually claimed against the previously observed source.
A different file that appears during recovery stays in place. A mismatch
between residue and the published root also preserves the residue.

## One History across two paths

A peer saves “Book train” under `Ar/ticle-case`. The next edit, “Book night
train”, arrives under `ar/ticle-case`. Both envelopes name `Article-case`
and the second event names the first as its parent. After sync, run
`M-x org-glance-rebuild-cache`. The picker shows “Book night train” once.

The [census](../../src/data/org-glance-cache.el) groups the directories by
ASCII spelling inside one root and checks the exact owner. The
[version reader](../../src/data/org-glance-version.el) reads the events
at their original paths. It verifies unique event IDs, payload digests,
complete parent and rejection references and an acyclic parent graph.
It records the directories and source stamps so a concurrent change
invalidates the observation. The private cache publishes the verified
projection together with the event locations. A warm refresh checks
both directories and skips an unchanged projection. A clean Git commit
adding a child to either directory refreshes the same logical Headline.
Moving both directories between portable and local storage changes the
location proof even if every relative filename stays the same.

A [checkpoint](../../src/data/org-glance-checkpoint.el) records each
event at its actual path. During export and validation each pass shares
an event lookup for the split family. If an accepted event disappears
during sync, the previous generation retains its original tips. The reader retries when the missing event returns.

Open the result with `M-x org-glance-materialize`. The
[preview](../../src/view/org-glance-material.el) shows the child read-only.
History can also open the parent. If another child of the first event
arrives, both tips remain visible. Neither directory order nor modification
time picks a winner. Restore, publication and deletion stay disabled while
the family spans multiple locations. Rebuilding leaves the source files in place.

## Ambiguous storage

The census stops if a split contains a duplicate event, a missing parent,
a linked or damaged source, or a legacy claim. It also stops if a directory
claims multiple matching owners, the paths disagree on exact ownership,
or the same exact owner is present in portable and local storage.
Different exact owners in separate storage roots remain distinct. The same
checks apply to both warm and cold censuses, including legacy-only physical
locations. A failed staged census leaves the previous committed Row readable.

For example, if `ar/ticle-case` and `Ar/ticle-case` both contain the same
event for `Article-case`, the refusal identifies the Headline and both paths.
It reads a title from a digest-verified Snapshot at each path when available,
even during a cold rebuild. An unreadable or linked source leaves the path
in the error without a title. This diagnostic uses the stored families
directly so it can report the conflict before cache publication.

Ordinary reads of legacy-only roots use their exact path spelling before
conversion. Refresh runs a new census for older cache proofs. If a family
directory changes spelling, refresh updates the projected Snapshot paths
even when the event set is identical. A clean Git delta reconciles the
current immutable owner at each changed portable path. A deletion or
replacement also reconciles the prior exact IDs for that ASCII comparison
name from the committed cache. This withdraws stale proof without
revisiting unrelated directories. An unresolved location still selects
a complete census. The paired regression follows
[Glance’s stored-owner rule](https://gitlab.com/rails-to-cosmos/glance/-/blob/3d2cb92f6e47ad7b5fb62cfc6140e2f751ac9004/src/Data/Org/Version.hs).

The [peer cache tests](../../test/test-cache.el) exercise a local append,
foreign and ambiguous owners, separate roots and targeted refresh. The
[migration tests](../../test/test-migrate.el) cover fresh conversion,
interrupted claims, invalid envelopes, concurrent replacement and refusal
during warm refresh.
