# How org-glance interprets headlines when settings change

A workflow edit can change the state, priority and title of thousands of
headlines while the source files stay unchanged. O4 separates stored facts
from their interpretation. As soon as org-glance observes new settings, it
can reclassify eligible headings. Other headings still need reconciliation.

## 1. Architecture

```text
                 Shared immutable versions
                             │
               ┌─────────────┴─────────────┐
               ▼                           ▼
        org-glance                      Glance
        private SQLite                 private SQLite
               │                       │
               ▼                       ▼
        Reader interprets          Service prepares a Store
        eligible rows              when settings change
               │                       │
               ▼                       ▼
             Emacs                 Web and MCP
```

Both clients own their private caches and configuration. The Emacs reader
uses the native settings visible to its read. Glance
0.7.36.0 enables live workflow changes unless disabled at startup with `GLANCE_CLASSIFY_ON_READ=0`. A settings
save or watcher notification can prepare a replacement Store. Each request
reads a single published Store.

Glance can reuse live records when the recognized vocabulary and tag scopes
stay the same. A vocabulary change needs one eligible heading per source and
a matching cached document. Glance checks the source path, digest, old fields
and spans before updating the interpretation. A failed proof or a mixed
batch takes the ordinary source-loading path. Publication checks the Store
revision so a concurrent edit cannot be overwritten. See the [Glance
implementation](https://gitlab.com/rails-to-cosmos/glance/-/blob/e71adb252954619cdbf6f8c4e6aa341cdf34baa0/docs/architecture/processes.md#live-workflow-changes).

## 2. Why classification matters

Consider this stored headline.

```org
* PLAN [#A] Read a book :book:
```

Its interpretation depends on whether the effective workflow recognizes `PLAN` as a TODO keyword.

| Field        | PLAN recognized | PLAN unrecognized       |
|--------------|-----------------|-------------------------|
| State        | `PLAN`          | Empty                   |
| Priority     | `A`             | None                    |
| Title        | `Read a book`   | `PLAN [#A] Read a book` |
| Tags         | `book`          | `book`                  |
| Headline ID  | Unchanged       | Unchanged               |
| Content hash | Unchanged       | Unchanged               |

A priority cookie counts as metadata only at the start of the heading or immediately after a recognized state. If `PLAN` becomes ordinary title text, the cookie following it becomes title text too.

By default the reader can derive the new interpretation from information already in SQLite. With classification disabled it serves the last committed interpretation until reconciliation completes.

## 3. What SQLite stores

When classification is enabled, org-glance adds a **heading receipt** to its private metadata payload. A simplified example for the book headline looks like this.

```json
{
  "_orgHeading": [
    "* PLAN [#A] Read a book :book:",
    null,
    ["book"],
    false
  ],
  "_orgTodo": []
}
```

The four entries in `_orgHeading` hold the original heading line, an optional explicit title override, the authored collection tags and a flag for possible radio targets. A fifth entry can hold the parsed heading facts needed to verify a writer override. The separate `_orgTodo` field carries source-local workflow declarations.

These fields let the reader reinterpret ordinary headings without opening the source files. The receipt lives in the private SQLite cache. It requires no change to canonical storage, immutable events or the write-ahead log (WAL).

See `org-glance-cache--context-record` in [org-glance-cache.el](../../src/data/org-glance-cache.el).

## 4. What happens when settings change

Suppose you add `PLAN` to your workflow.

```text
org-glance-configuration changes
        │
        ▼
Read and validate configuration
        │
        ▼
Publish new settings in memory
        │
        ├── Update other initialized graphs in the Emacs session
        ├── Invalidate affected views
        └── Schedule necessary background reconciliation
```

For example, two trees in one Emacs session observe the same Lisp value.

```text
~/sync/views     ──┐
                   ├── org-glance-configuration in this Emacs session
~/sync/work      ──┘
```

Refreshing settings through `views` also updates `work`. Each graph
independently determines whether its parsing dependencies have changed
and whether it needs reconciliation. Glance and separate Emacs sessions
keep their own settings.

A settings change publishes a detached native snapshot. Its revision
identifies the settings value. Dependency fingerprints still track
recognition, classification, policy and presentation independently.
See the [native settings walkthrough](2027-01-01-native-emacs-configuration.md)
for Custom saves and worker inputs.

If a reload fails, org-glance retains the previous usable settings and reports the failure. If scheduling reconciliation for a peer fails, a later validated refresh retries that peer. A nested callback that publishes newer settings takes precedence over the earlier refresh.

See `org-glance-config:refresh` and `org-glance-config--publish-peers` in [org-glance-config.el](../../src/data/org-glance-config.el).

## 5. What happens when you read a headline by ID

The peer fixture reads headline metadata through
`org-glance-graph:live-meta`. This point read delegates to the cache and
returns the metadata for a live headline. See the [point read](../../src/data/org-glance-graph.el) and [fixture](../../test/classification-peer.el).

```text
org-glance-graph:live-meta
        │
        ▼
Acquire a committed SQLite snapshot
        │
        ▼
Read metadata and the heading receipt
        │
        ├── Missing or invalid receipt,
        │   or possible radio targets ──► Use committed metadata
        │                                 and check reconciliation
        ▼
Resolve the current workflow
        │
        ▼
Has recognition of the heading changed?
        │
        ├── No ────────────────────► Reuse original metadata
        │
        └── Yes
             │
             ├── Alternate available ► Reuse that interpretation
             │
             ▼
        Parse the heading with Org
             │
             ▼
        Return updated metadata
```

The classifier uses Org's native parser when it needs a new interpretation. It can recalculate TODO state, fallback title, explicit priority and COMMENT status. An explicit title property remains authoritative. A receipt flagged for possible radio targets bypasses the classifier and marks the read as dependent on the committed generation. Tags and archive membership can change too. For example, on Emacs 29.2
`* PLAN :work:` can lose its tag when PLAN becomes the only recognized
keyword and Org reads `:work:` as the title. The installed Org parser
determines the interpretation. A stored tag or archive override that differs
from the old parse survives the change.

A tag query must admit rows that could gain a tag. It considers the effective
committed tags, including a validated writer override, and the authored tag
suffix. The filter then checks the interpreted row. The original suffix
still determines which tag workflows participate in parsing.

The same mechanism serves point reads, filtered selections, pickers and state choices. Active and done membership can change even when the state string stays the same, so filtering also uses the current workflow.

### Previously returned metadata stays stable

Suppose one operation already holds a metadata object where `PLAN` is part of the title. A settings change then makes `PLAN` a TODO keyword. The classifier creates a separate interpretation. The earlier object retains its original title.

This matters for nested queries, open editors and operations spanning a settings change. A nested point read also gets its own parsing buffer so it cannot overwrite the outer heading.

See `org-glance-cache--classify-entry` and `org-glance-cache--classified-frame` in [org-glance-cache.el](../../src/data/org-glance-cache.el).

## 6. How reuse works

| Level          | Cached information                                | Lifetime                                                           |
|----------------|---------------------------------------------------|--------------------------------------------------------------------|
| SQLite         | Metadata and heading receipts                     | Until the corresponding projection is updated or rebuilt           |
| Reader         | Decoded metadata, receipts and ordered selections | One committed database generation                                  |
| Classification | An alternate heading interpretation               | While the reader entry remains valid and the alternate is retained |

When SQLite's `data_version` changes, the reader invalidates the associated in-memory information. When only configuration changes, the reader can reuse decoded source facts. Each reader retains up to 32,768 decoded receipt entries and eight selection frames. On a frame miss at capacity it clears the frame table. Workflow regexps are cached per reader and settings snapshot. A miss at 128 scopes clears that table, and a settings replacement starts a new one. Each retained receipt holds at most one alternate interpretation.

For example, with the same committed source and reader, the following sequence needs only one new interpretation of the book headline.

```text
Initial workflow       TODO DONE
                          │
                          ▼
Add PLAN               Parse affected headings
                          │
                          ▼
Remove PLAN            Reuse original interpretation
                          │
                          ▼
Add PLAN again         Reuse alternate interpretation
```

One temporary buffer serves a selection that needs heading reparsing. Operations that reuse existing interpretations skip that allocation.

### Measured effect

The [archived verification](https://github.com/rails-to-cosmos/org-glance/blob/4b56f885f51aff360c99bee9621ef4f5af0416b3/docs/tasks/o4-classification/results.org#final-writer-and-reader-verification) compared two opt-in implementations on 10,000 headlines. These historical medians predate the tag and identity repairs below.

| Operation                                              | Earlier implementation | Final verification |
|--------------------------------------------------------|-----------------------:|-------------------:|
| Median picker latency across repeated workflow changes |                 611 ms |              60.507 ms |
| Median warm tag selection                              |                 608 ms |              13.974 ms |
| JSON decodes per warm tag selection                    |                 10,000 |                  0 |

The two first changes affecting every heading took 423.2 and 479.1 ms. These measurements isolate foreground reads while background refresh is held back. They exclude the cost of the background worker.

The 1.66.1.0 repair comparison used Emacs 29.2, 1,000 managed families and seven samples per operation, with baseline and candidate order reversed for the second run. With readers closed before each sample, the repair added 2.2–4.2 ms to the median dense tag query, 4.0–4.2 ms to the two-tag intersection and 6.9–7.6 ms to the absent-tag query. These costs reflect checking both the effective payload and the authored suffix for candidates. Warm intersections stayed below 0.5 ms. Exact reads added 2–5 µs for identity validation. Fingerprints and work counters matched for the measured inputs. The cold tag costs were accepted for opt-in use. See the [pinned paired results](https://gitlab.com/rails-to-cosmos/glance/-/blob/e71adb252954619cdbf6f8c4e6aa341cdf34baa0/docs/tasks/todo/one-change-log/conversation/o4-review-evidence/comparison.md) and [adoption decision](https://gitlab.com/rails-to-cosmos/glance/-/blob/e71adb252954619cdbf6f8c4e6aa341cdf34baa0/docs/tasks/todo/one-change-log/conversation/06-user-cold-tag-costs.md).

### Reuse during writes

The graph parser reuses the latest declaration-free workflow resolution within a source operation. It checks settings identity and ordered tag names. File-local declarations get their own resolution. Eight same-scope headline writes went from 24 native workflow resolutions to one.

Private reuse also protects callers from each other. Org receives independent keyword strings, and each returned cycle owns its separator. Editing a returned list or string cannot change the next parse.

See [org-glance-graph.el](../../src/data/org-glance-graph.el) and the [write and ownership tests](../../test/test-graph.el).

## 7. Why reconciliation still exists

Some configuration changes affect information beyond the heading itself.

| Information                                      | How org-glance handles it                  |
|--------------------------------------------------|--------------------------------------------|
| TODO state, fallback title, priority and COMMENT | Read-time classification for eligible rows |
| Active and done meaning                          | Current workflow                           |
| Authored tag suffix | Stored workflow input |
| Visible tags and archive flag | Reparsed when recognition changes, preserving writer overrides |
| Potential radio links and body-derived relations | Background reconciliation                  |
| Previously unparseable content                   | Background reconciliation                  |
| Old cache rows without receipts                  | Committed metadata until rewritten         |
| Missing or damaged projections                   | Verification and recovery                  |

For example, recognizing a word as a TODO keyword can change whether Org interprets it as a radio link. The heading receipt alone cannot establish every body-derived relationship.

The configuration fingerprint records which parsing configuration produced the committed projection. org-glance retains that fingerprint and background reconciliation for the cases that need more evidence. Eligible headings can reflect current settings while a more comprehensive reconciliation runs.

## 8. How this relates to missing headlines

Three questions help distinguish a configuration issue from a storage or recovery issue.

| Question                                                              | Authority                                 |
|-----------------------------------------------------------------------|-------------------------------------------|
| Which headline version is current, or are there conflicting versions? | Immutable version history                 |
| Does SQLite accurately represent that history?                        | Inventory verification and reconciliation |
| What does that headline mean under current settings?                  | Classification                            |

For a headline that appears in a picker but cannot be opened, start with the first two questions. Reinterpreting a title cannot resolve conflicting versions or restore a missing row.

During implementation, a recovery test exposed a case where an older WAL record could restore outdated metadata and relations after SQLite cache loss. Recovery now uses the current immutable event when the WAL describes different content. A writer override must match the logical headline ID and the source digest. If the cached override belongs to another headline or lacks an ID, the reader uses the valid family row. A legacy headline may have no family row. In that case the cache skips the misplaced record, and compatibility reads can still use the committed WAL. Reconciliation discards the misplaced override.

An exact address names a logical ID and an event. In either mode, a current
or recovery payload with a missing or different logical ID cannot supply
metadata for that address. Conflict and rejected rows keep their exact
version addresses. This check protects identity even if the cached JSON
is syntactically valid. The [reader](../../test/test-cache-readers.el) and
[cache](../../test/test-cache.el) regressions cover tag and identity
boundaries.

## 9. Consistency with Glance

The [cross-client test](../../test/classification-peer.py) reads twelve
Emacs point results and compares their IDs and fields with the Glance HTTP
listing. It initializes equivalent rules in each client, then compares five
state filters and checks ordering before and after independent settings
changes. It repeats the checks after restarting Glance and reconciling
org-glance. Source digests must stay unchanged. Glance includes
COMMENT in the displayed title. org-glance returns a separate flag.

The fixture uses the Emacs default and inherits the Glance switch from
the invoking environment. Glance and Emacs have independent opt-outs.
It includes tag workflows, local declarations and letter priorities and
checks agreement on the five state queries. Per-tag done membership has
separate Emacs coverage, and the twelve-headline fixture measures neither
client's performance. See the [Emacs assertions](../../test/classification-peer.el)
and [pinned release checks](https://gitlab.com/rails-to-cosmos/glance/-/blob/e71adb252954619cdbf6f8c4e6aa341cdf34baa0/docs/tasks/todo/one-change-log/conversation/07-release.md).

## 10. Upgrading and opting out

The [default-on comparison](../performance-evidence/2026-12-16-o4-default.tar.gz) used 100 headlines on Emacs 29.2. The two runs reversed the order of the builds. The reader can reuse metadata, while writers now prepare heading receipts. A hundred warm point reads went from 100 deserializations to zero. Reindexing still read 100 blobs in both modes.

| Operation | Previous default (ms) | New default (ms) |
|---|---:|---:|
| Batched insert | 1005–1012 | 1189–1199 |
| Reindex | 433–434 | 528–533 |
| Full Overview refresh | 5.94–6.23 | 4.10–4.24 |
| One-row refresh | 2.75–2.78 | 3.60–3.62 |
| Fetch 100 headlines individually | 10.45–10.52 | 12.76–13.02 |

These timings cover ordinary use. The earlier workflow measurements used a different fixture and measured the cost of changing settings.


Starting with 1.67.0.0.20261216.0, classification is enabled by default.
Run `M-x org-glance-rebuild-cache` once per existing tree to populate its
private cache. Use `M-x org-glance-cache-status` to check its state.
Older rows keep their committed interpretation until refreshed.

| Behavior | Default | With classification disabled |
|---|---|---|
| Settings propagation to initialized graphs in the Emacs session | Yes | Yes |
| Write new heading receipts | Yes | No |
| Immediate reclassification of eligible headings | Yes | No |
| Background reconciliation | Yes | Yes |

First-time classification can pause Emacs. Receipts added about 1.4 MB across two private metadata columns in the 10,000-headline fixture. To opt out, add this to your Emacs configuration.

```emacs-lisp
(setq org-glance-cache-classify-on-read nil)
```

Set the variable to `t` to re-enable classification. Refresh, reindex and rebuild workers inherit the caller's setting when launched.

## Where the design leads

Content history answers what was written. The storage projection records what is available locally. Configuration determines how readers interpret it.

This distinction also matters for a future unified change log. Publishing a new version and changing a workflow have different consequences. The change-log rollout remains a separate project.

The next decision is whether more configuration-dependent facts can be safely derived on demand. Retiring configuration-wide invalidation requires verified replacements for the remaining cases, including cold-cache recovery, and acceptable first-change costs.

## Further reading

- [Classification inventory](https://github.com/rails-to-cosmos/org-glance/blob/4b56f885f51aff360c99bee9621ef4f5af0416b3/docs/tasks/o4-classification/inventory.org)
- [Implementation and decisions](https://github.com/rails-to-cosmos/org-glance/blob/4b56f885f51aff360c99bee9621ef4f5af0416b3/docs/tasks/o4-classification/task.org)
- [Performance measurements](https://github.com/rails-to-cosmos/org-glance/blob/4b56f885f51aff360c99bee9621ef4f5af0416b3/docs/tasks/o4-classification/results.org)
- [Benchmark reproduction](https://github.com/rails-to-cosmos/org-glance/blob/4b56f885f51aff360c99bee9621ef4f5af0416b3/docs/tasks/o4-classification/bench/run.org)
- [System invariants](../invariants.org)
