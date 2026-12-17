# Read-only migration of legacy SQLite caches

## You open a graph after upgrading

The graph has a shared `glance.sqlite3` and no private `org-glance.sqlite3`.
You saved a headline before closing the old client. If a peer still has a
live WAL, the [migration](../../src/data/org-glance-cache.el) reads the
committed save through SQLite’s read-only attachment. The peer’s uncommitted
edits stay out of the private cache.

1. Attach the legacy database read-only. Use the fallback below only if
   SQLite refuses a WAL-mode database without sidecars.
2. Stage the committed snapshot, retain org-glance-owned Rows and check
   the schema version in the staged transaction.
3. Publish only if no other process has created the private cache.
4. Remove staging on success or failure.

## A legacy WAL database without sidecars

If the main file still declares WAL mode, SQLite may refuse attachment
after the WAL and shared-memory files disappear.

| Evidence | Action |
| --- | --- |
| Either sidecar or a rollback journal exists | Leave legacy files intact on attachment failure. |
| All three absent | Copy the main file into private staging. Check resolved path, identity, size and timestamps across the copy. |
| Evidence changed | Report the original attachment failure. Preserve the legacy cache for retry. |
| Evidence stable | Attach only the private copy as immutable for this migration. |

See [SQLite WAL](https://sqlite.org/wal.html#read_only_databases),
[URI options](https://sqlite.org/uri.html#recognized_query_parameters),
[version differences](../bugs/2026-12-16-legacy-cache-read-only-wal.org)
and [graph cache tests](../../test/test-cache.el).

## Measurements

On macOS, Emacs 31.2 and SQLite 3.54, all seven original sidecar-free
attempts failed. Median migration time with fallback was 6.541 ms over
seven attempts. Space samples were taken at SQLite close boundaries.

| Fixture | Main bytes copied | Staging bytes |
| --- | ---: | ---: |
| No sidecars | 106,496 | 266,392 |
| Live WAL | 0 | 159,896 |
