# Read-only migration of legacy SQLite caches

On graph opening, org-glance may find a shared `glance.sqlite3` from an earlier
cache format and no private `org-glance.sqlite3`. The
[migration](../../src/data/org-glance-cache.el) reads the old SQLite schema from a
read-only attachment and copies the committed snapshot into a staged database.
The staged transaction retains org-glance-owned Rows and checks the schema
version. Publication creates the private cache only if another process has
not already created it.

## A legacy WAL database without sidecars

SQLite may refuse a read-only attachment if the file header declares WAL mode
and the matching WAL and shared-memory sidecars are absent. When that happens,
org-glance can use the main file if both sidecars and any rollback journal are
absent and the resolved path, identity, size and timestamps stay stable across
a copy. The copy lives in the private migration directory. SQLite attaches
that copy as immutable for this migration. If source evidence changes during
the copy, the migration reports the original attachment failure and leaves
the legacy cache available for a retry.
[SQLite read-only WAL databases](https://sqlite.org/wal.html#read_only_databases),
[SQLite URI options](https://sqlite.org/uri.html#recognized_query_parameters).

On macOS with Emacs 31.2 and SQLite 3.54, migration without sidecars took
6.541 ms at the median of seven attempts. The original implementation failed
all seven attempts. The fallback copied 106,496 bytes of the main file and
used 266,392 bytes of sampled staging space. Importing the fixture with a live
WAL copied no main-file bytes and used 159,896 bytes of sampled staging space.
The space figures are observations at SQLite close boundaries. The timings
measure the migration call.

When a peer has an active WAL, SQLite reads the live legacy attachment in
read-only mode. SQLite's snapshot includes committed WAL transactions and
excludes uncommitted changes. A failed attachment with existing sidecars leaves
all legacy files in place. The staging directory is removed on success or
failure.

The [bug report](../bugs/2026-12-16-legacy-cache-read-only-wal.org) records the
Emacs and SQLite version difference. The [migration tests](../../test/test-cache.el)
exercise read-only attachment and the imported Rows through the graph cache.
