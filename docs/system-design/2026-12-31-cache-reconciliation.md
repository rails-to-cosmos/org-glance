# Retry incomplete families during cache reconciliation

A sync leaves one previously indexed Headline without its admitted event
directory. Another family has a rejection envelope that cannot be admitted.
The cache keeps both families' last accepted History. The second verification
checks these families against their sources. If their inventory and incomplete
state still match the committed cache, it skips building a new generation.

A later sync can repair the rejection in its existing directory. The worker
rechecks that family's observation even when its event directory names are
unchanged. Once History is complete, it prepares the recovered family and its
compatibility projection and checks the source again before publishing.
Known schema, parser-contract and detached-row faults still request broad
repair. A stale source inventory still triggers normal census or Git delta
work, and retained families remain eligible for retry.

When a batch changes several target IDs, the compatibility projection uses one
scan of current family relation records to identify affected sources. It
repairs each source's outgoing edges after the changed Headlines are projected.
A source linking to a target that previously had no row can now resolve that
edge on the same pass.

The batch worker sends structured progress alongside diagnostic text.
The parent assembles complete records even when one process read contains
several lines or only part of a line. Each run keeps its own log buffer.
Closing that buffer detaches it from the worker. The parent still collects
progress and can cancel the job through the worker's ticket.

The worker announces the inbound relation lookup, generation validation
and publication before entering those operations. Checkpoints record the
most recent heartbeat. A long SQLite call can delay the next heartbeat.
The parent keeps bounded run and phase history in memory by canonical graph
directory. A warm check with no publications, projected families or
applied notices finishes quietly.

A successful background worker sets the next routine check relative to
completion. The notification check still wakes the worker when there are
unread EXTERNAL bytes. A spent torn final line alone has no work to wake,
even though it has yet to reach a normal newline boundary.

The [cache tests](../../test/test-cache.el) hold admitted evidence private,
restore it after source repair, count projection scans and check that another
SQLite connection sees no publication for an unchanged retained family.

## Two sessions open the same graph

An Emacs daemon and a second Emacs open the same graph, one through a symbolic
link. Both resolve the same canonical directory. They register separate
process leases in a host- and graph-specific directory under
`~/.cache/org-glance/sessions`. Registration occurs before an interactive
session can initialize the graph. The newest live Emacs takes precedence
for automatic synchronization. The older session reports the newer process
and continues to serve committed reads.

On a new graph, `org-glance-init` checks ownership before creating the
graph directory. The graph observes the current Lisp configuration.

An inventory tick in the older Emacs withdraws its own worker's ticket,
which lets the worker discard unpublished changes at its next checkpoint.
Workers also carry their parent's identity and recheck it before publication.
The waiting pilot stops polling while displaced, and explicit reconciliation
reports a refusal. If the older Emacs opens the graph for the first time, it
defers WAL healing, schema migration and other bootstrap writes until it
regains ownership. A failed initial bootstrap withdraws the new registration.
An unverified empty index reports that the newer session must verify it
before an empty result can be shown.
Unregistered batch reads skip session lookup. A warm committed read can
reuse its ownership observation for up to 100 ms. Worker checkpoints,
explicit writes and cache publication check ownership independently.

The background worker holds a separate SQLite writer transaction in the
same coordination directory. It remains available across cache-directory
replacement. Each launcher tries the guard without waiting before starting
its worker. A busy guard leaves the progress buffer alone. A guard-open
failure reports its path and respects the usual retry interval. Different
graphs and hosts acquire their own guards.

If both launchers check before either worker starts, the worker that
acquires the guard reconciles the graph. A losing worker exits without
spending notification bytes or recording completed or failed refresh.
Process exit releases SQLite ownership, including after a forced stop.
A remaining older session can resume at the next eligible check.

## Retry a racing pilot worker

The pilot worker can retry publication three times from fresh evidence. If
all three attempts race, the next change-log tick can launch one prompt
retry. A busy worker guard leaves that retry available. If the replacement
also races, the next attempt waits for the normal refresh interval.
Cancellation and other failures use the normal interval immediately.
Polling remains paused until a worker verifies the shared sources and
publishes a current cache. Any prior committed offsets remain in place.

## Read and keep a draft during handoff

The displaced session can inspect History, committed rows and canonical
content. It refuses to save a Material draft before normalizing its text
or completing a pending publication. Explicit writes through the graph,
configuration, History and checkpoint commands also check ownership.
The editor keeps its draft or pending receipt for a later save.

Reads still populate in-memory property and tag views. A displaced reader
leaves old sidecars and pending notifications in place. Overview can render
in memory when there is no usable artifact. Agenda keeps its text in a
read-only Org buffer. Org requires an existing path, so the buffer visits
an empty temporary file outside the graph. The file is deleted when the
source buffer closes, when Agenda replaces its source, or on normal Emacs exit.

## Verify daemon handoff on Linux

Run `make podman-sessions` from the org-glance checkout. The target starts
three real foreground Emacs daemons inside one network-disabled disposable
container. The target reuses the installed dependencies in the Podman image,
copies the checkout from a read-only mount and recompiles it before running
the test. If the image is missing, the target builds it first. All three
daemons use a temporary home and a shared test graph. They open
the same graph through its original path and a symlink, including a late open
from an older daemon. The test checks warning cadence, committed reads,
refused writes, notification ownership and recovery after both forced and
normal owner exit. With Python and Eask dependencies available, the same
driver runs directly via `python3 test/session-daemons.py`.
