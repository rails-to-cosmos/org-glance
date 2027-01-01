# Configure org-glance in Emacs Lisp

Updated 2027-01-01.

org-glance uses `org-glance-configuration` in each Emacs session. Glance
owns its settings independently. Both clients still exchange Org
headlines, immutable History, and established store and notification data.

## Change a workflow on a disposable graph

1. Start Emacs on a disposable graph with `org-glance-configuration` set
   to `nil`. Open `* PLAN Alpha` in Overview. Glance and Emacs initially
   treat `PLAN Alpha` as Title text when both use built-in cycles.
2. In Emacs, set `org-glance-configuration` to
   `'(("todoCycles" . [(("active" . ["PLAN(p!)"]))]))` and refresh.
   Check the already open graph. Emacs shows active `PLAN` and Title
   `Alpha`. Glance still shows `PLAN Alpha` as Title text. The original
   Org document stays intact.
3. Set the same rule independently in Glance. Compare state, Title and
   generated Org headers after both refresh. Material and Overview
   use generated headers for interpretation and keep them outside the
   canonical Snapshot bytes. See the [classification walkthrough](2026-12-16-o4-system-design.md).
4. Open Settings in Emacs and save a changed cycle. With `custom-file`
   unset, observe the updated session settings. With a separate Custom
   file configured, save again and load that file through the usual
   startup sequence in a fresh Emacs. Check the saved value. Your init
   file and Glance settings stay outside this write path.

## How a save reaches an open graph

The snapshot owner converts the nested alist to internal objects and
keeps its own copy. A revision identifies the settings value. Alist key
order leaves the revision unchanged and vector order is significant.
Warm reads reuse the observation while the Lisp value stays equal.

A Settings or layout save edits a detached copy. The writer compares
the expected revision before and after preparation. On conflict the
user can refresh or reconcile the original draft. A valid change
refreshes initialized graphs in the current Emacs session. Changes to
parsing dependencies can queue background reconciliation. A failed
reload retains the previous usable settings. The initiating graph can
retry a peer's failed update on the next validated refresh.

[Snapshot owner](../../src/data/org-glance-config-state.el) and
[graph settings](../../src/data/org-glance-config.el).

## Follow the settings into a worker and checkpoint

Cache reconciliation and manual reindex run batch Emacs workers. The
launcher sends a nonempty Lisp settings value as one record on the
worker's private stdin pipe. With default settings the worker uses its
ordinary startup. It checks the current settings revision before
publishing staged work. The process receives settings data without a
settings file or a settings payload in its command line.

Checkpoint sealing checks the observed revision against the current
Lisp snapshot. Its projection contract incorporates that revision and
the relevant Org settings in the configuration digest. Hydration checks
its own effective configuration and can use normal replay when the
checkpoint is incompatible. The checkpoint's authority inventory remains
a list of graph data paths.

[Worker launcher](../../src/data/org-glance-core.el),
[cache reconciliation](../../src/data/org-glance-cache.el),
[manual reindex](../../org-glance.el) and
[checkpoint projection contract](../../src/data/org-glance-checkpoint.el).

Change a TODO rule while reconciliation is running. The worker completes
with the detached settings it received, without process-local text
properties. The parent compares the worker revision to its latest
observation. When the revision changed and the cache still needs new
parsing rules, it schedules a follow-up immediately. No point read or
timer is required. The [worker tests](../../test/test-config.el) exercise
a gated process and a keyword carrying an Emacs buffer property.
