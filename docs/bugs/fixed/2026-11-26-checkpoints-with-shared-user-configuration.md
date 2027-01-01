# Checkpoints with shared user configuration

**Status** Fixed

Historical report. The checkpoint now binds the native settings revision
directly. See the [native settings walkthrough](../../system-design/2027-01-01-native-emacs-configuration.md).

[The shared configuration change](https://github.com/rails-to-cosmos/org-glance/commit/7eed19fc07d4a859eee05a174e6406ea3559c93f)
made checkpoint sealing fail after ordinary initialization. The portable authority inventory requires graph-relative paths. The selected
user configuration lies outside the graph. Both inventory readers now include graph-local
configuration and bind external configuration through the projection digest.

`org-glance-test:checkpoint-shared-user-configuration` reproduced the seal
failure. It verifies hydration with identical bytes at a different path and
refusal after a content change or replacement with a symlink.

Hydration now revalidates the selected checkpoint's configuration digest before
publishing the staged cache. `org-glance-test:checkpoint-config-change-before-publication`
changes the shared configuration while hydration reads the selected artifact.
The graph adopts the new revision before stage creation. With only the
inventory repair applied, hydration committed the older projection. The
publication recheck rejects that checkpoint.

`org-glance-test:checkpoint-seal-requires-current-configuration` changes shared
parsing rules after cache refresh. Before the seal guard, the command published
the old cache under the new configuration revision. Sealing now compares the
observed and on-disk revisions and requires a current projection.
