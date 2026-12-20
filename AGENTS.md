# org-glance — working conventions

## Commit gate

Before every commit, run focused correctness tests and all applicable performance checks for each changed behavior.
Fix unexplained latency or work-counter regressions before committing. Shipping a regression requires explicit user acceptance.
Run Linux cases skipped on macOS in a disposable Podman container with native dependencies. Verify execution and record results.

| Change | Required contracts | Measurements |
| --- | --- | --- |
| Write analysis | `graph-write-analysis-work-contract`, `virtual-save-family-work-contract` | `make bench-graph`, `make bench-material` |
| Point reads | `graph-point-read-work-contract`, `cache-point-addresses-use-indexes` | `make bench-graph`, `make bench-readers` |
| Editors or pickers | `virtual-save-family-work-contract`, `cache-decodes-equal-payloads-once-per-snapshot`, `material-candidates-linear-label-counting` | `make bench-material`, `make bench-interactive` |
| Completion | `picker-projection-reuses-unchanged-snapshots`, `picker-projection-keeps-pinned-snapshots`, `overview-selection-restores-gc-before-prompt` | `uv run --locked python tools/bench.py interactive --baseline COMMIT --quick --samples 5 --pairs 3` |
| Configuration reads | `org-glance-config-file-test-warm-read-work` | Optional timing with `OG_CONFIG_BENCH=1 OG_CONFIG_READ_FIXTURE=FILE eask run command test` |
| Extraction | `extract-table-warm-work-contract` | Compare clipboard latency with `uv run --locked python test/bench-clipboard.py --baseline COMMIT` |

For completion, compare Overview, Materialize and Open through entry to `completing-read`. Require equal candidate fingerprints and no unexplained latency or decode-count regression.

## Build / test

- Before merging, run `make pre-merge GLANCE_HOME=/path/to/glance` on the
  exact candidate pair. Retain the two source hashes. Missing Podman, a
  missing peer or a skipped check blocks the merge. See the
  [paired walkthrough](docs/system-design/2026-12-16-one-change-log-system-design.md#paired-linux-gate).


- `eask recompile` must compile without warnings.
- `eask run command test` runs ERT including work-counter contracts.
- Run `make bench-check` for Python benchmark changes. Set `OG_VERTICO` to a Vertico directory for the terminal smoke test.
- `OG_BENCH_QUICK=1` selects quick production benchmarks for the Make targets above.
- `uv run --locked python tools/bench.py NAME --baseline COMMIT --quick` compares committed production code with one driver. Accepted timings live in `docs/invariants.org`.

## Documentation

- Use Org files and Org links, including `[[file:foo.org::*Design][Design]]` for sections.
- Update the affected walkthrough before reviewing each design change and share its link after the step passes.
- Publish Markdown walkthroughs as `docs/system-design/YYYY-MM-DD-slug.md` using the original publication date. Link from “System design” in `docs/index.org`.
- Keep `docs/tasks/` local. Published links must target tracked evidence or pinned revisions.
- Name proposals `docs/proposals/YYYY-MM-DD-slug.proposed.org`. Rename to `.done.org` on implementation.
- With every code change, grep `docs/` including proposals and update affected docs. Pair file-and-line citations with Git commit links.
- When adding, renaming or redefining a drawer property, content marker or file keyword, update `docs/properties.org` with its rule, writers and readers.
- For user-visible changes, add a `CHANGELOG.org` bullet naming the command, key or file under `* Unreleased` → Added, Changed, Fixed or Removed. Internal refactors are exempt.
- Follow Keep a Changelog with date-based versions. On bump, rename `Unreleased` and open a fresh one.
- Keep facts to one line each here, in `CHANGELOG.org` and in `docs/invariants.org`. Put measurements and reproductions in the latter, rationale and history in `docs/proposals/`.

## Global invariants

Every change must preserve [all invariants](docs/invariants.org). Consult the corresponding numbered entries for binding details, exceptions and evidence.

1. Append WAL records. Physical last wins. Never order by or restamp `seq`.
2. Write atomically. Commit MANIFEST before truncation.
3. Rebuild only broken MANIFESTs.
4. Schema tables control field order and encoding. Append fields and vectorize lists.
5. Compute metadata before writing. Publish canonical blobs before WAL. Rebuild derived indexes.
6. Validate IDs before filesystem access. Preserve spelling.
7. Compare full store snapshots. Lock JSON transactions with shared mkdir/revision locking.
8. Union-merge Git conflicts using the WAL allowlist and per-index merge rules.
9. Demote auxiliary failures. Propagate explicit plugin enable and family projection failures. Leave failed publications retryable.
10. Flag stale views and refresh on demand. Rebuild when uncertain.
11. Refuse or skip draft overwrites. Deleting unsaved edits requires informed consent and tombstoning before discard.
12. Parse sources in temporary buffers via `org-glance--org-mode`.
13. Canonicalize tags and relation kinds at every boundary. Validate tags only at creation.
14. Keep crypt plaintext off disk. Purge occurrence snapshots on encryption. Open sealed and harden before explicit decryption.
15. Always display Title.
16. Persist per-tag column denylists, order and sort separately.
17. Never persist transient filter state. Explicit reference layouts use scope keys.
18. Resolve whole relation layouts by anchor, ordered tag pairs, then latest application.
19. Delegate table mutations to material. Isolate bulk failures per row.
20. Build self-contained Overview headings from metadata alone.
21. Keep managed properties outside authored text. Reload the stash and preserve modes on revert.
22. Announce material normalization. Seal crypt blocks.
23. Derive LLM sessions live per graph without persistence or full scans.
24. Restore row and cell after refill.
25. Address links by enclosing item path and label. Break ties by target.
26. Load plugins defensively, remove then append UI registrations and never unload.
27. Parse sealed publication bytes. Complete event, WAL and projection before save succeeds.
28. Rewrite crypt blocks last to first.
29. Preserve uppercase `ARCHIVE` as bookkeeping outside collection tags.
30. Distinguish unknown, tombstone and metadata. Use committed `live-meta` for read-only points.
31. Require table from material only at call time.
32. Recover complete final WAL records. Discard only torn open-segment tails.
33. Reconciliation folds external hints in one append before advancing the cursor.
34. Verify byte offset and both digests. Rotate notifications without rewriting them.
35. Keep caches private. Distinguish raw SHA-256 from normalized content SHA-1. Prepare off-lock and serialize atomic commits without replacing the live file.
36. Share graph instances by canonical directory truename.
37. Keep core independent of top-level `org-glance.el`.
38. Preserve editable LOGBOOK entries. Add missing relations on open and revert. Use source creation times except for legacy roots. Display current target state and title while preserving authored links.
39. Publish canonical immutable children. Verify migrated roots before retiring legacy claims.
40. Retain all events. `tree.headlineHistoryDepth` limits projected ancestry (zero exposes all). Saving a readable rejected leaf joins all structural leaves.
41. Trust immutable family inventories. Revalidate frontier stamps on reuse and all stamps during exhaustive repair. Revalidate selected source identity and stamps. Reread symlinks.
42. Keep compatible reads passive. Serve committed rows during settings reconciliation.
43. Bind checkpoint rows, inventory and WAL evidence to one observation.
44. Publish full recovery as one complete cache generation.
45. Reconcile only changed immutable families after clean Git transitions.
46. Include portable and local roots in immutable family authority.
47. Decrypt in scratch space before selection. Require acknowledged publication. Keep extracts out of PRIMARY, messages and helper arguments. Extraction and confidential paste bypass the kill ring. Preserve newer Linux owners. Refuse confidential copy on macOS. Ordinary paste and destination undo/save can retain plaintext.
48. Key virtual editors by graph and logical ID. Preserve drafts and retry pending publications under original identities.
49. Commit ordered schema migrations after success. Preserve events and evidence. Refuse future formats.
50. Verify inventory before reporting current empty projections. Bound waits and report configuration-stale emptiness immediately.

## Known hazards

Keep permanent IDs and a test in `test/test-external.el` that fails when each hazard closes.
Record cost, remedy and rationale for open hazards and the fix for closed ones in [Known hazards](docs/invariants.org#known-hazards).

- H1 closed 2026-08-12 (34). Byte cursors prevent truncation loss. Tracked notifications still need prefix verification after merges.
- H2 closed 2026-10-06 (39). Newer snapshots and tombstones block stale saves.
- H3 open. Ignored notifications stay local. Previously tracked files require untracking. Forced tracking restores cross-host delivery and merge risk.

## Fix the whole class

Authors must name the defect class, find and fix every instance together, verify the fixes and prevent recurrence.
Reviewers must name the class and check for other instances. Treat recurrences as regressions.

## Code conventions

- No magic numbers. Name durations, capacities, thresholds and other behavioral limits at their owner, with units where applicable.
- Use constants for fixed limits and Custom for user preferences. Reuse the definition in code and tests unless the test independently verifies a contract.
- Keep self-explanatory arithmetic, indexes, immediate scheduling and fixture data literal. Check new numeric policies during review.

- Use `:` for public APIs and `--` for private helpers. Never use `:--`.
- Use `cl-defun … &key` for multiple lambdas or same-typed arguments.
- Leave a blank line between adjacent definitions when either spans multiple lines.
- Keep comments near 3% of lines. Allow one line only for hidden hazards or ordering, invariant pointers, deliberate differences or reasons to reject an obvious approach.
- Remove restatements of code or invariants. Keep `;;; Title` headings bare.
- Write concise, complete, checkdoc-valid English docstrings within 80 columns. Start with an imperative sentence and capitalize argument names.
- Document returns, refusals, mutations, ordering and the governing invariant. Keep rationale and history in docs.
- State points directly in all generated text. Avoid negation-reveal constructions.
