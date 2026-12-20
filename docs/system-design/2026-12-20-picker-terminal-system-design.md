# Measuring picker response in a terminal

Run `eask install-deps`, then run the benchmark with the directory of a local
Vertico installation. Use an Emacs with SQLite and the same version of Emacs
that installed the Eask dependencies.

```sh
uv run --locked python tools/bench-picker-terminal.py --vertico /path/to/vertico --size 100 --samples 2
```

The command writes JSON to standard output. For example, the Open process
receives `C-x j j` on a pseudo-terminal and offers 100 linked headlines. The
driver types `z` and waits for Vertico to refresh to zero matches. It then sends
`C-g` and waits for Emacs to return to the outer command loop. After two warm
repeats, a batch peer publishes a linked `Zebra` headline tagged `zebra`. The
next Open shows 101 candidates and `z` matches one. Overview follows the same
sequence with one initial tag and two after publication. Materialize follows
the Open example. Each picker starts in its own terminal Emacs and uses its own
synthetic graph. The fixture uses the benchmark suite's synchronous cache-refresh
setting. Graph creation and Emacs startup precede the first sample.

The driver stages current org-glance source under a temporary home. It loads
the checkout and the selected Vertico ahead of dependencies from Eask or
`--packages`. This keeps installed copies from replacing the code under test. A terminal Emacs binds `C-x j` to the real Transient prefix. The Elisp
probe observes the suffix command, `completing-read`, and Vertico overlays. It
flushes redisplay at the menu, first prompt, refreshed input and exit boundaries.
The driver checks for menu and prompt text in the corresponding PTY output and
waits until Emacs is idle after the input before sending `C-g`. Cancellation
works through the normal minibuffer command loop. No headline or link is selected.

Each record has cumulative millisecond and GC counters from Emacs's prefix
pre-command hook. Subtract the dispatch mark from the prompt mark for suffix
preparation and the prompt mark from the display mark for initial rendering.
The cumulative marks include time between the driver's key groups. The separate
`terminal-ms` values measure each key group from a PTY write through receipt of
its display or exit marker, including PTY scheduling, Emacs processing and
redisplay. These boundaries measure emitted terminal bytes. Physical display,
selection and post-selection work have separate costs.

After cancellation, the probe hashes the ordered labels and their IDs where
applicable. It also reports the collection size, first Vertico candidate count,
match count after `z`, and metadata decode count. Hashing and outcome validation
follow the timed phases. As in an uninterrupted session, Emacs may collect
allocations from the preceding sample at a later boundary. The harness does
not collect between samples, so this can include fingerprinting allocations. A stale edited projection, wrong command, changed warm
fingerprint, missing phase, timeout or failed subprocess rejects the run. The
driver removes the temporary graphs and reports which subprocess or boundary
failed so the entire experiment can be repeated.

Run the real PTY smoke check and record-validation tests with the same Vertico
installation.

```sh
OG_VERTICO=/path/to/vertico uv run --locked python test/test-picker-terminal.py
```

See the [tests](../../test/test-picker-terminal.py), the [terminal driver](../../tools/bench-picker-terminal.py), the
[Emacs probes](../../test/bench-picker-terminal.el), and the
[picker performance proposal](../proposals/2026-12-20-picker-performance.done.org).
Use the [interactive benchmark](../guide.org) for paired compiled-source
comparisons to `completing-read` entry.

## Cold picker feedback

Open, Overview and Materialize display progress while rebuilding metadata.
The cache reports processed rows every 128 records within each group of
versions or headlines. The view waits 100 ms before showing an echo-area bar
and updates it at most ten times per second. It clears its own message on
return, error or quit. A retained read skips the row loops entirely.

The percentage covers the current group. SQLite queries and initial Org
setup can still block before Emacs reaches the first progress checkpoint.

## Repeating a picker

Suppose two headlines named `[work] Alpha` have IDs `a` and `b`. Only `a`
contains a link. With the filter cleared, `C-x j j` shows `[work] Alpha`
once. `C-x j m` offers `[work] Alpha ·a` and `[work] Alpha ·b`. Open and
Materialize must therefore count duplicates after applying their own filters.
`C-x j o` offers the tag `work` once.

Cancel each prompt and repeat the sequence. Each command still opens a checked
read of the committed index. When the reader returns the same ordered metadata,
the picker can reuse its own previous result. It copies labels and list cells
for the prompt so an edit to one collection cannot change the next one.
Only the read-only metadata objects are shared. The picker writes nothing to
disk and restores the caller's garbage collection policy before reading input.

If a peer deletes `b`, a read already in progress finishes on its pinned
snapshot. The next read sees the commit and Materialize now shows one plain
`[work] Alpha`. A changed classification can likewise replace the effective
metadata even when the underlying database is unchanged. An empty index still
goes through the normal verification and recovery path.

The [reader tests](../../test/test-cache-readers.el) count label construction
and tag sorting, mutate returned collections and repeat the commands after a
peer commit. The [interactive benchmark](../../test/bench-interactive.el)
checks candidate order and metadata decoding separately from terminal display.

### Where the first pause occurs

With the default filter, Open and Materialize need the effective Org done
keywords before they can decide which rows to show. Outside an Org buffer the
first lookup can initialize Org in a scratch buffer. In a separate Emacs 29.2
terminal on a disposable snapshot, this lookup consumed 723 ms of Open's
first invocation, including 391 ms of garbage collection. Reading the
committed metadata took another 396 ms. The repeated prompt read the same
metadata in under 1 ms but still spent 24 ms preparing labels. These were
individual diagnostic observations with timing probes on nested functions.

Resolve the keywords inside the existing preparation budget and use the same
result when building the predicate. Restore the caller's policy at the prompt.
Measure through the first handled input and exit because a collection can
move from preparation into the next command.

### What can be reused

The [cache reader](../../src/data/org-glance-cache.el) records which retained
list supplied the fresh list it hands to the picker. A weak key ties the
derived choices to that retained list. The reader keeps at most one result
per kind for the same list. A different graph or a replaced list cannot hit
the previous entry. A read without a retained source builds fresh choices.

[Material](../../src/view/org-glance-material.el) can reuse an empty filter or
any subset of the default exclusions for done, archived and commented rows.
Its key includes the exclusions, relevant done keywords, link expression and
case settings. Other filters, including arbitrary predicates, rebuild their
choices. [The tag prompt](../../src/view/org-glance-view.el) depends on the
case settings and the admitted rows. Table uses this tag prompt too.
The key includes inherited case mappings. A temporary Dash comparison
function can change which tags are distinct, so the tag prompt recomputes
the list while such a function is bound.

### Snapshot check on 2026-12-20

A local diagnostic used a disposable SQLite backup, the default exclusions
and Vertico 20261126.1927 in separate byte-compiled Emacs 29.2 processes.
It attached directly to the committed index as in the reader benchmark.
Full graph initialization, the user's init file and real display hardware
were outside the measurement. Each command started in its own process and
ran once cold followed by six unchanged repeats and no intervening edits.

Warm medians in milliseconds from the prefix key through the named event,
comparing [the benchmark baseline](https://github.com/rails-to-cosmos/org-glance/commit/7db82151eeba8a0e6cb14283a0860ccbf246f669)
with final-choice reuse on the same snapshot:

| Command | Candidates | First display | First input | Exit |
| --- | ---: | ---: | ---: | ---: |
| Open | 1,811 | 81.5 → 14.5 | 87.1 → 20.0 | 90.3 → 21.3 |
| Overview | 149 | 92.3 → 13.1 | 93.5 → 14.2 | 94.4 → 15.2 |
| Materialize | 2,606 | 87.3 → 14.7 | 93.7 → 21.1 | 95.0 → 22.3 |

The ordered fingerprints and decode counts matched. Each cold read still
decoded 5,483 records. Single first displays with reuse took 851 ms for Open,
511 ms for Overview and 944 ms for Materialize. Treat these cold observations
as diagnostic samples. Reusing the previous result helps only after the
reader has built the first projection.
