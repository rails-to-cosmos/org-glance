# Measuring picker response in a terminal

Run `eask install-deps` with a SQLite-capable Emacs. Use that Emacs and a
local Vertico installation for both commands below.

```sh
uv run --locked python tools/bench-picker-terminal.py --vertico /path/to/vertico --size 100 --samples 2
```

The driver writes JSON to stdout. Each command runs in a separate terminal
Emacs with a temporary home, synthetic graph and synchronous cache refresh.
It loads the checkout and selected Vertico before Eask or `--packages`
dependencies. Timing starts after graph creation and Emacs startup.

1. Send the Transient prefix `C-x j` and the command suffix. Check the menu
   and prompt text in the pseudo-terminal (PTY).
2. Type `z`, wait for Vertico to refresh and Emacs to become idle, then send
   `C-g`. Wait for the outer command loop. Cancellation selects nothing.
3. Repeat twice, then have a batch peer publish a linked `Zebra` headline
   tagged `zebra`. Run each picker once more.

| Command | Initial choices | After publication | Matches for `z` |
| --- | ---: | ---: | ---: |
| Open (`C-x j j`) | 100 | 101 | 0 → 1 |
| Overview (`C-x j o`) | 1 | 2 | 0 → 1 |
| Materialize (`C-x j m`) | 100 | 101 | 0 → 1 |

The Emacs probe tracks the suffix, `completing-read` and Vertico overlays.
It forces redisplay at the menu, prompt, refreshed input and exit. Elapsed
time and garbage collection (GC) accumulate from the prefix pre-command
hook, including gaps between key groups. Subtract dispatch from prompt for
preparation and prompt from display for initial rendering. Each `terminal-ms`
value spans a PTY write through its marker, including scheduling and redisplay.
Timing ends at emitted bytes and excludes hardware display and selection.

After cancellation, the probe hashes ordered labels and applicable IDs.
It records collection size, initial visible candidates, matches and decode
count. Validation runs outside timing. No forced GC separates samples, so
later pauses can include allocations from earlier fingerprinting.

Reject a stale edit, changed warm fingerprint, wrong command, missing phase,
timeout or subprocess failure. The driver reports the failure and removes
the temporary graphs. Repeat the entire run after resolving the failure.

Run the PTY and record checks with the same Vertico installation.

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

Every invocation checks the committed index. Reuse requires the same
ordered metadata and picker key. Each prompt gets fresh labels and list
cells. Only read-only metadata is shared. The picker writes nothing to disk.

If a peer deletes `b`, a pinned read finishes on its original snapshot.
The next Materialize shows one plain `[work] Alpha`. Reclassification can
invalidate choices without a database change. Empty indexes still require
verification and recovery.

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

The [baseline](https://github.com/rails-to-cosmos/org-glance/commit/7db82151eeba8a0e6cb14283a0860ccbf246f669)
and the candidate reuse experiment used the same disposable SQLite backup,
default exclusions and Vertico 20261126.1927. Each command ran in a separate
Emacs 29.2 process with byte-compiled libraries, once cold and six times
without edits. Direct access to the committed index excluded graph startup,
user configuration and physical display. These measurements predate the
progress bar.

Both charts start at the prefix key and end at the first visible prompt.
Each row represents an independent run. Labels give milliseconds and bars
round to whole milliseconds. The axes use different scales.

#### Cold prompts

Each bar shows one observation. Both versions decoded 5,483 records per
command. Overview took longer in this sample. Single runs cannot establish
a change in cold latency.

```mermaid
gantt
    title Cold prompts — elapsed seconds
    dateFormat x
    axisFormat %S.%L
    todayMarker off
    section Open
    Before 1243.7 ms :done, t00, 0, 1244ms
    After 850.7 ms :active, t01, 0, 851ms
    section Overview
    Before 496.6 ms :done, t10, 0, 497ms
    After 510.8 ms :active, t11, 0, 511ms
    section Materialize
    Before 1234.5 ms :done, t20, 0, 1235ms
    After 943.9 ms :active, t21, 0, 944ms
```

#### Warm prompts

Each bar shows the median of six repeats. Candidate order matched and
no warm prompt decoded metadata.

```mermaid
gantt
    title Warm prompts — elapsed milliseconds
    dateFormat x
    axisFormat %L
    todayMarker off
    section Open
    Before 81.5 ms :done, t00, 0, 81ms
    After 14.5 ms :active, t01, 0, 14ms
    section Overview
    Before 92.3 ms :done, t10, 0, 92ms
    After 13.1 ms :active, t11, 0, 13ms
    section Materialize
    Before 87.3 ms :done, t20, 0, 87ms
    After 14.7 ms :active, t21, 0, 15ms
```

Warm medians below include all time from the prefix key to each event,
in milliseconds, before → after.

| Command | Candidates | First display | First input | Exit |
| --- | ---: | ---: | ---: | ---: |
| Open | 1,811 | 81.5 → 14.5 | 87.1 → 20.0 | 90.3 → 21.3 |
| Overview | 149 | 92.3 → 13.1 | 93.5 → 14.2 | 94.4 → 15.2 |
| Materialize | 2,606 | 87.3 → 14.7 | 93.7 → 21.1 | 95.0 → 22.3 |
