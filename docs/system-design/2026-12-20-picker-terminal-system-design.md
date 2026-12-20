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

Each chart compares the same command before and after candidate reuse.
Read each section from top to bottom. Stages run consecutively from the
Transient prefix through cancellation. **First visible prompt** is the
end of Display. The last two stages measure responsiveness after it appears.

| Stage | Ends when |
| --- | --- |
| Menu | Emacs displays the Transient menu after `C-x j`. |
| Dispatch | The suffix command reaches its pre-command hook. |
| Prepare | The picker calls `completing-read`. |
| Display | Vertico displays the initial choices. |
| First input | Vertico displays the results for `z`. |
| Exit | After `C-g`, Emacs returns to the outer command loop and redisplays. |

Labels show stage durations in **milliseconds**. The horizontal axis uses
**microseconds** to retain submillisecond dispatch times in Mermaid.
Each pair shares a scale. Very short bars can be narrower than a pixel.
Intervals include any delay between key groups.

#### Cold prompts

Each section shows one run. Both versions decoded 5,483 records per
command. Preparation dominated all three runs. Overview took longer in
this sample. Single runs cannot establish a change in cold latency.

Times below are cumulative milliseconds from the prefix key, before → after.

| Command | First display | First input | Exit |
| --- | ---: | ---: | ---: |
| Open | 1243.7 → 850.7 | 1252.4 → 858.6 | 1254.2 → 860.6 |
| Overview | 496.6 → 510.8 | 497.8 → 512.0 | 498.8 → 512.9 |
| Materialize | 1234.5 → 943.9 | 1241.1 → 952.6 | 1242.3 → 953.9 |

##### Open (`C-x j j`)

```mermaid
gantt
    title Cold Open — elapsed microseconds
    dateFormat x
    axisFormat %Q
    tickInterval 2minute
    todayMarker off
    section Before
    Menu 7.951 ms :done, t00, 0, 7951ms
    Dispatch 0.124 ms :done, t01, after t00, 124ms
    Prepare 1231.130 ms :done, t02, after t01, 1231130ms
    Display 4.459 ms :done, t03, after t02, 4459ms
    First input 8.688 ms :done, t04, after t03, 8688ms
    Exit 1.882 ms :done, t05, after t04, 1882ms
    section After
    Menu 7.908 ms :active, t10, 0, 7908ms
    Dispatch 0.213 ms :active, t11, after t10, 213ms
    Prepare 838.466 ms :active, t12, after t11, 838466ms
    Display 4.147 ms :active, t13, after t12, 4147ms
    First input 7.841 ms :active, t14, after t13, 7841ms
    Exit 2.058 ms :active, t15, after t14, 2058ms
```

##### Overview (`C-x j o`)

```mermaid
gantt
    title Cold Overview — elapsed microseconds
    dateFormat x
    axisFormat %Q
    tickInterval 2minute
    todayMarker off
    section Before
    Menu 8.097 ms :done, t00, 0, 8097ms
    Dispatch 0.216 ms :done, t01, after t00, 216ms
    Prepare 486.536 ms :done, t02, after t01, 486536ms
    Display 1.752 ms :done, t03, after t02, 1752ms
    First input 1.243 ms :done, t04, after t03, 1243ms
    Exit 0.956 ms :done, t05, after t04, 956ms
    section After
    Menu 8.681 ms :active, t10, 0, 8681ms
    Dispatch 0.234 ms :active, t11, after t10, 234ms
    Prepare 500.114 ms :active, t12, after t11, 500114ms
    Display 1.758 ms :active, t13, after t12, 1758ms
    First input 1.220 ms :active, t14, after t13, 1220ms
    Exit 0.939 ms :active, t15, after t14, 939ms
```

##### Materialize (`C-x j m`)

```mermaid
gantt
    title Cold Materialize — elapsed microseconds
    dateFormat x
    axisFormat %Q
    tickInterval 2minute
    todayMarker off
    section Before
    Menu 7.958 ms :done, t00, 0, 7958ms
    Dispatch 0.135 ms :done, t01, after t00, 135ms
    Prepare 1222.156 ms :done, t02, after t01, 1222156ms
    Display 4.279 ms :done, t03, after t02, 4279ms
    First input 6.535 ms :done, t04, after t03, 6535ms
    Exit 1.254 ms :done, t05, after t04, 1254ms
    section After
    Menu 8.668 ms :active, t10, 0, 8668ms
    Dispatch 0.185 ms :active, t11, after t10, 185ms
    Prepare 928.863 ms :active, t12, after t11, 928863ms
    Display 6.189 ms :active, t13, after t12, 6189ms
    First input 8.682 ms :active, t14, after t13, 8682ms
    Exit 1.285 ms :active, t15, after t14, 1285ms
```

#### Warm prompts

Each boundary is the median cumulative time across six repeats. Subtract
adjacent boundaries to obtain the displayed stage durations. This preserves
the median prompt and exit times, subject to rounding. Both versions
returned the same ordered candidates with zero warm metadata decodes.

Warm medians below include all time from the prefix key to each event,
in milliseconds, before → after.

| Command | Candidates | First display | First input | Exit |
| --- | ---: | ---: | ---: | ---: |
| Open | 1,811 | 81.5 → 14.5 | 87.1 → 20.0 | 90.3 → 21.3 |
| Overview | 149 | 92.3 → 13.1 | 93.5 → 14.2 | 94.4 → 15.2 |
| Materialize | 2,606 | 87.3 → 14.7 | 93.7 → 21.1 | 95.0 → 22.3 |

##### Open (`C-x j j`)

```mermaid
gantt
    title Warm Open — elapsed microseconds
    dateFormat x
    axisFormat %Q
    todayMarker off
    section Before
    Menu 6.487 ms :done, t00, 0, 6487ms
    Dispatch 0.175 ms :done, t01, after t00, 175ms
    Prepare 72.051 ms :done, t02, after t01, 72051ms
    Display 2.744 ms :done, t03, after t02, 2744ms
    First input 5.619 ms :done, t04, after t03, 5619ms
    Exit 3.185 ms :done, t05, after t04, 3185ms
    section After
    Menu 9.629 ms :active, t10, 0, 9629ms
    Dispatch 0.229 ms :active, t11, after t10, 229ms
    Prepare 2.035 ms :active, t12, after t11, 2035ms
    Display 2.600 ms :active, t13, after t12, 2600ms
    First input 5.522 ms :active, t14, after t13, 5522ms
    Exit 1.247 ms :active, t15, after t14, 1247ms
```

##### Overview (`C-x j o`)

```mermaid
gantt
    title Warm Overview — elapsed microseconds
    dateFormat x
    axisFormat %Q
    todayMarker off
    section Before
    Menu 9.291 ms :done, t00, 0, 9291ms
    Dispatch 0.137 ms :done, t01, after t00, 137ms
    Prepare 81.134 ms :done, t02, after t01, 81134ms
    Display 1.735 ms :done, t03, after t02, 1735ms
    First input 1.181 ms :done, t04, after t03, 1181ms
    Exit 0.967 ms :done, t05, after t04, 967ms
    section After
    Menu 10.666 ms :active, t10, 0, 10666ms
    Dispatch 0.134 ms :active, t11, after t10, 134ms
    Prepare 0.816 ms :active, t12, after t11, 816ms
    Display 1.473 ms :active, t13, after t12, 1473ms
    First input 1.131 ms :active, t14, after t13, 1131ms
    Exit 0.932 ms :active, t15, after t14, 932ms
```

##### Materialize (`C-x j m`)

```mermaid
gantt
    title Warm Materialize — elapsed microseconds
    dateFormat x
    axisFormat %Q
    todayMarker off
    section Before
    Menu 6.519 ms :done, t00, 0, 6519ms
    Dispatch 0.165 ms :done, t01, after t00, 165ms
    Prepare 77.656 ms :done, t02, after t01, 77656ms
    Display 2.912 ms :done, t03, after t02, 2912ms
    First input 6.410 ms :done, t04, after t03, 6410ms
    Exit 1.320 ms :done, t05, after t04, 1320ms
    section After
    Menu 9.624 ms :active, t10, 0, 9624ms
    Dispatch 0.227 ms :active, t11, after t10, 227ms
    Prepare 2.190 ms :active, t12, after t11, 2190ms
    Display 2.680 ms :active, t13, after t12, 2680ms
    First input 6.331 ms :active, t14, after t13, 6331ms
    Exit 1.259 ms :active, t15, after t14, 1259ms
```
