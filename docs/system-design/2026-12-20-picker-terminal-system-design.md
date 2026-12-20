# Measuring picker response in a terminal

Run `eask install-deps`, then run the benchmark with the directory of a local
Vertico installation. Use an Emacs with SQLite and the same version of Emacs
that installed the Eask dependencies.

```sh
python3 tools/bench-picker-terminal.py --vertico /path/to/vertico --size 100 --samples 2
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
OG_VERTICO=/path/to/vertico python3 test/test-picker-terminal.py
```

See the [tests](../../test/test-picker-terminal.py), the [terminal driver](../../tools/bench-picker-terminal.py), the
[Emacs probes](../../test/bench-picker-terminal.el), and the
[picker performance proposal](../proposals/2026-12-20-picker-performance.proposed.org).
Use the [interactive benchmark](../guide.org) for paired compiled-source
comparisons to `completing-read` entry.
