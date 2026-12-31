# Finding ordinary ERT suites

2026-12-31

Add a test to `test/test-example.el` and run `eask run command test` from
the checkout. [The command in Eask](../../Eask) loads `test-helpers.el`
first. It then loads regular top-level files matching `test-*.el` in
filename order, skipping the helper and files ending in `-interop.el`.
When ERT starts, it includes the new test and exits with a failure if the
test fails. Adding a suite takes one file.

The fixture adapter `test-config-env.el` sorts before the two configuration
suites that require its feature. Their `require` calls reuse the loaded
adapter. Other suites call shared fixture functions from test bodies after
the full set of files has loaded.

The paired Linux gate calls `eask run command change-log-wire-test` with
the Glance fixture path. That command selects the wire and cursor tests
from its explicit file list. Its fixtures and tests under subdirectories
stay outside ordinary discovery.

The [implementation proposal](../proposals/2026-11-08-generalize-ert-suite-discovery.done.org)
records the checks for identical test inventories and a newly discovered
failing suite.
