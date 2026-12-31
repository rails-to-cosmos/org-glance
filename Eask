;; -*- lexical-binding: nil; -*-

(require 'package)
(require 'json)

(let ((desc (with-temp-buffer
              (insert-file-contents "org-glance.el")
              (package-buffer-info))))
  (package (symbol-name (package-desc-name desc))
           (package-version-join (package-desc-version desc))
           (package-desc-summary desc))
  (dolist (requirement (package-desc-reqs desc))
    (depends-on (symbol-name (car requirement))
                (package-version-join (cadr requirement)))))

(website-url "https://github.com/rails-to-cosmos/org-glance")
(keywords "org-mode" "outlines" "data" "database" "store" "projections")

(package-file "org-glance.el")
(let* ((json-object-type 'alist)
       (json-key-type 'string)
       (json-array-type 'list)
       (spec (car (json-read-file "packages.json"))))
  (apply #'files (mapcar #'car (cdr (assoc "files" spec)))))
(load-paths "./src/data" "./src/view")

(script "test" "echo \"Error: no test specified\" && exit 1")

(source "gnu")
(source "melpa")
(source "rails-to-cosmos" "https://rails-to-cosmos.github.io/elpa/")

;; Dev-only: `eask lint package' / `eask lint regexps' (make lint); never in
;; the shipped Package-Requires.  Plugins (e.g. `org-glance-llm') are
;; separate packages with their own repos -- core depends on none of them.
(development
 (depends-on "package-lint")
 (depends-on "relint"))

(defun org-glance--eask-bench (name)
  "Run benchmark NAME through the common harness dispatcher."
  (add-to-list 'load-path (expand-file-name "test"))
  (require 'bench-runner)
  (org-glance-bench:dispatch name (getenv "OG_BENCH_DIRECTORY")))

(eask-defcommand bench
  "Run every performance harness over disposable synthetic stores."
  (org-glance--eask-bench (or (getenv "OG_BENCH") "all")))
(eask-defcommand bench-graph
  "Measure graph construction, point reads and projections."
  (org-glance--eask-bench "graph"))
(eask-defcommand bench-material
  "Measure plain and encrypted editor lifecycles."
  (org-glance--eask-bench "material"))
(eask-defcommand bench-interactive
  "Measure Overview/Materialize/Open prompt preparation and full materialize."
  (org-glance--eask-bench "interactive"))
(eask-defcommand bench-readers
  "Measure warm committed UI point reads."
  (org-glance--eask-bench "readers"))

(eask-defcommand test
  "Run a configured ert test suite."
  (setq ert-batch-backtrace-right-margin 1200
        ert-batch-print-length 20
        ert-batch-print-level 10)
  (load "test/test-helpers.el")
  (load "test/test-code-conventions.el")
  (load "test/test-headline.el")
  (load "test/test-graph.el")
  (load "test/test-version.el")
  (load "test/test-storage.el")
  (load "test/test-cache.el")
  (load "test/test-cache-coordination.el")
  (load "test/test-change-log.el")
  (load "test/test-cache-readers.el")
  (load "test/test-checkpoint.el")
  (load "test/test-external.el")
  (load "test/test-filter.el")
  (load "test/test-segments.el")
  (load "test/test-merge.el")
  (load "test/test-capture.el")
  (load "test/test-tag-config.el")
  (load "test/test-config-file.el")
  (load "test/test-config.el")
  (load "test/test-property-index.el")
  (load "test/test-relations.el")
  (load "test/test-migrate.el")
  (load "test/test-store-import.el")
  (load "test/test-material.el")
  (load "test/test-material-virtual.el")
  (load "test/test-clipboard.el")
  (load "test/test-overview.el")
  (load "test/test-table.el")
  (load "test/test-table-config.el")
  (load "test/test-settings.el")
  (load "test/test-tags.el")
  (load "test/test-ui.el")
  (load "test/test-perf.el")
  (load "test/test-bench.el")
  (load "test/test-plugins.el")
  (org-glance-test:run-suite))

(eask-defcommand change-log-wire-test
  "Check the shared change-log wire and cursor contracts."
  (load "test/test-helpers.el")
  (load "test/test-cache.el")
  (load "test/test-checkpoint.el")
  (load "test/test-change-log.el")
  (load "test/test-change-log-interop.el")
  (org-glance-test:run-suite
   '(or "^org-glance-change-log-wire-" "^org-glance-test:change-log-cursor-")))
