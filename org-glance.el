;; -*- lexical-binding: t -*-

;;; org-glance.el --- Org-mode projections

;; Copyright (C) 2018-2027 Dmitry Akatov

;; Author: Dmitry Akatov <dmitry.akatov@protonmail.com>
;; Created: 29 September, 2018
;; Version: 1.81.0.0.20270102.4
;; Package-Requires: ((emacs "29.1") (org) (aes) (dash) (f) (s) (transient) (table-view "0"))
;; Keywords: org-mode, outlines, data, database, store, projections
;; Homepage: https://github.com/rails-to-cosmos/org-glance
;; Source: gnu, melpa, org
;; License: GPL-3+

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;; Projections over org-mode headlines.  The org files are the source of
;; truth -- durable and addressable; everything else is a projection.
;;
;; Every captured headline gets an `:ORG_GLANCE_ID:' and its own org file
;; under `org-glance-directory'.  Tags are collections, each free to carry
;; its own todo cycle and capture template.  Tables, overviews, the property
;; index and the write-ahead log are derived: delete one and the org files
;; rebuild it.
;;
;; Edits go back into those files as ordinary org.  Another program may edit
;; them too: the `glance' browser front end writes the same bytes and names
;; each write in `meta/EXTERNAL.jsonl', which the next read folds back in.

;;; Code:

(require 'cl-lib)
(require 'dash)
(require 'f)
(require 'ol)
(require 'org)

(require 'org-glance-core)
(require 'org-glance-perf)
(require 'org-glance-ui)
(require 'org-glance-utils)
(require 'org-glance-capture)
(require 'org-glance-headline)
(require 'org-glance-graph)
(require 'org-glance-cache)
(require 'org-glance-job)
(require 'org-glance-checkpoint)
(require 'org-glance-tag-metrics)
(require 'org-glance-property-index)
(require 'org-glance-view)
(require 'org-glance-material)
(require 'org-glance-overview)
(require 'org-glance-table)
(require 'org-glance-relations)
(require 'org-glance-tags)
(require 'org-glance-status)

(declare-function org-glance--batch-worker-command "org-glance-core")

(defcustom org-glance-plugins nil
  "Optional org-glance plugins to load at init, as feature-name suffixes.
`org-glance-init' requires `org-glance-<name>' for each; a failing one warns
and is skipped.  A manual `require' works identically.  Available: `llm'."
  :group 'org-glance
  :type '(repeat symbol))

(defvar org-glance--plugin-load-failures nil
  "Observed failures from the configured plugin loader.")

(cl-defun org-glance-plugin-feature (plugin)
  "Return the library feature PLUGIN names, `org-glance-<plugin>'.
The plugin naming ABI is spelled here once; every plugin lookup uses it."
  (intern (format "org-glance-%s" plugin)))

(cl-defun org-glance--read-plugin (prompt candidates empty &optional require-match)
  "Read one of CANDIDATES (symbols) under PROMPT; return a symbol.
Signal EMPTY as a `user-error' when CANDIDATES is nil, and reject empty input."
  (unless candidates (user-error "%s" empty))
  (let ((choice (completing-read prompt (mapcar #'symbol-name candidates)
                                 nil require-match)))
    (when (string-empty-p choice) (user-error "No plugin given"))
    (intern choice)))

(cl-defun org-glance--plugins-persist (plugin verb &optional note)
  "Save `org-glance-plugins' and report PLUGIN's new state as VERB, plus NOTE.
Batch skips both the save and NOTE."
  (unless noninteractive
    (customize-save-variable 'org-glance-plugins org-glance-plugins))
  (message "org-glance: plugin `%s' %s%s" plugin verb
           (if (and note (not noninteractive)) (concat " " note) "")))

(defconst org-glance-plugins-available '(llm)
  "Known org-glance plugins, offered by `org-glance-plugin-enable'.
Each ships as its own package, `org-glance-<name>'.")

;;;###autoload
(cl-defun org-glance-plugin-enable (plugin)
  "Load PLUGIN now and save it in `org-glance-plugins' (`I').
Interactively, offer the `org-glance-plugins-available' entries not yet
enabled (free input names an external plugin), or report that none remain.
Load errors are LOUD; a library absent from `load-path' is a `user-error'."
  (interactive
   (list (org-glance--read-plugin
          "Enable plugin: "
          (cl-remove-if (lambda (p) (memq p org-glance-plugins))
                        org-glance-plugins-available)
          (format "Every known plugin is already enabled: %s"
                  (mapconcat #'symbol-name org-glance-plugins-available ", ")))))
  (let ((feature (org-glance-plugin-feature plugin)))
    (unless (require feature nil 'noerror)
      (user-error "Install the `%s' package first (e.g. `M-x package-install' or `:ensure t'); it is not on `load-path'"
                  feature)))
  (setq org-glance--plugin-load-failures
        (assq-delete-all plugin org-glance--plugin-load-failures))
  (add-to-list 'org-glance-plugins plugin)
  (org-glance--plugins-persist plugin "enabled" "and saved"))

;;;###autoload
(cl-defun org-glance-plugin-disable (plugin)
  "Drop PLUGIN from `org-glance-plugins' and persist the change (`U').
Prompt from the enabled plugins.  Its library, keys and transient rows stay
until restart (invariant 26); the next init skips it."
  (interactive
   (list (org-glance--read-plugin "Disable plugin: " org-glance-plugins
                                  "No plugins are enabled" t)))
  (setq org-glance-plugins (remq plugin org-glance-plugins))
  (org-glance--plugins-persist plugin "disabled" "(its code stays until restart)"))

(cl-defun org-glance--load-plugins ()
  "Require every `org-glance-plugins' entry, each error-demoted (invariant 26).
Use `condition-case': `with-demoted-errors' re-raises under `debug-on-error'."
  (setq org-glance--plugin-load-failures nil)
  (dolist (plugin org-glance-plugins)
    (condition-case err
        (unless (require (org-glance-plugin-feature plugin) nil t)
          (push (cons plugin 'missing) org-glance--plugin-load-failures))
      (error
       (push (cons plugin (if (featurep (org-glance-plugin-feature plugin))
                              'failed-provided 'failed))
             org-glance--plugin-load-failures)
       (message "org-glance: plugin load failed: %S" err)))))

;;;###autoload
(cl-defun org-glance-init (&optional (directory org-glance-directory))
  "Initialize org-glance in DIRECTORY after loading `org-glance-plugins'.
Open its graph store and warn when legacy metadata awaits `org-glance-migrate'."
  (load-library "org-element.el")  ;; temp fix https://github.com/doomemacs/doomemacs/issues/7347
  (require 'org-glance-config-file)
  (org-glance-session:with-registration
   directory
   (lambda ()
     (let ((current (org-glance-session:current-p (file-truename directory))))
       (when (and current (not (file-directory-p directory)))
         (org-glance-session:require-current directory)
         (f-mkdir-full-path directory))
       (org-glance-config-file:initialize directory (not current))
       (org-glance--load-plugins)
       (setq org-glance-graph (org-glance-graph directory))
       (when current (org-glance-migrate-maybe directory))))))

;; Migration RE-SCANS the org sources: v1's `begin' pointers may be stale.

(cl-defun org-glance--git-files (directory &rest args)
  "Return `(t . FILES)' from Git ARGS in DIRECTORY, or nil on failure."
  (when (and (executable-find "git") (f-exists? directory))
    (with-temp-buffer
      (let ((default-directory (file-name-as-directory
                                (expand-file-name directory))))
        (when (= 0 (apply #'process-file "git" nil (current-buffer) nil args))
          (cons t (split-string (buffer-string) "\0" t)))))))

(cl-defun org-glance-legacy-metadata-files (&optional (directory org-glance-directory))
  "Return the list of legacy v1 `*.metadata.el' files under DIRECTORY."
  (when (f-exists? directory)
    (if-let* ((ordinary
               (org-glance--git-files
                directory "ls-files" "-z" "--cached" "--others"
                "--exclude-standard" "--" "*.metadata.el"))
              (ignored
               (org-glance--git-files
                directory "ls-files" "-z" "--others" "--ignored"
                "--exclude-standard" "--" "*.metadata.el")))
        (cl-loop for file in (delete-dups (append (cdr ordinary) (cdr ignored)))
                 for absolute = (expand-file-name file directory)
                 unless (string-match-p "/\\.org-glance/" absolute)
                 collect absolute)
      (cl-loop for file in (directory-files-recursively directory "\\.metadata\\.el\\'")
               unless (string-match-p "/\\.org-glance/" file)
               collect file))))

(cl-defun org-glance-migrate--source-files (directory)
  "Canonical org source files under DIRECTORY, excluding the store."
  (cl-loop for file in (directory-files-recursively directory "\\.org\\(_archive\\)?\\'")
           unless (string-match-p "/\\.org-glance/" file)
           collect file))

(defconst org-glance-migrate--header-probe-bytes 256)

(cl-defun org-glance-migrate--overview-file? (file)
  "Non-nil if FILE is a v1 `org-glance-overview' clone, per its prop-line."
  (with-temp-buffer
    (insert-file-contents file nil 0 org-glance-migrate--header-probe-bytes)
    (goto-char (point-min))
    (re-search-forward "mode:[ \t]*org-glance-overview" nil t)))


(cl-defun org-glance-migrate--journal-path (graph)
  "Path of GRAPH's persistent migration-progress journal."
  (f-join (org-glance-graph:store-path graph) "migration.jsonl"))

(cl-defun org-glance-migrate--migrated-sources (graph)
  "Return a hash set of GRAPH's migrated sources, keyed by relative path."
  (let ((path (org-glance-migrate--journal-path graph))
        (done (make-hash-table :test 'equal)))
    (when (f-exists? path)
      (dolist (line (split-string (f-read-text path 'utf-8) "\n" t))
        (ignore-errors
          (puthash (plist-get (json-parse-string line :object-type 'plist) :source)
                   t done))))
    done))

(cl-defun org-glance-migrate--record-source (graph relpath)
  "Durably append RELPATH to GRAPH's migration journal."
  (f-append-text (concat (json-serialize (list :source relpath)) "\n")
                 'utf-8 (org-glance-migrate--journal-path graph)))

(cl-defun org-glance-migrate--ingest-file (graph file seen)
  "Ingest ORG_GLANCE_ID-bearing headlines from source FILE into GRAPH.
SEEN maps id to content hash of stored records: a matching headline is skipped,
an added one recorded in place.  Return the number of headlines added.
Parse in a temp buffer (invariant 12), so no mode hook or undo-tree runs."
  (let ((added 0))
    (with-temp-buffer
      (insert-file-contents file)
      (org-glance--org-mode)
      (dolist (headline (org-glance-graph:capture-buffer (current-buffer)))
        (when-let* ((id (org-glance-headline:id headline)))
          (let ((hash (org-glance-headline:hash headline)))
            (unless (equal (gethash id seen) hash)
              (org-glance-graph:add graph headline)
              (puthash id hash seen)
              (cl-incf added))))))
    added))

(cl-defun org-glance-migrate (&optional (directory org-glance-directory))
  "Rebuild DIRECTORY's graph from legacy v1 content; return the count added.
Ingest the ORG_GLANCE_ID headlines of the non-overview org sources, keeping ids.
Idempotent and resumable: a journaled source is skipped.  Only a pass that
skips no source renames each legacy `*.metadata.el' to `*.metadata.el.bak'."
  (interactive)
  (let ((graph (org-glance-graph directory))
        (interactivep (called-interactively-p 'any)))
    (org-glance-job:run (org-glance-graph:directory graph) 'migration
                       (lambda () (org-glance-migrate--run graph directory interactivep)))))

(defun org-glance-migrate--run (graph directory interactivep)
  "Ingest GRAPH's legacy sources in DIRECTORY and return the headline count.
INTERACTIVEP enables the echo-area result."
  (org-glance-graph--require-current graph)
  (org-glance-job:report :phase "Reading source journal")
  (let* ((done (org-glance-migrate--migrated-sources graph))
         (pending (cl-remove-if (lambda (f) (gethash (f-relative f directory) done))
                                (org-glance-migrate--source-files directory)))
         ;; One id->hash snapshot of the store: dedup is an O(1) lookup.
         (seen (and pending
                    (let ((h (make-hash-table :test 'equal)))
                      (dolist (meta (org-glance-graph:headlines graph) h)
                        (puthash (org-glance-headline-metadata:id meta)
                                 (org-glance-headline-metadata:hash meta) h)))))
         (total (length pending))
         (reporter (and (> total 0)
                        (make-progress-reporter "org-glance: migrating sources... " 0 total)))
         (count 0)
         (skipped 0)
         (backed-up 0))
    (org-glance-job:report :phase "Migrating sources" :completed 0 :total total :unit "files")
    (cl-loop for file in pending
             for i from 1
             for relpath = (f-relative file directory)
             ;; Only a skipped file goes unjournaled, so a later run retries it.
             do (let ((inhibit-quit t))
                  (condition-case err
                      (progn
                        (unless (org-glance-migrate--overview-file? file)
                          (cl-incf count (org-glance-migrate--ingest-file graph file seen)))
                        (org-glance-migrate--record-source graph relpath))
                    (error
                     (cl-incf skipped)
                     (let ((text (format "Skipped %s during migration: %s"
                                         file (error-message-string err))))
                       (org-glance-job:note text)
                       (display-warning 'org-glance text :warning))))
                  (org-glance-job:report :counters (list :sources i :headlines count :skipped skipped))
                  (org-glance-job:sample i total :phase "Migrating sources" :unit "files"
                                         :item relpath))
             (when reporter (progress-reporter-update reporter i)))
    (when reporter (progress-reporter-done reporter))
    (let ((legacy (org-glance-legacy-metadata-files directory)))
      (when (and legacy (zerop skipped))
        (org-glance-job:report :phase "Backing up legacy metadata")
        (dolist (file legacy)
          (let ((inhibit-quit t))
            (rename-file file (concat file ".bak") t)
            (org-glance-job:report :counters (list :backed-up (cl-incf backed-up))))))
      (when interactivep
        (message "org-glance: migrated %d headline(s)%s; %s %d legacy file(s)."
                 count
                 (if (> skipped 0) (format ", skipped %d file(s)" skipped) "")
                 (if (> skipped 0) "kept" "backed up")
                 (length legacy))))
    count))

(cl-defun org-glance--reindex-now (directory)
  "Reindex DIRECTORY synchronously and return the number of headlines."
  (let* ((graph (org-glance-graph directory))
         (n (org-glance-graph:reindex graph)))
    (org-glance-job:report :phase "Cleaning derived indexes")
    (org-glance-property-index:clear graph)   ; in-session memo (+ its file)
    ;; Identities change across upgrades, so per-key dirs would accrete forever.
    (dolist (dir (list (org-glance-graph:cache-path graph)
                       (org-glance-overview:cache-path graph)))
      (ignore-errors (f-delete dir t)))
    n))

(cl-defun org-glance--rebuild-cache-now (directory)
  "Reconstruct DIRECTORY's private cache from canonical files; return its size."
  (let* ((graph (org-glance-graph directory))
         (count (org-glance-cache:rebuild graph)))
    (org-glance-job:report :phase "Cleaning derived indexes")
    (org-glance--with-demoted-errors "org-glance: auxiliary cache cleanup failed: %S"
      (org-glance-property-index:clear graph)
      (let ((overview (org-glance-overview:cache-path graph)))
        (when (file-exists-p overview) (delete-directory overview t))))
    count))

(cl-defun org-glance--reindex-batch
    (directory &optional (worker #'org-glance--reindex-now) classify session ticket
               (step org-glance-cache-progress-step))
  "Run WORKER on DIRECTORY, recording heading receipts with CLASSIFY.
Inherit SESSION, check TICKET for cancellation and report every STEP families."
  (let ((org-glance-graph-after-open-functions nil)
        (org-glance-cache-classify-on-read classify)
        (org-glance-session--inherited-id session)
        (org-glance-cache--worker-ticket ticket)
        (org-glance-cache--worker-directory directory)
        (org-glance-cache--cancel-checked-at (and ticket (float-time)))
        (org-glance-cache-progress-step step)
        (org-glance-job--reporter (and ticket #'org-glance-job:write))
        (org-glance-job--checkpoint-function (and ticket #'org-glance-cache--check-cancel)))
    (condition-case err
        (progn
          (org-glance-job:checkpoint)
          (org-glance-session:require-current directory)
          (org-glance-job:report :phase "Opening graph")
          (let ((n (funcall worker directory)))
            (org-glance-job:report :counters (list :headlines n))
            (princ (format "org-glance: re-indexed %d headline(s).\n" n))
            n))
      (quit
       (if ticket (kill-emacs org-glance-cache--cancelled-exit)
         (signal (car err) (cdr err))))
      (org-glance-session-displaced
       (if ticket (kill-emacs org-glance-cache--refresh-busy-exit)
         (signal (car err) (cdr err)))))))

(defvar org-glance--reindex-processes (make-hash-table :test #'equal)
  "Active reindex subprocess keyed by canonical graph directory.")

(cl-defun org-glance--reindex-count (process)
  "Return the completed headline count reported by PROCESS, or nil."
  (or (when-let* ((job (process-get process 'org-glance-job)))
        (plist-get (org-glance-job-counters job) :headlines))
      (when-let* ((buffer (process-buffer process))
                  ((buffer-live-p buffer)))
        (with-current-buffer buffer
          (save-excursion
            (goto-char (point-max))
            (when (re-search-backward
                   "org-glance: re-indexed \\([0-9]+\\) headline" nil t)
              (string-to-number (match-string 1))))))))

(cl-defun org-glance--reindex-finished (directory graph process event)
  "Retire DIRECTORY's reindex PROCESS and report its terminal EVENT for GRAPH."
  (when (memq (process-status process) '(exit signal failed))
    (org-glance-job:flush process)
    (org-glance-job:release-ticket process)
    (let* ((job (process-get process 'org-glance-job))
           (kind (if job (org-glance-job-kind job) 'reindex))
           (status (and (eq (process-status process) 'exit) (process-exit-status process)))
           (count (or (org-glance--reindex-count process) 0))
           (outcome (cond ((eq status 0) (if (and (eq kind 'reindex) (= count 0))
                                             'no-work 'complete))
                          ((eq status org-glance-cache--cancelled-exit) 'cancelled)
                          ((eq status org-glance-cache--refresh-busy-exit) 'yielded)
                          (t 'failed))))
      (org-glance-job:finish job outcome)
      (when (eq process (gethash directory org-glance--reindex-processes))
        (remhash directory org-glance--reindex-processes)
        (when (or (eq status 0) (and (eq kind 'reindex) (> count 0)))
          (remhash (org-glance-graph:store-path graph) org-glance-property-index--cache)
          (org-glance-graph--notify-commit graph :structural)
          (let ((org-glance-cache--refresh-trigger 'index-finished))
            (org-glance-cache:refresh-async graph t)))
        (pcase outcome
          ((or 'complete 'no-work)
           (message "org-glance: %s %d headline(s)"
                    (if (eq kind 'rebuild) "rebuilt the cache for" "re-indexed") count))
          ('cancelled (message "org-glance: %s cancelled" kind))
          ('yielded (message "org-glance: %s yielded to the owning session" kind))
          ('failed
           (message "org-glance: %s failed; see %s: %s" kind
                    (if-let* ((log (process-buffer process))) (buffer-name log) "diagnostics lost")
                    (string-trim event))))))))

(cl-defun org-glance--start-index-worker (directory &key worker)
  "Run WORKER for DIRECTORY in an isolated Emacs, sharing repeated requests."
  (let* ((graph (org-glance-graph directory))
         (directory (org-glance-graph:directory graph))
         (active (gethash directory org-glance--reindex-processes)))
    (org-glance-graph--require-current graph)
    (if (and (processp active) (process-live-p active))
        (progn
          (unless (eq worker (process-get active 'org-glance-index-worker))
            (user-error "Another index operation is running; wait for it to finish"))
          (message "org-glance: index rebuild already running")
          active)
      (let* ((kind (if (eq worker #'org-glance--rebuild-cache-now) 'rebuild 'reindex))
             (buffer (generate-new-buffer (format "*org-glance %s:%s*" kind (sxhash-equal directory))))
             (classify org-glance-cache-classify-on-read)
             ticket process)
        (with-current-buffer buffer
          (special-mode)
          (use-local-map (copy-keymap special-mode-map))
          (local-set-key (kbd "C-c C-k") #'org-glance-job:cancel-log))
        (condition-case err
            (unwind-protect
                (progn
                  (setq ticket (make-temp-file "org-glance-index-")
                        process
                        (make-process
                         :name "org-glance-reindex"
                         :buffer buffer
                         :command
                         (org-glance--batch-worker-command
                          'org-glance--reindex-batch
                          (list directory worker classify (org-glance-session:id directory)
                                ticket org-glance-cache-progress-step))
                         :connection-type 'pipe
                         :coding 'utf-8-unix
                         :noquery t
                         :filter #'org-glance-job:filter
                         :sentinel
                         (lambda (process event)
                           (let ((org-glance-cache-classify-on-read classify))
                             (org-glance--reindex-finished directory graph process event)))))
                  (process-put process 'ticket ticket)
                  (process-put process 'org-glance-index-worker worker)
                  (puthash directory process org-glance--reindex-processes)
                  (org-glance-job:begin directory kind 'manual process buffer)
                  (message "org-glance: %s started" kind)
                  process)
              (unless process (org-glance-job:release-ticket ticket)))
          (error
           (let ((text (format "org-glance: %s could not start: %s" kind (error-message-string err))))
             (org-glance-job:failed-start directory kind 'manual buffer text)
             (user-error "%s" text))))))))

(cl-defun org-glance-reindex (&optional (directory org-glance-directory))
  "Re-derive DIRECTORY's metadata and caches in an isolated batch Emacs.
Return the active process immediately.  Repeated calls while it runs reuse it."
  (interactive)
  (org-glance--start-index-worker directory :worker #'org-glance--reindex-now))

(cl-defun org-glance-rebuild-cache (&optional (directory org-glance-directory))
  "Rebuild DIRECTORY's private cache from canonical files in the background.
Discard derived tables and proofs, retaining admitted recovery evidence.
Preserve editor drafts and canonical content.  Return the active process."
  (interactive)
  (let ((graph (org-glance-graph directory)))
    (org-glance-cache--wait-for-refresh graph)
    (org-glance--start-index-worker directory :worker #'org-glance--rebuild-cache-now)))

(cl-defun org-glance-cache-status (&optional (directory org-glance-directory))
  "Return DIRECTORY's cache state and report it when called interactively.
Return `current', `inventory', `projection', `running' or `failed'."
  (interactive)
  (let* ((graph (org-glance-graph directory))
         (active
          (cl-find-if
           (lambda (process) (and (processp process) (process-live-p process)))
           (list (gethash (org-glance-graph:directory graph) org-glance--reindex-processes)
                 (gethash graph org-glance-cache--refresh-processes))))
         (state (cond
                 (active 'running)
                 (t
                  (remhash graph org-glance-cache--inventory-directory-proofs)
                  (let ((reason (org-glance-cache:needs-reconciliation-p graph)))
                    (if (and reason
                             (gethash graph org-glance-cache--refresh-failed-at))
                        'failed
                      (or reason 'current)))))))
    (when (called-interactively-p 'any)
      (message "org-glance: cache %s"
               (pcase state
                 ('inventory "is stale: inventory checkpoint no longer matches")
                 ('projection "is stale: projection is incomplete or unverified")
                 ('failed "reconciliation failed; see its diagnostics buffer")
                 ('running (or (when-let* ((progress (process-get active 'progress)))
                                 (string-remove-prefix "org-glance: cache " progress))
                               "reconciliation is running"))
                 (_ "is current"))))
    state))

(cl-defun org-glance-graph-compact (&optional (directory org-glance-directory))
  "Compact DIRECTORY's metadata store; a no-op when already compact.
Merge sealed segments into one, drop superseded records and tombstones, and
reclaim deleted headlines' content.  Safe to run anytime."
  (interactive)
  (let* ((graph (org-glance-graph directory))
         (n (org-glance-graph:compact graph)))
    (when (called-interactively-p 'any)
      (message "org-glance: compacted; %d live headline(s)." n))
    n))

(defvar org-glance-migrate--warned nil
  "Non-nil once `org-glance-migrate-maybe' has warned this session.")

(cl-defun org-glance-migrate-maybe (&optional (directory org-glance-directory))
  "Warn once per session when DIRECTORY has legacy v1 metadata; return nil.
Never migrate or prompt; `M-x org-glance-migrate' converts."
  (when (and (not org-glance-migrate--warned)
             (org-glance-legacy-metadata-files directory))
    (setq org-glance-migrate--warned t)
    (display-warning 'org-glance
                     "Legacy .metadata.el detected; run `M-x org-glance-migrate' to convert it to the graph store."
                     :warning))
  nil)

;;;###autoload
(cl-defun org-glance-migrate-versions (&optional (directory org-glance-directory))
  "Migrate DIRECTORY's legacy blobs to immutable roots."
  (interactive)
  (let* ((graph (org-glance-graph directory))
         (root (org-glance-graph:directory graph)))
    (org-glance-job:run
     root 'version-migration
     (lambda ()
       (let ((count (org-glance-graph:migrate-versions graph)))
         (message "org-glance: migrated %d legacy headline version(s)" count)
         count)))))

(defface org-glance-link-materialize-face
  '((((background dark)) (:inherit default :underline "MediumPurple3"))
    (t (:inherit default :underline "Magenta")))
  "Face of `glance:' links and their deprecated aliases (follow = edit)."
  :group 'org-glance
  :group 'faces)

(defface org-glance-link-overview-face
  '((((background dark)) (:inherit default :slant italic))
    (t (:inherit default :slant italic)))
  "Face of `org-glance-overview:' links (follow = browse a filtered view)."
  :group 'org-glance
  :group 'faces)

(cl-defun org-glance-link:complete-material ()
  "Complete a `glance:ID' link by picking a headline."
  (org-glance-ensure-init)
  (org-glance--edge->link-path
   (org-glance-headline-metadata:id
    (org-glance-material:completing-read org-glance-graph))))

(cl-defun org-glance-link:complete-open ()
  "Org link completion for `org-glance-open': pick an active, linked headline."
  (org-glance-ensure-init)
  (->> (org-glance-material:completing-read
        org-glance-graph
        :prompt "Open: "
        :filter (lambda (m) (and (org-glance-headline-metadata:active? m)
                            (org-glance-headline-metadata:linked? m))))
       org-glance-headline-metadata:id
       (concat "org-glance-open:")))

(org-link-set-parameters
 org-glance-link-edge-type
 :follow #'org-glance-link:material
 :activate-func #'org-glance-material:activate-reference
 :face 'org-glance-link-materialize-face
 :complete #'org-glance-link:complete-material)

(org-link-set-parameters
 "org-glance-material"
 :follow #'org-glance-link:material
 :activate-func #'org-glance-material:activate-reference
 :face 'org-glance-link-materialize-face)

(org-link-set-parameters
 "org-glance-visit"
 :follow #'org-glance-link:material
 :activate-func #'org-glance-material:activate-reference
 :face 'org-glance-link-materialize-face)

(org-link-set-parameters
 "org-glance-open"
 :follow #'org-glance-link:open
 :complete #'org-glance-link:complete-open)

(org-link-set-parameters
 "org-glance-overview"
 :follow #'org-glance-link:overview
 :face 'org-glance-link-overview-face)

(defun org-glance-link:material (path &optional _)
  "Materialize the headline PATH refers to; ignore a `?kind=' suffix.
Serves `glance:' and its deprecated material and visit aliases."
  (org-glance-ensure-init)
  (switch-to-buffer
   (org-glance-material:open org-glance-graph (car (split-string path "[?]")))))

(defun org-glance-link:open (id &optional _)
  "Open a link inside the org-glance headline identified by ID."
  (org-glance-ensure-init)
  (let ((headline (org-glance-graph:headline org-glance-graph id)))
    (unless headline (user-error "org-glance: headline %s not found" id))
    (org-glance-material:open-link headline)))

(defun org-glance-link:overview (path &optional _)
  "Open the overview PATH describes: \"TAG[?KEY=VALUE&...]\".
A bare TAG merges the ambient `org-glance-filter-spec' as `org-glance-overview'
does; a `?'-qualified PATH applies exactly its own filter.  Either lands in
`org-glance-overview-default-view'."
  (org-glance-ensure-init)
  (let ((spec (org-glance-filter:from-link-path path)))
    (if (string-match-p "[?]" path)
        (org-glance-overview:visit-default org-glance-graph spec)
      (org-glance-overview spec))))

(provide 'org-glance)
;;; org-glance.el ends here
