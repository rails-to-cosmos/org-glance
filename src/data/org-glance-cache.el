;;; org-glance-cache.el --- Private local projection  -*- lexical-binding: t; -*-

;;; Commentary:
;; The rebuildable SQLite projection owned by org-glance.

;;; Code:

(declare-function org-glance--batch-worker-command "org-glance-core")
(declare-function org-glance-config:current "org-glance-config")
(declare-function org-glance-config:native-keywords "org-glance-config")
(defvar org-glance-config--pending-context)
(declare-function org-glance-config:refresh "org-glance-config")
(declare-function org-glance-config:snapshot "org-glance-config")
(declare-function org-glance-config:cache-key "org-glance-config")
(declare-function org-glance-tag-config:todo-declarations "org-glance-tag-config" (text))
(declare-function org-glance-tag-config:declaration-keywords
                  "org-glance-tag-config" (declarations))
(defvar org-glance--reindex-processes)

(require 'cl-lib)
(require 'json)
(require 'org-glance-change-log)
(require 'org-glance-config-file)
(require 'sqlite)
(require 'url-util)

(require 'org-glance-graph)
(require 'org-glance-headline)
(require 'org-glance-filter)
(require 'org-glance-job)
(require 'org-glance-version)

(define-error 'org-glance-cache-configuration-stale
  "Cached rows require configuration reconciliation")

(define-error 'org-glance-cache-schema-stale
  "Cached rows require schema migration")

(defvar org-glance-cache--rebuilds nil
  "Graphs whose explicit rebuild owns cache reconciliation in this session.")

(defvar org-glance-cache--schema-repairs nil
  "Graphs whose cache schema is being migrated by the current read.")

(defconst org-glance-cache:version 12
  "Private org-glance cache schema version.")

(defconst org-glance-cache--legacy-shared-version 6)
(defconst org-glance-cache--first-configuration-version 10)

(defconst org-glance-cache--log-cursor-table "org_glance_change_log_cursor_v1"
  "Machine-local table for committed change-log offsets.")

(defconst org-glance-cache--configuration-format 3
  "Generation format for dependency checks and heading interpretation.")

(defconst org-glance-cache--projection-record
  "CASE WHEN role IN ('conflict','rejected') AND event_id IS NOT NULL AND json_valid(record_payload) THEN json_set(record_payload,'$.id',logical_id||'/'||event_id) ELSE record_payload END"
  "SQL expression giving searchable branches exact version addresses.")

(defconst org-glance-cache--exact-shadow-join
  "JOIN org_headline ON role='current' AND org_headline.id=headline_projection.logical_id||'/'||event_id
AND org_headline.digest=source_digest"
  "SQL join matching a current compatibility row to its immutable event bytes.")

(defun org-glance-cache--payload-identity-sql (column)
  "Build a predicate checking that COLUMN's JSON ID names its logical row."
  (format "CASE WHEN json_valid(%s) THEN json_type(%s,'$.id')='text'
AND json_extract(%s,'$.id')=headline_projection.logical_id END"
          column column column))

(defconst org-glance-cache--logical-payload-identity
  (org-glance-cache--payload-identity-sql "record_payload")
  "SQL predicate checking a logical projection payload against its row address.")

(defconst org-glance-cache--identified-logical-payload
  (concat "CASE WHEN " org-glance-cache--logical-payload-identity " THEN record_payload END")
  "SQL expression returning a family payload identified by its logical address.")

(defconst org-glance-cache--identified-projection-record
  (concat "CASE WHEN role IN ('current','recovery') THEN "
          org-glance-cache--identified-logical-payload
          " ELSE " org-glance-cache--projection-record " END")
  "SQL expression validating logical payloads and addressing other branches.")

(defconst org-glance-cache--classified-logical-projection
  (concat "CASE WHEN " org-glance-cache--logical-payload-identity
          " THEN coalesce(org_headline.record,record_payload) END")
  "SQL expression selecting an identified logical payload or its exact shadow.")

(defconst org-glance-cache--classified-projection
  (concat "CASE WHEN role IN ('current','recovery') THEN "
          org-glance-cache--classified-logical-projection
          " ELSE " org-glance-cache--projection-record " END")
  "SQL expression for classified reads of exact ordinary shadows.")

(defconst org-glance-cache--classified-shadow-integrity
  (concat " AND " (org-glance-cache--payload-identity-sql "org_headline.record"))
  "SQL guard checking a shadow payload against its logical row address.")

(defconst org-glance-cache--classified-projection-from
  (concat " FROM headline_projection LEFT " org-glance-cache--exact-shadow-join
          org-glance-cache--classified-shadow-integrity)
  "SQL source admitting an ordinary shadow of a valid current projection.")

(defcustom org-glance-cache-progress-step 25
  "Family or event interval between cache reconciliation and rebuild messages."
  :type 'natnum
  :group 'org-glance)

(defvar org-glance-cache--worker-ticket nil
  "Temporary file whose removal requests cancellation of this worker.")

(defvar org-glance-cache--worker-directory nil
  "Canonical graph directory of the current automatic worker.")

(defconst org-glance-cache--cancel-poll-seconds 0.2
  "Minimum seconds between cancellation checks inside a family loop.")

(defvar org-glance-cache--cancel-checked-at nil
  "Time of the worker's most recent cancellation poll.")

(defvar org-glance-cache--refresh-trigger nil
  "Origin of the current asynchronous refresh request.")

(defvar org-glance-cache--explicit-retry nil
  "Non-nil for a user-requested reconciliation and complete family recheck.")

(defvar org-glance-cache--worker-publications nil
  "Number of completed publications in the current worker run.")

(defvar org-glance-cache--worker-notices nil
  "Number of external entries applied in the current worker run.")

(defvar org-glance-cache--worker-family-counts nil
  "Family projection outcomes accumulated in the current worker attempt.")

(defvar org-glance-cache--family-progress-started nil
  "Start time for reporting event counts within a worker's staged rebuild.")

(defconst org-glance-cache--cancelled-exit 130
  "Exit status after cooperative cancellation of a cache worker.")

(defun org-glance-cache--check-cancel ()
  "Quit the worker when the caller has withdrawn its ticket."
  (org-glance-job:heartbeat)
  (when (and org-glance-cache--worker-ticket
             (not (file-exists-p org-glance-cache--worker-ticket)))
    (signal 'quit nil))
  (when (and org-glance-cache--worker-directory org-glance-session--inherited-id
             (not (org-glance-session:current-p org-glance-cache--worker-directory)))
    (signal 'org-glance-session-displaced (list org-glance-cache--worker-directory))))

(defvar org-glance-cache-classify-on-read t
  "When non-nil, classify committed heading receipts using current settings.")

(defvar org-glance-cache--classification-settings nil
  "Shared settings pinned for the current classified read.")

(defconst org-glance-cache--classification-context-limit 128)
(defconst org-glance-cache--classification-entry-limit 32768)
(defconst org-glance-cache--classification-frame-limit 8)

(defvar org-glance-cache--classification-contexts nil
  "Org TODO regexps memoized by heading scope on the leased reader.")

(defvar org-glance-cache--classification-bases nil
  "Base entries collected while selecting a classified projection.")

(defvar org-glance-cache--generation-dependent-read nil
  "Whether a decoded row requires the committed configuration generation.")

(defconst org-glance-cache--schema
  '("CREATE TABLE IF NOT EXISTS cache_migration (from_version INTEGER PRIMARY KEY, to_version INTEGER NOT NULL, strategy TEXT NOT NULL)"
    "CREATE TABLE IF NOT EXISTS source (path TEXT PRIMARY KEY, digest TEXT NOT NULL, producer TEXT NOT NULL)"
    "CREATE TABLE IF NOT EXISTS headline (id TEXT PRIMARY KEY, path TEXT NOT NULL REFERENCES source(path) ON DELETE CASCADE, digest TEXT NOT NULL, org_id TEXT, org_id_property TEXT, title TEXT NOT NULL, state TEXT, priority TEXT, tags TEXT NOT NULL, scheduled TEXT, deadline TEXT, closed TEXT, category TEXT NOT NULL, created TEXT, producer TEXT NOT NULL)"
    "CREATE INDEX IF NOT EXISTS headline_path ON headline(path)"
    "CREATE INDEX IF NOT EXISTS headline_org_id ON headline(org_id)"
    "CREATE TABLE IF NOT EXISTS org_headline (id TEXT PRIMARY KEY REFERENCES headline(id) ON DELETE CASCADE, path TEXT NOT NULL, digest TEXT NOT NULL, content_hash TEXT NOT NULL, record TEXT NOT NULL, producer TEXT NOT NULL)"
    "CREATE TABLE IF NOT EXISTS edge (src TEXT NOT NULL REFERENCES headline(id) ON DELETE CASCADE, dst TEXT NOT NULL REFERENCES headline(id) ON DELETE CASCADE, kind TEXT, via TEXT NOT NULL, PRIMARY KEY(src, dst, kind, via))"
    "CREATE INDEX IF NOT EXISTS edge_dst ON edge(dst)"
    "CREATE TABLE IF NOT EXISTS headline_family (logical_id TEXT PRIMARY KEY, state TEXT NOT NULL, current_version_id TEXT, family_fingerprint TEXT NOT NULL, reconciled_epoch TEXT, verified INTEGER NOT NULL, revived INTEGER NOT NULL)"
    "CREATE TABLE IF NOT EXISTS headline_event (logical_id TEXT NOT NULL REFERENCES headline_family(logical_id) ON DELETE CASCADE, event_id TEXT NOT NULL, kind TEXT NOT NULL, parents_json TEXT NOT NULL, targets_json TEXT NOT NULL, observed_leaves_json TEXT NOT NULL, payload_digest TEXT, producer TEXT NOT NULL, created TEXT NOT NULL, envelope TEXT NOT NULL, PRIMARY KEY(logical_id,event_id))"
    "CREATE TABLE IF NOT EXISTS headline_payload_observation (logical_id TEXT NOT NULL, event_id TEXT NOT NULL, path TEXT NOT NULL, observed_digest TEXT, payload_state TEXT NOT NULL, PRIMARY KEY(logical_id,event_id), FOREIGN KEY(logical_id,event_id) REFERENCES headline_event(logical_id,event_id) ON DELETE CASCADE)"
    "CREATE TABLE IF NOT EXISTS headline_projection (logical_id TEXT NOT NULL REFERENCES headline_family(logical_id) ON DELETE CASCADE, event_id TEXT, role TEXT NOT NULL, source_digest TEXT, parser_contract TEXT NOT NULL, record_payload TEXT, PRIMARY KEY(logical_id,event_id))"
    "CREATE INDEX IF NOT EXISTS headline_projection_logical_role ON headline_projection(logical_id,role)"
    "CREATE UNIQUE INDEX IF NOT EXISTS headline_projection_metadata ON headline_projection(logical_id) WHERE event_id IS NULL"
    "CREATE TABLE IF NOT EXISTS inventory_directory (path TEXT PRIMARY KEY, stamp TEXT NOT NULL)"
    "CREATE TABLE IF NOT EXISTS configuration_dependency (singleton INTEGER PRIMARY KEY CHECK(singleton=1), format INTEGER NOT NULL, fingerprint TEXT NOT NULL)")
  "DDL owned by org-glance.")

(defconst org-glance-cache--schema-object-count-sql
  (concat "SELECT count(*) FROM sqlite_master WHERE name IN ("
          (mapconcat
           (lambda (sql)
             (unless (string-match "IF NOT EXISTS \\([^ ]+\\)" sql)
               (error "Cache schema object has no stable name: %s" sql))
             (concat "'" (match-string 1 sql) "'"))
           org-glance-cache--schema ",") ")")
  "Query counting the current schema's named tables and indexes.")

(defvar org-glance-cache--staging-path nil
  "Database selected while constructing a staged generation.")
(defvar org-glance-cache--publication-check nil
  "Function rechecking staged source evidence before publication.")

(cl-defun org-glance-cache:path (graph)
  "Return GRAPH's private SQLite cache path."
  (or org-glance-cache--staging-path
      (org-glance-graph:cache-file graph "org-glance.sqlite3")))

(defun org-glance-cache--legacy-copy-stamp (legacy)
  "Describe LEGACY's main file when SQLite journal files are absent."
  (unless (cl-some (lambda (suffix)
                     (let ((path (concat legacy suffix)))
                       (or (file-exists-p path) (file-symlink-p path))))
                   '("-wal" "-shm" "-journal"))
    (let ((attrs (file-attributes legacy)))
      (when (and attrs (null (file-attribute-type attrs)))
        (list (file-attribute-device-number attrs)
              (file-attribute-inode-number attrs)
              (file-attribute-size attrs)
              (file-attribute-modification-time attrs)
              (file-attribute-status-change-time attrs))))))

(defun org-glance-cache--legacy-uri (path)
  "Build a read-only SQLite URI for PATH."
  (concat "file:" (mapconcat #'url-hexify-string (split-string path "/") "/")
          "?mode=ro"))

(defun org-glance-cache--attach-legacy (db legacy directory)
  "Attach LEGACY read-only to DB, using DIRECTORY for a stable WAL-free copy."
  (let ((source (file-truename legacy))
        (attach "ATTACH DATABASE ? AS legacy"))
    (condition-case err
        (sqlite-execute db attach (vector (org-glance-cache--legacy-uri source)))
      (sqlite-error
       (let ((stamp (org-glance-cache--legacy-copy-stamp source))
             (copy (expand-file-name "legacy.sqlite3" directory)))
         (unless (and stamp
                      (with-temp-buffer
                        (set-buffer-multibyte nil)
                        (insert-file-contents-literally source nil 18 20)
                        (equal (buffer-string) (unibyte-string 2 2))))
           (signal (car err) (cdr err)))
         (copy-file source copy)
         (unless (and (equal stamp (org-glance-cache--legacy-copy-stamp source))
                      (equal source (file-truename legacy)))
           (signal (car err) (cdr err)))
         (sqlite-execute db attach
                         (vector (concat (org-glance-cache--legacy-uri copy)
                                         "&immutable=1"))))))))

(cl-defun org-glance-cache--migrate (graph)
  "Import GRAPH's former shared projection once, preserving the original."
  (unless org-glance-cache--staging-path
    (let ((target (org-glance-cache:path graph))
          (legacy (org-glance-graph:cache-file graph "glance.sqlite3")))
      (when (and (not (file-exists-p target)) (file-exists-p legacy)
                 (with-temp-buffer
                   (set-buffer-multibyte nil)
                   (insert-file-contents-literally legacy nil 0 16)
                   (equal (buffer-string) "SQLite format 3\0")))
        (let* ((directory (make-temp-file
                           (expand-file-name ".cache-migration-"
                                             (file-name-directory target)) t))
               (stage (expand-file-name "org-glance.sqlite3" directory))
               (db (sqlite-open (expand-file-name "reader.sqlite3" directory))))
          (unwind-protect
              (progn
                (org-glance-cache--attach-legacy db legacy directory)
                (when (= org-glance-cache--legacy-shared-version
                         (caar (sqlite-select db "PRAGMA legacy.user_version")))
                  (sqlite-execute db "VACUUM legacy INTO ?" (vector stage))
                  (sqlite-close db)
                  (setq db (sqlite-open stage))
                  (org-glance-cache--prepare db)
                  (org-glance-cache--transaction
                   db
                   (lambda ()
                     (sqlite-execute db "DROP TABLE IF EXISTS org_glance_change_log_cursor_v1")
                     (dolist (table (sqlite-select db "SELECT name FROM sqlite_master WHERE type='table' AND (name LIKE 'glance_%' OR name='producer_projection') ORDER BY CASE name WHEN 'glance_source' THEN 1 WHEN 'glance_dataset' THEN 2 WHEN 'glance_checkpoint' THEN 3 WHEN 'glance_projection_epoch_v1' THEN 0 ELSE -1 END"))
                       (sqlite-execute db (format "DROP TABLE %s"
                                                  (org-glance-cache--quote-identifier
                                                   (car table)))))
                     (dolist (statement org-glance-cache--schema)
                       (sqlite-execute db statement))
                     (sqlite-execute db "UPDATE headline SET producer='org-glance' WHERE EXISTS(SELECT 1 FROM org_headline o WHERE o.id=headline.id AND o.path=headline.path AND o.digest=headline.digest)")
                     (sqlite-execute db "UPDATE source SET producer='org-glance' WHERE EXISTS(SELECT 1 FROM headline h WHERE h.path=source.path AND h.producer='org-glance')")
                     (sqlite-execute db "DELETE FROM headline WHERE producer!='org-glance'")
                     (sqlite-execute db "DELETE FROM source WHERE producer!='org-glance' AND NOT EXISTS(SELECT 1 FROM headline WHERE headline.path=source.path)")
                     (sqlite-execute db "DELETE FROM headline_projection WHERE parser_contract NOT LIKE 'org-glance:%'")
                     (sqlite-execute db "INSERT OR IGNORE INTO headline_projection(logical_id,event_id,role,source_digest,parser_contract,record_payload) SELECT f.logical_id,f.current_version_id,'recovery',o.digest,'org-glance:1',o.record FROM headline_family f JOIN headline h ON h.id=f.logical_id||'/'||f.current_version_id JOIN org_headline o ON o.id=h.id AND o.path=h.path AND o.digest=h.digest JOIN headline_event e ON e.logical_id=f.logical_id AND e.event_id=f.current_version_id AND e.payload_digest=o.digest WHERE NOT EXISTS(SELECT 1 FROM headline_projection p WHERE p.logical_id=f.logical_id)")
                     (dolist (row (sqlite-select db "SELECT logical_id FROM headline_family WHERE state NOT IN ('empty','deleted') AND NOT EXISTS(SELECT 1 FROM headline_projection p WHERE p.logical_id=headline_family.logical_id)"))
                       (let* ((id (car row))
                              (metadata (make-org-glance-headline-metadata
                                         :id id :title (concat id " — recovery")
                                         :tags [] :recovery "unavailable")))
                         (sqlite-execute
                          db "INSERT INTO headline_projection(logical_id,event_id,role,source_digest,parser_contract,record_payload) VALUES(?,NULL,'recovery',NULL,'org-glance:1',?)"
                          (vector id (decode-coding-string
                                      (json-serialize
                                       (org-glance-headline-metadata:serialize metadata))
                                      'utf-8 t)))))
                     (sqlite-execute db "INSERT OR IGNORE INTO cache_migration VALUES(6,12,'import')")
                     (sqlite-execute db "UPDATE headline_family SET verified=0")
                     (sqlite-execute db "DELETE FROM inventory_directory")
                     (sqlite-execute db (format "PRAGMA user_version=%d"
                                                org-glance-cache:version))))
                  (sqlite-close db)
                  (setq db nil)
                  (condition-case err
                      (add-name-to-file stage target)
                    (file-already-exists nil)
                    (error (signal (car err) (cdr err))))))
            (when db (sqlite-close db))
            (delete-directory directory t)))))))

(cl-defun org-glance-cache--transaction (db thunk)
  "Call THUNK in an immediate transaction on DB."
  (sqlite-execute db "BEGIN IMMEDIATE")
  (let (committed)
    (unwind-protect
        (prog1 (funcall thunk)
          (sqlite-commit db)
          (setq committed t))
      (unless committed
        (let ((inhibit-quit t))
          (ignore-errors (sqlite-rollback db)))))))

(cl-defmacro org-glance-cache--with-write-transaction ((db graph) &body body)
  "Bind DB to GRAPH's cache and run BODY in an immediate transaction.
Commit on normal return and roll back on a nonlocal exit."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(org-glance-cache--with-db
    ,graph (lambda (,db)
             (org-glance-cache--transaction ,db (lambda () ,@body)))))

(defun org-glance-cache--require-log-segment (segment)
  "Signal unless SEGMENT is a canonical scoped change-log key."
  (unless (pcase (split-string segment "/" nil)
            (`(,scope ,writer ,name)
             (and (member scope '("portable" "local"))
                  (org-glance-change-log:writer-id-p writer)
                  (org-glance-change-log:segment-number name))))
    (error "Invalid change-log segment key")))

(defun org-glance-cache--log-cursor-row (db segment)
  "Read DB's offset for SEGMENT from the installed private cursor table."
  (caar (sqlite-select db
                       "SELECT byte_offset FROM org_glance_change_log_cursor_v1 WHERE segment=?"
                       (vector segment))))

(defun org-glance-cache:log-cursor (db segment)
  "Return DB's committed offset for SEGMENT, or nil if it is absent."
  (org-glance-cache--require-log-segment segment)
  (when (sqlite-select db "SELECT name FROM sqlite_master WHERE type='table' AND name=?"
                       (vector org-glance-cache--log-cursor-table))
    (org-glance-cache--log-cursor-row db segment)))

(cl-defun org-glance-cache:with-log-cursor (db segment &key expected next publish)
  "Commit PUBLISH's rows with SEGMENT's NEXT offset on DB.
Signal if DB's held offset differs from EXPECTED.  Call PUBLISH with no
arguments in the same immediate transaction."
  (org-glance-cache--require-log-segment segment)
  (org-glance-cache--transaction
   db
   (lambda ()
     (org-glance-cache--write-log-cursor db segment expected next)
     (funcall publish))))

(defun org-glance-cache--write-log-cursor (db segment expected next)
  "Set SEGMENT's offset from EXPECTED to NEXT in DB's write transaction."
  (unless (and (integerp next) (<= 0 next org-glance-change-log:segment-limit)
               (or (null expected)
                   (and (integerp expected) (<= 0 expected next))))
    (error "Invalid change-log cursor advance"))
  (org-glance-cache--ensure-log-cursor-table db)
  (unless (equal expected (org-glance-cache--log-cursor-row db segment))
    (error "Change-log cursor no longer matches the observation"))
  (sqlite-execute db "INSERT INTO org_glance_change_log_cursor_v1(segment,byte_offset) VALUES (?,?) ON CONFLICT(segment) DO UPDATE SET byte_offset=excluded.byte_offset"
                  (vector segment next)))

(defun org-glance-cache--ensure-log-cursor-table (db)
  "Install DB's private log cursor table."
  (sqlite-execute
   db (format "CREATE TABLE IF NOT EXISTS org_glance_change_log_cursor_v1 (segment TEXT NOT NULL PRIMARY KEY, byte_offset INTEGER NOT NULL CHECK(typeof(byte_offset)='integer' AND byte_offset BETWEEN 0 AND %d))"
              org-glance-change-log:segment-limit)))

(cl-defun org-glance-cache:consume-log-segment (graph segment bytes &optional committed)
  "Consume a verified prefix of bounded SEGMENT BYTES for GRAPH.
Return the committed offset, or nil when no offset has been committed.
Stop at the first unreadable record or unresolved family observation.
Call COMMITTED with each family ID after its rows and offset commit."
  (org-glance-graph--require-current graph)
  (org-glance-cache--require-log-segment segment)
  (org-glance-cache--with-db
   graph
   (lambda (db)
     (org-glance-graph--with-source-context
       (let* ((held (org-glance-cache:log-cursor db segment))
              (scan (org-glance-change-log:scan bytes (or held 0)))
              (local (string-prefix-p "local/" segment)))
         (catch 'held
           (dolist (record (plist-get scan :records) held)
             (pcase-let ((`(,next ,effect ,id ,event) record))
               (unless (org-glance-cache--consume-log-record
                        graph db local effect id event segment held next)
                 (throw 'held held))
               (setq held next)
               (when committed (funcall committed id))))))))))

(cl-defun org-glance-cache--with-log-observation
    (graph local effect id event apply &optional bootstrap)
  "Call APPLY with ID's verified observation, Snapshot IDs and a source check.
Resolve an old moved put during BOOTSTRAP."
  (let* ((root (org-glance-graph:directory graph))
         (portable (f-join root ".org-glance" "data"))
         (machine-local (f-join root ".org-glance" "local" "data"))
         (source-root (if local machine-local portable))
         (destination-root (if local portable machine-local))
         (source (org-glance-cache--log-family-location root source-root id))
         (destination (org-glance-cache--log-family-location root destination-root id))
         (org-glance-version--exhaustive-revalidation t))
    (when (and source destination)
      (let ((in-source (when (eq :observe (car source))
                         (org-glance-cache--log-observe (cdr source) id)))
            (in-destination (when (eq :observe (car destination))
                              (org-glance-cache--log-observe (cdr destination) id))))
        (cl-labels ((present (observation)
                      (and observation
                           (or (org-glance-version-observation:inventory observation)
                               (file-exists-p (f-join (org-glance-version-observation:directory observation)
                                                      "data.org")))))
                    (ready-p (observation kind)
                      (and observation (member event (org-glance-version-observation:inventory observation))
                           (cl-find-if (lambda (version)
                                         (and (equal event (org-glance-version:id version))
                                              (eq kind (org-glance-version:kind version))
                                              (or (org-glance-version:valid version)
                                                  (equal "purged" (org-glance-version:source-state version)))))
                                       (org-glance-version-observation:history observation)))))
          (let* ((tombstone (and (equal effect "delete") (ready-p in-source 'tombstone)))
                 (observation
                  (cond
                   ((and (present in-source) (present in-destination)) nil)
                   ((or tombstone (and (equal effect "put") (ready-p in-source 'snapshot)))
                    in-source)
                   ((and (or bootstrap (equal effect "delete"))
                         (not (present in-source))
                         (ready-p in-destination 'snapshot))
                    in-destination))))
            (when observation
              (let* ((history (org-glance-version-observation:history observation))
                     (leaves (org-glance-version-observation:leaves observation))
                     (candidates (org-glance-version:candidates history :leaves leaves))
                     (named (unless tombstone
                              (cl-find event history :key #'org-glance-version:id :test #'equal)))
                     (snapshots (mapcar #'org-glance-version:id
                                        (cl-remove-if-not (lambda (entry)
                                                            (eq 'snapshot (org-glance-version:kind entry)))
                                                          candidates))))
                (unless tombstone (cl-pushnew event snapshots :test #'equal))
                (when (and (cl-every #'org-glance-version:valid candidates)
                           (or tombstone
                               (and named
                                    (or (memq named leaves)
                                        (equal "purged" (org-glance-version:source-state named))
                                        (org-glance-cache--version-metadata
                                         graph id named
                                         (cdr (gethash event
                                                       (org-glance-version-observation:payloads observation))))))))
                  (funcall apply observation snapshots
                           (lambda ()
                             (and (equal source (org-glance-cache--log-family-location root source-root id))
                                  (equal destination (org-glance-cache--log-family-location root destination-root id))
                                  (or (null in-source)
                                      (org-glance-version--observation-current-p in-source t))
                                  (or (null in-destination)
                                      (org-glance-version--observation-current-p in-destination t))))))))))))))

(cl-defun org-glance-cache--consume-log-record
    (graph db local effect id event segment held next)
  "Observe ID in both scopes and commit its verified projection with NEXT."
  (let ((version (sqlite-select db "PRAGMA data_version")))
    (org-glance-cache--with-log-observation
     graph local effect id event
     (lambda (observation snapshots current-p)
       (let* ((events (make-hash-table :test #'equal))
              (plan (org-glance-cache--prepare-family
                     graph id nil :observation observation :event-index events)))
         (catch 'held
           (org-glance-cache:with-log-cursor
            db segment :expected held :next next
            :publish
            (lambda ()
              (unless (and (equal version (sqlite-select db "PRAGMA data_version"))
                           (funcall current-p)
                           (cl-every (pcase-lambda (`(,ident ,envelope))
                                       (equal envelope (gethash ident events)))
                                     (sqlite-select db "SELECT event_id,envelope FROM headline_event WHERE logical_id=?" (vector id))))
                (throw 'held nil))
              (org-glance-cache--apply-family db plan)
              (unless (and (equal '((1)) (sqlite-select db "SELECT verified FROM headline_family WHERE logical_id=?" (vector id)))
                           (cl-every (lambda (snapshot)
                                       (sqlite-select db "SELECT 1 FROM headline_payload_observation WHERE logical_id=? AND event_id=? AND payload_state IN ('available','purged')" (vector id snapshot)))
                                     snapshots)
                           (org-glance-session:current-p (org-glance-graph:directory graph) :retry t))
                (throw 'held nil))))
           t))))))

(defun org-glance-cache--capture-log-segments (capture)
  "Read and validate a snapshot of scoped segment bytes from CAPTURE."
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar
     (pcase-lambda (`(,segment . ,bytes))
       (org-glance-cache--require-log-segment segment)
       (unless (and (stringp bytes) (not (multibyte-string-p bytes)))
         (error "Change-log input must be unibyte"))
       (when (gethash segment seen)
         (error "Duplicate change-log segment %s" segment))
       (puthash segment t seen)
       (cons (copy-sequence segment) (copy-sequence bytes)))
     (funcall capture))))

(defun org-glance-cache--bootstrap-log-proof (graph db local effect id event)
  "Return a source check when GRAPH's staged DB covers the supplied notice."
  (org-glance-cache--with-log-observation
   graph local effect id event
   (lambda (observation snapshots current-p)
     (let* ((history (org-glance-version-observation:history observation))
            (dir (org-glance-version-observation:directory observation))
            (events (org-glance-cache--event-pairs history)))
       (when (and
              (equal (list (list (org-glance-cache--event-fingerprint events)
                                 (org-glance-cache--observation-inventory-proof observation)))
                     (sqlite-select db "SELECT family_fingerprint,reconciled_epoch FROM headline_family WHERE logical_id=? AND verified=1" (vector id)))
              (cl-every
               (lambda (snapshot)
                 (let ((version (cl-find snapshot history :key #'org-glance-version:id :test #'equal)))
                   (equal (list (list (or (org-glance-version:source-path version)
                                          (org-glance-version:data-file dir snapshot))))
                          (sqlite-select db "SELECT path FROM headline_payload_observation WHERE logical_id=? AND event_id=? AND payload_state IN ('available','purged')"
                                         (vector id snapshot)))))
               snapshots))
         current-p)))
   t))

(define-error 'org-glance-cache-bootstrap-raced
  "org-glance: bootstrap History changed before publication")

(defun org-glance-cache--seed-log-segments (graph segments)
  "Commit verified prefixes of SEGMENTS in GRAPH's staged database."
  (org-glance-graph--with-source-context
    (let ((org-glance-version--observations (make-hash-table :test #'equal)) checks)
      (org-glance-cache--with-write-transaction (db graph)
        (org-glance-cache--ensure-log-cursor-table db)
        (dolist (entry segments)
          (let* ((segment (car entry))
                 (local (string-prefix-p "local/" segment))
                 (expected (org-glance-cache:log-cursor db segment))
                 (held (or expected 0))
                 (scan (org-glance-change-log:scan (cdr entry) held))
                 (verified (make-hash-table :test #'equal)))
            (catch 'held
              (dolist (record (plist-get scan :records))
                (pcase-let ((`(,next . (,effect ,id ,event)) record))
                  (unless (gethash (cdr record) verified)
                    (let ((check (org-glance-cache--bootstrap-log-proof
                                  graph db local effect id event)))
                      (unless check (throw 'held nil))
                      (puthash (cdr record) t verified)
                      (push check checks)))
                  (setq held next))))
            (unless (equal held expected)
              (org-glance-cache--write-log-cursor db segment expected held)))))
      (let ((prior org-glance-cache--publication-check))
        (setq org-glance-cache--publication-check
              (lambda ()
                (when prior (funcall prior))
                (unless (cl-every #'funcall checks)
                  (signal 'org-glance-cache-bootstrap-raced nil))))))))

(defun org-glance-cache:bootstrap-log-cache (graph capture)
  "Reconstruct GRAPH's cold cache and atomically seed its segment offsets.
Call CAPTURE before the census and after publication for alists of scoped
keys and unibyte segment snapshots.  Drain the later append-only bytes."
  (org-glance-cache--census-log-cache graph capture 'cold))

(defun org-glance-cache:reconcile-log-cache (graph capture)
  "Reconcile GRAPH's existing cache and advance source-verified offsets.
Use CAPTURE as in `org-glance-cache:bootstrap-log-cache'.  Retain prior
family evidence and segment progress when authority remains unresolved."
  (org-glance-cache--census-log-cache graph capture 'existing))

(defun org-glance-cache--census-log-cache (graph capture log-census)
  "Publish GRAPH's LOG-CENSUS using segments returned by CAPTURE."
  (when org-glance-cache--staging-path
    (error "Cannot run a change-log census inside a staged publication"))
  (org-glance-job:report :phase "Reading change-log segments")
  (let ((initial (org-glance-cache--capture-log-segments capture))
        (org-glance-version--exhaustive-revalidation t))
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (org-glance-cache--reconcile-in-stage graph t :include-legacy (eq log-census 'cold))
       (org-glance-job:report :phase "Checking change-log positions")
       (org-glance-cache--seed-log-segments graph initial))
     :keep-log-progress (eq log-census 'existing) :log-census log-census)
    (org-glance-cache:close-readers graph)
    (org-glance-graph--invalidate-cache graph)
    (org-glance-job:report :phase "Applying change-log records")
    (dolist (segment-bytes (org-glance-cache--capture-log-segments capture))
      (pcase-let* ((`(,segment . ,bytes) segment-bytes)
                   (prefix (cdr (assoc segment initial))))
        (when (or (null prefix) (string-prefix-p prefix bytes))
          (org-glance-cache:consume-log-segment
           graph segment bytes
           (when org-glance-cache--worker-notices
             (lambda (_id) (cl-incf org-glance-cache--worker-notices)))))))))

(defun org-glance-cache--log-family-location (root scope id)
  "Resolve ID under SCOPE below ROOT for change-log replay.
Return (:observe . PATH) for ID's own or vacant path and (:foreign . PATH)
for another verified owner.  Return nil for an unresolved authority."
  (condition-case nil
      (let* ((entry (org-glance-graph--authority-family scope id t))
             (owner (car entry))
             (path (or (cdr entry) (org-glance-graph--family-path scope id))))
        (when (and (or (null entry) owner)
                   (cl-every (lambda (directory)
                               (org-glance-cache--log-family-path-p root directory id entry))
                             (org-glance-graph--location-directories path))
                   (or (not (org-glance-graph--split-location-p path))
                       (org-glance-graph--observe-split path owner)))
          (cons (if (or (null entry) (equal owner id)) :observe :foreign) path)))
    (user-error nil)))

(defun org-glance-cache--log-observe (location id)
  "Observe ID at a verified change-log LOCATION."
  (if (org-glance-graph--split-location-p location)
      (org-glance-graph--observe-split location id)
    (org-glance-version:observe location id)))

(defun org-glance-cache--log-family-path-p (root family id &optional enumerated)
  "Whether FAMILY below ROOT is a direct, accessible authority for ID.
ENUMERATED marks a location obtained from exact directory entries."
  (let ((versions (f-join family "versions"))
        (root (directory-file-name root)))
    (cl-labels ((safe-dir (path)
                  (or (equal path root)
                      (and (string-prefix-p (file-name-as-directory root) path)
                           (not (file-symlink-p path))
                           (or (not (file-exists-p path))
                               (and (file-accessible-directory-p path) (file-readable-p path)))
                           (safe-dir (directory-file-name (file-name-directory path)))))))
      (and (safe-dir versions)
           (not (file-symlink-p (f-join family "data.org")))
           (or enumerated (not (file-directory-p family))
               (org-glance-graph--exact-family-components-p family id))
           (or (not (file-directory-p versions))
               (cl-notany #'file-symlink-p
                          (directory-files versions t directory-files-no-dot-files-regexp t)))))))

(defun org-glance-cache--require-supported-version (db)
  "Return DB's schema version, refusing an unknown future cache."
  (let ((version (caar (sqlite-select db "PRAGMA user_version"))))
    (unless (and (integerp version) (<= 0 version org-glance-cache:version))
      (signal 'org-glance-storage-unsupported
              (list (format "Cache schema %s exceeds supported schema %s; upgrade org-glance"
                            version org-glance-cache:version))))
    version))

(defun org-glance-cache--rebuild-schema (db)
  "Replace DB's pre-private-cache tables before authoritative reconstruction."
  (dolist (table (sqlite-select
                  db
                  "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%' ORDER BY CASE name WHEN 'producer_projection' THEN 0 WHEN 'headline_projection' THEN 1 WHEN 'headline_payload_observation' THEN 2 WHEN 'headline_event' THEN 3 WHEN 'headline_family' THEN 4 WHEN 'edge' THEN 5 WHEN 'org_headline' THEN 6 WHEN 'glance_payload' THEN 7 WHEN 'headline' THEN 8 WHEN 'source' THEN 9 ELSE 10 END"))
    (sqlite-execute db (format "DROP TABLE IF EXISTS %s"
                               (org-glance-cache--quote-identifier (car table))))))

(defun org-glance-cache--install-schema-object (db prefix)
  "Install DB's current schema object selected by its unique SQL PREFIX."
  (let ((statement (cl-find-if (lambda (sql) (string-prefix-p prefix sql))
                               org-glance-cache--schema)))
    (unless statement (error "Unknown cache schema object: %s" prefix))
    (sqlite-execute db statement)))

(defun org-glance-cache--add-configuration-dependency (db)
  "Add DB's configuration dependency checkpoint."
  (org-glance-cache--install-schema-object
   db "CREATE TABLE IF NOT EXISTS configuration_dependency "))

(defun org-glance-cache--add-projection-index (db)
  "Add DB's indexed logical projection lookup."
  (org-glance-cache--install-schema-object
   db "CREATE INDEX IF NOT EXISTS headline_projection_logical_role "))

(defun org-glance-cache--add-migration-ledger (db)
  "Add DB's schema migration ledger while preserving all admitted evidence."
  (org-glance-cache--install-schema-object
   db "CREATE TABLE IF NOT EXISTS cache_migration "))

(defconst org-glance-cache--schema-migrations
  '((0 11 org-glance-cache--rebuild-schema "bootstrap")
    (1 11 org-glance-cache--rebuild-schema "rebuild")
    (2 11 org-glance-cache--rebuild-schema "rebuild")
    (3 11 org-glance-cache--rebuild-schema "rebuild")
    (4 11 org-glance-cache--rebuild-schema "rebuild")
    (5 11 org-glance-cache--rebuild-schema "rebuild")
    (6 11 org-glance-cache--rebuild-schema "rebuild")
    (7 10 org-glance-cache--add-configuration-dependency "upgrade")
    (10 11 org-glance-cache--add-projection-index "upgrade")
    (11 12 org-glance-cache--add-migration-ledger "upgrade"))
  "Known (FROM TO FUNCTION STRATEGY) private cache migration steps.")

(cl-defun org-glance-cache--initialise (db)
  "Apply DB's ordered migrations inside the caller's staging transaction."
  (let ((version (org-glance-cache--require-supported-version db)))
    (while (< version org-glance-cache:version)
      (let* ((step (assq version org-glance-cache--schema-migrations))
             (next (cadr step)))
        (unless (and step (> next version) (<= next org-glance-cache:version))
          (error "Missing private cache migration from %s" version))
        (funcall (nth 2 step) db)
        (org-glance-cache--add-migration-ledger db)
        (sqlite-execute db "INSERT OR IGNORE INTO cache_migration VALUES(?,?,?)"
                        (vector version next (nth 3 step)))
        (sqlite-execute db (format "PRAGMA user_version=%d" next))
        (setq version next)))
    (unless (= (length org-glance-cache--schema)
               (caar (sqlite-select db org-glance-cache--schema-object-count-sql)))
      (dolist (statement org-glance-cache--schema)
        (sqlite-execute db statement)))))

(cl-defun org-glance-cache--prepare (db)
  "Configure DB for concurrent org-glance processes."
  (sqlite-execute db "PRAGMA busy_timeout=5000")
  (sqlite-select db "PRAGMA journal_mode=WAL")
  (sqlite-execute db "PRAGMA foreign_keys=ON"))

(cl-defun org-glance-cache--with-db (graph fn)
  "Call FN with GRAPH's prepared private database, when SQLite is available."
  (when (sqlite-available-p)
    (make-directory (org-glance-graph:cache-path graph) t)
    (org-glance-cache--migrate graph)
    (let ((db (sqlite-open (org-glance-cache:path graph))))
      (unwind-protect
          (let ((version (org-glance-cache--require-supported-version db)))
            (org-glance-cache--prepare db)
            (if (and (not org-glance-cache--staging-path)
                     (/= org-glance-cache:version version))
                (progn
                  (sqlite-close db)
                  (setq db nil)
                  (org-glance-cache:upgrade graph)
                  (org-glance-cache--with-db graph fn))
              (org-glance-cache--transaction
               db (lambda () (org-glance-cache--initialise db)))
              (funcall fn db)))
        (when db (sqlite-close db))))))

(defconst org-glance-cache--migration-failed-format
  "Automatic cache schema migration failed: %s")

(cl-defun org-glance-cache--read-db (graph fn &optional configuration-independent classify)
  "Call FN against GRAPH's committed cache, migrating an old schema once.
CONFIGURATION-INDEPENDENT permits maintenance probes without queuing refresh.
CLASSIFY permits read-time heading classification when enabled."
  (org-glance-session:read-current-p (org-glance-graph:directory graph))
  (condition-case nil
      (org-glance-cache--read-db-once graph fn configuration-independent classify)
    (org-glance-cache-schema-stale
     (unless (org-glance-session:current-p (org-glance-graph:directory graph) :retry t)
       (cl-return-from org-glance-cache--read-db nil))
     (when (memq graph org-glance-cache--schema-repairs)
       (user-error "Cache schema remained incompatible after automatic migration"))
     (message "org-glance: preparing headline index; waiting for reconciliation...")
     (condition-case err
         (progn
           (let ((org-glance-cache--schema-repairs
                  (cons graph org-glance-cache--schema-repairs)))
             (org-glance-cache--wait-for-refresh graph)
             (org-glance-cache:upgrade graph))
           (org-glance-cache--read-db-once graph fn configuration-independent classify))
       (org-glance-storage-unsupported (signal (car err) (cdr err)))
       (error (user-error org-glance-cache--migration-failed-format
                          (error-message-string err)))))))

(defvar org-glance-cache--decoded-records nil
  "Serialized metadata shared within one committed read snapshot.")

(cl-defstruct (org-glance-cache--reader
               (:constructor org-glance-cache--make-reader))
  path identity db projection live-projection authority context-settings contexts
  classification-version classification-proof classification-entries classification-frames)

(defvar org-glance-cache--current-reader nil
  "Reader leased by the current committed transaction.")

(defvar org-glance-cache--readers nil
  "Read connections in most-recently-used order.")
(defvar org-glance-cache--active-readers nil
  "Connections currently leased by a read transaction.")
(defvar org-glance-cache--retain-new-readers t
  "Retain newly opened UI readers; maintenance binds nil.")
(defconst org-glance-cache--reader-limit 16
  "Maximum number of retained read connections.")

(define-error 'org-glance-cache-reader-replaced
  "Cache file changed while acquiring a read snapshot")

(defun org-glance-cache--file-identity (path)
  "Return PATH's device and inode, or nil when absent."
  (when-let* ((attributes (file-attributes path 'integer)))
    (list (file-attribute-device-number attributes)
          (file-attribute-inode-number attributes))))

(defun org-glance-cache--retire-reader (reader)
  "Remove READER from reuse, closing it after its active lease ends."
  (setq org-glance-cache--readers (delq reader org-glance-cache--readers))
  (unless (memq (org-glance-cache--reader-db reader)
                org-glance-cache--active-readers)
    (ignore-errors (sqlite-close (org-glance-cache--reader-db reader)))))

(defun org-glance-cache:close-readers (&optional graph)
  "Retire GRAPH's read connection, or all read connections when GRAPH is nil.
An active reader closes when its current operation returns."
  (let ((path (and graph (expand-file-name (org-glance-cache:path graph)))))
    (dolist (reader (copy-sequence org-glance-cache--readers))
      (when (or (null path) (equal path (org-glance-cache--reader-path reader)))
        (org-glance-cache--retire-reader reader)))))

(org-glance-cache:close-readers)

(add-hook 'kill-emacs-hook #'org-glance-cache:close-readers)

(defun org-glance-cache--acquire-reader (path identity)
  "Lease a reader for PATH with IDENTITY, reusing an idle connection."
  (let ((existing (unless org-glance-cache--staging-path
                    (cl-find path org-glance-cache--readers
                             :key #'org-glance-cache--reader-path :test #'equal))))
    (when (and existing
               (not (equal identity (org-glance-cache--reader-identity existing))))
      (org-glance-cache--retire-reader existing)
      (setq existing nil))
    (if (and existing
             (not (memq (org-glance-cache--reader-db existing)
                        org-glance-cache--active-readers)))
        (progn
          (setq org-glance-cache--readers
                (cons existing (delq existing org-glance-cache--readers)))
          existing)
      (let* ((db (sqlite-open path))
             (reader (org-glance-cache--make-reader
                      :path path :identity identity :db db)))
        (condition-case err
            (progn
              (sqlite-execute db "PRAGMA busy_timeout=50")
              (sqlite-execute db "PRAGMA query_only=ON")
              (when (and org-glance-cache--retain-new-readers
                         (not org-glance-cache--staging-path) (not existing))
                (when (>= (length org-glance-cache--readers)
                          org-glance-cache--reader-limit)
                  (when-let* ((idle (cl-find-if
                                     (lambda (entry)
                                       (not (memq (org-glance-cache--reader-db entry)
                                                  org-glance-cache--active-readers)))
                                     (reverse org-glance-cache--readers))))
                    (org-glance-cache--retire-reader idle)))
                (when (< (length org-glance-cache--readers)
                         org-glance-cache--reader-limit)
                  (push reader org-glance-cache--readers)))
              reader)
          ((error quit)
           (ignore-errors (sqlite-close db))
           (signal (car err) (cdr err))))))))

(defvar org-glance-cache--reader-configuration-stale nil
  "Whether the current reader's parsing dependency is stale.")

(defun org-glance-cache--call-reader (graph reader fn configuration-independent classify)
  "Call FN in READER's GRAPH snapshot.
Apply CLASSIFY or bypass the freshness check for CONFIGURATION-INDEPENDENT."
  (let* ((db (org-glance-cache--reader-db reader))
         (org-glance-cache--current-reader reader)
         (org-glance-cache--active-readers (cons db org-glance-cache--active-readers))
         (org-glance-cache--decoded-records (make-hash-table :test #'equal))
         (org-glance-cache--reader-configuration-stale nil)
         (org-glance-cache--classification-settings
          (and classify org-glance-cache-classify-on-read
               (not org-glance-cache--staging-path) (org-glance-config:current graph)))
         (org-glance-cache--classification-contexts
          (when org-glance-cache--classification-settings
            (unless (eq org-glance-cache--classification-settings
                        (org-glance-cache--reader-context-settings reader))
              (setf (org-glance-cache--reader-context-settings reader)
                    org-glance-cache--classification-settings
                    (org-glance-cache--reader-contexts reader) (make-hash-table :test #'equal)))
            (org-glance-cache--reader-contexts reader)))
         (org-glance-cache--generation-dependent-read nil)
         complete)
    (unwind-protect
        (progn
          (sqlite-execute db "BEGIN")
          (prog1
              (let ((compatible (= org-glance-cache:version
                                   (caar (sqlite-select db "PRAGMA user_version")))))
                (unless compatible
                  (org-glance-cache--require-supported-version db)
                  (unless (or configuration-independent org-glance-cache--staging-path)
                    (signal 'org-glance-cache-schema-stale nil)))
                (unless (equal (org-glance-cache--reader-identity reader)
                               (org-glance-cache--file-identity
                                (org-glance-cache--reader-path reader)))
                  (signal 'org-glance-cache-reader-replaced nil))
                (when compatible
                  (when org-glance-cache--classification-settings
                    (org-glance-cache--admit-classification graph db reader configuration-independent))
                  (unless (or configuration-independent org-glance-cache--classification-settings)
                    (org-glance-cache--check-reader-configuration graph db))
                  (funcall fn db)))
            (when (and org-glance-cache--generation-dependent-read
                       (not configuration-independent))
              (if org-glance-cache--classification-settings
                  (unless (equal (org-glance-cache--reader-classification-proof reader)
                                 (or (org-glance-config:cache-key graph) ""))
                    (setq org-glance-cache--reader-configuration-stale t))
                (org-glance-cache--check-reader-configuration graph db)))
            (sqlite-commit db)
            (setq complete t)))
      (unless complete
        (ignore-errors (sqlite-rollback db))
        (org-glance-cache--retire-reader reader))
      (unless (memq reader org-glance-cache--readers)
        (ignore-errors (sqlite-close db)))
      (when (and complete org-glance-cache--reader-configuration-stale)
        (let ((org-glance-cache--refresh-trigger 'stale-read))
          (org-glance-cache:refresh-async graph t))))))

(defun org-glance-cache--check-reader-configuration (graph db)
  "Mark a committed GRAPH reader stale when DB has a different fingerprint."
  (let* ((key (org-glance-config:cache-key graph))
         (held (car (sqlite-select db "SELECT format,fingerprint FROM configuration_dependency WHERE singleton=1"))))
    (when (if held
              (or (not (eql (car held) org-glance-cache--configuration-format))
                  (not (equal (cadr held) (or key ""))))
            key)
      (when org-glance-cache--staging-path
        (signal 'org-glance-cache-configuration-stale nil))
      (setq org-glance-cache--reader-configuration-stale t))))

(cl-defun org-glance-cache--read-db-once (graph fn configuration-independent &optional classify)
  "Call FN in GRAPH's fresh pinned read with CONFIGURATION-INDEPENDENT.
CLASSIFY enables the experimental read when requested.
Reuse an idle connection; retry one file replacement before invoking FN."
  (let ((path (expand-file-name (org-glance-cache:path graph))))
    (when (sqlite-available-p)
      (cl-loop
       for attempt below 2
       do (let ((identity (org-glance-cache--file-identity path))
                invoked)
            (unless identity
              (org-glance-cache:close-readers graph)
              (unless (or configuration-independent org-glance-cache--staging-path)
                (signal 'org-glance-cache-schema-stale nil))
              (cl-return nil))
            (condition-case err
                (cl-return
                 (org-glance-cache--call-reader
                  graph (org-glance-cache--acquire-reader path identity)
                  (lambda (db) (setq invoked t) (funcall fn db))
                  configuration-independent classify))
              (org-glance-cache-reader-replaced
               (when (or invoked (= attempt 1))
                 (signal (car err) (cdr err))))))))))

(cl-defun org-glance-cache--file-digest (path &optional bytes)
  "Return PATH's raw SHA-256 digest, limited to BYTES when supplied."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path nil 0 bytes)
    (secure-hash 'sha256 (current-buffer))))

(cl-defun org-glance-cache--tags (metadata)
  "Return METADATA's tags in Glance's colon-delimited form."
  (let ((tags (org-glance-headline-metadata:tag-strings metadata)))
    (if tags (concat ":" (mapconcat #'identity tags ":") ":") "")))

(cl-defun org-glance-cache--priority (metadata)
  "Return METADATA's priority as Glance text, or nil."
  (when-let* ((priority (org-glance-headline-metadata:priority metadata)))
    (char-to-string priority)))

(cl-defun org-glance-cache--row-id (id path)
  "Return the Row identity for logical ID stored at PATH."
  (if (org-glance-version:file-p path)
      (concat id "/" (file-name-nondirectory
                       (directory-file-name (file-name-directory path))))
    id))

(cl-defun org-glance-cache--prepare-headline
    (graph metadata &key repair-heading maintenance overrides)
  "Prepare METADATA's compatibility projection from GRAPH.
REPAIR-HEADING updates heading fields for matching WAL rows.
MAINTENANCE retains only receipt-backed OVERRIDES in classified projections."
  (let* ((id (org-glance-headline-metadata:id metadata))
         (receipt (and org-glance-graph--edit-publication
                       (eq graph (org-glance-publication:graph
                                  org-glance-graph--edit-publication))
                       (equal id (org-glance-publication:id
                                  org-glance-graph--edit-publication))
                       org-glance-graph--edit-publication))
         (version (and receipt (org-glance-publication:version receipt)))
         (path (if version (f-join (org-glance-version:directory version) "data.org")
                 (org-glance-graph:content-path graph id)))
         (row-id (and path (org-glance-cache--row-id id path)))
         (source (when (and (not receipt) path (f-file? path))
                   (org-glance-version--read-payload path)))
         (contents (if receipt (org-glance-publication:contents receipt)
                     (and source (org-glance-version--payload-contents source))))
         (headline (and contents (org-glance-graph--parse-blob graph contents)))
         (facts (and headline (org-glance-headline--content-facts headline)))
         (digest (and contents (if version (org-glance-version:content-sha256 version)
                                 (org-glance-version--payload-digest source))))
         (content-hash (and headline (org-glance-headline:hash headline)))
         (recorded-hash (and (or repair-heading org-glance-cache-classify-on-read)
                             (org-glance-headline-metadata:hash metadata)))
         (matches (and recorded-hash content-hash (equal content-hash recorded-hash)))
         (prior (and headline overrides
                     (org-glance-cache--retained-heading-override
                      (gethash (cons row-id digest) overrides) id headline)))
         (attest (and org-glance-cache-classify-on-read
                      (or prior (and (not maintenance) (or matches (null recorded-hash))))))
         (metadata
          (cond
           (prior
            (org-glance-graph--repair-heading-facts
             metadata :state (plist-get prior :state) :title (plist-get prior :title)
             :priority (org-glance-headline-metadata--decode nil (plist-get prior :priority))
             :commented (eq t (plist-get prior :commented))))
           ((and headline (or (and maintenance org-glance-cache-classify-on-read)
                              (and repair-heading matches)))
            (org-glance-graph--with-parsed-heading metadata headline))
           (t metadata)))
         (record (plist-put
                  (org-glance-headline-metadata:serialize metadata)
                  :hash content-hash))
         (payload (and record contents (decode-coding-string
                                        (org-glance-cache--context-record record contents headline attest)
                                        'utf-8 t))))
    (when (and contents headline digest)
      (list
       (list
        "INSERT INTO source(path,digest,producer) VALUES(?,?,?) ON CONFLICT(path) DO UPDATE SET digest=excluded.digest, producer=excluded.producer"
        (vector path digest "org-glance"))
       (list
        "INSERT INTO headline(id,path,digest,org_id,org_id_property,title,state,priority,tags,scheduled,deadline,closed,category,created,producer) VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET path=excluded.path,digest=excluded.digest,org_id=excluded.org_id,org_id_property=excluded.org_id_property,title=excluded.title,state=excluded.state,priority=excluded.priority,tags=excluded.tags,scheduled=excluded.scheduled,deadline=excluded.deadline,closed=excluded.closed,category=excluded.category,created=excluded.created,producer=excluded.producer"
        (vector row-id path digest id
                (org-glance-headline:node-property "ID" headline)
                (org-glance-headline-metadata:title metadata)
                (org-glance-headline-metadata:state metadata)
                (org-glance-cache--priority metadata)
                (org-glance-cache--tags metadata)
                (org-glance-headline-metadata:schedule metadata)
                (org-glance-headline-metadata:deadline metadata)
                (plist-get facts :closed)
                (or (plist-get facts :category) "")
                (org-glance-headline:node-property
                 "ORG_GLANCE_CREATION_TIME" headline)
                "org-glance"))
       (list
        "INSERT INTO org_headline(id,path,digest,content_hash,record,producer) VALUES(?,?,?,?,?,?) ON CONFLICT(id) DO UPDATE SET path=excluded.path,digest=excluded.digest,content_hash=excluded.content_hash,record=excluded.record,producer=excluded.producer"
        (vector row-id path digest content-hash payload "org-glance"))))))

(cl-defun org-glance-cache--apply-statements (db statements)
  "Apply fully prepared STATEMENTS to DB."
  (dolist (statement statements) (apply #'sqlite-execute db statement)))

(cl-defun org-glance-cache--project (db graph metadata &key repair-heading overrides)
  "Project METADATA from GRAPH into DB with REPAIR-HEADING and proven OVERRIDES."
  (org-glance-cache--apply-statements
   db (org-glance-cache--prepare-headline
       graph metadata :repair-heading repair-heading :maintenance t :overrides overrides)))

(cl-defun org-glance-cache--project-edges (db metadata)
  "Replace METADATA's resolved outgoing edges in DB."
  (let* ((id (org-glance-headline-metadata:id metadata))
         (src (caar (sqlite-select db "SELECT id FROM headline WHERE org_id=?"
                                   (vector id)))))
    (when src
      (sqlite-execute db "DELETE FROM edge WHERE src=?" (vector src))
      (dolist (edge (org-glance-headline-metadata:relations metadata))
        (when-let* ((dst (caar (sqlite-select db "SELECT id FROM headline WHERE org_id=?"
                                              (vector (car edge))))))
          (sqlite-execute
           db "INSERT OR REPLACE INTO edge(src,dst,kind,via) VALUES(?,?,?,?)"
           (vector src dst (cdr edge) "row")))))))

(defsubst org-glance-cache--event-kind (kind)
  "Return the shared schema-2 name for event KIND."
  (pcase kind
    ('snapshot "snapshot-published")
    ('tombstone "tombstone-published")
    ('rejection "leaves-rejected")))

(defun org-glance-cache--event-envelope-fields (version)
  "Return VERSION's canonical shared schema-2 envelope fields."
  (let* ((kind (org-glance-version:kind version))
         (event (org-glance-cache--event-kind kind))
         (identity (list :version 2 :event event
                         :headline (org-glance-version:headline version)
                         :id (org-glance-version:id version)))
         (shape (if (eq kind 'rejection)
                    (list :targets
                          (apply #'vector (org-glance-version:targets version))
                          :observedLeaves
                          (apply #'vector
                                 (org-glance-version:observed-leaves version)))
                  (list :parents
                        (apply #'vector (org-glance-version:parents version)))))
         (tail (list :contentSha256
                     (org-glance-version:content-sha256 version)
                     :created (org-glance-version:created version)
                     :producer (org-glance-version:producer version))))
    (append identity shape tail)))

(defun org-glance-cache--event-envelope (version)
  "Return VERSION as a canonical shared schema-2 event envelope."
  (concat (json-serialize (org-glance-cache--event-envelope-fields version)) "\n"))

(defun org-glance-cache--event-pairs (history)
  "Prepare (VERSION . ENVELOPE) pairs from HISTORY."
  (mapcar (lambda (version)
            (cons version (org-glance-cache--event-envelope version)))
          history))

(defun org-glance-cache--event-fingerprint (events)
  "Hash EVENTS in event ID order, reordering the list in place."
  (secure-hash 'sha256
               (mapconcat #'cdr
                          (sort events
                                (lambda (a b)
                                  (string< (org-glance-version:id (car a))
                                           (org-glance-version:id (car b)))))
                          "")))

(cl-defun org-glance-cache--version-metadata (graph id version contents)
  "Parse VERSION's CONTENTS in GRAPH as metadata for ID.
When classification is enabled, return (METADATA . HEADLINE)."
  (when (eq 'snapshot (org-glance-version:kind version))
    (condition-case nil
        (let* ((headline (org-glance-graph--parse-blob graph contents))
               (metadata (org-glance-headline:metadata* headline))
               (record (org-glance-headline-metadata:serialize metadata)))
          (let ((metadata (org-glance-headline-metadata:deserialize
                           (plist-put record :id id))))
            (if org-glance-cache-classify-on-read
                (cons metadata headline)
              metadata)))
      (error nil))))

(cl-defun org-glance-cache--payload-observation
    (graph id version payload &optional (metadata-needed t))
  "Return VERSION's PAYLOAD state and optional metadata for ID in GRAPH.
With METADATA-NEEDED nil, verified ancestors carry only byte evidence."
  (let ((present (car payload))
        (contents (cdr payload)))
    (cond
     ((org-glance-version:source-state version) (cons (org-glance-version:source-state version) nil))
     ((not present) (cons "missing" nil))
     ((and (not metadata-needed) (org-glance-version:valid version)) (cons "available" nil))
     (t (let ((metadata (org-glance-cache--version-metadata graph id version contents)))
          (cond
           ((not metadata) (cons "unparseable" nil))
           ((org-glance-version:valid version) (cons "available" metadata))
           (t (cons "mismatch" metadata))))))))

(defun org-glance-cache--family-record (id event role observation contents)
  "Encode ID's EVENT with ROLE, payload OBSERVATION and exact CONTENTS."
  (when (cdr observation)
    (let* ((parsed (cdr observation))
           (metadata (if org-glance-cache-classify-on-read (car parsed) parsed))
           (headline (and org-glance-cache-classify-on-read (cdr parsed)))
           (record (org-glance-headline-metadata:serialize metadata)))
      (unless (equal "available" (car observation))
        (setq record (plist-put record :recovery (car observation))))
      (when (member role '("conflict" "rejected"))
        (setq record (plist-put record :id (concat id "/" event))))
      (decode-coding-string
       (org-glance-cache--context-record
        (org-glance-headline-metadata:serialize
         (org-glance-headline-metadata:deserialize record))
        contents headline)
       'utf-8 t))))

(defvar org-glance-cache--observed-family-events nil
  "Family inventories observed during one complete directory proof.")

(cl-defun org-glance-cache--inventory-event-ids (dir)
  "Return every event-directory name currently observable below DIR."
  (when dir
    (let* ((path (directory-file-name dir))
           (held (and org-glance-cache--observed-family-events
                      (gethash path org-glance-cache--observed-family-events))))
      (if held (cdr held)
        (let ((events (org-glance-cache--observe-inventory-directory
                       (f-join path "versions")
                       (lambda () (org-glance-version:inventory path)))))
          (when org-glance-cache--observed-family-events
            (puthash path (cons t events) org-glance-cache--observed-family-events))
          events)))))

(cl-defun org-glance-cache--inventory-proof (event-ids)
  "Return a stable local inventory proof for EVENT-IDS."
  (secure-hash 'sha256 (mapconcat #'identity event-ids "\n")))

(defconst org-glance-cache--split-inventory-prefix "split:"
  "Prefix identifying a verified split location in a family inventory proof.")

(defun org-glance-cache--split-inventory-p (proof)
  "Return non-nil if PROOF identifies a split location."
  (and proof (string-prefix-p org-glance-cache--split-inventory-prefix proof)))

(defun org-glance-cache--observation-inventory-proof (observation)
  "Identify OBSERVATION's events and, for split families, their locations."
  (if-let* ((locations (org-glance-version-observation:locations observation)))
      (let* ((root (org-glance-version-observation:authority observation))
             (scope (file-name-nondirectory (directory-file-name (file-name-directory root)))))
        (concat org-glance-cache--split-inventory-prefix
                (secure-hash 'sha256
                             (concat scope "\0"
                                     (mapconcat (lambda (entry)
                                                  (concat (car entry) "\0"
                                                          (file-relative-name (cdr entry) root)))
                                                locations "\0")))))
    (org-glance-cache--inventory-proof (org-glance-version-observation:inventory observation))))

(defvar org-glance-cache--observed-split-families nil
  "Split observations checked for the current complete inventory.")

(defvar org-glance-cache--observed-inventory-directories nil
  "Directory stamps accumulated by the current complete inventory.")

(defun org-glance-cache--observe-split-family (location id)
  "Observe split ID at LOCATION and include its file stamps in the census."
  (let ((key (cons location id)))
    (or (and org-glance-cache--observed-split-families
             (gethash key org-glance-cache--observed-split-families))
      (let ((observation (org-glance-graph--observe-split location id)))
        (when org-glance-cache--observed-split-families
          (maphash (lambda (path _stamp)
                     (push (cons path (org-glance-cache--path-stamp path))
                           org-glance-cache--observed-inventory-directories))
                   (org-glance-version-observation:proof observation))
          (unless (org-glance-version--observation-current-p observation t)
            (user-error "Split family source changed for headline %s" id))
          (puthash key observation org-glance-cache--observed-split-families))
        observation))))

(defun org-glance-cache--headline-inventory (graph id)
  "Return the inventory of GRAPH's physical family for ID."
  (org-glance-cache--location-inventory (org-glance-graph--headline-location graph id) id))

(defun org-glance-cache--location-inventory (location id)
  "Return ID's inventory from its physical LOCATION."
  (if (org-glance-graph--split-location-p location)
      (org-glance-version-observation:inventory
       (org-glance-cache--observe-split-family location id))
    (org-glance-cache--inventory-event-ids location)))

(cl-defun org-glance-cache--revived-p (history current)
  "Return non-nil when CURRENT descends from a Tombstone in HISTORY."
  (let ((by-id (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        (pending (and current (list current)))
        revived)
    (dolist (version history)
      (puthash (org-glance-version:id version) version by-id))
    (while (and pending (not revived))
      (let ((id (pop pending)))
        (unless (gethash id seen)
          (puthash id t seen)
          (when-let* ((version (gethash id by-id)))
            (if (eq 'tombstone (org-glance-version:kind version))
                (setq revived t)
              (dolist (parent (org-glance-version:parents version))
                (push parent pending)))))))
    revived))

(defun org-glance-cache--family-projection-roles (state leaves)
  "Return (LEAF . ROLE) pairs for a family in STATE.
LEAVES entries are (LEAF PAYLOAD-STATE REJECTED).
A nil LEAF in the result denotes metadata-only recovery."
  (or (cl-loop for (leaf payload-state rejected) in leaves
               when (member payload-state '("available" "mismatch"))
               collect (cons leaf
                             (cond
                              (rejected "rejected")
                              ((equal payload-state "mismatch") "recovery")
                              ((equal state "conflict") "conflict")
                              (t "current"))))
      (unless (member state '("deleted" "empty"))
        (list (cons nil "recovery")))))

(cl-defstruct org-glance-cache--family-plan
  id inventory admitted fingerprint statements readable-p missing-current
  split-observation split-events relay)

(defun org-glance-cache--relay-source (candidates payloads)
  "Return a compatibility-fold disposition for CANDIDATES and PAYLOADS."
  (cond
   ((cl-some (lambda (version)
               (and (eq 'snapshot (org-glance-version:kind version))
                    (not (equal "purged" (org-glance-version:source-state version)))
                    (null (cdr (gethash (org-glance-version:id version) payloads)))))
             candidates)
    :retry)
   ((cdr candidates) :conflict)
   ((and candidates (eq 'snapshot (org-glance-version:kind (car candidates))))
    (or (cdr (gethash (org-glance-version:id (car candidates)) payloads)) :no-current))
   (t :no-current)))

(defun org-glance-cache--observe-family (graph id inventory supplied)
  "Observe GRAPH's exact ID, reusing a SUPPLIED INVENTORY where applicable."
  (org-glance-graph--with-source-context
    (let ((org-glance-cache--observed-family-events
           (or org-glance-cache--observed-family-events (make-hash-table :test #'equal)))
          (org-glance-graph--family-events-function #'org-glance-cache--inventory-event-ids))
      (when (and supplied (not (file-directory-p (org-glance-graph:local-data-path graph))))
        (puthash (org-glance-graph--family-path (org-glance-graph:data-path graph) id)
                 (cons t inventory) org-glance-cache--observed-family-events))
      (let ((location (org-glance-graph--headline-location graph id)))
        (cond
         ((org-glance-graph--split-location-p location)
          (org-glance-cache--observe-split-family location id))
         (location
          (org-glance-version:observe
           location id (if supplied inventory (org-glance-cache--inventory-event-ids location))))
         (t (make-org-glance-version-observation)))))))

(cl-defun org-glance-cache--prepare-family
    (graph id &optional (inventory nil inventory-supplied-p) &key observation event-index relay)
  "Prepare ID's folded projection in GRAPH from INVENTORY or OBSERVATION.
When provided, fill EVENT-INDEX with event IDs and decoded envelopes."
  (let* ((observation (or observation
                          (org-glance-cache--observe-family graph id inventory
                                                           inventory-supplied-p)))
         (dir (org-glance-version-observation:directory observation))
         (inventory (org-glance-version-observation:inventory observation))
         (split (org-glance-version-observation:locations observation))
         (event-index (or event-index (and split (make-hash-table :test #'equal))))
         (history (and inventory
                       (org-glance-version-observation:history observation)))
         (payloads (org-glance-version-observation:payloads observation))
         (leaves (and history (org-glance-version-observation:leaves observation)))
         (leaf-ids (mapcar #'org-glance-version:id leaves))
         (candidates (org-glance-version:candidates history :leaves leaves))
         (candidate-ids (mapcar #'org-glance-version:id candidates))
         (rejected-ids (cl-set-difference leaf-ids candidate-ids :test #'equal))
         (sole (and (= 1 (length candidates)) (car candidates)))
         (state (cond
                 ((null history) "empty")
                 ((null candidates) "no-current")
                 ((> (length candidates) 1) "conflict")
                 ((eq 'tombstone (org-glance-version:kind sole)) "deleted")
                 ((org-glance-version:valid sole) "live")
                 (t "damaged")))
         (current (and sole (org-glance-version:id sole)))
         (revived (and (member state '("live" "damaged"))
                       (org-glance-cache--revived-p history current)))
         (events (org-glance-cache--event-pairs history))
         (progress-total (and org-glance-cache--family-progress-started (length events)))
         (fingerprint (org-glance-cache--event-fingerprint (copy-sequence events)))
         (inventory-proof (org-glance-cache--observation-inventory-proof observation))
         (admitted (mapcar #'org-glance-version:id history))
         (payload-observations (make-hash-table :test #'equal))
         statements)
    (when event-index
      (dolist (entry events)
        (puthash (org-glance-version:id (car entry))
                 (decode-coding-string (cdr entry) 'utf-8-unix)
                 event-index)))
    (cl-labels ((emit (sql values) (push (list sql values) statements)))
      (emit "DELETE FROM headline_family WHERE logical_id=?" (vector id))
      (when history
        (emit
         "INSERT INTO headline_family(logical_id,state,current_version_id,family_fingerprint,reconciled_epoch,verified,revived) VALUES(?,?,?,?,?,?,?)"
         (vector id state current fingerprint inventory-proof 1 (if revived 1 0)))
        (cl-loop for entry in events
                 for completed from 1
                 do
          (let* ((version (car entry))
                 (event (org-glance-version:id version))
                 (version-kind (org-glance-version:kind version))
                 (kind (org-glance-cache--event-kind version-kind))
                 (parents (json-serialize
                           (apply #'vector (org-glance-version:parents version))))
                 (targets (json-serialize
                           (apply #'vector (org-glance-version:targets version))))
                 (observed (json-serialize
                            (apply #'vector
                                   (org-glance-version:observed-leaves version)))))
            (emit
             "INSERT INTO headline_event(logical_id,event_id,kind,parents_json,targets_json,observed_leaves_json,payload_digest,producer,created,envelope) VALUES(?,?,?,?,?,?,?,?,?,?)"
             (vector id event kind parents targets observed
                     (org-glance-version:content-sha256 version)
                     (org-glance-version:producer version)
                     (org-glance-version:created version) (cdr entry)))
            (when (eq 'snapshot (org-glance-version:kind version))
              (let ((path (or (org-glance-version:source-path version)
                              (org-glance-version:data-file dir event)))
                    (observation
                     (org-glance-cache--payload-observation
                      graph id version (gethash event payloads) (member event leaf-ids))))
                (when (and split (not (equal "available" (car observation))))
                  (user-error "Unreadable split family Snapshot for headline %s" id))
                (when (member event leaf-ids)
                  (puthash event observation payload-observations))
                (emit
                 "INSERT INTO headline_payload_observation(logical_id,event_id,path,observed_digest,payload_state) VALUES(?,?,?,?,?)"
                 (vector id event path
                         (pcase (car observation)
                           ("available" (org-glance-version:content-sha256 version))
                           ("purged" (org-glance-version--payload-digest
                                      (org-glance-version--read-payload path))))
                         (car observation))))))
                 when progress-total
                 do (org-glance-cache--family-progress
                     "projecting" id completed progress-total
                     (org-glance-version:id (car entry))))
        (let ((roles
               (org-glance-cache--family-projection-roles
                state
                (cl-loop for version in leaves
                         for event = (org-glance-version:id version)
                         for observation = (gethash event payload-observations)
                         when observation
                         collect (list version (car observation)
                                       (member event rejected-ids))))))
          (dolist (entry roles)
            (let* ((version (car entry))
                   (event (and version (org-glance-version:id version)))
                   (role (cdr entry))
                   (observation (gethash event payload-observations))
                   (payload
                    (if event
                        (org-glance-cache--family-record
                         id event role observation (cdr (gethash event payloads)))
                      (let* ((damage (or (car-safe (and sole
                                                        (gethash current payload-observations)))
                                         "unavailable"))
                             (metadata (make-org-glance-headline-metadata
                                        :id id :title (format "%s — %s recovery" id damage)
                                        :tags [] :recovery damage)))
                        (decode-coding-string
                         (org-glance-cache--context-record
                          (org-glance-headline-metadata:serialize metadata) "")
                         'utf-8 t)))))
              (emit
               "INSERT INTO headline_projection(logical_id,event_id,role,source_digest,parser_contract,record_payload) VALUES(?,?,?,?,?,?)"
               (vector id event role
                       (and version (org-glance-version:content-sha256 version))
                       "org-glance:3" payload)))))))
    (make-org-glance-cache--family-plan
     :id id :inventory inventory :admitted admitted :fingerprint fingerprint
     :statements (nreverse statements)
     :split-observation (and split observation) :split-events (and split event-index)
     :relay (and relay inventory (org-glance-cache--relay-source candidates payloads))
     :missing-current
     (when (and event-index (equal state "damaged")
                (equal "missing" (car (gethash current payload-observations))))
       (cons current (org-glance-version:source-path sole)))
     :readable-p
     (and event-index
          (cl-every (lambda (candidate)
                      (if (eq 'tombstone (org-glance-version:kind candidate))
                          (org-glance-version:valid candidate)
                        (equal "available" (car (gethash (org-glance-version:id candidate)
                                                        payload-observations)))))
                    candidates)))))

(defun org-glance-cache--check-plan-source (plan &optional graph)
  "Refuse PLAN when its split source changed during preparation.
With GRAPH, also recheck both storage authorities."
  (when-let* ((observation (org-glance-cache--family-plan-split-observation plan)))
    (let ((id (org-glance-cache--family-plan-id plan)))
      (unless (and (or (not graph)
                       (let* ((org-glance-graph--family-census nil)
                              (location (org-glance-graph--headline-location graph id)))
                         (and (org-glance-graph--split-location-p location)
                              (equal (org-glance-graph--split-location-root location)
                                     (org-glance-version-observation:authority observation))
                              (equal (org-glance-graph--split-location-directories location)
                                     (org-glance-version-observation:directories observation)))))
                   (org-glance-version--observation-current-p observation t))
        (user-error "Split family source changed for headline %s" id)))))

(cl-defun org-glance-cache--complete-family-inventory-p
    (&key inventory admitted retained)
  "Check that INVENTORY admits every event and still contains RETAINED IDs."
  (and (null (cl-set-exclusive-or inventory admitted :test #'equal))
       (null (cl-set-difference retained inventory :test #'equal))))

(cl-defun org-glance-cache--apply-family (db plan)
  "Publish prepared family PLAN to DB after checking its retained events."
  (let* ((id (org-glance-cache--family-plan-id plan))
         (inventory (org-glance-cache--family-plan-inventory plan))
         (previous (sqlite-select
                    db "SELECT reconciled_epoch FROM headline_family WHERE logical_id=?"
                    (vector id)))
         (split-events (org-glance-cache--family-plan-split-events plan))
         (rows (sqlite-select
                db (if split-events "SELECT event_id,envelope FROM headline_event WHERE logical_id=?"
                     "SELECT event_id FROM headline_event WHERE logical_id=?")
                (vector id)))
         (events (mapcar #'car rows)))
    (org-glance-cache--check-plan-source plan)
    (when (and split-events
               (not (cl-every (pcase-lambda (`(,event ,envelope))
                                 (equal envelope (gethash event split-events)))
                               rows)))
      (user-error "Split family history changed for headline %s" id))
    (if (org-glance-cache--complete-family-inventory-p
         :inventory inventory :admitted (org-glance-cache--family-plan-admitted plan)
         :retained events)
        (progn
          (org-glance-cache--apply-statements
           db (org-glance-cache--family-plan-statements plan))
          t)
      (when (or split-events (org-glance-cache--split-inventory-p (caar previous)))
        (user-error "Incomplete split family history for headline %s" id))
      (let ((proof (org-glance-cache--inventory-proof inventory)))
        (if previous
            (sqlite-execute
             db "UPDATE headline_family SET reconciled_epoch=?,verified=0 WHERE logical_id=? AND (verified<>0 OR reconciled_epoch IS NOT ?)"
             (vector proof id proof))
          (sqlite-execute
           db "INSERT INTO headline_family(logical_id,state,current_version_id,family_fingerprint,reconciled_epoch,verified,revived) VALUES(?,?,?,?,?,0,0)"
           (vector id "empty" nil
                   (org-glance-cache--family-plan-fingerprint plan) proof)))
        nil))))

(cl-defun org-glance-cache--project-family
    (db graph id &optional (inventory nil inventory-supplied-p))
  "Replace logical family ID's folded cache projection in DB for GRAPH."
  (org-glance-cache--apply-family
   db (if inventory-supplied-p
          (org-glance-cache--prepare-family graph id inventory)
        (org-glance-cache--prepare-family graph id))))

(defun org-glance-cache--delete (db id)
  "Delete ID's source projection from DB."
  (dolist (row (sqlite-select db "SELECT path FROM headline WHERE org_id=?" (vector id)))
    (sqlite-execute db "DELETE FROM source WHERE path=?" (vector (car row)))))

(cl-defun org-glance-cache--headlines (graph)
  "Return GRAPH's live compatibility-WAL metadata."
  (org-glance-graph--wal-headlines graph))

(defun org-glance-cache--family-child-directories (directory)
  "Observe DIRECTORY's child-directory names for the current census."
  (org-glance-cache--observe-inventory-directory
   directory (apply-partially #'org-glance-graph--child-directories directory)))

(cl-defun org-glance-cache--family-ids
    (graph &optional include-legacy (roots (org-glance-graph:data-paths graph)))
  "Return exact family owners across GRAPH's ROOTS.
Include legacy-only roots when INCLUDE-LEGACY is non-nil."
  (let ((seen (or (org-glance-graph--paths-for-graph graph org-glance-graph--family-census)
                  (make-hash-table :test #'equal)))
        (visited 0)
        ids splits)
    (org-glance-job:report :phase "Scanning families" :completed 0 :unit "families")
    (dolist (root roots)
      (let ((locations (make-hash-table :test #'equal)))
        (org-glance-graph--map-family-directories
         (lambda (spelling directory)
           (when (and org-glance-cache--worker-ticket
                      (org-glance-cache--progress-point-p (cl-incf visited) nil))
             (org-glance-cache--check-cancel)
             (org-glance-job:report :phase "Scanning families" :completed visited
                                    :unit "families" :family spelling)
             (message "org-glance: cache reconcile: scanning (%d families)" visited))
           (let* ((inventory (org-glance-cache--inventory-event-ids directory))
                  (owner (org-glance-graph--family-owner directory spelling inventory)))
             (when (or inventory owner)
               (let* ((key (org-glance-graph--family-key spelling))
                      (previous (gethash key locations))
                      (known (and owner (gethash owner seen))))
                 (cond
                  (previous
                   (let ((paths (append (org-glance-graph--location-directories previous)
                                        (list directory))))
                     (unless (eq previous known)
                       (org-glance-graph--ambiguous-family-locations
                        (or owner spelling) root paths))
                     (let ((split (make-org-glance-graph--split-location
                                   :root root :directories (sort paths #'string<))))
                       (puthash key split locations)
                       (puthash owner split seen)
                       (unless (org-glance-graph--split-location-p previous)
                         (push owner splits)))))
                  (t
                   (puthash key directory locations)
                   (when owner
                     (when known
                       (org-glance-graph--duplicate-family-error
                        owner (append (org-glance-graph--location-directories known)
                                      (list directory))))
                     (puthash owner directory seen)
                     (when (or inventory include-legacy) (push owner ids)))))))))
         root :children #'org-glance-cache--family-child-directories)))
    (dolist (id splits)
      (let* ((expected (gethash id seen))
             (actual (let ((org-glance-graph--family-census nil))
                       (org-glance-graph--headline-location graph id))))
        (unless (equal expected actual)
          (user-error "Split family locations changed for headline %s" id))
        (org-glance-cache--observe-split-family expected id)))
    (sort ids #'string<)))

(defvar org-glance-cache--inventory-directory-proofs
  (make-hash-table :test #'eq :weakness 'key)
  "Stable directory stamps for each live graph's last complete inventory.")

(defvar org-glance-cache--recovery-publication-hook nil
  "Function called after recovery validation and before cache publication.")

(defvar org-glance-cache--recovery-phase-hook nil
  "Function called with each recovery generation publication phase.")

(defvar org-glance-cache--collect-inventory-proof nil
  "Non-nil while a complete inventory records stable directory stamps.")

(defconst org-glance-cache--git-proof-name "inventory-git-proof.eld"
  "Machine-local clean-Git proof for the persisted family inventory.")

(cl-defun org-glance-cache--git-output (directory &rest args)
  "Return Git stdout for ARGS in DIRECTORY, or nil when the command fails."
  (when (executable-find "git")
    (with-temp-buffer
      (let ((default-directory directory))
        (when (= 0 (apply #'process-file "git" nil (list (current-buffer) nil)
                          nil args))
          (string-trim-right (buffer-string)))))))

(cl-defun org-glance-cache--clean-git-proof (graph)
  "Return GRAPH's clean repository identity and HEAD, or nil when uncertain."
  (when-let* ((directory (org-glance-graph:directory graph))
              ((not (file-directory-p (org-glance-graph:local-data-path graph))))
              (root (org-glance-cache--git-output
                     directory "rev-parse" "--show-toplevel"))
              ((not (string-empty-p root)))
              (head (org-glance-cache--git-output root "rev-parse" "HEAD"))
              ((not (string-empty-p head)))
              (relative (file-relative-name directory root))
              (status (org-glance-cache--git-output
                       root "status" "--porcelain=v2" "--untracked-files=all"
                       "--" relative))
              ((string-empty-p status)))
    (list :root (file-truename root) :directory relative :head head
          :cache (let ((org-glance-cache--staging-path nil))
                   (org-glance-cache--file-identity (org-glance-cache:path graph))))))

(cl-defun org-glance-cache--git-proof-path (graph)
  "Return GRAPH's machine-local clean-Git proof path."
  (org-glance-graph:cache-file graph org-glance-cache--git-proof-name))

(cl-defun org-glance-cache--persist-git-proof (graph)
  "Persist GRAPH's clean Git state, removing an inapplicable prior proof."
  (unless org-glance-cache--staging-path
    (if-let* ((proof (org-glance-cache--clean-git-proof graph)))
        (org-glance-graph:cache-write graph org-glance-cache--git-proof-name proof)
      (let ((path (org-glance-cache--git-proof-path graph)))
        (when (f-exists? path) (f-delete path))))))

(cl-defun org-glance-cache--git-diff-paths (root before after relative)
  "Return (t . CHANGES) below RELATIVE from BEFORE to AFTER, or nil.
Each change pairs Git's status with its repository-relative path."
  (with-temp-buffer
    (let ((default-directory root))
      (when (= 0 (process-file "git" nil (current-buffer) nil
                               "diff" "--name-status" "--no-renames" "-z"
                               before after "--" relative))
        (let ((fields (split-string (buffer-string) "\0" t))
              changes)
          (while fields
            (let ((status (pop fields)) (path (pop fields)))
              (unless (and path (member status '("A" "D" "M" "T")))
                (cl-return-from org-glance-cache--git-diff-paths nil))
              (push (cons status path) changes)))
          (cons t changes))))))

(defun org-glance-cache--prior-git-family-owners (graph keys)
  "Return (t . OWNERS) for GRAPH's KEYS marked :prior, or nil."
  (let ((wanted (cl-loop for key being the hash-keys of keys using (hash-values state)
                         when (eq state :prior) collect key)))
    (if wanted
        (org-glance-cache--read-db
         graph
         (lambda (db)
           (cons t
                 (cl-loop for (id) in
                          (sqlite-select
                           db "SELECT logical_id FROM headline_family
                               WHERE logical_id COLLATE NOCASE IN (SELECT value FROM json_each(?))"
                           (vector (json-serialize (vconcat wanted))))
                          when (eq :prior (gethash (org-glance-graph--family-key id) keys))
                          collect id)))
         t)
      '(t))))

(cl-defun org-glance-cache--git-delta-owners (graph data-relative changes)
  "Resolve exact owners for a clean portable Git delta in GRAPH.
Return (t . IDS) for CHANGES below DATA-RELATIVE, or nil if unresolved."
  (let ((data (org-glance-graph:data-path graph))
        (org-glance-graph--family-components (make-hash-table :test #'equal))
        (keys (make-hash-table :test #'equal))
        owners)
    (pcase-dolist (`(,status . ,path) changes)
      (let ((id (org-glance-graph--version-family-id data-relative path)))
        (unless id (cl-return-from org-glance-cache--git-delta-owners nil))
        (let ((key (org-glance-graph--family-key id)))
          (if (equal status "A")
              (unless (gethash key keys) (puthash key :added keys))
            (puthash key :prior keys)))))
    (cl-loop for key being the hash-keys of keys
             do (when-let* ((entry (org-glance-graph--authority-family data key t)))
                  (unless (car entry) (cl-return-from org-glance-cache--git-delta-owners nil))
                  (push (car entry) owners)))
    (when-let* ((prior (org-glance-cache--prior-git-family-owners graph keys)))
      (cons t (sort (delete-dups (append owners (cdr prior))) #'string<)))))

(cl-defun org-glance-cache--clean-git-family-delta (graph)
  "Return (:proof PROOF :ids IDS) for a safe clean Git transition, or nil."
  (when-let* ((held (org-glance-graph:cache-read
                     graph org-glance-cache--git-proof-name))
              (current (org-glance-cache--clean-git-proof graph))
              ((equal (plist-get held :root) (plist-get current :root)))
              ((equal (plist-get held :directory)
                      (plist-get current :directory)))
              ((equal (plist-get held :cache) (plist-get current :cache)))
              (root (plist-get current :root))
              (data-relative
               (file-relative-name (org-glance-graph:data-path graph) root))
              (diff (org-glance-cache--git-diff-paths
                     root (plist-get held :head) (plist-get current :head)
                     data-relative))
              (owners (org-glance-cache--git-delta-owners graph data-relative (cdr diff))))
    (list :proof current :ids (cdr owners))))

(cl-defun org-glance-cache--path-stamp (path)
  "Return PATH's identity and mutation stamp, or nil when absent."
  (when-let* ((attributes (file-attributes path 'string)))
    (append (list (file-attribute-size attributes)
                  (file-attribute-inode-number attributes)
                  (file-attribute-device-number attributes))
            (time-convert (file-attribute-modification-time attributes) 'list)
            (time-convert (file-attribute-status-change-time attributes) 'list))))

(cl-defun org-glance-cache--observe-inventory-directory (dir thunk)
  "Call THUNK while recording a stable entry stamp for DIR."
  (if (not org-glance-cache--collect-inventory-proof)
      (funcall thunk)
    (cl-loop repeat 3
             for before = (org-glance-cache--path-stamp dir)
             for result = (funcall thunk)
             for after = (org-glance-cache--path-stamp dir)
             when (equal before after)
             return (progn
                      (push (cons dir after)
                            org-glance-cache--observed-inventory-directories)
                      result)
             finally (error "org-glance: immutable inventory changed during census: %s"
                            dir))))

(defun org-glance-cache--configuration-state-on-db (graph db)
  "Return DB's dependency state for GRAPH: current, stale or nil when absent."
  (when-let* ((held (car (sqlite-select
                         db "SELECT format,fingerprint FROM configuration_dependency WHERE singleton=1"))))
    (if (equal held (list org-glance-cache--configuration-format
                          (or (org-glance-config:cache-key graph) "")))
        'current
      'stale)))

(cl-defun org-glance-cache--configuration-current-on-db (graph db)
  "Return non-nil when DB's Rows use GRAPH's current parsing dependencies."
  (eq 'current (org-glance-cache--configuration-state-on-db graph db)))

(defun org-glance-cache--configuration-state (graph)
  "Return GRAPH's committed dependency state."
  (org-glance-cache--read-db
   graph (apply-partially #'org-glance-cache--configuration-state-on-db graph) t))

(cl-defun org-glance-cache--configuration-current-p (graph)
  "Return non-nil when GRAPH's committed cache uses its current configuration."
  (eq 'current (org-glance-cache--configuration-state graph)))

(defconst org-glance-cache--refresh-poll-seconds 0.1)

(defcustom org-glance-cache-refresh-wait-timeout 5
  "Maximum seconds to wait when an operation needs a refresh to finish."
  :type 'number
  :group 'org-glance)

(defconst org-glance-cache--refresh-timeout-message
  "Cache reconciliation timed out; see M-x org-glance-cache-status")

(defvar org-glance-cache--refresh-processes
  (make-hash-table :test #'eq :weakness 'key)
  "Active cache-refresh subprocess for each live graph.")

(defun org-glance-cache--wait-for-refresh (graph)
  "Wait for GRAPH's worker to exit or signal a timeout."
  (let ((active (gethash graph org-glance-cache--refresh-processes)))
    (when (processp active)
      (with-timeout
          (org-glance-cache-refresh-wait-timeout
           (user-error "%s" org-glance-cache--refresh-timeout-message))
        (condition-case nil
            (while (process-live-p active)
              (accept-process-output active org-glance-cache--refresh-poll-seconds))
          (quit
           (org-glance-cache--cancel-worker active)
           (signal 'quit nil)))))))

(cl-defun org-glance-cache--inventory-proof-current-p (graph)
  "Return non-nil when GRAPH's last directory-entry proof remains current."
  (unless (org-glance-cache--configuration-current-p graph)
    (cl-return-from org-glance-cache--inventory-proof-current-p nil))
  (org-glance-cache--source-proof-current-p graph))

(defun org-glance-cache--source-proof-current-p (graph)
  "Return non-nil when GRAPH's Git or directory proof remains current."
  (let ((git-path (org-glance-cache--git-proof-path graph)))
    (if (f-exists? git-path)
        (when-let* ((held (org-glance-graph:cache-read
                           graph org-glance-cache--git-proof-name)))
          (equal held (org-glance-cache--clean-git-proof graph)))
      (org-glance-cache--directory-inventory-current-p graph))))

(defun org-glance-cache--directory-inventory-current-p
    (graph &optional configuration-independent)
  "Check GRAPH's saved directory proof, optionally CONFIGURATION-INDEPENDENT."
  (when-let* ((proof
               (or (gethash graph org-glance-cache--inventory-directory-proofs)
                   (let ((loaded (org-glance-cache--load-inventory-proof
                                  graph configuration-independent)))
                     (when loaded
                       (puthash graph loaded org-glance-cache--inventory-directory-proofs)
                       loaded)))))
    (org-glance-cache--directory-proof-current-p proof)))

(defun org-glance-cache--projection-repairs (graph)
  "Return GRAPH's retained IDs, :full for a general fault, or :coherent."
  (or (org-glance-cache--read-db graph #'org-glance-cache--projection-repairs-on-db t)
      :full))

(defun org-glance-cache--projection-repairs-on-db (db)
  "Return the projection repair disposition from DB's snapshot."
  (let ((rows
         (sqlite-select
          db
          "SELECT NULL FROM headline LEFT JOIN headline_family
ON headline_family.logical_id=headline.org_id
WHERE headline.org_id IS NOT NULL AND headline.id!=headline.org_id
AND headline_family.logical_id IS NULL
UNION ALL
SELECT CASE WHEN verified=1 THEN NULL ELSE logical_id END FROM headline_family
WHERE state NOT IN ('deleted','empty') AND (verified!=1 OR NOT EXISTS (
SELECT 1 FROM headline_projection WHERE headline_projection.logical_id=headline_family.logical_id
AND headline_projection.parser_contract='org-glance:3'))")))
    (cond ((null rows) :coherent)
          ((member '(nil) rows) :full)
          (t (mapcar #'car rows)))))

(defun org-glance-cache--projection-coherent-p (graph)
  "Return non-nil when GRAPH's private projection is internally coherent."
  (eq :coherent (org-glance-cache--projection-repairs graph)))

(cl-defun org-glance-cache--directory-proof-current-p (proof)
  "Return non-nil when every directory stamp in PROOF remains current."
  (cl-every #'org-glance-cache:proof-entry-current-p proof))

(defun org-glance-cache:proof-entry-current-p (entry)
  "Return non-nil when observed directory ENTRY retains its stamp."
  (equal (cdr entry) (org-glance-cache--path-stamp (car entry))))

(defun org-glance-cache--inventory-proof-on-db (db)
  "Return DB's committed directory inventory stamps."
  (mapcar (lambda (row)
            (cons (car row) (json-parse-string (cadr row) :array-type 'list)))
          (sqlite-select db "SELECT path,stamp FROM inventory_directory")))

(cl-defun org-glance-cache--load-inventory-proof
    (graph &optional configuration-independent)
  "Read GRAPH's directory proof, optionally CONFIGURATION-INDEPENDENT."
  (condition-case nil
      (org-glance-cache--read-db graph #'org-glance-cache--inventory-proof-on-db
                                 configuration-independent)
    (sqlite-error nil)))

(cl-defun org-glance-cache--persist-inventory-proof (graph proof)
  "Replace GRAPH's persisted directory-entry PROOF."
  (org-glance-cache--with-write-transaction (db graph)
    (sqlite-execute db "DELETE FROM inventory_directory")
    (dolist (entry proof)
      (sqlite-execute
       db "INSERT INTO inventory_directory(path,stamp) VALUES(?,?)"
       (vector (car entry) (json-serialize (vconcat (cdr entry))))))))

(cl-defun org-glance-cache--record-complete-inventory (graph thunk)
  "Call THUNK and retain GRAPH's stable directory-entry proof on success."
  (let ((org-glance-cache--collect-inventory-proof t)
        (org-glance-cache--observed-inventory-directories nil)
        (org-glance-cache--observed-family-events (make-hash-table :test #'equal))
        (org-glance-cache--observed-split-families (make-hash-table :test #'equal))
        (org-glance-graph--family-census
         (make-org-glance-graph--location-snapshot
          :graph graph :paths (make-hash-table :test #'equal)))
        (org-glance-graph--family-components (make-hash-table :test #'equal))
        (org-glance-graph--family-events-function #'org-glance-cache--inventory-event-ids))
    (prog1 (funcall thunk)
      (let ((proof (delete-dups org-glance-cache--observed-inventory-directories)))
        (when org-glance-cache--staging-path
          (setq org-glance-cache--publication-check
                (lambda ()
                  (unless (org-glance-cache--directory-proof-current-p proof)
                    (signal 'org-glance-cache-rebuild-raced
                            '("source inventory changed before publication"))))))
        (puthash graph proof org-glance-cache--inventory-directory-proofs)
        (org-glance-cache--persist-inventory-proof graph proof)
        (org-glance-cache--with-db
         graph (lambda (db)
                 (sqlite-execute db "INSERT OR REPLACE INTO configuration_dependency VALUES(1,?,?)"
                                 (vector org-glance-cache--configuration-format
                                         (or (org-glance-config:cache-key graph) "")))))
        (org-glance-cache--persist-git-proof graph)))))

(cl-defun org-glance-cache--quote-identifier (name)
  "Return NAME quoted as one SQLite identifier."
  (concat "\"" (replace-regexp-in-string "\"" "\"\"" name t t) "\""))

(cl-defun org-glance-cache--validate-stage (stage)
  "Validate the complete SQLite generation at STAGE."
  (let ((db (sqlite-open stage)))
    (unwind-protect
        (progn
          (unless (equal '(("ok")) (sqlite-select db "PRAGMA integrity_check"))
            (error "org-glance: staged SQLite integrity failure"))
          (when (sqlite-select db "PRAGMA foreign_key_check")
            (error "org-glance: staged SQLite foreign-key failure"))
          (unless (= org-glance-cache:version
                     (caar (sqlite-select db "PRAGMA user_version")))
            (error "org-glance: staged SQLite format mismatch"))
          (when (sqlite-select
                 db
                 "SELECT logical_id FROM headline_projection WHERE role IN ('current','conflict','recovery','rejected') AND (record_payload IS NULL OR NOT json_valid(record_payload)) LIMIT 1")
            (error "org-glance: staged SQLite projection failure"))
          (sqlite-select db "PRAGMA wal_checkpoint(TRUNCATE)"))
      (sqlite-close db))))

(define-error 'org-glance-cache-generation-changed
  "org-glance: live generation changed before publication")

(cl-defun org-glance-cache--publish-on-connection
    (db stage version &key hook keep-log-progress log-census verify-owner)
  "Publish STAGE on DB if its observed VERSION is unchanged.
Call HOOK before publication and VERIFY-OWNER before writing and committing."
  (org-glance-job:report :phase "Validating generation")
  (org-glance-cache--require-supported-version db)
  (org-glance-cache--validate-stage stage)
  (when hook (funcall hook))
  (when verify-owner (funcall verify-owner))
  (unless (equal version (caar (sqlite-select db "PRAGMA data_version")))
    (signal 'org-glance-cache-generation-changed nil))
  (when (and (not log-census) org-glance-cache--publication-check)
    (funcall org-glance-cache--publication-check))
  (org-glance-job:report :phase "Publishing generation")
  (sqlite-execute db "ATTACH DATABASE ? AS cache_stage" (vector stage))
  (unwind-protect
      (progn
        (sqlite-execute db "PRAGMA foreign_keys=OFF")
        (org-glance-cache--transaction
         db
         (lambda ()
           (unless (equal version (caar (sqlite-select db "PRAGMA data_version")))
             (signal 'org-glance-cache-generation-changed nil))
           (when (and log-census (not (eq log-census 'rebuild))
                      org-glance-cache--publication-check)
             (funcall org-glance-cache--publication-check))
           (let ((objects
                  (sqlite-select
                   db "SELECT type,name,sql FROM cache_stage.sqlite_master WHERE sql IS NOT NULL AND name NOT LIKE 'sqlite_%' AND (? OR tbl_name<>?) ORDER BY CASE type WHEN 'table' THEN 0 WHEN 'index' THEN 1 WHEN 'view' THEN 2 ELSE 3 END,name"
                   (vector (if log-census 1 0) org-glance-cache--log-cursor-table))))
             (dolist (object
                      (sqlite-select
                       db "SELECT type,name FROM main.sqlite_master WHERE type IN ('table','view','trigger') AND name NOT LIKE 'sqlite_%' ORDER BY CASE type WHEN 'trigger' THEN 0 WHEN 'view' THEN 1 ELSE 2 END"))
               (unless (and keep-log-progress
                            (equal (cadr object) org-glance-cache--log-cursor-table))
                 (sqlite-execute
                  db (format "DROP %s %s" (upcase (car object))
                             (org-glance-cache--quote-identifier (cadr object))))))
             (dolist (object objects)
               (when (equal "table" (car object))
                 (sqlite-execute db (caddr object))
                 (let ((table (org-glance-cache--quote-identifier (cadr object))))
                   (sqlite-execute
                    db (format "INSERT INTO main.%s SELECT * FROM cache_stage.%s"
                               table table)))))
             (dolist (object objects)
               (unless (equal "table" (car object))
                 (sqlite-execute db (caddr object)))))
           (sqlite-execute
            db (format "PRAGMA user_version=%d" org-glance-cache:version))
           (when (sqlite-select db "PRAGMA foreign_key_check")
             (error "org-glance: published SQLite foreign-key failure"))
           (when (and (eq log-census 'rebuild) org-glance-cache--publication-check)
             (funcall org-glance-cache--publication-check))
           (org-glance-cache--check-cancel)
           (when verify-owner (funcall verify-owner)))))
    (sqlite-execute db "PRAGMA foreign_keys=ON")
    (sqlite-execute db "DETACH DATABASE cache_stage"))
  (when org-glance-cache--worker-publications
    (cl-incf org-glance-cache--worker-publications)))

(defvar org-glance-cache--change-log-settled
  (make-hash-table :test #'eq :weakness 'key)
  "Pilot segment stamps that need changed bytes before another fast poll.")

(defun org-glance-cache--reset-change-log-state (graph)
  "Discard settled identities and retire GRAPH's writers after a cache reset."
  (remhash graph org-glance-cache--change-log-settled)
  (when (org-glance-change-log:pilot-p (org-glance-graph:directory graph))
    (org-glance-change-log:retire-writers (org-glance-graph:directory graph))))

(cl-defun org-glance-cache:publish-staged (live stage &optional hook)
  "Validate STAGE and publish its complete state transactionally into LIVE.
Call HOOK after validation and before publication when non-nil."
  (org-glance-session:require-path live)
  (let ((db (sqlite-open live)))
    (unwind-protect
        (progn
          (org-glance-cache--require-supported-version db)
          (org-glance-cache--prepare db)
          (org-glance-cache--publish-on-connection
           db stage (caar (sqlite-select db "PRAGMA data_version"))
           :hook hook :verify-owner (apply-partially #'org-glance-session:require-path live))
          (maphash (lambda (_ graph)
                     (when (equal (file-truename live)
                                  (file-truename (org-glance-cache:path graph)))
                       (org-glance-cache--reset-change-log-state graph)))
                   org-glance-graph:list))
      (sqlite-close db))))

(defconst org-glance-cache--receipt-schema
  "CREATE TABLE IF NOT EXISTS %scache_rebuild_receipt(singleton INTEGER PRIMARY KEY CHECK(singleton=1), epoch TEXT NOT NULL)"
  "SQL format for the cache rebuild receipt with an optional schema qualifier.")

(defun org-glance-cache--read-rebuild-receipt (db &optional status)
  "Return DB's applied rebuild epoch from its STATUS attachment or main."
  (let ((schema (if status "status" "main")))
    (when (sqlite-select db (format "SELECT 1 FROM %s.sqlite_master WHERE type='table' AND name='cache_rebuild_receipt'" schema))
      (caar (sqlite-select db (format "SELECT epoch FROM %s.cache_rebuild_receipt WHERE singleton=1" schema))))))

(cl-defun org-glance-cache--seed-rebuild-stage (db stage)
  "Create fresh STAGE from DB's admitted family recovery evidence."
  (let ((fresh (sqlite-open stage)))
    (unwind-protect
        (progn
          (org-glance-cache--prepare fresh)
          (org-glance-cache--transaction
           fresh (lambda () (org-glance-cache--initialise fresh))))
      (sqlite-close fresh)))
  (sqlite-execute db "ATTACH DATABASE ? AS rebuild_stage" (vector stage))
  (unwind-protect
      (progn
        (dolist (table '(headline_family headline_event
                        headline_payload_observation headline_projection))
          (when (sqlite-select db "SELECT name FROM main.sqlite_master WHERE type='table' AND name=?"
                               (vector (symbol-name table)))
            (sqlite-execute
             db (format "INSERT INTO rebuild_stage.%s SELECT * FROM main.%s"
                        table table))))
        (when-let* ((epoch (org-glance-cache--read-rebuild-receipt db)))
          (sqlite-execute db (format org-glance-cache--receipt-schema "rebuild_stage."))
          (sqlite-execute db "INSERT INTO rebuild_stage.cache_rebuild_receipt VALUES(1,?)"
                          (vector epoch)))
        (sqlite-execute db "UPDATE rebuild_stage.headline_family SET verified=0"))
    (sqlite-execute db "DETACH DATABASE rebuild_stage")))

(defvar org-glance-cache--census-keeps-log-progress nil
  "Non-nil while a local census carries its live segment positions.")

(cl-defun org-glance-cache--with-staged-generation
    (graph thunk &key fresh keep-log-progress log-census publish-if)
  "Build GRAPH's next generation with THUNK, then publish it.
With FRESH, retain only admitted family recovery evidence from the old cache.
LOG-CENSUS checks the requested live cache state and copies staged cursors.
When PUBLISH-IF is supplied, publish only if it accepts THUNK's result."
  (org-glance-graph--require-current graph)
  (if org-glance-cache--staging-path
      (funcall thunk)
    (let* ((org-glance-cache--family-progress-started
            (and org-glance-cache--worker-ticket (float-time)))
           (org-glance-version--observation-progress
            (and org-glance-cache--family-progress-started
                 #'org-glance-cache--family-progress))
           (live (org-glance-cache:path graph))
           (parent (file-name-directory live))
           (_ (make-directory parent t))
           (stage-dir (make-temp-file
                       (expand-file-name ".generation-stage-" parent) t))
           (stage (expand-file-name "glance.sqlite3" stage-dir))
           (configuration (org-glance-config:snapshot graph))
           db
           (missing (make-symbol "missing"))
           (previous-proof
            (gethash graph org-glance-cache--inventory-directory-proofs missing))
           published)
      (unwind-protect
          (progn
            (org-glance-job:report :phase "Preparing staged cache")
            (setq db (sqlite-open live))
            (let* ((schema (org-glance-cache--require-supported-version db))
                   (version (progn (org-glance-cache--prepare db)
                                   (caar (sqlite-select db "PRAGMA data_version"))))
                   (org-glance-cache--census-keeps-log-progress
                    (or (eq log-census 'existing)
                        (and keep-log-progress (not fresh) (= schema org-glance-cache:version)
                             (sqlite-select db "SELECT name FROM sqlite_master WHERE type='table' AND name=?"
                                            (vector org-glance-cache--log-cursor-table)))))
                   (org-glance-cache--publication-check nil))
              (pcase log-census
                ('cold
                 (when (or (/= schema 0) (sqlite-select db "SELECT name FROM sqlite_master LIMIT 1"))
                   (error "org-glance: change-log bootstrap requires an empty cache")))
                ('existing
                 (unless (= schema org-glance-cache:version)
                   (error "org-glance: change-log census requires a compatible cache"))))
              (if fresh
                  (org-glance-cache--seed-rebuild-stage db stage)
                (sqlite-execute db "VACUUM INTO ?" (vector stage)))
              (let ((result (let ((org-glance-cache--staging-path stage))
                              (funcall thunk))))
                (let ((prior org-glance-cache--publication-check))
                  (setq org-glance-cache--publication-check
                        (lambda ()
                          (when prior (funcall prior))
                          (unless (equal (and configuration (org-glance-config-file:revision configuration))
                                         (org-glance-config-file:revision
                                          (org-glance-config-file:read (org-glance-graph:directory graph))))
                            (error "org-glance: configuration changed before publication")))))
                (when (or (not publish-if) (funcall publish-if result))
                  (org-glance-cache--check-cancel)
                  (org-glance-cache--publish-on-connection
                   db stage version :hook org-glance-cache--recovery-publication-hook
                   :keep-log-progress (and (not log-census) org-glance-cache--census-keeps-log-progress)
                   :log-census log-census
                   :verify-owner (apply-partially #'org-glance-session:require-current
                                                  (org-glance-graph:directory graph)))
                  (setq published t)
                  (unless (or log-census org-glance-cache--census-keeps-log-progress)
                    (org-glance-cache--reset-change-log-state graph))
                  (org-glance--with-demoted-errors "org-glance: optional Git proof: %S"
                    (org-glance-cache--persist-git-proof graph)))
                result)))
        (when db (sqlite-close db))
        (unless published
          (if (eq previous-proof missing)
              (remhash graph org-glance-cache--inventory-directory-proofs)
            (puthash graph previous-proof
                     org-glance-cache--inventory-directory-proofs)))
        (delete-directory stage-dir t)))))

(cl-defun org-glance-cache--clear-ordinary-projection (graph)
  "Clear GRAPH's compatibility rows while retaining family admission evidence."
  (org-glance-cache--with-write-transaction (db graph)
    (sqlite-execute db "DELETE FROM source")
    (sqlite-execute db "UPDATE headline_family SET verified=0")
    (sqlite-execute db "DELETE FROM inventory_directory")))

(defun org-glance-cache:upgrade (graph)
  "Migrate GRAPH's known cache schema through an atomic staged generation.
Preserve admitted evidence; reconstruct pre-configuration projections."
  (let* ((path (org-glance-cache:path graph))
         (version
          (when (file-exists-p path)
            (let ((db (sqlite-open path)))
              (unwind-protect
                  (org-glance-cache--require-supported-version db)
                (sqlite-close db))))))
    (cond
     ((or (null version) (< version org-glance-cache--first-configuration-version))
      (org-glance-cache:recover graph))
     ((< version org-glance-cache:version)
      (org-glance-cache--with-staged-generation
       graph (lambda () (org-glance-cache--with-db graph #'ignore)))))))

(cl-defun org-glance-cache:recover (graph)
  "Rebuild GRAPH into a separate generation and publish it atomically."
  (let ((org-glance-cache--recovery-publication-hook
         (let ((hook org-glance-cache--recovery-publication-hook))
           (lambda ()
             (when hook (funcall hook))
             (when org-glance-cache--recovery-phase-hook
               (funcall org-glance-cache--recovery-phase-hook
                        'before-publication))))))
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (cl-letf (((symbol-function 'org-glance-cache--inventory-proof-current-p)
                  (lambda (_graph) nil)))
         (let ((overrides (and org-glance-cache-classify-on-read
                               (org-glance-cache--with-db
                                graph #'org-glance-cache--heading-overrides-on-db))))
           (org-glance-cache--clear-ordinary-projection graph)
           (org-glance-cache--refresh-in-stage graph overrides))))))
  (when org-glance-cache--recovery-phase-hook
    (funcall org-glance-cache--recovery-phase-hook 'after-publication))
  (org-glance-graph--invalidate-cache graph))

(define-error 'org-glance-cache-rebuild-raced
  "Source state or requested cache epoch changed during rebuild")

(defvar org-glance-cache--batch-refresh nil
  "Graph whose batch coordinator owns generation retries and refreshes.")

(defconst org-glance-cache--publication-attempts 3
  "Maximum attempts to publish a stable cache generation.")

(defun org-glance-cache--batch-retries-p (graph condition)
  "Return non-nil if GRAPH's batch coordinator retries CONDITION."
  (and (eq graph org-glance-cache--batch-refresh)
       (or (eq condition 'org-glance-cache-generation-changed)
           (and (memq condition '(org-glance-cache-rebuild-raced
                                  org-glance-cache-bootstrap-raced))
                (org-glance-change-log:pilot-p (org-glance-graph:directory graph))))))

(defun org-glance-cache--applied-rebuild-epoch (graph)
  "Return GRAPH's last applied request from its private database."
  (let ((path (org-glance-cache:path graph)))
    (when (file-exists-p path)
      (let ((db (sqlite-open path)))
        (unwind-protect
            (org-glance-cache--read-rebuild-receipt db)
          (sqlite-close db))))))

(defun org-glance-cache--rebuild-state (graph)
  "Return GRAPH's requested and applied epochs, checking for a lost marker."
  (let ((requested (org-glance-graph--requested-cache-epoch graph))
        (applied (org-glance-cache--applied-rebuild-epoch graph)))
    (when (and applied (null requested))
      (error "Cache epoch missing for %s; restore the marker or run glance cache invalidate"
             (org-glance-graph:directory graph)))
    (cons requested applied)))

(defun org-glance-cache:apply-rebuild-request (graph)
  "Apply GRAPH's outstanding rebuild request and return non-nil on publication."
  (unless (or org-glance-cache--staging-path
              (memq graph org-glance-cache--rebuilds))
    (org-glance-cache--process-rebuild graph nil)))

(cl-defun org-glance-cache:rebuild (graph)
  "Rebuild GRAPH's private cache and return its number of searchable rows.
Retain admitted evidence and leave the prior generation intact on failure."
  (when org-glance-cache--staging-path
    (user-error "Cannot rebuild the cache inside a staged publication"))
  (org-glance-cache--process-rebuild graph t))

(defun org-glance-cache--process-rebuild (graph force)
  "Apply GRAPH's pending epoch, including a local rebuild when FORCE is set."
  (cl-loop for attempt from 1 to org-glance-cache--publication-attempts
           for (requested . applied) = (org-glance-cache--rebuild-state graph)
           do
           (unless (or force (not (equal requested applied)))
             (cl-return nil))
           (unless force (org-glance-job:report :trigger "epoch"))
           (message "org-glance: cache rebuild attempt %d/%d (requested %s, applied %s)"
                    attempt org-glance-cache--publication-attempts requested applied)
           (condition-case err
               (cl-return (org-glance-cache--rebuild-to-epoch graph requested applied))
             (error
              (message "org-glance: cache rebuild attempt %d/%d (requested %s, applied %s): %s"
                       attempt org-glance-cache--publication-attempts requested applied
                       (error-message-string err))
              (unless (and (< attempt org-glance-cache--publication-attempts)
                           (memq (car err) '(org-glance-cache-rebuild-raced
                                             org-glance-cache-generation-changed))
                           (not (org-glance-cache--batch-retries-p graph (car err))))
                (signal (car err) (cdr err)))))))

(defun org-glance-cache--rebuild-to-epoch (graph requested applied)
  "Rebuild GRAPH from source and stage REQUESTED over prior receipt APPLIED."
  (org-glance-graph--require-current graph)
  (let ((org-glance-cache--rebuilds (cons graph org-glance-cache--rebuilds)))
    (org-glance-graph--check-storage graph)
    (org-glance-cache--migrate graph)
    (org-glance-config:refresh graph)
    (org-glance-graph--with-source-context
      (let ((org-glance-version--observations (make-hash-table :test #'equal))
            (org-glance-version--exhaustive-revalidation t)
            (org-glance-version--payloads (make-hash-table :test #'equal))
            (org-glance-graph--parsed-blobs (make-hash-table :test #'equal))
            (wal (org-glance-graph--store-snapshot graph))
            (pilot (org-glance-change-log:pilot-p (org-glance-graph:directory graph))))
        (prog1
            (org-glance-cache--with-staged-generation
             graph
             (lambda ()
               (org-glance-cache--with-db
                graph (lambda (db)
                        (unless (equal applied (org-glance-cache--read-rebuild-receipt db))
                          (signal 'org-glance-cache-generation-changed nil))))
               (org-glance-cache--reconcile-in-stage graph t :include-legacy t)
               (when pilot
                 (org-glance-cache--seed-log-segments
                  graph (org-glance-change-log:capture (org-glance-graph:directory graph))))
               (let ((prior org-glance-cache--publication-check))
                 (setq org-glance-cache--publication-check
                       (lambda ()
                         (unless (and (equal wal (org-glance-graph--store-snapshot graph))
                                      (cl-loop for observation being the hash-values of org-glance-version--observations
                                               always (org-glance-version--observation-current-p observation t))
                                      (cl-loop for path being the hash-keys of org-glance-version--payloads
                                               using (hash-values payload)
                                               always (equal (org-glance-version--payload-attributes payload)
                                                             (org-glance-version--payload-attributes-at path))))
                           (signal 'org-glance-cache-rebuild-raced nil))
                         (when prior (funcall prior))
                         (unless (equal requested (org-glance-graph--requested-cache-epoch graph))
                           (signal 'org-glance-cache-rebuild-raced '("requested epoch changed"))))))
               (org-glance-cache--with-db
                graph (lambda (db)
                        (when requested
                          (sqlite-execute db (format org-glance-cache--receipt-schema ""))
                          (sqlite-execute db "INSERT OR REPLACE INTO cache_rebuild_receipt VALUES(1,?)"
                                          (vector requested)))
                        (length (org-glance-cache--compute-projection db)))))
             :fresh t :log-census 'rebuild)
          (remhash graph org-glance-cache--change-log-settled)
          (org-glance-cache:close-readers graph)
          (org-glance-graph--invalidate-cache graph))))))

(defun org-glance-cache--family-rows-by-id (rows)
  "Index family ROWS by the logical ID in their first column."
  (let ((by-id (make-hash-table :test #'equal)))
    (dolist (row rows) (puthash (car row) row by-id))
    by-id))

(defconst org-glance-cache--census-rows-sql
  "SELECT family.logical_id,reconciled_epoch,verified,state,
          (SELECT path FROM headline_payload_observation
           WHERE logical_id=family.logical_id LIMIT 1)
   FROM headline_family AS family")

(cl-defun org-glance-cache--inventory-current-p (row events &optional proof)
  "Return non-nil when verified ROW matches observed EVENTS."
  (and row (= 1 (or (nth 2 row) 0))
       (equal (or proof (org-glance-cache--inventory-proof events)) (nth 1 row))))

(defun org-glance-cache--census-row-current-p (graph row events)
  "Return non-nil when ROW matches EVENTS and the physical location in GRAPH."
  (let* ((census (org-glance-graph--paths-for-graph graph org-glance-graph--family-census))
         (location (and row census (gethash (car row) census))))
    (if (org-glance-graph--split-location-p location)
        (org-glance-cache--inventory-current-p
         row events (org-glance-cache--observation-inventory-proof
                     (org-glance-cache--observe-split-family location (car row))))
      (and (org-glance-cache--inventory-current-p row events)
           (let ((path (nth 4 row)))
             (or (null path)
                 (equal (org-glance-version:family-directory path) location)))))))

(cl-defun org-glance-cache--checkpoint-relative-path (graph path)
  "Return portable PATH relative to GRAPH, refusing unsafe source files."
  (let ((root (file-name-as-directory (org-glance-graph:directory graph)))
        (absolute (expand-file-name path)))
    (unless (and (f-file? absolute)
                 (not (file-symlink-p absolute))
                 (file-in-directory-p absolute root))
      (error "org-glance: checkpoint authority path is unsafe: %s" path))
    (file-relative-name absolute root)))

(defun org-glance-cache--check-verified-families (db)
  "Refuse a checkpoint when DB has unverified headline families."
  (when (sqlite-select
         db "SELECT logical_id FROM headline_family WHERE verified!=1 LIMIT 1")
    (error "org-glance: checkpoint requires every family to be verified")))

(defconst org-glance-cache:checkpoint-inventory-required-message
  "org-glance: checkpoint requires a current source inventory")

(cl-defun org-glance-cache:checkpoint-source-paths (graph)
  "Return GRAPH's exact verified authority paths for checkpoint admission.
Paths are sorted, distinct, relative to GRAPH, and exclude local cache state."
  (unless (org-glance-cache--inventory-proof-current-p graph)
    (error "%s" org-glance-cache:checkpoint-inventory-required-message))
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (org-glance-cache--check-verified-families db)
     (let* ((split-indexes (make-hash-table :test #'equal))
            (paths
            (append
             (list (org-glance-graph--manifest-path graph))
             (let ((schema (expand-file-name "SCHEMA" (org-glance-graph:meta-path graph))))
               (when (file-regular-p schema) (list schema)))
             (org-glance-graph--live-segments graph)
             (when-let* ((configuration (org-glance-config-file:portable-path
                                         (org-glance-graph:directory graph))))
               (list configuration))
             (mapcar #'car (sqlite-select db "SELECT path FROM source"))
             (mapcar #'car
                     (sqlite-select
                      db
                      "SELECT path FROM headline_payload_observation WHERE payload_state!='missing'"))
             (mapcar
              (lambda (row)
                (f-join
                 (org-glance-graph--event-directory
                  graph (car row) (cadr row) :split-indexes split-indexes)
                 "meta.json"))
              (sqlite-select
               db "SELECT logical_id,event_id FROM headline_event"))))
           (local (file-name-as-directory
                   (org-glance-graph:local-data-path graph))))
       (sort
        (delete-dups
         (mapcar
          (lambda (path)
            (org-glance-cache--checkpoint-relative-path graph path))
          (cl-remove-if
           (lambda (path)
             (string-prefix-p local (file-name-as-directory
                                     (expand-file-name path))))
           paths)))
        #'string<)))))

(cl-defun org-glance-cache--elapsed (started)
  "Format seconds elapsed since STARTED."
  (format "%.1fs" (- (float-time) started)))

(defconst org-glance-cache--progress-format
  "org-glance: cache rebuild: %s (%d/%d %s, %s)")

(defconst org-glance-cache--complete-format
  "org-glance: cache rebuild complete (%d/%d families rebuilt, %s)")

(cl-defun org-glance-cache--progress-message
    (&key phase completed total unit elapsed)
  "Describe progress for PHASE with COMPLETED of TOTAL UNIT and ELAPSED time."
  (format org-glance-cache--progress-format phase completed total unit elapsed))

(cl-defun org-glance-cache--complete-message (&key rebuilt total elapsed)
  "Describe completion with REBUILT of TOTAL families and ELAPSED time."
  (format org-glance-cache--complete-format rebuilt total elapsed))

(cl-defun org-glance-cache--report-progress
    (started phase completed total &optional (unit "families") family event)
  "Report cache rebuild PHASE and counts since STARTED.
COMPLETED and TOTAL count UNIT values, optionally for FAMILY and EVENT."
  (org-glance-cache--check-cancel)
  (org-glance-job:report :phase phase :completed completed :total total :unit unit
                         :family family :event event)
  (message "%s" (org-glance-cache--progress-message
                 :phase (if family (format "%s %s" phase family) phase)
                 :completed completed :total total :unit unit
                 :elapsed (org-glance-cache--elapsed started))))

(cl-defun org-glance-cache--report-complete (started rebuilt total)
  "Report REBUILT of TOTAL families completed since STARTED."
  (message "%s" (org-glance-cache--complete-message
                 :rebuilt rebuilt :total total
                 :elapsed (org-glance-cache--elapsed started))))

(cl-defun org-glance-cache--progress-point-p (completed total)
  "Report whether COMPLETED merits an update for TOTAL, nil when unknown."
  (when (and org-glance-cache--cancel-checked-at
             (>= (- (float-time) org-glance-cache--cancel-checked-at)
                 org-glance-cache--cancel-poll-seconds))
    (org-glance-cache--check-cancel)
    (setq org-glance-cache--cancel-checked-at (float-time)))
  (or (and total (= completed total))
      (= completed 0)
      (and (> org-glance-cache-progress-step 0)
           (= 0 (% completed org-glance-cache-progress-step)))))

(defun org-glance-cache--family-progress (phase id completed total &optional event)
  "Report PHASE for ID after COMPLETED of TOTAL events, naming EVENT if known."
  (when (and (org-glance-cache--progress-point-p completed total)
             (> org-glance-cache-progress-step 0)
             (> total org-glance-cache-progress-step))
    (org-glance-cache--report-progress org-glance-cache--family-progress-started
                                       phase completed total "events" id event)
    (org-glance-cache--check-cancel)))

(cl-defun org-glance-cache--after-append (graph specs)
  "Apply GRAPH's appended SPECS to the private cache."
  (org-glance-graph--with-source-context
    (let* ((headlines (org-glance-cache--headlines graph))
           (touched (mapcar (lambda (spec)
                              (if (org-glance-headline-metadata? spec)
                                  (org-glance-headline-metadata:id spec)
                                (plist-get spec :id)))
                            specs))
           (families (mapcar (apply-partially #'org-glance-cache--prepare-family graph)
                             (delete-dups (copy-sequence touched))))
           (prepared (make-hash-table :test #'equal))
           (touched-ids (make-hash-table :test #'equal)))
      (dolist (id touched) (puthash id t touched-ids))
      (dolist (metadata headlines)
        (let ((id (org-glance-headline-metadata:id metadata)))
          (when (gethash id touched-ids)
            (puthash id (org-glance-cache--prepare-headline graph metadata) prepared))))
      (org-glance-cache--with-write-transaction (db graph)
        (org-glance-cache--project-compatibility-changes
         db touched headlines prepared)
        (dolist (family families)
          (org-glance-cache--apply-family db family))))))

(defun org-glance-cache--project-compatibility-changes
    (db ids headlines prepared)
  "Project compatibility IDS and affected edges into DB.
HEADLINES is the observed live WAL snapshot.  PREPARED maps each live changed
ID to statements, possibly nil.  Delete an ID absent from PREPARED."
  (let ((changed-ids (make-hash-table :test #'equal)))
    (dolist (id (delete-dups (copy-sequence ids)))
      (puthash id t changed-ids)
      (let ((statements (gethash id prepared :absent)))
        (if (eq statements :absent)
            (org-glance-cache--delete db id)
          (org-glance-cache--apply-statements db statements))))
    (dolist (metadata headlines)
      (when (or (gethash (org-glance-headline-metadata:id metadata) changed-ids)
                (cl-some (lambda (target) (gethash target changed-ids))
                         (org-glance-headline-metadata:relation-targets metadata)))
        (org-glance-cache--project-edges db metadata)))))

(defvar org-glance-cache--context-receipts nil
  "Query-local metadata identities paired with source TODO declarations.")

(defun org-glance-cache--source-heading-facts (record headline)
  "Return HEADLINE's parsed facts when RECORD supplies different heading fields."
  (let ((state (org-glance-headline:state headline))
        (title (org-glance-headline:title headline))
        (priority (org-glance-headline:priority headline))
        (commented (org-glance-headline:commented? headline)))
    (unless (and (equal state (plist-get record :state))
                 (equal title (plist-get record :title))
                 (eql priority (plist-get record :priority))
                 (eq commented (eq t (plist-get record :commented))))
      (vector state title (or priority :null) (if commented t :false)))))

(defun org-glance-cache--heading-overrides-on-db (db)
  "Index DB's recorded heading overrides by exact row ID and payload digest."
  (when org-glance-cache-classify-on-read
    (let ((overrides (make-hash-table :test #'equal)))
      (dolist (row (sqlite-select
                    db "SELECT id,digest,record FROM org_headline
WHERE CASE WHEN json_valid(record) THEN json_array_length(record,'$._orgHeading') > 4 END")
                   overrides)
        (puthash (cons (car row) (cadr row)) (nth 2 row) overrides)))))

(defun org-glance-cache--retained-heading-override (payload id headline)
  "Return ID's override from PAYLOAD when its receipt matches HEADLINE."
  (when-let* ((record (and payload (json-parse-string payload :object-type 'plist)))
              ((equal id (plist-get record :id)))
              (receipt (plist-get record :_orgHeading))
              (facts (vector (org-glance-headline:state headline)
                             (org-glance-headline:title headline)
                             (or (org-glance-headline:priority headline) :null)
                             (if (org-glance-headline:commented? headline) t :false))))
    (when (and (vectorp receipt) (> (length receipt) 4)
               (equal facts (aref receipt 4)))
      record)))

(defun org-glance-cache--context-record (record source &optional headline attest)
  "Encode RECORD with declarations from SOURCE and an optional HEADLINE receipt.
ATTEST records a verified writer's override of HEADLINE's parsed facts."
  (let ((declarations (org-glance-tag-config:todo-declarations source)))
    (setq record (plist-put record :_orgTodo (vconcat (mapcar #'vconcat declarations))))
    (when org-glance-cache-classify-on-read
      (let* ((contents (and headline (org-glance-headline:contents headline)))
             (heading (and contents (substring contents 0 (string-match "\r?\n" contents))))
             (receipt (when heading
                        (vector heading
                                (or (org-glance-headline:-title-override headline) :null)
                                (vconcat (mapcar #'symbol-name
                                                 (org-glance-headline--content-tags heading)))
                                (if (string-search "<<<" source) t :false))))
             (parsed (and attest receipt
                          (org-glance-cache--source-heading-facts record headline))))
        (setq record (plist-put record :_orgHeading
                                (if parsed (vconcat receipt (vector parsed))
                                  (or receipt :null))))))
    (json-serialize record)))

(defun org-glance-cache--record-declarations (record)
  "Return RECORD's source declaration spans, or :missing when unusable."
  (let ((declarations (plist-get record :_orgTodo)))
    (if (and (vectorp declarations)
             (cl-every (lambda (entry)
                         (and (vectorp entry) (= (length entry) 3)
                              (natnump (aref entry 0)) (natnump (aref entry 1))
                              (<= (aref entry 0) (aref entry 1))
                              (stringp (aref entry 2))))
                       declarations))
        (mapcar (lambda (entry) (append entry nil)) declarations)
      :missing)))

(cl-defstruct (org-glance-cache--receipt-entry
               (:constructor org-glance-cache--make-receipt-entry))
  base heading scope source-state alternate)

(defun org-glance-cache--admit-classification (graph db reader configuration-independent)
  "Admit READER's records from DB for GRAPH's pinned generation.
CONFIGURATION-INDEPENDENT bypasses dependency validation."
  (let ((version (caar (sqlite-select db "PRAGMA data_version"))))
    (unless (eql version (org-glance-cache--reader-classification-version reader))
      (setf (org-glance-cache--reader-classification-version reader) version
            (org-glance-cache--reader-classification-proof reader) nil
            (org-glance-cache--reader-classification-entries reader) (make-hash-table :test #'equal)
            (org-glance-cache--reader-classification-frames reader) (make-hash-table :test #'equal))))
  (unless configuration-independent
    (unless (org-glance-cache--reader-classification-proof reader)
      (pcase-let* ((`(,format ,fingerprint)
                    (car (sqlite-select db "SELECT format,fingerprint FROM configuration_dependency WHERE singleton=1")))
                   (case-fold-search nil))
        (setf (org-glance-cache--reader-classification-proof reader)
              (if (and (eql format org-glance-cache--configuration-format)
                       (stringp fingerprint)
                       (or (string-empty-p fingerprint)
                           (string-match-p "\\`[0-9a-f]\\{64\\}\\'" fingerprint)))
                  fingerprint
                :invalid))))
    (let ((dependency (org-glance-cache--reader-classification-proof reader)))
      (when (or (eq dependency :invalid)
                (and (equal dependency "") (org-glance-config:cache-key graph)))
        (setq org-glance-cache--reader-configuration-stale t)))))

(defvar org-glance-cache--todo-heading-boundary nil
  "The TODO delimiter recognized by the loaded Org headline parser.")

(defun org-glance-cache--todo-heading-boundary ()
  "Return the locally supported TODO delimiter for heading receipts."
  (or org-glance-cache--todo-heading-boundary
      (setq org-glance-cache--todo-heading-boundary
            (with-temp-buffer
              (insert "* PROBE\n")
              (goto-char (point-min))
              (let ((org-element-use-cache nil)
                    (org-todo-regexp "\\(PROBE\\)"))
                (if (equal "PROBE" (org-element-property
                                    :todo-keyword (org-element-headline-parser nil t)))
                    "\\(?: \\|\\'\\)"
                  " "))))))

(defun org-glance-cache--classification-regexps (scope)
  "Return Org's TODO regexp and its heading match for SCOPE."
  (or (gethash scope org-glance-cache--classification-contexts)
      (progn
        (when (>= (hash-table-count org-glance-cache--classification-contexts)
                  org-glance-cache--classification-context-limit)
          (clrhash org-glance-cache--classification-contexts))
        (let* ((declarations (cdr scope))
               (file (org-glance-tag-config:declaration-keywords declarations))
               (org-glance-config--pending-context nil)
               (org-todo-keywords
                (org-glance-config:native-keywords org-glance-cache--classification-settings
                                                  file (car scope) declarations))
               (regexp (if org-todo-setup-filter-hook
                           (with-temp-buffer (org-glance--org-mode) org-todo-regexp)
                         (regexp-opt
                          (org-remove-keyword-keys
                           (remove "|" (apply #'append (mapcar #'cdr org-todo-keywords)))) t))))
          (puthash scope (cons regexp (and regexp (concat "\\`\\*+[ \t]*" regexp
                                                        (org-glance-cache--todo-heading-boundary))))
                   org-glance-cache--classification-contexts)))))

(defun org-glance-cache--usable-heading-receipt-p (heading)
  "Return non-nil if HEADING has the source receipt's validated shape."
  (and (vectorp heading) (memq (length heading) '(4 5))
       (stringp (aref heading 0))
       (string-match-p "\\`\\*+\\(?:[ \t]\\|\\'\\)" (aref heading 0))
       (not (string-search "\n" (aref heading 0)))
       (or (stringp (aref heading 1)) (eq :null (aref heading 1)))
       (vectorp (aref heading 2)) (cl-every #'stringp (aref heading 2))
       (memq (aref heading 3) '(t :false))
       (or (= (length heading) 4)
           (let ((facts (aref heading 4)))
             (and (vectorp facts) (= (length facts) 4)
                  (stringp (aref facts 0)) (stringp (aref facts 1))
                  (or (integerp (aref facts 2)) (eq :null (aref facts 2)))
                  (memq (aref facts 3) '(t :false)))))))

(defun org-glance-cache--classification-base (payload)
  "Return PAYLOAD's metadata and source receipt from the leased generation."
  (let* ((reader org-glance-cache--current-reader)
         (entries (org-glance-cache--reader-classification-entries reader))
         (held (gethash payload entries :missing)))
    (if (not (eq held :missing)) held
      (let ((entry
             (ignore-errors
               (let* ((record (json-parse-string payload :object-type 'plist))
                      (base (org-glance-headline-metadata:deserialize record))
                      (declarations (org-glance-cache--record-declarations record))
                      (heading (and (listp declarations) (plist-get record :_orgHeading)))
                      (usable (org-glance-cache--usable-heading-receipt-p heading))
                      (source (and usable (= (length heading) 5) (aref heading 4))))
                 (org-glance-cache--make-receipt-entry
                  :base base
                  :heading (cond (usable heading)
                                 ((and (eq heading :null)
                                       (org-glance-headline-metadata:recovery base)
                                       (null (org-glance-headline-metadata:hash base)))
                                  :null))
                  :scope (cons (and usable (aref heading 2)) declarations)
                  :source-state (or (if source (aref source 0)
                                     (org-glance-headline-metadata:state base)) ""))))))
        (when (< (hash-table-count entries) org-glance-cache--classification-entry-limit)
          (puthash payload entry entries))
        entry))))

(defun org-glance-cache--recognized-heading-state (text regexp)
  "Recognize TEXT's first TODO keyword with the anchored REGEXP."
  (let (case-fold-search)
    (save-match-data
      (if (and regexp (string-match regexp text))
          (match-string 1 text)
        ""))))

(defvar org-glance-cache--classification-buffer nil
  "Scratch heading buffer owned by the current classified frame.")

(defun org-glance-cache--heading-tags (element)
  "Return ELEMENT's normalized collection tags, omitting the archive marker."
  (delete-dups
   (delete (org-glance--downcased-string org-archive-tag)
           (mapcar #'org-glance--downcased-string (org-element-property :tags element)))))

(defun org-glance-cache--reparse-heading (base heading regexp source-state)
  "Return BASE with HEADING's facts under Org's TODO REGEXP.
SOURCE-STATE identifies the old parse for detecting writer tag overrides."
  (let* ((shared org-glance-cache--classification-buffer)
         (buffer (if (bufferp shared) shared (generate-new-buffer " *org-glance heading*" t))))
    (when shared (setq org-glance-cache--classification-buffer buffer))
    (unwind-protect
        (let ((org-glance-cache--classification-buffer nil))
          (with-current-buffer buffer
            (erase-buffer)
            (insert (aref heading 0) "\n")
            (goto-char (point-min))
            (let* ((org-element-use-cache nil)
                   (org-todo-regexp regexp)
                   (org-priority-regexp org-glance-headline--priority-regexp)
                   (element (org-element-headline-parser nil t))
                   (state (or (org-element-property :todo-keyword element) ""))
                   (title (or (unless (eq (aref heading 1) :null) (aref heading 1))
                              (org-element-property :raw-value element) ""))
                   (priority (org-element-property :priority element))
                   (commented (and (org-element-property :commentedp element) t))
                   (tags (org-glance-cache--heading-tags element))
                   (archived (and (org-element-property :archivedp element) t))
                   (held-tags (org-glance-headline-metadata:tags base))
                   (held-archived (org-glance-headline-metadata:archived? base)))
              (unless (and (equal tags held-tags) (eq archived held-archived))
                (let* ((org-todo-regexp (unless (string-empty-p source-state)
                                         (regexp-opt (list source-state) t)))
                       (old (org-element-headline-parser nil t)))
                  (unless (equal held-tags (org-glance-cache--heading-tags old))
                    (setq tags held-tags))
                  (unless (eq held-archived (and (org-element-property :archivedp old) t))
                    (setq archived held-archived))))
              (if (and (> (length heading) 4)
                       (equal tags held-tags) (eq archived held-archived)
                       (equal (aref heading 4) (vector state title (or priority :null)
                                                      (if commented t :false))))
                  base
                (org-glance-headline-metadata--copy-heading
                 base :state state :title title :tags tags :priority priority
                 :archived archived :commented commented)))))
      (unless shared (kill-buffer buffer)))))

(defun org-glance-cache--classify-entry (entry)
  "Return ENTRY's immutable metadata in the current settings lease."
  (let* ((base (org-glance-cache--receipt-entry-base entry))
         (heading (org-glance-cache--receipt-entry-heading entry))
         (metadata
          (cond
           (org-glance-cache--classification-bases
            (puthash base entry org-glance-cache--classification-bases)
            base)
           ((eq :false (and (vectorp heading) (> (length heading) 3) (aref heading 3)))
            (let* ((regexps (org-glance-cache--classification-regexps
                             (org-glance-cache--receipt-entry-scope entry)))
                   (state (org-glance-cache--recognized-heading-state (aref heading 0) (cdr regexps)))
                   (source-state (org-glance-cache--receipt-entry-source-state entry))
                   (alternate (org-glance-cache--receipt-entry-alternate entry)))
              (cond
               ((equal state source-state) base)
               ((equal state (car alternate)) (cdr alternate))
               (t (let ((projected (org-glance-cache--reparse-heading base heading (car regexps) source-state)))
                    (setf (org-glance-cache--receipt-entry-alternate entry) (cons state projected))
                    projected)))))
           (t
            ;; Radio targets and older rows require the committed generation.
            (unless (eq heading :null) (setq org-glance-cache--generation-dependent-read t))
            base))))
    (when (and org-glance-cache--context-receipts (not org-glance-cache--classification-bases))
      (puthash metadata (cdr (org-glance-cache--receipt-entry-scope entry))
               org-glance-cache--context-receipts))
    metadata))

(cl-defun org-glance-cache--decode-metadata (payload)
  "Decode metadata PAYLOAD once per committed read; return nil when malformed."
  (let ((cached (if org-glance-cache--decoded-records
                    (gethash payload org-glance-cache--decoded-records :missing)
                  :missing)))
    (if (not (eq cached :missing)) cached
      (let ((metadata
             (ignore-errors
               (if org-glance-cache--classification-settings
                   (when-let* ((entry (org-glance-cache--classification-base payload)))
                     (org-glance-cache--classify-entry entry))
                 (let* ((record (json-parse-string payload :object-type 'plist))
                        (metadata (org-glance-headline-metadata:deserialize record)))
                   (when org-glance-cache--context-receipts
                     (puthash metadata (org-glance-cache--record-declarations record)
                              org-glance-cache--context-receipts))
                   metadata)))))
        (when org-glance-cache--decoded-records
          (puthash payload metadata org-glance-cache--decoded-records))
        metadata))))

(defun org-glance-cache--decode-ordinary-metadata (id payload)
  "Decode PAYLOAD, requiring its logical ID to match ID in classified reads."
  (when-let* ((metadata (org-glance-cache--decode-metadata payload)))
    (when (or (null org-glance-cache--classification-settings)
              (and (stringp id) (equal id (org-glance-headline-metadata:id metadata))))
      metadata)))

(cl-defun org-glance-cache--family-metadata (db id &optional preserve-heading)
  "Return ID's current family metadata from DB.
PRESERVE-HEADING reuses an ordinary row for the same immutable bytes."
  (when-let* ((row (car (sqlite-select
                         db
                         (if preserve-heading
                             (concat "SELECT "
                                     (if org-glance-cache-classify-on-read
                                         org-glance-cache--classified-logical-projection
                                       "coalesce(org_headline.record,record_payload)")
                                     " FROM headline_projection LEFT " org-glance-cache--exact-shadow-join
                                     (when org-glance-cache-classify-on-read
                                       org-glance-cache--classified-shadow-integrity)
                                     " WHERE logical_id=? AND role='current' ORDER BY event_id LIMIT 1")
                           "SELECT record_payload FROM headline_projection WHERE logical_id=? AND role='current' ORDER BY event_id LIMIT 1")
                         (vector id)))))
    (org-glance-cache--decode-metadata (car row))))

(cl-defun org-glance-cache--family-inbound-headlines (db ids)
  "Return current family metadata whose relations target IDS."
  (when ids
    (delq nil
          (mapcar
           (lambda (row) (org-glance-cache--decode-metadata (car row)))
           (sqlite-select
            db
            "SELECT record_payload FROM headline_projection WHERE role='current' AND EXISTS (SELECT 1 FROM json_each(headline_projection.record_payload,'$.relations') WHERE json_extract(json_each.value,'$[0]') IN (SELECT value FROM json_each(?)))"
            (vector (json-serialize (vconcat ids))))))))

(defun org-glance-cache--last-metadata-per-id (metadata)
  "Consume METADATA, retaining the last entry per logical ID in input order."
  (let ((seen (make-hash-table :test #'equal)) retained)
    (dolist (entry (nreverse metadata))
      (let ((id (org-glance-headline-metadata:id entry)))
        (unless (gethash id seen)
          (puthash id t seen)
          (push entry retained))))
    retained))

(cl-defun org-glance-cache--project-family-compatibility-changes
    (db graph ids &optional preserve-heading overrides)
  "Project changed immutable-family IDS and affected edges into DB.
PRESERVE-HEADING keeps same-version compatibility rows with proven OVERRIDES."
  (org-glance-job:report :phase "Preparing compatibility rows")
  (let* ((changed (delete-dups (copy-sequence ids)))
         (metadata (delq nil (mapcar
                              (lambda (id)
                                (org-glance-cache--family-metadata db id preserve-heading))
                              changed)))
         (by-id (make-hash-table :test #'equal)))
    (dolist (entry metadata)
      (let ((id (org-glance-headline-metadata:id entry)))
        (unless (gethash id by-id) (puthash id entry by-id))))
    (dolist (id changed)
      (if-let* ((current (gethash id by-id)))
          (org-glance-cache--project db graph current :overrides overrides)
        (org-glance-cache--delete db id)))
    (org-glance-job:report :phase "Scanning inbound relations")
    (when org-glance-job--reporter (org-glance-cache--check-cancel))
    (let* ((sources (org-glance-cache--last-metadata-per-id
                     (nconc metadata (org-glance-cache--family-inbound-headlines db changed))))
           (total (and org-glance-job--reporter (length sources))))
      (org-glance-job:report :phase "Projecting relations" :total total
                             :completed 0 :unit "headlines")
      (cl-loop for current in sources for done from 1
               do (org-glance-cache--project-edges db current)
               when (and total (org-glance-cache--progress-point-p done total))
               do (org-glance-job:report :phase "Projecting relations"
                                          :completed done :total total
                                          :unit "headlines"
                                          :family (org-glance-headline-metadata:id current))))))

(defconst org-glance-cache--proof-current-format
  "org-glance: cache proof current (0 families rebuilt, %s)")

(cl-defun org-glance-cache:refresh (graph)
  "Reconcile GRAPH's live headlines through a staged generation."
  (org-glance-graph--require-current graph)
  (cond
   (org-glance-cache--staging-path
    (org-glance-cache--refresh-in-stage graph))
   ((org-glance-cache:apply-rebuild-request graph))
   ((org-glance-cache--inventory-proof-current-p graph)
    (message org-glance-cache--proof-current-format "0.0s"))
   (t (org-glance-cache--with-staged-generation
       graph (lambda () (org-glance-cache--refresh-in-stage graph))))))

(cl-defun org-glance-cache--refresh-in-stage (graph &optional overrides)
  "Reconcile GRAPH's live headlines, retaining proven OVERRIDES."
  (org-glance-graph--with-source-context
    (let ((started (float-time)))
      (if (org-glance-cache--inventory-proof-current-p graph)
          (message org-glance-cache--proof-current-format
                   (org-glance-cache--elapsed started))
        (message "org-glance: cache rebuild: census (0/? families, %s)"
                 (org-glance-cache--elapsed started))
        (org-glance-cache--record-complete-inventory
         graph
         (lambda ()
           (let* ((headlines (org-glance-cache--headlines graph))
                  (families
                   (delete-dups
                    (append (mapcar #'org-glance-headline-metadata:id headlines)
                            (org-glance-cache--family-ids graph))))
                  (total (length families))
                  (headline-total (length headlines))
                  observed
                  (projected 0)
                  (rebuilt 0))
             (org-glance-cache--report-progress started "census" 0 total)
             (cl-loop for id in families
                      for completed from 1
                      do (push
                          (cons id (org-glance-cache--headline-inventory graph id))
                          observed)
                      when (org-glance-cache--progress-point-p completed total)
                      do (org-glance-cache--report-progress
                          started "census" completed total))
             (unless families
               (org-glance-cache--report-progress started "census" 0 0))
             (setq observed (nreverse observed))
             (org-glance-cache--with-db
              graph
              (lambda (db)
                (let* ((configuration (org-glance-cache--configuration-state-on-db graph db))
                       (overrides (or overrides (org-glance-cache--heading-overrides-on-db db)))
                       (changed
                        (if (not (eq configuration 'current)) observed
                          (let ((held (org-glance-cache--family-rows-by-id
                                       (sqlite-select
                                        db org-glance-cache--census-rows-sql))))
                            (cl-remove-if
                             (lambda (family)
                               (org-glance-cache--census-row-current-p
                                graph (gethash (car family) held) (cdr family)))
                             observed))))
                       (changed-total (length changed)))
                  (org-glance-cache--report-progress
                   started "families" 0 changed-total)
                  (org-glance-cache--transaction
                   db
                   (lambda ()
                     (let ((live (make-hash-table :test #'equal)))
                       (dolist (metadata headlines)
                         (puthash (org-glance-headline-metadata:id metadata) t live))
                       (dolist (row (sqlite-select db "SELECT headline.org_id,org_headline.path FROM org_headline JOIN headline USING(id)"))
                         (unless (gethash (car row) live)
                           (sqlite-execute db "DELETE FROM source WHERE path=?"
                                           (vector (cadr row))))))
                     (dolist (family changed)
                       (when (org-glance-cache--project-family
                              db graph (car family) (cdr family))
                         (cl-incf projected))
                       (cl-incf rebuilt)
                       (when (org-glance-cache--progress-point-p
                              rebuilt changed-total)
                         (org-glance-cache--report-progress
                          started "families" rebuilt changed-total)))
                     (org-glance-cache--report-family-results projected (- rebuilt projected))
                     (org-glance-cache--report-progress
                      started "headlines" 0 headline-total "headlines")
                     (cl-loop for cell on headlines
                              for metadata = (car cell)
                              for completed from 1
                              do
                              (let* ((id (org-glance-headline-metadata:id metadata))
                                     (hash (org-glance-headline-metadata:hash metadata))
                                     (row (car (sqlite-select
                                                db
                                                "SELECT state,CASE WHEN ? IS NOT NULL THEN (
SELECT record_payload FROM headline_projection
WHERE logical_id=headline_family.logical_id AND event_id=current_version_id
AND role='current' AND CASE WHEN json_valid(record_payload)
THEN json_extract(record_payload,'$.hash')<>? END) END
FROM headline_family WHERE logical_id=?"
                                                (vector hash hash id))))
                                     (state (car row)))
                                (when-let* ((payload (cadr row))
                                            (current (org-glance-cache--decode-metadata payload)))
                                  (setcar cell current))
                                (when (or (null state)
                                          (member state '("live" "damaged")))
                                  (org-glance-cache--project
                                   db graph (car cell) :repair-heading (not (eq configuration 'current))
                                   :overrides overrides)))
                              when (org-glance-cache--progress-point-p
                                    completed headline-total)
                              do (org-glance-cache--report-progress
                                  started "headlines" completed
                                  headline-total "headlines"))
                     (org-glance-cache--report-progress
                      started "relations" 0 headline-total "headlines")
                     (cl-loop for metadata in headlines
                              for completed from 1
                              do (org-glance-cache--project-edges db metadata)
                              when (org-glance-cache--progress-point-p
                                    completed headline-total)
                              do (org-glance-cache--report-progress
                                  started "relations" completed
                                  headline-total "headlines"))
                     (sqlite-execute
                      db
                      "DELETE FROM source WHERE NOT EXISTS (SELECT 1 FROM headline WHERE headline.path=source.path)"))))))
             (org-glance-cache--report-complete started rebuilt total))))))))

(cl-defun org-glance-cache--counted (phase items function &key counter family)
  "Return a wrapper reporting PHASE as FUNCTION processes ITEMS.
Store the absolute work count in COUNTER and identify the current FAMILY."
  (let ((total (length items)) (done 0) (started (float-time)))
    (cl-labels ((run (item)
                  (if (and family org-glance-job--reporter)
                      (condition-case err
                          (funcall function item)
                        (error
                         (unless (memq (car err) '(org-glance-session-displaced
                                                   org-glance-cache-generation-changed))
                           (ignore-errors
                             (org-glance-job:report :failed-family (funcall family item))))
                         (signal (car err) (cdr err))))
                    (funcall function item)))
                (report (item)
                  (org-glance-cache--check-cancel)
                  (org-glance-job:report :phase phase :completed done :total total :unit "families"
                                         :family (and item family (funcall family item))
                                         :counters (and counter (list counter done)))
                  (message "org-glance: cache reconcile: %s (%d/%d families, %s)"
                           phase done total (org-glance-cache--elapsed started))))
      (report nil)
      (lambda (item)
        (prog1 (run item)
          (when (org-glance-cache--progress-point-p (cl-incf done) total)
            (report item)))))))

(defun org-glance-cache--relay-family-absent-p (graph id)
  "Return non-nil if ID has no storage location in either GRAPH root."
  (cl-every (lambda (root)
              (and (not (file-attributes (org-glance-graph--family-path root id)))
                   (not (org-glance-graph--authority-family root id t))))
            (org-glance-graph:data-paths graph)))

(defun org-glance-cache--report-family-results (projected unresolved)
  "Record PROJECTED families and UNRESOLVED families from a projection pass."
  (when org-glance-job--reporter
    (let ((counts (list :projected projected :unresolved unresolved)))
      (when org-glance-cache--worker-family-counts
        (cl-loop for (key value) on counts by #'cddr
                 do (cl-incf (plist-get org-glance-cache--worker-family-counts key) value))
        (setq counts org-glance-cache--worker-family-counts))
      (org-glance-job:report :counters counts))))

(cl-defun org-glance-cache:reconcile-families (graph ids &key relay)
  "Reconcile immutable family IDS into GRAPH's private projection.
With RELAY, return applied family dispositions and require a complete fold."
  (org-glance-graph--require-current graph)
  (org-glance-graph--with-source-context
    (let* ((unique (delete-dups (copy-sequence ids)))
           (families (mapcar (org-glance-cache--counted
                              "preparation" unique
                              (lambda (id)
                                (if relay
                                    (org-glance-cache--prepare-family
                                     graph id nil :relay t
                                     :observation (org-glance-cache--observe-family graph id nil nil))
                                  (org-glance-cache--prepare-family graph id)))
                              :family #'identity)
                             unique))
           (dispositions (and relay (make-hash-table :test #'equal)))
           (projected 0))
      (org-glance-job:report :phase "Applying family projections")
      (org-glance-cache--with-write-transaction (db graph)
        (dolist (family families)
          (let ((id (org-glance-cache--family-plan-id family))
                (disposition (org-glance-cache--family-plan-relay family)))
            (when (eq disposition :retry)
              (user-error "Current Snapshot for headline %s is unreadable; retry reconciliation" id))
            (if (org-glance-cache--apply-family db family)
                (cl-incf projected)
              (when relay
                (if (and (null (org-glance-cache--family-plan-inventory family))
                         (org-glance-cache--relay-family-absent-p graph id))
                    (setq disposition :no-current)
                  (user-error "Incomplete family history for headline %s; retry reconciliation" id))))
            (when disposition (puthash id disposition dispositions))))
        (dolist (family families)
          (org-glance-cache--check-plan-source family graph)))
      (org-glance-cache--report-family-results projected (- (length families) projected))
      dispositions)))

(cl-defun org-glance-cache:reconcile-inventory (graph &optional complete)
  "Reconcile GRAPH's family inventory in a staged generation.
COMPLETE forces observation of every family.  Return the folded family count."
  (org-glance-cache--with-staged-generation
   graph (lambda () (org-glance-cache--reconcile-in-stage graph complete))
   :keep-log-progress t))

(cl-defun org-glance-cache--legacy-metadata (graph id)
  "Parse GRAPH's canonical legacy root for ID, refusing malformed content."
  (let* ((path (f-join (org-glance-graph:headline-data-path graph id) "data.org"))
         (payload (org-glance-version--read-payload path))
         (metadata (org-glance-headline:metadata*
                    (org-glance-graph--parse-blob
                     graph (org-glance-version--payload-contents payload)))))
    (org-glance-headline-metadata:deserialize
     (plist-put (org-glance-headline-metadata:serialize metadata) :id id))))

(defun org-glance-cache--census-evidence (db)
  "Read accepted envelopes and their authority paths for a log-aware census."
  (when org-glance-cache--census-keeps-log-progress
    (let ((events (make-hash-table :test #'equal))
          (paths (make-hash-table :test #'equal)))
      (dolist (row (sqlite-select db "SELECT logical_id,event_id,envelope FROM headline_event"))
        (let ((family (or (gethash (car row) events)
                          (puthash (car row) (make-hash-table :test #'equal) events))))
          (puthash (cadr row) (nth 2 row) family)))
      (dolist (row (sqlite-select db "SELECT logical_id,path FROM headline_payload_observation WHERE payload_state='available'"))
        (when-let* ((dir (org-glance-version:family-directory (cadr row))))
          (cl-pushnew dir (gethash (car row) paths) :test #'equal)))
      (cons events paths))))

(defun org-glance-cache--census-authorities-p (graph id)
  "Return whether ID's authored storage authorities are direct and accessible."
  (let ((root (org-glance-graph:directory graph)))
    (cl-every (lambda (scope)
                (org-glance-cache--log-family-location root scope id))
              (list (f-join root ".org-glance" "data")
                    (f-join root ".org-glance" "local" "data")))))

(defun org-glance-cache--census-envelope-matches-p (entry accepted)
  "Return whether ENTRY matches its ACCEPTED immutable envelope."
  (when-let* ((entry entry)
              (envelope (gethash (org-glance-version:id entry) accepted)))
    (condition-case nil
        (equal (org-glance-cache--event-envelope-fields entry)
               (json-parse-string envelope :object-type 'plist :null-object nil))
      (json-parse-error nil))))

(defun org-glance-cache--deleted-history-current-p (dir id inventory accepted)
  "Check ID's unchanged deleted INVENTORY against ACCEPTED envelopes.
The accepted Tombstone makes historical Snapshot contents immaterial here."
  (let* ((org-glance-version--observed-paths (make-hash-table :test #'equal))
         (org-glance-version--observed-symlink nil)
         (versions (f-join dir "versions"))
         (legacy (f-join dir "data.org"))
         (legacy-attributes (org-glance-version--payload-attributes-at legacy)))
    (org-glance-version--record-current-path versions)
    (org-glance-version--record-path legacy legacy-attributes)
    (and (= (hash-table-count accepted) (length inventory))
         (null legacy-attributes)
         (cl-every
          (lambda (event)
            (let* ((event-dir (f-join versions event))
                   (data (f-join event-dir "data.org"))
                   (attributes (org-glance-version--payload-attributes-at data))
                   (entry (org-glance-version--read-candidate event-dir id (cons attributes nil))))
              (org-glance-version--record-path data attributes)
              (and (org-glance-cache--census-envelope-matches-p entry accepted)
                   (or (eq (org-glance-version:kind entry) 'snapshot)
                       (org-glance-version:valid entry)))))
          inventory)
         (org-glance-version--observation-current-p
          (make-org-glance-version-observation
           :proof org-glance-version--observed-paths
           :reusable (not org-glance-version--observed-symlink))
          t))))

(defun org-glance-cache--census-family-current-p (graph id inventory evidence deleted)
  "Check whether ID's unchanged INVENTORY still has the same accepted evidence.
DELETED identifies a verified projection whose sole candidate is a Tombstone."
  (let ((accepted (and evidence (gethash id (car evidence)))))
    (or (null accepted)
        (let ((dir (org-glance-graph--headline-location graph id)))
          (if (org-glance-graph--split-location-p dir)
              (let ((history (org-glance-version-observation:history
                              (org-glance-cache--observe-split-family dir id))))
                (and (= (hash-table-count accepted) (length history))
                     (cl-every (lambda (entry)
                                 (org-glance-cache--census-envelope-matches-p entry accepted))
                               history)))
          (and inventory
               (let ((paths (gethash id (cdr evidence))))
                 (or (null paths) (equal paths (list dir))))
               (org-glance-cache--census-authorities-p graph id)
               (or (and deleted
                        (org-glance-cache--deleted-history-current-p dir id inventory accepted))
                   (let* ((observation (org-glance-version:observe dir id inventory t))
                          (history (org-glance-version-observation:history observation)))
                     (and (= (hash-table-count accepted) (length history))
                          (cl-every (lambda (entry)
                                      (org-glance-cache--census-envelope-matches-p entry accepted))
                                    history)
                          (cl-every #'org-glance-version:valid
                                    (org-glance-version:candidates
                                     history :leaves (org-glance-version-observation:leaves observation)))
                          (org-glance-version--observation-current-p observation t))))))))))

(defun org-glance-cache--census-keeps-missing-p (db plan accepted)
  "Check whether PLAN keeps DB's existing recovery for ACCEPTED History."
  (when-let* ((missing (org-glance-cache--family-plan-missing-current plan))
              ((= (hash-table-count accepted)
                  (length (org-glance-cache--family-plan-admitted plan)))))
    (sqlite-select
     db
     "SELECT 1 FROM headline_family AS f JOIN headline_payload_observation AS p
      ON p.logical_id=f.logical_id AND p.event_id=f.current_version_id
      WHERE f.logical_id=? AND f.current_version_id=? AND p.path=? AND p.payload_state='missing'
      AND f.state='damaged' AND f.verified=1 AND f.reconciled_epoch IS NOT NULL"
     (vector (org-glance-cache--family-plan-id plan) (car missing) (cdr missing)))))

(defun org-glance-cache--project-census-family (db graph family evidence)
  "Project FAMILY or retain its last accepted EVIDENCE without current proof."
  (pcase-let* ((`(,id . ,inventory) family)
               (accepted (and evidence (gethash id (car evidence)))))
    (if (null accepted)
        (org-glance-cache--project-family db graph id inventory)
      (let* ((dir (org-glance-graph--headline-location graph id))
             (split (org-glance-graph--split-location-p dir))
             (ready
              (when (and inventory (or split (org-glance-cache--census-authorities-p graph id)))
                (let* ((observation (if split (org-glance-cache--observe-split-family dir id)
                                      (org-glance-version:observe dir id inventory t)))
                       (events (make-hash-table :test #'equal))
                       (plan (org-glance-cache--prepare-family
                              graph id nil :observation observation :event-index events)))
                  (when (and (or (org-glance-cache--family-plan-readable-p plan)
                                 (org-glance-cache--census-keeps-missing-p db plan accepted))
                             (null (cl-set-exclusive-or
                                    (org-glance-cache--family-plan-inventory plan)
                                    (org-glance-cache--family-plan-admitted plan)
                                    :test #'equal))
                             (cl-loop for event being the hash-keys of accepted
                                      using (hash-values envelope)
                                      always (equal envelope (gethash event events)))
                             (org-glance-version--observation-current-p observation t))
                    plan)))))
        (if ready
            (progn (org-glance-cache--apply-family db ready) t)
          (when (or split
                    (org-glance-cache--split-inventory-p
                     (caar (sqlite-select db "SELECT reconciled_epoch FROM headline_family WHERE logical_id=?"
                                          (vector id)))))
            (user-error "Split family source changed for headline %s" id))
          ;; Retain the immutable evidence. Remove the current inventory proof
          ;; and the compatibility shadow, which may otherwise be exported.
          (sqlite-execute db "UPDATE headline_family SET reconciled_epoch=NULL WHERE logical_id=? AND reconciled_epoch IS NOT NULL" (vector id))
          (org-glance-cache--delete db id)
          nil)))))

(cl-defun org-glance-cache--reconcile-in-stage
    (graph &optional complete &key include-legacy
           &aux (configuration (org-glance-cache--configuration-state graph))
           (reclassify (not (eq configuration 'current))))
  "Reconcile immutable families whose inventory checkpoint changed in GRAPH.
COMPLETE forces a census when the local projection cannot trust a Git delta.
INCLUDE-LEGACY also reconstructs canonical legacy roots without WAL metadata.
Return the number of families folded."
  (org-glance-graph--with-source-context
    (setq complete (or complete reclassify))
    (if-let* ((delta (and (not complete)
                          (org-glance-cache--clean-git-family-delta graph))))
        (let ((ids (plist-get delta :ids)))
          (message "org-glance: cache reconcile: clean Git delta (%d families)"
                   (length ids))
          (if (not org-glance-cache--census-keeps-log-progress)
              (org-glance-cache:reconcile-families graph ids)
            (org-glance-cache--with-db
             graph
             (lambda (db)
               (let ((evidence (org-glance-cache--census-evidence db))
                     (projected 0))
                 (org-glance-cache--transaction
                  db
                  (lambda ()
                    (mapc
                     (org-glance-cache--counted
                      "Git delta" ids
                      (lambda (id)
                        (when (org-glance-cache--project-census-family
                               db graph (cons id (org-glance-cache--headline-inventory graph id))
                               evidence)
                          (cl-incf projected)))
                      :counter :projection-attempts :family #'identity)
                     ids)))
                 (org-glance-cache--report-family-results projected (- (length ids) projected))))))
          (when org-glance-cache--staging-path
            (let ((proof (plist-get delta :proof)))
              (setq org-glance-cache--publication-check
                    (lambda ()
                      (unless (equal proof (org-glance-cache--clean-git-proof graph))
                        (error "org-glance: source Git proof changed before publication"))))))
          (unless org-glance-cache--staging-path
            (org-glance-graph:cache-write
             graph org-glance-cache--git-proof-name (plist-get delta :proof)))
          (length ids))
      (message "org-glance: cache reconcile: complete census (no safe clean Git transition)")
      (org-glance-cache--record-complete-inventory
       graph
       (lambda ()
         (let* ((repair-legacy (and (not include-legacy) (eq configuration 'stale)))
                (scan-legacy (or include-legacy repair-legacy))
                (current (org-glance-cache--family-ids graph scan-legacy))
                (legacy-wal (when scan-legacy
                              (plist-get (org-glance-graph--ensure-cache graph) :by-id)))
                legacy-metadata legacy-tombstones)
           (when scan-legacy
             (setq current
                   (cl-remove-if
                    (org-glance-cache--counted
                     "classification" current
                     (lambda (id)
                       (let* ((dir (org-glance-graph--headline-location graph id))
                              (events (unless (org-glance-graph--split-location-p dir)
                                        (org-glance-cache--inventory-event-ids dir))))
                         (when (and (stringp dir) (null events) (file-regular-p (f-join dir "data.org")))
                           (let ((record (and legacy-wal (gethash id legacy-wal))))
                             (if (plist-get record :tombstone)
                                 (push id legacy-tombstones)
                               (push (if (and repair-legacy record)
                                         (org-glance-headline-metadata:deserialize record)
                                       (org-glance-cache--legacy-metadata graph id))
                                     legacy-metadata)))
                           t)))
                     :counter :classified :family #'identity)
                    current)
                   legacy-metadata (nreverse legacy-metadata)))
           (org-glance-cache--with-db
            graph
            (lambda (db)
              (let* ((held (sqlite-select
                            db
                            org-glance-cache--census-rows-sql))
                     (ids (sort (delete-dups
                                 (append current (mapcar #'car held))) #'string<))
                     (evidence (org-glance-cache--census-evidence db))
                     (observed
                      (mapcar
                       (org-glance-cache--counted
                        "inventory" ids
                        (lambda (id)
                          (cons id (org-glance-cache--headline-inventory graph id)))
                        :counter :inventoried :family #'identity)
                       ids))
                     (changed
                      (if complete
                          observed
                        (let ((by-id (org-glance-cache--family-rows-by-id held)))
                          (cl-remove-if
                           (org-glance-cache--counted
                            "verification" observed
                            (lambda (family)
                              (let* ((id (car family))
                                     (row (gethash id by-id)))
                                (and (org-glance-cache--census-row-current-p graph row (cdr family))
                                     (org-glance-cache--census-family-current-p
                                      graph id (cdr family) evidence
                                      (equal (nth 3 row) "deleted")))))
                            :counter :verified :family #'car)
                           observed)))))
                (let ((overrides (org-glance-cache--heading-overrides-on-db db)) applied)
                  (org-glance-cache--transaction
                   db
                   (lambda ()
                     (mapc (org-glance-cache--counted
                            "projection" changed
                            (lambda (family)
                              (when (org-glance-cache--project-census-family db graph family evidence)
                                (push (car family) applied)))
                            :counter :projection-attempts :family #'car)
                           changed)
                     (dolist (id legacy-tombstones)
                       (org-glance-cache--delete db id))
                     (when legacy-metadata
                       (mapc (org-glance-cache--counted
                              "legacy" legacy-metadata
                              (lambda (metadata)
                                (org-glance-cache--project db graph metadata
                                                           :repair-heading repair-legacy
                                                           :overrides overrides))
                              :counter :legacy :family #'org-glance-headline-metadata:id)
                             legacy-metadata))
                     (org-glance-cache--report-family-results
                      (length applied) (- (length changed) (length applied)))
                     (org-glance-cache--project-family-compatibility-changes
                      db graph (nreverse applied) (not (eq configuration 'stale)) overrides)
                     (dolist (metadata legacy-metadata)
                     (org-glance-cache--project-edges db metadata))))
                (+ (length changed) (length legacy-metadata))))))))))))

(defconst org-glance-cache--inventory-start-delay-seconds 1)

(defvar org-glance-cache--inventory-timer nil
  "Timer that reconciles immutable inventories for open graphs.")

(defvar org-glance-cache--refresh-observations
  (make-hash-table :test #'eq :weakness 'key)
  "Last SQLite publication stamps announced to each live graph's consumers.")

(defvar org-glance-cache--refresh-requested-at
  (make-hash-table :test #'eq :weakness 'key)
  "Time of each graph's latest routine request or successful worker.")

(defvar org-glance-cache--refresh-cancelled-at
  (make-hash-table :test #'eq :weakness 'key)
  "Time of the latest cancellation, including workers triggered by a hint.")

(defvar org-glance-cache--refresh-failed-at
  (make-hash-table :test #'eq :weakness 'key)
  "Time of the latest failed cache refresh for each live graph.")

(defvar org-glance-cache--refresh-prompt-retries
  (make-hash-table :test #'eq :weakness 'key)
  "Graphs owed one prompt pilot retry after a publication race.")

(defvar org-glance-cache--refresh-decisions (make-hash-table :test #'eq :weakness 'key)
  "Most recent distinct admission decision for each graph.")

(defun org-glance-cache--record-refresh-decision (graph reason trigger)
  "Record GRAPH's scheduling REASON and request TRIGGER."
  (let ((previous (gethash graph org-glance-cache--refresh-decisions)))
    (unless (and (not (memq reason '(started admission-failed start-failed)))
                 (eq reason (plist-get previous :reason))
                 (eq trigger (plist-get previous :trigger)))
      (puthash graph (list :reason reason :trigger trigger :observed-at (float-time))
               org-glance-cache--refresh-decisions))))

(defcustom org-glance-cache-refresh-interval 60
  "Minimum seconds between automatic cache refresh jobs for one graph."
  :type 'number
  :group 'org-glance)

(defcustom org-glance-cache-notification-interval 1
  "Seconds between bounded external-relay wake-up checks."
  :type 'number
  :group 'org-glance)

(defvar org-glance-cache--refresh-synchronously nil
  "Non-nil makes graph-open refresh deterministic for the test harness.")

(cl-defun org-glance-cache--worker-command (graph)
  "Return the argv that reconciles GRAPH in an isolated batch Emacs."
  (let ((root (org-glance-graph:directory graph)))
    (org-glance--batch-worker-command
     'org-glance-cache:refresh-worker
     (list root org-glance-cache-classify-on-read
           (org-glance-change-log:pilot-p root)
           org-glance-cache--worker-ticket org-glance-cache-progress-step
           (org-glance-session:id root) org-glance-cache--explicit-retry))))

(defun org-glance-cache--retained-work-p (graph ids)
  "Return non-nil if retrying GRAPH's retained IDS could change its cache."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (let ((log-aware (sqlite-select db "SELECT 1 FROM sqlite_master WHERE type='table' AND name=?"
                                     (vector org-glance-cache--log-cursor-table))))
       (cl-some
        (lambda (id)
          (org-glance-cache--check-cancel)
          (when-let* ((row (car (sqlite-select
                                db "SELECT reconciled_epoch FROM headline_family WHERE logical_id=? AND verified=0"
                                (vector id)))))
            (let* ((observation (org-glance-cache--observe-family graph id nil nil))
                   (inventory (org-glance-version-observation:inventory observation))
                   (retained (mapcar #'car (sqlite-select
                                            db "SELECT event_id FROM headline_event WHERE logical_id=?"
                                            (vector id)))))
              (or (org-glance-version-observation:locations observation)
                  (if (and log-aware retained)
                      (or (car row) (sqlite-select db "SELECT 1 FROM headline WHERE org_id=? LIMIT 1"
                                                   (vector id)))
                    (not (equal (car row) (org-glance-cache--inventory-proof inventory))))
                  (org-glance-cache--complete-family-inventory-p
                   :inventory inventory
                   :admitted (and inventory (mapcar #'org-glance-version:id
                                                    (org-glance-version-observation:history observation)))
                   :retained retained)))))
        ids)))
   t))

(defun org-glance-cache--retry-retained-families (graph ids)
  "Recheck GRAPH's retained IDS and publish only a changed projection."
  (org-glance-job:report :phase "Checking retained families" :total (length ids) :unit "families")
  (when (org-glance-cache--retained-work-p graph ids)
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (org-glance-graph--with-source-context
         (org-glance-cache--with-db
          graph
          (lambda (db)
            (let ((before (caar (sqlite-select db "SELECT total_changes()")))
                  (evidence (org-glance-cache--census-evidence db))
                  (observations org-glance-version--observations)
                  (unresolved 0)
                  applied)
              (org-glance-cache--transaction
               db
               (lambda ()
                 (mapc (org-glance-cache--counted
                        "Retrying retained families" ids
                        (lambda (id)
                          (org-glance-cache--check-cancel)
                          (when (sqlite-select db "SELECT 1 FROM headline_family WHERE logical_id=? AND verified=0"
                                               (vector id))
                            (if (org-glance-cache--project-census-family
                                 db graph (cons id (org-glance-cache--headline-inventory graph id))
                                 evidence)
                                (push id applied)
                              (cl-incf unresolved))))
                        :counter :rechecked :family #'identity)
                       ids)
                 (org-glance-cache--report-family-results (length applied) unresolved)
                 (when applied
                   (org-glance-cache--project-family-compatibility-changes
                    db graph (nreverse applied) t (org-glance-cache--heading-overrides-on-db db)))))
              (setq org-glance-cache--publication-check
                    (lambda ()
                      (unless (and (org-glance-cache--source-proof-current-p graph)
                                   (cl-loop for observed being the hash-values of observations
                                            always (org-glance-version--observation-current-p observed t)))
                        (signal 'org-glance-cache-rebuild-raced '("retained family source changed")))))
              (> (caar (sqlite-select db "SELECT total_changes()")) before))))))
     :keep-log-progress t :publish-if #'identity)))

(cl-defun org-glance-cache--reconcile-now (graph)
  "Bring GRAPH's cache generation current from authoritative families."
  (let ((org-glance-cache--retain-new-readers nil))
    (org-glance-cache--migrate graph)
    (cond
     ((org-glance-cache:apply-rebuild-request graph))
     ((file-exists-p (org-glance-cache:path graph))
      (org-glance-cache:upgrade graph)
      (let ((repairs (org-glance-cache--projection-repairs graph)))
        (cond
         ((or org-glance-cache--explicit-retry (eq repairs :full))
          (org-glance-cache:reconcile-inventory graph t))
         ((not (org-glance-cache--inventory-proof-current-p graph))
          (prog1 (org-glance-cache:reconcile-inventory graph)
            (when (consp repairs)
              (org-glance-cache--retry-retained-families graph repairs))))
         ((consp repairs) (org-glance-cache--retry-retained-families graph repairs)))))
     (t (org-glance-cache:recover graph)))))

(cl-defun org-glance-cache:needs-reconciliation-p (graph)
  "Return GRAPH's stale-cache reason, or nil when its proofs are current.
Return `projection' for unverified rows and `inventory' for stale proofs.
Use this maintenance check outside ordinary point reads (invariant 42)."
  (let ((current (org-glance-cache--inventory-proof-current-p graph)))
    (cond
     ((not (org-glance-cache--projection-coherent-p graph)) 'projection)
     ((not current) 'inventory))))

(defun org-glance-cache--verify-change-log (graph)
  "Verify GRAPH's sources and publish matching change-log positions."
  (org-glance-cache--migrate graph)
  (unless (org-glance-cache:apply-rebuild-request graph)
    (let* ((path (org-glance-cache:path graph))
           (capture (lambda () (org-glance-change-log:capture
                                (org-glance-graph:directory graph))))
           (cold (or (not (file-exists-p path))
                     (let ((db (sqlite-open path)))
                       (unwind-protect
                           (= 0 (org-glance-cache--require-supported-version db))
                         (sqlite-close db))))))
      (if cold
          (org-glance-cache:bootstrap-log-cache graph capture)
        (org-glance-cache:reconcile-log-cache graph capture)))))

(defun org-glance-cache--refresh-once (graph)
  "Recheck GRAPH's delivery mode and reconcile from a fresh observation."
  (cond
   ((org-glance-change-log:pilot-p (org-glance-graph:directory graph))
    (org-glance-cache--verify-change-log graph))
   ((file-exists-p (org-glance-cache:path graph))
    (unless (org-glance-cache--configuration-current-p graph)
      (org-glance-cache--reconcile-now graph))
    (org-glance-cache--refresh-external-notices graph)
    (org-glance-cache--reconcile-now graph))
   (t
    (prog1 (org-glance-cache--reconcile-now graph)
      (org-glance-cache--refresh-external-notices graph)))))

(defun org-glance-cache--refresh-external-notices (graph)
  "Reconcile GRAPH's external notices and report the applied count."
  (org-glance-job:report :phase "Applying external notices")
  (let ((applied (org-glance-graph:refresh-external graph)))
    (when org-glance-cache--worker-notices
      (cl-incf org-glance-cache--worker-notices applied))))

(cl-defun org-glance-cache:refresh-batch (directory)
  "Reconcile DIRECTORY in batch, restaging on eligible publication races."
  (org-glance-job:report :phase "Opening graph")
  (let* ((org-glance-graph-after-open-functions nil)
         (org-glance-graph-required-open-functions nil)
         (graph (org-glance-graph directory))
         (org-glance-cache--batch-refresh graph)
         (org-glance-cache--worker-family-counts nil))
    (cl-loop for attempt from 1 to org-glance-cache--publication-attempts
             do (org-glance-cache--check-cancel)
             (when org-glance-job--reporter
               (setq org-glance-cache--worker-family-counts (list :projected 0 :unresolved 0)))
             (org-glance-job:report :phase "Checking cache and source proofs" :attempt attempt)
             (when (> attempt 1) (org-glance-config:refresh graph))
             (condition-case err
                 (cl-return (org-glance-cache--refresh-once graph))
               ((org-glance-cache-generation-changed org-glance-cache-rebuild-raced
                 org-glance-cache-bootstrap-raced)
                (unless (and (< attempt org-glance-cache--publication-attempts)
                             (org-glance-cache--batch-retries-p graph (car err)))
                  (signal (car err) (cdr err)))
                (message "org-glance: cache reconcile: retrying (%d/%d) after %s"
                         (1+ attempt) org-glance-cache--publication-attempts
                         (error-message-string err)))))))

(defconst org-glance-cache--worker-failure-format
  "org-glance: cache reconciliation failed: %s\n")

(defconst org-glance-cache--refresh-busy-exit 75
  "Worker exit status when another local worker owns the graph.")

(defconst org-glance-cache--refresh-raced-exit 76
  "Pilot worker exit status after exhausting publication race retries.")

(defun org-glance-cache--refresh-admission-path (graph)
  "Return GRAPH's canonical host-local reconciliation guard path."
  (expand-file-name "worker.sqlite3"
                    (org-glance-session:directory (org-glance-graph:directory graph))))

(defun org-glance-cache--refresh-admission-available-p (graph)
  "Return non-nil if GRAPH has no running background owner on this host."
  (when-let* ((db (org-glance-session:try-lock (org-glance-cache--refresh-admission-path graph))))
    (sqlite-close db)
    t))

(cl-defun org-glance-cache:refresh-worker
    (directory &optional classify pilot ticket (step org-glance-cache-progress-step) session retry)
  "Reconcile DIRECTORY in batch with CLASSIFY and PILOT.
Check TICKET for cancellation and report progress every STEP families.
Inherit SESSION and recheck all families when RETRY is non-nil."
  (let ((org-glance-cache--worker-ticket ticket)
        (org-glance-cache--worker-directory (directory-file-name (file-truename directory)))
        (org-glance-session--inherited-id session)
        (org-glance-cache--cancel-checked-at (and ticket (float-time)))
        (org-glance-cache-progress-step step)
        (org-glance-cache-classify-on-read classify)
        (org-glance-job--reporter (and ticket #'org-glance-job:write))
        (org-glance-job--heartbeat-at nil)
        (org-glance-cache--worker-publications (and ticket 0))
        (org-glance-cache--worker-notices (and ticket 0))
        (org-glance-cache--explicit-retry retry)
        (org-glance-change-log-pilot-directory (and pilot directory)))
    (condition-case err
        (progn
          (org-glance-cache--check-cancel)
          (if-let* ((owner (org-glance-session:try-lock
                            (expand-file-name "worker.sqlite3" (org-glance-session:directory directory)))))
              (unwind-protect
                  (prog1 (org-glance-cache:refresh-batch directory)
                    (org-glance-job:report
                     :counters (list :publications org-glance-cache--worker-publications
                                     :notices org-glance-cache--worker-notices)))
                (sqlite-close owner))
            (kill-emacs org-glance-cache--refresh-busy-exit)))
      (quit (kill-emacs org-glance-cache--cancelled-exit))
      (org-glance-session-displaced (kill-emacs org-glance-cache--refresh-busy-exit))
      (error
       (princ (format org-glance-cache--worker-failure-format
                      (error-message-string err)))
       (kill-emacs
        (if (and pilot
                 (memq (car err) '(org-glance-cache-generation-changed
                                   org-glance-cache-rebuild-raced
                                   org-glance-cache-bootstrap-raced)))
            org-glance-cache--refresh-raced-exit
          1))))))

(cl-defun org-glance-cache--show-refresh-failure (buffer)
  "Make BUFFER a visible diagnostic buffer and display it."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (goto-char (point-min))
      (special-mode))
    (display-buffer buffer)))

(defun org-glance-cache--refresh-stamp (graph)
  "Return GRAPH's SQLite file and journal identity and mutation stamps."
  (let ((path (org-glance-cache:path graph)))
    (mapcar (lambda (file)
              (org-glance-cache--path-stamp (file-truename file)))
            (list path (concat path "-wal")))))

(defvar org-glance-cache-change-log-commit-functions nil
  "Functions receiving a graph and changed IDs or :structural after recovery.")

(defun org-glance-cache--notify-change-log (graph changes)
  "Notify GRAPH readers of committed CHANGES after polling or recovery."
  (org-glance-graph--invalidate-cache graph)
  (org-glance-graph--notify-commit graph changes)
  (run-hook-with-args 'org-glance-cache-change-log-commit-functions graph changes))

(cl-defun org-glance-cache--refresh-finished (graph process event)
  "Retire GRAPH's PROCESS and report its terminal EVENT."
  (when (memq (process-status process) '(exit signal failed))
    (let* ((job (and (processp process) (process-get process 'org-glance-job)))
           (counters (and job (org-glance-job-counters job)))
           (notices (plist-get counters :notices))
           (status (and (eq (process-status process) 'exit) (process-exit-status process)))
           (outcome
            (cond
             ((or (eq status org-glance-cache--refresh-busy-exit)
                  (and (eq status org-glance-cache--cancelled-exit)
                       (process-get process 'handoff)))
              'yielded)
             ((eq status org-glance-cache--cancelled-exit) 'cancelled)
             ((eq status 0)
              (if (and (eq (plist-get counters :publications) 0) (eq notices 0)
                       (zerop (or (plist-get counters :projected) 0)))
                  'no-work 'complete))
             (t 'failed))))
      (when (processp process)
        (org-glance-job:flush process)
        (org-glance-job:release-ticket process))
      (org-glance-job:finish job outcome)
      (when (eq process (gethash graph org-glance-cache--refresh-processes))
        (remhash graph org-glance-cache--refresh-processes)
        (pcase outcome
          ('yielded
           (when job
             (org-glance-cache--record-refresh-decision
              graph (if (process-get process 'handoff) 'owner 'worker-yielded)
              (org-glance-job-trigger job)))
           (when (process-get process 'prompt-retry)
             (puthash graph t org-glance-cache--refresh-prompt-retries))
           (when (process-get process 'routine)
             (if-let* ((previous (process-get process 'previous-request)))
                 (puthash graph previous org-glance-cache--refresh-requested-at)
               (remhash graph org-glance-cache--refresh-requested-at))))
          ('cancelled
           (remhash graph org-glance-cache--refresh-prompt-retries)
           (remhash graph org-glance-cache--refresh-failed-at)
           (puthash graph (float-time) org-glance-cache--refresh-cancelled-at)
           (message "org-glance: cache reconciliation cancelled"))
          ((or 'complete 'no-work)
           (remhash graph org-glance-cache--refresh-prompt-retries)
           (remhash graph org-glance-cache--refresh-failed-at)
           (remhash graph org-glance-cache--refresh-cancelled-at)
           (org-glance-config:refresh graph)
           (let ((stamp (org-glance-cache--refresh-stamp graph))
                 (pilot (org-glance-change-log:pilot-p (org-glance-graph:directory graph)))
                 (projected (or (plist-get counters :projected) 0)))
             (puthash graph (float-time) org-glance-cache--refresh-requested-at)
             (unless (equal stamp (gethash graph org-glance-cache--refresh-observations))
               (puthash graph stamp org-glance-cache--refresh-observations)
               (remhash graph org-glance-cache--inventory-directory-proofs)
               (remhash graph org-glance-cache--change-log-settled)
               (if pilot
                   (org-glance-cache--notify-change-log graph :structural)
                 (org-glance-graph--notify-commit graph :structural)))
             (when (and job (eq outcome 'complete)
                        (or (not (process-get process 'routine)) (> (or notices 0) 0)
                            (and (not pilot) (> projected 0)))
                        (not (active-minibuffer-window)))
               (message "org-glance: cache reconciled (%d families, %d notices, %s)"
                        projected (or notices 0)
                        (org-glance-cache--elapsed (org-glance-job-started job))))))
          ('failed
           (let ((buffer (process-buffer process)))
             (puthash graph (float-time) org-glance-cache--refresh-failed-at)
             (when (and (eq status org-glance-cache--refresh-raced-exit)
                        (not (process-get process 'prompt-retry)))
               (puthash graph t org-glance-cache--refresh-prompt-retries))
             (org-glance-cache--show-refresh-failure buffer)
             (message "org-glance: cache reconciliation process failed; see %s: %s"
                      (if (buffer-live-p buffer) (buffer-name buffer) "diagnostics lost")
                      (string-trim event)))))))))

(defvar-local org-glance-cache--progress-graph nil
  "Graph represented by the current reconciliation buffer.")

(defvar-local org-glance-cache--progress-worker nil
  "Worker that owns the current reconciliation buffer.")

(defun org-glance-cache--cancel-worker (worker)
  "Withdraw WORKER's ticket and return non-nil if it is still active."
  (when (org-glance-job:request-cancel worker)
    (message "org-glance: stopping cache reconciliation at the next checkpoint")
    t))

(defun org-glance-cancel-cache-reconciliation ()
  "Stop this buffer's reconciliation or the default graph's active worker.
The worker rolls back unpublished changes at its next checkpoint."
  (interactive)
  (let ((worker (if org-glance-cache--progress-graph
                    org-glance-cache--progress-worker
                  (gethash (gethash (f-full (file-truename org-glance-directory))
                                    org-glance-graph:list)
                           org-glance-cache--refresh-processes))))
    (unless (org-glance-cache--cancel-worker worker)
      (user-error "No cache reconciliation is running"))))

(defun org-glance-cache--progress-filter (process text)
  "Keep TEXT's complete diagnostic lines and update PROCESS's reports."
  (let ((lines (org-glance-job:filter process text))
        (start 0))
    (while (string-match "^org-glance: cache \\(reconcile\\|rebuild\\): .*" lines start)
      (process-put process 'progress (match-string 0 lines))
      (setq start (match-end 0)))))

(defun org-glance-cache--refresh-buffer (graph)
  "Prepare GRAPH's reconciliation progress buffer."
  (let ((buffer
         (generate-new-buffer
          (format "*org-glance cache reconciliation:%s*"
                  (sxhash-equal (org-glance-graph:directory graph))))))
    (with-current-buffer buffer
      (special-mode)
      (setq-local org-glance-cache--progress-graph graph)
      (use-local-map (copy-keymap special-mode-map))
      (local-set-key (kbd "C-c C-k") #'org-glance-cancel-cache-reconciliation))
    buffer))

(cl-defun org-glance-cache--session-active-p (graph &key cached)
  "Check GRAPH's automatic ownership and yield its displaced worker.
CACHED uses the most recent session poll without probing again."
  (or (org-glance-session:current-p (org-glance-graph:directory graph) :cached cached)
      (progn
        (when-let* ((worker (gethash graph org-glance-cache--refresh-processes))
                    ((processp worker))
                    ((process-live-p worker))
                    (ticket (process-get worker 'ticket))
                    ((file-exists-p ticket)))
          (process-put worker 'handoff t)
          (delete-file ticket))
        nil)))

(cl-defun org-glance-cache:refresh-async (graph &optional initial)
  "Queue GRAPH's cache reconciliation in a batch Emacs when due.
INITIAL bypasses the normal interval for startup and known stale dependencies."
  (let* ((root (org-glance-graph:directory graph))
         (active (gethash graph org-glance-cache--refresh-processes))
         (index-worker (and (boundp 'org-glance--reindex-processes)
                            (gethash root org-glance--reindex-processes)))
         (previous-request (gethash graph org-glance-cache--refresh-requested-at))
         (prompt-retry (and (gethash graph org-glance-cache--refresh-prompt-retries)
                            (org-glance-change-log:pilot-p root)))
         (trigger (or org-glance-cache--refresh-trigger (and prompt-retry 'retry)
                      (if initial 'requested 'scheduled)))
         (now (float-time))
         (blocked
          (cond
           ((not (org-glance-cache--session-active-p graph)) 'owner)
           ((eq graph org-glance-cache--batch-refresh) 'batch-active)
           ((memq graph org-glance-cache--rebuilds) 'rebuild-active)
           ((memq graph org-glance-cache--schema-repairs) 'schema-active)
           ((and (processp active) (process-live-p active)) 'worker-active)
           ;; The index sentinel retires the worker before queuing its refresh.
           ((processp index-worker) 'index-active)
           ((and (not org-glance-cache--explicit-retry)
                 (< (- now (gethash graph org-glance-cache--refresh-cancelled-at most-negative-fixnum))
                    org-glance-cache-refresh-interval))
            'cancellation-cooldown)
           ((and (not (or org-glance-cache--explicit-retry (and initial prompt-retry)))
                 (< (- now (gethash graph org-glance-cache--refresh-failed-at most-negative-fixnum))
                    org-glance-cache-refresh-interval))
            'failure-backoff)
           ((and (not initial)
                 (< (- now (or previous-request most-negative-fixnum))
                    org-glance-cache-refresh-interval))
            'interval)))
         buffer admitted)
    (if blocked
        (progn (org-glance-cache--record-refresh-decision graph blocked trigger) nil)
      (condition-case err
          (progn
            (unless (setq admitted (org-glance-cache--refresh-admission-available-p graph))
              (org-glance-cache--record-refresh-decision graph 'admission-busy trigger)
              (cl-return-from org-glance-cache:refresh-async nil))
            (unless initial
              (puthash graph now org-glance-cache--refresh-requested-at))
            (setq buffer (org-glance-cache--refresh-buffer graph))
            (let* ((ticket (make-temp-file "org-glance-reconcile-"))
                   (org-glance-cache--worker-ticket ticket)
                   process)
              (unwind-protect
                  (setq process
                        (make-process
                         :name "org-glance-cache-refresh"
                         :buffer buffer
                         :command (org-glance-cache--worker-command graph)
                         :connection-type 'pipe
                         :coding 'utf-8-unix
                         :noquery t
                         :filter #'org-glance-cache--progress-filter
                         :sentinel
                         (lambda (process event)
                           (org-glance-cache--refresh-finished
                            graph process event))))
                (unless (processp process) (org-glance-job:release-ticket ticket)))
              (when (processp process)
                (remhash graph org-glance-cache--refresh-prompt-retries)
                (process-put process 'prompt-retry prompt-retry)
                (process-put process 'ticket ticket)
                (process-put process 'routine (not initial))
                (process-put process 'previous-request previous-request)
                (with-current-buffer buffer (setq org-glance-cache--progress-worker process))
                (org-glance-job:begin root 'reconcile trigger process buffer)
                (org-glance-cache--record-refresh-decision graph 'started trigger))
              (puthash graph process org-glance-cache--refresh-processes)))
        (error
         (org-glance-cache--record-refresh-decision
          graph (if admitted 'start-failed 'admission-failed) trigger)
         (remhash graph org-glance-cache--refresh-prompt-retries)
         (puthash graph (float-time) org-glance-cache--refresh-failed-at)
         (unless buffer (setq buffer (org-glance-cache--refresh-buffer graph)))
         (org-glance-job:failed-start
          root 'reconcile trigger buffer
          (format "org-glance: cache reconciliation could not start: %s"
                  (error-message-string err)))
         (org-glance-cache--show-refresh-failure buffer)
         (message "org-glance: cache reconciliation could not start; see %s"
                  (buffer-name buffer)))))))

(defun org-glance-cache:retry (root)
  "Request a complete family recheck of ROOT in the owning Emacs."
  (org-glance-session:require-current root)
  (let* ((org-glance-cache--refresh-trigger 'retry)
         (org-glance-cache--explicit-retry t)
         (graph (org-glance-graph root)))
    (if-let* ((active (gethash graph org-glance-cache--refresh-processes)))
        (progn (org-glance-cache--record-refresh-decision graph 'worker-active 'retry) active)
      (org-glance-cache:refresh-async graph t))))

(defconst org-glance-cache--change-log-poll-seconds 0.065
  "Initial delay and interval in seconds for change-log polling.")

(defvar org-glance-cache--change-log-timer nil
  "Timer polling the selected change-log graph.")

(defvar org-glance-cache--change-log-root nil
  "Canonical graph root currently polled by the change-log timer.")

(defvar org-glance-cache--delivery-observations (make-hash-table :test #'eq :weakness 'key)
  "Last distinct delivery evidence observed by each graph's existing polls.")

(defvar org-glance-cache--delivery-blocked (make-hash-table :test #'eq :weakness 'key)
  "Unusable offsets remembered for each settled segment cache.")

(defun org-glance-cache--record-delivery (graph mode state &rest evidence)
  "Record GRAPH's delivery MODE, STATE and bounded EVIDENCE."
  (let* ((data (append (list :mode mode :state state) evidence))
         (held (gethash graph org-glance-cache--delivery-observations)))
    (unless (equal data (cdr held))
      (puthash graph (cons (float-time) data) org-glance-cache--delivery-observations))))

(defun org-glance-cache:status-delivery (graph)
  "Return GRAPH's configured mode and previously observed delivery evidence."
  (let* ((mode (if (org-glance-change-log:pilot-p (org-glance-graph:directory graph))
                   'change-log 'external))
         (held (gethash graph org-glance-cache--delivery-observations)))
    (if (eq mode (plist-get (cdr held) :mode))
        (cons :observed-at (cons (car held) (cdr held)))
      (list :mode mode :state 'unobserved))))

(defvar org-glance-cache--checked-epoch-stamps
  (make-hash-table :test #'eq :weakness 'key)
  "Successfully checked graph epoch files by path stamp.")

(defun org-glance-cache--ready-for-notices-p (graph)
  "Return whether GRAPH can accept cursors.  Queue any required rebuild."
  (let* ((stamp (org-glance-cache--path-stamp
                 (org-glance-graph--cache-epoch-path graph)))
         (checked (gethash graph org-glance-cache--checked-epoch-stamps 'unchecked)))
    (or (equal stamp checked)
        (pcase-let ((`(,requested . ,applied) (org-glance-cache--rebuild-state graph)))
          (if (equal requested applied)
              (progn
                (puthash graph stamp org-glance-cache--checked-epoch-stamps)
                t)
            (let ((org-glance-cache--refresh-trigger 'epoch))
              (org-glance-cache:refresh-async graph t))
            nil)))))

(defun org-glance-cache--poll-change-log (graph)
  "Publish available verified change-log records for GRAPH."
  (if (not (org-glance-cache--ready-for-notices-p graph))
      (org-glance-cache--record-delivery graph 'change-log 'blocked :reason 'epoch)
    (let* ((root (org-glance-graph:directory graph))
           (own (org-glance-change-log:own-writers root))
           (held (or (gethash graph org-glance-cache--change-log-settled)
                     (puthash graph (make-hash-table :test #'equal)
                              org-glance-cache--change-log-settled)))
           (remembered (gethash held org-glance-cache--delivery-blocked))
           (pending 0) (blocked 0) (invalid 0)
           changed)
      (dolist (segment (org-glance-change-log:segments root))
        (pcase-let ((`(,key ,file ,stamp ,ancestors) segment))
          (unless (member (nth 1 (split-string key "/")) own)
            (if (equal stamp (gethash key held))
                (when-let* ((remainder (and remembered (gethash key remembered))))
                  (cl-incf pending remainder)
                  (cl-incf blocked)
                  (cl-incf invalid))
              (when remembered (remhash key remembered))
              (unless (org-glance--with-demoted-errors "org-glance: change-log segment: %S"
                        (let* ((bytes (org-glance-change-log:read-segment file stamp ancestors))
                               (end (or (org-glance-cache:consume-log-segment
                                         graph key bytes (lambda (id) (cl-pushnew id changed :test #'equal)))
                                        0))
                               (remainder (max 0 (- (length bytes) end)))
                               (complete (= end (length bytes)))
                               (boundary (org-glance-change-log--offset-valid-p bytes end)))
                          (cl-incf pending remainder)
                          (unless (and complete boundary) (cl-incf blocked))
                          (unless boundary
                            (cl-incf invalid)
                            (unless remembered
                              (setq remembered (make-hash-table :test #'equal))
                              (puthash held remembered org-glance-cache--delivery-blocked))
                            (puthash key remainder remembered))
                          (when (or complete (not boundary)) (puthash key stamp held))
                          t))
                (cl-incf blocked)
                (cl-incf invalid))))))
      (org-glance-cache--record-delivery
       graph 'change-log (cond ((> invalid 0) 'blocked) ((> pending 0) 'pending) (t 'idle))
       :pending-bytes pending :blocked-segments blocked :settled-segments (hash-table-count held))
      (when changed
        (org-glance-cache--notify-change-log graph changed)))))

(defun org-glance-cache--change-log-tick (directory)
  "Poll DIRECTORY after verification or retry a failed worker when due."
  (when-let* ((graph (gethash directory org-glance-graph:list))
              ((org-glance-change-log:pilot-p directory))
              ((org-glance-cache--session-active-p graph :cached t))
              ((not (gethash graph org-glance-cache--refresh-processes))))
    (org-glance--with-demoted-errors "org-glance: change-log poll: %S"
      (if (or (gethash graph org-glance-cache--refresh-failed-at)
              (gethash graph org-glance-cache--refresh-cancelled-at))
          (let ((org-glance-cache--refresh-trigger 'retry))
            (org-glance-cache:refresh-async graph t))
        (org-glance-cache--poll-change-log graph)))))

(defun org-glance-cache--start-change-log (graph)
  "Schedule GRAPH's pilot verification before polling notices."
  (let ((root (org-glance-graph:directory graph)))
    (when (org-glance-change-log:pilot-p root)
      (if org-glance-cache--refresh-synchronously
          (progn
            (org-glance-cache--verify-change-log graph)
            (puthash graph (float-time) org-glance-cache--refresh-requested-at))
        (let ((org-glance-cache--refresh-trigger (or org-glance-cache--refresh-trigger 'startup)))
          (org-glance-cache:refresh-async graph t)))
      (when (timerp org-glance-cache--change-log-timer)
        (cancel-timer org-glance-cache--change-log-timer))
      (setq org-glance-cache--change-log-root root
            org-glance-cache--change-log-timer
            (run-with-timer org-glance-cache--change-log-poll-seconds
                            org-glance-cache--change-log-poll-seconds
                            #'org-glance-cache--change-log-tick root)))))

(defun org-glance-cache--check-rebuild-on-open (graph)
  "Validate GRAPH's request before asynchronous startup refresh."
  (org-glance-cache--rebuild-state graph))

(cl-defun org-glance-cache--refresh-on-open (graph)
  "Refresh GRAPH according to the current startup execution policy."
  (unless (org-glance-change-log:pilot-p (org-glance-graph:directory graph))
    (org-glance-cache--migrate graph)
    (if org-glance-cache--refresh-synchronously
        (org-glance-cache--reconcile-now graph)
      (let ((org-glance-cache--refresh-trigger (or org-glance-cache--refresh-trigger 'startup)))
        (org-glance-cache:refresh-async graph t)))))

(cl-defun org-glance-cache--inventory-tick ()
  "Reconcile immutable inventories for every open graph."
  (maphash
   (lambda (_directory graph)
     (condition-case err
         (progn
           (org-glance-session:sweep (org-glance-graph:directory graph))
           (if-let* ((blocked (cond ((memq graph org-glance-cache--schema-repairs) 'schema-active)
                                    ((not (file-directory-p (org-glance-graph:directory graph))) 'graph-unavailable)
                                    ((not (org-glance-cache--session-active-p graph)) 'owner))))
               (org-glance-cache--record-refresh-decision graph blocked 'scheduled)
             (when (org-glance-graph:-deferred graph)
               (org-glance-graph--initialize graph))
             (if (org-glance-change-log:pilot-p (org-glance-graph:directory graph))
                 (org-glance-cache:refresh-async graph)
               (org-glance-config:refresh graph)
               (let* ((external (org-glance-graph--external-work-p graph))
                      (org-glance-cache--refresh-trigger (and external 'external)))
                 (org-glance-cache--record-delivery graph 'external (if external 'pending 'idle))
                 (org-glance-cache:refresh-async graph external)))))
       (error
        (org-glance-cache--record-refresh-decision graph 'poll-failed 'scheduled)
        (message "org-glance: inventory reconciliation skipped: %S" err))))
   org-glance-graph:list))

(cl-defun org-glance-cache--start-inventory-timer (_graph)
  "Start the session-wide immutable-family inventory timer."
  (unless (timerp org-glance-cache--inventory-timer)
    (setq org-glance-cache--inventory-timer
          (run-with-timer org-glance-cache--inventory-start-delay-seconds
                          org-glance-cache-notification-interval
                          #'org-glance-cache--inventory-tick))))

(defconst org-glance-cache--visible-family-projection
  "headline_projection.logical_id NOT IN (SELECT logical_id FROM headline_family WHERE verified=1 AND reconciled_epoch IS NULL)"
  "SQL filter omitting retained family evidence without current inventory proof.")

(cl-defun org-glance-cache:metadata (graph id)
  "Return ID's sole family-derived metadata from GRAPH's private cache."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (let ((rows (sqlite-select
                  db
                  (concat "SELECT "
                          (if org-glance-cache--classification-settings
                              org-glance-cache--identified-logical-payload
                            "record_payload")
                          " FROM headline_projection WHERE logical_id=? AND role IN ('current','recovery')"
                          " AND NOT EXISTS (SELECT 1 FROM headline_family f WHERE f.logical_id=headline_projection.logical_id AND f.verified=1 AND f.reconciled_epoch IS NULL) ORDER BY event_id")
                  (vector id))))
       (when (= 1 (length rows))
         (org-glance-cache--decode-metadata (caar rows)))))
   nil t))

(cl-defun org-glance-cache--ordinary-rows (db &optional tags candidate-ids)
  "Return one compatibility record per logical ID from DB, restricted to TAGS.
Include CANDIDATE-IDS to keep the order of independently matching family rows.
Keep the first stored row, matching the ordinary point-read policy."
  (let ((seen (make-hash-table :test #'equal))
        (classify (and tags org-glance-cache--classification-settings)))
    (cl-loop
     for row in (sqlite-select
                 db
                 (concat
                  "SELECT headline.org_id,org_headline.record FROM org_headline JOIN headline USING(id)"
                  (when tags
                    (concat " WHERE ("
                            (mapconcat
                             (lambda (_tag)
                               (if classify
                                   "(lower(headline.tags) LIKE ? OR EXISTS
                                    (SELECT 1 FROM json_each(CASE WHEN json_valid(org_headline.record)
                                    THEN org_headline.record END,'$._orgHeading[2]') WHERE lower(value)=?))"
                                 "lower(headline.tags) LIKE ?"))
                             tags " AND ")
                            ")"
                            (when classify
                              " OR headline.org_id IN (SELECT value FROM json_each(?))")))
                  " ORDER BY headline.rowid")
                 (apply #'vector
                        (append (cl-loop for tag in tags
                                         collect (format "%%:%s:%%" tag)
                                         when classify collect tag)
                                (when classify (list (json-serialize (vconcat candidate-ids)))))))
     unless (gethash (car row) seen)
     collect (progn (puthash (car row) t seen) row))))

(defun org-glance-cache--classify-frame-entries (entries)
  "Return classified ENTRIES using one scratch buffer if needed."
  (let ((org-glance-cache--classification-buffer t))
    (unwind-protect
        (mapcar #'org-glance-cache--classify-entry entries)
      (when (buffer-live-p org-glance-cache--classification-buffer)
        (kill-buffer org-glance-cache--classification-buffer)))))

(defvar org-glance-cache--picker-observation nil
  "Private witness for a fresh headline spine and its retained source.")

(defvar org-glance-cache--picker-projections (make-hash-table :test #'eq :weakness 'key)
  "Private picker results held only while their source projection survives.")

(defun org-glance-cache--copy-projection (rows)
  "Return a fresh spine for ROWS and record retained picker provenance."
  (let ((copy (copy-sequence rows)))
    (when (and org-glance-cache--picker-observation rows
               (memq org-glance-cache--current-reader org-glance-cache--readers))
      (setcar org-glance-cache--picker-observation copy)
      (setcdr org-glance-cache--picker-observation rows))
    copy))

(defun org-glance-cache--copy-picker-key (key)
  "Copy mutable components of the small picker KEY."
  (cond ((consp key) (cons (org-glance-cache--copy-picker-key (car key))
                         (org-glance-cache--copy-picker-key (cdr key))))
        ((char-table-p key)
         (let ((copy (copy-sequence key)))
           (set-char-table-parent copy (org-glance-cache--copy-picker-key (char-table-parent key)))
           copy))
        ((stringp key) (copy-sequence key))
        (t key)))

(cl-defun org-glance-cache:picker-projection (graph kind build &key key)
  "Return BUILD's private projection for GRAPH and picker KIND.
Reuse KEY only for the same retained searchable snapshot.  Copy mutable
parts of the result before passing them to a completion frontend."
  (cl-check-type kind (member tags material open))
  (let* ((org-glance-cache--picker-observation (cons nil nil))
         (rows (org-glance-cache:headlines graph))
         (source (and (eq rows (car org-glance-cache--picker-observation))
                      (cdr org-glance-cache--picker-observation))))
    (if (not source)
        (funcall build rows)
      (let* ((slots (gethash source org-glance-cache--picker-projections))
             (slot (assq kind slots)))
        (if (and slot (equal key (cadr slot)))
            (cddr slot)
          (let* ((frozen-key (org-glance-cache--copy-picker-key key))
                 (result (funcall build rows)))
            (puthash source (cons (cons kind (cons frozen-key result))
                                  (assq-delete-all kind slots))
                     org-glance-cache--picker-projections)
            result))))))

(defun org-glance-cache--classified-frame (db key select)
  "Reuse DB's ordered base rows for KEY, using SELECT on a cache miss."
  (let* ((reader org-glance-cache--current-reader)
         (frames (org-glance-cache--reader-classification-frames reader))
         (frame (gethash key frames))
         (settings org-glance-cache--classification-settings))
    (unless frame
      (let* ((org-glance-cache--classification-bases (make-hash-table :test #'eq))
             (org-glance-cache--decoded-records (make-hash-table :test #'equal))
             (rows (funcall select db)))
        (setq frame (list (mapcar (lambda (row) (gethash row org-glance-cache--classification-bases)) rows)))
        (when (>= (hash-table-count frames) org-glance-cache--classification-frame-limit)
          (clrhash frames))
        (puthash key frame frames)))
    (if org-glance-cache--context-receipts
        (org-glance-cache--classify-frame-entries (car frame))
      (unless (eq settings (cadr frame))
        (let ((org-glance-cache--generation-dependent-read nil))
          (setcdr frame (list settings (org-glance-cache--classify-frame-entries (car frame))
                              org-glance-cache--generation-dependent-read))))
      (when (nth 3 frame) (setq org-glance-cache--generation-dependent-read t))
      (org-glance-cache--copy-projection (nth 2 frame)))))

(cl-defun org-glance-cache--read-projection (db &optional live-only)
  "Return DB's searchable metadata with a fresh list of read-only structs.
LIVE-ONLY limits the projection to logical rows.
Reuse the leased projection until another connection commits or settings change."
  (if org-glance-cache--classification-settings
      (org-glance-cache--classified-frame db (if live-only 'live 'searchable)
                                          (lambda (db) (org-glance-cache--compute-projection db live-only)))
    (let ((reader org-glance-cache--current-reader))
      (if (or (null reader) org-glance-cache--context-receipts)
          (org-glance-cache--compute-projection db live-only)
        (let* ((version (caar (sqlite-select db "PRAGMA data_version")))
               (held (if live-only (org-glance-cache--reader-live-projection reader)
                       (org-glance-cache--reader-projection reader))))
          (unless (equal version (car held))
            (setq held nil)
            (if live-only
                (setf (org-glance-cache--reader-live-projection reader) nil)
              (setf (org-glance-cache--reader-projection reader) nil))
            (let ((rows (org-glance-cache--compute-projection db live-only)))
              (setq held (list version org-glance-cache--generation-dependent-read rows)))
            (if live-only
                (setf (org-glance-cache--reader-live-projection reader) held)
              (setf (org-glance-cache--reader-projection reader) held)))
          (when (cadr held)
            (setq org-glance-cache--generation-dependent-read t))
          (org-glance-cache--copy-projection (nth 2 held)))))))

(defvar org-glance-cache:projection-progress nil
  "Optional callback receiving the row group, processed count and total.")

(defun org-glance-cache--map-projection (group decode rows)
  "Apply DECODE to ROWS, reporting progress within GROUP in batches."
  (if (null org-glance-cache:projection-progress)
      (mapcar decode rows)
    (let ((total (length rows)) (done 0))
      (mapcar (lambda (row)
                (when (zerop (logand done 127))
                  (funcall org-glance-cache:projection-progress group done total))
                (cl-incf done)
                (funcall decode row))
              rows))))

(cl-defun org-glance-cache--compute-projection (db &optional live-only)
  "Compute DB's committed metadata, restricted to logical rows for LIVE-ONLY."
  (let* ((classify org-glance-cache--classification-settings)
         (families (sqlite-select db "SELECT logical_id,state FROM headline_family"))
         (states (make-hash-table :test #'equal :size (length families)))
         (projected
          (delq nil
                (org-glance-cache--map-projection
                 'versions (lambda (row) (org-glance-cache--decode-metadata (car row)))
                 (sqlite-select
                  db
                  (concat "SELECT "
                          (cond (classify org-glance-cache--classified-projection)
                                (live-only "record_payload")
                                (t org-glance-cache--projection-record))
                          (if classify org-glance-cache--classified-projection-from
                            " FROM headline_projection")
                          " WHERE " org-glance-cache--visible-family-projection
                          (if live-only
                              " AND role IN ('current','recovery') GROUP BY logical_id HAVING count(*)=1 ORDER BY logical_id"
                            " AND role IN ('current','conflict','recovery','rejected') ORDER BY logical_id,event_id"))))))
         (family-rows (make-hash-table :test #'equal :size (length projected)))
         (ordinary (org-glance-cache--ordinary-rows db))
         (ordinary-ids (make-hash-table :test #'equal :size (length ordinary))))
    (dolist (family families)
      (puthash (car family) (cadr family) states))
    (dolist (metadata projected)
      (let ((id (org-glance-headline-metadata:id metadata)))
        (unless (gethash id family-rows)
          (puthash id metadata family-rows))))
    (append
     (delq nil
           (org-glance-cache--map-projection
            'headlines
            (lambda (row)
              (let* ((id (car row))
                     (state (gethash id states))
                     (family (gethash id family-rows)))
                (puthash id t ordinary-ids)
                (cond
                 ((equal state "deleted") nil)
                 ((and classify family) family)
                 (family
                  (org-glance-graph--prefer-family-metadata
                   family (org-glance-cache--decode-metadata (cadr row))))
                 ((and state (or live-only (not (equal state "empty")))) nil)
                 (t (org-glance-cache--decode-ordinary-metadata id (cadr row))))))
            ordinary))
     (cl-remove-if
      (lambda (metadata)
        (let ((id (org-glance-headline-metadata:id metadata)))
          (or (gethash id ordinary-ids) (equal (gethash id states) "deleted"))))
      projected))))

(cl-defun org-glance-cache:headlines (graph)
  "Return GRAPH's searchable metadata as a fresh list of read-only structs.
Serve the last committed rows during configuration reconciliation.
Wait for pending reconciliation before confirming a current empty projection."
  (let ((rows (org-glance-cache--read-verified-projection graph)))
    (if (eq rows :configuration-stale)
        (progn
          (message "org-glance: last committed headline index is empty; see M-x org-glance-cache-status")
          nil)
      rows)))

(defun org-glance-cache--read-verified-projection (graph &optional live-only)
  "Read GRAPH's projection, verifying emptiness in the LIVE-ONLY scope."
  (let ((select (lambda (db)
                  (or (org-glance-cache--read-projection db live-only)
                      (and org-glance-cache--reader-configuration-stale
                           :configuration-stale)))))
    (or (org-glance-cache--read-searchable-once graph select)
        (unless org-glance-cache--staging-path
          (org-glance-cache--resolve-empty-projection graph select live-only)))))

(defun org-glance-cache--read-searchable-once (graph select)
  "Read SELECT from GRAPH, treating SQLite failures as a stale projection."
  (condition-case nil
      (org-glance-cache--read-db graph select nil t)
    (sqlite-error nil)))

(defun org-glance-cache:live-headlines (graph)
  "Return GRAPH's logical metadata after verifying or repairing an empty index."
  (let ((rows (org-glance-cache--read-verified-projection graph t)))
    (unless (eq rows :configuration-stale) rows)))

(defun org-glance-cache--expected-logical-projection-p (db)
  "Return non-nil if DB's verified family evidence implies a logical address."
  (let ((families (make-hash-table :test #'equal)))
    (dolist (row (sqlite-select
                  db
                  "WITH parents AS (
  SELECT DISTINCT e.logical_id, p.value AS event_id
  FROM headline_event e, json_each(e.parents_json) p
  WHERE e.kind IN ('snapshot-published','tombstone-published')
), rejected AS (
  SELECT DISTINCT e.logical_id, t.value AS event_id
  FROM headline_event e, json_each(e.targets_json) t
  WHERE e.kind='leaves-rejected'
), leaves AS (
  SELECT o.logical_id, o.event_id, o.payload_state, r.event_id IS NOT NULL AS rejected
  FROM headline_payload_observation o
  LEFT JOIN parents p USING(logical_id,event_id)
  LEFT JOIN rejected r USING(logical_id,event_id)
  WHERE p.event_id IS NULL
)
SELECT f.logical_id, f.state, l.event_id, l.payload_state, l.rejected
FROM headline_family f LEFT JOIN leaves l USING(logical_id)
WHERE f.verified=1 AND f.reconciled_epoch IS NOT NULL"))
      (cl-destructuring-bind (id state event payload-state rejected) row
        (let ((family (or (gethash id families)
                          (puthash id (list state) families))))
          (when event
            (push (list event payload-state (eq rejected 1)) (cdr family))))))
    (catch 'expected
      (maphash
       (lambda (_ family)
         (when (= 1 (cl-count-if
                      (lambda (entry) (member (cdr entry) '("current" "recovery")))
                      (org-glance-cache--family-projection-roles (car family) (cdr family))))
           (throw 'expected t)))
       families)
      nil)))

(defun org-glance-cache--retained-census-row-p (family)
  "Return whether FAMILY carries accepted evidence without current proof."
  (and (eq (nth 2 family) 1) (null (nth 1 family))))

(defun org-glance-cache--empty-projection-current-p (graph &optional live-select)
  "Check GRAPH's empty projection against its source inventory.
LIVE-SELECT checks for actual or expected logical rows in the snapshot."
  (condition-case nil
      (and (if org-glance-cache-classify-on-read
               (org-glance-cache--directory-inventory-current-p graph t)
             (org-glance-cache--inventory-proof-current-p graph))
           (org-glance-cache--projection-coherent-p graph)
           (let* ((held (org-glance-cache--read-db
                         graph
                         (lambda (db)
                           (unless (and live-select
                                        (or (funcall live-select db)
                                            (org-glance-cache--expected-logical-projection-p db)))
                             (cons t
                                   (sqlite-select db "SELECT logical_id,reconciled_epoch,verified,state FROM headline_family ORDER BY logical_id"))))
                         nil t))
                  (families (cdr held))
                  (by-id (org-glance-cache--family-rows-by-id families)))
             (and (car held)
                  (or live-select
                      (cl-every (lambda (family)
                                  (or (org-glance-cache--retained-census-row-p family)
                                      (member (nth 3 family) '("empty" "deleted"))))
                                families))
                  (cl-every
                   (lambda (id)
                     (when-let* ((family (gethash id by-id)))
                       (or (org-glance-cache--retained-census-row-p family)
                           (let ((location (org-glance-graph--headline-location graph id)))
                             (org-glance-cache--inventory-current-p
                              family (org-glance-cache--location-inventory location id)
                              (when (org-glance-graph--split-location-p location)
                                (org-glance-cache--observation-inventory-proof
                                 (org-glance-cache--observe-split-family location id))))))))
                   (org-glance-cache--family-ids graph t)))))
    (sqlite-error nil)))

(defconst org-glance-cache--repair-failed-prefix "Automatic headline index repair failed")

(cl-defun org-glance-cache--resolve-empty-projection (graph select live-only)
  "Return SELECT's rows after verifying or rebuilding GRAPH's empty projection.
LIVE-ONLY allows verified families with only exact addresses."
  (unless (sqlite-available-p)
    (user-error "Headline search requires SQLite support in Emacs"))
  (let ((live-select (and live-only select)))
    (unless (org-glance-session:current-p (org-glance-graph:directory graph))
      (unless (org-glance-cache--empty-projection-current-p graph live-select)
        (user-error "Headline index needs verification by the newer Emacs session"))
      (cl-return-from org-glance-cache--resolve-empty-projection nil))
    (unless (and org-glance-cache-classify-on-read
                 (org-glance-cache--empty-projection-current-p graph live-select))
      (message "org-glance: checking headline index; waiting for reconciliation...")
      (org-glance-cache--wait-for-refresh graph)
      (or (org-glance-cache--read-searchable-once graph select)
          (unless (org-glance-cache--empty-projection-current-p graph live-select)
            (message "org-glance: rebuilding stale headline index...")
            (condition-case err
                (progn
                  (org-glance-cache:upgrade graph)
                  (or (org-glance-cache--read-db graph select nil t)
                      (unless (org-glance-cache--empty-projection-current-p graph live-select)
                        (org-glance-cache:recover graph)
                        (or (org-glance-cache--read-db graph select nil t)
                            (unless (org-glance-cache--empty-projection-current-p graph live-select)
                              (error "Rebuilt index could not verify its source families"))))))
              (error
               (user-error "%s: %s" org-glance-cache--repair-failed-prefix
                           (error-message-string err)))))))))

(cl-defun org-glance-cache--tag-candidates (db tags)
  "Return DB's committed candidates for TAGS, including possible authored tags."
  (let* ((tags (mapcar (lambda (tag) (downcase (format "%s" tag))) tags))
         (classify org-glance-cache--classification-settings)
         (family-clause
          (if classify
              (mapconcat
               #'identity
               (cl-loop for index from 1 to (length tags)
                        collect (format "(EXISTS (SELECT 1 FROM json_each(
                          CASE WHEN json_valid(payload) THEN payload END,'$.tags') WHERE lower(value)=?%d)
                          OR EXISTS (SELECT 1 FROM json_each(
                          CASE WHEN json_valid(payload) THEN payload END,'$._orgHeading[2]') WHERE lower(value)=?%d))"
                                        index index))
               " AND ")
            (mapconcat
             (lambda (_tag)
               "EXISTS (SELECT 1 FROM json_each(headline_projection.record_payload,'$.tags')
                WHERE lower(value)=?)")
             tags " AND ")))
         (tag-params (apply #'vector tags))
         (projected
          (sqlite-select
           db
           (if classify
               (concat "SELECT logical_id,role,record FROM (SELECT logical_id,role,event_id,"
                       org-glance-cache--classified-projection " AS record,"
                       "coalesce(org_headline.record,record_payload) AS payload"
                       org-glance-cache--classified-projection-from
                       " WHERE " org-glance-cache--visible-family-projection
                       " AND role IN ('current','conflict','recovery','rejected')) WHERE "
                       family-clause " ORDER BY logical_id,event_id")
             (concat "SELECT logical_id,role," org-glance-cache--projection-record
                     " FROM headline_projection WHERE " org-glance-cache--visible-family-projection
                     " AND role IN ('current','conflict','recovery','rejected') AND "
                     family-clause " ORDER BY headline_projection.logical_id,headline_projection.event_id"))
           tag-params))
         (ordinary (org-glance-cache--ordinary-rows
                    db tags (when classify
                              (cl-loop for (id role) in projected
                                       when (member role '("current" "recovery")) collect id))))
         (states (make-hash-table :test #'equal))
         (family-rows (make-hash-table :test #'equal))
         (ordinary-ids (make-hash-table :test #'equal))
         projected-metadata)
    (dolist (row (sqlite-select db "SELECT logical_id,state FROM headline_family"))
      (puthash (car row) (cadr row) states))
    (dolist (row projected)
      (when-let* ((metadata (org-glance-cache--decode-metadata (caddr row))))
        (when (and (member (cadr row) '("current" "recovery"))
                   (not (gethash (car row) family-rows)))
          (puthash (car row) metadata family-rows))
        (push metadata projected-metadata)))
    (setq projected-metadata (nreverse projected-metadata))
    (let ((ordinary-metadata
           (delq nil
                 (mapcar
                  (lambda (row)
                    (let* ((id (car row))
                           (state (gethash id states))
                           (family (gethash id family-rows)))
                      (puthash id t ordinary-ids)
                      (cond
                       ((equal state "deleted") nil)
                       (family family)
                       ((and state (not (equal state "empty"))) nil)
                       (t (org-glance-cache--decode-ordinary-metadata id (cadr row))))))
                  ordinary))))
      (append
       ordinary-metadata
       (cl-loop for metadata in projected-metadata
                for id = (org-glance-headline-metadata:id metadata)
                unless (or (gethash id ordinary-ids) (equal (gethash id states) "deleted"))
                collect metadata)))))

(defun org-glance-cache--read-tag-candidates (db tags)
  "Return DB's committed candidates selected by TAGS."
  (if org-glance-cache--classification-settings
      (org-glance-cache--classified-frame db tags
                                          (lambda (db) (org-glance-cache--tag-candidates db tags)))
    (org-glance-cache--tag-candidates db tags)))

(cl-defun org-glance-cache:headlines-for-filter (graph filter)
  "Return committed GRAPH Rows matching FILTER, preselecting tag candidates."
  (let* ((spec (org-glance-filter:normalize-spec filter))
         (tags (org-glance-filter:tags spec))
         (candidates
          (if tags
              (or (org-glance-cache--read-searchable-once
                   graph (lambda (db) (org-glance-cache--read-tag-candidates db tags)))
                  (org-glance-cache:headlines graph))
            (org-glance-cache:headlines graph))))
    (cl-remove-if-not (org-glance-filter:predicate spec) candidates)))

(defconst org-glance-cache--census-required-format
  "Overview context requires a complete cache census for %s")

(defun org-glance-cache--overview-observe (graph select)
  "Return SELECT's Rows and source declarations from one admitted GRAPH snapshot."
  (let* ((org-glance-cache--context-receipts (make-hash-table :test #'eq))
         (read-rows
          (lambda (db)
            (mapcar (lambda (metadata)
                      (let ((declarations (gethash metadata org-glance-cache--context-receipts :missing)))
                        (when (eq declarations :missing)
                          (error org-glance-cache--census-required-format
                                 (org-glance-headline-metadata:id metadata)))
                        (cons metadata declarations)))
                    (funcall select db)))))
    (or (org-glance-cache--read-searchable-once graph read-rows)
        (unless org-glance-cache--staging-path
          (org-glance-cache:headlines graph)
          (clrhash org-glance-cache--context-receipts)
          (org-glance-cache--read-db graph read-rows nil t)))))

(defun org-glance-cache:overview-rows (graph filter)
  "Return (METADATA . DECLARATIONS) candidates in one committed GRAPH frame.
FILTER preselects tags; the consumer resolves each Row's state predicate."
  (let ((tags (org-glance-filter:tags (org-glance-filter:normalize-spec filter))))
    (org-glance-cache--overview-observe
     graph (lambda (db) (if tags (org-glance-cache--read-tag-candidates db tags)
                         (org-glance-cache--read-projection db))))))

(defun org-glance-cache:overview-updates (graph ids)
  "Observe exact IDS and their contexts for a bounded Overview update in GRAPH.
Refuse Rows with incoming relation labels that require broader regeneration."
  (org-glance-cache--overview-observe
   graph
   (lambda (db)
     (unless (cl-some (lambda (id) (org-glance-cache--incoming-relations db id)) ids)
       (cl-remove-if-not #'org-glance-headline-metadata?
                         (mapcar (lambda (id) (org-glance-cache--headline db id)) ids))))))

(cl-defun org-glance-cache--ordinary-headline (db id)
  "Return ordinary compatibility-WAL ID from DB, or nil."
  (when-let* ((row (car (sqlite-select
                         db
                         "SELECT org_headline.record FROM org_headline JOIN headline USING(id) WHERE headline.org_id=? ORDER BY headline.rowid LIMIT 1"
                         (vector id)))))
    (org-glance-cache--decode-ordinary-metadata id (car row))))

(defun org-glance-cache--row-address (id)
  "Return ID's logical and event components as SQL parameters, or nil."
  (when-let* ((slash (string-search "/" id)))
    (vector (substring id 0 slash) (substring id (1+ slash)))))

(defun org-glance-cache--logical-family-rows (db id &optional shadow)
  "Return at most two logical rows for ID in DB, with family state.
SHADOW admits an ordinary row for the exact current event and digest."
  (sqlite-select
   db
   (concat "SELECT state,revived,"
           (if shadow
               (concat (if org-glance-cache--classification-settings
                           org-glance-cache--classified-logical-projection
                         "coalesce(org_headline.record,record_payload)")
                       ",org_headline.record IS NOT NULL")
             (if org-glance-cache--classification-settings
                 org-glance-cache--identified-logical-payload
               "record_payload"))
           " FROM headline_family LEFT JOIN headline_projection
ON headline_projection.logical_id=headline_family.logical_id
AND NOT (headline_family.verified=1 AND headline_family.reconciled_epoch IS NULL)
AND role IN ('current','recovery')"
           (when shadow
             (concat " LEFT " org-glance-cache--exact-shadow-join
                     (when org-glance-cache--classification-settings
                       org-glance-cache--classified-shadow-integrity)))
           " WHERE headline_family.logical_id=? LIMIT 2")
   (vector id)))

(cl-defun org-glance-cache:family-headline (graph id &optional compatibility)
  "Return ID's (STATE REVIVED METADATA) in GRAPH.
METADATA is the sole current/recovery Row, or nil for ambiguity or absence.
COMPATIBILITY allows that Row's exact ordinary shadow and appends its flag."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (if-let* ((rows (org-glance-cache--logical-family-rows db id compatibility)))
         (let* ((row (car rows))
                (sole (and (null (cdr rows)) (caddr row)))
                (result (list (car row) (eq 1 (cadr row))
                              (and sole (org-glance-cache--decode-metadata sole)))))
           (if compatibility
               (nconc result (list (and sole (eq 1 (nth 3 row)))))
             result))
       (when-let* ((ordinary (and compatibility (org-glance-cache--ordinary-headline db id))))
         (list nil nil ordinary t))))
   nil t))

(cl-defun org-glance-cache--headline (db id)
  "Return ID's effective Row from the committed DB snapshot."
  (let* ((address (org-glance-cache--row-address id))
         (exact (and address
                     (car (sqlite-select
                           db
                           (concat "SELECT " org-glance-cache--identified-projection-record
                                   " FROM headline_projection WHERE logical_id=? AND event_id=? AND role IN ('current','conflict','recovery','rejected') LIMIT 1")
                           address)))))
    (if exact
        (org-glance-cache--decode-metadata (car exact))
      (let* ((family (car (sqlite-select
                          db "SELECT state,verified=1 AND reconciled_epoch IS NULL FROM headline_family WHERE logical_id=?"
                          (vector id))))
             (classify org-glance-cache--classification-settings)
             (ordinary (unless (and classify family)
                         (org-glance-cache--ordinary-headline db id)))
             (projected-rows
              (and family (not (eq 1 (cadr family)))
                   (sqlite-select
                    db
                    (if classify
                        (concat "SELECT " org-glance-cache--classified-projection
                                org-glance-cache--classified-projection-from
                                " WHERE logical_id=? AND role IN ('current','recovery') ORDER BY event_id")
                      "SELECT record_payload FROM headline_projection WHERE logical_id=? AND role IN ('current','recovery') ORDER BY event_id")
                    (vector id))))
             (projected
              (and (= 1 (length projected-rows))
                   (org-glance-cache--decode-metadata (caar projected-rows)))))
        (cond
         ((equal (car family) "deleted") 'tombstone)
         (projected (org-glance-graph--prefer-family-metadata projected ordinary))
         (family nil)
         (t ordinary))))))

(cl-defun org-glance-cache:headline (graph id)
  "Return ID from GRAPH's committed projection, `tombstone', or nil."
  (org-glance-cache--read-db graph (lambda (db) (org-glance-cache--headline db id)) nil t))

(cl-defun org-glance-cache:conflict-headlines (graph id)
  "Return GRAPH's exact version metadata for ID's conflicting branches."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (delq nil
           (mapcar (lambda (row)
                     (org-glance-cache--decode-metadata (car row)))
                   (sqlite-select
                    db
                    (concat "SELECT " org-glance-cache--projection-record
                            " FROM headline_projection WHERE logical_id=? AND role='conflict' ORDER BY event_id")
                    (vector id)))))
   nil t))

(cl-defun org-glance-cache:logical-id (graph id)
  "Return the logical headline ID addressed by known event Row ID in GRAPH."
  (or (when-let* ((address (org-glance-cache--row-address id)))
        (org-glance-cache--read-db
         graph
         (lambda (db)
           (caar (sqlite-select
                  db
                  "SELECT logical_id FROM headline_event WHERE logical_id=? AND event_id=? LIMIT 1"
                  address)))))
      id))

(defun org-glance-cache--historical-payload-readable-p (graph id event path digest)
  "Verify and parse GRAPH's historical EVENT for ID at PATH with DIGEST."
  (condition-case nil
      (let ((payload (org-glance-version--read-payload path)))
        (and (equal (org-glance-version--payload-digest payload) digest)
             (org-glance-cache--version-metadata
              graph id (make-org-glance-version :id event :kind 'snapshot)
              (org-glance-version--payload-contents payload))))
    (error nil)))

(defun org-glance-cache--direct-split-payload-p (path)
  "Return non-nil when PATH still names a direct, regular Snapshot."
  (and path (not (file-symlink-p path)) (file-regular-p path)
       (equal path (file-truename path))))

(cl-defun org-glance-cache:material-state (graph id &optional version)
  "Return committed material state for logical ID in GRAPH.
VERSION selects an exact source.  Return its path, digest, creation time,
producer, candidate eligibility and structural frontier in one pinned read.
Verify and parse an exact historical source that has no projected record."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (let* ((family (car (sqlite-select
                         db
                         "SELECT state,current_version_id,verified,reconciled_epoch FROM headline_family WHERE logical_id=?"
                         (vector id))))
            (selected (or version (and (nth 3 family) (cadr family))))
            (split (org-glance-cache--split-inventory-p (nth 3 family)))
            (source (car (sqlite-select
                          db
                          "SELECT observation.path,event.payload_digest,event.created,event.producer,observation.payload_state,(SELECT role FROM headline_projection AS projection WHERE projection.logical_id=event.logical_id AND projection.event_id=event.event_id) FROM headline_event AS event LEFT JOIN headline_payload_observation AS observation USING(logical_id,event_id) WHERE event.logical_id=? AND event.event_id=?"
                          (vector id selected))))
            (exact-path (when (car source)
                          (org-glance-version:resolve-source-path (car source))))
            (legacy (and (or (not family) (equal "empty" (car family)))
                         (car (sqlite-select
                               db
                               "SELECT org_headline.path,org_headline.digest FROM org_headline JOIN headline USING(id) WHERE headline.org_id=? ORDER BY headline.rowid LIMIT 1"
                               (vector id)))))
            (events (sqlite-select
                     db
                     "SELECT event_id,parents_json FROM headline_event WHERE logical_id=? AND kind IN ('snapshot-published','tombstone-published') ORDER BY event_id"
                     (vector id)))
            (parents (make-hash-table :test #'equal)))
       (dolist (event events)
         (mapc (lambda (parent) (puthash parent t parents))
               (json-parse-string (cadr event) :array-type 'list)))
       (if legacy
           (let ((root (org-glance-version:legacy-id id (cadr legacy))))
             (when (or (not version) (equal root version))
               (list :state "live" :verified t :available t :candidate t
                     :path (car legacy) :digest (cadr legacy) :version root
                     :created "1970-01-01T00:00:00Z" :producer "legacy"
                     :frontier (list root))))
         (when family
           (list :state (car family) :verified (eq 1 (nth 2 family))
                 :read-only split
                 :version selected :path (or exact-path (car source)) :digest (nth 1 source)
                 :created (nth 2 source) :producer (nth 3 source)
                 :available (and (equal "available" (nth 4 source))
                                 (not (and exact-path (org-glance-version:purge-file-p exact-path)))
                                 (or (not split)
                                     (org-glance-cache--direct-split-payload-p exact-path))
                                 (or (nth 5 source)
                                     (not version)
                                     (org-glance-cache--historical-payload-readable-p
                                      graph id selected (or exact-path (car source)) (cadr source)))
                                 t)
                 :candidate (and (member (nth 5 source) '("current" "conflict")) t)
                 :frontier (cl-loop for event in events
                                    unless (gethash (car event) parents)
                                    collect (car event)))))))))

(cl-defun org-glance-cache--material-source (graph id)
  "Return ID's committed (PATH DIGEST) source from GRAPH, or nil."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (or
      (when-let* ((address (org-glance-cache--row-address id)))
        (car
         (sqlite-select
          db
          "SELECT observation.path,event.payload_digest,family.reconciled_epoch FROM headline_projection AS projection JOIN headline_family AS family USING(logical_id) JOIN headline_event AS event ON event.logical_id=projection.logical_id AND event.event_id=projection.event_id JOIN headline_payload_observation AS observation ON observation.logical_id=event.logical_id AND observation.event_id=event.event_id WHERE projection.logical_id=? AND projection.event_id=? AND projection.role IN ('current','conflict','recovery','rejected') AND family.verified=1 AND observation.payload_state='available'"
          address)))
      (car
       (sqlite-select
        db
        "SELECT observation.path,event.payload_digest,family.reconciled_epoch FROM headline_family AS family JOIN headline_event AS event ON event.logical_id=family.logical_id AND event.event_id=family.current_version_id JOIN headline_payload_observation AS observation ON observation.logical_id=event.logical_id AND observation.event_id=event.event_id WHERE family.logical_id=? AND family.state='live' AND family.verified=1 AND family.reconciled_epoch IS NOT NULL AND observation.payload_state='available'"
        (vector id)))
      (car
       (sqlite-select
        db
        "SELECT org_headline.path,headline.digest FROM org_headline JOIN headline USING(id) WHERE headline.org_id=? AND NOT EXISTS (SELECT 1 FROM headline_family WHERE logical_id=?) ORDER BY headline.rowid LIMIT 1"
        (vector id id)))))))

(defun org-glance-cache--material-location (graph id)
  "Return the current source path and committed digest for ID in GRAPH."
  (when-let* ((row (org-glance-cache--material-source graph id))
              (path (org-glance-version:resolve-source-path (car row)))
              ((not (org-glance-version:purge-file-p path)))
              ((if (org-glance-cache--split-inventory-p (nth 2 row))
                   (org-glance-cache--direct-split-payload-p path)
                 (file-exists-p path))))
    (cons path (cadr row))))

(cl-defun org-glance-cache:material-path (graph id)
  "Return ID's digest-verified Snapshot path from GRAPH's committed cache.
Logical IDs require a live current source; exact Row IDs select a readable
projected version.  Return nil for absent, ambiguous or damaged sources."
  (when-let* ((location (org-glance-cache--material-location graph id))
              (path (car location))
              (expected (cdr location))
              ((stringp expected))
              ((equal expected (org-glance-cache--file-digest path))))
    path))

(cl-defun org-glance-cache:material-content (graph id)
  "Return ID's digest-verified Snapshot contents from GRAPH, or nil.
Logical IDs select the current source; exact Row IDs select their version."
  (when-let* ((location (org-glance-cache--material-location graph id))
              (payload (org-glance-version--read-payload (car location)))
              ((equal (cdr location) (org-glance-version--payload-digest payload))))
    (copy-sequence (org-glance-version--payload-text payload))))

(defun org-glance-cache--incoming-relations (db id)
  "Return indexed (SOURCE-ID . KIND) relations targeting ID in snapshot DB."
  (mapcar
   (lambda (row) (cons (car row) (cadr row)))
   (sqlite-select
    db
    "SELECT DISTINCT source.org_id,edge.kind FROM headline AS target JOIN edge ON edge.dst=target.id JOIN headline AS source ON edge.src=source.id WHERE target.org_id=? ORDER BY source.org_id,edge.kind"
    (vector id))))

(cl-defun org-glance-cache:incoming-relations (graph id)
  "Return indexed (SOURCE-ID . KIND) relations targeting ID in GRAPH."
  (org-glance-cache--read-db graph (lambda (db) (org-glance-cache--incoming-relations db id))))

(defun org-glance-cache--compute-authority (db)
  "Return DB's data version and committed authority."
  (let* ((rows (sqlite-select
                db
                "SELECT NULL,NULL,NULL,data_version,NULL FROM pragma_data_version
UNION ALL SELECT logical_id,state,current_version_id,revived,verified=1 AND reconciled_epoch IS NULL FROM headline_family
UNION ALL SELECT NULL,org_headline.record,headline.org_id,NULL,NULL FROM headline JOIN org_headline USING(id)
WHERE headline.id=headline.org_id
AND NOT EXISTS (SELECT 1 FROM headline_family WHERE logical_id=headline.org_id)"))
         version families revived retained headlines ordinary legacy)
    (dolist (row rows)
      (cond
       ((car row)
        (when (eq 1 (nth 3 row)) (push (car row) revived))
        (when (eq 1 (nth 4 row)) (push (car row) retained))
        (setcdr (cddr row) nil)
        (push row families))
       ((cadr row)
        (when-let* ((metadata (org-glance-cache--decode-ordinary-metadata (caddr row) (cadr row))))
          (push metadata legacy)))
       (t (setq version (nth 3 row)))))
    (dolist (row (sqlite-select
                  db
                  (concat "SELECT "
                          (if org-glance-cache--classification-settings
                              org-glance-cache--identified-projection-record
                            org-glance-cache--projection-record)
                          ",
org_headline.record IS NOT NULL,nullif(org_headline.record,record_payload)
FROM headline_projection LEFT " org-glance-cache--exact-shadow-join
                          (when org-glance-cache--classification-settings
                            org-glance-cache--classified-shadow-integrity)
                          " WHERE " org-glance-cache--visible-family-projection
                          " AND role IN ('current','conflict','recovery','rejected') ORDER BY logical_id,event_id")))
      (let ((family (org-glance-cache--decode-metadata (car row)))
            (shadow (caddr row)))
        (when family (push family headlines))
        (when-let* ((compatible (and (or family (null org-glance-cache--classification-settings))
                                     (eq 1 (cadr row))
                                     (if shadow (org-glance-cache--decode-metadata shadow)
                                       family))))
          (push compatible ordinary))))
    (cons version
          (append (list :families (nreverse families) :revived (nreverse revived)
                        :headlines (nreverse headlines) :retained (nreverse retained))
                  (when (or ordinary legacy)
                    (list :ordinary (nconc (nreverse ordinary) (nreverse legacy))))))))

(defun org-glance-cache--read-authority (db)
  "Return a fresh authority list held by DB's committed reader lease."
  (let* ((reader org-glance-cache--current-reader)
         (held (org-glance-cache--reader-authority reader))
         (settings org-glance-cache--classification-settings))
    (unless (and held (equal settings (cdar held))
                 (eql (caar (sqlite-select db "PRAGMA data_version")) (caar held)))
      (let ((snapshot (org-glance-cache--compute-authority db)))
        (setq held (list (cons (car snapshot) settings)
                         org-glance-cache--generation-dependent-read (cdr snapshot)))
        (setf (org-glance-cache--reader-authority reader) held)))
    (when (cadr held)
      (setq org-glance-cache--generation-dependent-read t))
    (let ((rows (copy-sequence (nth 2 held))))
      (setf (plist-get rows :families) (mapcar #'copy-sequence (plist-get rows :families)))
      (setf (plist-get rows :retained) (copy-sequence (plist-get rows :retained)))
      (dolist (field '(:revived :headlines :ordinary))
        (when-let* ((value (plist-get rows field)))
          (setf (plist-get rows field) (copy-sequence value))))
      rows)))

(cl-defun org-glance-cache:authority (graph)
  "Return GRAPH's family state, searchable projections and compatibility rows."
  (or (org-glance-cache--read-db graph #'org-glance-cache--read-authority nil t)
      (list :families nil :revived nil :headlines nil)))

(defconst org-glance-cache--status-family-limit 50
  "Maximum unresolved families displayed in one maintenance report.")

(defun org-glance-cache--status-read (graph query)
  "Read GRAPH's committed projection with QUERY and return state and value.
Open the existing database read-only without schema repair."
  (let* ((org-glance-cache--staging-path nil)
         (path (org-glance-cache:path graph))
         (wal (concat path "-wal"))
         (shm (concat path "-shm"))
         (wal-present (file-exists-p wal))
         (shm-present (file-exists-p shm))
         (stamp (org-glance-cache--path-stamp path)))
    (cond
     ((not stamp) (list :state 'missing))
     ((or (not (sqlite-available-p)) (not (eq wal-present shm-present)))
      (list :state 'unavailable))
     (t
      (condition-case nil
          (let* ((db (sqlite-open))
                 (uri (concat (org-glance-cache--legacy-uri path)
                              (unless wal-present "&immutable=1")))
                 (result
                  (unwind-protect
                      (progn
                        (sqlite-execute db "ATTACH DATABASE ? AS status" (vector uri))
                        (sqlite-execute db "PRAGMA query_only=ON")
                        (sqlite-execute db "BEGIN")
                        (let ((schema (caar (sqlite-select db "PRAGMA status.user_version"))))
                          (if (eql schema org-glance-cache:version)
                              (list :state 'available :schema schema :value (funcall query db))
                            (list :state 'unsupported :schema schema))))
                    (sqlite-close db))))
            (if (or wal-present
                    (and (equal stamp (org-glance-cache--path-stamp path))
                         (not (file-exists-p wal)) (not (file-exists-p shm))))
                result
              (list :state 'unavailable)))
        (sqlite-error (list :state 'unavailable)))))))

(defun org-glance-cache:status-problems (graph)
  "Return GRAPH's cache schema, receipts and bounded unresolved families.
Each family is (ID TITLE REASON).  Report availability separately."
  (let* ((result
          (org-glance-cache--status-read
           graph
           (lambda (db)
             (list :applied-epoch (org-glance-cache--read-rebuild-receipt db t)
                   :configuration (car (sqlite-select
                                        db "SELECT format,fingerprint FROM status.configuration_dependency WHERE singleton=1"))
                   :families (sqlite-select
              db
              "SELECT f.logical_id,
                COALESCE((SELECT h.title FROM status.headline h WHERE h.id=f.logical_id),
                         (SELECT json_extract(CASE WHEN json_valid(p.record_payload) THEN p.record_payload END,'$.title')
                          FROM status.headline_projection p WHERE p.logical_id=f.logical_id
                          ORDER BY p.role='recovery', p.event_id LIMIT 1), f.logical_id),
                CASE WHEN f.state='conflict' THEN 'Conflicting versions'
                     WHEN f.state='damaged' AND p.payload_state='missing' THEN 'Missing snapshot'
                     WHEN f.state='damaged' THEN 'Damaged snapshot'
                     WHEN f.verified<>1 OR f.reconciled_epoch IS NULL THEN 'Incomplete history'
                     ELSE 'No current snapshot' END
               FROM status.headline_family f
               LEFT JOIN status.headline_payload_observation p
                 ON p.logical_id=f.logical_id AND p.event_id=f.current_version_id
               WHERE f.verified<>1 OR f.reconciled_epoch IS NULL
                 OR f.state IN ('conflict','damaged','no-current')
               ORDER BY f.logical_id LIMIT ?"
              (vector (1+ org-glance-cache--status-family-limit)))))))
         (value (plist-get result :value))
         (families (plist-get value :families))
         (overflow (> (length families) org-glance-cache--status-family-limit)))
    (list :state (plist-get result :state) :schema (plist-get result :schema)
          :applied-epoch (plist-get value :applied-epoch)
          :configuration (plist-get value :configuration) :truncated overflow
          :families (if overflow (butlast families) families))))

(defun org-glance-cache:status-verification (graph &optional query)
  "Read GRAPH's committed verification evidence and optional QUERY on it."
  (condition-case nil
      (org-glance-cache--status-read
       graph
       (lambda (db)
         (list :extra (when query (funcall query db))
               :applied-epoch (org-glance-cache--read-rebuild-receipt db t)
               :projection (if (eq :coherent (org-glance-cache--projection-repairs-on-db db))
                               'coherent 'stale)
               :proof (org-glance-cache--inventory-proof-on-db db))))
    (json-error (list :state 'unavailable))))

(defun org-glance-cache:status-scheduler (graph &optional now)
  "Return GRAPH's scheduler state and local evidence as of NOW."
  (let* ((now (or now (float-time)))
         (root (org-glance-graph:directory graph))
         (registered (eq (gethash root org-glance-graph:list) graph))
         (owner (org-glance-session:status root))
         (active (cl-find-if-not (lambda (job) (memq (org-glance-job-kind job) '(check doctor)))
                                 (org-glance-job:active-runs root)))
         (inventory (and registered org-glance-cache--inventory-timer
                         (memq org-glance-cache--inventory-timer timer-list) t))
         (pilot (and registered (org-glance-change-log:pilot-p root)))
         (change-log (and pilot (equal root org-glance-cache--change-log-root)
                          org-glance-cache--change-log-timer
                          (memq org-glance-cache--change-log-timer timer-list) t))
         (cancelled (gethash graph org-glance-cache--refresh-cancelled-at))
         (failed (gethash graph org-glance-cache--refresh-failed-at))
         (requested (gethash graph org-glance-cache--refresh-requested-at))
         (prompt (and change-log (gethash graph org-glance-cache--refresh-prompt-retries)))
         (failure-backoff (and (not prompt) failed))
         (cancel-backoff (and cancelled (or (not failure-backoff) (>= cancelled failure-backoff))))
         (backoff (if cancel-backoff cancelled failure-backoff))
         (due (when-let* ((time (or backoff (and (not prompt) requested))))
                (+ time org-glance-cache-refresh-interval)))
         (state (cond ((eq (car owner) 'read-only) 'read-only)
                      (active 'running)
                      ((not registered) 'unobserved)
                      ((and backoff (< now due)) (if cancel-backoff 'cancelled 'failed))
                      ((or cancelled failed) 'retry-due)
                      ((not (or inventory change-log)) 'inactive)
                      ((and due (< now due)) 'waiting)
                      ((and inventory due (>= now (+ due org-glance-cache-notification-interval)))
                       'overdue)
                      (t 'idle))))
    (list :state state :owner owner :active (and active (org-glance-job-kind active))
          :active-trigger (and active (org-glance-job-trigger active))
          :decision (gethash graph org-glance-cache--refresh-decisions)
          :inventory inventory :change-log change-log :pilot pilot :not-before due
          :expected (and registered (not noninteractive) (not org-glance-cache--refresh-synchronously))
          :requested-at requested :cancelled-at cancelled :failed-at failed)))

(defun org-glance-cache:status-source-check (graph stamp)
  "Return GRAPH's last local source verification time for committed STAMP."
  (when (and (equal (gethash graph org-glance-cache--refresh-observations) stamp)
             (car stamp))
    (cl-loop for job in (org-glance-job:recent (org-glance-graph:directory graph))
             when (and (eq (org-glance-job-kind job) 'reconcile)
                       (memq (org-glance-job-outcome job) '(complete no-work)))
             return (org-glance-job-finished job))))

(defun org-glance-cache:status-local-operation-p (graph)
  "Return non-nil if GRAPH has an observable local maintenance operation."
  (or (memq graph org-glance-cache--rebuilds)
      (memq graph org-glance-cache--schema-repairs)
      (eq graph org-glance-cache--batch-refresh)
      (and org-glance-cache--staging-path
           (string-prefix-p (file-name-as-directory (org-glance-graph:cache-path graph))
                            org-glance-cache--staging-path))))

(defun org-glance-cache:status-history (graph id)
  "Return committed immutable History for ID in GRAPH with availability.
Each event is (EVENT KIND PAYLOAD-STATE CREATED)."
  (org-glance-cache--status-read
   graph
   (lambda (db)
     (sqlite-select
      db
      "SELECT e.event_id,e.kind,p.payload_state,e.created FROM status.headline_event e
       LEFT JOIN status.headline_payload_observation p USING(logical_id,event_id)
       WHERE e.logical_id=? ORDER BY e.created DESC,e.event_id DESC" (vector id)))))

(add-hook 'org-glance-graph-after-family-append-functions
          #'org-glance-cache--after-append)
(add-hook 'org-glance-graph-required-open-functions #'org-glance-cache--start-change-log)
(add-hook 'org-glance-graph-required-open-functions #'org-glance-cache--check-rebuild-on-open)
(add-hook 'org-glance-graph-after-open-functions #'org-glance-cache--refresh-on-open)
(add-hook 'org-glance-graph-after-open-functions
          #'org-glance-cache--start-inventory-timer)

(add-hook 'org-glance-graph-after-passive-open-functions #'org-glance-cache--start-inventory-timer)

(provide 'org-glance-cache)
;;; org-glance-cache.el ends here
