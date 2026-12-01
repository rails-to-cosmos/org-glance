;;; org-glance-cache.el --- Private local projection  -*- lexical-binding: t; -*-

;;; Commentary:
;; The rebuildable SQLite projection owned by org-glance.

;;; Code:

(declare-function org-glance--batch-worker-command "org-glance-core")
(declare-function org-glance-config:current "org-glance-config")
(declare-function org-glance-config:refresh "org-glance-config")
(declare-function org-glance-config:snapshot "org-glance-config")
(declare-function org-glance-config:cache-key "org-glance-config")
(defvar org-glance--reindex-processes)

(require 'cl-lib)
(require 'json)
(require 'org-glance-config-file)
(require 'org-glance-change-log)
(require 'sqlite)
(require 'url-util)

(require 'org-glance-graph)
(require 'org-glance-headline)
(require 'org-glance-filter)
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

(defconst org-glance-cache--projection-record
  "CASE WHEN role IN ('conflict','rejected') AND event_id IS NOT NULL AND json_valid(record_payload) THEN json_set(record_payload,'$.id',logical_id||'/'||event_id) ELSE record_payload END"
  "SQL expression giving searchable branches exact version addresses.")

(defcustom org-glance-cache-progress-step 25
  "Family interval between cache rebuild progress messages."
  :type 'natnum
  :group 'org-glance)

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
               (uri (concat "file:"
                            (mapconcat #'url-hexify-string
                                       (split-string legacy "/") "/")
                            "?mode=ro"))
               (db (sqlite-open (expand-file-name "reader.sqlite3" directory))))
          (unwind-protect
              (progn
                (sqlite-execute db "ATTACH DATABASE ? AS legacy" (vector uri))
                (when (= 6 (caar (sqlite-select db "PRAGMA legacy.user_version")))
                  (sqlite-execute db "VACUUM legacy INTO ?" (vector stage))
                  (sqlite-close db)
                  (setq db (sqlite-open stage))
                  (org-glance-cache--prepare db)
                  (org-glance-cache--transaction
                   db
                   (lambda ()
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
                     (dolist (row (sqlite-select db "SELECT logical_id FROM headline_family WHERE state NOT IN ('empty','deleted','departed') AND NOT EXISTS(SELECT 1 FROM headline_projection p WHERE p.logical_id=headline_family.logical_id)"))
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
  (condition-case err
      (prog1 (funcall thunk) (sqlite-commit db))
    (error (ignore-errors (sqlite-rollback db))
           (signal (car err) (cdr err)))))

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

(cl-defun org-glance-cache--read-db (graph fn &optional configuration-independent)
  "Call FN against GRAPH's committed cache, migrating an old schema once.
CONFIGURATION-INDEPENDENT permits maintenance probes without queuing refresh."
  (condition-case nil
      (org-glance-cache--read-db-once graph fn configuration-independent)
    (org-glance-cache-schema-stale
     (when (memq graph org-glance-cache--schema-repairs)
       (user-error "Cache schema remained incompatible after automatic migration"))
     (message "org-glance: preparing headline index; waiting for reconciliation...")
     (condition-case err
         (progn
           (let ((org-glance-cache--schema-repairs
                  (cons graph org-glance-cache--schema-repairs)))
             (org-glance-cache--wait-for-refresh graph)
             (org-glance-cache:upgrade graph))
           (org-glance-cache--read-db-once graph fn configuration-independent))
       (org-glance-storage-unsupported (signal (car err) (cdr err)))
       (error (user-error "Automatic cache schema migration failed: %s"
                          (error-message-string err)))))))

(defvar org-glance-cache--decoded-records nil
  "Serialized metadata shared within one committed read snapshot.")

(cl-defstruct (org-glance-cache--reader
               (:constructor org-glance-cache--make-reader))
  path identity db projection-version projection)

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

(defun org-glance-cache--call-reader (graph reader fn configuration-independent)
  "Call FN in READER's fresh GRAPH snapshot with CONFIGURATION-INDEPENDENT."
  (let* ((db (org-glance-cache--reader-db reader))
         (org-glance-cache--current-reader reader)
         (org-glance-cache--active-readers (cons db org-glance-cache--active-readers))
         (org-glance-cache--decoded-records (make-hash-table :test #'equal))
         (org-glance-cache--reader-configuration-stale nil)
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
                  (unless configuration-independent
                    (let* ((key (org-glance-config:cache-key graph))
                           (held (sqlite-select db "SELECT format,fingerprint FROM configuration_dependency WHERE singleton=1")))
                      (when (and (or key (and held (not (equal "" (cadar held)))))
                                 (not (equal held (list (list 1 (or key ""))))))
                        (when org-glance-cache--staging-path
                          (signal 'org-glance-cache-configuration-stale nil))
                        (setq org-glance-cache--reader-configuration-stale t))))
                  (funcall fn db)))
            (sqlite-commit db)
            (setq complete t)))
      (unless complete
        (ignore-errors (sqlite-rollback db))
        (org-glance-cache--retire-reader reader))
      (unless (memq reader org-glance-cache--readers)
        (ignore-errors (sqlite-close db)))
      (when (and complete org-glance-cache--reader-configuration-stale)
        (org-glance-cache:refresh-async graph t)))))

(cl-defun org-glance-cache--read-db-once (graph fn configuration-independent)
  "Call FN in GRAPH's fresh pinned read with CONFIGURATION-INDEPENDENT.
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
                  configuration-independent))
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

(cl-defun org-glance-cache--prepare-headline (graph metadata)
  "Prepare METADATA's compatibility projection from GRAPH."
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
         (row-id (org-glance-cache--row-id id path))
         (source (when (and (not receipt) (f-file? path))
                   (org-glance-version--read-payload path)))
         (contents (if receipt (org-glance-publication:contents receipt)
                     (and source (org-glance-version--payload-contents source))))
         (headline (and contents (org-glance-graph--parse-blob graph contents)))
         (facts (and headline (org-glance-headline--content-facts headline)))
         (digest (and contents (if version (org-glance-version:content-sha256 version)
                                 (org-glance-version--payload-digest source))))
         (content-hash (and headline (org-glance-headline:hash headline)))
         (record (plist-put
                  (org-glance-headline-metadata:serialize metadata)
                  :hash content-hash))
         (payload (and record contents (decode-coding-string
                                        (org-glance-cache--context-record record contents) 'utf-8 t))))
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

(cl-defun org-glance-cache--project (db graph metadata)
  "Project METADATA from GRAPH into DB."
  (org-glance-cache--apply-statements
   db (org-glance-cache--prepare-headline graph metadata)))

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

(cl-defun org-glance-cache--event-envelope (version)
  "Return VERSION as a canonical shared schema-2 event envelope."
  (let* ((kind (org-glance-version:kind version))
         (event (pcase kind
                  ('snapshot "snapshot-published")
                  ('tombstone "tombstone-published")
                  ('rejection "leaves-rejected")))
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
    (concat (json-serialize (append identity shape tail)) "\n")))

(cl-defun org-glance-cache--version-metadata (graph id version contents)
  "Parse VERSION's CONTENTS in GRAPH as logical ID metadata; return nil on error."
  (when (eq 'snapshot (org-glance-version:kind version))
    (condition-case nil
        (let* ((metadata (org-glance-headline:metadata*
                          (org-glance-graph--parse-blob graph contents)))
               (record (org-glance-headline-metadata:serialize metadata)))
          (org-glance-headline-metadata:deserialize (plist-put record :id id)))
      (error nil))))

(defvar org-glance-cache--known-payloads nil
  "Digest-guarded available payload states from a compatible cache snapshot.")

(defun org-glance-cache--read-known-payloads (graph ids)
  "Return available payload digests for IDS in GRAPH's current parser context."
  (let ((known (make-hash-table :test #'equal))
        (org-glance-cache--retain-new-readers nil))
    (condition-case nil
        (org-glance-cache--read-db
         graph
         (lambda (db)
           (when (org-glance-cache--configuration-current-on-db graph db)
             (dolist (row (sqlite-select
                           db
                           "SELECT p.logical_id,p.event_id,p.observed_digest FROM headline_payload_observation p JOIN headline_family f USING(logical_id) WHERE f.verified=1 AND p.payload_state='available' AND p.observed_digest IS NOT NULL AND p.logical_id IN (SELECT value FROM json_each(?))"
                           (vector (json-serialize (vconcat ids)))))
               (puthash (cons (car row) (cadr row)) (nth 2 row) known))))
         t)
      (error nil))
    known))

(cl-defun org-glance-cache--payload-observation
    (graph id version payload &optional (metadata-needed t))
  "Return VERSION's PAYLOAD state for ID in GRAPH and any needed metadata.
METADATA-NEEDED permits digest-guarded reuse for unchanged historical nodes."
  (let ((present (car payload))
        (contents (cdr payload)))
    (if (not present)
        (cons "missing" nil)
      (if (and (not metadata-needed) (org-glance-version:valid version)
               org-glance-cache--known-payloads
               (equal (org-glance-version:content-sha256 version)
                      (gethash (cons id (org-glance-version:id version))
                               org-glance-cache--known-payloads)))
          (cons "available" nil)
        (let ((metadata (org-glance-cache--version-metadata
                         graph id version contents)))
          (cond
           ((not metadata) (cons "unparseable" nil))
           ((org-glance-version:valid version) (cons "available" metadata))
           (t (cons "mismatch" metadata))))))))

(cl-defun org-glance-cache--inventory-event-ids (dir)
  "Return every event-directory name currently observable below DIR."
  (let ((versions (f-join dir "versions")))
    (when (file-directory-p versions)
      (org-glance-cache--observe-inventory-directory
       versions
       (lambda () (org-glance-version:inventory dir))))))

(cl-defun org-glance-cache--inventory-proof (event-ids)
  "Return a stable local inventory proof for EVENT-IDS."
  (secure-hash 'sha256 (mapconcat #'identity event-ids "\n")))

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

(cl-defstruct org-glance-cache--family-plan
  id inventory admitted fingerprint statements)

(cl-defun org-glance-cache--prepare-family
    (graph id &optional (inventory nil inventory-supplied-p))
  "Prepare ID's folded projection from GRAPH and optional INVENTORY."
  (let* ((org-glance-cache--known-payloads
          (or org-glance-cache--known-payloads
              (org-glance-cache--read-known-payloads graph (list id))))
         (dir (org-glance-graph:headline-data-path graph id))
         (observation (if inventory-supplied-p
                          (org-glance-version:observe dir id inventory)
                        (org-glance-version:observe dir id)))
         (inventory (org-glance-version-observation:inventory observation))
         (history (and (file-directory-p (f-join dir "versions"))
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
         (ordered (sort (copy-sequence history)
                        (lambda (a b) (string< (org-glance-version:id a)
                                               (org-glance-version:id b)))))
         (envelopes (mapcar #'org-glance-cache--event-envelope ordered))
         (fingerprint (secure-hash 'sha256
                                   (mapconcat #'identity envelopes "")))
         (inventory-proof (org-glance-cache--inventory-proof inventory))
         (admitted (mapcar #'org-glance-version:id history))
         (payload-observations (make-hash-table :test #'equal))
         statements
         (projected nil))
    (cl-labels ((emit (sql values) (push (list sql values) statements)))
      (emit "DELETE FROM headline_family WHERE logical_id=?" (vector id))
      (when history
        (emit
         "INSERT INTO headline_family(logical_id,state,current_version_id,family_fingerprint,reconciled_epoch,verified,revived) VALUES(?,?,?,?,?,?,?)"
         (vector id state current fingerprint inventory-proof 1 (if revived 1 0)))
        (dolist (version history)
          (let* ((event (org-glance-version:id version))
                 (version-kind (org-glance-version:kind version))
                 (kind (pcase version-kind
                         ('snapshot "snapshot-published")
                         ('tombstone "tombstone-published")
                         ('rejection "leaves-rejected")))
                 (parents (json-serialize
                           (apply #'vector (org-glance-version:parents version))))
                 (targets (json-serialize
                           (apply #'vector (org-glance-version:targets version))))
                 (observed (json-serialize
                            (apply #'vector
                                   (org-glance-version:observed-leaves version))))
                 (envelope (org-glance-cache--event-envelope version)))
            (emit
             "INSERT INTO headline_event(logical_id,event_id,kind,parents_json,targets_json,observed_leaves_json,payload_digest,producer,created,envelope) VALUES(?,?,?,?,?,?,?,?,?,?)"
             (vector id event kind parents targets observed
                     (org-glance-version:content-sha256 version)
                     (org-glance-version:producer version)
                     (org-glance-version:created version) envelope))
            (when (eq 'snapshot (org-glance-version:kind version))
              (let ((observation
                     (org-glance-cache--payload-observation
                      graph id version (gethash event payloads) (member event leaf-ids))))
                (when (member event leaf-ids)
                  (puthash event observation payload-observations))
                (emit
                 "INSERT INTO headline_payload_observation(logical_id,event_id,path,observed_digest,payload_state) VALUES(?,?,?,?,?)"
                 (vector id event
                         (org-glance-version:data-file dir event)
                         (and (equal "available" (car observation))
                              (org-glance-version:content-sha256 version))
                         (car observation)))))))
        (dolist (version leaves)
          (when (eq 'snapshot (org-glance-version:kind version))
            (let* ((event (org-glance-version:id version))
                   (observation (gethash event payload-observations))
                   (role (cond
                          ((member event rejected-ids) "rejected")
                          ((not (org-glance-version:valid version)) "recovery")
                          ((> (length candidate-ids) 1) "conflict")
                          (t "current")))
                   (metadata
                    (and (cdr observation)
                         (let ((record
                                (org-glance-headline-metadata:serialize
                                 (cdr observation))))
                           (unless (equal "available" (car observation))
                             (setq record (plist-put record :recovery
                                                     (car observation))))
                           (when (member role '("conflict" "rejected"))
                             (setq record (plist-put record :id
                                                     (concat id "/" event))))
                           (org-glance-headline-metadata:deserialize record))))
                   (payload (and metadata
                                 (decode-coding-string
                                  (org-glance-cache--context-record
                                   (org-glance-headline-metadata:serialize metadata)
                                   (cdr (gethash event payloads)))
                                  'utf-8 t))))
              (when payload
                (setq projected t)
                (emit
                 "INSERT INTO headline_projection(logical_id,event_id,role,source_digest,parser_contract,record_payload) VALUES(?,?,?,?,?,?)"
                 (vector id event role
                         (org-glance-version:content-sha256 version)
                         "org-glance:3" payload))))))
        (unless (or projected (member state '("deleted" "empty")))
          (let* ((observation (and sole
                                   (eq 'snapshot (org-glance-version:kind sole))
                                   (gethash (org-glance-version:id sole)
                                            payload-observations)))
                 (damage (or (car-safe observation) "unavailable"))
                 (metadata (make-org-glance-headline-metadata
                            :id id :title (format "%s — %s recovery" id damage)
                            :tags [] :recovery damage))
                 (payload (decode-coding-string
                           (org-glance-cache--context-record
                            (org-glance-headline-metadata:serialize metadata) "")
                           'utf-8 t)))
            (emit
             "INSERT INTO headline_projection(logical_id,event_id,role,source_digest,parser_contract,record_payload) VALUES(?,?,?,?,?,?)"
             (vector id nil "recovery" nil "org-glance:3" payload))))))
    (make-org-glance-cache--family-plan
     :id id :inventory inventory :admitted admitted :fingerprint fingerprint
     :statements (nreverse statements))))

(cl-defun org-glance-cache--apply-family (db plan &optional refresh)
  "Publish prepared family PLAN to DB after checking its retained events.
REFRESH observes source again when a concurrent commit may have superseded PLAN."
  (let* ((id (org-glance-cache--family-plan-id plan))
         (previous (sqlite-select
                    db "SELECT logical_id FROM headline_family WHERE logical_id=?"
                    (vector id)))
         (events (mapcar #'car (sqlite-select
                                db "SELECT event_id FROM headline_event WHERE logical_id=?"
                                (vector id))))
         (inventory (org-glance-cache--family-plan-inventory plan))
         (unobserved (cl-set-difference events inventory :test #'equal)))
    (when (and refresh unobserved)
      (setq plan (funcall refresh)
            inventory (org-glance-cache--family-plan-inventory plan)
            unobserved (cl-set-difference events inventory :test #'equal)))
    (if (and (null unobserved)
             (null (cl-set-exclusive-or
                    inventory (org-glance-cache--family-plan-admitted plan)
                    :test #'equal)))
        (org-glance-cache--apply-statements
         db (org-glance-cache--family-plan-statements plan))
      (let ((proof (org-glance-cache--inventory-proof inventory)))
        (if previous
            (sqlite-execute
             db "UPDATE headline_family SET reconciled_epoch=?,verified=0 WHERE logical_id=?"
             (vector proof id))
          (sqlite-execute
           db "INSERT INTO headline_family(logical_id,state,current_version_id,family_fingerprint,reconciled_epoch,verified,revived) VALUES(?,?,?,?,?,0,0)"
           (vector id "empty" nil
                   (org-glance-cache--family-plan-fingerprint plan) proof)))))))

(cl-defun org-glance-cache--project-family
    (db graph id &optional (inventory nil inventory-supplied-p))
  "Replace logical family ID's folded cache projection in DB for GRAPH."
  (org-glance-cache--apply-family
   db (if inventory-supplied-p
          (org-glance-cache--prepare-family graph id inventory)
        (org-glance-cache--prepare-family graph id))))

(cl-defun org-glance-cache--delete (db graph id)
  "Delete ID's source projection from GRAPH's DB."
  (ignore graph)
  (dolist (row (sqlite-select db "SELECT path FROM headline WHERE org_id=?" (vector id)))
    (sqlite-execute db "DELETE FROM source WHERE path=?" (vector (car row)))))

(cl-defun org-glance-cache--headlines (graph)
  "Return GRAPH's live compatibility-WAL metadata."
  (org-glance-graph--wal-headlines graph))

(cl-defun org-glance-cache--family-ids (graph &optional include-legacy)
  "Return family IDs in GRAPH's canonical one- or two-level layout.
Include legacy data.org roots when INCLUDE-LEGACY is non-nil."
  (let ((seen (make-hash-table :test #'equal)) ids)
    (cl-labels
        ((children (directory)
           (org-glance-cache--observe-inventory-directory
            directory
            (lambda ()
              (cl-remove-if-not
               (lambda (path) (and (file-directory-p path) (not (file-symlink-p path))))
               (when (file-directory-p directory)
                 (directory-files directory t directory-files-no-dot-files-regexp))))))
         (family-p (directory)
           (or (file-directory-p (f-join directory "versions"))
               (and include-legacy (file-regular-p (f-join directory "data.org")))))
         (admit (id)
           (when (gethash id seen)
             (error "org-glance: family %s exists in portable and local storage" id))
           (puthash id t seen)
           (push id ids)))
      (dolist (data (org-glance-graph:data-paths graph))
        (dolist (path (children data))
          (let* ((prefix (file-name-nondirectory path))
                 (short (and (<= (length prefix) 2) (family-p path))))
            (when short (admit prefix))
            (when (= (length prefix) 2)
              (dolist (leaf (children path))
                (unless (and short (equal "versions" (file-name-nondirectory leaf)))
                  (when (family-p leaf)
                    (admit (concat prefix (file-name-nondirectory leaf)))))))))))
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

(defvar org-glance-cache--observed-inventory-directories nil
  "Directory stamps accumulated by the current complete inventory.")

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
  "Return (t . PATHS) changed from BEFORE to AFTER below RELATIVE, or nil."
  (with-temp-buffer
    (let ((default-directory root))
      (when (= 0 (process-file "git" nil (current-buffer) nil
                               "diff" "--name-only" "-z"
                               before after "--" relative))
        (cons t (split-string (buffer-string) "\0" t))))))

(cl-defun org-glance-cache--family-id-from-git-path (data-relative path)
  "Return the family ID below DATA-RELATIVE named by Git PATH."
  (when (string-prefix-p (file-name-as-directory data-relative) path)
    (let* ((tail (string-remove-prefix
                  (file-name-as-directory data-relative) path))
           (parts (split-string tail "/" t))
           (versions (cl-position "versions" parts :test #'equal)))
      (when (memq versions '(1 2))
        (mapconcat #'identity (cl-subseq parts 0 versions) "")))))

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
                     data-relative)))
    (let ((ids (mapcar (apply-partially
                        #'org-glance-cache--family-id-from-git-path
                        data-relative)
                       (cdr diff))))
      (when (cl-every #'identity ids)
        (list :proof current :ids (sort (delete-dups ids) #'string<))))))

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

(cl-defun org-glance-cache--configuration-current-on-db (graph db)
  "Return non-nil when DB's Rows use GRAPH's current parsing dependencies."
  (equal (list (list 1 (or (org-glance-config:cache-key graph) "")))
         (sqlite-select db "SELECT format,fingerprint FROM configuration_dependency WHERE singleton=1")))

(cl-defun org-glance-cache--configuration-current-p (graph)
  "Return non-nil when GRAPH's committed cache uses its current configuration."
  (org-glance-cache--read-db
   graph (apply-partially #'org-glance-cache--configuration-current-on-db graph) t))

(defcustom org-glance-cache-refresh-wait-timeout 5
  "Maximum seconds to wait when an operation needs a refresh to finish."
  :type 'number
  :group 'org-glance)

(defun org-glance-cache--wait-for-refresh (graph)
  "Wait for GRAPH's current refresh to finish or signal a timeout."
  (let ((active (org-glance-cache--active-refresh graph)))
    (when (processp active)
      (with-timeout
          (org-glance-cache-refresh-wait-timeout
           (user-error "Cache reconciliation timed out; see M-x org-glance-cache-status"))
        (while (eq active (org-glance-cache--active-refresh graph))
          (accept-process-output active 0.1))))))

(cl-defun org-glance-cache--inventory-proof-current-p (graph)
  "Return non-nil when GRAPH's last directory-entry proof remains current."
  (unless (org-glance-cache--configuration-current-p graph)
    (cl-return-from org-glance-cache--inventory-proof-current-p nil))
  (let ((git-path (org-glance-cache--git-proof-path graph)))
    (if (f-exists? git-path)
        (when-let* ((held (org-glance-graph:cache-read
                           graph org-glance-cache--git-proof-name)))
          (equal held (org-glance-cache--clean-git-proof graph)))
      (when-let* ((proof
                   (or (gethash graph org-glance-cache--inventory-directory-proofs)
                       (let ((loaded (org-glance-cache--load-inventory-proof graph)))
                         (when loaded
                           (puthash graph loaded
                                    org-glance-cache--inventory-directory-proofs)
                           loaded)))))
        (org-glance-cache--directory-proof-current-p proof)))))

(cl-defun org-glance-cache--projection-coherent-p (graph)
  "Return non-nil when GRAPH's private projection is internally coherent."
  (= 1
     (or
      (org-glance-cache--read-db
       graph
       (lambda (db)
         (caar
          (sqlite-select
           db
           "SELECT NOT EXISTS (SELECT 1 FROM headline LEFT JOIN headline_family ON headline_family.logical_id=headline.org_id WHERE headline.org_id IS NOT NULL AND headline.id!=headline.org_id AND headline_family.logical_id IS NULL UNION ALL SELECT 1 FROM headline_family WHERE state NOT IN ('deleted','empty','departed') AND (verified!=1 OR NOT EXISTS (SELECT 1 FROM headline_projection WHERE headline_projection.logical_id=headline_family.logical_id AND headline_projection.parser_contract='org-glance:3')))"))) t)
      0)))

(cl-defun org-glance-cache--directory-proof-current-p (proof)
  "Return non-nil when every directory stamp in PROOF remains current."
  (cl-every (lambda (entry)
              (equal (cdr entry)
                     (org-glance-cache--path-stamp (car entry))))
            proof))

(cl-defun org-glance-cache--load-inventory-proof (graph)
  "Return GRAPH's persisted directory-entry proof."
  (condition-case nil
      (org-glance-cache--read-db
       graph
       (lambda (db)
         (mapcar
          (lambda (row)
            (cons (car row) (json-parse-string (cadr row) :array-type 'list)))
          (sqlite-select db "SELECT path,stamp FROM inventory_directory"))))
    (sqlite-error nil)))

(cl-defun org-glance-cache--persist-inventory-proof (graph proof)
  "Replace GRAPH's persisted directory-entry PROOF."
  (org-glance-cache--with-db
   graph
   (lambda (db)
     (org-glance-cache--transaction
      db
      (lambda ()
        (sqlite-execute db "DELETE FROM inventory_directory")
        (dolist (entry proof)
          (sqlite-execute
           db "INSERT INTO inventory_directory(path,stamp) VALUES(?,?)"
           (vector (car entry) (json-serialize (vconcat (cdr entry)))))))))))

(define-error 'org-glance-cache-census-changed "org-glance: source inventory changed before publication")

(cl-defun org-glance-cache--record-complete-inventory (graph thunk)
  "Call THUNK and retain GRAPH's stable directory-entry proof on success."
  (let ((org-glance-cache--collect-inventory-proof t)
        (org-glance-cache--observed-inventory-directories nil))
    (prog1 (funcall thunk)
      (let ((proof (delete-dups org-glance-cache--observed-inventory-directories)))
        (when org-glance-cache--staging-path
          (setq org-glance-cache--publication-check
                (lambda ()
                  (unless (org-glance-cache--directory-proof-current-p proof)
                    (signal 'org-glance-cache-census-changed nil)))))
        (puthash graph proof org-glance-cache--inventory-directory-proofs)
        (org-glance-cache--persist-inventory-proof graph proof)
        (org-glance-cache--with-db
         graph (lambda (db)
                 (sqlite-execute db "INSERT OR REPLACE INTO configuration_dependency VALUES(1,1,?)"
                                 (vector (or (org-glance-config:cache-key graph) "")))))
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

(cl-defun org-glance-cache--publish-on-connection (db stage version hook)
  "Publish STAGE on DB if its observed VERSION is unchanged, calling HOOK."
  (org-glance-cache--require-supported-version db)
  (org-glance-cache--validate-stage stage)
  (when hook (funcall hook))
  (unless (equal version (caar (sqlite-select db "PRAGMA data_version")))
    (error "org-glance: live generation changed before publication"))
  (when org-glance-cache--publication-check
    (funcall org-glance-cache--publication-check))
  (sqlite-execute db "ATTACH DATABASE ? AS cache_stage" (vector stage))
  (unwind-protect
      (progn
        (sqlite-execute db "PRAGMA foreign_keys=OFF")
        (org-glance-cache--transaction
         db
         (lambda ()
           (unless (equal version (caar (sqlite-select db "PRAGMA data_version")))
             (error "org-glance: live generation changed before publication"))
           (let ((objects
                  (sqlite-select
                   db "SELECT type,name,sql FROM cache_stage.sqlite_master WHERE sql IS NOT NULL AND name NOT LIKE 'sqlite_%' ORDER BY CASE type WHEN 'table' THEN 0 WHEN 'index' THEN 1 WHEN 'view' THEN 2 ELSE 3 END,name")))
             (dolist (object
                      (sqlite-select
                       db "SELECT type,name FROM main.sqlite_master WHERE type IN ('table','view','trigger') AND name NOT LIKE 'sqlite_%' ORDER BY CASE type WHEN 'trigger' THEN 0 WHEN 'view' THEN 1 ELSE 2 END"))
               (sqlite-execute
                db (format "DROP %s %s" (upcase (car object))
                           (org-glance-cache--quote-identifier (cadr object)))))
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
             (error "org-glance: published SQLite foreign-key failure")))))
    (sqlite-execute db "PRAGMA foreign_keys=ON")
    (sqlite-execute db "DETACH DATABASE cache_stage")))

(cl-defun org-glance-cache:publish-staged (live stage &optional hook)
  "Validate STAGE and publish its complete state transactionally into LIVE.
Call HOOK after validation and before publication when non-nil."
  (let ((db (sqlite-open live)))
    (unwind-protect
        (progn
          (org-glance-cache--require-supported-version db)
          (org-glance-cache--prepare db)
          (org-glance-cache--publish-on-connection
           db stage (caar (sqlite-select db "PRAGMA data_version")) hook))
      (sqlite-close db))))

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
        (sqlite-execute db "UPDATE rebuild_stage.headline_family SET verified=0"))
    (sqlite-execute db "DETACH DATABASE rebuild_stage")))

(cl-defun org-glance-cache--with-staged-generation (graph thunk &key fresh)
  "Build GRAPH's next generation with THUNK, then publish it.
With FRESH, retain only admitted family recovery evidence from the old cache."
  (if org-glance-cache--staging-path
      (funcall thunk)
    (let* ((live (org-glance-cache:path graph))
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
            (setq db (sqlite-open live))
            (org-glance-cache--require-supported-version db)
            (org-glance-cache--prepare db)
            (let ((org-glance-cache--publication-check nil)
                  (version
                   (caar (sqlite-select db "PRAGMA data_version"))))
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
                (org-glance-cache--publish-on-connection
                 db stage version org-glance-cache--recovery-publication-hook)
                (setq published t)
                (with-demoted-errors "org-glance: optional Git proof: %S"
                  (org-glance-cache--persist-git-proof graph))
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
  (org-glance-cache--with-db
   graph
   (lambda (db)
     (org-glance-cache--transaction
      db
      (lambda ()
        (sqlite-execute db "DELETE FROM source")
        (sqlite-execute db "UPDATE headline_family SET verified=0")
        (sqlite-execute db "DELETE FROM inventory_directory"))))))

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
     ((or (null version) (< version 10)) (org-glance-cache:recover graph))
     ((< version org-glance-cache:version)
      (org-glance-cache--with-staged-generation
       graph (lambda () (org-glance-cache--with-db graph #'ignore)))))))

(cl-defun org-glance-cache:recover (graph &optional prepare)
  "Rebuild GRAPH into a separate generation and publish it atomically.
Call PREPARE with the staged database after rebuilding the source rows."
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
         (org-glance-cache--clear-ordinary-projection graph)
         (org-glance-cache:refresh graph))
       (when prepare (org-glance-cache--with-db graph prepare)))))
  (when org-glance-cache--recovery-phase-hook
    (funcall org-glance-cache--recovery-phase-hook 'after-publication))
  (org-glance-graph--invalidate-cache graph))

(cl-defun org-glance-cache:rebuild (graph)
  "Rebuild GRAPH's private cache from canonical files with a fresh schema.
Retain admitted recovery evidence and publish atomically (invariant 35).
Return the number of searchable rows; leave the live cache intact on failure."
  (when org-glance-cache--staging-path
    (user-error "Cannot rebuild the cache inside a staged publication"))
  (let ((org-glance-cache--rebuilds (cons graph org-glance-cache--rebuilds)))
    (org-glance-graph--check-storage graph)
    (org-glance-cache--migrate graph)
    (org-glance-config:refresh graph)
    (let ((org-glance-version--observations nil)
          (org-glance-version--exhaustive-revalidation t)
          (org-glance-version--payloads nil)
          (org-glance-graph--parsed-blobs nil)
          (org-glance-cache--known-payloads (make-hash-table :test #'equal)))
      (prog1
          (org-glance-cache--with-staged-generation
           graph
           (lambda ()
             (org-glance-cache--reconcile-in-stage graph t :include-legacy t)
             (org-glance-cache--with-db
              graph (lambda (db) (length (org-glance-cache--compute-projection db)))))
           :fresh t)
        (org-glance-cache:close-readers graph)
        (org-glance-graph--invalidate-cache graph)))))

(cl-defun org-glance-cache--inventory-current-p (held family)
  "Return non-nil when HELD proves observed FAMILY is already projected."
  (let ((row (assoc (car family) held)))
    (and row
         (= 1 (or (nth 2 row) 0))
         (equal (org-glance-cache--inventory-proof (cdr family))
                (nth 1 row)))))

(cl-defun org-glance-cache--checkpoint-relative-path (graph path)
  "Return portable PATH relative to GRAPH, refusing unsafe source files."
  (let ((root (file-name-as-directory (org-glance-graph:directory graph)))
        (absolute (expand-file-name path)))
    (unless (and (f-file? absolute)
                 (not (file-symlink-p absolute))
                 (file-in-directory-p absolute root))
      (error "org-glance: checkpoint authority path is unsafe: %s" path))
    (file-relative-name absolute root)))

(cl-defun org-glance-cache:checkpoint-source-paths (graph)
  "Return GRAPH's exact verified authority paths for checkpoint admission.
Paths are sorted, distinct, relative to GRAPH, and exclude local cache state."
  (unless (org-glance-cache--inventory-proof-current-p graph)
    (error "org-glance: checkpoint requires a current source inventory"))
  (org-glance-cache--with-db
   graph
   (lambda (db)
     (when (sqlite-select
            db "SELECT logical_id FROM headline_family WHERE verified!=1 LIMIT 1")
       (error "org-glance: checkpoint requires every family to be verified"))
     (let ((paths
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
                 (org-glance-version:path
                  (org-glance-graph:headline-data-path graph (car row))
                  (cadr row))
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

(cl-defun org-glance-cache--report-progress
    (started phase completed total &optional (unit "families"))
  "Report cache rebuild PHASE and counts since STARTED.
COMPLETED and TOTAL count UNIT values."
  (message "org-glance: cache rebuild: %s (%d/%d %s, %s)"
           phase completed total unit (org-glance-cache--elapsed started)))

(cl-defun org-glance-cache--report-complete (started rebuilt total)
  "Report REBUILT of TOTAL families completed since STARTED."
  (message "org-glance: cache rebuild complete (%d/%d families rebuilt, %s)"
           rebuilt total (org-glance-cache--elapsed started)))

(cl-defun org-glance-cache--progress-point-p (completed total)
  "Return non-nil when COMPLETED of TOTAL merits a progress message."
  (or (= completed total)
      (= completed 0)
      (and (> org-glance-cache-progress-step 0)
           (= 0 (% completed org-glance-cache-progress-step)))))

(defvar org-glance-cache--change-log-seen (make-hash-table :test #'eq :weakness 'key)
  "Segment stamps covered by a queued change-log worker.")

(defun org-glance-cache--prepare-compatibility-append (graph touched)
  "Prepare the existing compatibility-WAL projection for TOUCHED ids."
  (let ((headlines (org-glance-cache--headlines graph))
        (prepared (make-hash-table :test #'equal))
        (touched-ids (make-hash-table :test #'equal)))
    (dolist (id touched) (puthash id t touched-ids))
    (dolist (metadata headlines)
      (let ((id (org-glance-headline-metadata:id metadata)))
        (when (gethash id touched-ids)
          (puthash id (org-glance-cache--prepare-headline graph metadata) prepared))))
    (cons headlines prepared)))

(defun org-glance-cache--owned-current-p (db publication)
  "Return non-nil when PUBLICATION is the verified current Snapshot in DB."
  (let ((version (org-glance-publication:version publication)))
    (sqlite-select db
     "SELECT 1 FROM headline_family f JOIN headline_projection p ON p.logical_id=f.logical_id AND p.event_id=f.current_version_id WHERE f.logical_id=? AND f.verified=1 AND f.state='live' AND p.role='current' AND p.event_id=? AND p.source_digest=?"
     (vector (org-glance-publication:id publication) (org-glance-version:id version)
             (org-glance-version:content-sha256 version)))))

(defun org-glance-cache--project-owned-compatibility (db graph id statements)
  "Publish exact compatibility STATEMENTS and update the edges affected by ID."
  (org-glance-cache--apply-statements db statements)
  (dolist (metadata (plist-get (org-glance-graph--ensure-cache graph) :live))
    (when (or (equal id (org-glance-headline-metadata:id metadata))
              (assoc id (org-glance-headline-metadata:relations metadata)))
      (org-glance-cache--project-edges db metadata))))

(cl-defun org-glance-cache--after-append (graph specs)
  "Apply GRAPH's appended SPECS to the private cache."
  (org-glance-graph--with-source-context
    (let* ((publication org-glance-graph--edit-publication)
           (exact (and publication (org-glance-publication:change-log publication)
                       (eq graph (org-glance-publication:graph publication))
                       (null (cdr specs)) (eq (car specs) (org-glance-publication:metadata publication))))
           (touched (mapcar (lambda (spec)
                              (if (org-glance-headline-metadata? spec)
                                  (org-glance-headline-metadata:id spec)
                                (plist-get spec :id)))
                            specs))
           (org-glance-cache--known-payloads
            (org-glance-cache--read-known-payloads graph touched))
           (families (mapcar (apply-partially #'org-glance-cache--prepare-family graph)
                             (delete-dups (copy-sequence touched))))
           (legacy (unless exact (org-glance-cache--prepare-compatibility-append graph touched)))
           (exact-statements (when exact (org-glance-cache--prepare-headline graph (car specs)))))
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (org-glance-cache--transaction
          db
          (lambda ()
            (when exact
              (dolist (family families) (org-glance-cache--apply-family db family)))
            (if (and exact-statements
                     (org-glance-cache--configuration-current-on-db graph db)
                     (org-glance-cache--owned-current-p db publication))
                (org-glance-cache--project-owned-compatibility db graph (car touched) exact-statements)
              (let ((prepared (or legacy (org-glance-cache--prepare-compatibility-append graph touched))))
                (org-glance-cache--project-compatibility-changes
                 db graph touched (car prepared) (cdr prepared))))
            (unless exact
              (dolist (family families) (org-glance-cache--apply-family db family))))))))))

(cl-defun org-glance-cache--project-compatibility-changes
    (db graph ids &optional headlines prepared)
  "Project compatibility IDS and affected edges into DB for GRAPH.
HEADLINES defaults to GRAPH's live compatibility-WAL metadata.
PREPARED holds compatibility statements already computed for each changed ID."
  (let ((live (or headlines (org-glance-cache--headlines graph)))
        (changed (delete-dups (copy-sequence ids)))
        (by-id (make-hash-table :test #'equal))
        (changed-ids (make-hash-table :test #'equal)))
    (dolist (id changed) (puthash id t changed-ids))
    (dolist (metadata live)
      (let ((id (org-glance-headline-metadata:id metadata)))
        (unless (gethash id by-id) (puthash id metadata by-id))))
    (dolist (id changed)
      (if-let* ((metadata (gethash id by-id)))
          (if prepared
              (org-glance-cache--apply-statements db (gethash id prepared))
            (org-glance-cache--project db graph metadata))
        (org-glance-cache--delete db graph id)))
    (dolist (metadata live)
      (when (or (gethash (org-glance-headline-metadata:id metadata) changed-ids)
                (cl-some (lambda (target) (gethash target changed-ids))
                         (org-glance-headline-metadata:relation-targets metadata)))
        (org-glance-cache--project-edges db metadata)))))

(defvar org-glance-cache--context-receipts nil
  "Query-local metadata identities paired with source TODO declarations.")

(defun org-glance-cache--context-record (record source)
  "Encode private RECORD with TODO declarations observed in exact SOURCE."
  (json-serialize
   (plist-put record :_orgTodo
              (vconcat (mapcar #'vconcat
                               (org-glance-tag-config:todo-declarations source))))))

(cl-defun org-glance-cache--decode-metadata (payload)
  "Decode metadata PAYLOAD once per committed read; return nil when malformed."
  (let ((cached (if org-glance-cache--decoded-records
                    (gethash payload org-glance-cache--decoded-records :missing)
                  :missing)))
    (if (not (eq cached :missing)) cached
      (let ((metadata
             (ignore-errors
               (let* ((record (json-parse-string payload :object-type 'plist))
                      (metadata (org-glance-headline-metadata:deserialize record)))
                 (when org-glance-cache--context-receipts
                   (puthash metadata
                            (if (vectorp (plist-get record :_orgTodo))
                                (mapcar (lambda (entry) (append entry nil))
                                        (append (plist-get record :_orgTodo) nil))
                              :missing)
                            org-glance-cache--context-receipts))
                 metadata))))
        (when org-glance-cache--decoded-records
          (puthash payload metadata org-glance-cache--decoded-records))
        metadata))))

(cl-defun org-glance-cache--family-metadata (db id)
  "Return ID's current immutable-family metadata from DB."
  (when-let* ((row (car (sqlite-select
                         db
                         "SELECT record_payload FROM headline_projection WHERE logical_id=? AND role='current' ORDER BY event_id LIMIT 1"
                         (vector id)))))
    (org-glance-cache--decode-metadata (car row))))

(cl-defun org-glance-cache--family-inbound-headlines (db ids)
  "Return current family metadata whose relations target IDS."
  (cl-delete-duplicates
   (delq nil
         (cl-loop
          for id in ids
          append
          (mapcar
           (lambda (row) (org-glance-cache--decode-metadata (car row)))
           (sqlite-select
            db
            "SELECT record_payload FROM headline_projection WHERE role='current' AND EXISTS (SELECT 1 FROM json_each(headline_projection.record_payload,'$.relations') WHERE json_extract(json_each.value,'$[0]')=?)"
            (vector id)))))
   :key #'org-glance-headline-metadata:id :test #'equal))

(cl-defun org-glance-cache--project-family-compatibility-changes (db graph ids)
  "Project changed immutable-family IDS and affected edges into DB."
  (let* ((changed (delete-dups (copy-sequence ids)))
         (metadata (delq nil (mapcar
                              (apply-partially
                               #'org-glance-cache--family-metadata db)
                              changed))))
    (dolist (id changed)
      (if-let* ((current
                 (cl-find id metadata
                          :key #'org-glance-headline-metadata:id
                          :test #'equal)))
          (org-glance-cache--project db graph current)
        (org-glance-cache--delete db graph id)))
    (dolist (current
             (cl-delete-duplicates
              (append metadata
                      (org-glance-cache--family-inbound-headlines db changed))
              :key #'org-glance-headline-metadata:id :test #'equal))
      (org-glance-cache--project-edges db current))))

(cl-defun org-glance-cache:refresh (graph)
  "Reconcile GRAPH's live headlines through a staged generation."
  (cond
   (org-glance-cache--staging-path
    (org-glance-cache--refresh-in-stage graph))
   ((org-glance-cache--inventory-proof-current-p graph)
    (message "org-glance: cache proof current (0 families rebuilt, 0.0s)"))
   (t (org-glance-cache--with-staged-generation
       graph (lambda () (org-glance-cache--refresh-in-stage graph))))))

(cl-defun org-glance-cache--refresh-in-stage (graph)
  "Reconcile GRAPH's live headlines into the private cache."
  (org-glance-graph--with-source-context
    (let ((started (float-time)))
      (if (org-glance-cache--inventory-proof-current-p graph)
          (message "org-glance: cache proof current (0 families rebuilt, %s)"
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
                  (rebuilt 0))
             (org-glance-cache--report-progress started "census" 0 total)
             (cl-loop for id in families
                      for completed from 1
                      do (push
                          (cons id (org-glance-cache--inventory-event-ids
                                    (org-glance-graph:headline-data-path graph id)))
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
                (let* ((held
                        (sqlite-select
                         db
                         "SELECT logical_id,reconciled_epoch,verified FROM headline_family"))
                       (changed
                        (if (not (org-glance-cache--configuration-current-on-db graph db)) observed
                          (cl-remove-if
                           (lambda (family)
                             (org-glance-cache--inventory-current-p held family))
                           observed)))
                       (changed-total (length changed)))
                  (org-glance-cache--report-progress
                   started "families" 0 changed-total)
                  (org-glance-cache--transaction
                   db
                   (lambda ()
                     (let ((live (mapcar #'org-glance-headline-metadata:id headlines)))
                       (dolist (row (sqlite-select db "SELECT headline.org_id,org_headline.path FROM org_headline JOIN headline USING(id)"))
                         (unless (member (car row) live)
                           (sqlite-execute db "DELETE FROM source WHERE path=?"
                                           (vector (cadr row))))))
                     (dolist (family changed)
                       (org-glance-cache--project-family
                        db graph (car family) (cdr family))
                       (cl-incf rebuilt)
                       (when (org-glance-cache--progress-point-p
                              rebuilt changed-total)
                         (org-glance-cache--report-progress
                          started "families" rebuilt changed-total)))
                     (org-glance-cache--report-progress
                      started "headlines" 0 headline-total "headlines")
                     (cl-loop for metadata in headlines
                              for completed from 1
                              do
                              (let* ((id (org-glance-headline-metadata:id metadata))
                                     (state
                                      (caar
                                       (sqlite-select
                                        db
                                        "SELECT state FROM headline_family WHERE logical_id=?"
                                        (vector id)))))
                                (when (or (null state)
                                          (member state '("live" "damaged")))
                                  (org-glance-cache--project db graph metadata)))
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

(cl-defun org-glance-cache:reconcile-families (graph ids)
  "Reconcile immutable family IDS into GRAPH's private projection."
  (org-glance-graph--with-source-context
    (let ((families (mapcar
                     (apply-partially #'org-glance-cache--prepare-family graph)
                     (delete-dups (copy-sequence ids)))))
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (org-glance-cache--transaction
          db
          (lambda ()
            (dolist (family families)
              (org-glance-cache--apply-family db family)))))))))

(cl-defun org-glance-cache:reconcile-inventory (graph &optional complete)
  "Reconcile GRAPH's family inventory in a staged generation.
COMPLETE forces observation of every family.  Return the folded family count."
  (org-glance-cache--with-staged-generation
   graph (lambda () (org-glance-cache--reconcile-in-stage graph complete))))

(cl-defun org-glance-cache--legacy-metadata (graph id)
  "Parse GRAPH's canonical legacy root for ID, refusing malformed content."
  (let* ((path (f-join (org-glance-graph:headline-data-path graph id) "data.org"))
         (payload (org-glance-version--read-payload path))
         (metadata (org-glance-headline:metadata*
                    (org-glance-graph--parse-blob
                     graph (org-glance-version--payload-contents payload)))))
    (org-glance-headline-metadata:deserialize
     (plist-put (org-glance-headline-metadata:serialize metadata) :id id))))

(cl-defun org-glance-cache--reconcile-in-stage
    (graph &optional complete &key include-legacy)
  "Reconcile immutable families whose inventory checkpoint changed in GRAPH.
COMPLETE forces a census when the local projection cannot trust a Git delta.
INCLUDE-LEGACY also reconstructs canonical legacy roots without WAL metadata.
Return the number of families folded."
  (org-glance-graph--with-source-context
    (setq complete (or complete (not (org-glance-cache--configuration-current-p graph))))
    (if-let* ((delta (and (not complete)
                          (org-glance-cache--clean-git-family-delta graph))))
        (let ((ids (plist-get delta :ids)))
          (message "org-glance: cache reconcile: clean Git delta (%d families)"
                   (length ids))
          (org-glance-cache:reconcile-families graph ids)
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
         (let* ((all (org-glance-cache--family-ids graph include-legacy))
                (legacy
                 (when include-legacy
                   (cl-remove-if
                    (lambda (id)
                      (file-directory-p
                       (f-join (org-glance-graph:headline-data-path graph id)
                               "versions")))
                    all)))
                (current (cl-set-difference all legacy :test #'equal))
                (legacy-metadata
                 (mapcar (apply-partially #'org-glance-cache--legacy-metadata graph)
                         legacy)))
           (org-glance-cache--with-db
            graph
            (lambda (db)
              (let* ((held (sqlite-select
                            db
                            "SELECT logical_id,reconciled_epoch,verified FROM headline_family"))
                     (ids (sort (delete-dups
                                 (append current (mapcar #'car held))) #'string<))
                     (observed
                      (mapcar
                       (lambda (id)
                         (cons id (org-glance-cache--inventory-event-ids
                                   (org-glance-graph:headline-data-path graph id))))
                       ids))
                     (changed
                      (if complete
                          observed
                        (cl-remove-if-not
                         (lambda (family)
                           (not (org-glance-cache--inventory-current-p held family)))
                         observed))))
                (org-glance-cache--transaction
                 db
                 (lambda ()
                   (dolist (family changed)
                     (org-glance-cache--project-family
                      db graph (car family) (cdr family)))
                   (dolist (metadata legacy-metadata)
                     (org-glance-cache--project db graph metadata))
                   (org-glance-cache--project-family-compatibility-changes
                    db graph (mapcar #'car changed))
                   (dolist (metadata legacy-metadata)
                     (org-glance-cache--project-edges db metadata))))
                (+ (length changed) (length legacy)))))))))))

(defvar org-glance-cache--inventory-timer nil
  "Timer that reconciles immutable inventories for open graphs.")

(defvar org-glance-cache--refresh-processes
  (make-hash-table :test #'eq :weakness 'key)
  "Cache worker for each live graph, including idle change-log workers.")

(defun org-glance-cache--active-refresh (graph)
  "Return GRAPH's worker if a refresh is in progress."
  (let ((process (gethash graph org-glance-cache--refresh-processes)))
    (when (and (processp process) (process-live-p process)
               (or (not (process-get process 'org-glance-cache-resident))
                   (process-get process 'org-glance-cache-refresh-active)))
      process)))

(defvar org-glance-cache--refresh-observations
  (make-hash-table :test #'eq :weakness 'key)
  "Last SQLite publication stamps announced to each live graph's consumers.")

(defvar org-glance-cache--refresh-requested-at
  (make-hash-table :test #'eq :weakness 'key)
  "Time of the latest queued cache refresh for each live graph.")

(defvar org-glance-cache--refresh-failed-at
  (make-hash-table :test #'eq :weakness 'key)
  "Time of the latest failed cache refresh for each live graph.")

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
  (org-glance--batch-worker-command
   (if (eq (org-glance-change-log:mode) 'legacy)
       'org-glance-cache:refresh-worker
     'org-glance-cache:refresh-service)
   (list (org-glance-graph:directory graph))))

(cl-defun org-glance-cache--reconcile-now (graph)
  "Bring GRAPH's cache generation current from authoritative families."
  (let ((org-glance-cache--retain-new-readers nil))
    (org-glance-cache--migrate graph)
    (if (file-exists-p (org-glance-cache:path graph))
        (progn
          (org-glance-cache:upgrade graph)
          (when-let* ((reason (org-glance-cache:needs-reconciliation-p graph)))
            (if (eq reason 'projection)
                (org-glance-cache:reconcile-inventory graph t)
              (org-glance-cache:reconcile-inventory graph))))
      (org-glance-cache:recover graph))))

(cl-defun org-glance-cache:needs-reconciliation-p (graph)
  "Return GRAPH's stale-cache reason, or nil when its proofs are current.
Return `projection' for unverified rows and `inventory' for stale proofs.
Use this maintenance check outside ordinary point reads (invariant 42)."
  (let ((current (org-glance-cache--inventory-proof-current-p graph)))
    (cond
     ((not (org-glance-cache--projection-coherent-p graph)) 'projection)
     ((not current) 'inventory))))

(cl-defun org-glance-cache:refresh-batch (directory)
  "Reconcile DIRECTORY once in the current noninteractive Emacs."
  (let* ((org-glance-graph-after-open-functions nil)
         (graph (org-glance-graph directory)))
    (if (file-exists-p (org-glance-cache:path graph))
        (progn
          (unless (org-glance-cache--configuration-current-p graph)
            (org-glance-cache--reconcile-now graph))
          (org-glance-graph:refresh-external graph)
          (org-glance-cache--reconcile-now graph))
      (prog1 (org-glance-cache--reconcile-now graph)
        (org-glance-graph:refresh-external graph)))))

(defvar org-glance-cache-after-peer-commit-functions nil
  "Functions called with a graph after change-log rows commit.")

(defvar org-glance-cache--change-log-publications (make-hash-table :test #'eq :weakness 'key)
  "Last peer row publication generation announced for each open graph.")

(defvar org-glance-cache--change-log-pending (make-hash-table :test #'eq :weakness 'key)
  "Time when each graph with pending change-log work can retry.")

(defvar org-glance-cache--pending-log-position nil
  "Last pending key inspected by the resident refresh process and its root.")

(defvar org-glance-cache--known-log-segments nil
  "Segment keys observed by the resident refresh process and their root.")

(defvar org-glance-cache--oversized-log-segments nil
  "Native file identities and bounded digests of reconciled oversized segments.")

(defvar org-glance-cache--next-safety-census (make-hash-table :test #'eq :weakness 'key)
  "Next due source census for each open change-log graph.")

(defvar org-glance-cache--safety-census-interval
  (let ((selected (getenv "GLANCE_TEST_CHANGE_LOG_CENSUS_MS")))
    (if (and selected (string-match-p "\\`[0-9]+\\'" selected))
        (/ (string-to-number selected) 1000.0)
      60.0))
  "Safety census interval in seconds for log-only delivery.")

(defvar org-glance-cache--request-census nil
  "Whether the next resident refresh should check authoritative inventory.")

(defun org-glance-cache--change-log-crash (phase)
  (when (equal (getenv "ORG_GLANCE_TEST_CHANGE_LOG_CRASH") phase)
    (signal-process (emacs-pid) 9)))

(defun org-glance-cache--log-event-kind (effect)
  (pcase effect ("put" 'snapshot) ("delete" 'tombstone)))

(defun org-glance-cache--log-family-locations (root id key)
  (let ((local (string-prefix-p "local/" key)))
    (cons (org-glance-change-log:family-path root (if local 'local 'portable) id)
          (org-glance-change-log:family-path root (if local 'portable 'local) id))))

(defun org-glance-cache--scoped-log-family (graph id key)
  (let* ((scope (if (string-prefix-p "local/" key) 'local 'portable))
         (family (org-glance-change-log:family-path (org-glance-graph:directory graph) scope id))
         (authority (ignore-errors (org-glance-graph:headline-data-path graph id))))
    (when (and authority (equal (file-truename family) authority))
      family)))

(defun org-glance-cache--verified-log-event (family id kind event)
  (cl-find-if (lambda (entry)
                (and (equal (org-glance-version:id entry) event)
                     (memq (org-glance-version:kind entry) kind)
                     (org-glance-version:valid entry)))
              (org-glance-version:history family id)))

(defun org-glance-cache--observe-move (graph key effect id event)
  (pcase-let* ((`(,named . ,other) (org-glance-cache--log-family-locations
                                  (org-glance-graph:directory graph) id key))
               (departure (if (equal effect "move-in") other named))
               (arrival (if (equal effect "move-in") named other)))
    (when (org-glance-change-log:path-absent-p departure)
      (cond
       ((and (equal effect "move-out") (org-glance-change-log:path-absent-p arrival))
        (list (list departure arrival) nil))
       ((and (equal (file-truename arrival)
                    (ignore-errors (org-glance-graph:headline-data-path graph id)))
             (org-glance-cache--verified-log-event arrival id '(snapshot tombstone) event))
        (list (list departure) arrival))))))

(defun org-glance-cache--prepare-move (graph key effect id event)
  (when-let* ((observation (org-glance-cache--observe-move graph key effect id event)))
    (list (car observation)
          (when (cadr observation) (org-glance-cache--prepare-family graph id)))))

(defun org-glance-cache--prepare-change-log-group (graph id key bytes offset records)
  "Prepare one family projection and the pending offsets for RECORDS."
  (org-glance-graph--with-source-context
    (let* ((effect (nth 1 (car records)))
           (movement (member effect '("move-in" "move-out")))
           (available (make-hash-table :test #'equal))
          (kind (org-glance-cache--log-event-kind (nth 1 (car records))))
          (move (when movement
                  (org-glance-cache--prepare-move graph key effect id (nth 3 (car records)))))
          ready pending)
      (when-let* ((family (and kind (org-glance-cache--scoped-log-family graph id key))))
        (dolist (event (org-glance-version:history family id))
          (when (and (eq (org-glance-version:kind event) kind)
                     (org-glance-version:valid event))
            (puthash (org-glance-version:id event) t available))))
      (dolist (record records)
        (let ((end (car record)))
          (if (or move (gethash (nth 3 record) available))
              (setq ready t)
            (push (cons end (decode-coding-string (substring bytes offset end) 'utf-8-unix))
                  pending))
          (setq offset end)))
      (cons (and ready (or move (org-glance-cache--prepare-family graph id)))
            (nreverse pending)))))

(defun org-glance-cache--projected-obligation-p (db graph id event)
  "Return non-nil when the queued local EVENT is covered by ID's current proof."
  (when-let* ((epoch (caar
                      (sqlite-select
                       db
                       "SELECT f.reconciled_epoch
FROM headline_family f JOIN headline_event e USING(logical_id)
JOIN headline_payload_observation p USING(logical_id,event_id)
WHERE f.logical_id=? AND f.verified=1 AND f.state='live'
AND e.event_id=? AND p.payload_state='available' AND p.observed_digest=e.payload_digest"
                       (vector id event)))))
    (equal epoch (org-glance-cache--inventory-proof
                  (org-glance-cache--inventory-event-ids
                   (org-glance-graph:headline-data-path graph id))))))

(defun org-glance-cache--apply-log-family (db graph id plan)
  (when (consp plan)
    (pcase-let ((`(,departures ,arrival) plan))
      (unless (cl-every #'org-glance-change-log:path-absent-p departures)
        (signal 'org-glance-cache-census-changed nil))
      (unless arrival
        (sqlite-execute db "UPDATE headline_family SET state='departed',current_version_id=NULL,reconciled_epoch=?,verified=0,revived=0 WHERE logical_id=?"
                        (vector (org-glance-cache--inventory-proof nil) id))
        (sqlite-execute db "UPDATE headline_projection SET role='departed' WHERE logical_id=?" (vector id)))
      (setq plan arrival)))
  (when plan
    (org-glance-cache--apply-family
     db plan (lambda () (org-glance-cache--prepare-family graph id))))
  (org-glance-cache--project-family-compatibility-changes db graph (list id))
  (org-glance-cache--advance-log-publication db))

(defun org-glance-cache--advance-log-publication (db)
  (sqlite-execute db "INSERT INTO change_log_publication VALUES(1,1) ON CONFLICT(singleton) DO UPDATE SET generation=generation+1"))

(defun org-glance-cache--pending-log-plan (graph key effect id event)
  (if (member effect '("move-in" "move-out"))
      (org-glance-graph--with-source-context
        (org-glance-cache--prepare-move graph key effect id event))
    (let* ((kind (org-glance-cache--log-event-kind effect))
         (family (and kind (org-glance-cache--scoped-log-family graph id key)))
         (version (and family (expand-file-name (concat "versions/" event "/") family))))
    (when (and version
               (file-regular-p (expand-file-name "meta.json" version))
               (or (eq kind 'tombstone)
                   (file-regular-p (expand-file-name "data.org" version))))
      (org-glance-graph--with-source-context
        (when (org-glance-cache--verified-log-event family id (list kind) event)
          (org-glance-cache--prepare-family graph id)))))))

(defun org-glance-cache--retry-log-row (db graph row)
  (pcase-let ((`(,key ,_ ,line ,_) row))
    (pcase (org-glance-change-log:pending-record line)
      (`(,effect ,id ,event)
       (when-let* ((plan (org-glance-cache--pending-log-plan graph key effect id event)))
         (when (org-glance-cache--transaction
                db (lambda ()
                     (when (org-glance-change-log:retire-pending db row)
                       (org-glance-cache--apply-log-family db graph id plan)
                       (org-glance-cache--change-log-crash "before")
                       t)))
           (org-glance-cache--change-log-crash "after")
           id))))))

(defun org-glance-cache--retry-log-pending (db graph directory)
  "Re-observe ready work in one pending page and return changed family IDs."
  (let* ((held (and (equal directory (car org-glance-cache--pending-log-position))
                    (cdr org-glance-cache--pending-log-position)))
         (page (org-glance-change-log:pending-page db (or held '("" 0 ""))))
         changed)
    (setq org-glance-cache--pending-log-position
          (when-let* ((last-row (car (last page))))
            (list directory (nth 0 last-row) (nth 1 last-row) (nth 3 last-row))))
    (dolist (row page)
      (condition-case problem
          (when-let* ((id (org-glance-cache--retry-log-row db graph row)))
            (push id changed))
        (error (message "org-glance: change-log observation remains pending at %s:%d: %s"
                        (car row) (cadr row) (error-message-string problem)))))
    changed))

(defun org-glance-cache--missing-log-cursors (db root keys)
  "Return held cursors whose keys are missing from the current discovery."
  (if (equal root (car org-glance-cache--known-log-segments))
      (cl-loop for key in (cl-set-difference (cdr org-glance-cache--known-log-segments)
                                            keys :test #'equal)
               for held = (org-glance-change-log:cursor db key)
               when held collect (cons key held))
    (cl-remove-if (lambda (entry) (member (car entry) keys))
                  (org-glance-change-log:cursors db))))

(defun org-glance-cache--change-log-reset-crash (phase)
  (when (equal (getenv "ORG_GLANCE_TEST_CHANGE_LOG_RESET_CRASH") phase)
    (signal-process (emacs-pid) 9)))

(defun org-glance-cache--recover-log-cursors (graph expired)
  "Reconcile GRAPH's source and retire EXPIRED in the staged publication."
  (let* ((previous-hook org-glance-cache--recovery-publication-hook)
         (org-glance-cache--recovery-publication-hook
          (lambda ()
            (when previous-hook (funcall previous-hook))
            (when expired (org-glance-cache--change-log-reset-crash "before")))))
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (org-glance-cache--reconcile-in-stage graph t :include-legacy t)
       (org-glance-cache--with-db
        graph
        (lambda (db)
          (org-glance-cache--transaction
           db (lambda ()
                (org-glance-change-log:reset-cursors db expired)
                (org-glance-cache--advance-log-publication db)))))))
    (when expired (org-glance-cache--change-log-reset-crash "after"))))

(defun org-glance-cache--change-log-safety-census (graph)
  (when-let* ((reason (org-glance-cache:needs-reconciliation-p graph)))
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (when (> (org-glance-cache--reconcile-in-stage graph (eq reason 'projection) :include-legacy t) 0)
         (org-glance-cache--with-db graph #'org-glance-cache--advance-log-publication))))))

(defun org-glance-cache--seed-log-prefixes (db graph directory captured)
  "Write CAPTURED census cursors and pending notices inside staged DB."
  (org-glance-change-log:initialise db)
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_publication (singleton INTEGER PRIMARY KEY CHECK(singleton=1), generation INTEGER NOT NULL)")
  (org-glance-cache--transaction
   db (lambda ()
        (dolist (prefix captured)
          (pcase-let ((`(,key ,cursor ,records) prefix))
            (unless (org-glance-change-log:cursor db key)
              (let* ((scope (if (string-prefix-p "local/" key) 'local 'portable))
                     (pending
                      (cl-loop for (end effect family event line) in records
                               for version = (expand-file-name
                                              (concat "versions/" event "/")
                                              (org-glance-change-log:family-path directory scope family))
                               unless (pcase effect
                                        ("put"
                                         (sqlite-select
                                          db "SELECT 1 FROM headline_event e JOIN headline_payload_observation p USING(logical_id,event_id) WHERE e.logical_id=? AND e.event_id=? AND e.kind='snapshot-published' AND p.path=? AND p.payload_state='available' AND p.observed_digest=e.payload_digest"
                                          (vector family event (expand-file-name "data.org" version))))
                                        ("delete"
                                         (and (when-let* ((scoped (org-glance-cache--scoped-log-family graph family key)))
                                                (org-glance-cache--verified-log-event scoped family '(tombstone) event))
                                              (sqlite-select
                                               db "SELECT 1 FROM headline_event WHERE logical_id=? AND event_id=? AND kind='tombstone-published'"
                                               (vector family event))))
                                        ((or "move-in" "move-out")
                                         (when-let* ((observed
                                                      (org-glance-cache--observe-move graph key effect family event)))
                                           (or (null (cadr observed))
                                               (sqlite-select
                                                db "SELECT 1 FROM headline_event WHERE logical_id=? AND event_id=?"
                                                (vector family event))))))
                               collect (cons end line))))
                (org-glance-change-log:write-progress db key nil cursor pending)))))
        (org-glance-cache--advance-log-publication db))))

(defun org-glance-cache--bootstrap-change-log (graph directory)
  "Recover GRAPH and account for prefixes visible before the census."
  (let ((captured (org-glance-change-log:capture-prefixes directory))
        (older-hook org-glance-cache--recovery-phase-hook)
        succeeded)
    (let ((org-glance-cache--recovery-phase-hook
           (lambda (phase)
             (when older-hook (funcall older-hook phase))
             (when (and captured
                        (equal (getenv "ORG_GLANCE_TEST_CHANGE_LOG_BOOTSTRAP_CRASH")
                               (pcase phase ('before-publication "before") ('after-publication "after"))))
               (signal-process (emacs-pid) 9)))))
      (cl-loop for remaining downfrom 3 to 1
               until succeeded
               do (condition-case issue
                      (progn
                        (org-glance-cache:recover
                         graph (when captured
                                 (lambda (db)
                                   (org-glance-cache--seed-log-prefixes db graph directory captured))))
                        (setq succeeded t))
                    (org-glance-cache-census-changed
                     (when (= remaining 1)
                       (signal (car issue) (cdr issue)))))))))

(defun org-glance-cache--empty-log-bootstrap-p (graph directory)
  (let ((path (org-glance-cache:path graph)))
    (or (not (file-exists-p path))
        (and (not (equal directory (car org-glance-cache--known-log-segments)))
             (condition-case nil
                 (let ((db (sqlite-open path t)))
                   (unwind-protect
                       (let ((tables
                              (mapcar #'car (sqlite-select db "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%'"))))
                         (or (null tables)
                             (and (= org-glance-cache:version (caar (sqlite-select db "PRAGMA user_version")))
                                  (cl-notany (lambda (table)
                                               (and (member table tables)
                                                    (sqlite-select db (format "SELECT 1 FROM %s LIMIT 1" table))))
                                             '("source" "headline_family" "change_log_cursor")))))
                     (sqlite-close db)))
               (sqlite-error nil))))))

(defun org-glance-cache--refresh-change-log (directory &optional census)
  (let* ((org-glance-graph-after-open-functions nil)
         (graph (org-glance-graph directory))
         (published 0)
         changed
         owned-stamps
         expired)
    (when (org-glance-cache--empty-log-bootstrap-p graph directory)
      (org-glance-cache--bootstrap-change-log graph directory))
    (org-glance-cache--with-db
     graph
     (lambda (db)
       (org-glance-change-log:initialise db)
       (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_publication (singleton INTEGER PRIMARY KEY CHECK(singleton=1), generation INTEGER NOT NULL)")
       (condition-case problem
           (org-glance-change-log:drain-relay
            directory
            (lambda (id event appended)
              (when-let* ((stamp
                           (org-glance-cache--transaction
                            db
                            (lambda ()
                              (when (org-glance-cache--projected-obligation-p db graph id event)
                                (org-glance-change-log:account-owned-snapshot db appended))))))
                (setf (alist-get (car stamp) owned-stamps nil nil #'equal) (cdr stamp)))))
         (error (message "org-glance: change-log relay will retry: %s" (error-message-string problem))))
       (let* ((segments (org-glance-change-log:segments directory))
              (keys (mapcar #'car segments))
              (missing (org-glance-cache--missing-log-cursors db directory keys))
              (known-oversized (when (equal directory (car org-glance-cache--oversized-log-segments))
                                 (cdr org-glance-cache--oversized-log-segments)))
              oversized
              reconcile-oversized)
         (dolist (candidate missing)
           (if (org-glance-change-log:segment-absent-p directory (car candidate))
               (push candidate expired)
             (push (car candidate) keys)))
         (dolist (segment segments)
           (pcase-let* ((`(,key ,path) segment)
                        (bytes (condition-case problem
                                   (org-glance-change-log:read-segment path)
                                 (file-error
                                  (message "org-glance: change-log segment unavailable %s: %s"
                                           key (error-message-string problem))
                                  nil)))
                        (expected (org-glance-change-log:cursor db key))
                        (scan (and bytes (org-glance-change-log:scan
                                          bytes (or expected org-glance-change-log:empty-cursor))))
                        (blocked (plist-get scan :blocked)))
             (when (eq blocked 'segment-too-large)
               (when-let* ((attributes (file-attributes path))
                           (fingerprint
                            (list (file-attribute-device-number attributes)
                                  (file-attribute-inode-number attributes)
                                  (file-attribute-size attributes)
                                  (file-attribute-modification-time attributes)
                                  (file-attribute-status-change-time attributes)
                                  (secure-hash 'sha256 bytes))))
                 (push (cons key fingerprint) oversized)
                 (unless (equal fingerprint (cdr (assoc key known-oversized)))
                   (setq reconcile-oversized t))))
             (if (and expected (memq blocked '(replaced segment-too-large)))
                 (push (cons key expected) expired)
               (let ((records (plist-get scan :records)))
                 (while records
                   (pcase-let* ((first (pop records))
                                (`(,_ ,effect ,id ,_) first)
                                (group (list first)))
                     (when (equal effect "put")
                       (while (and records (equal effect (nth 1 (car records)))
                                   (equal id (nth 2 (car records))))
                         (push (pop records) group)))
                     (let* ((end (caar group))
                            (next (org-glance-change-log:cursor-at bytes end))
                            (prepared (org-glance-cache--prepare-change-log-group
                                       graph id key bytes (or (car-safe expected) 0) (nreverse group)))
                            (plan (car prepared))
                            (pending (cdr prepared)))
                       (org-glance-cache--transaction
                        db (lambda ()
                             (when plan
                               (org-glance-cache--apply-log-family db graph id plan))
                             (org-glance-change-log:write-progress db key expected next pending)
                             (when plan (org-glance-cache--change-log-crash "before"))))
                       (when plan
                         (org-glance-cache--change-log-crash "after")
                         (cl-incf published)
                         (cl-pushnew id changed :test #'equal))
                       (setq expected next))))))))
         (when (or expired reconcile-oversized)
           (org-glance-cache--recover-log-cursors graph expired))
         (setq org-glance-cache--known-log-segments (cons directory keys)
               org-glance-cache--oversized-log-segments (cons directory oversized)))
       (dolist (id (org-glance-cache--retry-log-pending db graph directory))
         (cl-incf published)
         (cl-pushnew id changed :test #'equal))
       (when census (org-glance-cache--change-log-safety-census graph))
       (let ((generation (or (caar (sqlite-select db "SELECT generation FROM change_log_publication")) 0)))
         (princ (concat "org-glance change-log receipt "
                        (json-serialize (list :generation generation :published published
                                              :families (vconcat changed)
                                              :pending (if (org-glance-change-log:pending-p db) t :false)
                                              :rescan (if expired t :false)
                                              :ownedStamps (vconcat (mapcar #'vconcat owned-stamps))))
                        "\n")))))))

(cl-defun org-glance-cache:refresh-worker (directory &optional census)
  "Reconcile DIRECTORY in a batch worker and report a concise failure."
  (condition-case err
      (pcase (org-glance-change-log:mode)
        ('legacy (org-glance-cache:refresh-batch directory))
        ('dual (org-glance-cache:refresh-batch directory)
               (org-glance-cache--refresh-change-log directory))
        ('only (org-glance-cache--refresh-change-log directory census)))
    (error
     (princ (format "org-glance: cache reconciliation failed: %s
"
                    (error-message-string err)))
     (kill-emacs 1))))

(defun org-glance-cache:refresh-service (directory)
  "Reconcile DIRECTORY on each refresh request until the editor closes stdin."
  (condition-case nil
      (cl-loop for request = (read-string "")
               while (member request '("refresh" "census"))
               do (let ((org-glance-graph:list (make-hash-table :test #'equal))
                        (org-glance-cache--retain-new-readers nil))
                    (org-glance-cache:refresh-worker directory (equal request "census"))))
    (end-of-file nil)))

(defun org-glance-cache--change-log-receipt (process)
  (when (buffer-live-p (process-buffer process))
    (with-current-buffer (process-buffer process)
      (save-excursion
        (goto-char (point-max))
        (when (re-search-backward "^org-glance change-log receipt \\(.*\\)\n" nil t)
          (json-parse-string (match-string-no-properties 1)
                             :object-type 'plist :array-type 'list))))))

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

(defun org-glance-cache--refresh-published (graph receipt)
  "Notify GRAPH's consumers of the committed cache state in RECEIPT."
  (remhash graph org-glance-cache--refresh-failed-at)
  (when (eq t (plist-get receipt :rescan))
    (remhash graph org-glance-cache--change-log-seen))
  (if (eq t (plist-get receipt :pending))
      (puthash graph (+ (float-time) 1) org-glance-cache--change-log-pending)
    (remhash graph org-glance-cache--change-log-pending))
  (when-let* ((owned (plist-get receipt :ownedStamps)))
    (let ((seen (gethash graph org-glance-cache--change-log-seen)))
      (dolist (stamp owned)
        (setf (alist-get (car stamp) seen nil nil #'equal) (cdr stamp)))
      (puthash graph (cl-sort seen #'string< :key #'car) org-glance-cache--change-log-seen)))
  (org-glance-config:refresh graph)
  (let* ((mode (org-glance-change-log:mode))
         (stamp (unless (eq mode 'only) (org-glance-cache--refresh-stamp graph)))
         (legacy-change (and stamp (not (equal stamp (gethash graph org-glance-cache--refresh-observations)))))
         (generation (plist-get receipt :generation))
         (previous (gethash graph org-glance-cache--change-log-publications 0))
         (peer-change (and generation (/= generation previous)))
         (changed (and peer-change (= (- generation previous) (plist-get receipt :published))
                       (plist-get receipt :families))))
    (when legacy-change
      (puthash graph stamp org-glance-cache--refresh-observations))
    (when peer-change
      (puthash graph generation org-glance-cache--change-log-publications))
    (when (or peer-change legacy-change)
      (remhash graph org-glance-cache--inventory-directory-proofs)
      (org-glance-graph--notify-commit graph (or changed :structural)))
    (when peer-change
      (run-hook-with-args 'org-glance-cache-after-peer-commit-functions graph)))
  (message "org-glance: cache reconciliation process complete"))

(defun org-glance-cache--refresh-service-filter (graph process output)
  "Read completed refresh receipts from GRAPH's resident PROCESS."
  (internal-default-process-filter process output)
  (when (and (eq process (gethash graph org-glance-cache--refresh-processes))
             (process-get process 'org-glance-cache-refresh-active))
    (when-let* ((receipt (org-glance-cache--change-log-receipt process)))
      (process-put process 'org-glance-cache-refresh-active nil)
      (org-glance-cache--refresh-published graph receipt))))

(defun org-glance-cache--request-refresh (process)
  "Wake the idle resident PROCESS for one refresh."
  (with-current-buffer (process-buffer process)
    (let ((inhibit-read-only t)) (erase-buffer)))
  (process-put process 'org-glance-cache-refresh-active t)
  (process-send-string process (if org-glance-cache--request-census "census\n" "refresh\n")))

(cl-defun org-glance-cache--refresh-finished (graph process event)
  "Retire GRAPH's PROCESS and report its terminal EVENT."
  (when (and (memq (process-status process) '(exit signal failed))
             (eq process (gethash graph org-glance-cache--refresh-processes)))
    (remhash graph org-glance-cache--refresh-processes)
    (let ((resident (and (processp process) (process-get process 'org-glance-cache-resident))))
      (cond
       ((and resident (not (process-get process 'org-glance-cache-refresh-active))))
       ((and (not resident) (eq (process-status process) 'exit)
             (= 0 (process-exit-status process)))
        (org-glance-cache--refresh-published graph nil))
       (t
        (let ((buffer (process-buffer process)))
          (remhash graph org-glance-cache--change-log-seen)
          (puthash graph (float-time) org-glance-cache--refresh-failed-at)
          (org-glance-cache--show-refresh-failure buffer)
          (message "org-glance: cache reconciliation process failed; see %s: %s"
                   (if (buffer-live-p buffer) (buffer-name buffer) "diagnostics lost")
                   (string-trim event))))))))

(cl-defun org-glance-cache:refresh-async (graph &optional initial)
  "Queue GRAPH's cache reconciliation in a batch Emacs when due.
INITIAL bypasses the normal interval for startup and known stale dependencies."
  (let ((worker (gethash graph org-glance-cache--refresh-processes))
        (resident (not (eq (org-glance-change-log:mode) 'legacy)))
        (index-worker
         (and (boundp 'org-glance--reindex-processes)
              (gethash (org-glance-graph:directory graph)
                       org-glance--reindex-processes)))
        (now (float-time)))
    (unless (or (memq graph org-glance-cache--rebuilds)
                (memq graph org-glance-cache--schema-repairs)
                (org-glance-cache--active-refresh graph)
                (and (processp index-worker) (process-live-p index-worker))
                (< (- now
                      (gethash graph org-glance-cache--refresh-failed-at
                               most-negative-fixnum))
                   org-glance-cache-refresh-interval)
                (and (not initial)
                     (< (- now
                           (gethash graph
                                    org-glance-cache--refresh-requested-at
                                    most-negative-fixnum))
                        org-glance-cache-refresh-interval)))
      (unless initial
        (puthash graph now org-glance-cache--refresh-requested-at))
      (let ((buffer
             (get-buffer-create
              (format "*org-glance cache reconciliation:%s*"
                      (sxhash-equal (org-glance-graph:directory graph))))))
        (condition-case err
            (if (and resident (processp worker) (process-live-p worker))
                (org-glance-cache--request-refresh worker)
              (with-current-buffer buffer
                (let ((inhibit-read-only t)) (erase-buffer)))
              (let ((process
                     (make-process
                      :name "org-glance-cache-refresh"
                      :buffer buffer
                      :command (org-glance-cache--worker-command graph)
                      :connection-type 'pipe
                      :coding 'utf-8-unix
                      :noquery t
                      :filter (when resident
                                (lambda (process output)
                                  (org-glance-cache--refresh-service-filter graph process output)))
                      :sentinel (lambda (process event)
                                  (org-glance-cache--refresh-finished graph process event)))))
                (puthash graph process org-glance-cache--refresh-processes)
                (when resident
                  (process-put process 'org-glance-cache-resident t)
                  (org-glance-cache--request-refresh process))
                (message "org-glance: cache reconciliation started; progress in %s"
                         (buffer-name buffer))))
          (error
           (puthash graph now org-glance-cache--refresh-failed-at)
           (with-current-buffer buffer
             (let ((inhibit-read-only t))
               (insert (format "org-glance: cache reconciliation could not start: %s\n"
                               (error-message-string err)))))
           (org-glance-cache--show-refresh-failure buffer)
           (message "org-glance: cache reconciliation could not start; see %s"
                    (buffer-name buffer))))))))

(cl-defun org-glance-cache--refresh-on-open (graph)
  "Refresh GRAPH according to the current startup execution policy."
  (org-glance-cache--migrate graph)
  (if org-glance-cache--refresh-synchronously
      (org-glance-cache--reconcile-now graph)
    (org-glance-cache:refresh-async graph t)))

(defun org-glance-cache--change-log-stamps (graph mode)
  (unless (eq mode 'legacy)
    (cl-sort
     (cl-loop for (key path) in (org-glance-change-log:segments (org-glance-graph:directory graph))
              for stamp = (org-glance-change-log:segment-stamp key path)
              when stamp collect stamp)
     #'string< :key #'car)))

(defvar org-glance-cache--relay-observations (make-hash-table :test #'eq :weakness 'key)
  "Per-graph relay directory observations and last requested work.")

(defun org-glance-cache--relay-observation (graph)
  (let* ((root (org-glance-graph:directory graph))
         (stamp (org-glance-change-log:relay-stamp root))
         (held (gethash graph org-glance-cache--relay-observations)))
    (if (equal stamp (plist-get held :stamp)) held
      (let ((observation (list :stamp stamp :pending
                               (and stamp (org-glance-change-log:relay-pending-p root)))))
        (puthash graph observation org-glance-cache--relay-observations)
        observation))))

(cl-defun org-glance-cache--inventory-tick ()
  "Schedule due change-log or legacy reconciliation for open graphs."
  (let ((mode (org-glance-change-log:mode)))
    (maphash
     (lambda (_directory graph)
       (condition-case err
           (when (and (not (memq graph org-glance-cache--schema-repairs))
                      (file-directory-p (org-glance-graph:directory graph)))
             (let* ((stamps (org-glance-cache--change-log-stamps graph mode))
                    (due (not (equal stamps (gethash graph org-glance-cache--change-log-seen))))
                    (relay (unless (eq mode 'legacy) (org-glance-cache--relay-observation graph)))
                    (now (float-time))
                    (relay-due (and (plist-get relay :pending)
                                    (>= (- now (or (plist-get relay :last-start) 0)) 2)))
                    (pending-at (gethash graph org-glance-cache--change-log-pending))
                    (pending-due (and pending-at (>= now pending-at)))
                    (census-at (when (and (eq mode 'only) (> org-glance-cache--safety-census-interval 0))
                                 (or (gethash graph org-glance-cache--next-safety-census)
                                     (puthash graph (+ now org-glance-cache--safety-census-interval)
                                              org-glance-cache--next-safety-census))))
                    (census-due (and census-at (>= now census-at)))
                    (active (org-glance-cache--active-refresh graph)))
               (when (or due relay-due pending-due census-due (not (eq mode 'only)))
                 (unless (eq mode 'only) (org-glance-config:refresh graph))
                 (let ((org-glance-cache--request-census census-due))
                   (org-glance-cache:refresh-async
                    graph (or due relay-due pending-due census-due (and (not (eq mode 'only))
                                                        (org-glance-graph--external-pending-p graph)))))
                 (when (and (not active) (org-glance-cache--active-refresh graph))
                   (when due (puthash graph stamps org-glance-cache--change-log-seen))
                   (when census-due
                     (puthash graph (+ now org-glance-cache--safety-census-interval)
                              org-glance-cache--next-safety-census))
                   (when relay-due
                     (puthash graph (plist-put relay :last-start now)
                              org-glance-cache--relay-observations))))))
         (error (message "org-glance: inventory reconciliation skipped: %S" err))))
     org-glance-graph:list)))

(cl-defun org-glance-cache--start-inventory-timer (_graph)
  "Start the session-wide immutable-family inventory timer."
  (unless (timerp org-glance-cache--inventory-timer)
    (let* ((legacy (eq (org-glance-change-log:mode) 'legacy))
           (interval (if legacy org-glance-cache-notification-interval 0.1)))
      (setq org-glance-cache--inventory-timer
            (run-with-timer (if legacy 1 interval) interval #'org-glance-cache--inventory-tick)))))

(cl-defun org-glance-cache:metadata (graph id)
  "Return ID's sole family-derived metadata from GRAPH's private cache."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (let ((rows (sqlite-select
                  db
                  "SELECT record_payload FROM headline_projection WHERE logical_id=? AND role IN ('current','recovery') ORDER BY event_id"
                  (vector id))))
       (when (= 1 (length rows))
         (org-glance-cache--decode-metadata (caar rows)))))))

(cl-defun org-glance-cache--ordinary-rows (db &optional tags)
  "Return one compatibility record per logical ID from DB, restricted to TAGS.
Keep the first stored row, matching the ordinary point-read policy."
  (let ((seen (make-hash-table :test #'equal)))
    (cl-loop
     for row in (sqlite-select
                 db
                 (concat
                  "SELECT headline.org_id,org_headline.record FROM org_headline JOIN headline USING(id)"
                  (when tags
                    (concat " WHERE "
                            (mapconcat (lambda (_tag) "lower(headline.tags) LIKE ?")
                                       tags " AND ")))
                  " ORDER BY headline.rowid")
                 (apply #'vector
                        (mapcar (lambda (tag) (format "%%:%s:%%" tag)) tags)))
     unless (gethash (car row) seen)
     collect (progn (puthash (car row) t seen) row))))

(cl-defun org-glance-cache--read-projection (db)
  "Return DB's searchable metadata with a fresh list of read-only structs.
Reuse the leased reader's projection until another connection commits."
  (let ((reader org-glance-cache--current-reader))
    (if (or (null reader) org-glance-cache--context-receipts)
        (org-glance-cache--compute-projection db)
      (let ((version (caar (sqlite-select db "PRAGMA data_version"))))
        (unless (equal version
                       (org-glance-cache--reader-projection-version reader))
          (setf (org-glance-cache--reader-projection-version reader) nil
                (org-glance-cache--reader-projection reader) nil)
          (let ((projection (org-glance-cache--compute-projection db)))
            (setf (org-glance-cache--reader-projection reader) projection
                  (org-glance-cache--reader-projection-version reader) version)))
        (copy-sequence (org-glance-cache--reader-projection reader))))))

(cl-defun org-glance-cache--compute-projection (db)
  "Compute the complete committed live metadata projection from DB."
  (let* ((ordinary
          (delq nil
                (mapcar (lambda (row)
                          (org-glance-cache--decode-metadata (cadr row)))
                        (org-glance-cache--ordinary-rows db))))
         (families (sqlite-select
                    db
                    "SELECT logical_id,state FROM headline_family"))
         (projected
          (delq nil
                (mapcar (lambda (row)
                          (org-glance-cache--decode-metadata (car row)))
                        (sqlite-select
                         db
                         (concat "SELECT " org-glance-cache--projection-record
                                 " FROM headline_projection WHERE role IN ('current','conflict','recovery','rejected') ORDER BY logical_id,event_id")))))
         (states (make-hash-table :test #'equal :size (length families)))
         (family-rows (make-hash-table :test #'equal :size (length projected)))
         (ordinary-ids (make-hash-table :test #'equal :size (length ordinary))))
    (dolist (family families)
      (puthash (car family) (cadr family) states))
    (dolist (metadata projected)
      (let ((id (org-glance-headline-metadata:id metadata)))
        (unless (gethash id family-rows)
          (puthash id metadata family-rows))))
    (dolist (metadata ordinary)
      (puthash (org-glance-headline-metadata:id metadata) t ordinary-ids))
    (append
     (delq nil
           (mapcar
            (lambda (metadata)
              (let* ((id (org-glance-headline-metadata:id metadata))
                     (state (gethash id states))
                     (family (gethash id family-rows)))
                (cond
                 ((equal state "deleted") nil)
                 (family
                  (org-glance-graph--prefer-family-metadata family metadata))
                 ((and state (not (equal state "empty"))) nil)
                 (t metadata))))
            ordinary))
     (cl-remove-if
      (lambda (metadata)
        (gethash (org-glance-headline-metadata:id metadata) ordinary-ids))
      projected))))

(defun org-glance-cache--read-searchable-projection (db)
  "Return DB's searchable rows or mark a configuration-stale empty snapshot."
  (or (org-glance-cache--read-projection db)
      (and org-glance-cache--reader-configuration-stale :configuration-stale)))

(cl-defun org-glance-cache:headlines (graph)
  "Return GRAPH's searchable metadata as a fresh list of read-only structs.
Serve the last committed rows during configuration reconciliation.
Wait for pending reconciliation before confirming a current empty projection."
  (let ((rows
         (or (org-glance-cache--read-searchable-once
              graph #'org-glance-cache--read-searchable-projection)
             (unless org-glance-cache--staging-path
               (org-glance-cache--resolve-empty-projection graph)))))
    (if (eq rows :configuration-stale)
        (progn
          (message "org-glance: last committed headline index is empty; see M-x org-glance-cache-status")
          nil)
      rows)))

(defun org-glance-cache--read-searchable-once (graph select)
  "Read SELECT from GRAPH, treating SQLite failures as a stale projection."
  (condition-case nil
      (org-glance-cache--read-db graph select)
    (sqlite-error nil)))

(defun org-glance-cache--empty-projection-current-p (graph)
  "Return non-nil when GRAPH's empty projection agrees with its sources."
  (condition-case nil
      (and (org-glance-cache--inventory-proof-current-p graph)
           (org-glance-cache--projection-coherent-p graph)
           (let ((by-id (make-hash-table :test #'equal))
                 (held (org-glance-cache--read-db
                        graph
                        (lambda (db)
                          (sqlite-select db "SELECT logical_id,reconciled_epoch,verified,state FROM headline_family ORDER BY logical_id")))))
             (dolist (family held) (puthash (car family) family by-id))
             (and (cl-every (lambda (family) (member (nth 3 family) '("empty" "deleted"))) held)
                  (cl-every
                   (lambda (id)
                     (when-let* ((family (gethash id by-id)))
                       (org-glance-cache--inventory-current-p
                        (list family) (cons id (org-glance-cache--inventory-event-ids
                                               (org-glance-graph:headline-data-path graph id))))))
                   (org-glance-cache--family-ids graph t)))))
    (sqlite-error nil)))

(defun org-glance-cache--resolve-empty-projection (graph)
  "Return GRAPH's rows after verifying or rebuilding an empty projection."
  (unless (sqlite-available-p)
    (user-error "Headline search requires SQLite support in Emacs"))
  (message "org-glance: checking headline index; waiting for reconciliation...")
  (org-glance-cache--wait-for-refresh graph)
  (or (org-glance-cache--read-searchable-once graph #'org-glance-cache--read-searchable-projection)
      (unless (org-glance-cache--empty-projection-current-p graph)
        (message "org-glance: rebuilding stale headline index...")
        (condition-case err
            (progn
              (org-glance-cache:upgrade graph)
              (or (org-glance-cache--read-db graph #'org-glance-cache--read-searchable-projection)
                  (unless (org-glance-cache--empty-projection-current-p graph)
                    (org-glance-cache:recover graph)
                    (or (org-glance-cache--read-db graph #'org-glance-cache--read-searchable-projection)
                        (unless (org-glance-cache--empty-projection-current-p graph)
                          (error "Rebuilt index could not verify its source families"))))))
          (error
           (user-error "Automatic headline index repair failed: %s"
                       (error-message-string err)))))))

(cl-defun org-glance-cache--tag-candidates (db tags)
  "Return committed metadata carrying every member of TAGS from DB."
  (let* ((tags (mapcar (lambda (tag) (downcase (format "%s" tag))) tags))
         (family-clause
          (mapconcat
           (lambda (_tag)
             "EXISTS (SELECT 1 FROM
json_each(headline_projection.record_payload,'$.tags')
WHERE lower(json_each.value)=?)")
           tags " AND "))
         (tag-params (apply #'vector tags))
         (ordinary (org-glance-cache--ordinary-rows db tags))
         (projected
          (sqlite-select
           db
           (concat
            "SELECT logical_id,role," org-glance-cache--projection-record
            " FROM headline_projection WHERE role IN ('current','conflict','recovery','rejected') AND "
            family-clause
            " ORDER BY headline_projection.logical_id,headline_projection.event_id")
           tag-params))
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
                       (t (org-glance-cache--decode-metadata (cadr row))))))
                  ordinary))))
      (append
       ordinary-metadata
       (cl-loop for metadata in projected-metadata
                unless (gethash (org-glance-headline-metadata:id metadata)
                                ordinary-ids)
                collect metadata)))))

(cl-defun org-glance-cache:headlines-for-filter (graph filter)
  "Return committed GRAPH Rows matching FILTER, preselecting tag candidates."
  (let* ((spec (org-glance-filter:normalize-spec filter))
         (tags (org-glance-filter:tags spec))
         (candidates
          (if tags
              (or (org-glance-cache--read-searchable-once
                   graph (lambda (db) (org-glance-cache--tag-candidates db tags)))
                  (org-glance-cache:headlines graph))
            (org-glance-cache:headlines graph))))
    (cl-remove-if-not (org-glance-filter:predicate spec) candidates)))

(defun org-glance-cache--overview-observe (graph select)
  "Return SELECT's Rows and source declarations from one admitted GRAPH snapshot."
  (let* ((org-glance-cache--context-receipts (make-hash-table :test #'eq))
         (read-rows
          (lambda (db)
            (mapcar (lambda (metadata)
                      (let ((declarations (gethash metadata org-glance-cache--context-receipts :missing)))
                        (when (eq declarations :missing)
                          (error "Overview context requires a complete cache census for %s"
                                 (org-glance-headline-metadata:id metadata)))
                        (cons metadata declarations)))
                    (funcall select db)))))
    (or (org-glance-cache--read-searchable-once graph read-rows)
        (unless org-glance-cache--staging-path
          (org-glance-cache:headlines graph)
          (clrhash org-glance-cache--context-receipts)
          (org-glance-cache--read-db graph read-rows)))))

(defun org-glance-cache:overview-rows (graph filter)
  "Return (METADATA . DECLARATIONS) candidates in one committed GRAPH frame.
FILTER preselects tags; the consumer resolves each Row's state predicate."
  (let ((tags (org-glance-filter:tags (org-glance-filter:normalize-spec filter))))
    (org-glance-cache--overview-observe
     graph (lambda (db) (if tags (org-glance-cache--tag-candidates db tags)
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
    (org-glance-cache--decode-metadata (car row))))

(defun org-glance-cache--row-address (id)
  "Return ID's logical and event components as SQL parameters, or nil."
  (when-let* ((slash (string-search "/" id)))
    (vector (substring id 0 slash) (substring id (1+ slash)))))

(cl-defun org-glance-cache:family-headline (graph id)
  "Return ID's (STATE REVIVED METADATA) from one committed GRAPH snapshot.
METADATA is the sole current/recovery Row, or nil for ambiguity or absence."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (when-let* ((family (car (sqlite-select
                              db "SELECT state,revived FROM headline_family WHERE logical_id=?"
                              (vector id)))))
       (let ((rows (sqlite-select
                    db
                    "SELECT record_payload FROM headline_projection WHERE logical_id=? AND role IN ('current','recovery') ORDER BY event_id"
                    (vector id))))
         (list (car family) (eq 1 (cadr family))
               (and (= 1 (length rows))
                    (org-glance-cache--decode-metadata (caar rows)))))))))

(cl-defun org-glance-cache--headline (db id)
  "Return ID's effective Row from the committed DB snapshot."
  (let* ((address (org-glance-cache--row-address id))
         (exact (and address
                     (car (sqlite-select
                           db
                           (concat "SELECT " org-glance-cache--projection-record
                                   " FROM headline_projection WHERE logical_id=? AND event_id=? AND role IN ('current','conflict','recovery','rejected') LIMIT 1")
                           address)))))
    (if exact
        (org-glance-cache--decode-metadata (car exact))
      (let* ((family (car (sqlite-select
                          db "SELECT state FROM headline_family WHERE logical_id=?"
                          (vector id))))
             (ordinary (org-glance-cache--ordinary-headline db id))
             (projected-rows
              (and family
                   (sqlite-select
                    db
                    "SELECT record_payload FROM headline_projection WHERE logical_id=? AND role IN ('current','recovery') ORDER BY event_id"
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
  (org-glance-cache--read-db graph (lambda (db) (org-glance-cache--headline db id))))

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
                    (vector id)))))))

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

(cl-defun org-glance-cache:material-state (graph id &optional version)
  "Return committed material state for logical ID in GRAPH.
VERSION selects an exact source.  Return its path, digest, creation time,
producer, candidate eligibility and structural frontier in one pinned read."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (let* ((family (car (sqlite-select
                         db
                         "SELECT state,current_version_id,verified FROM headline_family WHERE logical_id=?"
                         (vector id))))
            (selected (or version (cadr family)))
            (source (car (sqlite-select
                          db
                          "SELECT observation.path,event.payload_digest,event.created,event.producer,observation.payload_state,EXISTS(SELECT 1 FROM headline_projection AS projection WHERE projection.logical_id=event.logical_id AND projection.event_id=event.event_id AND projection.role IN ('current','conflict')) FROM headline_event AS event LEFT JOIN headline_payload_observation AS observation USING(logical_id,event_id) WHERE event.logical_id=? AND event.event_id=?"
                          (vector id selected))))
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
                 :version selected :path (car source) :digest (nth 1 source)
                 :created (nth 2 source) :producer (nth 3 source)
                 :available (equal "available" (nth 4 source))
                 :candidate (eq 1 (nth 5 source))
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
          "SELECT observation.path,event.payload_digest FROM headline_projection AS projection JOIN headline_family AS family USING(logical_id) JOIN headline_event AS event ON event.logical_id=projection.logical_id AND event.event_id=projection.event_id JOIN headline_payload_observation AS observation ON observation.logical_id=event.logical_id AND observation.event_id=event.event_id WHERE projection.logical_id=? AND projection.event_id=? AND projection.role IN ('current','conflict','recovery','rejected') AND family.verified=1 AND observation.payload_state='available'"
          address)))
      (car
       (sqlite-select
        db
        "SELECT observation.path,event.payload_digest FROM headline_family AS family JOIN headline_event AS event ON event.logical_id=family.logical_id AND event.event_id=family.current_version_id JOIN headline_payload_observation AS observation ON observation.logical_id=event.logical_id AND observation.event_id=event.event_id WHERE family.logical_id=? AND family.state='live' AND family.verified=1 AND observation.payload_state='available'"
        (vector id)))
      (car
       (sqlite-select
        db
        "SELECT org_headline.path,headline.digest FROM org_headline JOIN headline USING(id) WHERE headline.org_id=? AND NOT EXISTS (SELECT 1 FROM headline_family WHERE logical_id=?) ORDER BY headline.rowid LIMIT 1"
        (vector id id)))))))

(cl-defun org-glance-cache:material-path (graph id)
  "Return ID's digest-verified Snapshot path from GRAPH's committed cache.
Logical IDs require a live current source; exact Row IDs select a readable
projected version.  Return nil for absent, ambiguous or damaged sources."
  (when-let* ((row (org-glance-cache--material-source graph id))
              (path (car row))
              (expected (cadr row))
              ((and (stringp expected) (file-exists-p path)))
              ((equal expected (org-glance-cache--file-digest path))))
    path))

(cl-defun org-glance-cache:material-content (graph id)
  "Return ID's digest-verified Snapshot contents from GRAPH, or nil.
Logical IDs select the current source; exact Row IDs select their version."
  (when-let* ((row (org-glance-cache--material-source graph id))
              (path (car row))
              ((file-exists-p path))
              (payload (org-glance-version--read-payload path))
              ((equal (cadr row) (org-glance-version--payload-digest payload))))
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

(cl-defun org-glance-cache--persisted-revived-family-ids (db)
  "Return family IDs whose current event descends from a Tombstone in DB."
  (mapcar #'car
          (sqlite-select db
                         "SELECT logical_id FROM headline_family WHERE revived=1")))

(cl-defun org-glance-cache:authority (graph)
  "Return GRAPH's family-derived families and searchable projections."
  (or
   (org-glance-cache--read-db
    graph
    (lambda (db)
      (let ((families (sqlite-select
                       db
                       "SELECT logical_id,state,current_version_id FROM headline_family"))
            (headlines
             (delq nil
                   (mapcar
                    (lambda (row)
                      (org-glance-cache--decode-metadata (car row)))
                    (sqlite-select
                     db
                     (concat "SELECT " org-glance-cache--projection-record
                                 " FROM headline_projection WHERE role IN ('current','conflict','recovery','rejected') ORDER BY logical_id,event_id"))))))
        (list :families families
              :revived (org-glance-cache--persisted-revived-family-ids db)
              :headlines headlines))))
   (list :families nil :revived nil :headlines nil)))

(add-hook 'org-glance-graph-after-family-append-functions
          #'org-glance-cache--after-append)
(add-hook 'org-glance-graph-after-open-functions #'org-glance-cache--refresh-on-open)
(add-hook 'org-glance-graph-after-open-functions
          #'org-glance-cache--start-inventory-timer)

(provide 'org-glance-cache)
;;; org-glance-cache.el ends here
