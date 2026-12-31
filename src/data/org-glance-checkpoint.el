;;; org-glance-checkpoint.el --- Portable projection checkpoints  -*- lexical-binding: t; -*-

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'sqlite)

(require 'org-glance-cache)
(require 'org-glance-config)
(require 'org-glance-graph)
(require 'org-glance-utils)

(declare-function org-glance-cache--with-staged-generation
                  "org-glance-cache" (graph thunk))
(defvar org-glance-cache--recovery-publication-hook)

(defconst org-glance-checkpoint:schema "org-glance.repository-checkpoint/1")

(defconst org-glance-checkpoint:producer "org-glance-logical-projection-2")

(defcustom org-glance-checkpoint-auto-hydrate t
  "Hydrate a missing local projection from an exact checkpoint on graph open."
  :type 'boolean
  :group 'org-glance)

(defvar org-glance-checkpoint--publication-hook nil
  "Function called after staged validation and before cache publication.")

(cl-defstruct org-glance-checkpoint--receipt
  paths stamps
  (files (make-hash-table :test #'equal))
  (wal-prefixes (make-hash-table :test #'eql))
  inventory-sha)

(cl-defun org-glance-checkpoint--tables (db)
  "Return DB's portable projection tables in canonical order."
  (mapcar
   #'car
   (sqlite-select
    db
    "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%' AND name NOT IN ('inventory_directory','cache_migration',?) ORDER BY name"
    (vector org-glance-cache--log-cursor-table))))

(cl-defun org-glance-checkpoint--columns (db table)
  "Return TABLE's columns in schema order."
  (mapcar #'cadr
          (sqlite-select
           db (format "PRAGMA table_info(%s)"
                      (org-glance-cache--quote-identifier table)))))

(cl-defun org-glance-checkpoint--keys (db table)
  "Return TABLE's primary-key columns in key order."
  (let* ((info (sqlite-select
                db (format "PRAGMA table_info(%s)"
                           (org-glance-cache--quote-identifier table))))
         (keys (sort (cl-remove-if-not (lambda (row) (> (nth 5 row) 0)) info)
                     (lambda (left right) (< (nth 5 left) (nth 5 right))))))
    (unless keys (error "org-glance: checkpoint table has no key: %s" table))
    (mapcar #'cadr keys)))

(cl-defun org-glance-checkpoint--portable-row (graph columns row translations &key localize)
  "Translate ROW's path in COLUMNS relative to GRAPH.
Reuse validated TRANSLATIONS.  LOCALIZE translates a path back into GRAPH."
  (let ((result
         (mapcar
          (lambda (value)
            (if (and (stringp value) (not (multibyte-string-p value)))
                (decode-coding-string value 'utf-8 t)
              value))
          row)))
    (when-let* ((index (cl-position "path" columns :test #'equal)))
      (let ((path (nth index result)))
        (setf (nth index result)
              (or (gethash path translations)
                  (let* ((root (file-name-as-directory (org-glance-graph:directory graph)))
                         (absolute (expand-file-name path root)))
                    (unless (and (file-in-directory-p absolute root)
                                 (file-in-directory-p absolute (org-glance-graph:data-path graph)))
                      (error "org-glance: checkpoint path outside portable data: %s" path))
                    (puthash path (if localize absolute (file-relative-name absolute root))
                             translations))))))
    result))

(defun org-glance-checkpoint--scope (graph db &optional omit-held)
  "Return GRAPH's local prefix and family IDs excluded from portable data.
OMIT-HELD excludes retained families without a current inventory proof."
  (let* ((local (file-name-as-directory (org-glance-graph:local-data-path graph)))
         (ids (org-glance-cache--family-ids graph t (list local))))
    (dolist (row (sqlite-select
                  db "SELECT DISTINCT logical_id FROM headline_payload_observation WHERE substr(path,1,length(?))=?"
                  (vector local local)))
      (push (car row) ids))
    (when omit-held
      (dolist (row (sqlite-select db "SELECT logical_id FROM headline_family WHERE verified=1 AND reconciled_epoch IS NULL"))
        (push (car row) ids)))
    (cons local (json-serialize (vconcat (delete-dups ids))))))

(defun org-glance-checkpoint--portable-where (table scope)
  "Return TABLE's portable WHERE clause and bound arguments using SCOPE."
  (let* ((local (car scope))
         (path-filter "substr(path,1,length(?))!=?"))
    (pcase table
      ((or "source" "headline" "org_headline")
       (cons path-filter (vector local local)))
      ((or "headline_family" "headline_event" "headline_payload_observation"
           "headline_projection")
       (cons "logical_id NOT IN (SELECT value FROM json_each(?))" (vector (cdr scope))))
      ("edge"
       (let ((portable (concat "(SELECT id FROM headline WHERE " path-filter ")")))
         (cons (format "src IN %s AND dst IN %s" portable portable)
               (vector local local local local))))
      ("configuration_dependency" (list "1"))
      (_ (error "Checkpoint table has no portability rule: %s" table)))))

(defun org-glance-checkpoint--export-tables (graph db)
  "Read GRAPH's sorted portable tables from pinned DB."
  (let ((scope (org-glance-checkpoint--scope graph db t))
        (translations (make-hash-table :test #'equal)))
    (mapcar
     (lambda (name)
       (let* ((columns (org-glance-checkpoint--columns db name))
              (keys (org-glance-checkpoint--keys db name))
              (filter (org-glance-checkpoint--portable-where name scope))
              (query (format "SELECT * FROM %s WHERE %s ORDER BY %s"
                             (org-glance-cache--quote-identifier name)
                             (car filter)
                             (mapconcat #'org-glance-cache--quote-identifier keys ","))))
         (list :name name :columns (vconcat columns)
               :rows (vconcat (mapcar
                               (lambda (row)
                                 (vconcat (org-glance-checkpoint--portable-row
                                           graph columns row translations)))
                               (sqlite-select db query (cdr filter)))))))
     (org-glance-checkpoint--tables db))))

(defun org-glance-checkpoint--encode-tables (tables)
  "Return TABLES' encoded artifact and row count."
  (let ((artifact (list :schema org-glance-checkpoint:schema
                        :cacheSchema org-glance-cache:version
                        :tables (vconcat tables))))
    (list :bytes (org-glance-checkpoint--encode artifact)
          :rows (cl-loop for table in tables sum (length (plist-get table :rows))))))

(cl-defun org-glance-checkpoint--artifact (graph)
  "Return GRAPH's canonical logical projection artifact and row count."
  (org-glance-checkpoint--encode-tables
   (org-glance-cache--read-db
    graph (apply-partially #'org-glance-checkpoint--export-tables graph))))

(cl-defun org-glance-checkpoint--authority-paths (graph)
  "Return GRAPH's independently observed portable authority path set."
  (let* ((root (file-name-as-directory (org-glance-graph:directory graph)))
         (data (org-glance-graph:data-path graph))
         (configuration (org-glance-config-file:portable-path root))
         (paths
          (append
           (list (org-glance-graph--manifest-path graph))
           (let ((schema (expand-file-name "SCHEMA" (org-glance-graph:meta-path graph))))
             (when (file-regular-p schema) (list schema)))
           (org-glance-graph--live-segments graph)
           (when configuration (list configuration)))))
    (cl-flet ((record (path)
                (when (or (file-regular-p path) (file-symlink-p path))
                  (push path paths))))
      (org-glance-graph--map-family-directories
       (lambda (_id directory)
         (record (f-join directory "data.org"))
         (when-let* ((events (org-glance-version:inventory directory)))
           (when (file-symlink-p (f-join directory "versions"))
             (error "Unsafe checkpoint event root: %s" directory))
           (dolist (event events)
             (let ((path (org-glance-version:path directory event)))
               (dolist (name org-glance-version--event-file-names)
                 (record (f-join path name)))))))
       data))
    (sort
     (delete-dups
      (mapcar
       (lambda (path)
         (unless (and (file-regular-p path)
                      (not (file-symlink-p path))
                      (file-in-directory-p path root))
           (error "org-glance: unsafe checkpoint authority path: %s" path))
         (file-relative-name path root))
       paths))
     #'string<)))

(cl-defun org-glance-checkpoint--configuration-digest
    (graph &optional (observed (org-glance-config:snapshot graph) verify))
  "Hash GRAPH's configuration, checking the OBSERVED revision if given."
  (let* ((revision
          (org-glance-config-file:revision
           (org-glance-config-file:read (org-glance-graph:directory graph) observed)))
         (files (if revision (vector `((path . "config.json") (sha256 . ,revision))) []))
         (configuration
          `((files . ,files)
            (todoKeywords . ,(prin1-to-string org-todo-keywords))
            (propertyInheritance . ,(prin1-to-string org-use-property-inheritance))
            (tagInheritanceExclusions
             . ,(prin1-to-string org-tags-exclude-from-inheritance)))))
    (when (and verify
               (not (equal revision (and observed (org-glance-config-file:revision observed)))))
      (error "org-glance: refresh configuration before sealing a checkpoint"))
    (secure-hash 'sha256 (org-glance-checkpoint--encode configuration))))

(cl-defun org-glance-checkpoint--projection (graph configuration-digest)
  "Return GRAPH's projection contract with CONFIGURATION-DIGEST."
  `((storeSchema . ,(org-glance-storage:check (org-glance-graph:meta-path graph)))
    (cacheSchema . ,org-glance-cache:version)
    (parser . ,(format "emacs-%s-org-%s" emacs-major-version (org-version)))
    (producer . ,org-glance-checkpoint:producer)
    (configurationSha256 . ,configuration-digest)))

(defun org-glance-checkpoint--source-receipt (graph)
  "Record GRAPH's portable names and source mutation stamps."
  (let ((root (org-glance-graph:directory graph))
        (paths (org-glance-checkpoint--authority-paths graph))
        (stamps (make-hash-table :test #'equal)))
    (dolist (name paths)
      (let ((stamp (org-glance-cache--path-stamp (expand-file-name name root))))
        (unless stamp
          (error "Org-glance: checkpoint authority changed: %s" name))
        (puthash name stamp stamps)))
    (make-org-glance-checkpoint--receipt :paths paths :stamps stamps)))

(defun org-glance-checkpoint--same-source-p (left right)
  "Return non-nil when LEFT and RIGHT observe the same source stamps."
  (and (equal (org-glance-checkpoint--receipt-paths left)
              (org-glance-checkpoint--receipt-paths right))
       (cl-every (lambda (path)
                   (equal (gethash path (org-glance-checkpoint--receipt-stamps left))
                          (gethash path (org-glance-checkpoint--receipt-stamps right))))
                 (org-glance-checkpoint--receipt-paths left))))

(cl-defun org-glance-checkpoint--inventory (graph paths &optional stamps)
  "Return GRAPH source entries for PATHS, reusing observed STAMPS if supplied."
  (let ((root (org-glance-graph:directory graph)))
    (mapcar
     (lambda (path)
       (let ((absolute (expand-file-name path root)))
         (list :path path
               :sha256 (org-glance-cache--file-digest absolute)
               :bytes (if stamps (car (gethash path stamps))
                        (file-attribute-size (file-attributes absolute))))))
     paths)))

(defun org-glance-checkpoint--source-files (graph receipt paths)
  "Return GRAPH's PATHS in order, hashing uncached files once in RECEIPT."
  (let* ((files (org-glance-checkpoint--receipt-files receipt))
         (missing (cl-remove-if (lambda (path) (gethash path files)) paths)))
    (when missing
      (dolist (entry (org-glance-checkpoint--inventory
                      graph missing (org-glance-checkpoint--receipt-stamps receipt)))
        (puthash (plist-get entry :path) entry files)))
    (mapcar (lambda (path) (gethash path files)) paths)))

(defun org-glance-checkpoint--table-rows (tables name &rest columns)
  "Return COLUMNS from artifact table NAME in TABLES in row order."
  (let* ((table (cl-find name tables :key (lambda (item) (plist-get item :name))
                         :test #'equal))
         (indexes (mapcar (lambda (column)
                            (or (cl-position column (plist-get table :columns)
                                             :test #'equal)
                                (error "Org-glance: checkpoint is missing %s.%s" name column)))
                          columns)))
    (mapcar (lambda (row) (mapcar (lambda (index) (elt row index)) indexes))
            (plist-get table :rows))))

(defun org-glance-checkpoint--scan-wal (files graph visit)
  "Call VISIT on GRAPH's WAL records bounded by checkpoint FILES."
  (dolist (segment (org-glance-graph--live-segments graph))
    (when-let* ((entry (gethash (file-relative-name segment (org-glance-graph:directory graph))
                              files)))
      (org-glance-graph--scan-file graph segment visit
                                  :end (plist-get entry :bytes)
                                  :digest (plist-get entry :sha256)))))

(cl-defun org-glance-checkpoint--legacy-heading-current-p
    (graph files ordinary wal)
  "Verify ORDINARY's repaired heading fields against GRAPH's FILES and WAL."
  (when-let* ((hash (org-glance-headline-metadata:hash wal))
              ((equal hash (org-glance-headline-metadata:hash ordinary)))
              (id (org-glance-headline-metadata:id ordinary))
              (path (f-join (org-glance-graph:headline-data-path graph id) "data.org"))
              (file (gethash (file-relative-name path (org-glance-graph:directory graph)) files))
              (payload (org-glance-version--read-payload path))
              ((equal (org-glance-version--payload-digest payload) (plist-get file :sha256)))
              (headline (org-glance-graph--parse-blob
                         graph (org-glance-version--payload-contents payload)))
              ((equal hash (org-glance-headline:hash headline))))
    (equal ordinary
           (org-glance-graph--with-parsed-heading wal headline))))

(defun org-glance-checkpoint--check-wal (graph tables files current)
  "Check TABLES' compatibility rows against GRAPH's WAL in FILES.
CURRENT maps logical IDs to their immutable current rows."
  (let ((records (make-hash-table :test #'equal))
        (ids (make-hash-table :test #'equal)))
    (dolist (record (plist-get
                     (org-glance-graph--read-state
                      graph (apply-partially #'org-glance-checkpoint--scan-wal files))
                     :records))
      (puthash (plist-get record :id) record records))
    (dolist (row (org-glance-checkpoint--table-rows tables "headline" "id" "org_id"))
      (puthash (car row) (cadr row) ids))
    (dolist (row (org-glance-checkpoint--table-rows
                  tables "org_headline" "id" "record" "content_hash"))
      (pcase-let ((`(,row-id ,held ,hash) row))
        (when-let* ((id (gethash row-id ids))
                    (record (gethash id records)))
          (let* ((ordinary (org-glance-cache--decode-metadata held))
                 (family (gethash id current))
                 (projected (and family (org-glance-cache--decode-metadata family)))
                 (wal (unless (plist-get record :tombstone)
                        (org-glance-headline-metadata:deserialize record))))
            (unless (or (and wal
                             (equal ordinary
                                    (org-glance-headline-metadata:deserialize
                                     (plist-put (copy-sequence record) :hash hash))))
                        (and projected (equal ordinary projected)
                             (equal projected
                                    (org-glance-graph--prefer-family-metadata
                                     projected wal t)))
                        (and (null projected) ordinary wal
                             (org-glance-checkpoint--legacy-heading-current-p
                              graph files ordinary wal)))
              (error "Org-glance: checkpoint compatibility WAL changed: %s" id))))))))

(defun org-glance-checkpoint--recovery-payload-current-p
    (graph path digest id event state source-digest projection)
  "Check GRAPH's recovered EVENT at PATH against its proven DIGEST and STATE.
ID and SOURCE-DIGEST identify the source.  Verify PROJECTION when present."
  (when digest
    (let* ((payload (org-glance-version--read-payload path))
           (contents (org-glance-version--payload-contents payload))
           (version (make-org-glance-version
                     :kind 'snapshot :valid (equal digest source-digest)))
           (org-glance-cache-classify-on-read
            (and projection
                 (plist-member (json-parse-string (cadr projection) :object-type 'plist)
                               :_orgHeading)))
           (observation
            (org-glance-cache--payload-observation graph id version (cons t contents))))
      (and (equal digest (org-glance-version--payload-digest payload))
           (equal state (car observation))
           (or (not projection)
               (equal (cadr projection)
                      (org-glance-cache--family-record
                       id event (car projection) observation contents)))))))

(defconst org-glance-checkpoint--missing-authority-format
  "Org-glance: checkpoint inventory omits authority: %s")

(defun org-glance-checkpoint--check-source (graph tables source)
  "Check GRAPH's portable TABLES against their exact SOURCE receipt."
  (let* ((root (org-glance-graph:directory graph))
         (data (file-name-as-directory
                (file-relative-name (org-glance-graph:data-path graph) root)))
         (files (make-hash-table :test #'equal))
         (represented (make-hash-table :test #'equal))
         (projections (make-hash-table :test #'equal))
         (current (make-hash-table :test #'equal))
         (split-indexes (make-hash-table :test #'equal))
         (events (make-hash-table :test #'equal)))
    (unless (equal (list (list 1 org-glance-cache--configuration-format
                               (or (org-glance-config:cache-key graph) "")))
                   (org-glance-checkpoint--table-rows
                    tables "configuration_dependency" "singleton" "format" "fingerprint"))
      (error "Org-glance: refresh configuration before using this checkpoint"))
    (dolist (entry source)
      (puthash (plist-get entry :path) entry files))
    (cl-labels ((witness (path)
                  (puthash path t represented)
                  (plist-get (gethash path files) :sha256)))
      (dolist (row (org-glance-checkpoint--table-rows tables "source" "path" "digest"))
        (unless (equal (cadr row) (witness (car row)))
          (error "Org-glance: checkpoint source changed: %s" (car row))))
      (dolist (row (org-glance-checkpoint--table-rows
                    tables "headline_event" "logical_id" "event_id" "envelope" "payload_digest"))
        (pcase-let* ((`(,id ,event ,envelope ,source-digest) row)
                     (directory (org-glance-graph--event-directory
                                 graph id event :split-indexes split-indexes))
                     (path (f-join directory "meta.json"))
                     (digest (witness (file-relative-name path root))))
          (unless (and digest
                       (or (equal digest (secure-hash 'sha256 (encode-coding-string envelope 'utf-8 t)))
                           (when-let* ((bytes (org-glance-checkpoint--read-bytes path))
                                       ((equal digest (secure-hash 'sha256 bytes)))
                                       (version (org-glance-version--candidate
                                                 directory id
                                                 (org-glance-checkpoint--decode bytes))))
                             (equal envelope (org-glance-cache--event-envelope version)))))
            (error "Org-glance: checkpoint event changed: %s" path))
          (puthash (cons id event) source-digest events)))
      (dolist (row (org-glance-checkpoint--table-rows
                    tables "headline_projection" "logical_id" "event_id" "role" "record_payload"))
        (pcase-let ((`(,id ,event ,role ,record) row))
          (puthash (cons id event) (list role record) projections)
          (when (equal role "current") (puthash id record current))))
      (dolist (row (org-glance-checkpoint--table-rows
                    tables "headline_payload_observation" "logical_id" "event_id"
                    "path" "observed_digest" "payload_state"))
        (pcase-let* ((`(,id ,event ,path ,digest ,state) row)
                     (observed (witness path))
                     (key (cons id event))
                     (expected (gethash key events)))
          (when (member state '("available" "purged"))
            (let* ((directory (org-glance-graph--event-directory
                               graph id event :split-indexes split-indexes))
                   (relative (file-relative-name directory root)))
              (dolist (name org-glance-version--snapshot-copy-names)
                (let* ((copy (f-join relative name))
                       (copy-digest (witness copy)))
                  (when (and copy-digest (not (equal expected copy-digest)))
                    (error "Org-glance: checkpoint Snapshot copy changed: %s" copy))))))
          (unless (pcase state
                    ("missing" (not observed))
                    ("available" (and digest (equal digest observed)))
                    ("purged"
                     (and digest (equal digest observed)
                          (equal "purged"
                                 (org-glance-version--purge-state
                                  (make-org-glance-version :kind 'snapshot :id event
                                                           :content-sha256 expected)
                                  (expand-file-name path root)))))
                    (_ (org-glance-checkpoint--recovery-payload-current-p
                        graph (expand-file-name path root) observed id event state
                        (gethash key events) (gethash key projections))))
            (error "Org-glance: checkpoint payload lacks a current digest: %s" path)))))
    (maphash (lambda (path _entry)
               (when (and (string-prefix-p data path) (not (gethash path represented)))
                 (error org-glance-checkpoint--missing-authority-format path)))
             files)
    (org-glance-checkpoint--check-wal graph tables files current)))

(defun org-glance-checkpoint--observe (graph db)
  "Return GRAPH's source, receipt and artifact using one pinned DB."
  (org-glance-cache--check-verified-families db)
  (let* ((receipt (org-glance-checkpoint--source-receipt graph))
         (source (org-glance-checkpoint--source-files
                  graph receipt (org-glance-checkpoint--receipt-paths receipt)))
         (tables (org-glance-checkpoint--export-tables graph db)))
    (org-glance-checkpoint--check-source graph tables source)
    (list source receipt (org-glance-checkpoint--encode-tables tables))))

(cl-defun org-glance-checkpoint--encode (value)
  "Return canonical UTF-8 JSON bytes for VALUE."
  (encode-coding-string (concat (json-serialize value) "\n") 'utf-8 t))

(cl-defun org-glance-checkpoint--read-bytes (path)
  "Return PATH's bytes without coding conversion."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (buffer-string)))

(cl-defun org-glance-checkpoint--compress (bytes)
  "Return deterministic gzip compression of BYTES."
  (unless (executable-find "gzip")
    (error "org-glance: sealing a checkpoint requires gzip"))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert bytes)
    (unless (= 0 (call-process-region
                  (point-min) (point-max) "gzip" t t nil "-n" "-9" "-c"))
      (error "org-glance: checkpoint gzip compression failed"))
    (buffer-string)))

(declare-function zlib-decompress-region "decompress.c" (start end))

(cl-defun org-glance-checkpoint--decompress (bytes)
  "Return decompressed checkpoint BYTES."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert bytes)
    (unless (if (fboundp 'zlib-decompress-region)
                (zlib-decompress-region (point-min) (point-max))
              (eq 0 (call-process-region (point-min) (point-max)
                                         "gzip" t t nil "-d" "-c")))
      (error "org-glance: checkpoint gzip decompression failed"))
    (buffer-string)))

(cl-defun org-glance-checkpoint--publish (path bytes)
  "Publish immutable BYTES at PATH and return PATH."
  (make-directory (file-name-directory path) t)
  (if (file-exists-p path)
      (unless (equal bytes (org-glance-checkpoint--read-bytes path))
        (error "org-glance: divergent immutable checkpoint object: %s" path))
    (let ((temporary (make-temp-file
                      (expand-file-name ".checkpoint-" (file-name-directory path)))))
      (unwind-protect
          (progn
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert bytes)
              (let ((coding-system-for-write 'no-conversion))
                (write-region nil nil temporary nil 'silent)))
            (rename-file temporary path nil))
        (when (file-exists-p temporary) (delete-file temporary)))))
  path)

(cl-defun org-glance-checkpoint--root (graph)
  "Return GRAPH's tracked immutable checkpoint root."
  (expand-file-name "checkpoints" (org-glance-graph:store-path graph)))

(cl-defun org-glance-checkpoint--object-path (graph digest)
  "Return GRAPH object path for DIGEST."
  (expand-file-name
   (format "objects/%s/%s.pack.gz" (substring digest 0 2) digest)
   (org-glance-checkpoint--root graph)))

(cl-defun org-glance-checkpoint--descriptor-path (graph digest)
  "Return GRAPH descriptor path for DIGEST."
  (expand-file-name
   (format "descriptors/%s/%s.json" (substring digest 0 2) digest)
   (org-glance-checkpoint--root graph)))

;;;###autoload
(cl-defun org-glance-checkpoint:seal (&optional (graph (org-glance-ensure-init))
                                                (writer (system-name)))
  "Seal GRAPH's verified projection as an immutable checkpoint by WRITER."
  (interactive)
  (org-glance-graph--require-current graph)
  (unless (org-glance-cache--inventory-proof-current-p graph)
    (error "%s" org-glance-cache:checkpoint-inventory-required-message))
  (let* ((configuration (org-glance-config:snapshot graph))
         (projection (org-glance-checkpoint--projection
                      graph (org-glance-checkpoint--configuration-digest
                             graph configuration))))
    (pcase-let* ((`(,source ,receipt ,artifact)
                  (org-glance-cache--read-db
                   graph (apply-partially #'org-glance-checkpoint--observe graph)))
                 (source-bytes (org-glance-checkpoint--encode (vconcat source)))
           (source-sha (secure-hash 'sha256 source-bytes))
           (artifact-bytes (plist-get artifact :bytes))
           (logical-sha (secure-hash 'sha256 artifact-bytes))
           (object-bytes (org-glance-checkpoint--compress artifact-bytes))
           (artifact-sha (secure-hash 'sha256 object-bytes))
           (object (org-glance-checkpoint--object-path graph artifact-sha))
           (body
            `((schema . ,org-glance-checkpoint:schema)
              (writer . ,writer)
              (source . ((sha256 . ,source-sha)
                         (files . ,(vconcat source))))
              (projection . ,projection)
              (artifact . ((codec . "gzip")
                           (sha256 . ,artifact-sha)
                           (bytes . ,(length object-bytes))
                           (logicalSha256 . ,logical-sha)
                           (logicalBytes . ,(length artifact-bytes))
                           (rows . ,(plist-get artifact :rows))))
              (resultSha256 . ,logical-sha)))
           (descriptor-bytes (org-glance-checkpoint--encode body))
           (descriptor-sha (secure-hash 'sha256 descriptor-bytes))
           (descriptor
            (org-glance-checkpoint--descriptor-path graph descriptor-sha)))
      (unless (and (org-glance-checkpoint--same-source-p
                    receipt (org-glance-checkpoint--source-receipt graph))
                   (equal projection
                          (org-glance-checkpoint--projection
                           graph (org-glance-checkpoint--configuration-digest
                                  graph configuration))))
        (error "Org-glance: checkpoint authority changed while sealing"))
      (org-glance-checkpoint--publish object object-bytes)
      (org-glance-checkpoint--publish descriptor descriptor-bytes)
      (when (called-interactively-p 'interactive)
        (message "org-glance: sealed checkpoint %s" descriptor-sha))
      (list :descriptor descriptor :object object :id descriptor-sha
            :rows (plist-get artifact :rows)))))

(cl-defun org-glance-checkpoint--decode (bytes)
  "Decode checkpoint JSON BYTES into a plist."
  (json-parse-string (decode-coding-string bytes 'utf-8)
                     :object-type 'plist :array-type 'list :null-object nil))

(cl-defun org-glance-checkpoint--decoded-projection (graph)
  "Return GRAPH's projection contract in descriptor form."
  (org-glance-checkpoint--decode
   (org-glance-checkpoint--encode
    (org-glance-checkpoint--projection
     graph (org-glance-checkpoint--configuration-digest graph)))))

(cl-defun org-glance-checkpoint--descriptors (graph)
  "Return admitted descriptor plists for GRAPH."
  (let ((root (expand-file-name "descriptors"
                                (org-glance-checkpoint--root graph))))
    (when (file-directory-p root)
      (mapcar
       (lambda (path)
         (let* ((bytes (org-glance-checkpoint--read-bytes path))
                (digest (secure-hash 'sha256 bytes))
                (claimed (file-name-base path)))
           (unless (equal digest claimed)
             (error "org-glance: checkpoint descriptor identity mismatch: %s" path))
           (let ((value (org-glance-checkpoint--decode bytes)))
             (unless (equal org-glance-checkpoint:schema
                            (plist-get value :schema))
               (error "org-glance: incompatible checkpoint descriptor: %s" path))
             (plist-put value :descriptorPath path))))
       (sort (directory-files-recursively root "[0-9a-f]\\{64\\}\\.json\\'")
             #'string<)))))

(cl-defun org-glance-checkpoint--current-source-p
    (graph descriptor &optional (receipt (org-glance-checkpoint--source-receipt graph)))
  "Return non-nil when DESCRIPTOR exactly matches GRAPH's source RECEIPT."
  (let* ((source (plist-get descriptor :source))
         (files (plist-get source :files))
         (paths (mapcar (lambda (entry) (plist-get entry :path)) files)))
    (and (equal paths (org-glance-checkpoint--receipt-paths receipt))
         (let ((observed (org-glance-checkpoint--source-files graph receipt paths)))
           (and (equal files observed)
                (equal (plist-get source :sha256)
                       (or (org-glance-checkpoint--receipt-inventory-sha receipt)
                           (setf (org-glance-checkpoint--receipt-inventory-sha receipt)
                                 (secure-hash 'sha256 (org-glance-checkpoint--encode
                                                       (vconcat observed)))))))))))

(defun org-glance-checkpoint--wal-prefix-digest (graph receipt path bytes)
  "Hash BYTES of GRAPH's WAL at PATH once in RECEIPT."
  (let ((prefixes (org-glance-checkpoint--receipt-wal-prefixes receipt)))
    (or (gethash bytes prefixes)
        (puthash bytes
                 (org-glance-cache--file-digest
                  (expand-file-name path (org-glance-graph:directory graph)) bytes)
                 prefixes))))

(cl-defun org-glance-checkpoint--tail-source-p (graph descriptor receipt)
  "Check GRAPH's source RECEIPT for the append-only tail of DESCRIPTOR."
  (let* ((files (plist-get (plist-get descriptor :source) :files))
         (prior (make-hash-table :test #'equal))
         (stamps (org-glance-checkpoint--receipt-stamps receipt))
         (open (file-relative-name (org-glance-graph--open-segment-path graph)
                                   (org-glance-graph:directory graph)))
         ordinary extra open-entry)
    (dolist (entry files)
      (let ((path (plist-get entry :path)))
        (puthash path t prior)
        (if (equal path open) (setq open-entry entry) (push entry ordinary))))
    (setq extra (cl-remove-if (lambda (path) (gethash path prior))
                              (org-glance-checkpoint--receipt-paths receipt)))
    (and (cl-every (lambda (entry) (gethash (plist-get entry :path) stamps)) files)
         (cl-every (apply-partially #'org-glance-graph--version-family-id ".org-glance/data")
                   extra)
         (or (not open-entry)
             (and (>= (car (gethash open stamps)) (plist-get open-entry :bytes))
                  (equal (plist-get open-entry :sha256)
                         (org-glance-checkpoint--wal-prefix-digest
                          graph receipt open (plist-get open-entry :bytes)))))
         (or extra (and open-entry
                        (> (car (gethash open stamps)) (plist-get open-entry :bytes))))
         (equal ordinary
                (org-glance-checkpoint--source-files
                 graph receipt (mapcar (lambda (entry) (plist-get entry :path)) ordinary))))))

(defun org-glance-checkpoint--admission-current-p (graph kind descriptor receipt)
  "Revalidate GRAPH's KIND and DESCRIPTOR against the initial source RECEIPT."
  (let ((fresh (org-glance-checkpoint--source-receipt graph)))
    (or (org-glance-checkpoint--same-source-p receipt fresh)
        (and (funcall (if (eq kind 'exact)
                          #'org-glance-checkpoint--current-source-p
                        #'org-glance-checkpoint--tail-source-p)
                      graph descriptor fresh)
             (org-glance-checkpoint--same-source-p
              fresh (org-glance-checkpoint--source-receipt graph))))))

(cl-defun org-glance-checkpoint--select (graph)
  "Return GRAPH's selected (KIND DESCRIPTOR RECEIPT), or nil."
  (let* ((descriptors (org-glance-checkpoint--descriptors graph))
         (projection (when descriptors (org-glance-checkpoint--decoded-projection graph)))
         (compatible
          (cl-remove-if-not
           (lambda (descriptor)
             (equal (plist-get descriptor :projection) projection))
           descriptors))
         (receipt (when compatible (org-glance-checkpoint--source-receipt graph)))
         (exact (cl-remove-if-not
                 (lambda (descriptor)
                   (org-glance-checkpoint--current-source-p graph descriptor receipt))
                 compatible))
         (kind (if exact 'exact 'tail))
         (matches (or exact
                      (cl-remove-if-not
                       (lambda (descriptor)
                         (org-glance-checkpoint--tail-source-p graph descriptor receipt))
                       compatible)))
         (results (delete-dups
                   (mapcar (lambda (held) (plist-get held :resultSha256))
                           matches))))
    (when (> (length results) 1)
      (error "org-glance: ambiguous compatible checkpoints have different results"))
    (when matches (list kind (car matches) receipt))))

(cl-defun org-glance-checkpoint--insert-query (table columns)
  "Return TABLE insertion SQL for COLUMNS."
  (format "INSERT INTO %s(%s) VALUES(%s)"
          (org-glance-cache--quote-identifier table)
          (mapconcat #'org-glance-cache--quote-identifier columns ",")
          (mapconcat (lambda (_) "?") columns ",")))

(cl-defun org-glance-checkpoint--row-value (table row column)
  "Return COLUMN's value in artifact TABLE's ROW."
  (when-let* ((index (cl-position column (plist-get table :columns) :test #'equal)))
    (elt row index)))

(cl-defun org-glance-checkpoint--check-retained-events (db tables scope)
  "Refuse TABLES when replacing portable SCOPE would lose events from DB."
  (let* ((events (cl-find "headline_event" tables
                          :key (lambda (table) (plist-get table :name))
                          :test #'equal))
         (filter (org-glance-checkpoint--portable-where "headline_event" scope))
         (admitted (make-hash-table :test #'equal)))
    (dolist (row (plist-get events :rows))
      (puthash (list (org-glance-checkpoint--row-value events row "logical_id")
                     (org-glance-checkpoint--row-value events row "event_id"))
               t admitted))
    (dolist (row (sqlite-select
                  db (concat "SELECT logical_id,event_id FROM headline_event WHERE "
                             (car filter))
                  (cdr filter)))
      (unless (gethash row admitted)
        (error "org-glance: checkpoint loses an admitted event: %s" row)))))

(cl-defun org-glance-checkpoint--hydrate-artifact (graph artifact)
  "Insert decoded ARTIFACT into GRAPH's selected cache and return its row count."
  (unless (and (equal org-glance-checkpoint:schema (plist-get artifact :schema))
               (= org-glance-cache:version (plist-get artifact :cacheSchema)))
    (error "org-glance: incompatible checkpoint artifact"))
  (let ((tables (plist-get artifact :tables))
        (translations (make-hash-table :test #'equal))
        (written 0))
    (org-glance-cache--with-db
     graph
     (lambda (db)
       (unless (equal (sort (mapcar (lambda (table) (plist-get table :name)) tables)
                           #'string<)
                      (org-glance-checkpoint--tables db))
         (error "org-glance: checkpoint table set differs from schema"))
       (org-glance-cache--transaction
        db
        (lambda ()
          (sqlite-execute db "PRAGMA defer_foreign_keys=ON")
          (let ((scope (org-glance-checkpoint--scope graph db)))
            (org-glance-checkpoint--check-retained-events db tables scope)
            (dolist (table (org-glance-checkpoint--tables db))
              (let ((filter (org-glance-checkpoint--portable-where table scope)))
                (sqlite-execute db (format "DELETE FROM %s WHERE %s"
                                          (org-glance-cache--quote-identifier table)
                                          (car filter))
                                (cdr filter)))))
          (dolist (table tables)
            (let* ((name (plist-get table :name))
                   (columns (plist-get table :columns))
                   (rows (plist-get table :rows)))
              (unless (equal columns (org-glance-checkpoint--columns db name))
                (error "org-glance: checkpoint columns differ for %s" name))
              (let ((query (org-glance-checkpoint--insert-query name columns)))
                (dolist (row rows)
                  (sqlite-execute
                   db query (vconcat (org-glance-checkpoint--portable-row
                                     graph columns row translations :localize t)))
                  (cl-incf written)))))))))
    written))

(cl-defun org-glance-checkpoint--hydrate-staged (graph artifact expected-rows)
  "Hydrate ARTIFACT beside GRAPH, checking EXPECTED-ROWS before publication."
  (let ((org-glance-cache--recovery-publication-hook
         org-glance-checkpoint--publication-hook))
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (let ((written (org-glance-checkpoint--hydrate-artifact graph artifact)))
         (unless (= written expected-rows)
           (error "org-glance: checkpoint row count mismatch"))
         (org-glance-checkpoint--reconcile-local graph)
         written)))))

(defun org-glance-checkpoint--reconcile-local (graph)
  "Fold GRAPH's machine-local families and restore edges involving them."
  (let ((local (file-name-as-directory (org-glance-graph:local-data-path graph))))
    (when (file-directory-p local)
      (org-glance-cache--reconcile-in-stage graph nil :include-legacy t)
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (org-glance-cache--transaction
          db
          (lambda ()
            (dolist (row (sqlite-select
                          db
                          "WITH local AS (SELECT id,org_id FROM headline WHERE substr(path,1,length(?))=?)
SELECT record FROM org_headline WHERE id IN (SELECT id FROM local) OR EXISTS (
 SELECT 1 FROM json_each(org_headline.record,'$.relations') AS relation
 JOIN local ON local.org_id=json_extract(relation.value,'$[0]'))"
                          (vector local local)))
              (when-let* ((metadata (org-glance-cache--decode-metadata (car row))))
                (org-glance-cache--project-edges db metadata))))))))))

(defconst org-glance-checkpoint--sources-changed-message
  "org-glance: checkpoint sources changed before publication")

(defun org-glance-checkpoint--read-artifact (graph descriptor)
  "Decode the exact immutable artifact named by DESCRIPTOR in GRAPH."
  (let* ((artifact-spec (plist-get descriptor :artifact))
         (digest (plist-get artifact-spec :sha256))
         (_ (unless (and (stringp digest)
                         (string-match-p "\\`[0-9a-f]\\{64\\}\\'" digest))
              (error "Org-glance: invalid checkpoint artifact identity")))
         (path (org-glance-checkpoint--object-path graph digest))
         (object-bytes (org-glance-checkpoint--read-bytes path)))
    (unless (and (equal "gzip" (plist-get artifact-spec :codec))
                 (= (length object-bytes) (plist-get artifact-spec :bytes))
                 (equal digest (secure-hash 'sha256 object-bytes)))
      (error "org-glance: checkpoint artifact digest mismatch: %s" path))
    (let ((bytes (org-glance-checkpoint--decompress object-bytes)))
      (unless (and (= (length bytes) (plist-get artifact-spec :logicalBytes))
                   (equal (secure-hash 'sha256 bytes) (plist-get artifact-spec :logicalSha256)))
        (error "Org-glance: checkpoint logical artifact mismatch"))
      (org-glance-checkpoint--decode bytes))))

;;;###autoload
(cl-defun org-glance-checkpoint:hydrate
    (&optional (graph (org-glance-ensure-init))
               &key ((:reconcile-tail reconcile-tail) t))
  "Hydrate GRAPH from its unique compatible portable checkpoint.
Signal when neither an exact nor an append-only-tail checkpoint exists."
  (interactive)
  (org-glance-graph--require-current graph)
  (let* ((selection (or (org-glance-checkpoint--select graph)
                        (error "org-glance: no checkpoint matches current sources")))
         (kind (car selection))
         (descriptor (cadr selection))
         (receipt (nth 2 selection))
         (artifact (org-glance-checkpoint--read-artifact graph descriptor)))
    (let* ((_ (org-glance-checkpoint--check-source
               graph (plist-get artifact :tables)
               (plist-get (plist-get descriptor :source) :files)))
           (rows
            (let ((org-glance-checkpoint--publication-hook
                   (let ((hook org-glance-checkpoint--publication-hook))
                     (lambda ()
                       (when hook (funcall hook))
                       (unless (and (equal (plist-get (plist-get descriptor :projection)
                                                      :configurationSha256)
                                           (org-glance-checkpoint--configuration-digest graph))
                                    (org-glance-checkpoint--admission-current-p
                                     graph kind descriptor receipt))
                         (error "%s" org-glance-checkpoint--sources-changed-message))))))
              (org-glance-checkpoint--hydrate-staged
               graph artifact
               (plist-get (plist-get descriptor :artifact) :rows)))))
      (org-glance-graph--invalidate-cache graph)
      (when (and (eq kind 'tail) reconcile-tail)
        (org-glance-cache:refresh graph))
      (when (called-interactively-p 'interactive)
        (message "org-glance: hydrated %d checkpoint rows" rows))
      (list :kind kind :rows rows :descriptor
            (plist-get descriptor :descriptorPath)))))

(cl-defun org-glance-checkpoint--hydrate-on-open (graph)
  "Hydrate GRAPH before background reconciliation when its cache is absent."
  (org-glance-cache--migrate graph)
  (when (and org-glance-checkpoint-auto-hydrate
             (not (file-exists-p (org-glance-cache:path graph)))
             (file-directory-p
              (expand-file-name "descriptors"
                                (org-glance-checkpoint--root graph))))
    (condition-case err
        (let ((result (org-glance-checkpoint:hydrate
                       graph :reconcile-tail nil)))
          (message "org-glance: cold cache hydrated from checkpoint (%d rows)"
                   (plist-get result :rows)))
      (error
       (message "org-glance: checkpoint unavailable; replay queued: %s"
                (error-message-string err))))))

(add-hook 'org-glance-graph-after-open-functions
          #'org-glance-checkpoint--hydrate-on-open -90)

(provide 'org-glance-checkpoint)
;;; org-glance-checkpoint.el ends here
