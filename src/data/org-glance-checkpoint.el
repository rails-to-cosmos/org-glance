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

(cl-defun org-glance-checkpoint--tables (db)
  "Return DB's portable projection tables in canonical order."
  (mapcar
   #'car
   (sqlite-select
    db
    "SELECT name FROM sqlite_master WHERE type='table' AND name NOT LIKE 'sqlite_%' AND name NOT IN ('inventory_directory','cache_migration') ORDER BY name")))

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

(cl-defun org-glance-checkpoint--portable-row (graph columns row &optional localize)
  "Translate ROW's path in COLUMNS relative to GRAPH.
LOCALIZE translates a portable path back into GRAPH."
  (let ((result
         (mapcar
          (lambda (value)
            (if (and (stringp value) (not (multibyte-string-p value)))
                (decode-coding-string value 'utf-8 t)
              value))
          row)))
    (when-let* ((index (cl-position "path" columns :test #'equal)))
      (let* ((root (file-name-as-directory (org-glance-graph:directory graph)))
             (path (nth index result))
             (absolute (expand-file-name path root)))
        (unless (and (file-in-directory-p absolute root)
                     (file-in-directory-p absolute (org-glance-graph:data-path graph)))
          (error "org-glance: checkpoint path outside portable data: %s" path))
        (setf (nth index result)
              (if localize absolute (file-relative-name absolute root)))))
    result))

(defun org-glance-checkpoint--scope (graph db)
  "Return GRAPH's local data prefix and local family IDs observed in DB."
  (let* ((local (file-name-as-directory (org-glance-graph:local-data-path graph)))
         (ids (org-glance-cache--family-ids graph t (list local))))
    (dolist (row (sqlite-select
                  db "SELECT DISTINCT logical_id FROM headline_payload_observation WHERE substr(path,1,length(?))=?"
                  (vector local local)))
      (push (car row) ids))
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

(cl-defun org-glance-checkpoint--artifact (graph)
  "Return GRAPH's canonical logical projection artifact and row count."
  (let* ((tables
          (org-glance-cache--read-db
           graph
           (lambda (db)
             (let ((scope (org-glance-checkpoint--scope graph db)))
               (mapcar
                (lambda (name)
                  (let* ((columns (org-glance-checkpoint--columns db name))
                         (keys (org-glance-checkpoint--keys db name))
                         (filter (org-glance-checkpoint--portable-where name scope))
                         (query (format "SELECT * FROM %s WHERE %s ORDER BY %s"
                                        (org-glance-cache--quote-identifier name)
                                        (car filter)
                                        (mapconcat #'org-glance-cache--quote-identifier keys ","))))
                    `((name . ,name)
                      (columns . ,(vconcat columns))
                      (rows . ,(vconcat
                                (mapcar
                                 (lambda (row)
                                   (vconcat (org-glance-checkpoint--portable-row graph columns row)))
                                 (sqlite-select db query (cdr filter))))))))
                (org-glance-checkpoint--tables db))))))
         (artifact `((schema . ,org-glance-checkpoint:schema)
                     (cacheSchema . ,org-glance-cache:version)
                     (tables . ,(vconcat tables))))
         (rows (cl-loop for table in tables sum (length (alist-get 'rows table)))))
    (list :bytes (org-glance-checkpoint--encode artifact) :rows rows)))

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
      (org-glance-cache--map-family-directories
       (lambda (_id directory)
         (record (f-join directory "data.org"))
         (when-let* ((events (org-glance-version:inventory directory)))
           (when (file-symlink-p (f-join directory "versions"))
             (error "Unsafe checkpoint event root: %s" directory))
           (dolist (event events)
             (let ((path (org-glance-version:path directory event)))
               (record (f-join path "meta.json"))
               (record (f-join path "data.org"))))))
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

(cl-defun org-glance-checkpoint--inventory (graph paths)
  "Return GRAPH source inventory entries for portable PATHS."
  (let ((root (org-glance-graph:directory graph)))
    (mapcar
     (lambda (path)
       (let ((absolute (expand-file-name path root)))
         `((path . ,path)
           (sha256 . ,(org-glance-cache--file-digest absolute))
           (bytes . ,(file-attribute-size (file-attributes absolute))))))
     paths)))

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
  (let* ((configuration (org-glance-config:snapshot graph))
         (verified (org-glance-cache:checkpoint-source-paths graph))
         (observed (org-glance-checkpoint--authority-paths graph)))
    (unless (equal verified observed)
      (error "org-glance: verified and observed checkpoint inventories differ"))
    (let* ((source (org-glance-checkpoint--inventory graph observed))
           (source-bytes (org-glance-checkpoint--encode (vconcat source)))
           (source-sha (secure-hash 'sha256 source-bytes))
           (artifact (org-glance-checkpoint--artifact graph))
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
              (projection . ,(org-glance-checkpoint--projection
                              graph (org-glance-checkpoint--configuration-digest
                                     graph configuration)))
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

(cl-defun org-glance-checkpoint--current-source-p (graph descriptor)
  "Return non-nil when DESCRIPTOR exactly matches GRAPH's source inventory."
  (let* ((source (plist-get descriptor :source))
         (files (plist-get source :files))
         (paths (mapcar (lambda (entry) (plist-get entry :path)) files)))
    (and (equal paths (org-glance-checkpoint--authority-paths graph))
         (equal (plist-get source :sha256)
                (secure-hash
                 'sha256
                 (org-glance-checkpoint--encode
                  (vconcat
                   (org-glance-checkpoint--inventory graph paths))))))))

(cl-defun org-glance-checkpoint--tail-source-p (graph descriptor)
  "Return non-nil when GRAPH is an append-only family tail of DESCRIPTOR."
  (let* ((root (org-glance-graph:directory graph))
         (files (plist-get (plist-get descriptor :source) :files))
         (prior-paths (mapcar (lambda (entry) (plist-get entry :path)) files))
         (current-paths (org-glance-checkpoint--authority-paths graph))
         (open ".org-glance/meta/headlines.jsonl")
         (extra (cl-set-difference current-paths prior-paths :test #'equal)))
    (and
     (cl-subsetp prior-paths current-paths :test #'equal)
     (cl-every
      (lambda (entry)
        (let* ((relative (plist-get entry :path))
               (path (expand-file-name relative root))
               (bytes (plist-get entry :bytes))
               (digest (plist-get entry :sha256)))
          (if (equal relative open)
              (and (>= (file-attribute-size (file-attributes path)) bytes)
                   (equal digest
                          (org-glance-cache--file-digest path bytes)))
            (equal digest (org-glance-cache--file-digest path)))))
      files)
     (cl-every (apply-partially #'org-glance-graph--version-family-id ".org-glance/data")
               extra)
     (or extra
         (> (file-attribute-size
             (file-attributes (expand-file-name open root)))
            (plist-get
             (cl-find open files :key (lambda (entry) (plist-get entry :path))
                      :test #'equal)
             :bytes))))))

(cl-defun org-glance-checkpoint--select (graph)
  "Select GRAPH's best compatible checkpoint as (KIND . DESCRIPTOR)."
  (let* ((descriptors (org-glance-checkpoint--descriptors graph))
         (projection (when descriptors (org-glance-checkpoint--decoded-projection graph)))
         (compatible
          (cl-remove-if-not
           (lambda (descriptor)
             (equal (plist-get descriptor :projection) projection))
           descriptors))
         (exact (cl-remove-if-not
                 (lambda (descriptor)
                   (org-glance-checkpoint--current-source-p graph descriptor))
                 compatible))
         (kind (if exact 'exact 'tail))
         (matches (or exact
                      (cl-remove-if-not
                       (lambda (descriptor)
                         (org-glance-checkpoint--tail-source-p graph descriptor))
                       compatible)))
         (results (delete-dups
                   (mapcar (lambda (held) (plist-get held :resultSha256))
                           matches))))
    (when (> (length results) 1)
      (error "org-glance: ambiguous compatible checkpoints have different results"))
    (when matches (cons kind (car matches)))))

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
                                     graph columns row t)))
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

;;;###autoload
(cl-defun org-glance-checkpoint:hydrate
    (&optional (graph (org-glance-ensure-init))
               &key ((:reconcile-tail reconcile-tail) t))
  "Hydrate GRAPH from its unique compatible portable checkpoint.
Signal when neither an exact nor an append-only-tail checkpoint exists."
  (interactive)
  (let* ((selection (or (org-glance-checkpoint--select graph)
                        (error "org-glance: no checkpoint matches current sources")))
         (kind (car selection))
         (descriptor (cdr selection))
         (artifact-spec (plist-get descriptor :artifact))
         (digest (plist-get artifact-spec :sha256))
         (path (org-glance-checkpoint--object-path graph digest))
         (object-bytes (org-glance-checkpoint--read-bytes path)))
    (unless (and (equal "gzip" (plist-get artifact-spec :codec))
                 (= (length object-bytes) (plist-get artifact-spec :bytes))
                 (equal digest (secure-hash 'sha256 object-bytes)))
      (error "org-glance: checkpoint artifact digest mismatch: %s" path))
    (let* ((bytes (org-glance-checkpoint--decompress object-bytes))
           (_ (unless (and
                       (= (length bytes)
                          (plist-get artifact-spec :logicalBytes))
                       (equal (secure-hash 'sha256 bytes)
                              (plist-get artifact-spec :logicalSha256)))
                (error "org-glance: checkpoint logical artifact mismatch")))
           (rows
            (let ((org-glance-checkpoint--publication-hook
                   (let ((hook org-glance-checkpoint--publication-hook))
                     (lambda ()
                       (when hook (funcall hook))
                       (unless (and (equal (plist-get (plist-get descriptor :projection)
                                                      :configurationSha256)
                                           (org-glance-checkpoint--configuration-digest graph))
                                    (if (eq kind 'exact)
                                        (org-glance-checkpoint--current-source-p
                                         graph descriptor)
                                      (org-glance-checkpoint--tail-source-p
                                       graph descriptor)))
                         (error "org-glance: checkpoint sources changed before publication"))))))
              (org-glance-checkpoint--hydrate-staged
               graph (org-glance-checkpoint--decode bytes)
               (plist-get artifact-spec :rows)))))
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
