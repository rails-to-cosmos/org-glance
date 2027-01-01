;;; org-glance-doctor.el --- Exhaustive read-only diagnostics -*- lexical-binding: t; -*-

;;; Commentary:
;; Compare actual immutable evidence with one committed cache observation.

;;; Code:

(require 'org-glance-check)
(require 'org-glance-storage)

(defconst org-glance-doctor--log-limit 40
  "Maximum individual source findings shown in one Doctor log.")

(cl-defstruct org-glance-doctor--scan
  accepted counts (logged 0) (source-bytes 0)
  (paths (make-hash-table :test #'equal))
  (events (make-hash-table :test #'equal))
  (families (make-hash-table :test #'equal))
  (roots (make-hash-table :test #'equal))
  (spellings (make-hash-table :test #'equal)))

(defun org-glance-doctor--finding (scan kind path &optional event)
  "Count KIND in SCAN and log PATH and optional EVENT within the log limit."
  (let ((counts (org-glance-doctor--scan-counts scan)))
    (setf (org-glance-doctor--scan-counts scan)
          (plist-put counts kind (1+ (or (plist-get counts kind) 0)))))
  (when (< (org-glance-doctor--scan-logged scan) org-glance-doctor--log-limit)
    (cl-incf (org-glance-doctor--scan-logged scan))
    (message "%s: %s%s" (alist-get kind org-glance-job:doctor-findings)
             path (if event (format " (%s)" event) ""))))

(defun org-glance-doctor--stamp (scan path)
  "Record PATH's observation in SCAN before reading it."
  (let ((paths (org-glance-doctor--scan-paths scan)))
    (puthash path (gethash path paths (org-glance-cache--path-stamp path)) paths)))

(defun org-glance-doctor--source-file (scan path)
  "Record PATH in SCAN and count the bytes of a direct source file."
  (let ((stamp (org-glance-doctor--stamp scan path)))
    (when (and stamp (not (file-symlink-p path)) (file-regular-p path))
      (cl-incf (org-glance-doctor--scan-source-bytes scan) (car stamp))
      t)))

(defun org-glance-doctor--children (scan directory)
  "Observe DIRECTORY's child entries in SCAN and return real directories."
  (org-glance-job:checkpoint)
  (org-glance-doctor--stamp scan directory)
  (when (file-directory-p directory)
    (cl-loop for path in (directory-files directory t directory-files-no-dot-files-regexp t)
             if (file-symlink-p path) do (org-glance-doctor--finding scan :families path)
             else when (file-directory-p path) collect path)))

(defun org-glance-doctor--sqlite-check (db query ok)
  "Run QUERY on DB and return ok, failed or unavailable using OK."
  (condition-case nil
      (if (funcall ok (sqlite-select db query)) 'ok 'failed)
    (sqlite-error 'unavailable)))

(defun org-glance-doctor--constraints-p (db)
  "Check DB's cache constraints that read-only SQLite can skip."
  (and (null (sqlite-select db "SELECT 1 FROM status.configuration_dependency WHERE singleton IS NOT 1 LIMIT 1"))
       (cl-loop for (table predicate) in
                `(("cache_rebuild_receipt" "singleton IS NOT 1")
                  (,org-glance-cache--log-cursor-table
                   ,(format "typeof(byte_offset)<>'integer' OR byte_offset NOT BETWEEN 0 AND %d"
                            org-glance-change-log:segment-limit)))
                always
                (or (not (sqlite-select db "SELECT 1 FROM status.sqlite_master WHERE type='table' AND name=?"
                                        (vector table)))
                    (null (sqlite-select db (format "SELECT 1 FROM status.%s WHERE %s LIMIT 1"
                                                    table predicate)))))))

(defun org-glance-doctor--statistics (db)
  "Return counts for live committed projections and their indexes in DB."
  (condition-case nil
      (cl-destructuring-bind (live archived events relations tags)
          (car (sqlite-select db
                              "WITH current_rows(payload) AS (
                SELECT record_payload FROM status.headline_projection
                WHERE role='current' AND json_valid(record_payload)
                UNION ALL
                SELECT o.record FROM status.headline AS h JOIN status.org_headline AS o USING(id)
                WHERE h.id=h.org_id AND json_valid(o.record)
                AND NOT EXISTS (SELECT 1 FROM status.headline_family AS f WHERE f.logical_id=h.org_id))
              SELECT count(*)-count(CASE WHEN json_extract(payload,'$.archived')=1 THEN 1 END),
                     count(CASE WHEN json_extract(payload,'$.archived')=1 THEN 1 END),
                     (SELECT count(*) FROM status.headline_event),
                     (SELECT count(*) FROM status.edge),
                     (SELECT count(DISTINCT value) FROM current_rows,json_each(payload,'$.tags')
                      WHERE type='text')
              FROM current_rows"))
        (list :live live :archived archived :events events :relations relations :tags tags))
    (sqlite-error nil)))

(defun org-glance-doctor--cache (db)
  "Read DB's integrity, foreign keys, statistics and immutable envelopes."
  (org-glance-job:report :phase "Checking SQLite")
  (org-glance-job:checkpoint)
  (let ((integrity (org-glance-doctor--sqlite-check
                    db "PRAGMA status.integrity_check"
                    (lambda (rows) (and (equal rows '(("ok"))) (org-glance-doctor--constraints-p db)))))
        (foreign-keys (org-glance-doctor--sqlite-check db "PRAGMA status.foreign_key_check" #'null))
        (accepted (make-hash-table :test #'equal)))
    (org-glance-job:checkpoint)
    (setq accepted
          (condition-case nil
              (progn
                (dolist (row (sqlite-select db "SELECT logical_id,event_id,envelope FROM status.headline_event"))
                  (puthash (cons (car row) (cadr row)) (nth 2 row) accepted))
                accepted)
            (sqlite-error nil)))
    (list :integrity integrity :foreign-keys foreign-keys :accepted accepted
          :statistics (org-glance-doctor--statistics db))))

(defun org-glance-doctor--register-event (scan root directory version)
  "Add source VERSION at DIRECTORY under ROOT to SCAN and compare its receipt."
  (let* ((id (org-glance-version:headline version))
         (event (org-glance-version:id version))
         (key (cons id event))
         (events (org-glance-doctor--scan-events scan))
         (accepted (org-glance-doctor--scan-accepted scan))
         (held (and accepted (gethash key accepted)))
         (roots (org-glance-doctor--scan-roots scan))
         (spellings (org-glance-doctor--scan-spellings scan))
         (folded (cons root (org-glance-graph--family-key id))))
    (unless (and (equal (gethash id roots root) root)
                 (equal (gethash folded spellings id) id)
                 (not (gethash key events)))
      (org-glance-doctor--finding scan :families directory event))
    (puthash id root roots)
    (puthash folded id spellings)
    (puthash key t events)
    (push version (gethash id (org-glance-doctor--scan-families scan)))
    (when accepted
      (cond ((null held) (org-glance-doctor--finding scan :unindexed directory event))
            ((not (condition-case nil
                      (equal (org-glance-cache--event-envelope-fields version)
                             (json-parse-string held :object-type 'plist :null-object nil))
                    (json-error nil)))
             (org-glance-doctor--finding scan :envelopes directory event))))))

(defun org-glance-doctor--event (scan root spelling directory)
  "Check SCAN's event at DIRECTORY for SPELLING below ROOT."
  (org-glance-job:checkpoint)
  (org-glance-doctor--stamp scan directory)
  (let* ((event (file-name-nondirectory directory))
         (meta (f-join directory "meta.json"))
         (data (org-glance-version--snapshot-source directory))
         (version (and (org-glance-doctor--source-file scan meta)
                       (org-glance-version--stored-envelope directory)))
         (regular (org-glance-doctor--source-file scan data)))
    (if (not (and version
                  (equal (org-glance-graph--family-key spelling)
                         (org-glance-graph--family-key (org-glance-version:headline version)))))
        (org-glance-doctor--finding scan :envelopes directory event)
      (org-glance-doctor--register-event scan root directory version)
      (unless (condition-case nil
                  (cond
                   ((file-symlink-p data) nil)
                   ((not (eq (org-glance-version:kind version) 'snapshot))
                    (not (file-exists-p data)))
                   ((not regular) nil)
                   ((org-glance-version:purge-file-p data)
                    (equal "purged" (org-glance-version--purge-state version data)))
                   (t (equal (org-glance-version:content-sha256 version)
                             (org-glance-version--payload-digest (org-glance-version--read-payload data)))))
                (file-error nil))
        (org-glance-doctor--finding scan :payloads directory event)))))

(defun org-glance-doctor--family (scan root spelling directory)
  "Check SCAN's physical family DIRECTORY for SPELLING below ROOT."
  (let ((versions (f-join directory "versions"))
        (legacy (f-join directory "data.org")))
    (condition-case err
        (progn
          (org-glance-graph--validate-family-id spelling)
          (org-glance-doctor--stamp scan directory)
          (org-glance-doctor--stamp scan versions)
          (org-glance-doctor--source-file scan legacy)
          (cond
           ((file-symlink-p versions) (org-glance-doctor--finding scan :families versions))
           ((file-directory-p versions)
            (dolist (path (directory-files versions t directory-files-no-dot-files-regexp t))
              (when (file-symlink-p path) (org-glance-doctor--finding scan :envelopes path)))
            (dolist (event (org-glance-version:inventory directory))
              (org-glance-doctor--event scan root spelling (org-glance-version:path directory event)))))
          (cond
           ((file-symlink-p legacy) (org-glance-doctor--finding scan :payloads legacy))
           ((file-regular-p legacy)
            (if-let* ((version (org-glance-version--legacy directory spelling)))
                (unless (gethash (cons spelling (org-glance-version:id version))
                                 (org-glance-doctor--scan-events scan))
                  (org-glance-doctor--register-event scan root directory version))
              (org-glance-doctor--finding scan :payloads legacy)))))
      (error (org-glance-doctor--finding scan :families directory (error-message-string err))))))

(defun org-glance-doctor--storage-schema (scan graph)
  "Inspect GRAPH's storage format and record its marker in SCAN."
  (let ((meta (org-glance-graph:meta-path graph)))
    (org-glance-doctor--stamp scan (f-join meta "SCHEMA"))
    (org-glance-doctor--stamp scan (f-join meta org-glance-storage--migration-lock-name))
    (condition-case err
        (if (zerop (org-glance-storage:check meta)) 'legacy 'supported)
      (org-glance-storage-unsupported
       (message "%s" (error-message-string err)) 'unsupported)
      (error (message "%s" (error-message-string err)) 'unavailable))))

(defun org-glance-doctor--source (graph committed)
  "Compare GRAPH's source graph against COMMITTED read-only cache data."
  (let* ((scan (make-org-glance-doctor--scan :accepted (plist-get committed :accepted)))
         (schema (org-glance-doctor--storage-schema scan graph))
         (integrity (or (plist-get committed :integrity) 'unavailable))
         (foreign-keys (or (plist-get committed :foreign-keys) 'unavailable))
         (stats (plist-get committed :statistics))
         (roots (org-glance-graph:data-paths graph))
         (readable (memq schema '(supported legacy)))
         (visited 0))
    (when readable
      (org-glance-job:report :phase "Checking immutable sources" :completed 0 :unit "families")
      (dolist (root roots)
        (condition-case err
            (org-glance-graph--map-family-directories
             (lambda (spelling path)
               (org-glance-job:checkpoint)
               (org-glance-doctor--family scan root spelling path)
               (org-glance-job:sample (cl-incf visited) nil :phase "Checking immutable sources"
                                      :unit "families" :family spelling))
             root :children (apply-partially #'org-glance-doctor--children scan))
          (file-error (org-glance-doctor--finding scan :families root (error-message-string err)))))
      (org-glance-job:report :phase "Checking event ancestry")
      (maphash (lambda (id history)
                 (org-glance-job:checkpoint)
                 (unless (org-glance-version--split-closed-p history)
                   (org-glance-doctor--finding scan :parents id)))
               (org-glance-doctor--scan-families scan))
      (when-let* ((accepted (org-glance-doctor--scan-accepted scan)))
        (maphash (lambda (key _)
                   (org-glance-job:checkpoint)
                   (unless (gethash key (org-glance-doctor--scan-events scan))
                     (org-glance-doctor--finding scan :missing (car key) (cdr key))))
                 accepted)))
    (when-let* ((stamps (org-glance-cache--refresh-stamp graph))
                ((car stamps)))
      (setq stats (plist-put stats :cache-bytes
                             (cl-loop for stamp in stamps when stamp sum (car stamp)))))
    (when readable
      (setq stats (plist-put stats :source-bytes (org-glance-doctor--scan-source-bytes scan))))
    (org-glance-job:report :phase "Confirming stable evidence")
    (list :schema schema :integrity integrity :foreign-keys foreign-keys
          :statistics stats :findings (org-glance-doctor--scan-counts scan)
          :state
          (cond
           ((not (cl-loop for path being the hash-keys of (org-glance-doctor--scan-paths scan)
                          using (hash-values stamp)
                          always (progn (org-glance-job:checkpoint)
                                        (equal stamp (org-glance-cache--path-stamp path))))) 'changed)
           ((or (eq integrity 'failed) (eq foreign-keys 'failed)
                (org-glance-doctor--scan-counts scan)) 'stale)
           ((and readable (eq integrity 'ok) (eq foreign-keys 'ok)
                 (org-glance-doctor--scan-accepted scan) (plist-member stats :live)) 'current)
           (t 'unavailable)))))

(defun org-glance-doctor:observe (graph)
  "Read GRAPH's committed database and exhaustively check immutable sources."
  (org-glance-check:observe graph :query #'org-glance-doctor--cache :inspect #'org-glance-doctor--source))

(defun org-glance-doctor:worker (root ticket)
  "Run Doctor for ROOT in batch, polling TICKET and emitting its findings."
  (org-glance-check:run root ticket #'org-glance-doctor:observe))

(provide 'org-glance-doctor)
;;; org-glance-doctor.el ends here
