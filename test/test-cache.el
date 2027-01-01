;;; test-cache.el --- Tests for the shared SQLite projection  -*- lexical-binding: t -*-

(require 'ert)
(require 'ert-x)
(require 'org-glance-cache)

(ert-deftest org-glance-test:change-log-cursor-shares-the-projection-transaction ()
  "Commit the scoped cursor with its rows and reject stale publication."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "cursor-row" "* Original"))
    (let ((portable "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
          (local "local/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl"))
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (sqlite-execute db "CREATE TABLE change_log_cursor (segment TEXT PRIMARY KEY, byte_offset INTEGER NOT NULL, prefix_sha256 TEXT NOT NULL)")
         (sqlite-execute db "INSERT INTO change_log_cursor VALUES (?,65,'prototype')"
                         (vector portable))
         (should-not (org-glance-cache:log-cursor db portable))
         (should-error
          (org-glance-cache:with-log-cursor
           db portable :next 30
           :publish
           (lambda ()
             (sqlite-execute db "UPDATE headline SET title='Interrupted'")
             (error "interrupt before commit"))))
         (should-not (org-glance-cache:log-cursor db portable))
         (should (equal '(("Original")) (sqlite-select db "SELECT title FROM headline")))
         (org-glance-cache:with-log-cursor db portable :next 0 :publish #'ignore)
         (let ((held (org-glance-cache:log-cursor db portable)))
           (should (equal 0 held))
           (org-glance-cache:with-log-cursor
            db portable :expected held :next 30
            :publish (lambda () (sqlite-execute db "UPDATE headline SET title='Observed'")))
           (should-error
            (org-glance-cache:with-log-cursor
             db portable :expected held :next 65
             :publish (lambda () (sqlite-execute db "DELETE FROM headline")))))
         (dolist (next '(-1 0 65537))
           (should-error
            (org-glance-cache:with-log-cursor
             db portable :expected 30 :next next
             :publish (lambda () (sqlite-execute db "DELETE FROM headline")))))
         (should-error
          (org-glance-cache:with-log-cursor
           db "../8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl"
           :next 30 :publish (lambda () (sqlite-execute db "DELETE FROM headline"))))
         (should-not (org-glance-cache:log-cursor db local))
         (org-glance-cache:with-log-cursor db local :next 65 :publish #'ignore)))
      (org-glance-test:with-sqlite (reader (org-glance-cache:path graph))
        (should (equal 30 (org-glance-cache:log-cursor reader portable)))
        (should (equal 65 (org-glance-cache:log-cursor reader local)))
        (should (equal '(("Observed")) (sqlite-select reader "SELECT title FROM headline")))))))

(ert-deftest org-glance-test:change-log-cursor-retries-after-quit ()
  "Roll back interrupted publication before retrying on the same connection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "cursor-row" "* Original"))
    (let ((segment "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl"))
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (org-glance-cache:with-log-cursor db segment :next 30 :publish #'ignore)
         (should
          (eq 'interrupted
              (condition-case nil
                  (org-glance-cache:with-log-cursor
                   db segment :expected 30 :next 65
                   :publish (lambda ()
                              (sqlite-execute db "DELETE FROM headline")
                              (signal 'quit nil)))
                (quit 'interrupted))))
         (should (equal 30 (org-glance-cache:log-cursor db segment)))
         (should (equal '(("Original")) (sqlite-select db "SELECT title FROM headline")))
         (org-glance-cache:with-log-cursor
          db segment :expected 30 :next 65 :publish #'ignore)
         (should (equal 65 (org-glance-cache:log-cursor db segment))))))))

(ert-deftest org-glance-test:change-log-cursor-is-excluded-from-legacy-import ()
  "Discard private segment positions when importing legacy projection rows."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "cursor-row" "* Original"))
    (let* ((segment "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (target (org-glance-cache:path graph))
           (legacy (org-glance-graph:cache-file graph "glance.sqlite3")))
      (org-glance-test:with-sqlite (db target)
        (org-glance-cache:with-log-cursor db segment :next 30 :publish #'ignore)
        (sqlite-execute db "PRAGMA user_version=6")
        (sqlite-execute db "VACUUM INTO ?" (vector legacy)))
      (delete-file target)
      (org-glance-cache--migrate graph)
      (org-glance-test:with-sqlite (reader target)
        (should (equal '(("Original"))
                       (sqlite-select reader "SELECT title FROM headline")))
        (should-not (org-glance-cache:log-cursor reader segment))))))

(ert-deftest org-glance-test:graph-live-point-read-uses-one-cache-lookup ()
  "The public ID lookup delegates directly to the committed cache index."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "point-read" "* TODO Point read"))
    (setf (org-glance-graph:-meta-cache graph) nil)
    (let ((lookups 0)
          (original (symbol-function 'org-glance-cache:headline)))
      (cl-letf (((symbol-function 'org-glance-cache:headline)
                 (lambda (&rest args)
                   (cl-incf lookups)
                   (apply original args)))
                ((symbol-function 'org-glance-graph--ensure-cache)
                 (lambda (&rest _) (ert-fail "point read rebuilt the WAL cache")))
                ((symbol-function 'org-glance-cache:authority)
                 (lambda (&rest _) (ert-fail "point read decoded all families"))))
        (should (equal "Point read"
                       (org-glance-headline-metadata:title
                        (org-glance-graph:live-meta graph "point-read"))))
        (should (= 1 lookups))))))

(ert-deftest org-glance-test:interactive-reads-use-committed-cache-only ()
  "List and point reads neither scan the WAL nor enter cache maintenance."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "fast-read" "* TODO Fast read :work:"))
    (setf (org-glance-graph:-meta-cache graph) nil)
    (cl-letf (((symbol-function 'org-glance-graph--wal-headlines)
               (lambda (&rest _) (ert-fail "interactive WAL census")))
              ((symbol-function 'org-glance-graph--ensure-cache)
               (lambda (&rest _) (ert-fail "interactive WAL cache rebuild")))
              ((symbol-function 'org-glance-cache--transaction)
               (lambda (&rest _) (ert-fail "interactive cache maintenance"))))
      (let ((rows (org-glance-cache:headlines graph))
            (one (org-glance-cache:headline graph "fast-read")))
        (should (equal '("fast-read")
                       (mapcar #'org-glance-headline-metadata:id rows)))
        (should (equal "Fast read"
                       (org-glance-headline-metadata:title one)))))))

(ert-deftest org-glance-test:transient-action-models-never-start-a-census ()
  "Materialize, Open link, and Overview consume the committed projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add
     graph
     (org-glance-test:headline
      "entry" "* TODO Entry :work:" "[[https://example.invalid][Jump]]"))
    (setf (org-glance-graph:-meta-cache graph) nil)
    (cl-letf (((symbol-function 'org-glance-graph--wal-headlines)
               (lambda (&rest _) (ert-fail "transient WAL census")))
              ((symbol-function 'org-glance-graph--ensure-cache)
               (lambda (&rest _) (ert-fail "transient WAL cache rebuild")))
              ((symbol-function 'org-glance-cache--transaction)
               (lambda (&rest _) (ert-fail "transient cache maintenance"))))
      (should (= 1 (length (org-glance-material:candidates graph))))
      (should (= 1 (length
                    (org-glance-material:candidates
                     graph #'org-glance-headline-metadata:linked?))))
      (should (string-match-p "Entry" (org-glance-overview:render graph)))
      (should (= 1 (length (org-glance-table--rows graph #'always))))
      (cl-letf (((symbol-function 'org-glance-cache:headlines)
                 (lambda (&rest _) (ert-fail "materialize full cache scan")))
                ((symbol-function 'org-glance-graph:refresh-external)
                 (lambda (&rest _) (ert-fail "materialize external refresh"))))
        (let ((buffer (org-glance-material:open graph "entry")))
          (unwind-protect
              (should (buffer-live-p buffer))
            (when (buffer-live-p buffer)
              (kill-buffer buffer))))))))

(ert-deftest org-glance-test:shared-cache-projects-distinct-digests ()
  "The shared row keeps raw-file and org-glance content hashes distinct."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* TODO Alpha :work:"
                                "[[glance:b?kind=blocks][Beta]]"))
    (org-glance-graph:add graph (org-glance-test:headline "b" "* Beta"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (should (equal (list (list org-glance-cache:version)) (sqlite-select db "PRAGMA user_version")))
      (should
       (equal
        '(("headline_event") ("headline_family")
          ("headline_payload_observation") ("headline_projection"))
        (sqlite-select
         db
         "SELECT name FROM sqlite_master WHERE (type='table' AND name LIKE 'headline_%') OR name='producer_projection' ORDER BY name")))
      (should
       (equal '(("headline_projection" 0))
              (sqlite-select
               db
               "SELECT 'headline_projection',\"notnull\" FROM pragma_table_info('headline_projection') WHERE name='event_id'")))
      (should
       (equal '(("headline_projection_metadata"))
              (sqlite-select
               db
               "SELECT name FROM sqlite_master WHERE type='index' AND name IN ('headline_projection_metadata','producer_projection_metadata') ORDER BY name")))
      (should (equal nil
                     (sqlite-select
                      db
                      "SELECT name FROM sqlite_master WHERE type='table' AND name='glance_payload'")))
      (should
       (equal '(("a" "live") ("b" "live"))
              (sqlite-select
               db
               "SELECT logical_id,state FROM headline_family ORDER BY logical_id")))
      (should (equal '((2))
                     (sqlite-select db "SELECT count(*) FROM headline_event")))
      (pcase-let* ((`((,envelope ,fingerprint))
                    (sqlite-select
                     db
                     "SELECT headline_event.envelope,headline_family.family_fingerprint FROM headline_event JOIN headline_family USING(logical_id) WHERE logical_id='a'"))
                   (event (json-parse-string envelope :object-type 'plist)))
        (should (= 2 (plist-get event :version)))
        (should (equal "snapshot-published" (plist-get event :event)))
        (should-not (plist-member event :kind))
        (should (equal fingerprint (secure-hash 'sha256 envelope))))
      (should
       (equal '(("a" "current") ("b" "current"))
              (sqlite-select
               db
               "SELECT logical_id,role FROM headline_projection ORDER BY logical_id")))
      (pcase-let ((`((,digest ,content-hash ,producer))
                   (sqlite-select
                    db
                    "SELECT org_headline.digest,content_hash,org_headline.producer FROM org_headline JOIN headline USING(id) WHERE headline.org_id='a'")))
        (should (= 64 (length digest)))
        (should (= 40 (length content-hash)))
        (should-not (equal digest content-hash))
        (should (equal "org-glance" producer)))
      (should (equal '(("a" "b" "blocks" "row"))
                     (sqlite-select
                      db
                      "SELECT src_headline.org_id,dst_headline.org_id,kind,via FROM edge JOIN headline AS src_headline ON edge.src=src_headline.id JOIN headline AS dst_headline ON edge.dst=dst_headline.id"))))
    (let ((metadata (org-glance-cache:metadata graph "a")))
      (should (org-glance-headline-metadata? metadata))
      (should (equal "Alpha" (org-glance-headline-metadata:title metadata))))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute
       db "UPDATE org_headline SET digest='stale' WHERE id=(SELECT id FROM headline WHERE org_id='a')"))
    (should (equal "Alpha"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:metadata graph "a"))))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute
       db
       "UPDATE org_headline SET digest=(SELECT digest FROM headline WHERE org_id='a') WHERE id=(SELECT id FROM headline WHERE org_id='a')")
      (sqlite-execute
       db "UPDATE org_headline SET content_hash='stale' WHERE id=(SELECT id FROM headline WHERE org_id='a')"))
    (should (equal "Alpha"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:metadata graph "a"))))))

(ert-deftest org-glance-test:cache-edge-projection-skips-an-absent-source ()
  "Skip derived edges whose source has no admitted cache Row."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "target" "* Target"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (let ((metadata (make-org-glance-headline-metadata
                       :id "absent" :title "Absent" :tags []
                       :relations '(("target" . "blocks")))))
        (org-glance-cache--project-edges db metadata)
        (should (equal '((0)) (sqlite-select db "SELECT count(*) FROM edge")))))))

(ert-deftest org-glance-test:cache-revival-walk-handles-deep-history ()
  "Walk deep immutable ancestry without consuming Lisp evaluation depth."
  (let* ((root "root")
         (parent root)
         (history (list (make-org-glance-version :id root :kind 'tombstone))))
    (dotimes (index 2000)
      (let ((id (format "child-%04d" index)))
        (push (make-org-glance-version
               :id id :kind 'snapshot :parents (list parent))
              history)
        (setq parent id)))
    (should (org-glance-cache--revived-p history parent))))

(ert-deftest org-glance-test:shared-cache-loss-rebuilds-without-touching-portable-files ()
  "A lost local cache rebuilds without writing or deleting portable files."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Alpha :work:"))
    (let ((portable (f-join (org-glance-graph:meta-path graph) "projections"))
          (cache (org-glance-cache:path graph)))
      (should-not (file-exists-p portable))
      (make-directory portable t)
      (org-glance--atomic-write (f-join portable "legacy.jsonl") "legacy\n")
      (dolist (suffix '("" "-shm" "-wal"))
        (ignore-errors (delete-file (concat cache suffix))))
      (should (equal "Alpha"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:metadata graph "a"))))
      (should (equal "legacy\n"
                     (f-read-text (f-join portable "legacy.jsonl") 'utf-8))))))

(ert-deftest org-glance-test:material-path-is-the-digest-verified-current-projection ()
  "The committed family pointer resolves exact bytes without a History scan."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "material-path" "* TODO Material path" "body"))
    (let ((path (cl-letf (((symbol-function 'org-glance-version:history)
                           (lambda (&rest _) (ert-fail "cache read inspected History"))))
                  (org-glance-cache:material-path graph "material-path"))))
      (should (file-exists-p path))
      (org-glance-test:write path "* TODO changed behind the cache\n")
      (should-not (org-glance-cache:material-path graph "material-path")))))

(ert-deftest org-glance-test:tag-filter-decodes-only-candidate-projections ()
  "A tag query lets SQLite exclude unrelated committed Rows before JSON decode."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "wanted" "* TODO Wanted :benchmark:")
      (org-glance-test:headline "other" "* TODO Other :unrelated:"))
    (let ((decoded 0)
          (original (symbol-function 'org-glance-cache--decode-metadata)))
      (cl-letf (((symbol-function 'org-glance-cache--decode-metadata)
                 (lambda (payload)
                   (cl-incf decoded)
                   (funcall original payload))))
        (should (equal '("wanted")
                       (mapcar #'org-glance-headline-metadata:id
                               (org-glance-cache:headlines-for-filter
                                graph '(:tags ("benchmark"))))))
        (should (= 1 decoded))))))

(ert-deftest org-glance-test:cache-snapshot-rows-render-current-once ()
  "Retained compatibility snapshots emit each current headline once."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "entry" "* Old :wrike:"))
    (dolist (title '("Middle" "Current"))
      (org-glance-test:with-open buffer (org-glance-material:open graph "entry")
        (with-current-buffer buffer
          (goto-char (point-min))
          (re-search-forward "^\\* .* :wrike:")
          (replace-match (concat "* " title " :wrike:") t t)
          (org-glance-test:save))))
    (org-glance-graph:add graph
      (org-glance-test:headline "other" "* Current :wrike:"))
    (let ((decoded 0)
          (decode (symbol-function 'org-glance-cache--decode-metadata)))
      (cl-letf (((symbol-function 'org-glance-graph:get-content)
                 (lambda (&rest _) (ert-fail "Overview read a blob")))
                ((symbol-function 'org-glance-cache--decode-metadata)
                 (lambda (payload) (cl-incf decoded) (funcall decode payload))))
        (dolist (filter '(nil (:tags ("wrike"))))
          (should (equal '("entry" "other")
                         (mapcar #'org-glance-headline-metadata:id
                                 (org-glance-cache:headlines-for-filter graph filter))))
          (setq decoded 0)
          (let ((text (org-glance-overview:render graph filter)))
            (should (equal '("entry" "other")
                           (org-glance-test--overview-ids text)))
            (should (= 2 (s-count-matches "^\\* Current" text))))
          (should (<= decoded 4)))
        (should (= 2 (length (org-glance-table--rows graph #'always))))))))

(defun org-glance-test--overview-ids (text)
  "Return the rendered headline IDs in TEXT."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (let (ids)
      (while (re-search-forward "^:ORG_GLANCE_ID: \\(.*\\)$" nil t)
        (push (match-string 1) ids))
      (nreverse ids))))

(ert-deftest org-glance-test:cache-snapshot-rows-preserve-family-selection ()
  "Historical rows cannot hide conflicts or retain a superseded tag."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "entry" "* Root :wrike:"))
    (let* ((dir (org-glance-graph:headline-data-path graph "entry"))
           (parent (org-glance-version:id
                    (car (org-glance-version:current dir "entry")))))
      (dolist (title '("Left" "Right"))
        (org-glance-version:write-snapshot
         dir "entry" (list parent) "glance"
         (org-glance-test:org-with-id (concat "* " title " :wrike:") "entry")))
      (org-glance-cache:reconcile-inventory graph)
      (dolist (filter '(nil (:tags ("wrike"))))
        (should (equal '("Left" "Right")
                       (sort (mapcar #'org-glance-headline-metadata:title
                                     (org-glance-cache:headlines-for-filter graph filter))
                             #'string<))))
      (org-glance-version:write-snapshot
       dir "entry" (mapcar #'org-glance-version:id
                           (org-glance-version:current dir "entry"))
       "glance" (org-glance-test:org-with-id "* Merged :home:" "entry"))
      (org-glance-cache:reconcile-inventory graph)
      (should-not (org-glance-cache:headlines-for-filter graph '(:tags ("wrike"))))
      (should (equal '("Merged")
                     (mapcar #'org-glance-headline-metadata:title
                             (org-glance-cache:headlines-for-filter
                              graph '(:tags ("home")))))))))

(ert-deftest org-glance-test:family-inventory-is-search-authority-without-wal ()
  "A complete immutable family is searchable without a metadata notification."
  (org-glance-test:with-graph graph
    (let* ((id "family-only")
           (dir (org-glance-graph:headline-data-path graph id))
           (contents (concat "* TODO Family authority :work:\n"
                             ":PROPERTIES:\n"
                             ":ORG_GLANCE_ID: " id "\n"
                             ":END:\n")))
      (org-glance-version:write-snapshot dir id nil "glance" contents 10)
      (org-glance-cache:reconcile-inventory graph)
      (let ((metadata (org-glance-graph:live-meta graph id)))
        (should (org-glance-headline-metadata? metadata))
        (should (equal "Family authority"
                       (org-glance-headline-metadata:title metadata))))
      (should (equal (list id)
                     (mapcar #'org-glance-headline-metadata:id
                             (org-glance-graph:headlines graph))))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should-not
         (equal '(("{}"))
                (sqlite-select
                 db
                 "SELECT record_payload FROM headline_projection WHERE logical_id='family-only'")))))))

(ert-deftest org-glance-test:local-family-is-searchable-and-keeps-its-authority ()
  "A local family participates in cache reads and subsequent writes."
  (org-glance-test:with-graph graph
    (let* ((id "local-family")
           (local (org-glance-graph:local-data-path graph))
           (dir (f-join local "lo" "cal-family"))
           (contents (org-glance-test:org-with-id
                      "* Local family :notification:" id)))
      (org-glance-version:write-snapshot dir id nil "glance" contents 10)
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal dir (org-glance-graph:headline-data-path graph id)))
      (should (equal "Local family"
                     (org-glance-headline-metadata:title
                      (org-glance-graph:live-meta graph id))))
      (should-not
       (cl-find-if
        (lambda (path) (string-prefix-p ".org-glance/local/" path))
        (org-glance-cache:checkpoint-source-paths graph)))
      (let ((path (org-glance-graph:put-content
                   graph (org-glance-test:headline
                          id "* Updated local :notification:"))))
        (should (string-prefix-p (file-name-as-directory local) path)))
      (should-not
       (file-directory-p
        (f-join (org-glance-graph:data-path graph) "lo" "cal-family"))))))

(ert-deftest org-glance-test:family-case-targeted-refresh ()
  "An existing graph follows a renamed family when a peer appends."
  (org-glance-test:with-graph graph
    (let* ((id "abMixed")
           (dir (org-glance-graph:headline-data-path graph id))
           (lower (downcase (file-name-nondirectory dir)))
           (moved (f-join (file-name-directory dir) lower))
           (root (org-glance-version:write-snapshot
                  dir id nil "glance" (org-glance-test:org-with-id "* First" id))))
      (org-glance-cache:reconcile-inventory graph t)
      (rename-file dir (concat dir "-temporary"))
      (rename-file (concat dir "-temporary") moved)
      (org-glance-version:write-snapshot
       moved id (list (org-glance-version:id root)) "glance"
       (org-glance-test:org-with-id "* Second" id))
      (org-glance-cache:reconcile-families graph (list id))
      (should (equal "Second" (org-glance-headline-metadata:title
                               (org-glance-graph:live-meta graph id))))
      (should (equal moved (org-glance-graph:headline-data-path graph id))))))

(ert-deftest org-glance-test:family-case-local-append ()
  "A local Snapshot keeps both its exact owner and actual directory."
  (org-glance-test:with-graph graph
    (let* ((id "Local-Case")
           (dir (f-join (org-glance-graph:local-data-path graph) "lo" "cal-case"))
           (root (org-glance-version:write-snapshot
                  dir id nil "glance" (org-glance-test:org-with-id "* Local" id))))
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal (list id) (mapcar #'org-glance-headline-metadata:id
                                       (org-glance-graph:headlines graph))))
      (should (equal dir (org-glance-graph:headline-data-path graph id)))
      (let ((file (org-glance-graph:put-content
                   graph (org-glance-test:headline id "* Updated"))))
        (should (string-prefix-p (file-name-as-directory dir) file))
        (should (equal (list (org-glance-version:id root))
                       (org-glance-version:parents
                        (car (org-glance-version:current dir id)))))))))

(ert-deftest org-glance-test:family-case-rejects-impostor ()
  "Directory spelling alone cannot authorize a second owner."
  (org-glance-test:with-graph graph
    (let* ((dir (f-join (org-glance-graph:data-path graph) "ar" "ticle"))
           (root (org-glance-version:write-snapshot
                  dir "Article" nil "glance"
                  (org-glance-test:org-with-id "* Original" "Article"))))
      (should-not (org-glance-version:history dir "article"))
      (should-error (org-glance-graph:put-content
                     graph (org-glance-test:headline "article" "* Impostor")))
      (should (equal (list (org-glance-version:id root))
                     (org-glance-version:inventory dir))))))

(cl-defun org-glance-test--split-event (directory &key id event parent title)
  "Write EVENT for ID with TITLE and optional PARENT under DIRECTORY."
  (let ((text (org-glance-test:org-with-id (concat "* " title) id "Body.")))
    (org-glance-test--write-family-event
     directory event
     (list :version 2 :event "snapshot-published" :headline id :id event
           :parents (if parent (vector parent) [])
           :contentSha256 (secure-hash 'sha256 text)
           :created "2026-12-23T00:00:00Z" :producer "glance")
     text)
    text))

(cl-defmacro org-glance-test--with-split ((graph id upper lower) &rest body)
  "Bind GRAPH, ID, UPPER and LOWER for a split chain and run BODY."
  (declare (indent 1))
  `(org-glance-test:with-graph ,graph
     (let* ((,id "AbMixed")
            (root (org-glance-graph:data-path ,graph))
            (,upper (f-join root "Ab" "Mixed"))
            (,lower (f-join root "ab" "Mixed")))
       (org-glance-test--split-event ,upper :id ,id :event "a" :title "First")
       (when (file-equal-p ,upper ,lower)
         (ert-skip "Requires distinct case variants"))
       (org-glance-test--split-event ,lower :id ,id :event "b" :parent "a" :title "Second")
       ,@body)))

(ert-deftest org-glance-test:split-family-cold-history ()
  "Rebuild one logical Row and retain exact read-only sources for both events."
  (org-glance-test--with-split (graph id upper lower)
    (let ((first (org-glance-version:data-file upper "a"))
          (second (org-glance-version:data-file lower "b")))
      (org-glance-cache:rebuild graph)
      (should (equal '("Second") (mapcar #'org-glance-headline-metadata:title
                                         (org-glance-graph:headlines graph))))
      (should (equal second (org-glance-graph:content-path graph id)))
      (should (equal (f-read-text second 'utf-8) (org-glance-graph:get-content graph id)))
      (pcase-dolist (`(,event ,file) (list (list "a" first) (list "b" second)))
        (let ((state (org-glance-cache:material-state graph id event)))
          (should (plist-get state :available))
          (should (equal file (plist-get state :path))))
        (org-glance-test:with-material (preview graph (concat id "/" event))
          (should buffer-read-only)
          (should (equal (f-read-text file 'utf-8) (buffer-string)))))
      (org-glance-test:with-material (buffer graph id)
        (should buffer-read-only)
        (should (equal (f-read-text second 'utf-8) (buffer-string))))
      (should-error (org-glance-material:restore graph id "a") :type 'user-error)
      (should-error (org-glance-graph:add graph (org-glance-test:headline id "* Edit"))
                    :type 'user-error)
      (should-error (org-glance-graph:delete graph id) :type 'user-error)
      (should (equal '("a") (org-glance-version:inventory upper)))
      (should (equal '("b") (org-glance-version:inventory lower))))))

(ert-deftest org-glance-test:split-family-warm-either-directory ()
  "Refresh either half and leave an unchanged split alone."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-cache:reconcile-inventory graph t)
    (pcase-dolist (`(,dir ,event ,parent ,title)
                   (list (list upper "c" "b" "Third") (list lower "d" "c" "Fourth")))
      (should (= 0 (org-glance-cache:reconcile-inventory graph)))
      (org-glance-test--split-event dir :id id :event event :parent parent :title title)
      (should (= 1 (org-glance-cache:reconcile-inventory graph)))
      (should (equal title (org-glance-headline-metadata:title
                            (org-glance-graph:live-meta graph id)))))
    (should (= 0 (org-glance-cache:reconcile-inventory graph)))))

(ert-deftest org-glance-test:split-family-conflict-and-rejection ()
  "Keep sibling tips visible and fold a rejection across directories."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-test--split-event upper :id id :event "c" :parent "a" :title "Third")
    (org-glance-cache:rebuild graph)
    (should (equal '("Second" "Third")
                   (mapcar #'org-glance-headline-metadata:title
                           (org-glance-cache:conflict-headlines graph id))))
    (should-error (org-glance-graph:get-content graph id) :type 'user-error)
    (should-error (org-glance-material:open graph id) :type 'user-error)
    (org-glance-test--write-family-event
     lower "reject-c"
     (list :version 2 :event "leaves-rejected" :headline id :id "reject-c"
           :targets ["c"] :observedLeaves ["b" "c"] :contentSha256 nil
           :created "2026-12-23T00:00:01Z" :producer "glance"))
    (org-glance-cache:reconcile-inventory graph)
    (should (equal "Second" (org-glance-headline-metadata:title
                             (org-glance-graph:live-meta graph id))))
    (should (equal '("b" "c") (plist-get (org-glance-cache:material-state graph id)
                                          :frontier)))
    (should (equal (f-read-text (org-glance-version:data-file upper "c") 'utf-8)
                   (org-glance-graph:get-content graph (concat id "/c"))))))

(ert-deftest org-glance-test:split-family-retains-committed-on-damage ()
  "Refuse a missing parent or a damaged or linked child and retain the Row."
  (org-glance-test--with-split (graph id upper lower)
    (let* ((file (org-glance-version:data-file lower "b"))
           (text (f-read-text file 'utf-8))
           (outside (f-join (org-glance-graph:directory graph) "outside.org")))
      (org-glance-cache:rebuild graph)
      (dolist (damage '(digest link parent))
        (pcase damage
          ('digest (f-write-text "* Replaced" 'utf-8 file))
          ('link (f-write-text text 'utf-8 outside)
                 (make-symbolic-link outside file t))
          ('parent (delete-file file)
                   (f-write-text text 'utf-8 file)
                   (org-glance-test--split-event
                    upper :id id :event "c" :parent "missing" :title "Dangling")))
        (should-error (org-glance-cache:reconcile-inventory graph t))
        (should (equal "Second" (org-glance-headline-metadata:title
                                 (org-glance-cache:headline graph id))))))))

(ert-deftest org-glance-test:split-family-checkpoint-paths ()
  "Seal and hydrate both physical event paths without inventing a location."
  (require 'org-glance-checkpoint)
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-cache:reconcile-inventory graph t)
    (let ((paths (org-glance-cache:checkpoint-source-paths graph)))
      (pcase-dolist (`(,dir ,event) (list (list upper "a") (list lower "b")))
        (dolist (name '("meta.json" "data.org"))
          (should (member (file-relative-name
                           (f-join (org-glance-version:path dir event) name)
                           (org-glance-graph:directory graph))
                          paths)))))
    (should (org-glance-checkpoint:seal graph "split-reader"))
    (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
    (should (equal (org-glance-version:data-file upper "a")
                   (plist-get (org-glance-cache:material-state graph id "a") :path)))
    (should (equal (org-glance-version:data-file lower "b")
                   (plist-get (org-glance-cache:material-state graph id) :path)))))

(ert-deftest org-glance-test:split-family-replay ()
  "Commit the observed title with its cursor and hold a broken successor."
  (require 'org-glance-change-log)
  (org-glance-test--with-split (graph id upper lower)
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (put (org-glance-change-log:encode "put" id "b"))
           (next (concat put (org-glance-change-log:encode "put" id "c"))))
      (should (equal (length put) (org-glance-cache:consume-log-segment graph key put)))
      (should (equal "Second" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph id))))
      (org-glance-test--split-event upper :id id :event "c" :parent "b" :title "Third")
      (let ((path (org-glance-version:data-file lower "b")))
        (f-write-text "* Broken" 'utf-8 path))
      (should (equal (length put) (org-glance-cache:consume-log-segment graph key next)))
      (should (equal "Second" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph id)))))))

(ert-deftest org-glance-test:split-family-refuses-different-owners ()
  "Never fold two exact owners or combine roots to satisfy a parent."
  (org-glance-test--with-split (graph id upper lower)
    (let ((local (f-join (org-glance-graph:local-data-path graph) "Ab" "Mixed")))
      (make-directory (file-name-directory local) t)
      (rename-file lower local)
      (should-error (org-glance-cache:rebuild graph))
      (should-error (org-glance-graph:get-content graph id))
      (delete-directory local t)
      (org-glance-test--split-event lower :id "abMixed" :event "b"
                                    :parent "a" :title "Impostor")
      (should-error (org-glance-cache:rebuild graph))
      (should-error (org-glance-graph:get-content graph id)))))

(ert-deftest org-glance-test:split-family-observation-race ()
  "Discard a staged update when a peer damages a just-read parent."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-cache:rebuild graph)
    (org-glance-test--split-event lower :id id :event "c" :parent "b" :title "Third")
    (let ((read (symbol-function 'org-glance-version--read-payload))
          (first (org-glance-version:data-file upper "a"))
          changed)
      (cl-letf (((symbol-function 'org-glance-version--read-payload)
                 (lambda (path)
                   (prog1 (funcall read path)
                     (when (and (not changed) (equal path first))
                       (setq changed t)
                       (f-write-text "* Damaged during census" 'utf-8 first))))))
        (should-error (org-glance-cache:reconcile-inventory graph t)))
      (should changed)
      (should (equal "Second" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph id)))))))

(ert-deftest org-glance-test:split-family-warm-root-change ()
  "Rebind both exact paths after a peer relocates a complete split."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-cache:reconcile-inventory graph t)
    (let* ((local (org-glance-graph:local-data-path graph))
           (first (f-join local "Ab" "Mixed"))
           (second (f-join local "ab" "Mixed")))
      (make-directory (file-name-directory first) t)
      (make-directory (file-name-directory second) t)
      (rename-file upper first)
      (rename-file lower second)
      (org-glance-cache:reconcile-inventory graph)
      (should (equal (org-glance-version:data-file first "a")
                     (plist-get (org-glance-cache:material-state graph id "a") :path)))
      (should (equal (org-glance-version:data-file second "b")
                     (plist-get (org-glance-cache:material-state graph id) :path)))
      (should (= 0 (org-glance-cache:reconcile-inventory graph))))))

(ert-deftest org-glance-test:split-family-bootstrap-cursor ()
  "Publish a verified split cursor with the census before the second capture."
  (require 'org-glance-change-log)
  (org-glance-test--with-split (graph id upper lower)
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (put (org-glance-change-log:encode "put" id "b"))
           captured offset)
      (org-glance-cache:reconcile-log-cache
       graph
       (lambda ()
         (when captured
           (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
             (setq offset (org-glance-cache:log-cursor db key))))
         (setq captured t)
         (list (cons key put))))
      (should (equal (length put) offset)))))

(ert-deftest org-glance-test:split-family-linked-alias ()
  "Require the census and point reader to refuse an extra linked spelling."
  (org-glance-test--with-split (graph id upper lower)
    (make-symbolic-link lower (f-join (file-name-directory upper) "MIXED"))
    (should-error (org-glance-graph:content-path graph id))
    (should-error (org-glance-cache:rebuild graph))))

(ert-deftest org-glance-test:split-family-checkpoint-work ()
  "Bound full family observations per checkpoint independently of depth."
  (require 'org-glance-checkpoint)
  (org-glance-test--with-split (graph id upper lower)
    (let ((observe (symbol-function 'org-glance-version--observe-directories))
          samples)
      (dolist (stage '(short extended))
        (when (eq stage 'extended)
          (org-glance-test--split-event upper :id id :event "c" :parent "b" :title "Third")
          (org-glance-test--split-event lower :id id :event "d" :parent "c" :title "Fourth"))
        (org-glance-cache:reconcile-inventory graph t)
        (let ((count 0))
          (cl-letf (((symbol-function 'org-glance-version--observe-directories)
                     (lambda (&rest args) (cl-incf count) (apply observe args))))
            (org-glance-cache:checkpoint-source-paths graph)
            (push count samples)
            (setq count 0)
            (should (org-glance-checkpoint:seal graph "split-reader"))
            (push count samples)
            (setq count 0)
            (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
            (push count samples))))
      (should (equal (seq-take samples 3) (nthcdr 3 samples))))))

(ert-deftest org-glance-test:split-family-unreadable-heading ()
  "Keep the last readable Row when a valid digest covers malformed Org."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-cache:rebuild graph)
    (org-glance-version:write-snapshot upper id '("b") "glance" "No heading here")
    (should-error (org-glance-cache:reconcile-inventory graph t))
    (should (equal "Second" (org-glance-headline-metadata:title
                             (org-glance-cache:headline graph id))))))

(ert-deftest org-glance-test:split-family-targeted-refresh-race ()
  "Keep the old projection if a split changes during targeted preparation."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-cache:rebuild graph)
    (org-glance-test--split-event lower :id id :event "c" :parent "b" :title "Third")
    (let ((observe (symbol-function 'org-glance-cache--payload-observation))
          changed)
      (cl-letf (((symbol-function 'org-glance-cache--payload-observation)
                 (lambda (&rest args)
                   (unless changed
                     (setq changed t)
                     (f-write-text "* Corrupt" 'utf-8 (org-glance-version:data-file upper "a")))
                   (apply observe args))))
        (should-error (org-glance-cache:reconcile-families graph (list id))))
      (should changed)
      (should (equal "Second" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph id)))))))

(ert-deftest org-glance-test:split-family-missing-accepted-sibling ()
  "Preserve the verified read-only projection when a known sibling vanishes."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-test--split-event upper :id id :event "c" :parent "a" :title "Third")
    (org-glance-cache:rebuild graph)
    (let ((before (org-glance-cache:material-state graph id "b")))
      (should (plist-get before :read-only))
      (should (plist-get before :verified))
      (should (equal '("b" "c") (plist-get before :frontier)))
      (delete-directory (org-glance-version:path upper "c") t)
      (dolist (refresh (list (lambda () (org-glance-cache:reconcile-inventory graph))
                             (lambda () (org-glance-cache:reconcile-families graph (list id)))
                             (lambda () (org-glance-cache:rebuild graph))))
        (condition-case nil (funcall refresh) (error nil))
        (should (equal before (org-glance-cache:material-state graph id "b")))))))

(cl-defun org-glance-test--family-diagnostic (&key census local)
  "Check a family conflict during CENSUS or lookup, across roots if LOCAL."
  (org-glance-test:with-graph graph
    (let* ((id "abMixed")
           (root (org-glance-graph:data-path graph))
           (dir (org-glance-graph:headline-data-path graph id))
           (other (if local
                      (f-join (org-glance-graph:local-data-path graph) "ab" "Mixed")
                    (f-join root "ab" "mixed"))))
      (org-glance-version:write-snapshot
       dir id nil "glance" (org-glance-test:org-with-id "* Café plans" id))
      (when (file-equal-p dir other)
        (ert-skip "Requires distinct case variants"))
      (org-glance-cache:reconcile-inventory graph t)
      (make-directory (file-name-directory other) t)
      (copy-directory dir other)
      (let* ((failure (should-error
                       (if census
                           (org-glance-cache:reconcile-inventory graph t)
                         (org-glance-graph:headline-data-path graph id))
                       :type 'user-error))
             (message (error-message-string failure))
             (case-fold-search nil))
        (should (string-match-p (if local "portable and local storage"
                                  "Ambiguous locations") message))
        (unless local (should (string-search root message)))
        (should (string-search id message))
        (should (string-search "Café plans" message))))))

(ert-deftest org-glance-test:family-diagnostic-lookup ()
  (org-glance-test--family-diagnostic))

(ert-deftest org-glance-test:family-diagnostic-census ()
  (org-glance-test--family-diagnostic :census t))

(ert-deftest org-glance-test:family-diagnostic-lookup-across-roots ()
  (org-glance-test--family-diagnostic :local t))

(ert-deftest org-glance-test:family-diagnostic-census-across-roots ()
  (org-glance-test--family-diagnostic :census t :local t))

(ert-deftest org-glance-test:family-diagnostic-current-titles ()
  "Report each current title even when a parent's clock was ahead."
  (org-glance-test:with-graph graph
    (let* ((id "abMixed")
           (dir (org-glance-graph:headline-data-path graph id))
           (other (f-join (org-glance-graph:local-data-path graph) "ab" "Mixed"))
           (text (org-glance-test:org-with-id "* Superseded" id))
           (parent (org-glance-version:prepare
                    dir id :producer "glance" :kind 'snapshot :contents text)))
      (setf (org-glance-version:created parent) "2099-01-01T00:00:00Z")
      (org-glance-version--publish parent text)
      (org-glance-version:write-snapshot
       dir id (list (org-glance-version:id parent)) "glance"
       (org-glance-test:org-with-id "* Revised" id))
      (org-glance-version:write-snapshot
       other id nil "glance" (org-glance-test:org-with-id "* Independent" id))
      (let ((message (error-message-string
                      (should-error (org-glance-cache:reconcile-inventory graph t)
                                    :type 'user-error))))
        (should (string-search "Independent" message))
        (should (string-search "Revised" message))
        (should-not (string-search "Superseded" message))))))

(ert-deftest org-glance-test:family-diagnostic-linked-payload ()
  "Refuse a duplicate without reading a linked Snapshot for its title."
  (org-glance-test:with-graph graph
    (let* ((id "abMixed")
           (dir (org-glance-graph:headline-data-path graph id))
           (other (f-join (org-glance-graph:local-data-path graph) "ab" "Mixed"))
           (event (org-glance-version:write-snapshot
                   dir id nil "glance" (org-glance-test:org-with-id "* Linked" id)))
           (path (org-glance-version:data-file dir (org-glance-version:id event)))
           (target (f-join (org-glance-graph:directory graph) "outside.org"))
           (read-bytes (symbol-function 'f-read-bytes))
           accessed)
      (rename-file path target)
      (make-symbolic-link target path)
      (org-glance-version:write-tombstone other id nil "glance")
      (cl-letf (((symbol-function 'f-read-bytes)
                 (lambda (file &rest args)
                   (when (equal (file-truename file) target) (setq accessed t))
                   (apply read-bytes file args))))
        (let ((message (error-message-string
                        (should-error (org-glance-graph:headline-data-path graph id)
                                      :type 'user-error))))
          (should (string-search id message))
          (should (string-search "portable and local storage" message))
          (should-not (string-search "Linked" message))
          (should-not accessed))))))

(ert-deftest org-glance-test:malformed-root-diagnostic ()
  "Omit descendant titles when a family has a malformed root."
  (org-glance-test:with-graph graph
    (dolist (root (org-glance-graph:data-paths graph))
      (org-glance-version:write-snapshot
       (f-join root "ar" "ticle") "article" nil "glance"
       (org-glance-test:org-with-id "*\t Root" "article" "** Child")))
    (let ((message (error-message-string
                    (should-error (org-glance-cache:reconcile-inventory graph t)
                                  :type 'user-error))))
      (should (string-search "article" message))
      (should-not (string-search "Child" message)))))

(ert-deftest org-glance-test:family-diagnostic-without-title ()
  "Keep the original refusal for a duplicate without a readable title."
  (org-glance-test:with-graph graph
    (let ((id "untitled"))
      (dolist (root (org-glance-graph:data-paths graph))
        (org-glance-version:write-tombstone
         (f-join root "un" "titled") id nil "glance"))
      (let ((message (error-message-string
                      (should-error (org-glance-cache:reconcile-inventory graph t)
                                    :type 'user-error))))
        (should (string-search id message))
        (should (string-search "portable and local storage" message))
        (should-not (string-search "nil" message))))))

(ert-deftest org-glance-test:family-case-ambiguous-owners ()
  "A census must refuse conflicting exact owners even in one directory."
  (org-glance-test:with-graph graph
    (let ((dir (f-join (org-glance-graph:data-path graph) "ar" "ticle")))
      (dolist (id '("Article" "article"))
        (org-glance-version:write-snapshot
         dir id nil "glance" (org-glance-test:org-with-id "* Conflict" id)))
      (should-error (org-glance-cache:reconcile-inventory graph t)))))

(ert-deftest org-glance-test:family-case-separate-authorities ()
  "Portable and local owners stay distinct until their exact IDs coincide."
  (org-glance-test:with-graph graph
    (let ((portable (f-join (org-glance-graph:data-path graph) "ar" "ticle"))
          (local (f-join (org-glance-graph:local-data-path graph) "Ar" "ticle")))
      (org-glance-version:write-snapshot
       portable "Article" nil "glance" (org-glance-test:org-with-id "* Portable" "Article"))
      (org-glance-version:write-snapshot
       local "article" nil "glance" (org-glance-test:org-with-id "* Local" "article"))
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal portable (org-glance-graph:headline-data-path graph "Article")))
      (should (equal local (org-glance-graph:headline-data-path graph "article")))
      (delete-directory local t)
      (org-glance-version:write-snapshot
       local "Article" nil "glance" (org-glance-test:org-with-id "* Duplicate" "Article"))
      (should-error (org-glance-cache:reconcile-inventory graph t)))))

(ert-deftest org-glance-test:duplicate-storage-authority-is-refused ()
  "A family present in both storage roots has no implicit winner."
  (org-glance-test:with-graph graph
    (let* ((id "duplicate-family")
           (contents (org-glance-test:org-with-id "* Duplicate" id))
           (portable (f-join (org-glance-graph:data-path graph)
                             "du" "plicate-family"))
           (local (f-join (org-glance-graph:local-data-path graph)
                          "du" "plicate-family")))
      (make-directory (f-join portable "versions") t)
      (org-glance-test:write (f-join local "data.org") contents)
      (should (equal (list id) (org-glance-cache--family-ids graph t)))
      (should-not (org-glance-cache--family-ids graph))
      (org-glance-version:write-snapshot portable id nil "glance" contents 10)
      (org-glance-version:write-snapshot local id nil "glance" contents 10)
      (should-error (org-glance-graph:headline-data-path graph id)
                    :type 'error)
      (should-error (org-glance-cache:reconcile-inventory graph t)
                    :type 'error))))

(ert-deftest org-glance-test:family-inventory-overrides-stale-wal-metadata ()
  "A reconciled current Snapshot wins over an older compatibility-WAL Row."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "family" "* Version one"))
    (let* ((dir (org-glance-graph:headline-data-path graph "family"))
           (leaf (car (org-glance-version:current dir "family"))))
      (org-glance-version:write-snapshot
       dir "family" (list (org-glance-version:id leaf)) "glance"
       "* Version two\n:PROPERTIES:\n:ORG_GLANCE_ID: family\n:END:\n"))
    (org-glance-cache:reconcile-inventory graph)
    (should
     (equal "Version two"
            (org-glance-headline-metadata:title
             (org-glance-graph:get-headline graph "family"))))))

(ert-deftest org-glance-test:family-authority-join-scales-linearly ()
  "Joining WAL and family Rows performs bounded metadata identity reads."
  (let* ((count 64)
         (metas
          (cl-loop for index below count
                   for id = (format "linear-%03d" index)
                   collect (make-org-glance-headline-metadata
                            :id id :title id :tags [])))
         (families
          (mapcar (lambda (meta)
                    (list (org-glance-headline-metadata:id meta) "live" "event"))
                  metas))
         (authority (list :families families :headlines metas :revived nil))
         (reads 0)
         (original-id
          (symbol-function 'org-glance-headline-metadata:id))
         (graph (make-org-glance-graph :directory default-directory)))
    (cl-letf (((symbol-function 'org-glance-cache:authority)
               (lambda (_graph) authority))
              ((symbol-function 'org-glance-graph--wal-headlines)
               (lambda (_graph) metas))
              ((symbol-function 'org-glance-headline-metadata:id)
               (lambda (metadata)
                 (cl-incf reads)
                 (funcall original-id metadata))))
      (should (= count (length (org-glance-graph:headlines graph))))
      (should (< reads (* 8 count))))))

(cl-defun org-glance-test--commit-graph (graph message &key init)
  "Commit all changes in GRAPH with MESSAGE, initializing Git when INIT is set."
  (let ((default-directory (org-glance-graph:directory graph)))
    (when init (should (= 0 (process-file "git" nil nil nil "init" "-q"))))
    (should (= 0 (process-file "git" nil nil nil "add" "-A")))
    (should (= 0 (process-file "git" nil nil nil "-c" "user.name=Test"
                               "-c" "user.email=test@example.invalid"
                               "commit" "-qm" message)))))

(ert-deftest org-glance-test:clean-git-proof-skips-directory-stamps ()
  "A clean accepted Git state validates without walking family directories."
  (skip-unless (executable-find "git"))
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "git-proof" "* TODO Git proof"))
    (org-glance-test--commit-graph graph "fixture" :init t)
    (org-glance-cache:reconcile-inventory graph)
    (let ((stamps 0)
          (original (symbol-function 'org-glance-cache--path-stamp)))
      (cl-letf (((symbol-function 'org-glance-cache--path-stamp)
                 (lambda (&rest args)
                   (cl-incf stamps)
                   (apply original args))))
        (org-glance-test:reopen graph)
        (should (= 0 stamps))))))

(ert-deftest org-glance-test:dirty-git-proof-selects-complete-census ()
  "A worktree change invalidates the Git proof before directory fallback."
  (skip-unless (executable-find "git"))
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "git-dirty" "* TODO Git dirty"))
    (org-glance-test--commit-graph graph "fixture" :init t)
    (org-glance-cache:reconcile-inventory graph)
    (with-temp-buffer
      (insert "changed")
      (append-to-file (point-min) (point-max)
                      (org-glance-graph:content-path graph "git-dirty")))
    (let ((stamps 0)
          (original (symbol-function 'org-glance-cache--path-stamp)))
      (cl-letf (((symbol-function 'org-glance-cache--path-stamp)
                 (lambda (&rest args)
                   (cl-incf stamps)
                   (apply original args))))
        (org-glance-test:reopen graph)
        (should (> stamps 0))))))

(ert-deftest org-glance-test:split-family-clean-git-refresh ()
  "Follow a peer commit adding a child to either spelling."
  (org-glance-test--with-split (graph id upper lower)
    (org-glance-test--commit-graph graph "split before" :init t)
    (org-glance-cache:reconcile-inventory graph)
    (should (org-glance-cache--clean-git-proof graph))
    (org-glance-test--split-event upper :id id :event "c" :parent "b" :title "Third")
    (org-glance-test--commit-graph graph "peer appended")
    (org-glance-cache:reconcile-inventory graph)
    (should (equal "Third" (org-glance-headline-metadata:title
                            (org-glance-graph:live-meta graph id))))
    (should (= 0 (org-glance-cache:reconcile-inventory graph)))))

(ert-deftest org-glance-test:family-case-clean-git-deletion ()
  "A deleted physical spelling invalidates the exact owner's inventory proof."
  (org-glance-test:with-graph graph
    (let* ((id "Article-case")
           (dir (f-join (org-glance-graph:data-path graph) "ar" "ticle-case"))
           (snapshot (org-glance-version:write-snapshot
                      dir id nil "peer" (org-glance-test:org-with-id "* First" id))))
      (org-glance-test--commit-graph graph "before" :init t)
      (org-glance-cache:reconcile-inventory graph)
      (should (org-glance-cache--clean-git-proof graph))
      (should (equal "First" (org-glance-headline-metadata:title
                              (org-glance-graph:live-meta graph id))))
      (delete-directory dir t)
      (org-glance-test--commit-graph graph "remove physical family")
      (org-glance-cache:reconcile-inventory graph)
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should (equal (list (list id (org-glance-version:id snapshot) 0))
                       (sqlite-select
                        db "SELECT logical_id,event_id,verified=1 AND reconciled_epoch IS NOT NULL FROM headline_family LEFT JOIN headline_event USING(logical_id)")))))))

(ert-deftest org-glance-test:family-case-clean-git-replacement ()
  "Replacing a family invalidates the previous owner's proof at the same path."
  (org-glance-test:with-graph graph
    (let* ((dir (f-join (org-glance-graph:data-path graph) "ar" "ticle-case"))
           (old "Article-case")
           (new "article-case")
           (stable-dir (org-glance-graph:headline-data-path graph "stable-family"))
           (stable (org-glance-version:write-snapshot
                    stable-dir "stable-family" nil "peer"
                    (org-glance-test:org-with-id "* Stable" "stable-family")))
           (first (org-glance-version:write-snapshot
                   dir old nil "peer" (org-glance-test:org-with-id "* First" old))))
      (org-glance-test--commit-graph graph "before" :init t)
      (org-glance-cache:reconcile-inventory graph)
      (should (org-glance-cache--clean-git-proof graph))
      (should (org-glance-graph:live-meta graph old))
      (delete-directory dir t)
      (let ((second (org-glance-version:write-snapshot
                     dir new nil "peer" (org-glance-test:org-with-id "* Second" new))))
        (org-glance-test--commit-graph graph "replace family")
        (let ((reads 0)
              (read-bytes (symbol-function 'f-read-bytes)))
          (cl-letf (((symbol-function 'f-read-bytes)
                     (lambda (path)
                       (when (and (string-prefix-p stable-dir path)
                                  (string-suffix-p "/meta.json" path))
                         (cl-incf reads))
                       (funcall read-bytes path))))
            (org-glance-cache:reconcile-inventory graph))
          (should (zerop reads)))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (should (equal (list (list old (org-glance-version:id first) 0)
                               (list new (org-glance-version:id second) 1)
                               (list "stable-family" (org-glance-version:id stable) 1))
                         (sqlite-select
                          db "SELECT logical_id,event_id,verified=1 AND reconciled_epoch IS NOT NULL FROM headline_family LEFT JOIN headline_event USING(logical_id) ORDER BY logical_id"))))))))

(ert-deftest org-glance-test:clean-git-transition-folds-only-changed-families ()
  "A clean commit delta bypasses the complete family census."
  (skip-unless (executable-find "git"))
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "abversions" "* TODO Before")
                          (org-glance-test:headline "stable-family" "* TODO Stable"))
    (org-glance-test--commit-graph graph "before" :init t)
    (org-glance-cache:reconcile-inventory graph)
    (let* ((dir (org-glance-graph:headline-data-path graph "abversions"))
           (leaf (car (org-glance-version:current dir "abversions"))))
      (org-glance-version:write-snapshot
       dir "abversions" (list (org-glance-version:id leaf)) "peer"
       (org-glance-test:org-with-id "* DONE After" "abversions")))
    (org-glance-test--commit-graph graph "after")
    (let ((folded nil)
          (original (symbol-function 'org-glance-cache--prepare-family)))
      (cl-letf (((symbol-function 'org-glance-cache--family-ids)
                 (lambda (_graph) (ert-fail "clean delta entered full census")))
                ((symbol-function 'org-glance-cache--prepare-family)
                 (lambda (held-graph id &rest inventory)
                   (push id folded)
                   (apply original held-graph id inventory))))
        (should (= 1 (org-glance-cache:reconcile-inventory graph)))
        (should (equal '("abversions") folded))))
    (should (equal "After"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:metadata graph "abversions"))))))

(ert-deftest org-glance-test:family-damage-keeps-precise-logical-recovery-rows ()
  "Damaged Snapshot payloads remain searchable with precise recovery state."
  (org-glance-test:with-graph graph
    (dolist (case '(("family-mismatch" . "mismatch")
                    ("family-missing" . "missing")
                    ("family-unparseable" . "unparseable")))
      (let* ((id (car case))
             (wanted (cdr case))
             (dir (org-glance-graph:headline-data-path graph id))
             (version (org-glance-version:write-snapshot
                       dir id nil "glance"
                       (concat "* Recovery source\n:PROPERTIES:\n"
                               ":ORG_GLANCE_ID: " id "\n:END:\n") 10))
             (path (org-glance-version:data-file
                    dir (org-glance-version:id version))))
        (cond
         ((equal wanted "missing") (delete-file path))
         ((equal wanted "mismatch")
          (write-region
           (concat "* Changed recovery source\n:PROPERTIES:\n"
                   ":ORG_GLANCE_ID: " id "\n:END:\n")
           nil path nil 'silent))
         (t
          (let ((coding-system-for-write 'no-conversion))
            (write-region (unibyte-string #xff #xfe) nil path nil 'silent))))))

    (org-glance-cache:refresh graph)

    (dolist (case '(("family-mismatch" . "mismatch")
                    ("family-missing" . "missing")
                    ("family-unparseable" . "unparseable")))
      (let* ((id (car case))
             (wanted (cdr case))
             (metadata (org-glance-graph:live-meta graph id)))
        (should (org-glance-headline-metadata? metadata))
        (should (equal wanted
                       (org-glance-headline-metadata:recovery metadata)))))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (should (equal '(("family-mismatch" "mismatch")
                       ("family-missing" "missing")
                       ("family-unparseable" "unparseable"))
                     (sqlite-select
                      db
                      "SELECT logical_id,payload_state FROM headline_payload_observation ORDER BY logical_id")))
      (should (equal '(("family-mismatch" 0 "recovery")
                       ("family-missing" 1 "recovery")
                       ("family-unparseable" 1 "recovery"))
                     (sqlite-select
                      db
                      "SELECT logical_id,event_id IS NULL,role FROM headline_projection ORDER BY logical_id"))))))

(ert-deftest org-glance-test:family-inventory-supersedes-stale-wal ()
  "A newer immutable Snapshot is searchable before any legacy notification."
  (org-glance-test:with-graph graph
    (let* ((id "family-stale")
           (dir (org-glance-graph:headline-data-path graph id)))
      (org-glance-graph:add
       graph (org-glance-test:headline id "* TODO Alpha"))
      (let* ((parent (car (org-glance-version:current dir id)))
             (contents (concat "* DONE Beta\n"
                               ":PROPERTIES:\n"
                               ":ORG_GLANCE_ID: " id "\n"
                               ":END:\n")))
        (let* ((revived
                (org-glance-version:write-snapshot
                 dir id (list (org-glance-version:id parent)) "glance" contents 10))
               (later
                (org-glance-version:write-snapshot
                 dir id (list (org-glance-version:id revived)) "glance" contents 10)))
          (org-glance-version:write-snapshot
           dir id (list (org-glance-version:id later)) "glance" contents 10)))

      (should (equal "Alpha"
                     (org-glance-headline-metadata:title
                      (car (org-glance-graph--wal-headlines graph)))))
      (org-glance-cache:refresh graph)
      (let ((metadata (org-glance-graph:live-meta graph id)))
        (should (equal "Beta" (org-glance-headline-metadata:title metadata)))
        (should (equal "DONE" (org-glance-headline-metadata:state metadata))))

      (org-glance-graph:delete graph id)
      (org-glance-cache:refresh graph)
      (should (eq 'tombstone (org-glance-graph:get-headline graph id)))
      (should-not (org-glance-graph:headlines graph))

      (let* ((parent (car (org-glance-version:current dir id)))
             (contents (concat "* TODO Gamma\n"
                               ":PROPERTIES:\n"
                               ":ORG_GLANCE_ID: " id "\n"
                               ":END:\n")))
        (org-glance-version:write-snapshot
         dir id (list (org-glance-version:id parent)) "glance" contents 10))
      (org-glance-cache:refresh graph)
      (let ((parses 0)
            (original (symbol-function 'json-parse-string)))
        (cl-letf (((symbol-function 'json-parse-string)
                   (lambda (&rest args)
                     (cl-incf parses)
                     (apply original args))))
          (should (member id (plist-get (org-glance-cache:authority graph) :revived)))
          (should (= 1 parses))))
      (should (equal "Gamma"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:metadata graph id))))
      (should (equal "Gamma"
                     (org-glance-headline-metadata:title
                      (org-glance-graph:get-headline graph id)))))))

(ert-deftest org-glance-test:family-inventory-retains-last-verified-projection ()
  "A partial event delivery cannot replace the last verified projection."
  (org-glance-test:with-graph graph
    (let* ((id "family-partial")
           (dir (org-glance-graph:headline-data-path graph id))
           (created "2026-10-10T00:00:00Z"))
      (org-glance-graph:add
       graph (org-glance-test:headline id "* TODO Root"))
      (let* ((root (car (org-glance-version:current dir id)))
             (root-id (org-glance-version:id root))
             (child "* DONE Child\n"))
        (org-glance-test--write-family-event
         dir "late-child"
         (list :version 2 :event "snapshot-published" :headline id
               :id "late-child" :parents ["missing-parent"]
               :contentSha256 (secure-hash 'sha256 child)
               :created created :producer "glance")
         child)

        (org-glance-cache:refresh graph)
        (should (equal "Root"
                       (org-glance-headline-metadata:title
                        (org-glance-graph:live-meta graph id))))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (should (equal '((0 1))
                         (sqlite-select
                          db
                          "SELECT verified,reconciled_epoch IS NOT NULL FROM headline_family WHERE logical_id='family-partial'")))
          (should (equal (list (list root-id))
                         (sqlite-select
                          db
                          "SELECT event_id FROM headline_event WHERE logical_id='family-partial'"))))

        (let ((middle "* TODO Middle\n"))
          (org-glance-test--write-family-event
           dir "missing-parent"
           (list :version 2 :event "snapshot-published" :headline id
                 :id "missing-parent" :parents (vector root-id)
                 :contentSha256 (secure-hash 'sha256 middle)
                 :created created :producer "glance")
           middle))
        (org-glance-cache:refresh graph)
        (should (equal "Child"
                       (org-glance-headline-metadata:title
                        (org-glance-graph:live-meta graph id))))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (should (equal '((1 3))
                         (sqlite-select
                          db
                          "SELECT verified,(SELECT count(*) FROM headline_event WHERE logical_id='family-partial') FROM headline_family WHERE logical_id='family-partial'"))))))))

(ert-deftest org-glance-test:shared-cache-folds-schema-2-rejections ()
  "The shared family projection distinguishes structural and current Leaves."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (car (org-glance-version:current dir "a")))
           (root-id (org-glance-version:id root)))
      (org-glance-test--reject-left
       dir :headline "a" :parent root-id
       :left (org-glance-test:org-with-id "* Left" "a")
       :right (org-glance-test:org-with-id "* Right" "a"))
      (let ((encode (symbol-function 'org-glance-cache--event-envelope)) encoded)
        (cl-letf (((symbol-function 'org-glance-cache--event-envelope)
                   (lambda (version)
                     (push (org-glance-version:id version) encoded)
                     (funcall encode version))))
          (org-glance-cache:refresh graph))
        (should (equal (sort encoded #'string<)
                       (sort (list root-id "left" "right" "reject-left") #'string<))))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should (equal '(("live" "right"))
                       (sqlite-select
                        db
                        "SELECT state,current_version_id FROM headline_family WHERE logical_id='a'")))
        (let ((stored (sqlite-select db "SELECT envelope FROM headline_event WHERE logical_id='a' ORDER BY event_id")))
          (should (equal (secure-hash 'sha256 (mapconcat #'car stored ""))
                         (caar (sqlite-select db "SELECT family_fingerprint FROM headline_family WHERE logical_id='a'")))))
        (should (equal (f-read-text
                        (f-join (org-glance-version:path dir "reject-left") "meta.json")
                        'utf-8)
                       (caar (sqlite-select
                              db "SELECT envelope FROM headline_event WHERE event_id='reject-left'"))))
        (should (equal '(("leaves-rejected" "[\"left\"]" "[\"left\",\"right\"]"))
                       (sqlite-select
                        db
                        "SELECT kind,targets_json,observed_leaves_json FROM headline_event WHERE event_id='reject-left'")))
        (should (equal '(("left" "rejected") ("right" "current"))
                       (sqlite-select
                        db
                        "SELECT event_id,role FROM headline_projection WHERE logical_id='a' ORDER BY event_id")))))))

(ert-deftest org-glance-test:rejected-snapshot-is-visible-and-an-edit-makes-it-current ()
  "A rejected Snapshot stays addressable; saving it publishes the current child."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (car (org-glance-version:current dir "a")))
           (root-id (org-glance-version:id root)))
      (org-glance-test--reject-left
       dir :headline "a" :parent root-id
       :left (org-glance-test:org-with-id "* Left :work:" "a")
       :right (org-glance-test:org-with-id "* Right :work:" "a"))
      (org-glance-cache:refresh graph)
      (should (= 1 (cl-count "a/left"
                             (mapcar #'org-glance-headline-metadata:id
                                     (org-glance-cache:headlines graph))
                             :test #'equal)))
      (should (= 1 (cl-count "a/left"
                             (mapcar #'org-glance-headline-metadata:id
                                     (org-glance-cache:headlines-for-filter
                                      graph '(:tags ("work"))))
                             :test #'equal)))
      (should (equal "Right"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:headline graph "a"))))
      (org-glance-test:with-open preview (org-glance-material:open graph "a/left")
        (with-current-buffer preview (should buffer-read-only))
        (should-error (org-glance-material:retag graph "a/left" "new") :type 'user-error)
        (should-error (org-glance-material:set-title graph "a/left" "New") :type 'user-error)
        (should (eq preview (org-glance-material:open graph "a/left"))))
      (org-glance-test:with-open buffer
          (org-glance-material:restore graph "a" "left")
        (with-current-buffer buffer
          (goto-char (point-min))
          (should (search-forward "Left" nil t))
          (replace-match "Left edited" t t)
          (org-glance-test:save)))
      (let* ((history (org-glance-version:history dir "a"))
             (current (org-glance-version:current dir "a")))
        (should (= 1 (length current)))
        (should (equal '("left" "right")
                       (sort (copy-sequence
                              (org-glance-version:parents (car current)))
                             #'string<)))
        (should (equal "Left edited"
                       (org-glance-headline-metadata:title
                        (org-glance-cache:headline graph "a"))))
        (should (= 5 (length history)))))))

(ert-deftest org-glance-test:shared-cache-follows-delete ()
  "Deleting a graph headline removes its shared source and incoming edges."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-graph:add
     graph (org-glance-test:headline
            "b" "* Beta" "[[glance:a][Alpha]]"))
    (org-glance-graph:delete graph "a")
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (should-not (sqlite-select db "SELECT id FROM headline WHERE org_id='a'"))
      (should-not (sqlite-select db "SELECT * FROM edge WHERE dst IN (SELECT id FROM headline WHERE org_id='a')")))))

(ert-deftest org-glance-test:shared-cache-open-repairs-a-missed-delete ()
  "Opening a graph reconciles a tombstone missed after its WAL append."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (let ((org-glance-graph-after-family-append-functions nil))
      (org-glance-graph:delete graph "a"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (should (equal '(("a"))
                     (sqlite-select db "SELECT org_id FROM headline"))))
    (org-glance-test:reopen graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (should-not (sqlite-select db "SELECT id FROM headline"))
      (should (equal '(("deleted"))
                     (sqlite-select
                      db
                      "SELECT state FROM headline_family WHERE logical_id='a'")))
      (should (equal '((2))
                     (sqlite-select
                      db
                      "SELECT count(*) FROM headline_event WHERE logical_id='a'")))
      (should-not
       (sqlite-select
        db
        "SELECT event_id FROM headline_projection WHERE logical_id='a'")))))

(ert-deftest org-glance-test:restart-closes-cache-to-live-publication-boundary ()
  (dolist (kind '(snapshot tombstone))
    (dolist (phase '(after-sqlite-commit before-live-frame-publication))
      (with-temp-directory dir
        (let* ((graph (org-glance-graph dir))
               (frames 0))
          (org-glance-graph:add graph
            (org-glance-test:headline "a" "* Root"))
          (let ((org-glance-graph--publication-hook
                 (lambda (observed)
                   (when (eq observed phase)
                     (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
                       (should (= 2 (caar (sqlite-select db
                                                         "SELECT count(*) FROM headline_event WHERE logical_id='a'")))))
                     (error "simulated crash at %s" phase))))
                (org-glance-graph-after-append-functions
                 (list (lambda (&rest _) (cl-incf frames)))))
            (should-error
             (pcase kind
               ('snapshot
                (org-glance-graph:add graph
                  (org-glance-test:headline "a" "* Child")))
               ('tombstone (org-glance-graph:delete graph "a")))))
          (should (= 0 frames))
          (let* ((cold (org-glance-test:reopen graph))
                 (history (org-glance-version:history
                           (org-glance-graph:headline-data-path cold "a") "a")))
            (should (= 2 (length history)))
            (pcase kind
              ('snapshot
               (should (equal "Child"
                              (org-glance-headline-metadata:title
                               (org-glance-graph:get-headline cold "a")))))
              ('tombstone
               (should (eq 'tombstone
                           (org-glance-graph:get-headline cold "a")))))))))))

(ert-deftest org-glance-test:publication-staging-is-outside-family-inventory ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "staging" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "staging"))
           (staging (f-join dir "versions" ".version-abandoned")))
      (make-directory staging)
      (write-region "* Partial\n" nil (f-join staging "data.org") nil 'silent)
      (make-directory (f-join dir "versions" "foreign-staging.tmp"))
      (should (= 0 (org-glance-cache:reconcile-inventory graph)))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should (equal '((1))
                       (sqlite-select db
                                      "SELECT verified FROM headline_family WHERE logical_id='staging'")))))))

(ert-deftest org-glance-test:cache-refresh-reports-proof-and-rebuild-progress ()
  "A slow cache boundary names its mode, phase, exact count, and elapsed time."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "progress" "* Progress"))
    (org-glance-cache:refresh graph)
    (ert-with-message-capture messages
      (org-glance-cache:refresh graph)
      (should (string-search (format org-glance-cache--proof-current-format "0.0s") messages)))
    (make-directory (f-join (org-glance-graph:data-path graph) "unrelated"))
    (cl-letf (((symbol-function 'org-glance-cache--elapsed) (lambda (_) "1.2s")))
      (ert-with-message-capture messages
        (org-glance-cache:refresh graph)
        (should (string-search
                 (org-glance-cache--progress-message
                  :phase "census" :completed 1 :total 1 :unit "families" :elapsed "1.2s")
                 messages))
        (should (string-search
                 (org-glance-cache--complete-message :rebuilt 0 :total 1 :elapsed "1.2s")
                 messages))))))

(ert-deftest org-glance-test:cache-refresh-never-yields-on-the-caller-thread ()
  "An isolated rebuild has no cooperative interactive-Emacs branch."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "one" "* One"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute
       db "UPDATE headline_family SET verified=0 WHERE logical_id='one'"))
    (should-not (boundp 'org-glance-cache--cooperative))
    (let ((yields 0))
      (cl-letf (((symbol-function 'org-glance-cache--inventory-proof-current-p)
                 (lambda (_graph) nil))
                ((symbol-function 'thread-yield)
                 (lambda () (cl-incf yields))))
        (org-glance-cache:refresh graph)
        (should (= 0 yields))))))

(ert-deftest org-glance-test:checkpoint-source-paths-come-from-verified-inventory ()
  "Checkpoint admission receives the exact portable authority path set."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "portable" "* Portable"))
    (org-glance-cache:refresh graph)
    (let* ((root (org-glance-graph:directory graph))
           (family (org-glance-graph:headline-data-path graph "portable"))
           (event (file-name-nondirectory
                   (car (f-directories (f-join family "versions")))))
           (relative (lambda (path) (file-relative-name path root))))
      (should
       (equal
        (sort
         (list
          (funcall relative (org-glance-graph--manifest-path graph))
          (funcall relative (expand-file-name "SCHEMA" (org-glance-graph:meta-path graph)))
          (funcall relative (org-glance-graph:headline-meta-path graph))
          (funcall relative
                   (f-join family "versions" event "meta.json"))
          (funcall relative
                   (org-glance-version:data-file family event)))
         #'string<)
        (org-glance-cache:checkpoint-source-paths graph)))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (sqlite-execute
         db "UPDATE headline_family SET verified=0 WHERE logical_id='portable'"))
      (should-error (org-glance-cache:checkpoint-source-paths graph)
                    :type 'error))))

(ert-deftest org-glance-test:family-projection-observes-filesystem-once ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "observed" "* Observed"))
    (let* ((dir (org-glance-graph:headline-data-path graph "observed"))
           (versions (f-join dir "versions"))
           (directory-censuses 0)
           (payload-observations 0)
           (payload-reads 0)
           (original-directories (symbol-function 'f-directories))
           (original-read (symbol-function 'insert-file-contents-literally))
           (original-payload
            (symbol-function 'org-glance-cache--payload-observation))
           (leaf (car (org-glance-version:candidates
                       (org-glance-version:history dir "observed"))))
           (payload (org-glance-version:data-file
                     dir (org-glance-version:id leaf))))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (sqlite-execute db "PRAGMA foreign_keys=ON")
        (cl-letf (((symbol-function 'f-directories)
                   (lambda (path &rest args)
                     (when (equal path versions)
                       (cl-incf directory-censuses))
                     (apply original-directories path args)))
                  ((symbol-function 'insert-file-contents-literally)
                   (lambda (path &rest args)
                     (when (equal path payload)
                       (cl-incf payload-reads))
                     (apply original-read path args)))
                  ((symbol-function 'org-glance-cache--payload-observation)
                   (lambda (&rest args)
                     (cl-incf payload-observations)
                     (apply original-payload args))))
          (org-glance-cache--project-family db graph "observed")
          (should (= 1 directory-censuses))
          (should (= 1 payload-observations))
          (should (= 1 payload-reads))
          (setq directory-censuses 0
                payload-observations 0
                payload-reads 0)
          (delete-file payload)
          (org-glance-cache--project-family db graph "observed")
          (should (= 1 directory-censuses))
          (should (= 1 payload-observations))
          (should (= 0 payload-reads)))))))

(ert-deftest org-glance-test:empty-family-projection-censuses-once ()
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-graph:headline-data-path graph "empty"))
           (versions (f-join dir "versions"))
           (directory-censuses 0)
           (original-directories (symbol-function 'f-directories)))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (make-directory versions t)
        (sqlite-execute db "PRAGMA foreign_keys=ON")
        (cl-letf (((symbol-function 'f-directories)
                   (lambda (path &rest args)
                     (when (equal path versions)
                       (cl-incf directory-censuses))
                     (apply original-directories path args))))
          (org-glance-cache--project-family db graph "empty")
          (should (= 1 directory-censuses))
          (setq directory-censuses 0)
          (org-glance-cache--project-family db graph "empty" nil)
          (should (= 0 directory-censuses)))))))

(ert-deftest org-glance-test:explicit-refresh-detects-after-nonblocking-read ()
  "A read stays nonblocking; an explicit refresh detects a new event."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "observed" "* Observed"))
    (let ((censuses 0)
          (original (symbol-function 'org-glance-cache--inventory-event-ids)))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) 100.0))
                ((symbol-function 'org-glance-cache--inventory-event-ids)
                 (lambda (&rest args)
                   (cl-incf censuses)
                   (apply original args))))
        (org-glance-cache:refresh graph)
        (let ((startup-censuses censuses))
          (should (> startup-censuses 0))
          (org-glance-graph:headlines graph)
          (should (= startup-censuses censuses))
          (let* ((dir (org-glance-graph:headline-data-path graph "observed"))
                 (leaf (car (org-glance-version:current dir "observed"))))
            (org-glance-version:write-snapshot
             dir "observed" (list (org-glance-version:id leaf)) "peer"
             "* Changed\n"))
          (org-glance-graph:headlines graph)
          (should (= startup-censuses censuses))
          (org-glance-cache:refresh graph)
          (should (> censuses startup-censuses)))))))

(ert-deftest org-glance-test:warm-refresh-projects-only-changed-families ()
  "A persisted family proof skips warm projection and narrows stale work."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "observed" "* Before"))
    (let ((projects 0)
          (original (symbol-function 'org-glance-cache--project-family)))
      (cl-letf (((symbol-function 'org-glance-cache--project-family)
                 (lambda (&rest args)
                   (cl-incf projects)
                   (apply original args))))
        (org-glance-cache:refresh graph)
        (should (= 0 projects))
        (let* ((dir (org-glance-graph:headline-data-path graph "observed"))
               (leaf (car (org-glance-version:current dir "observed"))))
          (org-glance-version:write-snapshot
           dir "observed" (list (org-glance-version:id leaf)) "peer"
           "* After\n"))
        (org-glance-cache:refresh graph)
        (should (= 1 projects))))))

(ert-deftest org-glance-test:warm-restart-loads-the-persisted-directory-proof ()
  "A new graph validates warm inventory without enumerating event directories."
  (with-temp-directory dir
    (let ((graph (org-glance-graph dir)))
      (org-glance-graph:add graph (org-glance-test:headline "observed" "* Observed"))
      (org-glance-cache:refresh graph)
      (remhash (org-glance-graph:directory graph) org-glance-graph:list))
    (let ((censuses 0)
          (original (symbol-function 'org-glance-cache--inventory-event-ids)))
      (cl-letf (((symbol-function 'org-glance-cache--inventory-event-ids)
                 (lambda (&rest args)
                   (cl-incf censuses)
                   (apply original args))))
        (let ((graph (org-glance-graph dir)))
          (should (= 0 censuses))
          (let* ((family (org-glance-graph:headline-data-path graph "observed"))
                 (leaf (car (org-glance-version:current family "observed"))))
            (org-glance-version:write-snapshot
             family "observed" (list (org-glance-version:id leaf)) "peer"
             "* Changed\n"))
          (remhash (org-glance-graph:directory graph) org-glance-graph:list))
        (org-glance-graph dir)
        (should (> censuses 0))))))

(ert-deftest org-glance-test:warm-proof-requires-a-coherent-cache-generation ()
  "A current directory proof cannot hide a missing foreign-owned family."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "observed" "* Observed"))
    (org-glance-cache:refresh graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "PRAGMA foreign_keys=ON")
      (sqlite-execute
       db "UPDATE headline SET producer='glance' WHERE org_id='observed'")
      (sqlite-execute
       db "DELETE FROM headline_family WHERE logical_id='observed'"))
    (should (org-glance-cache--inventory-proof-current-p graph))
    (should-not (org-glance-cache--projection-coherent-p graph))
    (org-glance-cache--reconcile-now graph)
    (should (org-glance-cache--projection-coherent-p graph))))

(ert-deftest org-glance-test:warm-proof-requires-an-org-glance-family-projection ()
  "A live family with another parser's projection is not current locally."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "observed" "* Observed"))
    (org-glance-cache:refresh graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute
       db
       "UPDATE headline_projection SET parser_contract='glance:1',record_payload='{}' WHERE logical_id='observed'"))
    (should (org-glance-cache--inventory-proof-current-p graph))
    (should-not (org-glance-cache--projection-coherent-p graph))
    (org-glance-cache--reconcile-now graph)
    (should (org-glance-cache--projection-coherent-p graph))
    (should (equal "Observed"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "observed"))))))

(ert-deftest org-glance-test:stale-proof-repairs-a-missing-family-projection ()
  "Verified event inventory cannot hide an absent local family projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "observed" "* Observed"))
    (org-glance-cache:refresh graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "DELETE FROM headline_projection")
      (sqlite-execute db "DELETE FROM inventory_directory"))
    (remhash graph org-glance-cache--inventory-directory-proofs)
    (should-not (org-glance-cache--inventory-proof-current-p graph))
    (should-not (org-glance-cache--projection-coherent-p graph))
    (org-glance-cache--reconcile-now graph)
    (should (equal "Observed"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "observed"))))))

(ert-deftest org-glance-test:inventory-tick-skips-a-proven-current-store ()
  "The session timer does not census a store whose warm proof is current."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-test:with-graph graph
      (org-glance-graph:add graph
        (org-glance-test:headline "observed" "* Observed"))
      (org-glance-cache:refresh graph)
      (let ((censuses 0)
            (original
             (symbol-function 'org-glance-cache--inventory-event-ids)))
        (cl-letf (((symbol-function 'org-glance-cache--inventory-event-ids)
                   (lambda (&rest args)
                     (cl-incf censuses)
                     (apply original args))))
          (org-glance-cache--inventory-tick)
          (should (= 0 censuses)))))))

(ert-deftest org-glance-test:inventory-timer-uses-the-notification-interval ()
  "The coordinator checks bounded relay hints independently of family refresh."
  (let ((org-glance-cache--inventory-timer nil)
        (org-glance-cache-notification-interval 2.5)
        scheduled)
    (cl-letf (((symbol-function 'run-with-timer)
               (lambda (&rest args)
                 (setq scheduled args)
                 'inventory-timer)))
      (org-glance-cache--start-inventory-timer nil)
      (should (equal scheduled
                     (list org-glance-cache--inventory-start-delay-seconds
                           org-glance-cache-notification-interval
                           #'org-glance-cache--inventory-tick))))))

(ert-deftest org-glance-test:inventory-tick-prioritizes-an-external-hint ()
  "A pending relay wakes the isolated worker without waiting for its throttle."
  (let ((org-glance-graph:list (make-hash-table :test #'equal))
        requests)
    (with-temp-directory dir
      (let ((graph (make-org-glance-graph :directory dir)))
        (puthash dir graph org-glance-graph:list)
        (org-glance-test:write (org-glance-graph:external-path graph) "{\"id\":\"new\"}\n")
        (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                   (lambda (requested &optional urgent)
                     (push (list requested urgent org-glance-cache--refresh-trigger) requests)))
                  ((symbol-function 'org-glance-graph:refresh-external)
                   (lambda (&rest _) (ert-fail "timer folded on its caller"))))
          (org-glance-cache--inventory-tick)
          (should (equal (list (list graph t 'external)) requests)))))))

(ert-deftest org-glance-test:graph-open-queues-cache-refresh-in-subprocess ()
  "Opening a graph launches reconciliation outside interactive Emacs."
  (with-temp-directory dir
    (let ((graph (org-glance-graph dir)))
      (org-glance-graph:add graph
        (org-glance-test:headline "observed" "* Observed"))
      (remhash (org-glance-graph:directory graph) org-glance-graph:list))
    (let ((org-glance-cache--refresh-synchronously nil)
          (org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-cache--refresh-requested-at (make-hash-table :test #'eq)))
      (let (process-args)
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest args)
                     (setq process-args args)
                     'queued-process))
                  ((symbol-function 'make-thread)
                   (lambda (&rest _) (ert-fail "reconciliation used an Emacs thread"))))
          (let ((graph (org-glance-graph dir)))
            (should (equal "org-glance-cache-refresh"
                           (plist-get process-args :name)))
            (should (member "--batch" (plist-get process-args :command)))
            (should (member "--quick" (plist-get process-args :command)))
            (should (cl-find-if
                     (lambda (arg) (s-contains? (file-truename dir) arg))
                     (plist-get process-args :command)))
            (should (equal '("observed") (org-glance-test:ids graph)))))))))

(ert-deftest org-glance-test:cache-worker-finds-a-package-upgraded-in-place ()
  "A live session can launch its worker after its loaded package was replaced."
  (org-glance-test:with-graph graph
    (with-temp-directory elpa
      (let* ((old (f-join elpa "org-glance-20261010.1211"))
             (current (f-join elpa "org-glance-20261012.1838"))
             (loaded (f-join old "org-glance-cache.elc"))
             (load-path (list old)))
        (make-directory current)
        (cl-letf (((symbol-function 'symbol-file)
                   (lambda (&rest _) loaded)))
          (should (member current
                          (org-glance--batch-worker-load-paths
                           'org-glance-cache:refresh-async))))))))

(defun org-glance-test--reconcile-cadence (mode)
  "Finish a real MODE worker and exercise the next two inventory ticks."
  (let ((org-glance-graph:list (make-hash-table :test #'equal))
        (org-glance-cache--refresh-requested-at (make-hash-table :test #'eq)))
    (org-glance-test:with-graph graph
      (let ((path (org-glance-graph:external-path graph))
            (org-glance-cache--refresh-synchronously nil)
            (launches 0))
        (when (eq mode 'torn)
          (org-glance-test:write path "{\"id\":\"tor"))
        (if (eq mode 'startup)
            (org-glance-cache--refresh-on-open graph)
          (org-glance-cache:refresh-async graph)
          (puthash graph (- (float-time) (* 2 org-glance-cache-refresh-interval))
                   org-glance-cache--refresh-requested-at))
        (let ((org-glance-graph:list (make-hash-table :test #'equal)))
          (org-glance-test:await-cache-worker graph))
        (should-not (gethash graph org-glance-cache--refresh-processes))
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest _) (cl-incf launches) 'queued-process)))
          (org-glance-cache--inventory-tick)
          (should (zerop launches))
          (write-region "\n{\"id\":\"added\"}\n" nil path t 'silent)
          (org-glance-cache--inventory-tick)
          (should (= 1 launches)))))))

(ert-deftest org-glance-test:reconcile-cadence-startup ()
  (org-glance-test--reconcile-cadence 'startup))

(ert-deftest org-glance-test:reconcile-cadence-long ()
  (org-glance-test--reconcile-cadence 'long))

(ert-deftest org-glance-test:reconcile-cadence-torn ()
  (org-glance-test--reconcile-cadence 'torn))

(ert-deftest org-glance-test:reconcile-cadence-inbound-work ()
  "Resolve every affected source with at most one projection scan per batch."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "left" "* Left")
      (org-glance-test:headline "right" "* Right")
      (org-glance-test:headline "other" "* Other")
      (org-glance-test:headline "both" "* Both"
                                "[[glance:left?kind=blocks][L]] [[glance:right?kind=blocks][R]]")
      (org-glance-test:headline "one" "* One" "[[glance:right?kind=blocks][R]]"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "DELETE FROM edge")
      (let ((select (symbol-function 'sqlite-select))
            (project (symbol-function 'org-glance-cache--project-edges))
            (scans 0) sources)
        (cl-letf (((symbol-function 'sqlite-select)
                   (lambda (connection sql &rest args)
                     (when (and (string-match-p "headline_projection" sql)
                                (string-match-p "relations" sql))
                       (cl-incf scans))
                     (apply select connection sql args)))
                  ((symbol-function 'org-glance-cache--project-edges)
                   (lambda (connection metadata)
                     (push (org-glance-headline-metadata:id metadata) sources)
                     (funcall project connection metadata))))
          (org-glance-cache--project-family-compatibility-changes
           db graph '("left" "right" "absent" "left")))
        (should (equal '("both" "left" "one" "right") (sort sources #'string<)))
        (should (equal '((3)) (sqlite-select db "SELECT count(*) FROM edge")))
        (should (<= scans 1))))))

(defun org-glance-test--reconcile-unverified (check)
  "Call CHECK on a second automatic reconciliation with retained evidence."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "healthy" "* Healthy")
                          (org-glance-test:headline "missing" "* Missing"))
    (with-temp-directory saved
      (let ((family (org-glance-graph:headline-data-path graph "missing"))
            (copy (f-join saved "missing")))
        (rename-file family copy)
        (org-glance-cache--reconcile-now graph)
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (let ((evidence "SELECT verified,event_id FROM headline_family JOIN headline_event USING(logical_id) WHERE logical_id='missing'"))
            (let ((held (sqlite-select db evidence)))
              (should (= 1 (length held)))
              (should (zerop (caar held)))
              (funcall check graph db)
              (should (equal held (sqlite-select db evidence)))
              (rename-file copy family)
              (org-glance-cache--reconcile-now graph)
              (should (equal (list (cons 1 (cdar held))) (sqlite-select db evidence))))))))))

(ert-deftest org-glance-test:reconcile-cadence-unverified-work ()
  "Retry retained evidence without reprojecting healthy families."
  (org-glance-test--reconcile-unverified
   (lambda (graph _db)
     (let ((project (symbol-function 'org-glance-cache--project-census-family))
           projected)
       (cl-letf (((symbol-function 'org-glance-cache--project-census-family)
                  (lambda (db owner family evidence)
                    (push (car family) projected)
                    (funcall project db owner family evidence))))
         (org-glance-cache--reconcile-now graph))
       (should-not (member "healthy" projected))))))

(ert-deftest org-glance-test:reconcile-cadence-unverified-publication ()
  "A second session sees no publication for unchanged missing evidence."
  (org-glance-test--reconcile-unverified
   (lambda (graph db)
     (let ((before (sqlite-select db "PRAGMA data_version")))
       (org-glance-cache--reconcile-now graph)
       (should (equal before (sqlite-select db "PRAGMA data_version")))))))

(ert-deftest org-glance-test:reconcile-cadence-unverified-cursor ()
  "Keep settled evidence and earlier pilot positions stable together."
  (org-glance-test--reconcile-unverified
   (lambda (graph db)
     (let ((segment "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl"))
       (org-glance-cache:with-log-cursor db segment :next 0 :publish #'ignore)
       (org-glance-cache--reconcile-now graph)
       (let ((before (sqlite-select db "PRAGMA data_version")))
         (org-glance-cache--reconcile-now graph)
         (should (equal before (sqlite-select db "PRAGMA data_version")))
         (should (equal 0 (org-glance-cache:log-cursor db segment))))))))

(ert-deftest org-glance-test:reconcile-cadence-unverified-rejection ()
  "Recheck invalid evidence without republishing until its envelope heals."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "item" "* Item"))
    (let* ((dir (org-glance-graph:headline-data-path graph "item"))
           (parent (org-glance-version:id (car (org-glance-version:current dir "item"))))
           (event "peer")
           (contents (org-glance-test:org-with-id "* Recovered" "item"))
           (created "2026-12-31T00:00:00Z"))
      (org-glance-test--write-family-event
       dir event (list :version 2 :event "leaves-rejected" :headline "item" :id event
                       :targets ["other"] :observedLeaves (vector parent)
                       :contentSha256 nil :created created :producer "glance"))
      (org-glance-cache--reconcile-now graph)
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (let ((evidence "SELECT verified,count(*) FROM headline_family JOIN headline_event USING(logical_id) WHERE logical_id='item' GROUP BY verified")
              (before (sqlite-select db "PRAGMA data_version")))
          (should (equal '((0 1)) (sqlite-select db evidence)))
          (org-glance-cache--reconcile-now graph)
          (should (equal '((0 1)) (sqlite-select db evidence)))
          (should (equal before (sqlite-select db "PRAGMA data_version")))
          (org-glance-test--write-family-event
           dir event (list :version 2 :event "snapshot-published" :headline "item" :id event
                           :parents (vector parent) :contentSha256 (secure-hash 'sha256 contents)
                           :created created :producer "glance")
           contents)
          (org-glance-cache:refresh-async graph t)
          (org-glance-test:await-cache-worker graph)
          (should (equal '((1 2)) (sqlite-select db evidence)))
          (let ((job (car (org-glance-job:recent (org-glance-graph:directory graph)))))
            (should (equal 1 (plist-get (org-glance-job-counters job) :projected)))))))))

(ert-deftest org-glance-test:reconcile-cadence-retained-cancellation ()
  "Stop checking retained families after the worker ticket disappears."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "one" "* One")
                          (org-glance-test:headline "two" "* Two"))
    (dolist (id '("one" "two"))
      (delete-directory (org-glance-graph:headline-data-path graph id) t))
    (org-glance-cache--reconcile-now graph)
    (let ((org-glance-cache--worker-ticket (make-temp-file "held-ticket"))
          (observe (symbol-function 'org-glance-cache--observe-family))
          (observed 0))
      (unwind-protect
          (cl-letf (((symbol-function 'org-glance-cache--observe-family)
                     (lambda (&rest args)
                       (prog1 (apply observe args)
                         (cl-incf observed)
                         (delete-file org-glance-cache--worker-ticket)))))
            (should (condition-case nil
                        (progn (org-glance-cache--reconcile-now graph) nil)
                      (quit t)))
            (should (= 1 observed)))
        (delete-file org-glance-cache--worker-ticket)))))

(ert-deftest org-glance-test:startup-refresh-leaves-first-read-due ()
  "Startup work does not throttle the first post-open inventory request."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-cache--refresh-requested-at (make-hash-table :test #'eq))
          launches)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args)
                   (push args launches)
                   'queued-process)))
        (org-glance-cache:refresh-async graph t)
        (should-not (gethash graph org-glance-cache--refresh-requested-at))
        (remhash graph org-glance-cache--refresh-processes)
        (org-glance-cache:refresh-async graph)
        (should (= 2 (length launches)))
        (should (numberp
                 (gethash graph org-glance-cache--refresh-requested-at)))))))

(ert-deftest org-glance-test:cache-refresh-process-sentinel-retires-job ()
  "Release the job slot and announce changed publications once to consumers."
  (org-glance-test:with-graph graph
    (let* ((org-glance-cache--refresh-processes (make-hash-table :test #'eq))
           (org-glance-cache--refresh-observations (make-hash-table :test #'eq))
           (org-glance-cache--refresh-failed-at (make-hash-table :test #'eq))
           (revision (org-glance-config-state:revision
                      (org-glance-config:snapshot graph)))
           (notifications 0)
           (org-glance-graph-after-commit-functions
            (list (lambda (committed changed)
                    (should (eq graph committed))
                    (should (eq :structural changed))
                    (cl-incf notifications))))
           (process 'fake-process))
      (puthash graph process org-glance-cache--refresh-processes)
      (cl-letf (((symbol-function 'process-status) (lambda (_process) 'exit))
                ((symbol-function 'process-get)
                 (lambda (_process key)
                   (when (eq key 'configuration) revision)))
                ((symbol-function 'process-exit-status) (lambda (_process) 0)))
        (org-glance-cache--refresh-finished graph process "finished\n")
        (puthash graph 42 org-glance-cache--refresh-failed-at)
        (org-glance-cache--refresh-finished graph process "finished\n"))
      (should (equal 42 (gethash graph org-glance-cache--refresh-failed-at)))
      (should (= 1 notifications))
      (should-not (gethash graph org-glance-cache--refresh-processes)))))

(ert-deftest org-glance-test:cache-refresh-failure-displays-diagnostics ()
  "A failed reconciliation displays its visible diagnostic buffer."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-cache--refresh-failed-at (make-hash-table :test #'eq))
          (process 'fake-process)
          (buffer (generate-new-buffer
                   "*org-glance cache reconciliation:test*"))
          displayed)
      (unwind-protect
          (progn
            (with-current-buffer buffer (insert "failure details\n"))
            (puthash graph process org-glance-cache--refresh-processes)
            (cl-letf (((symbol-function 'process-status) (lambda (_) 'exit))
                      ((symbol-function 'process-exit-status) (lambda (_) 1))
                      ((symbol-function 'process-buffer) (lambda (_) buffer))
                      ((symbol-function 'display-buffer)
                       (lambda (shown &rest _) (setq displayed shown))))
              (org-glance-cache--refresh-finished graph process "exited abnormally\n"))
            (should (eq buffer displayed))
            (should (eq 'special-mode (buffer-local-value 'major-mode buffer)))
            (should (numberp
                     (gethash graph org-glance-cache--refresh-failed-at)))
            (should-not (gethash graph org-glance-cache--refresh-processes)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest org-glance-test:cache-refresh-failure-backs-off-external-hints ()
  "A failed worker delays every automatic retry for the graph."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-cache--refresh-requested-at (make-hash-table :test #'eq))
          (org-glance-cache--refresh-failed-at (make-hash-table :test #'eq))
          (org-glance-cache-refresh-interval 60))
      (puthash graph (float-time) org-glance-cache--refresh-failed-at)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest _) (ert-fail "failure retry launched"))))
        (org-glance-cache:refresh-async graph t))
      (should-not (gethash graph org-glance-cache--refresh-processes)))))

(ert-deftest org-glance-test:cache-refresh-generation-retry-limit ()
  "Bound restaging under contention and propagate unrelated errors immediately."
  (org-glance-test:with-graph graph
    (let ((attempts 0)
          (condition 'org-glance-cache-generation-changed))
      (cl-letf (((symbol-function 'org-glance-cache--reconcile-now)
                 (lambda (_graph)
                   (cl-incf attempts)
                   (signal condition nil))))
        (should-error (org-glance-cache:refresh-batch (org-glance-graph:directory graph))
                      :type 'org-glance-cache-generation-changed)
        (should (= attempts org-glance-cache--publication-attempts))
        (dolist (failure '(file-error org-glance-cache-rebuild-raced))
          (setq attempts 0 condition failure)
          (should-error (org-glance-cache:refresh-batch (org-glance-graph:directory graph))
                        :type failure)
          (should (= attempts 1)))))))

(ert-deftest org-glance-test:cache-refresh-worker-reports-concise-errors ()
  "The batch entry point reports one concise error and exits unsuccessfully."
  (let (exit-status)
    (with-temp-buffer
      (let ((standard-output (current-buffer)))
        (cl-letf (((symbol-function 'org-glance-cache:refresh-batch)
                   (lambda (_) (error "broken edge")))
                  ((symbol-function 'kill-emacs)
                   (lambda (status) (setq exit-status status))))
          (with-temp-directory root
            (org-glance-cache:refresh-worker root))))
      (should (= 1 exit-status))
      (should (equal (format org-glance-cache--worker-failure-format "broken edge")
                     (buffer-string))))))

(ert-deftest org-glance-test:cache-refresh-launch-failure-displays-diagnostics ()
  "A worker launch failure displays the same diagnostic buffer."
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph))
          (org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-cache--refresh-requested-at (make-hash-table :test #'eq))
          (org-glance-cache--refresh-failed-at (make-hash-table :test #'eq))
          displayed)
      (unwind-protect
          (cl-letf (((symbol-function 'make-process)
                     (lambda (&rest _) (error "cannot exec worker")))
                    ((symbol-function 'display-buffer)
                     (lambda (shown &rest _) (setq displayed shown))))
            (org-glance-cache:refresh-async graph t)
            (should (buffer-live-p displayed))
            (let ((job (car (org-glance-job:recent root))))
              (should-not (org-glance-job:active root))
              (should (eq 'failed (org-glance-job-outcome job)))
              (should (eq displayed (org-glance-job-log job))))
            (with-current-buffer displayed
              (should (s-contains? "cannot exec worker" (buffer-string)))
              (should (eq 'special-mode major-mode))))
        (when (buffer-live-p displayed) (kill-buffer displayed))))))

(ert-deftest org-glance-test:cache-refresh-batch-runs-without-recursive-hooks ()
  "The batch worker recovers a missing generation exactly once."
  (with-temp-directory dir
    (let ((recoveries 0))
      (cl-letf (((symbol-function 'org-glance-cache:recover)
                 (lambda (_graph) (cl-incf recoveries))))
        (org-glance-cache:refresh-batch dir)
        (should (= 1 recoveries))))))

(ert-deftest org-glance-test:synchronous-open-reconciles-before-reads ()
  "Deterministic startup reconciles an existing generation before reads."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache--refresh-synchronously t)
          (reconciliations 0))
      (cl-letf (((symbol-function 'org-glance-cache:reconcile-inventory)
                 (lambda (_graph) (cl-incf reconciliations)))
                ((symbol-function 'org-glance-cache--inventory-proof-current-p)
                 (lambda (_graph) nil))
                ((symbol-function 'org-glance-cache:refresh)
                 (lambda (&rest _) (ert-fail "startup used legacy refresh")))
                ((symbol-function 'org-glance-cache:recover)
                 (lambda (&rest _) (ert-fail "existing cache entered recovery"))))
        (org-glance-cache--refresh-on-open graph)
        (should (= 1 reconciliations))))))

(ert-deftest org-glance-test:cache-refresh-batch-keeps-an-existing-generation ()
  "The routine worker incrementally reconciles an existing generation."
  (org-glance-test:with-graph graph
    (let ((relay-folds 0)
          (reconciliations 0))
      (cl-letf (((symbol-function 'org-glance-cache:reconcile-inventory)
                 (lambda (_graph) (cl-incf reconciliations)))
                ((symbol-function 'org-glance-cache--inventory-proof-current-p)
                 (lambda (_graph) nil))
                ((symbol-function 'org-glance-graph:refresh-external)
                 (lambda (_graph) (cl-incf relay-folds)))
                ((symbol-function 'org-glance-cache:refresh)
                 (lambda (_graph) (ert-fail "existing cache entered full refresh")))
                ((symbol-function 'org-glance-cache:recover)
                 (lambda (_graph) (ert-fail "existing cache entered recovery"))))
        (org-glance-cache:refresh-batch (org-glance-graph:directory graph))
        (should (= 1 relay-folds))
        (should (= 1 reconciliations))))))

(ert-deftest org-glance-test:cache-recovery-publishes-one-complete-generation ()
  "Failed recovery preserves the readable generation; retry replaces it."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "generation" "* TODO Authoritative"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (let* ((payload
              (caar (sqlite-select
                     db "SELECT org_headline.record FROM org_headline JOIN headline USING(id) WHERE headline.org_id='generation'")))
             (record (json-parse-string payload :object-type 'plist)))
        (sqlite-execute db "UPDATE headline SET title='Retained' WHERE org_id='generation'")
        (sqlite-execute
         db "UPDATE org_headline SET record=? WHERE id=(SELECT id FROM headline WHERE org_id='generation')"
         (vector (json-serialize (plist-put record :title "Retained"))))
        (sqlite-execute
         db "UPDATE headline_projection SET record_payload=? WHERE logical_id='generation'"
         (vector (json-serialize record)))))
    (should (equal "Retained"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "generation"))))
    (let* ((observed (vector nil))
          (org-glance-cache--recovery-publication-hook
           (lambda ()
             (aset observed 0
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "generation")))
             (error "simulated recovery publication failure"))))
      (should-error (org-glance-cache:recover graph) :type 'error)
      (should (equal "Retained" (aref observed 0))))
    (should (equal "Retained"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "generation"))))
    (org-glance-cache:recover graph)
    (should (equal "Authoritative"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "generation"))))))

(ert-deftest org-glance-test:private-cache-migration-preserves-the-shared-database ()
  "Import committed org-glance Rows while leaving the old database untouched."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "owned" "* TODO Owned"))
    (let* ((target (org-glance-cache:path graph))
           (legacy (org-glance-graph:cache-file graph "glance.sqlite3")))
      (org-glance-test:with-sqlite (db target)
        (sqlite-execute db "PRAGMA user_version=6")
        (sqlite-execute db "UPDATE headline SET producer='glance'")
        (sqlite-execute db "UPDATE source SET producer='glance'")
        (sqlite-execute db "UPDATE headline_projection SET parser_contract='glance:2',record_payload='{}'")
        (sqlite-execute db "CREATE TABLE glance_payload(path TEXT)")
        (sqlite-execute db "INSERT INTO glance_payload VALUES('peer-preserved')"))
      (rename-file target legacy)
      (delete-directory (org-glance-graph:headline-data-path graph "owned") t)
      (let ((digest (org-glance-cache--file-digest legacy)))
        (org-glance-cache--migrate graph)
        (should (equal digest (org-glance-cache--file-digest legacy))))
      (should (equal "Owned" (org-glance-headline-metadata:title
                              (org-glance-cache:headline graph "owned"))))
      (org-glance-cache--read-db
       graph
       (lambda (held)
         (should-not (sqlite-select held "SELECT name FROM sqlite_master WHERE name='glance_payload'"))
         (should (equal '(("org-glance"))
                        (sqlite-select held "SELECT producer FROM headline")))
         (should (equal '((0)) (sqlite-select held "SELECT verified FROM headline_family")))))
      (let ((peer (sqlite-open legacy)))
        (unwind-protect
            (progn
              (sqlite-execute peer "BEGIN IMMEDIATE")
              (sqlite-execute peer "DELETE FROM glance_payload")
              (org-glance-cache:recover graph)
              (should (equal "Owned" (org-glance-headline-metadata:title
                                      (org-glance-cache:headline graph "owned"))))
              (should (equal '(("peer-preserved"))
                             (org-glance-test:with-sqlite (other legacy)
                               (sqlite-select other "SELECT path FROM glance_payload")))))
          (sqlite-rollback peer)
          (sqlite-close peer)))
      (with-temp-file legacy (insert "unreadable old cache"))
      (org-glance-cache--migrate graph)
      (should (equal "Owned" (org-glance-headline-metadata:title
                              (org-glance-cache:headline graph "owned")))))))

(ert-deftest org-glance-test:private-cache-migration-opens-the-legacy-file-read-only ()
  "Refuse writes through the migration handle, including URI-special paths."
  (with-temp-directory directory
    (let* ((graph (org-glance-graph (f-join directory "space ? café")))
           (target (org-glance-cache:path graph))
           (legacy (org-glance-graph:cache-file graph "glance.sqlite3"))
           (execute (symbol-function 'sqlite-execute))
           (probes 0))
      (org-glance-test:with-sqlite (db target)
        (org-glance-graph:add graph
                              (org-glance-test:headline "owned" "* Read-only snapshot"))
        (sqlite-execute db "PRAGMA user_version=6"))
      (rename-file target legacy)
      (let ((before (org-glance-cache--file-digest legacy)))
        (cl-letf (((symbol-function 'sqlite-execute)
                   (lambda (handle sql &rest args)
                     (prog1 (apply execute handle sql args)
                       (when (equal sql "ATTACH DATABASE ? AS legacy")
                         (cl-incf probes)
                         (should-error
                          (funcall execute handle
                                   "CREATE TABLE legacy.forbidden(value TEXT)")
                          :type 'sqlite-error))))))
          (org-glance-cache--migrate graph))
        (should (= 1 probes))
        (should (equal "Read-only snapshot"
                       (org-glance-headline-metadata:title
                        (org-glance-cache:headline graph "owned"))))
        (should (equal before (org-glance-cache--file-digest legacy)))))))

(ert-deftest org-glance-test:private-cache-migration-reads-committed-live-wal ()
  "Import committed WAL rows while a peer holds a newer uncommitted edit."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "owned" "* Original"))
    (let* ((target (org-glance-cache:path graph))
           (legacy (org-glance-graph:cache-file graph "glance.sqlite3")))
      (org-glance-test:with-sqlite (db target)
        (sqlite-execute db "PRAGMA user_version=6")
        (sqlite-execute db "VACUUM INTO ?" (vector legacy)))
      (delete-file target)
      (org-glance-test:with-sqlite (peer legacy)
        (sqlite-select peer "PRAGMA journal_mode=WAL")
        (sqlite-select peer "PRAGMA wal_autocheckpoint=0")
        (let ((before (org-glance-cache--file-digest legacy)))
          (sqlite-execute peer "UPDATE headline_projection SET record_payload=replace(record_payload,'Original','Committed')")
          (should (equal before (org-glance-cache--file-digest legacy))))
        (sqlite-execute peer "BEGIN IMMEDIATE")
        (sqlite-execute peer "UPDATE headline_projection SET record_payload=replace(record_payload,'Committed','Draft')")
        (org-glance-cache--migrate graph)
        (org-glance-test:with-sqlite (imported target)
          (should (equal '((1))
                         (sqlite-select imported "SELECT instr(record_payload,'Committed')>0 FROM headline_projection WHERE logical_id='owned'"))))))))

(ert-deftest org-glance-test:private-cache-migration-rejects-wal-during-copy ()
  "Leave migration retryable if a peer publishes a WAL during the copy."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "owned" "* Original"))
    (let* ((target (org-glance-cache:path graph))
           (legacy (org-glance-graph:cache-file graph "glance.sqlite3"))
           (execute (symbol-function 'sqlite-execute))
           (copy (symbol-function 'copy-file))
           refused peer)
      (org-glance-test:with-sqlite (db target)
        (sqlite-execute db "PRAGMA user_version=6")
        (sqlite-select db "PRAGMA wal_checkpoint(TRUNCATE)"))
      (rename-file target legacy)
      (unwind-protect
          (cl-letf (((symbol-function 'sqlite-execute)
                     (lambda (handle sql &rest args)
                       (when (and (not refused)
                                  (equal sql "ATTACH DATABASE ? AS legacy"))
                         (setq refused t)
                         (signal 'sqlite-error '("unable to open database file")))
                       (apply execute handle sql args)))
                    ((symbol-function 'copy-file)
                     (lambda (source destination &rest args)
                       (prog1 (apply copy source destination args)
                         (when (file-equal-p source legacy)
                           (setq peer (sqlite-open legacy))
                           (sqlite-execute peer "PRAGMA user_version=7"))))))
            (should-error (org-glance-cache--migrate graph) :type 'sqlite-error)
            (should refused)
            (should-not (file-exists-p target))
            (should peer)
            (should (file-exists-p (concat legacy "-wal")))
            (should (equal '((7)) (sqlite-select peer "PRAGMA user_version"))))
        (when peer (sqlite-close peer))))))

(ert-deftest org-glance-test:private-cache-migration-preserves-unknown-legacy-bytes ()
  "An unknown legacy format remains intact while canonical sources rebuild."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "owned" "* Canonical"))
    (let ((target (org-glance-cache:path graph))
          (legacy (org-glance-graph:cache-file graph "glance.sqlite3")))
      (delete-file target)
      (with-temp-file legacy (insert "unknown cache format"))
      (org-glance-cache--reconcile-now graph)
      (should (equal "Canonical" (org-glance-headline-metadata:title
                                  (org-glance-cache:headline graph "owned"))))
      (should (equal "unknown cache format" (f-read-text legacy))))))

(ert-deftest org-glance-test:private-cache-migration-rebuilds-peer-only-projections ()
  "Peer metadata becomes a recovery Row until org-glance verifies the source."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "owned" "* TODO Independently parsed"))
    (let* ((target (org-glance-cache:path graph))
           (legacy (org-glance-graph:cache-file graph "glance.sqlite3")))
      (org-glance-test:with-sqlite (db target)
        (sqlite-execute db "PRAGMA user_version=6")
        (sqlite-execute db "DELETE FROM org_headline")
        (sqlite-execute db "UPDATE headline_projection SET parser_contract='glance:2',record_payload='{}'"))
      (rename-file target legacy)
      (let ((peer (sqlite-open legacy)))
        (unwind-protect
            (progn
              (sqlite-execute peer "BEGIN IMMEDIATE")
              (sqlite-execute peer "DELETE FROM headline_family")
              (org-glance-cache--migrate graph)
              (should (equal "unavailable"
                             (org-glance-headline-metadata:recovery
                              (org-glance-cache:headline graph "owned")))))
          (sqlite-rollback peer)
          (sqlite-close peer)))
      (org-glance-cache--reconcile-now graph)
      (should (equal "Independently parsed"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:headline graph "owned")))))))

(ert-deftest org-glance-test:cache-recovery-refuses-a-concurrent-publication ()
  "Recovery cannot replace a local Row committed after its inventory proof."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "concurrent" "* TODO Before"))
    (let ((proof-scans 0)
          (original (symbol-function
                     'org-glance-cache--directory-proof-current-p))
          (org-glance-cache--recovery-publication-hook
           (lambda ()
             (org-glance-graph:add graph
               (org-glance-test:headline "concurrent" "* TODO Concurrent")))))
      (cl-letf (((symbol-function 'org-glance-cache--directory-proof-current-p)
                 (lambda (&rest args)
                   (cl-incf proof-scans)
                   (apply original args))))
        (should-error (org-glance-cache:recover graph) :type 'error)
        (should (= 0 proof-scans))))
    (should (equal "Concurrent"
                   (org-glance-headline-metadata:title
                    (org-glance-cache:headline graph "concurrent"))))))

(defun org-glance-test--deep-history (family id)
  "Write 31 Snapshots for ID in FAMILY and return newest-first event rows."
  (let (rows)
    (dotimes (index 31)
      (let* ((parents (and rows (list (caar rows))))
             (event (org-glance-version:write-snapshot
                     family id parents "glance"
                     (org-glance-test:org-with-id (format "* Draft %d" index) id))))
        (push (list (org-glance-version:id event) (json-serialize (vconcat parents))) rows)))
    rows))

(ert-deftest org-glance-test:cache-cold-history-parses-only-leaves ()
  "Verify every Snapshot but parse only the current projection on rebuild."
  (org-glance-test:with-graph graph
    (let* ((id "deep-history")
           (family (org-glance-graph:headline-data-path graph id))
           (rows (org-glance-test--deep-history family id))
           (first (caar (last rows)))
           (parse (symbol-function 'org-glance-cache--version-metadata))
           parsed)
      (cl-letf (((symbol-function 'org-glance-cache--version-metadata)
                 (lambda (target owner version text)
                   (push (org-glance-version:id version) parsed)
                   (funcall parse target owner version text))))
        (org-glance-cache:rebuild graph))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should (equal (cl-sort (copy-sequence rows) #'string< :key #'car)
                       (sqlite-select db "SELECT event_id,parents_json FROM headline_event ORDER BY event_id"))))
      (dolist (row rows)
        (should (plist-get (org-glance-cache:material-state graph id (car row)) :available)))
      (write-region "* Changed bytes" nil (org-glance-version:data-file family first) nil 'silent)
      (org-glance-cache:rebuild graph)
      (should-not (plist-get (org-glance-cache:material-state graph id first) :available))
      (should (equal (caar rows) (plist-get (org-glance-cache:material-state graph id) :version)))
      (should (equal (list (caar rows)) parsed)))))

(ert-deftest org-glance-test:cache-cold-history-progress-and-cancel ()
  "Withdraw the worker ticket on progress inside a single family."
  (org-glance-test:with-graph graph
    (let* ((id "deep-history")
           (family (org-glance-graph:headline-data-path graph id))
           (total (length (org-glance-test--deep-history family id)))
           (read-payload (symbol-function 'org-glance-version--read-payload))
           (report (symbol-function 'org-glance-cache--report-progress))
           (org-glance-cache-progress-step 5)
           (org-glance-cache--worker-ticket (make-temp-file (f-join dir "ticket")))
           (reads 0))
      (cl-letf (((symbol-function 'org-glance-version--read-payload)
                 (lambda (path)
                   (cl-incf reads)
                   (funcall read-payload path)))
                ((symbol-function 'org-glance-cache--report-progress)
                 (lambda (start phase done count &rest unit)
                   (apply report start phase done count unit)
                   (when (and (equal count total) (< 0 done count) (< 0 reads total))
                     (delete-file org-glance-cache--worker-ticket)))))
        (should (condition-case nil (progn (org-glance-cache:rebuild graph) nil)
                  (quit t)))
        (should (< 0 reads total))))))

(ert-deftest org-glance-test:cache-cold-history-holds-malformed-notices ()
  "Stop census and incremental cursors before unreadable ancestor content."
  (org-glance-test:with-graph graph
    (let* ((id "late-notice")
           (family (org-glance-graph:headline-data-path graph id))
           (good (org-glance-version:id
                  (org-glance-version:write-snapshot
                   family id nil "peer" (org-glance-test:org-with-id "* First" id))))
           (bad (org-glance-version:id
                 (org-glance-version:write-snapshot family id (list good) "peer" "no heading")))
           (prefix (org-glance-change-log:encode "put" id good))
           (bytes (concat prefix (org-glance-change-log:encode "put" id bad)))
           (segment "portable/32ea43e7-cf4f-4f4a-9baa-961be327a529/00000000.jsonl"))
      (org-glance-version:write-snapshot
       family id (list bad) "peer" (org-glance-test:org-with-id "* Latest" id))
      (org-glance-cache:reconcile-log-cache graph (lambda () (list (cons segment bytes))))
      (should (equal (list (length prefix) (length prefix) nil)
                     (list (org-glance-cache--with-db graph
                             (lambda (db) (org-glance-cache:log-cursor db segment)))
                           (org-glance-cache:consume-log-segment
                            graph (concat (file-name-directory segment) "00000001.jsonl") bytes)
                           (plist-get (org-glance-cache:material-state graph id bad) :available)))))))

(ert-deftest org-glance-test:cache-reconcile-progress-and-cancel ()
  "Cancel a real worker after discovery and retry the pending request."
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph))
          (file (f-join dir ".org-glance" "cache-epoch.json"))
          (a "12345678-2222-4333-8444-555566667777")
          (b "12345678-2222-4333-8444-555566667778")
          (org-glance-cache-progress-step 1)
          (org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-cache--refresh-failed-at (make-hash-table :test #'eq)))
      (org-glance-graph:add graph (org-glance-test:headline "cached" "* First"))
      (org-glance-test:epoch-request file a)
      (org-glance-cache:refresh graph)
      (org-glance-test:epoch-request file b)
      (let ((command (symbol-function 'org-glance-cache--worker-command)))
        (cl-letf (((symbol-function 'org-glance-cache--worker-command)
                   (lambda (target)
                     (let ((args (funcall command target)))
                       (append (butlast args 2)
                               '("--eval" "(advice-add 'org-glance-cache--project-census-family :before (lambda (&rest _) (sleep-for 1)))")
                               (last args 2))))))
          (org-glance-cache:refresh-async graph t)))
      (let* ((process (gethash graph org-glance-cache--refresh-processes))
             (buffer (process-buffer process)))
        (unwind-protect
            (with-timeout (30 (ert-fail "Reconciliation did not finish"))
              (while (and (process-live-p process)
                          (not (with-current-buffer buffer
                                 (string-search "1/1 families" (buffer-string)))))
                (accept-process-output process 0.05))
              (should (process-live-p process))
              (should (string-match-p "cache reconcile: .* families"
                                      (process-get process 'progress)))
              (let ((job (process-get process 'org-glance-job)))
                (should (memq job (org-glance-job:active-runs root)))
                (should (eq 'epoch (org-glance-job-trigger job)))
                (should (= (process-id process) (org-glance-job-pid job)))
                (should (eq buffer (org-glance-job-log job)))
                (should (org-glance-job-phase job)))
              (with-current-buffer buffer
                (should (eq (key-binding (kbd "C-c C-k"))
                            'org-glance-cancel-cache-reconciliation))
                (call-interactively #'org-glance-cancel-cache-reconciliation))
              (while (process-live-p process) (accept-process-output process 0.1))
              (should-not (org-glance-job:active root))
              (should (eq 'cancelled (org-glance-job-outcome (car (org-glance-job:recent root)))))
              (should-not (gethash graph org-glance-cache--refresh-processes))
              (should-not (gethash graph org-glance-cache--refresh-failed-at))
              (should (equal (list (list a)) (org-glance-test:epoch-receipt graph)))
              (should-not (directory-files (file-name-directory (org-glance-cache:path graph))
                                           nil "\\`\\.generation-stage-"))
              (org-glance-cache:refresh-async graph t)
              (should-not (gethash graph org-glance-cache--refresh-processes))
              (let ((org-glance-cache-refresh-interval 0))
                (org-glance-cache:refresh-async graph t))
              (org-glance-cache--wait-for-refresh graph)
              (should (equal '(complete cancelled)
                             (mapcar #'org-glance-job-outcome (org-glance-job:recent root))))
              (let* ((job (car (org-glance-job:recent root)))
                     (counters (org-glance-job-counters job)))
                (should (equal '(1 1 1 0 1)
                               (mapcar (lambda (key) (plist-get counters key))
                                       '(:inventoried :projection-attempts :projected
                                         :unresolved :publications))))
                (should-not (eq buffer (org-glance-job-log job)))
                (with-current-buffer buffer
                  (should-error (call-interactively #'org-glance-cancel-cache-reconciliation)
                                :type 'user-error)))
              (should (equal (list (list b)) (org-glance-test:epoch-receipt graph))))
          (when (process-live-p process) (delete-process process))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest org-glance-test:cache-reconcile-quit-while-waiting ()
  "Quitting a foreground wait also interrupts its worker."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (command (symbol-function 'org-glance-cache--worker-command)))
      (cl-letf (((symbol-function 'org-glance-cache--worker-command)
                 (lambda (target)
                   (append '("sh" "-c" "read -r gate && exec \"$@\"" "sh")
                           (funcall command target)))))
        (org-glance-cache:refresh-async graph t))
      (let* ((worker (gethash graph org-glance-cache--refresh-processes))
             (buffer (process-buffer worker)))
        (unwind-protect
            (progn
              (kill-buffer buffer)
              (should-not (process-buffer worker))
              (cl-letf (((symbol-function 'accept-process-output)
                         (lambda (&rest _) (signal 'quit nil))))
                (should (condition-case nil
                            (progn (org-glance-cache--wait-for-refresh graph) nil)
                          (quit t))))
              (process-send-string worker "release\n")
              (org-glance-cache--wait-for-refresh graph)
              (should (= (process-exit-status worker) org-glance-cache--cancelled-exit)))
          (when (process-live-p worker) (delete-process worker))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest org-glance-test:cache-refresh-worker-rebuilds-in-separate-emacs ()
  "The real batch worker rebuilds a deleted cache and exits successfully."
  (with-temp-directory dir
    (let* ((graph (org-glance-graph dir))
           (id "worker-visible")
           (data-path (org-glance-graph:headline-data-path graph id)))
      (org-glance-version:write-snapshot
       data-path id nil "test"
       (org-glance-test:org-with-id "* TODO Worker visible" id)
       0)
      (let ((cache (org-glance-cache:path graph)))
        (when (file-exists-p cache) (delete-file cache)))
      (remhash (org-glance-graph:directory graph) org-glance-graph:list)
      (let* ((buffer (generate-new-buffer " *org-glance-worker-test*"))
             (process
              (make-process
               :name "org-glance-worker-test"
               :buffer buffer
               :command (org-glance-cache--worker-command graph)
               :connection-type 'pipe
               :coding 'utf-8-unix
               :noquery t)))
        (unwind-protect
            (progn
              (while (process-live-p process)
                (accept-process-output process 0.1))
              (should (= 0 (process-exit-status process)))
              (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
                (should (equal (list (list id "current"))
                               (sqlite-select
                                db
                                "SELECT logical_id,role FROM headline_projection WHERE logical_id=?"
                                (vector id))))))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest org-glance-test:headline-read-never-enters-reconciliation ()
  "A graph read neither polls external state nor requests maintenance."
  (with-temp-directory dir
    (cl-letf (((symbol-function 'org-glance-graph--external-survey)
               (lambda (&rest _) (ert-fail "read surveyed external state")))
              ((symbol-function 'org-glance-graph:refresh-external)
               (lambda (&rest _) (ert-fail "read folded external state")))
              ((symbol-function 'org-glance-cache:refresh-async)
               (lambda (&rest _) (ert-fail "read requested reconciliation")))
              ((symbol-function 'org-glance-cache:reconcile-inventory)
               (lambda (&rest _) (ert-fail "read reconciled inventory"))))
      (let ((graph (org-glance-graph dir)))
        (org-glance-graph:headlines graph)))))

(ert-deftest org-glance-test:shared-cache-inventory-finds-a-relay-free-snapshot ()
  "A live inventory fold discovers an immutable Snapshot without a relay line."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Before"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (leaf (car (org-glance-version:candidates
                       (org-glance-version:history dir "a"))))
           (content (replace-regexp-in-string
                     "TODO Before" "DONE After"
                     (org-glance-graph:get-content graph "a") t t)))
      (org-glance-version:write-snapshot
       dir "a" (list (org-glance-version:id leaf)) "glance" content)
      (should (equal "Before"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:metadata graph "a"))))
      (should (= 1 (org-glance-cache:reconcile-inventory graph)))
      (let ((metadata (org-glance-cache:metadata graph "a")))
        (should (equal "After" (org-glance-headline-metadata:title metadata)))
        (should (equal "DONE" (org-glance-headline-metadata:state metadata)))))))

(ert-deftest org-glance-test:shared-cache-commit-failure-reaches-the-writer ()
  "A durable event remains retryable when its required projection commit fails."
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache--after-append)
               (lambda (&rest _) (error "projection failed"))))
      (should-error
       (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Alpha"))
       :type 'error))
    (should (= 1 (length (org-glance-version:history
                          (org-glance-graph:headline-data-path graph "a") "a"))))))

(ert-deftest org-glance-test:publication-keeps-pinned-readers-and-open-writers ()
  "Pinned reads retain old Rows; existing handles write the published inode."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "pinned" "* Before"))
    (let* ((path (org-glance-cache:path graph))
           (inode (file-attribute-file-identifier (file-attributes path))))
      (org-glance-test:with-sqlite (reader path)
        (org-glance-test:with-sqlite (writer path)
          (sqlite-execute reader "BEGIN")
          (should (equal '(("Before"))
                         (sqlite-select reader "SELECT title FROM headline")))
          (org-glance-cache--with-staged-generation
           graph
           (lambda ()
             (org-glance-cache--with-db
              graph (lambda (db)
                      (sqlite-execute db "UPDATE headline SET title='Published'")))))
          (should (equal inode
                         (file-attribute-file-identifier (file-attributes path))))
          (should (equal '(("Before"))
                         (sqlite-select reader "SELECT title FROM headline")))
          (sqlite-commit reader)
          (should (equal '(("Published"))
                         (sqlite-select reader "SELECT title FROM headline")))
          (sqlite-execute writer "UPDATE headline SET title='Later writer'")
          (should (equal '(("Later writer"))
                         (sqlite-select reader "SELECT title FROM headline"))))))))

(ert-deftest org-glance-test:readers-wait-for-the-first-complete-generation ()
  "An opened live file remains unavailable until its first generation commits."
  (with-temp-directory dir
    (let* ((org-glance-graph-after-open-functions nil)
           (graph (org-glance-graph dir))
           (path (org-glance-cache:path graph)))
      (make-directory (file-name-directory path) t)
      (org-glance-test:with-sqlite (db path)
        (should-not (plist-get (org-glance-cache:authority graph) :families))
        (should-not (org-glance-cache:headlines graph))
        (should-not (org-glance-cache:headline graph "first")))
      (org-glance-graph:add graph
        (org-glance-test:headline "first" "* First"))
      (should (equal "First"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:headline graph "first")))))))

(ert-deftest org-glance-test:publication-refuses-a-commit-during-staging ()
  "A concurrent committed change makes the staged snapshot stale."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "race" "* Before"))
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (should-error
       (org-glance-cache--with-staged-generation
        graph
        (lambda ()
          (sqlite-execute writer "UPDATE headline SET title='Concurrent'")
          (org-glance-cache--with-db
           graph (lambda (db)
                   (sqlite-execute db "UPDATE headline SET title='Stale'")))))
       :type 'error)
      (should (equal '(("Concurrent"))
                     (sqlite-select writer "SELECT title FROM headline"))))))

(ert-deftest org-glance-test:additive-schema-migrates-as-a-complete-generation ()
  "Migration preserves Rows and publishes the new schema atomically."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "migrate" "* Authoritative"))
    (org-glance-test:with-sqlite (reader (org-glance-cache:path graph))
      (sqlite-execute reader "UPDATE headline SET title='Retained'")
      (sqlite-execute reader "DROP TABLE cache_migration")
      (sqlite-execute
       reader (format "PRAGMA user_version=%d" (1- org-glance-cache:version)))
      (sqlite-execute reader "BEGIN")
      (should (equal '(("Retained"))
                     (sqlite-select reader "SELECT title FROM headline")))
      (org-glance-cache:reconcile-families graph '("migrate"))
      (should (equal '(("Retained"))
                     (sqlite-select reader "SELECT title FROM headline")))
      (should (= (1- org-glance-cache:version)
                 (caar (sqlite-select reader "PRAGMA user_version"))))
      (sqlite-commit reader)
      (should (equal '(("Retained"))
                     (sqlite-select reader "SELECT title FROM headline")))
      (should (equal '((11 12 "upgrade"))
                     (sqlite-select reader "SELECT * FROM cache_migration")))
      (should (= org-glance-cache:version
                 (caar (sqlite-select reader "PRAGMA user_version")))))))

(ert-deftest org-glance-test:publication-respects-an-active-live-writer ()
  "A staged publication preserves an already active live writer transaction."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "writer" "* Before"))
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (let ((prepare (symbol-function 'org-glance-cache--prepare)))
        (let ((org-glance-cache--recovery-publication-hook
               (lambda ()
                 (sqlite-execute writer "BEGIN IMMEDIATE")
                 (sqlite-execute writer "UPDATE headline SET title='Writer'"))))
          (cl-letf (((symbol-function 'org-glance-cache--prepare)
                     (lambda (db)
                       (funcall prepare db)
                       (sqlite-execute db "PRAGMA busy_timeout=0"))))
            (should-error
             (org-glance-cache--with-staged-generation
              graph (lambda () nil))
             :type 'sqlite-error))
          (sqlite-commit writer)
          (org-glance-cache--read-db
           graph
           (lambda (db)
             (should (equal '(("Writer"))
                            (sqlite-select db "SELECT title FROM headline"))))))))))

(ert-deftest org-glance-test:publication-refuses-a-source-change-after-census ()
  "An unannounced immutable event invalidates the staged directory proof."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "source-race" "* Before"))
    (let* ((dir (org-glance-graph:headline-data-path graph "source-race"))
           (leaf (car (org-glance-version:current dir "source-race")))
           (before (org-glance-cache:authority graph))
           (org-glance-cache--recovery-publication-hook
            (lambda ()
              (org-glance-version:write-snapshot
               dir "source-race" (list (org-glance-version:id leaf))
               "peer" "* Concurrent source\n"))))
      (should-error (org-glance-cache:recover graph) :type 'error)
      (should (equal before (org-glance-cache:authority graph))))))

(ert-deftest org-glance-test:publication-failure-rolls-back-schema-and-rows ()
  "A failure after copying one table restores the complete live generation."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "rollback" "* Before"))
    (let ((before (org-glance-cache:authority graph))
          (original (symbol-function 'sqlite-execute))
          (copied 0))
      (cl-letf (((symbol-function 'sqlite-execute)
                 (lambda (db sql &rest args)
                   (when (string-prefix-p "INSERT INTO main." sql)
                     (cl-incf copied)
                     (when (= copied 2) (error "injected publication failure")))
                   (apply original db sql args))))
        (should-error
         (org-glance-cache--with-staged-generation
          graph
          (lambda ()
            (org-glance-cache--with-db
             graph (lambda (db)
                     (sqlite-execute db "UPDATE headline SET title='Aborted'")))))
         :type 'error))
      (should (= copied 2))
      (should (equal before (org-glance-cache:authority graph))))))

(ert-deftest org-glance-test:bulk-family-work-releases-the-live-writer ()
  "Family parsing runs on the stage while a live writer can acquire its lock."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "outside" "* Before"))
    (let* ((path (org-glance-cache:path graph))
           (dir (org-glance-graph:headline-data-path graph "outside"))
           (leaf (car (org-glance-version:current dir "outside")))
           (original (symbol-function 'org-glance-cache--project-family))
           (observed 0))
      (org-glance-version:write-snapshot
       dir "outside" (list (org-glance-version:id leaf)) "peer" "* After\n")
      (cl-letf (((symbol-function 'org-glance-cache--project-family)
                 (lambda (&rest args)
                   (should-not (equal path (org-glance-cache:path graph)))
                   (org-glance-test:with-sqlite (writer path)
                     (sqlite-execute writer "PRAGMA busy_timeout=0")
                     (sqlite-execute writer "BEGIN IMMEDIATE")
                     (cl-incf observed)
                     (sqlite-rollback writer))
                   (apply original args))))
        (org-glance-cache:reconcile-inventory graph))
      (should (= 1 observed)))))

(ert-deftest org-glance-test:public-stage-publisher-retains-concurrent-commits ()
  "The standalone publication API keeps its commit guard and live handle."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "standalone" "* Original"))
    (with-temp-directory stage-directory
      (let* ((path (org-glance-cache:path graph))
             (stage (expand-file-name "stage.sqlite3" stage-directory)))
        (org-glance-test:with-sqlite (live path)
          (sqlite-execute live "VACUUM INTO ?" (vector stage))
          (org-glance-test:with-sqlite (db stage)
            (sqlite-execute db "UPDATE headline SET title='Stage'"))
          (should-error
           (org-glance-cache:publish-staged
            path stage
            (lambda ()
              (sqlite-execute live "UPDATE headline SET title='Peer'"))))
          (should (equal '(("Peer"))
                         (sqlite-select live "SELECT title FROM headline")))
          (org-glance-cache:publish-staged path stage)
          (should (equal '(("Stage"))
                         (sqlite-select live "SELECT title FROM headline")))
          (should (file-exists-p stage)))))))

(ert-deftest org-glance-test:warm-refresh-never-clones-a-generation ()
  "A current warm inventory performs no staging work."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "warm" "* Warm"))
    (org-glance-cache:refresh graph)
    (cl-letf (((symbol-function 'org-glance-cache--with-staged-generation)
               (lambda (&rest _) (ert-fail "warm refresh cloned database"))))
      (org-glance-cache:refresh graph))))

(ert-deftest org-glance-test:local-write-prepares-before-taking-the-live-writer ()
  "Local CRUD parses outside its transaction and avoids database cloning."
  (org-glance-test:with-graph graph
    (let ((path (org-glance-cache:path graph))
          (family (symbol-function 'org-glance-cache--prepare-family))
          (headline (symbol-function 'org-glance-cache--prepare-headline))
          (prepared 0))
      (cl-labels
          ((check-free ()
             (org-glance-test:with-sqlite (writer path)
               (sqlite-execute writer "PRAGMA busy_timeout=0")
               (sqlite-execute writer "BEGIN IMMEDIATE")
               (cl-incf prepared)
               (sqlite-rollback writer))))
        (cl-letf (((symbol-function 'org-glance-cache--prepare-family)
                   (lambda (&rest args) (check-free) (apply family args)))
                  ((symbol-function 'org-glance-cache--prepare-headline)
                   (lambda (&rest args) (check-free) (apply headline args)))
                  ((symbol-function 'org-glance-cache--with-staged-generation)
                   (lambda (&rest _) (ert-fail "CRUD cloned the database"))))
          (org-glance-graph:add graph
                                (org-glance-test:headline "incremental" "* Incremental"))))
      (should (= prepared 2))
      (should (equal "Incremental"
                     (org-glance-headline-metadata:title
                      (org-glance-cache:headline graph "incremental")))))))


(ert-deftest org-glance-test:external-snapshot-precedes-inventory-failure ()
  "Publish a notified Snapshot before an unrelated inventory failure."
  (org-glance-test:with-graph graph
    (let* ((id "repaired-current")
           (dir (org-glance-graph:headline-data-path graph id)))
      (org-glance-graph:add graph
        (org-glance-test:headline id "* Original"))
      (let* ((parent (car (org-glance-version:current dir id)))
             (contents (concat "* Repaired current\n:PROPERTIES:\n"
                               ":ORG_GLANCE_ID: " id "\n:END:\n")))
        (org-glance-version:write-snapshot
         dir id (list (org-glance-version:id parent)) "glance" contents 10)
        (org-glance-test:write
         (org-glance-graph:external-path graph)
         (concat (json-serialize (list :id id :at "2026-11-02T07:35:34Z")) "\n")))
      (cl-letf (((symbol-function 'org-glance-cache--reconcile-now)
                 (lambda (_graph) (error "Unrelated inventory failed"))))
        (should-error
         (org-glance-cache:refresh-batch (org-glance-graph:directory graph))))
      (should (equal "Repaired current"
                     (org-glance-headline-metadata:title
                      (org-glance-graph:live-meta graph id)))))))

(ert-deftest org-glance-test:cache-decodes-equal-payloads-once-per-snapshot ()
  "Equal payloads share decoding within a snapshot and refresh after a write."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "decode" "* TODO Decode :work:" "body"))
    (let ((decoded 0)
          (decode (symbol-function 'org-glance-headline-metadata:deserialize)))
      (cl-letf (((symbol-function 'org-glance-headline-metadata:deserialize)
                 (lambda (record) (cl-incf decoded) (funcall decode record))))
        (dotimes (iteration 2)
          (let ((before decoded))
            (should (equal "Decode" (org-glance-headline-metadata:title
                                      (car (org-glance-cache:headlines graph)))))
            (should (= (if (zerop iteration) 1 0) (- decoded before)))))))
    (org-glance-graph:add graph
      (org-glance-test:headline "decode" "* TODO Updated :work:" "new body"))
    (should (equal "Updated" (org-glance-headline-metadata:title
                              (car (org-glance-cache:headlines graph)))))))


(ert-deftest org-glance-test:cache-point-addresses-use-indexes ()
  "Logical and exact-version point reads search the projection indexes."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "indexed" "* Indexed"))
    (let* ((version (plist-get (org-glance-cache:material-state graph "indexed") :version))
           (address (concat "indexed/" version))
           (select (symbol-function 'sqlite-select))
           plans)
      (org-glance-cache--read-db
       graph (lambda (db)
               (should (member "headline_projection_logical_role"
                               (mapcar #'cadr (sqlite-select db "PRAGMA index_list(headline_projection)"))))))
      (cl-letf (((symbol-function 'sqlite-select)
                 (lambda (db sql &rest args)
                   (when (and (string-prefix-p "SELECT " sql)
                              (or (string-search "FROM headline_projection" sql)
                                  (string-search "JOIN headline_projection" sql)
                                  (string-search "FROM headline_event" sql)))
                     (push (apply select db (concat "EXPLAIN QUERY PLAN " sql) args) plans))
                   (apply select db sql args))))
        (should (org-glance-headline-metadata? (org-glance-cache:metadata graph "indexed")))
        (should (org-glance-headline-metadata? (org-glance-cache:headline graph "indexed")))
        (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "indexed")))
        (should (org-glance-headline-metadata? (org-glance-cache:headline graph address)))
        (should (equal "indexed" (org-glance-cache:logical-id graph address)))
        (org-glance-cache:conflict-headlines graph "indexed")
        (org-glance-cache:material-path graph address))
      (should (>= (length plans) 4))
      (dolist (plan plans)
        (should (cl-some (lambda (row) (string-search "SEARCH" (nth 3 row))) plan))
        (should-not (cl-some (lambda (row) (string-match-p "SCAN \\(headline_projection\\|projection\\|headline_event\\|headline_family\\)" (nth 3 row))) plan))))))

(ert-deftest org-glance-test:logical-readers-agree-on-projection-roles ()
  "Use sole current/recovery logical rows and retain exact-version roles."
  (org-glance-test:with-graph graph
    (dolist (role '("current" "recovery" "conflict" "rejected"))
      (org-glance-graph:add graph (org-glance-test:headline role "* Role"))
      (let ((version (plist-get (org-glance-cache:material-state graph role) :version)))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (sqlite-execute db "UPDATE headline_projection SET role=? WHERE logical_id=?"
                          (vector role role)))
        (let ((live (member role '("current" "recovery"))))
          (dolist (reader '(org-glance-graph:get-headline
                            org-glance-graph:live-meta org-glance-cache:headline
                            org-glance-cache:metadata))
            (let ((metadata (funcall reader graph role)))
              (if live
                  (should (equal role (org-glance-headline-metadata:id metadata)))
                (should-not metadata))))
          (should (eq (not (null live))
                      (not (null (org-glance-graph--tombstone-spec graph role))))))
        (should (org-glance-headline-metadata?
                 (org-glance-cache:headline graph (concat role "/" version))))
        (when (member role '("current" "recovery"))
          (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
            (sqlite-execute
             writer
             "INSERT INTO headline_projection SELECT logical_id,event_id||'-ambiguous',role,source_digest,parser_contract,'{' FROM headline_projection WHERE logical_id=?"
             (vector role)))
          (dolist (reader '(org-glance-graph:get-headline
                            org-glance-graph:live-meta org-glance-cache:headline
                            org-glance-cache:metadata))
            (should-not (funcall reader graph role)))
          (should-not (org-glance-graph--tombstone-spec graph role)))))))

(ert-deftest org-glance-test:compatibility-batch-looks-up-each-id-once ()
  "Apply one observed batch in order and delete only absent headlines."
  (let* ((n 200)
         (headlines (cl-loop for i below n
                             collect (make-org-glance-headline-metadata
                                      :id (format "batch-%d" i) :tags [])))
         (ids (mapcar #'org-glance-headline-metadata:id headlines))
         (prepared (make-hash-table :test #'equal))
         (id (symbol-function 'org-glance-headline-metadata:id))
         (keys 0) (edges 0) applied deleted)
    (dolist (id ids) (puthash id (list id) prepared))
    (puthash (car ids) nil prepared)
    (cl-letf (((symbol-function 'org-glance-headline-metadata:id)
               (lambda (metadata) (cl-incf keys) (funcall id metadata)))
              ((symbol-function 'org-glance-cache--apply-statements)
               (lambda (_db statements) (when statements (push (car statements) applied))))
              ((symbol-function 'org-glance-cache--delete)
               (lambda (_db id) (push id deleted)))
              ((symbol-function 'org-glance-cache--headlines)
               (lambda (_) (ert-fail "Re-read a supplied compatibility snapshot")))
              ((symbol-function 'org-glance-cache--project-edges)
               (lambda (&rest _) (cl-incf edges))))
      (org-glance-cache--project-compatibility-changes
       nil (append ids '("missing" "missing")) headlines prepared)
      (should (equal (cdr ids) (nreverse applied)))
      (should (equal '("missing") deleted))
      (should (= n edges))
      (should (<= keys (* 3 n)))
      (org-glance-cache--project-compatibility-changes
       nil '("removed") nil (make-hash-table :test #'equal))
      (should (equal '("removed" "missing") deleted)))))

(ert-deftest org-glance-test:family-inventory-stays-within-the-id-layout ()
  "Find short and sharded families while pruning legacy/provider subtrees."
  (org-glance-test:with-graph graph
    (dolist (id '("a" "ab" "abcd" "abversions" "long-id"))
      (org-glance-graph:add graph (org-glance-test:headline id "* Family")))
    (let ((legacy (org-glance-graph:headline-data-path graph "legacy"))
          (observe (symbol-function 'org-glance-cache--observe-inventory-directory))
          visited)
      (org-glance-test:write (f-join legacy "data.org") "* Legacy\n")
      (make-directory (f-join legacy "sessions" "provider" "versions") t)
      (cl-letf (((symbol-function 'org-glance-cache--observe-inventory-directory)
                 (lambda (dir thunk)
                   (push dir visited)
                   (funcall observe dir thunk))))
        (should (equal '("a" "ab" "abcd" "abversions" "long-id")
                       (org-glance-cache--family-ids graph))))
      (should-not (cl-some (lambda (path) (string-search "/sessions" path)) visited)))))

(ert-deftest org-glance-test:shard-directory-does-not-own-its-prefix-id ()
  "Resolve a local short ID beside a portable family sharing its prefix."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "pqtail" "* Portable"))
    (let ((local (f-join (org-glance-graph:local-data-path graph) "pq")))
      (org-glance-version:write-snapshot
       local "pq" nil "glance" (org-glance-test:org-with-id "* Local" "pq"))
      (should (equal local (org-glance-graph:headline-data-path graph "pq")))
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal "Local" (org-glance-headline-metadata:title
                              (org-glance-graph:live-meta graph "pq")))))
    (org-glance-graph:add graph (org-glance-test:headline "rs" "* Portable short"))
    (let ((local (f-join (org-glance-graph:local-data-path graph) "rs" "versions")))
      (org-glance-version:write-snapshot
       local "rsversions" nil "glance"
       (org-glance-test:org-with-id "* Local long" "rsversions"))
      (should (equal local (org-glance-graph:headline-data-path graph "rsversions"))))))

(ert-deftest org-glance-test:legacy-short-id-beside-version-named-shard ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "abversions" "* Long"))
    (let ((dir (org-glance-graph:headline-data-path graph "ab")))
      (org-glance-test:write (f-join dir "data.org")
                             (org-glance-test:org-with-id "* Short legacy" "ab")))
    (org-glance-cache:rebuild graph)
    (should (equal "Short legacy" (org-glance-headline-metadata:title
                                   (org-glance-graph:live-meta graph "ab"))))))

(ert-deftest org-glance-test:write-analysis-repairs-a-missing-payload-cache ()
  "Rebuild a missing derived payload table while completing the write."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "repair" "* Before"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "DROP TABLE headline_payload_observation"))
    (org-glance-graph:add graph (org-glance-test:headline "repair" "* After"))
    (should (equal "After" (org-glance-headline-metadata:title
                           (org-glance-graph:live-meta graph "repair"))))))

(ert-deftest org-glance-test:write-analysis-keeps-maintenance-readers-temporary ()
  "Avoid adding idle read connections solely to prepare a write batch."
  (org-glance-test:with-graph graph
    (let* ((path (org-glance-cache:path graph))
           (pooled (lambda ()
                     (cl-count path org-glance-cache--readers
                               :key #'org-glance-cache--reader-path :test #'equal)))
           (before (funcall pooled)))
      (org-glance-graph:add graph (org-glance-test:headline "writer" "* Write"))
      (should (= before (funcall pooled))))))

(ert-deftest org-glance-test:cache-rebuild-canonical-work-contract ()
  "Rebuild missing canonical families and legacy roots through a fresh schema."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "known" "* Known"))
    (org-glance-cache:reconcile-inventory graph t)
    (let* ((directory (org-glance-graph:headline-data-path graph "glance"))
           (version (org-glance-version:write-snapshot
                     directory "glance" nil "peer"
                     (org-glance-test:org-with-id "* Glance" "glance")))
           (source (f-read-bytes (f-join (org-glance-version:directory version) "data.org")))
           (legacy (f-join (org-glance-graph:headline-data-path graph "legacy") "data.org"))
           (wal (f-read-bytes (org-glance-graph:headline-meta-path graph)))
           (identity (org-glance-cache--file-identity (org-glance-cache:path graph))))
      (org-glance-test:write legacy "* Legacy
body
")
      (org-glance-cache--with-db
       graph (lambda (db) (sqlite-execute db "CREATE TABLE obsolete_cache (value TEXT)")))
      (let ((observations 0) (parses 0)
            (observe (symbol-function 'org-glance-version--observe-directories))
            (parse (symbol-function 'org-glance-headline--from-string)))
        (cl-letf (((symbol-function 'org-glance-version--observe-directories)
                   (lambda (&rest args) (cl-incf observations) (apply observe args)))
                  ((symbol-function 'org-glance-headline--from-string)
                   (lambda (&rest args) (cl-incf parses) (apply parse args))))
          (should (= 3 (org-glance-cache:rebuild graph))))
        (should (= 3 observations))
        (should (= 3 parses)))
      (should (equal "Glance" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "glance"))))
      (should (equal "Legacy" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "legacy"))))
      (should (equal identity (org-glance-cache--file-identity
                              (org-glance-cache:path graph))))
      (should (equal source (f-read-bytes (f-join (org-glance-version:directory version)
                                                 "data.org"))))
      (should (file-exists-p legacy))
      (should (equal wal (f-read-bytes (org-glance-graph:headline-meta-path graph))))
      (org-glance-cache--with-db
       graph (lambda (db)
               (should-not (sqlite-select db "SELECT name FROM sqlite_master WHERE name='obsolete_cache'"))))
      (should (eq 'current (org-glance-cache-status (org-glance-graph:directory graph)))))))

(ert-deftest org-glance-config-test-explicit-rebuild-owns-settings-refresh ()
  "Publish the fresh schema even when the rebuild discovers new settings."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "cached" "* PLAN Title"))
    (setq org-glance-configuration '(("todoCycles" . [(("active" . ["PLAN"]))])))
    (let ((org-glance-cache--recovery-publication-hook
           (lambda ()
             (when (gethash graph org-glance-cache--refresh-processes)
               (org-glance-test:await-cache-worker graph)))))
      (should (= 1 (org-glance-cache:rebuild graph))))
    (should (equal "Title" (org-glance-headline-metadata:title
                           (org-glance-cache:headline graph "cached"))))))

(ert-deftest org-glance-test:cache-epoch-git-discovery ()
  "Avoid Git on plain graphs and notice a newly enclosing worktree."
  (with-temp-directory parent
    (let ((temporary-file-directory (file-name-as-directory parent))
          (process-environment (copy-sequence process-environment))
          (trace (f-join parent "git-trace")))
      (org-glance-test:with-graph graph
        (org-glance-test:epoch-request (f-join dir ".org-glance" "cache-epoch.json")
                                        "12345678-2222-4333-8444-555566667777")
        (org-glance-cache:refresh graph)
        (setenv "GIT_TRACE2_EVENT" trace)
        (org-glance-cache:refresh graph)
        (should-not (file-exists-p trace))
        (let ((process-environment (copy-sequence process-environment)))
          (setenv "GIT_TRACE2_EVENT" nil)
          (should (= 0 (process-file "git" nil nil nil "-C" parent "init" "-q"
                                     "--separate-git-dir" (f-join parent "index.git")))))
        (let ((exec-path nil))
          (org-glance-cache:refresh graph))
        (should-not (file-exists-p trace))
        (org-glance-cache:refresh graph)
        (should (file-exists-p trace))))))

(ert-deftest org-glance-test:cache-epoch-publication ()
  "Retry a superseded request and acknowledge only the accepted generation."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "cached" "* First"))
    (let* ((file (f-join dir ".org-glance" "cache-epoch.json"))
           (a "12345678-2222-4333-8444-555566667777")
           (b "12345678-2222-4333-8444-555566667778")
           (c "12345678-2222-4333-8444-555566667779")
           (family (org-glance-graph:headline-data-path graph "cached"))
           (event (car (org-glance-version:inventory family)))
           (attempts 0))
      (org-glance-test:epoch-request file a)
      (org-glance-cache:refresh graph)
      (should (equal (list (list a)) (org-glance-test:epoch-receipt graph)))
      (org-glance-test:epoch-request file b)
      (let ((org-glance-cache--recovery-publication-hook
             (lambda () (error "Injected failure before receipt"))))
        (should-error (org-glance-cache:refresh graph)))
      (should (equal (list (list a)) (org-glance-test:epoch-receipt graph)))
      (let ((org-glance-cache--recovery-publication-hook
             (lambda ()
               (cl-incf attempts)
               (should (equal (list (list a)) (org-glance-test:epoch-receipt graph)))
               (when (= attempts 1)
                 (org-glance-version:write-snapshot
                  family "cached" (list event) "peer" "* Second\n")
                 (org-glance-test:epoch-request file c)))))
        (org-glance-cache:refresh graph)
        (should (= attempts 2))
        (should (equal (list (list c)) (org-glance-test:epoch-receipt graph)))
        (should (equal "Second" (org-glance-headline-metadata:title
                                 (org-glance-cache:headline graph "cached"))))
        (org-glance-cache:refresh graph)
        (should (= attempts 2))))))

(ert-deftest org-glance-test:cache-epoch-interactive-reopen ()
  "Keep a requested rebuild in the batch worker on interactive open."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "warm" "* Warm"))
    (org-glance-cache:close-readers graph)
    (let ((org-glance-cache--refresh-synchronously nil)
          (epoch "12345678-2222-4333-8444-555566667777")
          (foreground 0))
      (org-glance-test:epoch-request (f-join dir ".org-glance" "cache-epoch.json") epoch)
      (let ((org-glance-cache--recovery-publication-hook
             (lambda () (cl-incf foreground))))
        (setq graph (org-glance-test:reopen graph))
        (org-glance-test:await-cache-worker graph))
      (should (zerop foreground))
      (should (equal (list (list epoch)) (org-glance-test:epoch-receipt graph))))))

(ert-deftest org-glance-test:cache-epoch-pilot-reopen ()
  "Reconcile a later unannounced Snapshot when reopening an applied epoch."
  (org-glance-test:with-graph graph
    (let ((org-glance-change-log-pilot-directory (file-name-as-directory dir))
          (org-glance-cache--change-log-timer nil)
          (epoch "12345678-2222-4333-8444-555566667777"))
      (unwind-protect
          (progn
            (org-glance-test:epoch-request (f-join dir ".org-glance" "cache-epoch.json") epoch)
            (org-glance-cache--start-change-log graph)
            (should (equal (list (list epoch)) (org-glance-test:epoch-receipt graph)))
            (org-glance-version:write-snapshot
             (org-glance-graph:headline-data-path graph "offline") "offline" nil
             "peer" (org-glance-test:org-with-id "* Arrived" "offline"))
            (org-glance-cache:close-readers graph)
            (setq graph (org-glance-test:reopen graph))
            (should (equal "Arrived" (org-glance-headline-metadata:title
                                      (org-glance-cache:headline graph "offline")))))
        (when (timerp org-glance-cache--change-log-timer)
          (cancel-timer org-glance-cache--change-log-timer))))))

(ert-deftest org-glance-test:cache-epoch-invalid-request ()
  "Keep the last receipt on malformed, conflicted or lost requests."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "cached" "* First"))
    (let ((file (f-join dir ".org-glance" "cache-epoch.json"))
          (epoch "12345678-2222-4333-8444-555566667777"))
      (org-glance-test:epoch-request file epoch)
      (org-glance-cache:refresh graph)
      (dolist (bytes (list (concat (f-read-text file 'utf-8) "{}")
                           "{}" "<<<<<<< HEAD\n{}\n=======\n{}\n>>>>>>> other" nil))
        (if bytes (org-glance-test:write file bytes) (delete-file file))
        (should-error (org-glance-cache:refresh graph))
        (should (equal (list (list epoch))
                       (org-glance-test:epoch-receipt graph))))
      (org-glance-test:epoch-request file "12345678-2222-4333-8444-555566667778")
      (let* ((latest "12345678-2222-4333-8444-555566667779")
             (org-glance-cache--recovery-publication-hook
              (lambda () (org-glance-test:epoch-request file latest))))
        (org-glance-cache:refresh graph)
        (should (equal (list (list latest))
                       (org-glance-test:epoch-receipt graph)))))))

(ert-deftest org-glance-test:cache-rebuild-keeps-live-state-on-failure-and-evidence ()
  "Preserve committed rows on failure and retain missing admitted events."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "retained" "* Retained"))
    (let ((org-glance-cache--recovery-publication-hook
           (lambda () (error "Injected rebuild failure"))))
      (should-error (org-glance-cache:rebuild graph)))
    (should (equal "Retained" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "retained"))))
    (let* ((dir (org-glance-graph:headline-data-path graph "retained"))
           (event (car (org-glance-version:inventory dir))))
      (delete-directory (org-glance-version:path dir event) t)
      (org-glance-cache:rebuild graph)
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (should (equal (list (list event))
                        (sqlite-select db "SELECT event_id FROM headline_event WHERE logical_id='retained'")))
         (should (equal '((0))
                        (sqlite-select db "SELECT verified FROM headline_family WHERE logical_id='retained'")))))
      (should (eq 'projection (org-glance-cache:needs-reconciliation-p graph))))))

(ert-deftest org-glance-test:cache-staleness-detects-preserved-directory-mtime ()
  "Detect changed inventories even when a synchronizer restores directory mtime."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "stamp" "* Before"))
    (org-glance-cache:reconcile-inventory graph t)
    (let* ((dir (org-glance-graph:headline-data-path graph "stamp"))
           (root (f-join dir "versions"))
           (mtime (file-attribute-modification-time (file-attributes root)))
           (parent (car (org-glance-version:inventory dir))))
      (should-not (org-glance-cache:needs-reconciliation-p graph))
      (org-glance-version:write-snapshot
       dir "stamp" (list parent) "peer"
       (org-glance-test:org-with-id "* After" "stamp"))
      (set-file-times root mtime)
      (should (eq 'inventory (org-glance-cache:needs-reconciliation-p graph)))
      (org-glance-cache--reconcile-now graph)
      (should (equal "After" (org-glance-headline-metadata:title
                              (org-glance-cache:headline graph "stamp"))))
      (should-not (org-glance-cache:needs-reconciliation-p graph)))))

(ert-deftest org-glance-test:cache-staleness-detects-new-local-root ()
  "Detect ignored local families with Git proofs and missing-root proofs."
  (dolist (git '(nil t))
    (when (or (not git) (executable-find "git"))
      (org-glance-test:with-graph graph
        (org-glance-graph:add graph (org-glance-test:headline "known" "* Known"))
        (when git
          (org-glance-test--commit-graph graph "fixture" :init t))
        (org-glance-cache:reconcile-inventory graph t)
        (should-not (org-glance-cache:needs-reconciliation-p graph))
        (org-glance-version:write-snapshot
         (f-join (org-glance-graph:local-data-path graph) "lo" "cal")
         "local" nil "peer" (org-glance-test:org-with-id "* Local" "local"))
        (should (eq 'inventory (org-glance-cache:needs-reconciliation-p graph)))
        (org-glance-cache--reconcile-now graph)
        (should (org-glance-cache:headline graph "local"))
        (should-not (org-glance-cache:needs-reconciliation-p graph))))))

(ert-deftest org-glance-test:cache-staleness-detects-replaced-database ()
  "Reject a Git proof paired with a different nonempty SQLite cache."
  (skip-unless (executable-find "git"))
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "known" "* Known")
                          (org-glance-test:headline "glance" "* Glance"))
    (org-glance-test--commit-graph graph "fixture" :init t)
    (org-glance-cache:reconcile-inventory graph t)
    (org-glance-cache:close-readers graph)
    (let* ((path (org-glance-cache:path graph))
           (copy (concat path ".replacement")))
      (copy-file path copy)
      (org-glance-test:with-sqlite (db copy)
        (sqlite-execute db "PRAGMA foreign_keys=ON")
        (sqlite-execute db "DELETE FROM source WHERE path IN (SELECT path FROM headline WHERE org_id='glance')")
        (sqlite-execute db "DELETE FROM headline_family WHERE logical_id='glance'"))
      (rename-file copy path t))
    (should (org-glance-cache--projection-coherent-p graph))
    (should (org-glance-cache:headline graph "known"))
    (should-not (org-glance-cache:headline graph "glance"))
    (should (eq 'inventory (org-glance-cache-status (org-glance-graph:directory graph))))
    (org-glance-cache--reconcile-now graph)
    (should (org-glance-cache:headline graph "glance"))
    (should (eq 'current (org-glance-cache-status (org-glance-graph:directory graph))))))

(ert-deftest org-glance-test:conflict-branches-have-distinct-openable-addresses ()
  "Address equal-title branches from old caches and resolve through a preview."
  (org-glance-test:with-graph graph
    (let ((id "stuff-26077-53949-372061-0-d41d8cd98f00b204e9800998ecf8427e"))
      (org-glance-graph:add graph (org-glance-test:headline id "* glance :stuff:"))
      (let* ((dir (org-glance-graph:headline-data-path graph id))
             (root (car (org-glance-version:current dir id)))
             (left (org-glance-version:write-snapshot
                    dir id (list (org-glance-version:id root)) "glance"
                    (org-glance-test:org-with-id "* glance :stuff:" id "GitLab")))
             (right (org-glance-version:write-snapshot
                     dir id (list (org-glance-version:id root)) "glance"
                     (org-glance-test:org-with-id "* glance :stuff:" id "GitHub")))
             (addresses (sort (mapcar (lambda (version)
                                       (concat id "/" (org-glance-version:id version)))
                                     (list left right)) #'string<)))
        (org-glance-cache:reconcile-inventory graph)
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (should (equal addresses
                         (mapcar #'car (sqlite-select
                                        db "SELECT json_extract(record_payload,'$.id') FROM headline_projection WHERE logical_id=? ORDER BY event_id"
                                        (vector id)))))
          (sqlite-execute db "UPDATE headline_projection SET record_payload=json_set(record_payload,'$.id',logical_id) WHERE logical_id=?"
                          (vector id)))
        (dolist (filter '(nil (:tags ("stuff"))))
          (should (equal addresses
                         (sort (mapcar #'org-glance-headline-metadata:id
                                       (org-glance-cache:headlines-for-filter graph filter))
                               #'string<))))
        (should-not (org-glance-cache:headline graph id))
        (should (equal addresses
                       (sort (mapcar #'org-glance-headline-metadata:id
                                     (plist-get (org-glance-cache:authority graph) :headlines))
                             #'string<)))
        (let ((candidates (org-glance-material:candidates graph)))
          (should (= 2 (length candidates)))
          (should (= 2 (length (delete-dups (mapcar #'car candidates))))))
        (dolist (address addresses)
          (should (equal address (org-glance-headline-metadata:id
                                  (org-glance-cache:headline graph address))))
          (should (equal id (org-glance-cache:logical-id graph address)))
          (let ((version (substring address (1+ (length id)))))
            (should (equal (f-read-text (org-glance-version:data-file dir version) 'utf-8)
                           (org-glance-graph:get-content graph address))))
          (should (equal "glance" (org-glance-headline:title
                                   (org-glance-graph:headline graph address))))
          (org-glance-test:offering (offered org-glance-material--preview-version-label)
            (org-glance-test:with-open preview
                (org-glance-material:open graph address :resolve t)
              (with-current-buffer preview
                (should buffer-read-only)
                (should (string-search "C-c C-c" header-line-format))))))
        (org-glance-test:offering
            (offered (if (stringp (car offered))
                         org-glance-material--preview-version-label
                       (caar (last offered))))
          (org-glance-test:with-open preview
              (org-glance-material:open graph id :resolve t)
            (with-current-buffer preview (should buffer-read-only))))
        (should (= 3 (length (org-glance-version:inventory dir))))
        (org-glance-test:offering (offered org-glance-material--use-version-label)
          (org-glance-test:with-material
              (buffer graph (concat id "/" (org-glance-version:id right)) :resolve t)
            (should (string-search "GitHub" (buffer-string)))
            (should-not (buffer-modified-p))))
        (should (equal (f-read-bytes (f-join (org-glance-version:directory right) "data.org"))
                       (f-read-bytes (plist-get (org-glance-cache:material-state graph id) :path))))
        (let ((current (car (org-glance-version:current dir id))))
          (should (equal (sort (mapcar #'org-glance-version:id (list left right)) #'string<)
                         (org-glance-version:parents current))))
        (should (= 1 (length (org-glance-cache:headlines graph))))
        (dolist (address addresses)
          (should (equal id (org-glance-cache:logical-id graph address)))
          (org-glance-test:with-open preview (org-glance-material:open graph address)
            (with-current-buffer preview (should buffer-read-only))))
        (org-glance-test:with-open buffer (org-glance-material:open graph id)
          (with-current-buffer buffer (should-not buffer-read-only)))))))

(ert-deftest org-glance-test:conflict-resolution-preserves-drafts-and-frontiers ()
  "Cancel and edit preserve branches; a concurrent branch refuses resolution."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
           (left (org-glance-version:write-snapshot
                  dir "a" (list root) "glance"
                  (org-glance-test:org-with-id "* Left" "a")))
           (right (org-glance-version:write-snapshot
                   dir "a" (list root) "glance"
                   (org-glance-test:org-with-id "* Right" "a")))
           (address (concat "a/" (org-glance-version:id right))))
      (org-glance-cache:reconcile-inventory graph)
      (org-glance-test:offering (offered org-glance-material--cancel-label)
        (should-error (org-glance-material:open graph address :resolve t)
                      :type 'user-error))
      (should (= 3 (length (org-glance-version:inventory dir))))
      (org-glance-test:offering (offered org-glance-material--edit-version-label)
        (org-glance-test:with-material (buffer graph address :resolve t)
          (should (buffer-modified-p))
          (should (= 3 (length (org-glance-version:inventory dir))))
          (goto-char (point-max))
          (insert "\nDraft\n")
          (let ((draft (buffer-string)))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (&rest _) org-glance-material--use-version-label))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
              (should-error (org-glance-material:resolve-conflict
                             graph "a" :version (org-glance-version:id left))
                            :type 'user-error))
            (should (equal draft (buffer-string))))
          (org-glance-material:save)))
      (should (= 1 (length (org-glance-version:current dir "a")))))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
           (left (org-glance-version:write-snapshot
                  dir "a" (list root) "glance"
                  (org-glance-test:org-with-id "* Again" "a"))))
      (org-glance-version:write-snapshot
       dir "a" (list root) "glance" (org-glance-test:org-with-id "* Other" "a"))
      (org-glance-cache:reconcile-inventory graph)
      (unwind-protect
          (cl-letf (((symbol-function 'completing-read)
                     (lambda (&rest _)
                       (org-glance-version:write-snapshot
                        dir "a" (list root) "glance"
                        (org-glance-test:org-with-id "* Arrived during prompt" "a"))
                       org-glance-material--use-version-label)))
            (should-error (org-glance-material:resolve-conflict
                           graph "a" :version (org-glance-version:id left))
                          :type 'user-error)
            (should (= 3 (length (org-glance-version:current dir "a")))))
        (when-let* ((buffer (org-glance-material:buffer graph "a")))
          (org-glance--discard-buffer buffer))))))

(ert-deftest org-glance-test:conflict-resolution-stays-out-of-programmatic-reads ()
  "Programmatic material callers refuse a conflict instead of prompting."
  (org-glance-test:with-todo-done
    (org-glance-test:with-graph graph
      (org-glance-graph:add graph
        (org-glance-test:headline "a" "* Root")
        (org-glance-test:headline "clean" "* TODO Clean"))
      (let* ((dir (org-glance-graph:headline-data-path graph "a"))
             (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
             (left (org-glance-version:write-snapshot
                    dir "a" (list root) "glance"
                    (org-glance-test:org-with-id "* Left" "a")))
             (prompts 0))
        (org-glance-version:write-snapshot
         dir "a" (list root) "glance" (org-glance-test:org-with-id "* Right" "a"))
        (org-glance-cache:reconcile-inventory graph)
        (should (org-glance-material--conflicted-p
                 (org-glance-cache:material-state graph "a")))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (prompt &rest _)
                     (cl-incf prompts)
                     (error "Prompted for %s" prompt))))
          (should-error (org-glance-material:open graph "a") :type 'user-error)
          (should-error (org-glance-material:retag graph "a" "late") :type 'user-error)
          (should-error (org-glance-material:change-todo-live graph "a" nil #'ignore)
                        :type 'user-error)
          (org-glance-test:with-open preview
              (org-glance-material:open graph (concat "a/" (org-glance-version:id left)))
            (with-current-buffer preview (should buffer-read-only)))
          (let ((result 'unset))
            (org-glance-material:set-todo-bulk
             graph '("clean" "a") "DONE" (lambda (c s) (setq result (list c s))))
            (should (equal '("clean") (car result)))
            (should (equal (list (cons "a" org-glance-material--not-live-reason))
                           (cadr result))))
          (should (= 0 prompts)))
        (should (= 3 (length (org-glance-version:inventory dir))))
        (should (equal "DONE" (org-glance-test:field graph "clean" state)))))))

(ert-deftest org-glance-test:conflict-resolution-retries-the-published-event ()
  "Retain the exact resolution receipt after a publication completion failure."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
           (selected (org-glance-version:write-snapshot
                      dir "a" (list root) "glance"
                      (org-glance-test:org-with-id "* Selected" "a"))))
      (org-glance-version:write-snapshot
       dir "a" (list root) "glance" (org-glance-test:org-with-id "* Other" "a"))
      (org-glance-cache:reconcile-inventory graph)
      (unwind-protect
          (progn
            (let ((org-glance-graph--publication-hook
                   (lambda (phase)
                     (when (eq phase 'after-sqlite-commit) (error "Injected failure")))))
              (org-glance-test:offering (offered org-glance-material--use-version-label)
                (should-error (org-glance-material:resolve-conflict
                               graph "a" :version (org-glance-version:id selected)))))
            (with-current-buffer (org-glance-material:buffer graph "a")
              (let ((receipt org-glance-material--pending))
                (should receipt)
                (should (= 4 (length (org-glance-version:inventory dir))))
                (should (eq receipt (org-glance-material:save)))
                (should-not (buffer-modified-p))
                (should (= 4 (length (org-glance-version:inventory dir)))))))
        (when-let* ((buffer (org-glance-material:buffer graph "a")))
          (org-glance--discard-buffer buffer))))))

(ert-deftest org-glance-test:external-conflict-resolution-refreshes-visible-projections ()
  "Publish a Glance resolution without WAL hints and refresh registered views."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* Root :stuff:")
      (org-glance-test:headline "draft" "* Draft"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (org-glance-version:id (car (org-glance-version:current dir "a")))))
      (dolist (title '("Left" "Right"))
        (org-glance-version:write-snapshot
         dir "a" (list root) "glance"
         (org-glance-test:org-with-id (concat "* " title " :stuff:") "a")))
      (org-glance-cache:reconcile-inventory graph)
      (org-glance-test:with-material (draft graph "draft")
        (goto-char (point-max)) (insert "\nUnsaved\n")
        (let ((text (buffer-string)))
          (org-glance-test:with-overview (overview graph '(:tags ("stuff")))
            (with-current-buffer overview
              (should (= 2 (length (org-glance-test--overview-ids (buffer-string))))))
            (org-glance-test:with-table (graph '(:tags ("stuff")))
              (let ((table (current-buffer)))
                (should (= 2 (length table-view--rows)))
                (let ((wal (f-read-bytes (org-glance-graph:headline-meta-path graph))))
                  (org-glance-version:write-snapshot
                   dir "a" (mapcar #'org-glance-version:id
                                    (org-glance-version:leaves
                                     (org-glance-version:history dir "a")))
                   "glance" (org-glance-test:org-with-id "* Resolved :stuff:" "a"))
                  (let ((org-glance-cache--refresh-synchronously nil))
                    (org-glance-cache:refresh-async graph t)
                    (org-glance-cache--wait-for-refresh graph))
                  (should (equal wal (f-read-bytes (org-glance-graph:headline-meta-path graph)))))
                (with-current-buffer table
                  (should org-glance-view--stale)
                  (org-glance-view--refresh-when-stale)
                  (should-not org-glance-view--stale)
                  (should (= 1 (length table-view--rows))))
                (with-current-buffer overview
                  (should org-glance-view--stale)
                  (org-glance-view--refresh-when-stale)
                  (should-not org-glance-view--stale)
                  (should (equal '("a")
                                 (org-glance-test--overview-ids (buffer-string)))))
                (with-current-buffer draft
                  (org-glance-view--refresh-when-stale)
                  (should (buffer-modified-p))
                  (should (equal text (buffer-string))))))))))))

(ert-deftest org-glance-test:rejected-versions-remain-previewable-during-conflict ()
  "Keep rejected exact versions accessible while other branches conflict."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "a"))
           (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
           (created "2026-11-20T00:00:00Z"))
      (dolist (event '("rejected" "left" "right"))
        (let ((contents (org-glance-test:org-with-id (concat "* " event) "a")))
          (org-glance-test--write-family-event
           dir event
           (list :version 2 :event "snapshot-published" :headline "a" :id event
                 :parents (vector root) :contentSha256 (secure-hash 'sha256 contents)
                 :created created :producer "glance")
           contents)))
      (org-glance-test--write-family-event
       dir "reject" (list :version 2 :event "leaves-rejected" :headline "a" :id "reject"
                          :targets ["rejected"] :observedLeaves ["left" "rejected" "right"]
                          :contentSha256 nil :created created :producer "glance"))
      (org-glance-cache:reconcile-inventory graph)
      (should (org-glance-material--conflicted-p (org-glance-cache:material-state graph "a")))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (ert-fail "Rejected version entered conflict resolution"))))
        (org-glance-test:with-open preview (org-glance-material:open graph "a/rejected")
          (with-current-buffer preview
            (should buffer-read-only)
            (should (string-search "rejected" (buffer-string)))))))))

(ert-deftest org-glance-test:conflict-resolution-revalidates-canonical-eligibility ()
  "Refuse a rejected choice on publish and retry while allowing its survivor."
  (dolist (action (list org-glance-material--use-version-label
                        org-glance-material--edit-version-label))
    (dolist (selected '("left" "right"))
      (org-glance-test:with-graph graph
        (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
        (let* ((dir (org-glance-graph:headline-data-path graph "a"))
               (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
               (created "2026-11-20T00:00:00Z"))
          (dolist (event '("left" "right"))
            (let ((contents (org-glance-test:org-with-id (concat "* " event) "a")))
              (org-glance-test--write-family-event
               dir event
               (list :version 2 :event "snapshot-published" :headline "a" :id event
                     :parents (vector root) :contentSha256 (secure-hash 'sha256 contents)
                     :created created :producer "glance") contents)))
          (org-glance-cache:reconcile-inventory graph)
          (unwind-protect
              (let ((resolve
                     (lambda ()
                       (cl-letf (((symbol-function 'completing-read)
                                  (lambda (&rest _)
                                    (org-glance-test--write-family-event
                                     dir "reject"
                                     (list :version 2 :event "leaves-rejected" :headline "a"
                                           :id "reject" :targets ["left"]
                                           :observedLeaves ["left" "right"] :contentSha256 nil
                                           :created created :producer "glance"))
                                    action)))
                         (org-glance-material:resolve-conflict graph "a" :version selected)))))
                (if (equal selected "left")
                    (progn
                      (if (equal action org-glance-material--use-version-label)
                          (should-error (funcall resolve) :type 'user-error)
                        (funcall resolve))
                      (with-current-buffer (org-glance-material:buffer graph "a")
                        (should (buffer-modified-p))
                        (should-not org-glance-material--pending)
                        (should-error (org-glance-material:save) :type 'user-error)
                        (should-not org-glance-material--pending))
                      (should (= 4 (length (org-glance-version:inventory dir))))
                      (should (equal '("right")
                                     (mapcar #'org-glance-version:id
                                             (org-glance-version:current dir "a")))))
                  (let ((buffer (funcall resolve)))
                    (when (equal action org-glance-material--edit-version-label)
                      (with-current-buffer buffer (org-glance-material:save)))
                    (should (= 5 (length (org-glance-version:inventory dir))))
                    (should (equal '("left" "right")
                                   (org-glance-version:parents
                                    (car (org-glance-version:current dir "a"))))))))
            (when-let* ((buffer (org-glance-material:buffer graph "a")))
              (org-glance--discard-buffer buffer))))))))

(ert-deftest org-glance-test:conflict-choice-rechecks-eligibility-before-editing ()
  "Refuse an old choice if cache reconciliation rejected it during selection."
  (org-glance-test:with-graph graph
			      (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
			      (let* ((dir (org-glance-graph:headline-data-path graph "a"))
				     (root (org-glance-version:id (car (org-glance-version:current dir "a"))))
				     (left (org-glance-version:write-snapshot
					    dir "a" (list root) "glance" (org-glance-test:org-with-id "* Left" "a"))))
				(dolist (title '("Right" "Third"))
				  (org-glance-version:write-snapshot
				   dir "a" (list root) "glance" (org-glance-test:org-with-id (concat "* " title) "a")))
				(org-glance-cache:reconcile-inventory graph)
				(let ((frontier (vconcat (mapcar #'org-glance-version:id
								 (org-glance-version:current dir "a")))))
				  (cl-letf (((symbol-function 'completing-read)
					     (lambda (_prompt candidates &rest _)
					       (if (stringp (car candidates))
						   org-glance-material--edit-version-label
						 (org-glance-test--write-family-event
						  dir "reject"
						  (list :version 2 :event "leaves-rejected" :headline "a" :id "reject"
							:targets (vector (org-glance-version:id left))
							:observedLeaves frontier :contentSha256 nil
							:created "2026-11-20T00:00:00Z" :producer "glance"))
						 (org-glance-cache:reconcile-inventory graph)
						 (car (cl-find-if
						       (lambda (entry)
							 (equal (concat "a/" (org-glance-version:id left))
								(org-glance-headline-metadata:id (cdr entry))))
						       candidates))))))
				    (should-error (org-glance-material:resolve-conflict graph "a") :type 'user-error)))
				(should-not (org-glance-material:buffer graph "a"))
				(should (= 5 (length (org-glance-version:inventory dir)))))))

(ert-deftest org-glance-test:family-census-linear-id-work ()
  "Compare each stored family with bounded key work and remove stale sources."
  (org-glance-test:with-graph graph
    (let* ((ids (cl-loop for i below 18 collect (format "census-%02d" i)))
           (dirty (cl-subseq ids 0 3))
           (orphan (car (last ids)))
           (member-fn (symbol-function 'member))
           (assoc-fn (symbol-function 'assoc))
           probes)
      (dolist (id ids)
        (org-glance-graph:add graph (org-glance-test:headline id "* Census")))
      (let* ((headlines (cl-remove orphan (org-glance-graph--wal-headlines graph)
                                   :key #'org-glance-headline-metadata:id :test #'equal)))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (let* ((path (caar (sqlite-select db "SELECT path FROM headline WHERE org_id=?" (vector orphan)))))
            (dolist (route '(refresh reconcile))
              (dolist (id dirty)
                (sqlite-execute db "UPDATE headline_family SET verified=0 WHERE logical_id=?" (vector id)))
              (let ((associations 0) (memberships 0) folded)
                (cl-flet ((census-id-p (id) (and (stringp id) (string-prefix-p "census-" id))))
                  (cl-letf (((symbol-function 'org-glance-cache--inventory-proof-current-p) #'ignore)
                            ((symbol-function 'org-glance-cache--clean-git-family-delta) #'ignore)
                            ((symbol-function 'org-glance-graph--wal-headlines) (lambda (_) headlines))
                            ((symbol-function 'org-glance-cache--project-family)
                             (lambda (_db _graph id &rest _) (push id folded)))
                            ((symbol-function 'assoc)
                             (lambda (id rows &rest args)
                               (let ((match (apply assoc-fn id rows args)))
                                 (when (and (census-id-p id) (consp (car-safe rows))
                                            (census-id-p (caar rows)))
                                   (cl-incf associations (if match (1+ (cl-position match rows :test #'eq))
                                                           (length rows))))
                                 match)))
                            ((symbol-function 'member)
                             (lambda (id values)
                               (let ((tail (funcall member-fn id values)))
                                 (when (and (census-id-p id) (census-id-p (car-safe values)))
                                   (cl-incf memberships (if tail (1+ (- (length values) (length tail)))
                                                          (length values))))
                                 tail))))
                    (if (eq route 'refresh) (org-glance-cache--refresh-in-stage graph)
                      (org-glance-cache--reconcile-in-stage graph))))
                (should (equal (sort folded #'string<) dirty))
                (should path)
                (should-not (sqlite-select db "SELECT path FROM source WHERE path=?" (vector path)))
                (push (list route associations memberships) probes))))))
      (ert-info ((format "Observed census work %S" probes))
        (dolist (row (nreverse probes))
          (should (cl-every (lambda (work) (<= work (* 2 (length ids)))) (cdr row))))))))

(ert-deftest org-glance-test:family-compatibility-linear-id-work ()
  "Apply each current or deleted row in order before projecting its edges."
  (let* ((ids (cl-loop for i below 25 collect (format "family-%d" i)))
         (deleted (nth 4 ids))
         (id-fn (symbol-function 'org-glance-headline-metadata:id))
         (keys 0) writes edges)
    (cl-letf (((symbol-function 'org-glance-cache--family-metadata)
               (lambda (_db id &rest args)
                 (should (equal '(nil) args))
                 (unless (equal deleted id) (make-org-glance-headline-metadata :id id))))
              ((symbol-function 'org-glance-headline-metadata:id)
               (lambda (meta) (cl-incf keys) (funcall id-fn meta)))
              ((symbol-function 'org-glance-cache--project)
               (lambda (_db _graph meta &rest args)
                 (should (equal '(:overrides nil) args))
                 (push (funcall id-fn meta) writes)))
              ((symbol-function 'org-glance-cache--delete)
               (lambda (_db id) (push id writes)))
              ((symbol-function 'org-glance-cache--family-inbound-headlines)
               (lambda (_db changed)
                 (should (equal ids changed))
                 (mapcar (lambda (id)
                           (make-org-glance-headline-metadata :id (car ids) :title id))
                         changed)))
              ((symbol-function 'org-glance-cache--project-edges)
               (lambda (_db meta)
                 (should (= (length writes) (length ids)))
                 (push (cons (funcall id-fn meta) (org-glance-headline-metadata:title meta)) edges))))
      (org-glance-cache--project-family-compatibility-changes nil nil (append ids (list (car ids)))))
    (should (equal (nreverse writes) ids))
    (should (equal (nreverse edges)
                   (append (mapcar #'list (cdr (remove deleted ids)))
                           (list (cons (car ids) (car (last ids)))))))
    (should (<= keys (* 3 (length ids))))))

(defun org-glance-test--classification-phases (graph check)
  "Call CHECK before and after a settings change on GRAPH's same snapshots."
  (let* ((old-config "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\",\"DROP\",\"COMMENT\",\"LOCAL\"]}],\"tags\":{\"book\":{\"todoCycles\":[{\"inactive\":[\"READ\"]}]}}}")
         (new-config "{\"format\":1,\"todoCycles\":[{\"inactive\":[\"PLAN\"]}],\"workflowGraphTags\":{\"gate\":\"review\"},\"tags\":{\"book\":{\"todoCycles\":[{\"active\":[\"READ\"]}]}}}")
         (sources '(("z-first" . "* PLAN Zulu :book:")
                    ("a-second" . "* PLAN Alpha :book:")
                    ("tag-cycle" . "* READ Book :book:")
                    ("loses-state" . "* DROP COMMENT [[https://example.test/][Title link]] :misc:")
                    ("comment-state" . "* COMMENT Note :misc:")
                    ("priority" . "* PLAN [#A] Priority :misc:")
                    ("role" . "* WAITING Gate :gate:\n:PROPERTIES:\n:ORG_GLANCE_TITLE: Alias\n:END:")
                    ("local" . "#+SEQ_TODO: HOLD(h) | LOCAL(l)\r\n* LOCAL Note :local:\r\n:PROPERTIES:\r\n:ORG_GLANCE_TITLE: Override\r\n:END:")
                    ("lone-cr" . "* TODO Left\rRight :inbox:")))
         (org-glance-cache-classify-on-read nil)
         receipts)
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph old-config))
    (dolist (entry sources)
      (let* ((id (car entry))
             (source (concat (cdr entry) "\n"))
             (version (org-glance-version:write-snapshot
                       (org-glance-graph:headline-data-path graph id) id nil "test" source 10))
             (path (f-join (org-glance-version:directory version) "data.org")))
        (push (cons path (org-glance-cache--file-digest path)) receipts)))
    (let ((org-glance-cache-classify-on-read t))
      (org-glance-cache:reconcile-inventory graph t))
    (let ((expected (funcall check graph nil))
          (key (org-glance-config:cache-key graph)))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                 (lambda (_graph &optional _) (ert-fail "covered read requested refresh"))))
        (let ((org-glance-cache-classify-on-read t))
          (should (equal expected (funcall check graph nil)))))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph new-config))
      (should-not (equal key (org-glance-config:cache-key graph)))
      (let ((classified
             (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                        (lambda (_graph &optional _) (ert-fail "covered read requested refresh"))))
               (let ((org-glance-cache-classify-on-read t))
                 (funcall check graph t)))))
        (should-not (org-glance-cache--configuration-current-p graph))
        (org-glance-cache:reconcile-inventory graph t)
        (should (org-glance-cache--configuration-current-p graph))
        (should (equal classified (funcall check graph t)))))
    (dolist (receipt receipts)
      (should (equal (cdr receipt) (org-glance-cache--file-digest (car receipt)))))))

(ert-deftest org-glance-test:read-classification-points ()
  (org-glance-test:with-graph graph
    (org-glance-test--classification-phases
     graph
     (lambda (graph changed)
       (let* ((ids '("z-first" "a-second" "tag-cycle" "loses-state" "comment-state" "role" "local" "priority" "lone-cr"))
              (rows (mapcar (apply-partially #'org-glance-graph:live-meta graph) ids))
              (drop (nth 3 rows))
              (comment (nth 4 rows))
              (local (nth 6 rows)))
         (should (equal (if changed '("PLAN" "PLAN" "READ" "" "" "" "LOCAL" "PLAN" "TODO")
                          '("PLAN" "PLAN" "READ" "DROP" "COMMENT" "WAITING" "LOCAL" "PLAN" "TODO"))
                        (mapcar #'org-glance-headline-metadata:state rows)))
         (should (equal ?A (org-glance-headline-metadata:priority (nth 7 rows))))
         (should (eq (not changed) (org-glance-headline-metadata:commented? drop)))
         (should (eq changed (org-glance-headline-metadata:commented? comment)))
         (should (equal (if changed "DROP COMMENT [[https://example.test/][Title link]]"
                          "[[https://example.test/][Title link]]")
                        (org-glance-headline-metadata:title drop)))
         (should (equal "Alias" (org-glance-headline-metadata:title (nth 5 rows))))
         (should (equal "Override" (org-glance-headline-metadata:title local)))
         (should (equal "Left\rRight" (org-glance-headline-metadata:title (nth 8 rows))))
         (should-not (org-glance-graph:live-meta graph "missing"))
         (should (equal (if changed '("LOCAL" "PLAN" "READ" "TODO")
                          '("COMMENT" "DROP" "LOCAL" "PLAN" "READ" "TODO" "WAITING"))
                        (org-glance-graph:states graph)))
         (let* ((history (org-glance-version:history
                          (org-glance-graph:headline-data-path graph "local") "local"))
                (exact (concat "local/" (org-glance-version:id (car history)))))
           (should (equal local (org-glance-cache:headline graph exact)))
           (should (equal local (org-glance-cache:metadata graph "local"))))
         rows)))))

(ert-deftest org-glance-test:exact-current-row-requires-matching-identity ()
  "Refuse a displaced current payload when reading its exact version."
  (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
    (org-glance-test:with-graph graph
      (org-glance-test:publish-config graph "{\"format\":1}")
      (let* ((dir (org-glance-graph:headline-data-path graph "a"))
             (version (org-glance-version:write-snapshot dir "a" nil "test" "* TODO Alpha\n" 10))
             (address (concat "a/" (org-glance-version:id version))))
        (org-glance-cache:reconcile-inventory graph t)
        (cl-flet ((read-both ()
                    (cl-loop for org-glance-cache-classify-on-read in '(nil t)
                             collect (org-glance-cache:headline graph address))))
          (should (equal '("a" "a") (mapcar #'org-glance-headline-metadata:id (read-both))))
          (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
            (sqlite-execute db "UPDATE headline_projection SET record_payload=json_set(record_payload,'$.id','b') WHERE logical_id='a' AND role='current'"))
          (should (equal '(nil nil) (read-both))))))))

(ert-deftest org-glance-test:read-classification-filtered-pickers ()
  (org-glance-test:with-graph graph
    (org-glance-test--classification-phases
     graph
     (lambda (graph changed)
       (let* ((done (if changed '("DONE" "PLAN") '("DONE")))
              (filters (list '(:state "PLAN") (list :done t :done-keywords done)
                             '(:tags ("book")) '(:state "DROP" :tags ("misc"))
                             '(:tags ("nonexistent"))))
              (plan-ids '("a-second" "priority" "z-first"))
              (expected (list plan-ids (and changed plan-ids)
                              '("a-second" "tag-cycle" "z-first")
                              (unless changed '("loses-state")) nil))
              (settings (org-glance-config:current graph))
              (local-done (car (org-glance-overview--json-rows graph '(:done t :tags ("local")) settings)))
              (tag-done (car (org-glance-overview--json-rows graph '(:done t :tags ("book")) settings)))
              (pickers
               (mapcar (lambda (filter)
                         (org-glance-material:candidates graph (org-glance-filter:predicate filter)))
                       filters))
              (rows (mapcar (apply-partially #'org-glance-cache:headlines-for-filter graph) filters)))
         (should (equal (and changed '("local"))
                        (mapcar #'org-glance-headline-metadata:id local-done)))
         (should (equal (if changed '("a-second" "z-first") '("tag-cycle"))
                        (mapcar #'org-glance-headline-metadata:id tag-done)))
         (should (equal expected
                        (mapcar (lambda (candidates)
                                  (mapcar (lambda (entry) (org-glance-headline-metadata:id (cdr entry)))
                                          candidates))
                                pickers)))
         (should (equal expected
                        (mapcar (lambda (metadata) (mapcar #'org-glance-headline-metadata:id metadata))
                                rows)))
         (list pickers rows local-done tag-done))))))

(ert-deftest org-glance-test:read-classification-verified-empty ()
  (org-glance-test:with-graph graph
    (org-glance-cache:rebuild graph)
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph
       "{\"format\":1,\"todoCycles\":[{\"active\":[\"NEW\"]}]}"))
    (should-not (org-glance-cache--configuration-current-p graph))
    (let ((org-glance-cache-classify-on-read t))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                 (lambda (&rest _) (ert-fail "verified empty read queued a worker")))
                ((symbol-function 'org-glance-cache--wait-for-refresh)
                 (lambda (&rest _) (ert-fail "verified empty read waited for a worker"))))
        (dolist (cold '(t nil))
          (when cold
            (org-glance-cache:close-readers graph)
            (remhash graph org-glance-cache--inventory-directory-proofs))
          (should-not (org-glance-cache:headlines graph))
          (should (gethash graph org-glance-cache--inventory-directory-proofs))
          (should-not (org-glance-cache:headlines-for-filter graph '(:tags ("missing")))))))))

(defun org-glance-test--classification-radio-transition (recognized)
  (org-glance-test:with-graph graph
    (let* ((active "{\"format\":1,\"todoCycles\":[{\"active\":[\"WORD\"]}]}")
           (plain "{\"format\":1}")
           (source "* WORD Title\n<<<WORD>>>\n")
           (read (lambda ()
                   (list (org-glance-graph:live-meta graph "a")
                         (org-glance-cache:headlines-for-filter graph '(:linked t)))))
           (requests 0))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph (if recognized plain active)))
      (let* ((version (org-glance-version:write-snapshot
                       (org-glance-graph:headline-data-path graph "a") "a" nil "test" source 10))
             (path (f-join (org-glance-version:directory version) "data.org"))
             (digest (org-glance-cache--file-digest path)))
        (let ((org-glance-cache-classify-on-read t))
          (org-glance-cache:reconcile-inventory graph t))
        (let ((previous (funcall read)))
          (should (equal (and recognized '("WORD"))
                         (org-glance-headline-metadata:links (car previous))))
          (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
            (org-glance-test:publish-config graph (if recognized active plain)))
          (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                     (lambda (&rest _) (cl-incf requests))))
            (let ((org-glance-cache-classify-on-read t))
              (dotimes (_ 2)
                (should (equal previous (funcall read)))))
            (should (= 4 requests))))
        (org-glance-cache:reconcile-inventory graph t)
        (let ((current (funcall read)))
          (should (equal (if recognized "WORD" "")
                         (org-glance-headline-metadata:state (car current))))
          (should (equal (unless recognized '("WORD"))
                         (org-glance-headline-metadata:links (car current))))
          (should (eq (not recognized) (org-glance-headline-metadata:linked? (car current))))
          (should (equal (unless recognized '("a"))
                         (mapcar #'org-glance-headline-metadata:id (cadr current))))
          (let ((org-glance-cache-classify-on-read t))
            (should (equal current (funcall read)))))
        (should (equal digest (org-glance-cache--file-digest path)))))))

(ert-deftest org-glance-test:read-classification-radio-gains-keyword ()
  (org-glance-test--classification-radio-transition t))

(ert-deftest org-glance-test:read-classification-radio-loses-keyword ()
  (org-glance-test--classification-radio-transition nil))

(cl-defun org-glance-test--publish-state-branches (dir id &key rejected mismatch)
  (let* ((root (car (org-glance-version:current dir id)))
         (parents (vector (org-glance-version:id root)))
         (created "2026-10-10T00:00:00Z"))
    (dolist (branch '(("left" . "* TODO Rejected\n") ("right" . "* DONE Current\n")))
      (org-glance-test--write-family-event
       dir (car branch)
       (list :version 2 :event "snapshot-published" :headline id
             :id (car branch) :parents parents
             :contentSha256 (secure-hash 'sha256
                                         (if (and mismatch (equal (car branch) "right"))
                                             "original bytes"
                                           (cdr branch)))
             :created created :producer "glance")
       (cdr branch)))
    (when rejected
      (org-glance-test--write-family-event
       dir "reject-left"
       (list :version 2 :event "leaves-rejected" :headline id
             :id "reject-left" :targets ["left"] :observedLeaves ["left" "right"]
             :contentSha256 nil :created created :producer "glance")))))

(defun org-glance-test--classification-state-choices (with-wal)
  (org-glance-test:with-graph graph
    (let ((dir (org-glance-graph:headline-data-path graph "item"))
          (source "* OLD Title\n:PROPERTIES:\n:ORG_GLANCE_ID: item\n:END:\n"))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph
         "{\"format\":1,\"todoCycles\":[{\"active\":[\"OLD\"]}]}"))
      (if with-wal
          (org-glance-graph:add graph (org-glance-graph--parse-blob graph source))
        (org-glance-version:write-snapshot dir "item" nil "test" source 10))
      (let ((org-glance-cache-classify-on-read t))
        (org-glance-cache:reconcile-inventory graph t))
      (should (equal '("OLD") (org-glance-graph:states graph)))
      (let ((org-glance-cache-classify-on-read t))
        (should (equal '("OLD") (org-glance-graph:states graph))))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph "{\"format\":1}"))
      (let ((org-glance-cache-classify-on-read t))
        (should-not (org-glance-graph:states graph)))
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal "" (org-glance-headline-metadata:state
                         (org-glance-graph:live-meta graph "item"))))
      (should-not (org-glance-graph:states graph))
      (org-glance-test--publish-state-branches dir "item" :rejected t)
      (org-glance-cache:reconcile-inventory graph t)
      (let ((org-glance-cache-classify-on-read t))
        (should (equal "TODO" (org-glance-headline-metadata:state
                               (org-glance-cache:headline graph "item/left"))))
        (should (equal "DONE" (org-glance-headline-metadata:state
                               (org-glance-graph:live-meta graph "item"))))
        (should (equal '("DONE") (org-glance-graph:states graph)))))))

(ert-deftest org-glance-test:read-classification-state-choices-after-graph-add ()
  (org-glance-test--classification-state-choices t))

(ert-deftest org-glance-test:read-classification-state-choices-after-direct-event ()
  (org-glance-test--classification-state-choices nil))

(ert-deftest org-glance-test:read-classification-state-choices-first-family ()
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (org-glance-cache:rebuild graph)
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "a") "a" nil "test" "* TODO Alpha\n" 10)
      (let ((org-glance-cache-classify-on-read t))
        (should (equal '("TODO") (org-glance-graph:states graph)))))))

(defun org-glance-test--classification-emptied-state-choices (direct cascades)
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (if direct
          (org-glance-version:write-snapshot
           (org-glance-graph:headline-data-path graph "a") "a" nil "test" "* TODO Alpha\n" 10)
        (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Alpha")))
      (org-glance-cache:reconcile-inventory graph t)
      (let ((org-glance-cache-classify-on-read t))
        (should (equal '("TODO") (org-glance-graph:states graph)))
        (org-glance-cache:close-readers graph)
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (sqlite-execute db (if cascades "PRAGMA foreign_keys=ON" "PRAGMA foreign_keys=OFF"))
          (dolist (table '("org_headline" "headline" "headline_projection" "headline_family"))
            (sqlite-execute db (concat "DELETE FROM " table))))
        (if cascades
            (should (equal '("TODO") (org-glance-graph:states graph)))
          (let ((failure (should-error (org-glance-graph:states graph) :type 'user-error)))
            (should (string-prefix-p org-glance-cache--repair-failed-prefix
                                     (error-message-string failure)))))))))

(ert-deftest org-glance-test:read-classification-state-choices-emptied-ordinary ()
  (org-glance-test--classification-emptied-state-choices nil t))

(ert-deftest org-glance-test:read-classification-state-choices-emptied-direct ()
  (org-glance-test--classification-emptied-state-choices t t))

(ert-deftest org-glance-test:read-classification-state-choices-repair-failure ()
  (org-glance-test--classification-emptied-state-choices t nil))

(cl-defun org-glance-test--classification-damaged-state-choices
    (damage &key with-wal rejected recovery)
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (let ((dir (org-glance-graph:headline-data-path graph "a"))
            (choices (if (or rejected recovery) '("DONE") '("TODO"))))
        (if with-wal
            (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Alpha"))
          (org-glance-version:write-snapshot dir "a" nil "test" "* TODO Alpha\n" 10))
        (when (or rejected recovery)
          (org-glance-test--publish-state-branches dir "a" :rejected rejected :mismatch recovery))
        (org-glance-cache:reconcile-inventory graph t)
        (let ((org-glance-cache-classify-on-read t))
          (should (equal choices (org-glance-graph:states graph)))
          (org-glance-cache:close-readers graph)
          (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
            (sqlite-execute db "PRAGMA foreign_keys=ON")
            (when recovery
              (should (equal (if rejected '(("damaged" "right" 1)) '(("conflict" nil 1)))
                             (sqlite-select db "SELECT state,current_version_id,verified FROM headline_family")))
              (should (equal (list (list "left" (if rejected "rejected" "conflict"))
                                   '("right" "recovery"))
                             (sqlite-select db "SELECT event_id,role FROM headline_projection ORDER BY event_id"))))
            (when (memq damage '(wrong-id empty-object))
              (sqlite-execute db "UPDATE org_headline SET record='{}'"))
            (sqlite-execute
             db
             (pcase damage
               ('wrong-id "UPDATE headline_projection SET record_payload=json_set(record_payload,'$.id','b','$.state','DONE') WHERE role=?")
               ('empty-object "UPDATE headline_projection SET record_payload='{}' WHERE role=?")
               ('missing "DELETE FROM headline_projection WHERE role=?")
               ('malformed "UPDATE headline_projection SET record_payload='{' WHERE role=?"))
             (vector (if recovery "recovery" "current")))
            (should-not (sqlite-select db "PRAGMA foreign_key_check")))
          (should (equal choices (org-glance-graph:states graph)))
          (should (equal choices (org-glance-graph:states graph)))
          (when (or rejected recovery)
            (should (equal "TODO" (org-glance-headline-metadata:state
                                   (org-glance-cache:headline graph "a/left"))))))))))

(ert-deftest org-glance-test:read-classification-state-choices-wrong-id ()
  (org-glance-test--classification-damaged-state-choices 'wrong-id))

(ert-deftest org-glance-test:read-classification-state-choices-empty-object ()
  (org-glance-test--classification-damaged-state-choices 'empty-object :with-wal t))

(ert-deftest org-glance-test:read-classification-state-choices-malformed-sole-direct ()
  (org-glance-test--classification-damaged-state-choices 'malformed))

(ert-deftest org-glance-test:read-classification-state-choices-malformed-sole-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'malformed :with-wal t))

(ert-deftest org-glance-test:read-classification-state-choices-missing-with-rejected-direct ()
  (org-glance-test--classification-damaged-state-choices 'missing :rejected t))

(ert-deftest org-glance-test:read-classification-state-choices-missing-with-rejected-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'missing :with-wal t :rejected t))

(ert-deftest org-glance-test:read-classification-state-choices-malformed-with-rejected-direct ()
  (org-glance-test--classification-damaged-state-choices 'malformed :rejected t))

(ert-deftest org-glance-test:read-classification-state-choices-malformed-with-rejected-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'malformed :with-wal t :rejected t))

(ert-deftest org-glance-test:read-classification-state-choices-damaged-recovery-missing-direct ()
  (org-glance-test--classification-damaged-state-choices 'missing :rejected t :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-damaged-recovery-missing-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'missing :with-wal t :rejected t :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-damaged-recovery-malformed-direct ()
  (org-glance-test--classification-damaged-state-choices 'malformed :rejected t :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-damaged-recovery-malformed-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'malformed :with-wal t :rejected t :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-conflict-recovery-missing-direct ()
  (org-glance-test--classification-damaged-state-choices 'missing :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-conflict-recovery-missing-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'missing :with-wal t :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-conflict-recovery-malformed-direct ()
  (org-glance-test--classification-damaged-state-choices 'malformed :recovery t))

(ert-deftest org-glance-test:read-classification-state-choices-conflict-recovery-malformed-ordinary ()
  (org-glance-test--classification-damaged-state-choices 'malformed :with-wal t :recovery t))

(defun org-glance-test--classification-exact-only-state-choices (with-wal valid)
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (let ((dir (org-glance-graph:headline-data-path graph "a")))
        (if with-wal
            (org-glance-graph:add graph (org-glance-test:headline "a" "* Root"))
          (org-glance-version:write-snapshot dir "a" nil "test" "* Root\n" 10))
        (let ((parents (vector (org-glance-version:id (car (org-glance-version:current dir "a"))))))
          (dolist (branch '(("left" . "* TODO Left\n") ("right" . "* DONE Right\n")))
            (org-glance-test--write-family-event
             dir (car branch)
             (list :version 2 :event "snapshot-published" :headline "a"
                   :id (car branch) :parents parents
                   :contentSha256 (secure-hash 'sha256
                                               (if valid (cdr branch) "original unavailable"))
                   :created "2026-10-10T00:00:00Z" :producer "glance")
             (cdr branch))))
        (org-glance-cache:reconcile-inventory graph t)
        (let ((org-glance-cache-classify-on-read t))
          (should (equal "TODO" (org-glance-headline-metadata:state
                                 (org-glance-cache:headline graph "a/left"))))
          (should (equal "DONE" (org-glance-headline-metadata:state
                                 (org-glance-cache:headline graph "a/right"))))
          (should-not (org-glance-graph:live-meta graph "a"))
          (cl-letf (((symbol-function 'org-glance-cache--wait-for-refresh)
                     (lambda (&rest _) (ert-fail "exact-only choices initiated index repair"))))
            (org-glance-cache:close-readers graph)
            (remhash graph org-glance-cache--inventory-directory-proofs)
            (dotimes (_ 2)
              (should-not (org-glance-graph:states graph)))))))))

(ert-deftest org-glance-test:read-classification-state-choices-ambiguous-direct ()
  (org-glance-test--classification-exact-only-state-choices nil nil))

(ert-deftest org-glance-test:read-classification-state-choices-ambiguous-ordinary ()
  (org-glance-test--classification-exact-only-state-choices t nil))

(ert-deftest org-glance-test:read-classification-state-choices-conflict-only ()
  (org-glance-test--classification-exact-only-state-choices nil t))

(ert-deftest org-glance-test:read-classification-pre-receipt-cache ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "older" "* OLD Source"))
    (org-glance-cache--with-db
     graph (lambda (db)
             (sqlite-execute db "UPDATE org_headline SET record=json_remove(record,'$._orgHeading')")
             (sqlite-execute db "UPDATE headline_projection SET record_payload=json_remove(record_payload,'$._orgHeading')")))
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph
       "{\"format\":1,\"todoCycles\":[{\"active\":[\"OLD\"]}]}"))
    (let ((org-glance-cache-classify-on-read t)
          (requests 0))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                 (lambda (_graph &optional _) (cl-incf requests))))
        (dotimes (_ 2)
          (let ((rows (org-glance-cache:headlines graph)))
            (should (equal '("") (mapcar #'org-glance-headline-metadata:state rows)))))
        (should (= 2 requests)))
      (org-glance-cache:rebuild graph)
      (should (equal "OLD" (org-glance-headline-metadata:state
                            (org-glance-graph:live-meta graph "older")))))))

(defun org-glance-test--check-heading-receipts (graph enabled count)
  "Check GRAPH has COUNT rows with heading receipts present when ENABLED."
  (org-glance-cache--read-db
   graph
   (lambda (db)
     (should
      (equal (make-list count (list (and enabled "array")))
             (sqlite-select db "SELECT json_type(record,'$._orgHeading') FROM org_headline UNION ALL SELECT json_type(record_payload,'$._orgHeading') FROM headline_projection"))))))

(ert-deftest org-glance-test:read-classification-receipts-opt-in ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "item" "* TODO Title"))
    (dolist (enabled '(nil t nil))
      (let ((org-glance-cache-classify-on-read enabled))
        (org-glance-cache:reconcile-inventory graph t))
      (org-glance-test--check-heading-receipts graph enabled 2))))

(defun org-glance-test--classification-worker (command enabled)
  "Check heading receipts with ENABLED in the isolated cache worker launched by COMMAND."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read (not enabled))
          (dir (org-glance-graph:directory graph)))
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "item") "item" nil "test"
       (org-glance-test:org-with-id "* TODO Worker" "item") 0)
      (let ((process (let ((org-glance-cache-classify-on-read enabled))
                       (if command
                           (funcall command dir)
                         (org-glance-cache:refresh-async graph t)
                         (gethash graph org-glance-cache--refresh-processes)))))
        (when (eq command #'org-glance-reindex)
          (let ((sentinel (process-sentinel process)))
            (set-process-sentinel
             process (lambda (worker event)
                       (org-glance-cache--inventory-tick)
                       (funcall sentinel worker event)))))
        (with-timeout (30 (ert-fail "Cache worker timed out"))
          (while (process-live-p process)
            (accept-process-output process 0.1)))
        (when (eq command #'org-glance-reindex)
          (org-glance-cache--wait-for-refresh graph)
          (let ((jobs (org-glance-job:recent dir)))
            (should (equal '(index-finished manual) (mapcar #'org-glance-job-trigger jobs)))
            (should (eq 'reindex (org-glance-job-kind (cadr jobs))))))
        (unless (zerop (process-exit-status process))
          (ert-fail (with-current-buffer (process-buffer process) (buffer-string)))))
      (org-glance-test--check-heading-receipts
       graph enabled (if (eq command #'org-glance-reindex) 1 2)))))

(ert-deftest org-glance-test:read-classification-refresh-worker ()
  (dolist (enabled '(nil t))
    (org-glance-test--classification-worker nil enabled)))

(ert-deftest org-glance-test:read-classification-rebuild-worker ()
  (dolist (enabled '(nil t))
    (org-glance-test--classification-worker #'org-glance-rebuild-cache enabled)))

(ert-deftest org-glance-test:read-classification-reindex-worker ()
  (dolist (enabled '(nil t))
    (org-glance-test--classification-worker #'org-glance-reindex enabled)))

(defun org-glance-test--heading-priority-settings (graph recognized)
  (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
    (org-glance-test:publish-config
     graph (if recognized "{\"format\":1,\"todoCycles\":[{\"active\":[\"GAINS\"]}]}"
             "{\"format\":1}"))))
(defun org-glance-test--heading-priority-add (graph heading)
  (org-glance-graph:add
   graph (org-glance-graph--parse-blob
          graph (concat heading "\n:PROPERTIES:\n:ORG_GLANCE_ID: item\n:END:\nBody stays\n")))
  (org-glance-cache:reconcile-inventory graph t))
(defun org-glance-test--heading-fields (metadata)
  (list (org-glance-headline-metadata:state metadata)
        (org-glance-headline-metadata:title metadata)
        (org-glance-headline-metadata:priority metadata)
        (org-glance-headline-metadata:commented? metadata)))
(defun org-glance-test--heading-priority-fields (graph)
  (org-glance-test--heading-fields (org-glance-graph:live-meta graph "item")))
(defun org-glance-test--heading-priority-heading (graph)
  (let ((source (org-glance-graph:get-content graph "item")))
    (should (string-match-p "Body stays" source))
    (string-trim-right (car (split-string source "\n")))))
(ert-deftest org-glance-test:heading-priority-unknown-word ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-settings graph nil)
    (org-glance-test--heading-priority-add graph "* GAINS [#B] GainPriority")
    (should (equal '("" "GAINS [#B] GainPriority" nil nil) (org-glance-test--heading-priority-fields graph)))))
(ert-deftest org-glance-test:heading-priority-prose-including-comment ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-add graph "* TODO Side project [#B] COMMENT Label")
    (should (equal '("TODO" "Side project [#B] COMMENT Label" nil nil)
                   (org-glance-test--heading-priority-fields graph)))))
(ert-deftest org-glance-test:heading-priority-transition ()
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (active '("GAINS" "Label" ?B t))
          (ordinary '("" "GAINS [#B] COMMENT Label" nil nil)))
      (org-glance-test--heading-priority-settings graph t)
      (org-glance-test--heading-priority-add graph "* GAINS [#B] COMMENT Label")
      (let ((initial (org-glance-test--heading-priority-fields graph))
            (original (org-glance-test--heading-priority-heading graph)))
        (org-glance-test--heading-priority-settings graph nil)
        (let ((lost (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
                      (org-glance-test--heading-priority-fields graph))))
          (org-glance-cache:reconcile-inventory graph t)
          (let ((cold (org-glance-test--heading-priority-fields graph)))
            (org-glance-test--heading-priority-settings graph t)
            (let ((restored (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
                              (org-glance-test--heading-priority-fields graph))))
              (should (equal original (org-glance-test--heading-priority-heading graph)))
              (should (equal (list active ordinary ordinary active)
                             (list initial lost cold restored))))))))))
(ert-deftest org-glance-test:heading-priority-material-insert-before-prose ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-add graph "* TODO Side project [#B] Other")
    (org-glance-material:set-priority graph "item" ?A)
    (should (equal "* TODO [#A] Side project [#B] Other" (org-glance-test--heading-priority-heading graph)))))
(ert-deftest org-glance-test:heading-priority-material-clear-preserves-unknown ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-settings graph nil)
    (org-glance-test--heading-priority-add graph "* GAINS [#B] GainPriority")
    (org-glance-material:set-priority graph "item" nil)
    (should (equal "* GAINS [#B] GainPriority" (org-glance-test--heading-priority-heading graph)))))
(ert-deftest org-glance-test:heading-priority-material-title-roundtrip ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-add graph "* Side project [#B] Other")
    (org-glance-material:set-title graph "item" (nth 1 (org-glance-test--heading-priority-fields graph)))
    (should (equal "* Side project [#B] Other" (org-glance-test--heading-priority-heading graph)))))
(ert-deftest org-glance-test:heading-priority-material-recognized-state ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-settings graph t)
    (org-glance-test--heading-priority-add graph "* GAINS [#B] GainPriority")
    (org-glance-material:set-priority graph "item" ?A)
    (should (equal "* GAINS [#A] GainPriority" (org-glance-test--heading-priority-heading graph)))
    (org-glance-material:set-title graph "item" "Renamed")
    (should (equal "* GAINS [#A] Renamed" (org-glance-test--heading-priority-heading graph)))))
(ert-deftest org-glance-test:heading-priority-material-title-keeps-comment ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-add graph "* TODO [#B] COMMENT Label")
    (org-glance-material:set-title graph "item" "Renamed")
    (should (equal "* TODO [#B] COMMENT Renamed" (org-glance-test--heading-priority-heading graph)))
    (should (equal '("TODO" "Renamed" ?B t) (org-glance-test--heading-priority-fields graph)))))

(defun org-glance-test--heading-priority-material-file-local (eol)
  (org-glance-test:with-graph graph
    (let* ((header "#+SEQ_TODO: MINE | FINISHED")
           (source (string-join (list header "* MINE [#B] COMMENT Label :work:"
                                      ":PROPERTIES:" ":ORG_GLANCE_ID: item" ":END:"
                                      "Body stays" "") eol)))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "item") "item" nil "test" source 0)
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal "MINE" (org-glance-headline-metadata:state (org-glance-graph:live-meta graph "item"))))
      (org-glance-material:set-priority graph "item" ?A)
      (org-glance-material:set-title graph "item" "Renamed")
      (let ((result (org-glance-version--payload-contents
                     (org-glance-graph--get-payload graph "item")))
            (m (org-glance-graph:live-meta graph "item")))
        (should (string-prefix-p (concat header eol "* MINE [#A] COMMENT Renamed") result))
        (should (string-search (concat ":work:" eol) result))
        (should (string-suffix-p (concat "Body stays" eol) result))
        (should (equal '("MINE" "Renamed" ?A t)
                       (org-glance-test--heading-fields m)))))))
(ert-deftest org-glance-test:heading-priority-material-file-local-crlf () (org-glance-test--heading-priority-material-file-local "\r\n"))
(ert-deftest org-glance-test:heading-priority-material-file-local-lf () (org-glance-test--heading-priority-material-file-local "\n"))

(ert-deftest org-glance-test:heading-priority-material-title-keeps-tag-only-heading ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-add graph "* TODO :work:")
    (org-glance-material:set-title graph "item" "Renamed")
    (let ((metadata (org-glance-graph:live-meta graph "item")))
      (should (equal "Renamed" (org-glance-headline-metadata:title metadata)))
      (should (equal '("work") (org-glance-headline-metadata:tag-strings metadata))))))

(defun org-glance-test--heading-priority-old-generation (legacy)
  "Exercise reconciliation of a format-1 heading projection with LEGACY source."
  (org-glance-test:with-graph graph
    (let* ((heading "* TODO Some title [#B] COMMENT Label")
           (source (org-glance-test:org-with-id heading "item"))
           (headline (org-glance-graph--parse-blob graph source))
           (obsolete (org-glance-headline-metadata:serialize
                      (org-glance-headline:metadata headline))))
      (setq obsolete (plist-put obsolete :title "Label")
            obsolete (plist-put obsolete :priority ?B)
            obsolete (plist-put obsolete :commented t))
      (if legacy
          (org-glance-test:write
           (f-join (org-glance-graph:headline-data-path graph "item") "data.org") source)
        (org-glance-graph:add graph headline))
      (org-glance-graph:insert graph (list obsolete))
      (org-glance-cache:refresh graph)
      (org-glance-cache:close-readers graph)
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (sqlite-execute db "UPDATE configuration_dependency SET format=1")
        (sqlite-execute db "UPDATE headline SET title='Label',priority='B'")
        (sqlite-execute db "UPDATE org_headline SET record=json_remove(json_set(record,'$.title','Label','$.priority',66,'$.commented',json('true')),'$._orgHeading')")
        (sqlite-execute db "UPDATE headline_projection SET record_payload=json_remove(json_set(record_payload,'$.title','Label','$.priority',66,'$.commented',json('true')),'$._orgHeading')"))
      (let* ((wal (org-glance-graph:headline-meta-path graph))
             (held (org-glance-cache--file-digest wal))
             (expected '("TODO" "Some title [#B] COMMENT Label" nil nil)))
        (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
          (should-not (org-glance-cache--configuration-current-p graph))
          (should (equal '("TODO" "Label" ?B t)
                         (org-glance-test--heading-priority-fields graph))))
        (org-glance-cache:reconcile-inventory graph)
        (should (org-glance-cache--configuration-current-p graph))
        (should (equal expected (org-glance-test--heading-priority-fields graph)))
        (should (equal held (org-glance-cache--file-digest wal)))
        (require 'org-glance-checkpoint)
        (should (org-glance-checkpoint:seal graph "test-writer"))
        (when (not legacy)
          (should (equal (nth 1 expected)
                         (org-glance-headline-metadata:title
                          (org-glance-graph:get-headline graph "item")))))))))

(ert-deftest org-glance-test:heading-priority-old-family-generation ()
  (org-glance-test--heading-priority-old-generation nil))

(ert-deftest org-glance-test:heading-priority-old-legacy-generation ()
  (org-glance-test--heading-priority-old-generation t))

(ert-deftest org-glance-test:heading-priority-reconcile-stateless-wal ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-settings graph t)
    (org-glance-test--heading-priority-add graph "* GAINS Label")
    (let* ((wal (org-glance-graph:headline-meta-path graph))
           (held (org-glance-cache--file-digest wal)))
      (org-glance-test--heading-priority-settings graph nil)
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal '("" "GAINS Label" nil nil)
                     (org-glance-test--heading-priority-fields graph)))
      (should-not (org-glance-graph:states graph))
      (let ((compatibility (org-glance-graph:get-headline graph "item")))
        (should (equal "" (org-glance-headline-metadata:state compatibility)))
        (should (equal "GAINS Label" (org-glance-headline-metadata:title compatibility))))
      (should (equal held (org-glance-cache--file-digest wal))))))

(ert-deftest org-glance-test:heading-priority-preserves-metadata-only-wal ()
  (org-glance-test:with-graph graph
    (org-glance-test--heading-priority-add graph "* TODO Snapshot label")
    (org-glance-graph:insert graph
      '((:id "item" :title "Metadata label" :state "DONE" :hash nil)))
    (should (equal "Metadata label"
                   (org-glance-headline-metadata:title
                    (org-glance-graph:get-headline graph "item"))))
    (should (equal '("DONE" "Metadata label" nil nil)
                   (org-glance-test--heading-priority-fields graph)))))

(defun org-glance-test--legacy-heading-reconciliation (mode)
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
      (let* ((source (org-glance-test:org-with-id "* PLAN Title" "item"))
             (headline (org-glance-graph--parse-blob graph source)))
        (org-glance-test:write (f-join (org-glance-graph:headline-data-path graph "item") "data.org") source)
        (org-glance-graph:insert graph (list (org-glance-headline-metadata:serialize (org-glance-headline:metadata headline))))
        (org-glance-cache:refresh graph)
        (should (equal "PLAN" (org-glance-headline-metadata:state (org-glance-graph:live-meta graph "item"))))
        (when (eq mode 'deleted)
          (org-glance-graph:insert graph '((:id "item" :tombstone t)))
          (should (eq 'tombstone (org-glance-graph:get-headline graph "item")))
          (should-not (org-glance-graph:live-meta graph "item")))
        (org-glance-test:publish-config graph "{\"format\":1}")
        (org-glance-cache:reconcile-inventory graph)
        (pcase mode
          ('deleted
           (should-not (org-glance-graph:live-meta graph "item"))
           (should (zerop (org-glance-cache:rebuild graph)))
           (should-not (org-glance-graph:live-meta graph "item")))
          ('compat
           (should (equal "" (org-glance-headline-metadata:state (org-glance-graph:live-meta graph "item"))))
           (should (equal "" (org-glance-headline-metadata:state (org-glance-graph:get-headline graph "item"))))
           (should (equal "" (org-glance-headline-metadata:state
                              (car (org-glance-graph:headlines graph)))))))))))
(ert-deftest org-glance-test:legacy-heading-reconciliation-keeps-tombstones () (org-glance-test--legacy-heading-reconciliation 'deleted))
(ert-deftest org-glance-test:legacy-heading-reconciliation-refreshes-compatibility () (org-glance-test--legacy-heading-reconciliation 'compat))

(ert-deftest org-glance-test:legacy-heading-reconciliation-retains-incompatible-wal ()
  (org-glance-test:with-graph graph
    (org-glance-test:write
     (f-join (org-glance-graph:headline-data-path graph "item") "data.org")
     (org-glance-test:org-with-id "* TODO Snapshot" "item"))
    (org-glance-graph:insert graph
      '((:id "item" :title "Separate compatibility row" :state "DONE" :hash "separate")))
    (org-glance-cache:refresh graph)
    (should (equal "separate" (org-glance-headline-metadata:hash
                               (org-glance-graph:get-headline graph "item"))))
    (should (equal "separate" (org-glance-headline-metadata:hash
                               (car (org-glance-graph:headlines graph)))))))

(defun org-glance-test--bulk-heading-classification (legacy)
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config
         graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
        (let* ((source (org-glance-test:org-with-id "* PLAN Title" "item"))
               (headline (org-glance-graph--parse-blob graph source)))
          (if legacy
              (let ((file (f-join (org-glance-graph:headline-data-path graph "item") "data.org")))
                (org-glance-test:write file source)
                (org-glance-graph:insert graph (list (org-glance-headline:metadata headline))))
            (org-glance-graph:add graph headline))
          (org-glance-cache:refresh graph)
          (org-glance-cache:reconcile-inventory graph t)
          (org-glance-test:publish-config graph "{\"format\":1}")
          (should-not (org-glance-cache--configuration-current-p graph))
          (let ((point (org-glance-graph:get-headline graph "item")))
            (should (equal "" (org-glance-headline-metadata:state point)))
            (should (equal "PLAN Title" (org-glance-headline-metadata:title point)))
            (dotimes (_ 2)
              (should (equal (list point) (org-glance-graph:headlines graph)))))
          (should-not (org-glance-cache--configuration-current-p graph)))))))

(ert-deftest org-glance-test:bulk-heading-classification-legacy ()
  (org-glance-test--bulk-heading-classification t))

(ert-deftest org-glance-test:bulk-heading-classification-family ()
  (org-glance-test--bulk-heading-classification nil))

(defun org-glance-test--cold-heading-recovery (legacy)
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
      (let* ((source (org-glance-test:org-with-id "* PLAN Title" "item"))
             (headline (org-glance-graph--parse-blob graph source)))
        (if legacy
            (progn
              (org-glance-test:write (f-join (org-glance-graph:headline-data-path graph "item") "data.org") source)
              (org-glance-graph:insert graph (list (org-glance-headline-metadata:serialize (org-glance-headline:metadata headline)))))
          (org-glance-graph:add graph headline))
        (org-glance-cache:refresh graph)
        (org-glance-cache:reconcile-inventory graph t)
        (should (equal "PLAN" (org-glance-headline-metadata:state (org-glance-graph:live-meta graph "item"))))
        (org-glance-cache:close-readers graph)
        (delete-file (org-glance-cache:path graph))
        (org-glance-test:publish-config graph "{\"format\":1}")
        (org-glance-cache:recover graph)
        (should (org-glance-cache--configuration-current-p graph))
        (should (equal "PLAN Title" (org-glance-headline-metadata:title
                                     (org-glance-graph:live-meta graph "item"))))
        (should (equal "" (org-glance-headline-metadata:state
                           (org-glance-graph:get-headline graph "item"))))
        (should (equal '("PLAN Title")
                       (mapcar #'org-glance-headline-metadata:title
                               (org-glance-graph:headlines graph))))))))

(ert-deftest org-glance-test:cold-heading-recovery-legacy ()
  (org-glance-test--cold-heading-recovery t))

(ert-deftest org-glance-test:cold-heading-recovery-family ()
  (org-glance-test--cold-heading-recovery nil))

(ert-deftest org-glance-test:cold-family-recovery-replaces-stale-wal-fields ()
  "Recover current metadata and resolved edges when the WAL names older bytes."
  (dolist (classify '(nil t))
    (let ((org-glance-cache-classify-on-read classify))
      (org-glance-test:with-graph graph
        (org-glance-graph:add graph
          (org-glance-test:headline "item" "* TODO [#A] First :old:"
                                    "[[glance:stale?kind=blocks][Stale]] [[https://example.test/one][One]]")
          (org-glance-test:headline "stale" "* Stale")
          (org-glance-test:headline "fresh" "* Fresh"))
        (let ((family (org-glance-graph:headline-data-path graph "item")))
          (org-glance-version:write-snapshot
           family "item" (mapcar #'org-glance-version:id (org-glance-version:current family "item"))
           "glance" (org-glance-test:org-with-id
                     "* DONE [#B] Current :new:" "item"
                     "[[glance:fresh?kind=depends-on][Fresh]] [[https://example.test/two][Two]]")))
        (org-glance-cache:close-readers graph)
        (delete-file (org-glance-cache:path graph))
        (org-glance-cache:recover graph)
        (let ((current (org-glance-cache:metadata graph "item")))
          (should (equal "Current" (org-glance-headline-metadata:title current)))
          (should (equal "DONE" (org-glance-headline-metadata:state current)))
          (should (eq ?B (org-glance-headline-metadata:priority current)))
          (should (equal '("new") (org-glance-headline-metadata:tags current)))
          (should (equal '(("fresh" . "depends-on")) (org-glance-headline-metadata:relations current)))
          (should (equal '("[[https://example.test/two][Two]]") (org-glance-headline-metadata:links current)))
          (should (equal current (org-glance-graph:get-headline graph "item")))
          (should (equal current (org-glance-graph:live-meta graph "item")))
          (should (equal (list current) (org-glance-cache:headlines-for-filter graph '(:tags ("new")))))
          (should-not (org-glance-cache:headlines-for-filter graph '(:tags ("old"))))
          (should (equal '(("item" . "depends-on")) (org-glance-cache:incoming-relations graph "fresh")))
          (should-not (org-glance-cache:incoming-relations graph "stale")))))))

(defun org-glance-test--writer-heading-read (graph)
  (list (org-glance-test--heading-fields (org-glance-graph:get-headline graph "id1"))
        (mapcar #'org-glance-test--heading-fields (org-glance-graph:headlines graph))))
(defun org-glance-test--writer-heading-check (mode)
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read mode)
          (headline (org-glance-test:headline "id1" "* TODO foo")))
      (org-glance-graph:add graph headline)
      (org-glance-graph:add
       graph (org-glance-headline--copy headline
                                       :state "DONE" :title "Saved"
                                       :priority ?A :commented? t))
      (org-glance-cache--read-db
       graph (lambda (db)
               (should
                (equal (list (list (and mode 5)))
                       (sqlite-select db "SELECT json_array_length(record,'$._orgHeading')
FROM org_headline JOIN headline_family
ON org_headline.id=logical_id||'/'||current_version_id")))))
      (let* ((expected '("DONE" "Saved" ?A t))
             (observed (org-glance-test--writer-heading-read graph)))
        (org-glance-cache:reconcile-inventory graph t)
        (should (equal (make-list 2 (list expected (list expected)))
                       (list observed (org-glance-test--writer-heading-read graph))))))))

(ert-deftest org-glance-test:writer-heading-default ()
  (org-glance-test--writer-heading-check nil))

(ert-deftest org-glance-test:writer-heading-opt-in ()
  (org-glance-test--writer-heading-check t))

(ert-deftest org-glance-test:writer-heading-reclassifies-after-source-recognition-changes ()
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config
         graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
        (org-glance-cache:reconcile-inventory graph t)
        (let ((headline
               (org-glance-graph--parse-blob
                graph (org-glance-test:org-with-id "* PLAN Title" "id1"))))
          (org-glance-graph:add
           graph (org-glance-headline--copy headline :state "DONE" :title "Saved"))
          (should (equal '(("DONE" "Saved" nil nil) (("DONE" "Saved" nil nil)))
                         (org-glance-test--writer-heading-read graph)))
          (org-glance-test:publish-config graph "{\"format\":1}")
          (should-not (org-glance-cache--configuration-current-p graph))
          (should (equal '(("" "PLAN Title" nil nil) (("" "PLAN Title" nil nil)))
                         (org-glance-test--writer-heading-read graph))))))))

(defun org-glance-test--classification-unrelated-override (refresh legacy)
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph "{\"format\":1}")
        (org-glance-cache:reconcile-inventory graph t)
        (let* ((source (org-glance-test:org-with-id "* TODO Original" "item"))
               (headline (org-glance-graph--parse-blob graph source))
               (writer (org-glance-headline--copy headline :state "DONE" :title "Saved")))
          (if legacy
              (let ((file (f-join (org-glance-graph:headline-data-path graph "item") "data.org")))
                (org-glance-test:write file source)
                (org-glance-graph:insert graph (list (org-glance-headline:metadata writer))))
            (org-glance-graph:add graph writer))
          (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"OTHER\"]}]}")
          (let ((seen (org-glance-graph:live-meta graph "item")))
            (should (equal "Saved" (org-glance-headline-metadata:title seen)))
            (funcall refresh graph)
            (should (org-glance-cache--configuration-current-p graph))
            (should (equal (org-glance-headline-metadata:title seen)
                           (org-glance-headline-metadata:title (org-glance-graph:live-meta graph "item"))))))))))

(ert-deftest org-glance-test:read-classification-preserves-override-on-reconcile ()
  (dolist (legacy '(nil t))
    (org-glance-test--classification-unrelated-override #'org-glance-cache:reconcile-inventory legacy)))

(ert-deftest org-glance-test:read-classification-preserves-override-on-refresh ()
  (dolist (legacy '(nil t))
    (org-glance-test--classification-unrelated-override #'org-glance-cache:refresh legacy)))

(ert-deftest org-glance-test:read-classification-current-event-owns-override ()
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (headline (org-glance-test:headline "item" "* TODO Original :work:")))
      (org-glance-graph:add graph headline)
      (dolist (state '("DONE" "TODO"))
        (org-glance-graph:add graph (org-glance-headline--copy headline :state state))
        (let ((field #'org-glance-headline-metadata:state))
          (should (equal (list state (list state) (list state) (list state))
                         (list
                          (funcall field (org-glance-graph:live-meta graph "item"))
                          (mapcar field (org-glance-cache:headlines graph))
                          (mapcar field (org-glance-cache:headlines-for-filter graph '(:tags ("work"))))
                          (org-glance-graph:states graph)))))))))

(ert-deftest org-glance-test:read-classification-does-not-attest-carried-wal ()
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
        (org-glance-cache:reconcile-inventory graph t)
        (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"NEXT\"]}]}")
        (org-glance-graph:add
         graph (org-glance-graph--parse-blob graph (org-glance-test:org-with-id "* NEXT Second" "item")))
        (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
        (org-glance-cache:reconcile-inventory graph t)
        (should (equal "" (org-glance-headline-metadata:state
                           (org-glance-graph:live-meta graph "item"))))
        (should-not (org-glance-graph:states graph))))))


(ert-deftest org-glance-test:read-classification-preserves-picker-order ()
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (expected '("z" "b" "a")))
      (dolist (id expected)
        (org-glance-graph:add graph (org-glance-test:headline id (format "* TODO %s :work:" id))))
      (dolist (mode '(nil t))
        (let ((org-glance-cache-classify-on-read mode))
          (dolist (filter '(nil (:state "TODO") (:tags ("work")) (:state "TODO" :tags ("work"))))
            (should (equal expected (mapcar #'org-glance-headline-metadata:id
                                           (org-glance-cache:headlines-for-filter graph filter))))
            (should (equal expected
                           (mapcar
                            (lambda (item) (org-glance-headline-metadata:id (cdr item)))
                            (org-glance-material:candidates
                             graph (and filter (org-glance-filter:predicate filter))))))))))))

(provide 'test-cache)
;;; test-cache.el ends here
