;;; test-store-import.el --- Offline store migration contracts -*- lexical-binding: t; -*-

(require 'test-helpers)
(require 'org-glance-checkpoint)

(defun org-glance-test--migration-delete (graph)
  "Leave a physically last deletion with a lower sequence number."
  (setf (org-glance-graph:seq graph) 80)
  (org-glance-graph:insert graph
    (list (org-glance-headline:metadata (org-glance-test:headline "gonewal" "* Gone"))))
  (org-glance-graph--seal graph)
  (setf (org-glance-graph:seq graph) 0)
  (org-glance-graph:insert graph (list (list :id "gonewal" :tombstone t)))
  (should (eq 'tombstone (org-glance-graph:get-headline graph "gonewal"))))

(defun org-glance-test--migration-snapshot (graph)
  "Commit a Snapshot to GRAPH and return its directory."
  (let* ((id "retained")
         (dir (org-glance-graph:headline-data-path graph id))
         (event (org-glance-version:write-snapshot
                 dir id nil "fixture" (org-glance-test:org-with-id "* Kept" id))))
    (org-glance-cache:rebuild graph)
    (org-glance-cache:close-readers graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (should (equal (sqlite-select db "SELECT event_id FROM headline_event WHERE logical_id='retained'")
                     (list (list (org-glance-version:id event))))))
    (org-glance-version:directory event)))

(defun org-glance-test--migration-files (root)
  "Fingerprint all files in the stopped copy under ROOT."
  (mapcar (lambda (path) (cons path (secure-hash 'sha256 (f-read-bytes path))))
          (directory-files-recursively root ".")))

(defun org-glance-test--migration-stop (graph)
  "Close the fixture GRAPH before running offline import."
  (org-glance-cache:close-readers graph)
  (remhash (org-glance-graph:directory graph) org-glance-graph:list))

(defun org-glance-test--migration-refusal (graph family)
  "Require refusal naming FAMILY and no changes anywhere in GRAPH."
  (org-glance-test--migration-stop graph)
  (let* ((root (org-glance-graph:directory graph))
         (before (org-glance-test--migration-files root)))
    (require 'org-glance-store-import)
    (dolist (apply '(nil t))
      (let ((err (should-error (org-glance-store-import:run root :apply apply)
                               :type 'user-error)))
        (should (string-match-p family (error-message-string err))))
      (should (equal before (org-glance-test--migration-files root))))))

(ert-deftest org-glance-test:store-import-residual-deletion ()
  "Keep a residual authored file and refuse the entire import."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-graph:insert graph (list (list :id "residue" :tombstone t)))
    (org-glance-test:write (f-join (org-glance-graph:headline-data-path graph "residue")
                                   "data.org")
                           (org-glance-test:org-with-id "* Kept" "residue"))
    (org-glance-test--migration-refusal graph "residue")))

(defun org-glance-test--detach-cache (path &optional target)
  "Close the fixture WAL before moving PATH to TARGET or removing it."
  (org-glance-test:with-sqlite (db path)
    (should (equal (sqlite-select db "PRAGMA journal_mode=DELETE") '(("delete")))))
  (if target (rename-file path (f-join (f-dirname path) target)) (delete-file path)))

(defun org-glance-test--migration-lost-event (authority)
  "Lose an admitted Snapshot while preserving AUTHORITY's private evidence."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (let ((event (org-glance-test--migration-snapshot graph))
          (cache (org-glance-cache:path graph)))
      (pcase authority
        ('glance (org-glance-test--detach-cache cache "glance-index.sqlite3"))
        ('shared
         (org-glance-test:with-sqlite (db cache)
           (sqlite-execute db "PRAGMA user_version=6"))
         (org-glance-test--detach-cache cache "glance.sqlite3"))
        ('checkpoint
         (should (org-glance-checkpoint:seal graph "writer"))
         (org-glance-cache:close-readers graph)
         (org-glance-test--detach-cache cache)))
      (delete-directory event t)
      (org-glance-test--migration-refusal graph "retained"))))

(ert-deftest org-glance-test:store-import-missing-org-event ()
  (org-glance-test--migration-lost-event 'org))

(ert-deftest org-glance-test:store-import-missing-glance-event ()
  (org-glance-test--migration-lost-event 'glance))

(ert-deftest org-glance-test:store-import-missing-shared-event ()
  (org-glance-test--migration-lost-event 'shared))

(ert-deftest org-glance-test:store-import-missing-checkpoint-event ()
  (org-glance-test--migration-lost-event 'checkpoint))

(ert-deftest org-glance-test:store-import-older-checkpoint ()
  "Keep newer History and reject resurrection by a stale WRITE hint."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (let* ((event (org-glance-test--migration-snapshot graph))
           (family (org-glance-graph:headline-data-path graph "retained"))
           (gone (org-glance-graph:headline-data-path graph "gonewal")))
      (should (org-glance-checkpoint:seal graph "writer"))
      (org-glance-version:write-snapshot
       family "retained" (list (file-name-nondirectory event)) "newer"
       (org-glance-test:org-with-id "* New" "retained"))
      (org-glance-test:write (org-glance-graph:external-path graph)
                             "{\"id\":\"gonewal\",\"at\":\"2026-12-29T04:21:08Z\"}\n")
      (org-glance-test--migration-stop graph)
      (let ((before (org-glance-test--migration-files dir)))
        (require 'org-glance-store-import)
        (org-glance-store-import:run dir :apply t)
        (should (equal '(tombstone) (mapcar #'org-glance-version:kind
                                            (org-glance-version:read gone "gonewal"))))
        (should (= 2 (length (org-glance-version:inventory family))))
        (should-not (cl-set-difference before (org-glance-test--migration-files dir)
                                       :test #'equal))))))

(ert-deftest org-glance-test:store-import-changed-envelope ()
  "Refuse a different producer under an admitted event ID."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (let ((meta (f-join (org-glance-test--migration-snapshot graph) "meta.json")))
      (org-glance-test:write meta (string-replace "fixture" "changed" (f-read-text meta)))
      (org-glance-test--migration-refusal graph "retained"))))

(ert-deftest org-glance-test:store-import-physical-delete-restart ()
  "Resume a published deletion from its receipt, preserving WAL bytes."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-test--migration-stop graph)
    (let* ((family (org-glance-graph:headline-data-path graph "gonewal"))
           (receipt (f-join (org-glance-graph:meta-path graph) "legacy-store-import.json"))
           (before (org-glance-test--migration-files dir)))
      (require 'org-glance-store-import)
      (org-glance-store-import:run dir)
      (should (equal before (org-glance-test--migration-files dir)))
      (let ((org-glance-version--publication-hook
             (lambda (phase)
               (when (eq phase 'after-final-rename) (throw 'crash 'stopped)))))
        (should (eq 'stopped (catch 'crash (org-glance-store-import:run dir :apply t)))))
      (let* ((inventory (org-glance-version:inventory family))
             (event (car (org-glance-version:read family "gonewal"))))
        (should (= (length inventory) 1))
        (should (eq 'tombstone (org-glance-version:kind event)))
        (should-not (org-glance-version:parents event))
        (should (equal "org-glance-legacy-import" (org-glance-version:producer event)))
        (should (string-search (org-glance-version:id event) (f-read-text receipt)))
        (dotimes (_ 2)
          (org-glance-store-import:run dir :apply t)
          (should (equal inventory (org-glance-version:inventory family))))
        (should-not (cl-set-difference before (org-glance-test--migration-files dir)
                                       :test #'equal))))))

(ert-deftest org-glance-test:store-import-partial-receipt ()
  "Resume between deletions without changing either reserved event ID."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-graph:insert graph (list (list :id "other" :tombstone t)))
    (org-glance-test--migration-stop graph)
    (require 'org-glance-store-import)
    (let ((org-glance-version--publication-hook
           (lambda (phase)
             (when (eq phase 'after-final-rename) (throw 'crash 'stopped)))))
      (should (eq 'stopped (catch 'crash (org-glance-store-import:run dir :apply t)))))
    (let* ((receipt (f-join (org-glance-graph:meta-path graph) "legacy-store-import.json"))
           (reserved (f-read-text receipt)))
      (should (= 1 (length (directory-files-recursively dir "meta\\.json\\'"))))
      (dotimes (_ 2)
        (org-glance-store-import:run dir :apply t)
        (should (equal reserved (f-read-text receipt)))
        (dolist (id '("gonewal" "other"))
          (let* ((family (org-glance-graph:headline-data-path graph id))
                 (versions (org-glance-version:read family id)))
            (should (equal '(tombstone) (mapcar #'org-glance-version:kind versions)))
            (should (string-search (org-glance-version:id (car versions)) reserved))))))))

(defun org-glance-test--migration-staged-envelope (partial)
  "Resume with a complete or PARTIAL hidden envelope left before publication."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-test--migration-stop graph)
    (require 'org-glance-store-import)
    (let* ((family (org-glance-graph:headline-data-path graph "gonewal"))
           (receipt (f-join (org-glance-graph:meta-path graph) "legacy-store-import.json"))
           staged bytes)
      (let ((org-glance-version--publication-hook
             (lambda (phase)
               (when (eq phase 'after-envelope-write)
                 (setq staged (car (directory-files-recursively family "meta\\.json\\'"))
                       bytes (f-read-text staged))
                 (throw 'crash 'stopped)))))
        (should (eq 'stopped (catch 'crash (org-glance-store-import:run dir :apply t)))))
      (org-glance-test:write staged (if partial (substring bytes 0 15) bytes))
      (should-not (org-glance-version:inventory family))
      (let ((reserved (f-read-text receipt)))
        (dotimes (_ 2)
          (org-glance-store-import:run dir :apply t)
          (should (equal reserved (f-read-text receipt)))
          (let ((events (org-glance-version:inventory family)))
            (should (= (length events) 1))
            (should (string-search (car events) reserved))
            (should (equal bytes (f-read-text
                                  (f-join (org-glance-version:path family (car events))
                                          "meta.json"))))))))))

(ert-deftest org-glance-test:store-import-orphan-complete ()
  (org-glance-test--migration-staged-envelope nil))

(ert-deftest org-glance-test:store-import-orphan-partial ()
  (org-glance-test--migration-staged-envelope t))

(ert-deftest org-glance-test:store-import-unsupported-receipt ()
  "Never publish an extra reservation with no attested deletion."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-test--migration-stop graph)
    (require 'org-glance-store-import)
    (org-glance-store-import:run dir :apply t)
    (let* ((receipt (f-join (org-glance-graph:meta-path graph) "legacy-store-import.json"))
           (saved (json-parse-string (f-read-text receipt) :object-type 'plist))
           (family (org-glance-graph:headline-data-path graph "unknown"))
           (extra (org-glance-version:prepare
                   family "unknown" :kind 'tombstone :producer "org-glance-legacy-import")))
      (setf (plist-get saved :events)
            (vconcat (plist-get saved :events)
                     (vector (list :envelope (org-glance-version--plist extra) :evidence []))))
      (org-glance-test:write receipt (json-serialize saved))
      (org-glance-test--migration-refusal graph "unknown\\|legacy-store-import"))))

(defconst org-glance-test--migration-external-delete
  "{\"id\":\"pending\",\"at\":\"2026-12-29T04:21:07Z\",\"tombstone\":true}\n")

(ert-deftest org-glance-test:store-import-future-org-cache ()
  "Refuse a newer private schema even when the previous event columns survive."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-cache:close-readers graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db (format "PRAGMA user_version=%d" (1+ org-glance-cache:version))))
    (org-glance-test--migration-refusal graph "schema")))

(ert-deftest org-glance-test:store-import-live-metadata-only ()
  "Hold a live WAL record without a recoverable source or pending delete."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (org-glance-graph:insert graph
      (list (org-glance-headline:metadata (org-glance-test:headline "stranded" "* Lost"))))
    (org-glance-test--migration-refusal graph "stranded")))

(ert-deftest org-glance-test:store-import-malformed-external-offset ()
  "Require a complete decimal byte offset even when both digests match."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (let ((external (org-glance-graph:external-path graph)))
      (org-glance-test:write external org-glance-test--migration-external-delete)
      (pcase-let ((`(,_ ,end ,digests) (org-glance-graph--external-tail external)))
        (org-glance-test:write
         (org-glance-graph--external-cursor-path external)
         (format "%dgarbage %s %s\n" end (plist-get digests :window)
                 (plist-get digests :prefix))))
      (org-glance-test--migration-refusal graph "EXTERNAL"))))

(ert-deftest org-glance-test:store-import-disputed-prefix ()
  "Treat a bad prefix with a matching cursor window as disputed input."
  (org-glance-test:with-graph graph
    (org-glance-test--migration-delete graph)
    (let ((external (org-glance-graph:external-path graph)))
      (org-glance-test:write external org-glance-test--migration-external-delete)
      (pcase-let ((`(,_ ,end ,digests) (org-glance-graph--external-tail external)))
        (setf (plist-get digests :prefix) (make-string (length (plist-get digests :prefix)) ?0))
        (org-glance-graph--set-external-cursor external end digests))
      (org-glance-test--migration-refusal graph "EXTERNAL"))))

(ert-deftest org-glance-test:store-import-external-newer-legacy-edit ()
  "A later edit supersedes an unread delete for an intact legacy root."
  (org-glance-test:with-graph graph
    (let* ((family (org-glance-graph:headline-data-path graph "pending"))
           (legacy (f-join family "data.org")))
      (org-glance-test:write legacy (org-glance-test:org-with-id "* Still here" "pending"))
      (org-glance-cache:rebuild graph)
      (org-glance-test:write
       (org-glance-graph:external-path graph)
       (concat org-glance-test--migration-external-delete
               "{\"id\":\"pending\",\"at\":\"2026-12-29T04:21:08Z\"}\n"))
      (org-glance-test--migration-stop graph)
      (let ((before (org-glance-test--migration-files dir)))
        (require 'org-glance-store-import)
        (org-glance-store-import:run dir :apply t)
        (should-not (org-glance-version:inventory family))
        (should-not (cl-set-difference before (org-glance-test--migration-files dir)
                                       :test #'equal))))))

(ert-deftest org-glance-test:store-import-external-and-missing-payload ()
  "Preserve missing payload recovery while importing an unread deletion."
  (org-glance-test:with-graph graph
    (org-glance-graph:insert graph
      (list (org-glance-headline:metadata (org-glance-test:headline "pending" "* Gone"))))
    (let* ((event (org-glance-test--migration-snapshot graph))
           (family (org-glance-graph:headline-data-path graph "pending"))
           (external (org-glance-graph:external-path graph)))
      (delete-file (f-join event "data.org"))
      (org-glance-test:write external org-glance-test--migration-external-delete)
      (org-glance-test--migration-stop graph)
      (let ((before (org-glance-test--migration-files dir)))
        (require 'org-glance-store-import)
        (org-glance-store-import:run dir :apply t)
        (should-not (cl-set-difference before (org-glance-test--migration-files dir)
                                       :test #'equal))
        (should-not (file-exists-p (org-glance-graph--external-cursor-path external)))
        (should (equal '(tombstone) (mapcar #'org-glance-version:kind
                                            (org-glance-version:read family "pending"))))
        (should-not (file-exists-p (f-join event "data.org")))
        (let ((retained (org-glance-version:history
                         (org-glance-graph:headline-data-path graph "retained") "retained")))
          (should (equal (list (file-name-nondirectory event))
                         (mapcar #'org-glance-version:id retained)))
          (should-not (org-glance-version:valid (car retained))))))))

(provide 'test-store-import)
;;; test-store-import.el ends here
