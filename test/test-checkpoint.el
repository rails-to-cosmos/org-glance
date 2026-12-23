;;; test-checkpoint.el --- Portable checkpoint tests  -*- lexical-binding: t; -*-

(require 'org-glance-checkpoint)

(ert-deftest org-glance-test:change-log-cursor-is-excluded-from-checkpoint-hydration ()
  "Seal portable rows and reset the machine-local cursor on hydration."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "portable" "* Portable"))
    (org-glance-cache:refresh graph)
    (let ((segment "local/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
          (before (org-glance-cache:authority graph)))
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (org-glance-cache:with-log-cursor db segment :next 30 :publish #'ignore)
         (should (equal 30 (org-glance-cache:log-cursor db segment)))
         (should-not (member "org_glance_change_log_cursor_v1"
                             (org-glance-checkpoint--tables db)))))
      (should (org-glance-checkpoint:seal graph "test-writer"))
      (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
      (should (equal before (org-glance-cache:authority graph)))
      (org-glance-test:with-sqlite (reader (org-glance-cache:path graph))
        (should-not (org-glance-cache:log-cursor reader segment))))))

(ert-deftest org-glance-test:family-retention-checkpoint ()
  "Seal and hydrate both archived Snapshots and deliberate purge receipts."
  (org-glance-test:with-graph graph
    (let* ((family (org-glance-test--seed-history graph 3))
           (history (org-glance-version:history family "a"))
           (first (cl-find-if (lambda (item) (null (org-glance-version:parents item))) history))
           (event (org-glance-version:id first))
           (directory (org-glance-version:path family event)))
      (rename-file (f-join directory "data.org") (f-join directory "data.archive"))
      (dolist (state '(archived purged))
        (when (eq state 'purged)
          (org-glance-test:write (f-join directory "payload-purged.json")
            (json-serialize (list :version 1 :id event
                                  :contentSha256 (org-glance-version:content-sha256 first))))
          (delete-file (f-join directory "data.archive")))
        (org-glance-cache:rebuild graph)
        (org-glance-checkpoint:seal graph "test-writer")
        (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
        (should (eq (eq state 'archived)
                    (plist-get (org-glance-cache:material-state graph "a" event) :available)))))))

(ert-deftest org-glance-test:checkpoint-gzip-fallback-without-emacs-zlib ()
  "Decode exact checkpoint bytes through gzip when Emacs has no zlib."
  (let* ((bytes (encode-coding-string "Checkpoint 文\n" 'utf-8 t))
         (compressed (org-glance-checkpoint--compress bytes))
         (process (symbol-function 'call-process-region))
         (calls 0))
    (cl-letf (((symbol-function 'zlib-decompress-region) nil)
              ((symbol-function 'call-process-region)
               (lambda (&rest args)
                 (cl-incf calls)
                 (apply process args))))
      (should (equal bytes (org-glance-checkpoint--decompress compressed)))
      (should (= calls 1))
      (should-error (org-glance-checkpoint--decompress "damaged checkpoint")))))

(cl-defun org-glance-test:delete-shared-cache (graph)
  "Delete GRAPH's machine-local shared projection files."
  (let ((path (org-glance-cache:path graph)))
    (dolist (held (list path (concat path "-shm") (concat path "-wal")))
      (when (file-exists-p held) (delete-file held)))))

(ert-deftest org-glance-test:checkpoint-seal-binds-source-to-exported-generation ()
  "An exact old clone may only hydrate its own projected rows."
  (org-glance-test:with-graph source
    (org-glance-test:with-graph clone
      (org-glance-graph:add source (org-glance-test:headline "older" "* Already tracked"))
      (org-glance-cache:refresh source)
      (let ((root (org-glance-graph:directory source))
            (inventory (symbol-function 'org-glance-checkpoint--inventory))
            changed sealed)
        (cl-labels ((copy-relative (name)
                      (let ((target (expand-file-name name (org-glance-graph:directory clone))))
                        (make-directory (file-name-directory target) t)
                        (copy-file (expand-file-name name root) target t))))
          (mapc #'copy-relative (org-glance-checkpoint--authority-paths source))
          (cl-letf (((symbol-function 'org-glance-checkpoint--inventory)
                     (lambda (&rest args)
                       (prog1 (apply inventory args)
                         (unless changed
                           (setq changed t)
                           (org-glance-graph:add
                            source (org-glance-test:headline "peer" "* Published during seal")))))))
            (setq sealed
                  (condition-case err (org-glance-checkpoint:seal source "test-writer")
                    (error
                     (should (string-match-p
                              "changed\\|stale\\|inventor\\|refresh"
                              (error-message-string err)))
                     nil))))
          (should changed)
          (if (null sealed)
              (should-not (org-glance-checkpoint--descriptors source))
            (dolist (key '(:descriptor :object))
              (copy-relative (file-relative-name (plist-get sealed key) root)))
            (let* ((descriptor (car (org-glance-checkpoint--descriptors clone)))
                   (old (org-glance-checkpoint--current-source-p clone descriptor))
                   (target (if old clone source)))
              (when (eq target source) (org-glance-test:delete-shared-cache source))
              (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate target) :kind)))
              (should (org-glance-cache:headline target "older"))
              (should (eq (not old) (and (org-glance-cache:headline target "peer") t))))))))))

(ert-deftest org-glance-test:checkpoint-seal-verifies-observed-legacy-bytes ()
  "A replacement at an existing source name must agree with the sealed rows."
  (org-glance-test:with-graph graph
    (let* ((file (f-join (org-glance-graph:headline-data-path graph "abc") "data.org"))
           (inventory (symbol-function 'org-glance-checkpoint--inventory))
           replaced sealed)
      (org-glance-test:write file (org-glance-test:org-with-id "* Old title" "abc"))
      (org-glance-cache:rebuild graph)
      (cl-letf (((symbol-function 'org-glance-checkpoint--inventory)
                 (lambda (&rest args)
                   (unless replaced
                     (setq replaced t)
                     (org-glance--atomic-write
                      file (org-glance-test:org-with-id "* New title" "abc")))
                   (apply inventory args))))
        (setq sealed
              (condition-case err (org-glance-checkpoint:seal graph "test-writer")
                (error
                 (should (string-match-p
                          "changed\\|stale\\|inventor\\|refresh\\|digest"
                          (error-message-string err)))
                 nil))))
      (should replaced)
      (if sealed
          (progn
            (org-glance-test:delete-shared-cache graph)
            (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
            (should (equal "New title" (org-glance-headline-metadata:title
                                        (org-glance-cache:headline graph "abc")))))
        (should-not (org-glance-checkpoint--descriptors graph))))))

(ert-deftest org-glance-test:checkpoint-seal-verifies-compatibility-wal ()
  "A verified legacy payload cannot vouch for a newer metadata-only WAL row."
  (org-glance-test:with-graph graph
    (let ((file (f-join (org-glance-graph:headline-data-path graph "abc") "data.org")))
      (org-glance-test:write file (org-glance-test:org-with-id "* Old title" "abc"))
      (org-glance-graph:insert graph
        (list (org-glance-headline:metadata (org-glance-test:headline "abc" "* Old title"))))
      (org-glance-cache:refresh graph)
      (let (org-glance-graph-after-family-append-functions)
        (org-glance-graph:insert graph
          (list (org-glance-headline:metadata (org-glance-test:headline "abc" "* WAL title")))))
      (if (condition-case err (org-glance-checkpoint:seal graph "test-writer")
            (error
             (should (string-match-p
                      "changed\\|stale\\|inventor\\|refresh\\|WAL" (error-message-string err)))
             nil))
          (progn
            (org-glance-test:delete-shared-cache graph)
            (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
            (should (equal '(("WAL title"))
                           (org-glance-cache--read-db
                            graph (lambda (db)
                                    (sqlite-select
                                     db "SELECT json_extract(record,'$.title') FROM org_headline"))))))
        (should-not (org-glance-checkpoint--descriptors graph))))))

(ert-deftest org-glance-test:checkpoint-seal-preserves-readable-recovery ()
  "An unchanged damaged payload retains its verified recovery projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "abc" "* Original"))
    (let ((file (org-glance-graph:content-path graph "abc")))
      (org-glance--atomic-write file (org-glance-test:org-with-id "* Recovery" "abc"))
      (org-glance-cache:rebuild graph)
      (should (org-glance-checkpoint:seal graph "test-writer"))
      (org-glance-test:delete-shared-cache graph)
      (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
      (should (equal "Recovery" (org-glance-headline-metadata:title
                                 (org-glance-cache:headline graph "abc")))))))

(ert-deftest org-glance-test:checkpoint-hydrate-refuses-a-historical-mixed-artifact ()
  "A descriptor emitted by an unpinned sealer cannot introduce phantom rows."
  (org-glance-test:with-graph source
    (org-glance-test:with-graph clone
      (org-glance-graph:add source (org-glance-test:headline "older" "* Source"))
      (org-glance-cache:refresh source)
      (let* ((old (org-glance-checkpoint:seal source "original"))
             (root (org-glance-graph:directory source)))
        (cl-labels ((body (seal)
                      (json-parse-string
                       (org-glance-checkpoint--read-bytes (plist-get seal :descriptor))))
                    (copy-relative (name)
                      (let ((target (expand-file-name name (org-glance-graph:directory clone))))
                        (make-directory (file-name-directory target) t)
                        (copy-file (expand-file-name name root) target t))))
          (mapc #'copy-relative (org-glance-checkpoint--authority-paths source))
          (org-glance-graph:add source (org-glance-test:headline "later" "* Later"))
          (org-glance-cache:refresh source)
          (let* ((new (org-glance-checkpoint:seal source "original"))
                 (descriptor (body new)))
            (puthash "source" (gethash "source" (body old)) descriptor)
            (let* ((bytes (org-glance-checkpoint--encode descriptor))
                   (path (org-glance-checkpoint--descriptor-path
                          clone (secure-hash 'sha256 bytes))))
              (copy-relative (file-relative-name (plist-get new :object) root))
              (org-glance-checkpoint--publish path bytes)))
          (org-glance-cache:rebuild clone)
          (should (org-glance-cache:headline clone "older"))
          (should-not (org-glance-cache:headline clone "later"))
          (should-error (org-glance-checkpoint:hydrate clone))
          (should (org-glance-cache:headline clone "older"))
          (should-not (org-glance-cache:headline clone "later")))))))

(ert-deftest org-glance-test:checkpoint-selection-reuses-authority ()
  "Exact and tail selection inspect each unchanged source once across writers."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "older" "* Source"))
    (org-glance-cache:refresh graph)
    (dolist (writer '("first" "second" "third"))
      (org-glance-checkpoint:seal graph writer))
    (let ((payload (org-glance-graph:content-path graph "older"))
          (digest (symbol-function 'org-glance-cache--file-digest))
          (authority (symbol-function 'org-glance-checkpoint--authority-paths))
          samples)
      (dolist (kind '(exact tail))
        (when (eq kind 'tail)
          (org-glance-graph:add graph (org-glance-test:headline "newer" "* Tail")))
        (let ((scans 0) (hashes 0))
          (cl-letf (((symbol-function 'org-glance-checkpoint--authority-paths)
                     (lambda (&rest args) (cl-incf scans) (apply authority args)))
                    ((symbol-function 'org-glance-cache--file-digest)
                     (lambda (path &rest args)
                       (when (equal path payload) (cl-incf hashes))
                       (apply digest path args))))
            (should (eq kind (car (org-glance-checkpoint--select graph)))))
          (push (list kind scans hashes) samples)))
      (should (equal (nreverse samples) '((exact 1 1) (tail 1 1)))))))

(ert-deftest org-glance-test:checkpoint-translates-each-payload-path-once ()
  "A repeated portable payload has one physical row-path check per operation."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "older" "* Source"))
    (org-glance-cache:refresh graph)
    (let ((payload (org-glance-graph:content-path graph "older"))
          (root (directory-file-name (org-glance-graph:data-path graph)))
          (contains (symbol-function 'file-in-directory-p))
          (count 0) sealed hydrated)
      (cl-letf (((symbol-function 'file-in-directory-p)
                 (lambda (path directory)
                   (when (and (equal path payload)
                              (equal root (directory-file-name directory)))
                     (cl-incf count))
                   (funcall contains path directory))))
        (org-glance-checkpoint:seal graph "writer")
        (setq sealed count count 0)
        (org-glance-test:delete-shared-cache graph)
        (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
        (setq hydrated count))
      (should (equal "Source" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "older"))))
      (should (<= sealed 1))
      (should (<= hydrated 1)))))

(ert-deftest org-glance-test:checkpoint-seal-and-exact-hydrate-roundtrip ()
  "A sealed projection reconstructs the exact searchable result."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "abdata.org" "* TODO Portable :work:"))
    (let ((dir (org-glance-graph:headline-data-path graph "abdata.org")))
      (dolist (stage '(".version-pending" "unpublished.tmp"))
        (org-glance-test:write (f-join dir "versions" stage "data.org") "* Unpublished")
        (org-glance-test:write (f-join dir "versions" stage "meta.json") "{}")))
    (org-glance-cache:refresh graph)
    (let* ((before (org-glance-cache:authority graph))
           (sealed (org-glance-checkpoint:seal graph "test-writer"))
           (descriptor (plist-get sealed :descriptor))
           (object (plist-get sealed :object)))
      (should (file-exists-p descriptor))
      (should (file-exists-p object))
      (should (string-match-p
               "/checkpoints/descriptors/[0-9a-f][0-9a-f]/[0-9a-f]\\{64\\}\\.json\\'"
               descriptor))
      (should (string-match-p
               "/checkpoints/objects/[0-9a-f][0-9a-f]/[0-9a-f]\\{64\\}\\.pack\\.gz\\'"
               object))
      (let* ((body (org-glance-checkpoint--decode
                    (org-glance-checkpoint--read-bytes descriptor)))
             (artifact (plist-get body :artifact)))
        (should (equal "gzip" (plist-get artifact :codec)))
        (should (< (plist-get artifact :bytes)
                   (plist-get artifact :logicalBytes))))
      (org-glance-test:delete-shared-cache graph)
      (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
      (should (equal before (org-glance-cache:authority graph)))
      (let ((dir (org-glance-graph:headline-data-path graph "peer")))
        (org-glance-version:write-snapshot
         dir "peer" nil "peer" (org-glance-test:org-with-id "* Peer" "peer"))
        (cl-letf (((symbol-function 'org-glance-cache--inventory-proof-current-p) #'always))
          (let ((err (should-error (org-glance-checkpoint:seal graph "stale-observation")))
                (path (file-relative-name (file-name-as-directory dir)
                                          (org-glance-graph:directory graph))))
            (should (string-prefix-p (format org-glance-checkpoint--missing-authority-format path)
                                     (error-message-string err)))))))))

(ert-deftest org-glance-test:checkpoint-omits-local-families ()
  "A sealed artifact carries only the portable family projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "away" "* Portable witness"))
    (let ((dir (f-join (org-glance-graph:local-data-path graph) "lo" "cal-witness")))
      (org-glance-version:write-snapshot
       dir "local-witness" nil "glance"
       (org-glance-test:org-with-id "* Local title witness" "local-witness"
                                    "[[glance:away][Portable]]")))
    (let ((staging (f-join (org-glance-graph:local-data-path graph) "aw" "ay" "versions")))
      (make-directory (f-join staging ".version-pending") t)
      (make-directory (f-join staging "unpublished.tmp")))
    (org-glance-cache:reconcile-inventory graph t)
    (let* ((sealed (org-glance-checkpoint:seal graph "test-writer"))
           (bytes (org-glance-checkpoint--decompress
                   (org-glance-checkpoint--read-bytes (plist-get sealed :object)))))
      (let* ((tables (plist-get (org-glance-checkpoint--decode bytes) :tables))
             (events (cl-find "headline_event" tables
                              :key (lambda (table) (plist-get table :name)) :test #'equal)))
        (should (equal '("away") (mapcar #'car (plist-get events :rows)))))
      (should (string-match-p "Portable witness" bytes))
      (should-not (string-match-p "local-witness\\|Local title witness\\|\\.org-glance/local/" bytes))
      (let ((incoming (org-glance-cache:incoming-relations graph "away")))
        (should (assoc "local-witness" incoming))
        (org-glance-checkpoint:hydrate graph)
        (should (equal incoming (org-glance-cache:incoming-relations graph "away")))))))

(ert-deftest org-glance-test:checkpoint-refusal-preserves-live-cache ()
  "Corrupt checkpoint bytes never replace the current projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "preserved" "* Preserved"))
    (org-glance-cache:refresh graph)
    (let* ((before (org-glance-cache:authority graph))
           (sealed (org-glance-checkpoint:seal graph "test-writer"))
           (object (plist-get sealed :object)))
      (with-temp-buffer
        (insert "corrupt")
        (write-region nil nil object nil 'silent))
      (should-error (org-glance-checkpoint:hydrate graph) :type 'error)
      (should (equal before (org-glance-cache:authority graph)))
      (should-not
       (directory-files (org-glance-graph:cache-path graph) nil
                        "\\`.checkpoint-stage-")))))

(ert-deftest org-glance-test:checkpoint-row-count-is-checked-before-publication ()
  "An invalid artifact row count leaves the complete live projection intact."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "count" "* Preserved"))
    (let* ((before (org-glance-cache:authority graph))
           (artifact (org-glance-checkpoint--artifact graph)))
      (should-error
       (org-glance-checkpoint--hydrate-staged
        graph (org-glance-checkpoint--decode (plist-get artifact :bytes))
        (1+ (plist-get artifact :rows)))
       :type 'error)
      (should (equal before (org-glance-cache:authority graph))))))

(ert-deftest org-glance-test:checkpoint-hydration-does-not-touch-glance-cache ()
  "A held Glance writer stays independent of org-glance checkpoint hydration."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "owned" "* Owned"))
    (org-glance-cache:refresh graph)
    (org-glance-checkpoint:seal graph "test-writer")
    (let ((peer (sqlite-open (org-glance-graph:cache-file
                             graph "glance-index.sqlite3"))))
      (unwind-protect
          (progn
            (sqlite-execute peer "CREATE TABLE sentinel(value TEXT)")
            (sqlite-execute peer "INSERT INTO sentinel VALUES('Glance generation')")
            (sqlite-execute peer "BEGIN IMMEDIATE")
            (sqlite-execute peer "UPDATE sentinel SET value='uncommitted Glance generation'")
            (org-glance-checkpoint:hydrate graph)
            (should (equal '(("uncommitted Glance generation"))
                           (sqlite-select peer "SELECT value FROM sentinel")))
            (should (equal "Owned" (org-glance-headline-metadata:title
                                    (org-glance-cache:headline graph "owned")))))
        (sqlite-rollback peer)
        (sqlite-close peer)))))

(ert-deftest org-glance-test:checkpoint-refuses-a-commit-during-artifact-hydration ()
  "A peer commit while decoding the stage survives the rejected publication."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                          (org-glance-test:headline "race" "* Before"))
    (org-glance-cache:refresh graph)
    (org-glance-checkpoint:seal graph "test-writer")
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (let ((hydrate (symbol-function 'org-glance-checkpoint--hydrate-artifact)))
        (cl-letf (((symbol-function 'org-glance-checkpoint--hydrate-artifact)
                   (lambda (&rest args)
                     (sqlite-execute writer "UPDATE headline SET title='Peer commit'")
                     (apply hydrate args))))
          (should-error (org-glance-checkpoint:hydrate graph) :type 'error))
        (should (equal '(("Peer commit"))
                       (sqlite-select writer "SELECT title FROM headline")))))))

(ert-deftest org-glance-test:checkpoint-refuses-loss-of-admitted-events ()
  "An older self-consistent artifact cannot erase a newer admitted family."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "old" "* Older"))
    (let* ((artifact (org-glance-checkpoint--artifact graph))
           (decoded (org-glance-checkpoint--decode (plist-get artifact :bytes))))
      (org-glance-graph:add graph (org-glance-test:headline "new" "* Newer"))
      (let ((before (org-glance-cache:authority graph)))
        (should-error (org-glance-checkpoint--hydrate-staged
                       graph decoded (plist-get artifact :rows)) :type 'error)
        (should (equal before (org-glance-cache:authority graph)))))))

(ert-deftest org-glance-test:cold-open-hydrates-before-background-refresh ()
  "A missing local cache is usable from an exact checkpoint during open."
  (with-temp-directory dir
    (let* ((graph (org-glance-graph dir))
           (directory (org-glance-graph:directory graph)))
      (org-glance-graph:add graph
        (org-glance-test:headline "startup" "* TODO Startup"))
      (org-glance-cache:refresh graph)
      (let ((before (org-glance-cache:authority graph))
            (queued 0))
        (org-glance-checkpoint:seal graph "test-writer")
        (org-glance-test:delete-shared-cache graph)
        (remhash directory org-glance-graph:list)
        (let ((org-glance-cache--refresh-synchronously nil))
          (cl-letf (((symbol-function 'org-glance-cache:refresh-async)
                     (lambda (&rest _) (cl-incf queued))))
            (setq graph (org-glance-graph dir))))
        (should (= 1 queued))
        (should (equal before (org-glance-cache:authority graph)))))))

(ert-deftest org-glance-test:checkpoint-hydrates-an-append-only-family-tail ()
  "A sealed base plus immutable event tail reaches the current projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "tail" "* TODO Before"))
    (org-glance-cache:refresh graph)
    (org-glance-checkpoint:seal graph "test-writer")
    (org-glance-graph:add graph
      (org-glance-test:headline "tail" "* DONE After"))
    (let ((expected (org-glance-cache:authority graph)))
      (org-glance-test:delete-shared-cache graph)
      (should (eq 'tail (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
      (should (equal expected (org-glance-cache:authority graph))))))

(ert-deftest org-glance-test:ordinary-writes-never-publish-checkpoints ()
  "Only the explicit seal command writes the tracked checkpoint set."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "quiet" "* TODO Quiet"))
    (org-glance-cache:refresh graph)
    (let* ((sealed (org-glance-checkpoint:seal graph "test-writer"))
           (descriptor (plist-get sealed :descriptor))
           (object (plist-get sealed :object))
           (descriptor-bytes (org-glance-checkpoint--read-bytes descriptor))
           (object-bytes (org-glance-checkpoint--read-bytes object)))
      (org-glance-graph:add graph
        (org-glance-test:headline "quiet" "* DONE Changed"))
      (should (equal descriptor-bytes
                     (org-glance-checkpoint--read-bytes descriptor)))
      (should (equal object-bytes
                     (org-glance-checkpoint--read-bytes object)))
      (should (= 1 (length (org-glance-checkpoint--descriptors graph)))))))

(ert-deftest org-glance-test:checkpoint-prepublish-failure-preserves-live-cache ()
  "A failure after staged validation leaves the prior cache readable."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "atomic" "* Atomic"))
    (org-glance-cache:refresh graph)
    (org-glance-checkpoint:seal graph "test-writer")
    (let ((before (org-glance-checkpoint--read-bytes
                   (org-glance-cache:path graph)))
          (org-glance-checkpoint--publication-hook
           (lambda () (error "simulated checkpoint publication failure"))))
      (should-error (org-glance-checkpoint:hydrate graph) :type 'error)
      (let* ((path (org-glance-graph:content-path graph "atomic"))
             (org-glance-checkpoint--publication-hook
              (lambda ()
                (org-glance--atomic-write
                 path (org-glance-test:org-with-id "* Peer replacement" "atomic")))))
        (should (equal org-glance-checkpoint--sources-changed-message
                       (error-message-string (should-error (org-glance-checkpoint:hydrate graph))))))
      (should (equal before
                     (org-glance-checkpoint--read-bytes
                      (org-glance-cache:path graph))))
      (should-not
       (directory-files (org-glance-graph:cache-path graph) nil
                        "\\`.checkpoint-stage-")))))

(ert-deftest org-glance-test:checkpoint-refuses-changed-effective-configuration ()
  "A configuration change invalidates a sealed projection."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "configured" "* Configured :work:"))
    (org-glance-cache:refresh graph)
    (org-glance-checkpoint:seal graph "test-writer")
    (org-glance-test:write
     (org-glance-config-file:path (org-glance-graph:directory graph))
     "{\"format\":1,\"todoCycles\":[{\"active\":[\"NEXT\"],\"inactive\":[\"DONE\"]}]}")
    (should-error (org-glance-checkpoint:hydrate graph) :type 'error)))

(ert-deftest org-glance-test:checkpoint-shared-user-configuration ()
  "Seal with user configuration and admit identical bytes at a new location."
  (with-temp-directory xdg
    (with-temp-directory org-glance-directory
      (let ((process-environment (copy-sequence process-environment))
            (org-glance-graph nil))
        (setenv "GLANCE_CONFIG_FILE" nil)
        (setenv "XDG_CONFIG_HOME" xdg)
        (org-glance-init)
        (let* ((graph org-glance-graph)
               (config (expand-file-name "glance/config.json" xdg))
               (other (expand-file-name "other.json" xdg)))
          (org-glance-graph:add graph
            (org-glance-test:headline "user-config" "* Shared configuration"))
          (org-glance-cache:refresh graph)
          (let* ((seal (org-glance-checkpoint:seal graph "test-writer"))
                 (body (org-glance-checkpoint--decode
                        (org-glance-checkpoint--read-bytes
                         (plist-get seal :descriptor))))
                 (files (plist-get (plist-get body :source) :files)))
            (should files)
            (dolist (entry files)
              (let ((path (plist-get entry :path)))
                (should-not (file-name-absolute-p path))
                (should (file-in-directory-p
                         (expand-file-name path org-glance-directory)
                         org-glance-directory)))))
          (copy-file config other)
          (setenv "GLANCE_CONFIG_FILE" other)
          (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))
          (org-glance-test:write other "{\"format\":1,\"todoCycles\":[]}\n")
          (should-error (org-glance-checkpoint:hydrate graph))
          (delete-file other)
          (make-symbolic-link config other)
          (should-error (org-glance-checkpoint:seal graph "test-writer"))
          (should-error (org-glance-checkpoint:hydrate graph)))))))

(ert-deftest org-glance-test:checkpoint-config-change-before-publication ()
  "Refuse a staged checkpoint after a concurrent shared configuration change."
  (with-temp-directory config-dir
    (let* ((process-environment (copy-sequence process-environment))
           (config (expand-file-name "config.json" config-dir)))
      (setenv "GLANCE_CONFIG_FILE" config)
      (org-glance-test:write config "{\"format\":1}\n")
      (org-glance-test:with-graph graph
        (org-glance-graph:add graph
          (org-glance-test:headline "concurrent" "* Concurrent"))
        (org-glance-cache:refresh graph)
        (let* ((sealed (org-glance-checkpoint:seal graph "test-writer"))
               (object (plist-get sealed :object))
               (read-bytes (symbol-function 'org-glance-checkpoint--read-bytes))
               (changed nil))
          (cl-letf (((symbol-function 'org-glance-checkpoint--read-bytes)
                     (lambda (path)
                       (when (equal path object)
                         (org-glance-test:write config "{\"format\":1,\"todoCycles\":[]}\n")
                         (org-glance-config:refresh graph)
                         (setq changed t))
                       (funcall read-bytes path))))
            (should-error (org-glance-checkpoint:hydrate graph))
            (should changed)))))))

(ert-deftest org-glance-test:checkpoint-seal-requires-current-configuration ()
  "Refuse to label a cached projection with a newer configuration revision."
  (with-temp-directory config-dir
    (let* ((process-environment (copy-sequence process-environment))
           (config (expand-file-name "config.json" config-dir)))
      (setenv "GLANCE_CONFIG_FILE" config)
      (org-glance-test:write config "{\"format\":1}\n")
      (org-glance-test:with-graph graph
        (org-glance-graph:add graph
          (org-glance-test:headline "stale" "* NEXT Seal"))
        (org-glance-cache:refresh graph)
        (org-glance-test:write
         config "{\"format\":1,\"todoCycles\":[{\"active\":[\"NEXT\"],\"inactive\":[\"DONE\"]}]}\n")
        (should-error (org-glance-checkpoint:seal graph "test-writer"))
        (should-not (org-glance-checkpoint--descriptors graph))
        (org-glance-config:refresh graph)
        (org-glance-cache:refresh graph)
        (org-glance-checkpoint:seal graph "test-writer")
        (should (eq 'exact (plist-get (org-glance-checkpoint:hydrate graph) :kind)))))))

;;; test-checkpoint.el ends here

(defun org-glance-test--checkpoint-recovery-receipt (enabled)
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "abc" "* Original"))
    (let ((file (org-glance-graph:content-path graph "abc")))
      (org-glance--atomic-write file (org-glance-test:org-with-id "* Recovery" "abc"))
      (let ((org-glance-cache-classify-on-read enabled)) (org-glance-cache:rebuild graph))
      (let ((org-glance-cache-classify-on-read (not enabled)))
        (should (org-glance-checkpoint:seal graph "test-writer"))))))
(ert-deftest org-glance-test:checkpoint-recovery-seals-stored-heading-receipt () (org-glance-test--checkpoint-recovery-receipt t))
(ert-deftest org-glance-test:checkpoint-recovery-seals-without-heading-receipt () (org-glance-test--checkpoint-recovery-receipt nil))
