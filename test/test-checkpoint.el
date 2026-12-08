;;; test-checkpoint.el --- Portable checkpoint tests  -*- lexical-binding: t; -*-

(require 'org-glance-checkpoint)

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
      (let ((verified (org-glance-cache:checkpoint-source-paths graph))
            (dir (org-glance-graph:headline-data-path graph "peer")))
        (org-glance-version:write-snapshot
         dir "peer" nil "peer" (org-glance-test:org-with-id "* Peer" "peer"))
        (cl-letf (((symbol-function 'org-glance-cache:checkpoint-source-paths)
                   (lambda (_) verified)))
          (should-error (org-glance-checkpoint:seal graph "stale-observation")))))))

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
    (let ((writer (sqlite-open (org-glance-cache:path graph)))
          (hydrate (symbol-function 'org-glance-checkpoint--hydrate-artifact)))
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'org-glance-checkpoint--hydrate-artifact)
                       (lambda (&rest args)
                         (sqlite-execute writer "UPDATE headline SET title='Peer commit'")
                         (apply hydrate args))))
              (should-error (org-glance-checkpoint:hydrate graph) :type 'error))
            (should (equal '(("Peer commit"))
                           (sqlite-select writer "SELECT title FROM headline"))))
        (sqlite-close writer)))))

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
