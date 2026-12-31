;;; test-migrate.el --- Tests for legacy v1 metadata migration  -*- lexical-binding: t -*-

(require 'test-helpers)

(ert-deftest org-glance-test:family-case-retry-migration ()
  "Retrying a migration must not publish the same bytes under a second owner."
  (dolist (residue '("data.org" "versions/.version-legacy-retry/data.org"))
    (org-glance-test:with-graph graph
      (let* ((id "Article")
             (dir (f-join (org-glance-graph:data-path graph) "ar" "ticle"))
             (doc (org-glance-test:org-with-id "* First" id)))
        (org-glance-test:write (f-join dir "data.org") doc)
        (org-glance-version:migrate-legacy dir id)
        (let ((inventory (org-glance-version:inventory dir)))
          (org-glance-test:write (f-join dir residue) doc)
          (org-glance-graph:migrate-versions graph)
          (should (equal inventory (org-glance-version:inventory dir)))
          (should-not (file-exists-p (f-join dir residue)))
          (should (equal doc (org-glance-graph:get-content graph id))))))))

(ert-deftest org-glance-test:family-case-warm-legacy-conflict ()
  "A warm census cannot ignore a conflicting legacy-only directory."
  (org-glance-test:with-graph graph
    (let* ((data (org-glance-graph:data-path graph))
           (id "abMixed")
           (dir (f-join data "ab" "mixed"))
           (other (if (file-name-case-insensitive-p data)
                      (org-glance-graph:local-data-path graph)
                    data)))
      (org-glance-version:write-snapshot
       dir id nil "glance" (org-glance-test:org-with-id "* First" id))
      (org-glance-cache:rebuild graph)
      (org-glance-test:write (f-join other "ab" "Mixed" "data.org")
                             (org-glance-test:org-with-id "* Other" id))
      (should-error (org-glance-cache:refresh graph))
      (should (equal "First" (org-glance-headline-metadata:title
                              (org-glance-graph:live-meta graph id)))))))

(ert-deftest org-glance-test:family-case-fresh-migration ()
  "Both clients derive the same immutable root from a legacy Headline."
  (org-glance-test:with-graph graph
    (let* ((dir (f-join (org-glance-graph:data-path graph) "ar" "ticle-case"))
           (doc (org-glance-test:org-with-id "* Alpha" "Article-case")))
      (org-glance-test:write (f-join dir "data.org") doc)
      (should (equal doc (org-glance-graph:get-content graph "article-case")))
      (should (= 1 (org-glance-graph:migrate-versions graph)))
      (let* ((file (f-join (org-glance-graph:directory graph)
                           ".org-glance" "cache-epoch.json"))
             (bytes (f-read-text file 'utf-8))
             (request (json-parse-string bytes :object-type 'alist)))
        (should (equal 1 (alist-get 'version request)))
        (should (stringp (alist-get 'epoch request)))
        (should (equal "migration" (alist-get 'reason request)))
        (should (= 0 (org-glance-graph:migrate-versions graph)))
        (should (equal bytes (f-read-text file 'utf-8))))
      ;; Glance migrate-versions on this exact document and directory.
      (should (equal '("bc904d06-6d8d-56b0-b222-8042db856ba9")
                     (org-glance-version:inventory dir)))
      (should (equal doc (org-glance-graph:get-content graph "Article-case")))
      (should-not (org-glance-graph:get-content graph "article-case")))))

(ert-deftest org-glance-test:status-partial-version-migration ()
  "Report recovery instructions after quitting between two family conversions."
  (org-glance-test:with-graph graph
    (let ((migrate (symbol-function 'org-glance-graph--migrate-family))
          converted recovery)
      (dolist (id '("first" "second"))
        (org-glance-test:write (f-join (org-glance-graph:headline-data-path graph id) "data.org")
                               (org-glance-test:org-with-id "* Legacy" id)))
      (cl-letf (((symbol-function 'org-glance-graph--migrate-family)
                 (lambda (&rest args)
                   (when converted (signal 'quit nil))
                   (setq converted (apply migrate args))))
                ((symbol-function 'message)
                 (lambda (format &rest args)
                   (when-let* ((text (and format (apply #'format format args)))
                               ((string-search "glance cache invalidate" text)))
                     (setq recovery text)))))
        (should (condition-case nil (progn (org-glance-migrate-versions dir) nil)
                  (quit t))))
      (should converted)
      (should-not (file-exists-p (org-glance-graph--cache-epoch-path graph)))
      (should (and recovery (string-search (org-glance-graph:directory graph) recovery)))
      (should (= 1 (org-glance-migrate-versions dir)))
      (let* ((root (org-glance-graph:directory graph))
             (jobs (org-glance-job:recent root)))
        (should-not (org-glance-job:active root))
        (should (equal '(complete cancelled) (mapcar #'org-glance-job-outcome jobs)))
        (dolist (job jobs)
          (should (eq 'version-migration (org-glance-job-kind job)))
          (should (= 1 (plist-get (org-glance-job-counters job) :families))))))))

(cl-defun org-glance-test--refuse-root-migration (heading &key child)
  "Refuse a malformed HEADING even when a valid CHILD follows."
  (org-glance-test:with-graph graph
    (let* ((dir (f-join (org-glance-graph:data-path graph) "ar" "ticle"))
           (file (f-join dir "data.org"))
           (doc (org-glance-test:org-with-id
                 heading "Article" (and child (org-glance-test:org-with-id "** Child" "article")))))
      (org-glance-test:write file doc)
      (should-error (org-glance-graph:migrate-versions graph))
      (should (equal doc (f-read-text file 'utf-8)))
      (should-not (org-glance-version:inventory dir)))))

(ert-deftest org-glance-test:malformed-root-migration ()
  (org-glance-test--refuse-root-migration "*\u00a0 Root" :child t))

(ert-deftest org-glance-test:malformed-root-migration-tab-drawer ()
  (org-glance-test--refuse-root-migration "*\t"))

(ert-deftest org-glance-test:malformed-root-migration-tab-child ()
  (org-glance-test--refuse-root-migration "*\t" :child t))

(ert-deftest org-glance-test:family-case-migration-without-id ()
  "A legacy document without an ID keeps the directory spelling."
  (org-glance-test:with-graph graph
    (let ((dir (f-join (org-glance-graph:data-path graph) "Ar" "ticle-case")))
      (org-glance-test:write (f-join dir "data.org") "* Alpha\n")
      (should (= 1 (org-glance-graph:migrate-versions graph)))
      (should (equal "* Alpha\n" (org-glance-graph:get-content graph "Article-case"))))))

(ert-deftest org-glance-test:family-case-migration-unrelated-id ()
  "An unrelated ID cannot be published under the directory spelling."
  (org-glance-test:with-graph graph
    (let* ((dir (f-join (org-glance-graph:data-path graph) "ar" "ticle-case"))
           (doc (org-glance-test:org-with-id "* Alpha" "Other"))
           (file (f-join dir "data.org")))
      (org-glance-test:write file doc)
      (should-error (org-glance-graph:migrate-versions graph))
      (should-not (file-exists-p (f-join (org-glance-graph:directory graph)
                                         ".org-glance" "cache-epoch.json")))
      (should (equal doc (f-read-text file 'utf-8)))
      (should-not (org-glance-version:inventory dir)))))

(ert-deftest org-glance-test:family-case-invalid-migration-history ()
  "An unreadable, unsupported or foreign event cannot authorize conversion."
  (dolist (existing '(foreign corrupt unsupported))
    (org-glance-test:with-graph graph
      (let* ((dir (org-glance-graph:headline-data-path graph "article"))
             (doc (org-glance-test:org-with-id "* First" "article"))
             (legacy (f-join dir "data.org"))
             (snapshot (org-glance-version:write-snapshot
                        dir "other" nil "glance"
                        (org-glance-test:org-with-id "* Other" "other")))
             (meta (f-join (org-glance-version:directory snapshot) "meta.json")))
        (pcase existing
          ('corrupt (org-glance-test:write meta "{"))
          ('unsupported (org-glance-test:write meta "{\"version\":3}")))
        (org-glance-test:write legacy doc)
        (should-error (org-glance-graph:migrate-versions graph))
        (should (equal doc (f-read-text legacy 'utf-8)))
        (should (equal (list (org-glance-version:id snapshot))
                       (org-glance-version:inventory dir)))))))

(ert-deftest org-glance-test:family-case-recovery-with-new-legacy-file ()
  "Recovery must not publish a concurrent replacement under the claim's ID."
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-graph:headline-data-path graph "article"))
           (claim (f-join dir "versions" ".version-legacy-retry" "data.org"))
           (legacy (f-join dir "data.org"))
           (replacement (org-glance-test:org-with-id "* Changed" "Other"))
           (migrate (symbol-function 'org-glance-version:migrate-legacy)))
      (org-glance-test:write claim (org-glance-test:org-with-id "* First" "article"))
      (cl-letf (((symbol-function 'org-glance-version:migrate-legacy)
                 (lambda (&rest args)
                   (org-glance-test:write legacy replacement)
                   (apply migrate args))))
        ;; Either refuse or recover the original claim alone.
        (condition-case nil (org-glance-graph:migrate-versions graph)
          (user-error nil)
          (org-glance-version-migration-pending nil)))
      (should (equal replacement (f-read-text legacy 'utf-8)))
      (should-not (file-exists-p
                   (org-glance-version:path
                    dir (org-glance-version:legacy-id
                         "article" (secure-hash 'sha256 replacement))))))))

(ert-deftest org-glance-test:migrate-detect ()
  "Legacy .metadata.el files are detected; backed-up .bak files are not."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "foo" "foo.metadata.el") "#s(hash-table)")
    (org-glance-test:write (f-join dir "bar" "bar.metadata.el.bak") "#s(hash-table)")
    (let ((found (org-glance-legacy-metadata-files dir)))
      (should (= 1 (length found)))
      (should (s-ends-with? "foo.metadata.el" (car found))))))

(ert-deftest org-glance-test:migrate-detect-uses-exact-git-inventory ()
  "Git discovery includes tracked, untracked, and ignored legacy metadata."
  (skip-unless (executable-find "git"))
  (with-temp-directory dir
    (let ((tracked (f-join dir "tracked.metadata.el"))
          (untracked (f-join dir "nested" "untracked.metadata.el"))
          (ignored (f-join dir "ignored.metadata.el")))
      (org-glance-test:write (f-join dir ".gitignore") "ignored.metadata.el\n")
      (dolist (file (list tracked untracked ignored))
        (org-glance-test:write file "#s(hash-table)"))
      (let ((default-directory dir))
        (should (= 0 (process-file "git" nil nil nil "init" "-q")))
        (should (= 0 (process-file "git" nil nil nil "add"
                                   ".gitignore" "tracked.metadata.el")))
        (should (= 0 (process-file
                      "git" nil nil nil "-c" "user.name=Benchmark"
                      "-c" "user.email=benchmark@example.invalid"
                      "commit" "-qm" "fixture"))))
      (cl-letf (((symbol-function 'directory-files-recursively)
                 (lambda (&rest _) (error "Git inventory must avoid a tree walk"))))
        (should (equal (sort (list tracked untracked ignored) #'string<)
                       (sort (org-glance-legacy-metadata-files dir) #'string<)))))))

(ert-deftest org-glance-test:migrate ()
  "Migration ingests id-bearing headlines intact and backs up legacy metadata."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "foo" "foo.org")
                           (org-glance-test:org-with-id "* TODO Hello :foo:" "hello-1" "body text"))
    (org-glance-test:write (f-join dir "foo" "foo.metadata.el") "#s(hash-table)")
    (should (= 1 (org-glance-migrate dir)))
    (let* ((graph (org-glance-graph dir))
           (meta (org-glance-graph:get-headline graph "hello-1")))
      (should (org-glance-headline-metadata? meta))
      (should (string= "Hello" (org-glance-headline-metadata:title meta)))
      (should (member "foo" (org-glance-headline-metadata:tag-strings meta)))
      (should (s-contains? "body text" (org-glance-graph:get-content graph "hello-1"))))
    (should (f-exists? (f-join dir "foo" "foo.metadata.el.bak")))
    (should-not (f-exists? (f-join dir "foo" "foo.metadata.el")))
    (should (null (org-glance-legacy-metadata-files dir)))))

(ert-deftest org-glance-test:migrate-skips-overview ()
  "Overview clones (sharing an id) must not override the canonical source."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "foo" "foo.org")
                           (org-glance-test:org-with-id "* TODO Hello :foo:" "hello-1"))
    (org-glance-test:write (f-join dir "foo" "overview.org")
                           "#    -*- mode: org; mode: org-glance-overview -*-\n* DONE Clone :foo:\n:PROPERTIES:\n:ORG_GLANCE_ID: hello-1\n:END:\n")
    (org-glance-migrate dir)
    (let ((meta (org-glance-graph:get-headline (org-glance-graph dir) "hello-1")))
      (should (string= "Hello" (org-glance-headline-metadata:title meta)))
      (should (string= "TODO" (org-glance-headline-metadata:state meta))))))

(ert-deftest org-glance-test:migrate-ignores-idless ()
  "Headlines without ORG_GLANCE_ID are not ingested."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "notes.org") "* just a heading\nno id here\n")
    (should (= 0 (org-glance-migrate dir)))
    (should (null (org-glance-graph:headlines (org-glance-graph dir))))))

(ert-deftest org-glance-test:migrate-skips-failing-file ()
  "A file that errors during ingest is logged and skipped; the rest migrate."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "good.org")
                           (org-glance-test:org-with-id "* TODO Good" "good"))
    (org-glance-test:write (f-join dir "bad.org")
                           (org-glance-test:org-with-id "* TODO Bad" "bad"))
    (org-glance-test:with-failing-ingest "bad"
      (org-glance-migrate dir))
    (let ((graph (org-glance-graph dir)))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "good")))
      (should (null (org-glance-graph:get-headline graph "bad"))))))

(ert-deftest org-glance-test:migrate-idempotent ()
  "A second migration run ingests 0 and appends no duplicate record."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "foo" "foo.org")
                           (org-glance-test:org-with-id "* TODO Hello :foo:" "h1" "body"))
    (should (= 1 (org-glance-migrate dir)))
    (should (= 0 (org-glance-migrate dir)))     ; already migrated -> nothing new
    (should (eq 'no-work (org-glance-job-outcome (car (org-glance-job:recent (f-full (file-truename dir)))))))
    (should (= 1 (length (org-glance-graph:headlines (org-glance-graph dir)))))))

(ert-deftest org-glance-test:status-migration-interrupted ()
  "Release the synchronous reporter on quit and retry the unjournaled source."
  (org-glance-test:with-graph graph
    (dolist (id '("one" "two" "three"))
      (org-glance-test:write (f-join dir (concat id ".org"))
                             (org-glance-test:org-with-id "* Note" id)))
    (let ((root (org-glance-graph:directory graph))
          (ingest (symbol-function 'org-glance-migrate--ingest-file))
          (ingested 0)
          running)
      (cl-letf (((symbol-function 'org-glance-migrate--ingest-file)
                 (lambda (&rest args)
                   (when (= ingested 2)
                     (setq running (org-glance-job:active root))
                     (signal 'quit nil))
                   (prog1 (apply ingest args)
                     (when (= 2 (cl-incf ingested))
                       (setq org-glance-job--sample-at (float-time)))))))
        (should (condition-case nil (progn (org-glance-migrate dir) nil) (quit t))))
      (should-not (org-glance-job:active root))
      (should (eq running (car (org-glance-job:recent root))))
      (should (eq 'cancelled (org-glance-job-outcome running)))
      (should-not (org-glance-job-process running))
      (should (= 2 (hash-table-count (org-glance-migrate--migrated-sources graph))))
      (should (equal 2 (plist-get (org-glance-job-counters running) :headlines)))
      (should (= 1 (org-glance-migrate dir)))
      (should (eq 'complete (org-glance-job-outcome (car (org-glance-job:recent root))))))))

(ert-deftest org-glance-test:migrate-progress-survives-restart ()
  "Journaled progress makes a post-restart run ingest only new sources."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "a.org")
                           (org-glance-test:org-with-id "* TODO A" "a"))
    (should (= 1 (org-glance-migrate dir)))
    (org-glance-test:write (f-join dir "b.org")
                           (org-glance-test:org-with-id "* TODO B" "b"))
    (should (= 1 (org-glance-migrate dir)))     ; only b.org is ingested; a.org skipped
    (let ((graph (org-glance-graph dir)))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "a")))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "b"))))))

(ert-deftest org-glance-test:migrate-keeps-metadata-until-clean-pass ()
  "A skipped source keeps the legacy `.metadata.el' in place.
A later clean run ingests only the remainder, then backs the index up."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "good.org")
                           (org-glance-test:org-with-id "* TODO Good" "good"))
    (org-glance-test:write (f-join dir "bad.org")
                           (org-glance-test:org-with-id "* TODO Bad" "bad"))
    (org-glance-test:write (f-join dir "tag.metadata.el") "#s(hash-table)")
    (org-glance-test:with-failing-ingest "bad"
      (org-glance-migrate dir))
    (should (f-exists? (f-join dir "tag.metadata.el")))
    (let ((job (car (org-glance-job:recent (f-full (file-truename dir))))))
      (should (eq 'partial (org-glance-job-outcome job)))
      (should (eq 'migration (org-glance-job-kind job)))
      (should (equal '(2 1 1)
                     (mapcar (lambda (k) (plist-get (org-glance-job-counters job) k))
                             '(:sources :skipped :headlines)))))
    (should-not (f-exists? (f-join dir "tag.metadata.el.bak")))
    (should (= 1 (org-glance-migrate dir)))     ; only bad.org ingested on resume
    (should (f-exists? (f-join dir "tag.metadata.el.bak")))
    (should-not (f-exists? (f-join dir "tag.metadata.el")))
    (let ((graph (org-glance-graph dir)))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "good")))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "bad"))))))

(ert-deftest org-glance-test:migrate-maybe-warns-never-migrates ()
  "With legacy metadata `migrate-maybe' warns once and returns nil.
It never prompts, migrates or touches the legacy store."
  (with-temp-directory dir
    (org-glance-test:write (f-join dir "foo" "foo.org")
                           (org-glance-test:org-with-id "* TODO Hello" "h1"))
    (org-glance-test:write (f-join dir "foo" "foo.metadata.el") "#s(hash-table)")
    (let ((org-glance-migrate--warned nil)
          (warnings 0))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (error "must not prompt")))
                ((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (should (null (org-glance-migrate-maybe dir)))
        (should (null (org-glance-migrate-maybe dir)))
        (should (= 1 warnings))))
    (should (f-exists? (f-join dir "foo" "foo.metadata.el")))
    (should-not (f-exists? (f-join dir "foo" "foo.metadata.el.bak")))
    (should (null (org-glance-graph:get-headline (org-glance-graph dir) "h1")))))

(ert-deftest org-glance-test:migrate-maybe-no-legacy-noop ()
  "Without legacy metadata `migrate-maybe' never warns, prompts or errors."
  (with-temp-directory dir
    (let ((org-glance-migrate--warned nil))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (error "should not prompt without legacy metadata")))
                ((symbol-function 'display-warning)
                 (lambda (&rest _) (error "should not warn without legacy metadata"))))
        (should (null (org-glance-migrate-maybe dir)))))))

(provide 'test-migrate)
;;; test-migrate.el ends here
