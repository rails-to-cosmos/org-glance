;;; test-version.el --- Immutable version contract tests  -*- lexical-binding: t -*-

(require 'test-helpers)
(require 'org-glance-version)

(defconst org-glance-test--peer-message-seal
  "4e65709ee60dd11ef83fd54cd8a29807c766440c12f8b0e70db8624567d8c8f4")

(defun org-glance-test--peer-message (heading body)
  (concat heading "\n:PROPERTIES:\n:ORG_GLANCE_ID: sealed-peer\n"
          ":ORG_GLANCE_CREATION_TIME: [2026-11-26 Thu 10:00]\n:AUTHOR: you\n"
          ":ORG_GLANCE_SENT: 2026-11-26T09:00:00.125Z\n:TO: team\n"
          ":SCHEMA: converse@1\n:END:\n"
          "[[glance:peer-thread?kind=in][Conversation]]\n" body "\n"))

(defun org-glance-test--peer-message-root (graph seal)
  (let* ((id "sealed-peer")
         (dir (org-glance-graph:headline-data-path graph id))
         (version "019a0000-0000-7000-8000-000000000001")
         (doc (org-glance-test--peer-message "* Peer message :dispatch:" "Original.")))
    (org-glance-test--write-family-event
     dir version
     (append (list :version 2 :event "snapshot-published" :headline id
                   :id version :parents [] :contentSha256 (secure-hash 'sha256 doc)
                   :created "2026-11-26T09:00:00.125Z" :producer "glance")
             (when seal (list :messageSealSha256 seal)))
     doc)
    dir))

(defun org-glance-test--peer-message-refusal (seal candidate)
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-test--peer-message-root graph seal))
           (before (org-glance-version:inventory dir))
           (root (org-glance-version:path dir (car before)))
           (files (mapcar (lambda (name) (f-join root name)) '("data.org" "meta.json")))
           (bytes (mapcar #'f-read-bytes files)))
      (should-error (org-glance-graph:put-content graph (org-glance-headline--from-string candidate)))
      (should (equal before (org-glance-version:inventory dir)))
      (should (equal bytes (mapcar #'f-read-bytes files))))))

(ert-deftest org-glance-test:family-case-published-legacy-root ()
  "An identical legacy file does not create another owner after publication."
  (org-glance-test:with-graph graph
    (let* ((id "Article")
           (dir (f-join (org-glance-graph:data-path graph) "ar" "ticle"))
           (legacy (f-join dir "data.org"))
           (doc (org-glance-test:org-with-id "* First" id)))
      (org-glance-test:write legacy doc)
      (org-glance-version:migrate-legacy dir id)
      (org-glance-test:write legacy doc)
      (org-glance-cache:rebuild graph)
      (should (equal dir (org-glance-graph:headline-data-path graph id)))
      (should (equal (list id) (mapcar #'org-glance-headline-metadata:id
                                       (org-glance-graph:headlines graph))))
      (should-not (org-glance-graph:get-content graph "article"))
      (should (equal doc (f-read-text legacy 'utf-8)))
      (org-glance-test:write legacy (org-glance-test:org-with-id "* Other" "article"))
      (should-error (org-glance-cache:rebuild graph)))))

(ert-deftest org-glance-test:peer-message-refuses-content-write ()
  (org-glance-test--peer-message-refusal
   org-glance-test--peer-message-seal
   (org-glance-test--peer-message "* Peer message :dispatch:" "Changed.")))

(ert-deftest org-glance-test:peer-message-invalid-evidence-refuses-publication ()
  (dolist (seal (list "malformed" (make-string 64 ?0)))
    (org-glance-test--peer-message-refusal
     seal (org-glance-test--peer-message "* Peer message :renamed:" "Original."))))

(ert-deftest org-glance-test:peer-message-preserves-seal-on-metadata-change ()
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-test--peer-message-root graph org-glance-test--peer-message-seal))
           (retagged (org-glance-test--peer-message "* TODO Peer message :renamed:" "Original."))
           (file (org-glance-graph:put-content graph (org-glance-headline--from-string retagged)))
           (metadata (f-join (file-name-directory file) "meta.json"))
           (envelope (json-parse-string (f-read-text metadata 'utf-8) :object-type 'plist)))
      (should (equal (org-glance-version:inventory dir)
                     (sort (list "019a0000-0000-7000-8000-000000000001"
                                 (plist-get envelope :id)) #'string<)))
      (should (equal org-glance-test--peer-message-seal (plist-get envelope :messageSealSha256)))
      (should (equal retagged (f-read-text file 'utf-8))))))

(ert-deftest org-glance-test:peer-message-unsealed-family-remains-editable ()
  (org-glance-test:with-graph graph
    (org-glance-test--peer-message-root graph nil)
    (let* ((changed (org-glance-test--peer-message "* Peer message :dispatch:" "Changed."))
           (file (org-glance-graph:put-content graph (org-glance-headline--from-string changed))))
      (should (equal changed (f-read-text file 'utf-8))))))

(ert-deftest org-glance-test:new-family-inventory-avoids-path-resolution ()
  "Read new family inventories without resolving their parent paths again."
  (with-temp-directory root
    (let ((families (mapcar (lambda (id) (expand-file-name id root))
                            '("data/ab" "data/ab/long-id")))
          (resolve (symbol-function 'file-truename))
          (calls 0))
      (make-directory (car (last families)) t)
      (cl-letf (((symbol-function 'file-truename)
                 (lambda (&rest args)
                   (cl-incf calls)
                   (apply resolve args))))
        (dolist (family families)
          (should-not (org-glance-version:inventory family))))
      (should (zerop calls)))))

(ert-deftest org-glance-test:version-snapshot-roundtrip ()
  (with-temp-directory dir
    (let* ((doc "* TODO Alpha\n")
           (version (org-glance-version:write-snapshot dir "alpha" nil "org-glance" doc))
           (read (car (org-glance-version:read dir "alpha"))))
      (should (equal 'snapshot (org-glance-version:kind read)))
      (should (= 2 (org-glance-version:schema version)))
      (let ((raw (json-parse-string
                  (f-read-text (f-join (org-glance-version:directory version)
                                       "meta.json") 'utf-8)
                  :object-type 'plist)))
        (should (equal "snapshot-published" (plist-get raw :event)))
        (should-not (plist-member raw :kind)))
      (should (equal (secure-hash 'sha256 doc)
                     (org-glance-version:content-sha256 read)))
      (should (equal ?7 (aref (org-glance-version:id read) 14)))
      (should (equal doc (f-read-text
                          (org-glance-version:data-file
                           dir (org-glance-version:id version)) 'utf-8))))))

(ert-deftest org-glance-test:version-concurrent-leaves ()
  (with-temp-directory dir
    (let* ((root (org-glance-version:write-snapshot dir "alpha" nil "org-glance" "root"))
           (parent (list (org-glance-version:id root)))
           (left (org-glance-version:write-snapshot dir "alpha" parent "org-glance" "left"))
           (right (org-glance-version:write-snapshot dir "alpha" parent "glance" "right")))
      (should (equal (sort (list (org-glance-version:id left)
                                 (org-glance-version:id right)) #'string<)
                     (sort (mapcar #'org-glance-version:id
                                   (org-glance-version:leaves
                                    (org-glance-version:read dir "alpha")))
                           #'string<))))))

(ert-deftest org-glance-test:version-tombstone-has-no-content ()
  (with-temp-directory dir
    (let* ((root (org-glance-version:write-snapshot dir "alpha" nil "org-glance" "root"))
           (gone (org-glance-version:write-tombstone
                  dir "alpha" (list (org-glance-version:id root)) "org-glance")))
      (should (equal 'tombstone (org-glance-version:kind gone)))
      (should (= 2 (org-glance-version:schema gone)))
      (let ((raw (json-parse-string
                  (f-read-text (f-join (org-glance-version:directory gone)
                                       "meta.json") 'utf-8)
                  :object-type 'plist)))
        (should (equal "tombstone-published" (plist-get raw :event)))
        (should-not (plist-member raw :kind))
        (should-not (plist-get raw :contentSha256)))
      (should-not (f-exists? (org-glance-version:data-file
                              dir (org-glance-version:id gone)))))))

(ert-deftest org-glance-test:restart-admits-event-exactly-after-rename ()
  (with-temp-directory root
    (dolist (kind '(snapshot tombstone))
      (dolist (phase '(before-temp-write after-payload-write
                       after-envelope-write after-final-rename))
        (let* ((dir (f-join root (symbol-name kind) (symbol-name phase)))
               (org-glance-version--publication-hook
                (lambda (observed)
                  (when (eq observed phase)
                    (error "simulated crash at %s" phase)))))
          (should-error
           (pcase kind
             ('snapshot
              (org-glance-version:write-snapshot
               dir "alpha" nil "org-glance" "* Alpha\n"))
             ('tombstone
              (org-glance-version:write-tombstone
               dir "alpha" nil "org-glance"))))
          (should (= (if (eq phase 'after-final-rename) 1 0)
                     (length (org-glance-version:history dir "alpha")))))))))

(ert-deftest org-glance-test:schema-2-rejection-retains-history-and-selects-a-candidate ()
  (with-temp-directory dir
    (let* ((root (org-glance-version:write-snapshot
                  dir "alpha" nil "org-glance" "root"))
           (root-id (org-glance-version:id root)))
      (org-glance-test--reject-left
       dir :headline "alpha" :parent root-id :left "left payload" :right "right payload")
      (let ((history (org-glance-version:history dir "alpha")))
        (should (= 4 (length history)))
        (should (equal '("left" "right")
                       (sort (mapcar #'org-glance-version:id
                                     (org-glance-version:leaves history))
                             #'string<)))
        (should (equal '("right")
                       (mapcar #'org-glance-version:id
                               (org-glance-version:current dir "alpha"))))))))

(ert-deftest org-glance-test:write-after-rejection-closes-the-structural-frontier ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "alpha" "* Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "alpha"))
           (root-id (org-glance-version:id
                     (car (org-glance-version:current dir "alpha")))))
      (org-glance-test--reject-left
       dir :headline "alpha" :parent root-id :left "* Left\n" :right "* Right\n")
      (org-glance-graph:add graph
        (org-glance-test:headline "alpha" "* Edited after rejection"))
      (let* ((history (org-glance-version:history dir "alpha"))
             (written (cl-find-if
                       (lambda (version)
                         (and (equal "org-glance"
                                     (org-glance-version:producer version))
                              (not (equal root-id
                                          (org-glance-version:id version)))))
                       history)))
        (should (equal '("left" "right")
                       (sort (copy-sequence
                              (org-glance-version:parents written))
                             #'string<)))
        (should (equal (list (org-glance-version:id written))
                       (mapcar #'org-glance-version:id
                               (org-glance-version:leaves history))))))))

(ert-deftest org-glance-test:version-rejects-content-digest-mismatch ()
  (with-temp-directory dir
    (let ((version (org-glance-version:write-snapshot
                    dir "alpha" nil "org-glance" "original")))
      (f-write-text "changed" 'utf-8
                    (org-glance-version:data-file dir (org-glance-version:id version)))
      (should-not (org-glance-version:read dir "alpha"))
      (let ((history (org-glance-version:history dir "alpha")))
        (should (= 1 (length history)))
        (should-not (org-glance-version:valid (car history)))
        (should (equal (list (org-glance-version:id version))
                       (mapcar #'org-glance-version:id
                               (org-glance-version:current dir "alpha"))))))))

(ert-deftest org-glance-test:damaged-child-does-not-promote-ancestor ()
  (with-temp-directory dir
    (let* ((root (org-glance-version:write-snapshot
                  dir "alpha" nil "org-glance" "root"))
           (child (org-glance-version:write-snapshot
                   dir "alpha" (list (org-glance-version:id root))
                   "glance" "child")))
      (f-write-text "changed" 'utf-8
                    (org-glance-version:data-file dir
                                                  (org-glance-version:id child)))
      (should (equal (list (org-glance-version:id child))
                     (mapcar #'org-glance-version:id
                             (org-glance-version:current dir "alpha")))))))

(ert-deftest org-glance-test:legacy-version-id-is-deterministic-uuid-v5 ()
  (let ((id (org-glance-version:legacy-id "alpha" "digest-a")))
    (should (equal id (org-glance-version:legacy-id "alpha" "digest-a")))
    (should-not (equal id (org-glance-version:legacy-id "alpha" "digest-b")))
    (should-not (equal id (org-glance-version:legacy-id "beta" "digest-a")))
    (should (equal ?5 (aref id 14)))))

(ert-deftest org-glance-test:legacy-data-is-the-implicit-root ()
  (with-temp-directory dir
    (let* ((doc "* Alpha\n")
           (data (f-join dir "data.org")))
      (f-write-text doc 'utf-8 data)
      (let ((root (car (org-glance-version:read dir "alpha"))))
        (should (equal 'snapshot (org-glance-version:kind root)))
        (should-not (org-glance-version:parents root))
        (should (equal (org-glance-version:legacy-id
                        "alpha" (secure-hash 'sha256 doc))
                       (org-glance-version:id root)))
        (should (equal "3d7dd5f9-53b5-5684-afd2-e38b5d09f093"
                       (org-glance-version:id root)))
        (should (equal dir (org-glance-version:directory root)))))))

(ert-deftest org-glance-test:legacy-root-is-an-ancestor ()
  (with-temp-directory dir
    (let* ((doc "* Alpha\n")
           (data (f-join dir "data.org"))
           (root-id (org-glance-version:legacy-id
                     "alpha" (secure-hash 'sha256 doc))))
      (f-write-text doc 'utf-8 data)
      (let* ((root (org-glance-version:migrate-legacy dir "alpha"))
             (child (org-glance-version:write-snapshot
                     dir "alpha" (list root-id) "org-glance" "* Revised\n")))
        (should (equal root-id (org-glance-version:id root)))
        (should (= 2 (length (org-glance-version:read dir "alpha"))))
        (should (equal (list (org-glance-version:id child))
                       (mapcar #'org-glance-version:id
                               (org-glance-version:leaves
                                (org-glance-version:read dir "alpha")))))))))

(ert-deftest org-glance-test:legacy-migration-publishes-before-removal ()
  (with-temp-directory dir
    (let* ((doc "* Alpha\n")
           (data (f-join dir "data.org")))
      (f-write-text doc 'utf-8 data)
      (let ((migrated (org-glance-version:migrate-legacy dir "alpha")))
        (should-not (f-exists? data))
        (should (f-file? (f-join (org-glance-version:directory migrated) "data.org")))
        (let ((meta (f-join (org-glance-version:directory migrated) "meta.json")))
          (should (f-file? meta))
          (should (equal
                   (concat
                    "{\"version\":1,\"headline\":\"alpha\","
                    "\"id\":\"3d7dd5f9-53b5-5684-afd2-e38b5d09f093\","
                    "\"kind\":\"snapshot\",\"parents\":[],"
                    "\"contentSha256\":\"fbebdc976740079bdaa52a59f81ee64b936ac629ad20a006d77486a1e0578bb5\","
                    "\"created\":\"1970-01-01T00:00:00Z\","
                    "\"producer\":\"migration\"}\n")
                   (f-read-text meta 'utf-8))))
        (let ((stored (car (org-glance-version:read dir "alpha"))))
          (should (equal (org-glance-version:id migrated)
                         (org-glance-version:id stored)))
          (should (equal "migration" (org-glance-version:producer stored))))))))

(ert-deftest org-glance-test:legacy-migration-resumes-a-published-root ()
  (with-temp-directory dir
    (let* ((doc "* Alpha\n")
           (data (f-join dir "data.org")))
      (f-write-text doc 'utf-8 data)
      (let ((first (org-glance-version:migrate-legacy dir "alpha")))
        (f-write-text doc 'utf-8 data)
        (let ((resumed (org-glance-version:migrate-legacy dir "alpha")))
          (should (equal (org-glance-version:directory first)
                         (org-glance-version:directory resumed)))
          (should-not (f-exists? data)))))))

(ert-deftest org-glance-test:family-retention-returning-legacy-root ()
  "Resume migration when a legacy file returns after its root was archived."
  (org-glance-test:with-graph graph
    (org-glance-test:publish-config graph "{\"format\":1,\"tree\":{\"headlineRetentionDepth\":1}}")
    (let* ((id "residue")
           (family (org-glance-graph:headline-data-path graph id))
           (legacy (f-join family "data.org"))
           (text (org-glance-test:org-with-id "* First" id)))
      (org-glance-test:write legacy text)
      (let* ((first (org-glance-version:migrate-legacy family id))
             (directory (org-glance-version:directory first))
             (archive (f-join directory "data.archive")))
        (org-glance-test:write legacy text)
        (org-glance-graph:add graph (org-glance-test:headline id "* Second"))
        (should-not (file-exists-p legacy))
        (should (equal text (f-read-text archive 'utf-8-unix)))
        (org-glance-test:write legacy text)
        (org-glance-graph:add graph (org-glance-test:headline id "* Third"))
        (should-not (file-exists-p legacy))
        (should (equal text (f-read-text archive 'utf-8-unix)))))))

(ert-deftest org-glance-test:family-retention-purged-legacy-root ()
  "Keep a returning legacy copy when a purge receipt masks the root."
  (org-glance-test:with-graph graph
    (let* ((id "residue")
           (family (org-glance-graph:headline-data-path graph id))
           (legacy (f-join family "data.org"))
           (text (org-glance-test:org-with-id "* First" id)))
      (org-glance-test:write legacy text)
      (let* ((first (org-glance-version:migrate-legacy family id))
             (directory (org-glance-version:directory first))
             (marker (f-join directory "payload-purged.json")))
        (org-glance-graph:add graph (org-glance-test:headline id "* Second"))
        (org-glance-test:write marker
          (json-serialize (list :version 1 :id (org-glance-version:id first)
                                :contentSha256 (org-glance-version:content-sha256 first))))
        (org-glance-test:write legacy text)
        (should-error (org-glance-version:migrate-legacy family id))
        (should (equal text (f-read-text (f-join directory "data.org") 'utf-8-unix)))
        (should (file-regular-p marker))
        (should (equal (list text)
                       (mapcar (lambda (path) (f-read-text path 'utf-8-unix))
                               (append (and (file-exists-p legacy) (list legacy))
                                       (mapcar (lambda (claim) (f-join claim "data.org"))
                                               (org-glance-version--legacy-claims
                                                (f-join family "versions")))))))))))

(ert-deftest org-glance-test:family-retention-competing-legacy-spelling ()
  "Hold archive work when a legacy owner claims the same portable family key."
  (org-glance-test:with-graph graph
    (org-glance-test:publish-config graph "{\"format\":1,\"tree\":{\"headlineRetentionDepth\":1}}")
    (org-glance-graph:add graph (org-glance-test:headline "retained" "* First"))
    (let* ((family (org-glance-graph:headline-data-path graph "retained"))
           (first (car (org-glance-version:history family "retained")))
           (active (f-join (org-glance-version:directory first) "data.org"))
           (other (f-join (org-glance-graph:local-data-path graph) "Re" "tained" "data.org"))
           (text (org-glance-test:org-with-id "* Local" "Retained")))
      (org-glance-test:write other text)
      (org-glance-graph:add graph (org-glance-test:headline "retained" "* Latest"))
      (should (file-exists-p active))
      (should (equal text (f-read-text other 'utf-8-unix))))))

(defun org-glance-test--offline-child (graph)
  "Return a committed exact Row and its directory after an offline child arrives."
  (let* ((id "late-copy")
         (family (org-glance-graph:headline-data-path graph id))
         (text (org-glance-test:org-with-id "* First" id))
         (first (org-glance-version:write-snapshot family id nil "peer" text))
         (event (org-glance-version:id first))
         (row (concat id "/" event)))
    (org-glance-cache:rebuild graph)
    (should (equal text (org-glance-graph:get-content graph row)))
    (org-glance-version:write-snapshot
     family id (list event) "peer" (org-glance-test:org-with-id "* Latest" id))
    (list row first text)))

(ert-deftest org-glance-test:family-retention-exact-row-after-archive ()
  "Follow an offline archive move before the next projection refresh."
  (org-glance-test:with-graph graph
    (pcase-let* ((`(,row ,first ,text) (org-glance-test--offline-child graph))
                 (directory (org-glance-version:directory first))
                 (archive (f-join directory "data.archive")))
      (rename-file (f-join directory "data.org") archive)
      (should (equal text (org-glance-graph:get-content graph row)))
      (org-glance-test:write archive "* Different bytes")
      (should-not (org-glance-graph:get-content graph row)))))

(ert-deftest org-glance-test:family-retention-exact-row-after-purge ()
  "Honor an offline purge receipt even while matching bytes remain."
  (org-glance-test:with-graph graph
    (pcase-let* ((`(,row ,first ,text) (org-glance-test--offline-child graph))
                 (directory (org-glance-version:directory first)))
      (org-glance-test:write (f-join directory "payload-purged.json")
        (json-serialize (list :version 1 :id (org-glance-version:id first)
                              :contentSha256 (org-glance-version:content-sha256 first))))
      (should-not (org-glance-graph:get-content graph row))
      (should (equal text (f-read-text (f-join directory "data.org") 'utf-8-unix))))))

(defun org-glance-test--migrate-replaced-legacy (interrupt)
  "Replace the legacy name during publication and retry after INTERRUPT."
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-graph:headline-data-path graph "abc"))
           (data (f-join dir "data.org"))
           (old (org-glance-test:org-with-id "* Original" "abc"))
           (new (org-glance-test:org-with-id "* Concurrent" "abc"))
           (publish (symbol-function 'org-glance-version--publish))
           replaced)
      (org-glance-test:write data old)
      (cl-letf (((symbol-function 'org-glance-version--publish)
                 (lambda (&rest args)
                   (if replaced (apply publish args)
                     (setq replaced t)
                     (if interrupt
                         (progn (org-glance--atomic-write data new)
                                (error "Injected publication interruption"))
                       (prog1 (apply publish args)
                         (org-glance--atomic-write data new)))))))
        (if interrupt
            (should (string-match-p
                     "Injected publication interruption"
                     (error-message-string
                      (should-error (org-glance-graph:migrate-versions graph)))))
          (org-glance-graph:migrate-versions graph)))
      (should replaced)
      (dotimes (_ 2) (org-glance-graph:migrate-versions graph))
      (should-not (file-exists-p data))
      (should (equal (sort (mapcar
                            (lambda (id)
                              (f-read-text (f-join (org-glance-version:path dir id) "data.org") 'utf-8))
                            (org-glance-version:inventory dir))
                           #'string<)
                     (sort (list old new) #'string<))))))

(ert-deftest org-glance-test:legacy-migration-preserves-peer-replacement ()
  (org-glance-test--migrate-replaced-legacy nil))

(ert-deftest org-glance-test:legacy-migration-retries-after-peer-replacement ()
  (org-glance-test--migrate-replaced-legacy t))

(ert-deftest org-glance-test:legacy-migration-leaves-immutable-directories-unopened ()
  "Global migration can discover claims without walking each event's files."
  (org-glance-test:with-graph graph
    (let ((dir (org-glance-graph:headline-data-path graph "history"))
          (child nil)
          (entered 0)
          (list-files (symbol-function 'directory-files))
          (complete (symbol-function 'file-name-all-completions)))
      (dotimes (index 12)
        (setq child
              (org-glance-version:write-snapshot
               dir "history" (when child (list (org-glance-version:id child)))
               "test-writer" (format "* Revision %d\n" index))))
      (let ((published (mapcar (apply-partially #'org-glance-version:path dir)
                               (org-glance-version:inventory dir))))
        (cl-letf (((symbol-function 'directory-files)
                   (lambda (path &rest args)
                     (when (member (directory-file-name path) published)
                       (cl-incf entered))
                     (apply list-files path args)))
                  ((symbol-function 'file-name-all-completions)
                   (lambda (prefix path &rest args)
                     (when (member (directory-file-name path) published)
                       (cl-incf entered))
                     (apply complete prefix path args))))
          (should (= 0 (org-glance-graph:migrate-versions graph))))
        (should (= 0 entered))))))

(ert-deftest org-glance-test:legacy-migration-observes-a-new-peer-message-seal ()
  "A newly sealed Message family refuses an incompatible legacy root."
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-graph:headline-data-path graph "sealed-peer"))
           (data (f-join dir "data.org"))
           (legacy (org-glance-test:org-with-id "* Unsealed" "sealed-peer"))
           (claim (symbol-function 'org-glance-version--claim-legacy))
           claimed)
      (org-glance-test:write data legacy)
      (cl-letf (((symbol-function 'org-glance-version--claim-legacy)
                 (lambda (&rest args)
                   (prog1 (setq claimed (apply claim args))
                     (org-glance-test--peer-message-root graph org-glance-test--peer-message-seal)))))
        (should-error (org-glance-graph:migrate-versions graph) :type 'user-error))
      (should claimed)
      (should (equal '("019a0000-0000-7000-8000-000000000001")
                     (org-glance-version:inventory dir)))
      (should (equal legacy (f-read-text data 'utf-8)))
      (make-directory claimed)
      (add-name-to-file data (f-join claimed "data.org"))
      (should-error (org-glance-graph:migrate-versions graph) :type 'user-error)
      (should-not (file-exists-p claimed))
      (let ((other (f-join claimed "data.org")))
        (org-glance-test:write other "* Another generation")
        (should-error (org-glance-graph:migrate-versions graph) :type 'user-error)
        (should (equal "* Another generation" (f-read-text other 'utf-8))))
      (should (equal legacy (f-read-text data 'utf-8))))))

(ert-deftest org-glance-test:graph-writes-immutable-children ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "alpha" "* TODO Before"))
    (let* ((dir (org-glance-graph:headline-data-path graph "alpha"))
           (first (car (org-glance-version:leaves
                        (org-glance-version:read dir "alpha"))))
           (before (f-read-text (f-join (org-glance-version:directory first)
                                        "data.org") 'utf-8)))
      (should-not (f-file? (f-join dir "data.org")))
      (org-glance-graph:add graph (org-glance-test:headline "alpha" "* DONE After"))
      (let ((leaves (org-glance-version:leaves
                     (org-glance-version:read dir "alpha"))))
        (should (= 1 (length leaves)))
        (should (equal (list (org-glance-version:id first))
                       (org-glance-version:parents (car leaves))))
        (should (equal before
                       (f-read-text (f-join (org-glance-version:directory first)
                                            "data.org") 'utf-8)))))))

(ert-deftest org-glance-test:graph-refuses-an-ambiguous-version-family ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "alpha" "* TODO Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "alpha"))
           (root (car (org-glance-version:leaves
                       (org-glance-version:read dir "alpha"))))
           (parent (list (org-glance-version:id root))))
      (org-glance-version:write-snapshot dir "alpha" parent "glance" "* TODO Left\n")
      (org-glance-version:write-tombstone dir "alpha" parent "org-glance")
      (should-error (org-glance-graph:content-path graph "alpha") :type 'user-error)
      (should-error
       (org-glance-graph:add graph (org-glance-test:headline "alpha" "* TODO Merge"))
       :type 'user-error)
      (should-error (org-glance-graph:delete graph "alpha") :type 'user-error))))

(ert-deftest org-glance-test:graph-counts-damaged-structural-leaves ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "alpha" "* TODO Root"))
    (let* ((dir (org-glance-graph:headline-data-path graph "alpha"))
           (root (car (org-glance-version:current dir "alpha")))
           (parent (list (org-glance-version:id root)))
           (damaged (org-glance-version:write-snapshot
                     dir "alpha" parent "glance" "* TODO Damaged\n")))
      (org-glance-version:write-snapshot
       dir "alpha" parent "org-glance" "* TODO Readable\n")
      (f-write-text "* TODO Edited\n" 'utf-8
                    (org-glance-version:data-file
                     dir (org-glance-version:id damaged)))
      (should-error (org-glance-graph:content-path graph "alpha")
                    :type 'user-error))))

(ert-deftest org-glance-test:graph-appends-version-generations-by-default ()
  (org-glance-test:with-graph graph
    (dotimes (n 12)
      (org-glance-graph:add
       graph (org-glance-test:headline "alpha" (format "* TODO Version %d" n))))
    (let* ((dir (org-glance-graph:headline-data-path graph "alpha"))
           (history (org-glance-version:history dir "alpha"))
           (ids (mapcar #'org-glance-version:id history)))
      (should (= 12 (length history)))
      (should (= 0 (cl-loop for version in history
                            sum (cl-count-if-not
                                 (lambda (parent) (member parent ids))
                                 (org-glance-version:parents version))))))))

(ert-deftest org-glance-test:graph-reads-version-depth-from-system-config ()
  (org-glance-test:with-graph graph
    (let ((system (org-glance-graph:config-file graph "system.org")))
      (f-mkdir-full-path (f-parent system))
      (f-write-text "#+GLANCE_HEADLINE_HISTORY_DEPTH: 3\n" 'utf-8 system))
    (dotimes (n 5)
      (org-glance-graph:add
       graph (org-glance-test:headline "alpha" (format "* TODO Version %d" n))))
    (should (= 5 (length
                  (org-glance-version:history
                   (org-glance-graph:headline-data-path graph "alpha") "alpha"))))
    (f-write-text "#+GLANCE_HEADLINE_HISTORY_DEPTH: 0\n" 'utf-8
                  (org-glance-graph:config-file graph "system.org"))
    (dotimes (n 3)
      (org-glance-graph:add
       graph (org-glance-test:headline "alpha" (format "* TODO Unlimited %d" n))))
    (should (= 8 (length
                  (org-glance-version:history
                   (org-glance-graph:headline-data-path graph "alpha") "alpha"))))))

(ert-deftest org-glance-test:version-retention-skips-conflicts ()
  (with-temp-directory dir
    (let* ((root (org-glance-version:write-snapshot
                  dir "alpha" nil "org-glance" "root"))
           (parent (list (org-glance-version:id root))))
      (org-glance-version:write-snapshot dir "alpha" parent "glance" "left")
      (org-glance-version:write-snapshot dir "alpha" parent "org-glance" "right")
      (should-not (org-glance-version:prune dir "alpha" 1))
      (should (= 3 (length (org-glance-version:history dir "alpha")))))))

(ert-deftest org-glance-test:payload-receipts-guard-bytes-and-file-identity ()
  "Reuse raw bytes while detecting rewrites, replacement and symlink targets."
  (with-temp-directory dir
    (let* ((file (f-join dir "data.org"))
           (old "* Payload λ\r\n") (new "* Payload μ\r\n")
           (org-glance-version--payloads (make-hash-table :test #'equal))
           (read (symbol-function 'f-read-bytes)) (reads 0))
      (f-write-text old 'utf-8-unix file)
      (cl-letf (((symbol-function 'f-read-bytes)
                 (lambda (&rest args) (cl-incf reads) (apply read args))))
        (let ((first (org-glance-version--read-payload file))
              (mtime (file-attribute-modification-time (file-attributes file))))
          (should (eq first (org-glance-version--read-payload file)))
          (should (= reads 1))
          (should (equal old (org-glance-version--payload-contents first)))
          (should (equal "* Payload λ\n" (org-glance-version--payload-text first)))
          (should (equal (secure-hash 'sha256 (encode-coding-string old 'utf-8-unix))
                         (org-glance-version--payload-digest first)))
          (f-write-text new 'utf-8-unix file)
          (set-file-times file mtime)
          (should (equal new (org-glance-version--payload-contents
                             (org-glance-version--read-payload file)))))
        (should (= reads 2))
        (let ((replacement (f-join dir "replacement")))
          (f-write-text old 'utf-8-unix replacement)
          (rename-file replacement file t)
          (should (equal old (org-glance-version--payload-contents
                             (org-glance-version--read-payload file)))))
        (should (= reads 3))
        (let ((link (f-join dir "link.org")))
          (make-symbolic-link file link)
          (org-glance-version--read-payload link)
          (org-glance-version--read-payload link)
          (should (= reads 5)))))))

(ert-deftest org-glance-test:operation-observations-detect-external-changes ()
  "Reuse one observation and reobserve externally changed bytes or event names."
  (with-temp-directory dir
    (let* ((org-glance-version--payloads (make-hash-table :test #'equal))
           (org-glance-version--observations (make-hash-table :test #'equal))
           (root (org-glance-version:write-snapshot dir "a" nil "test" "* First"))
           (first (org-glance-version:observe dir "a"))
           (path (org-glance-version:data-file dir (org-glance-version:id root)))
           (mtime (file-attribute-modification-time (file-attributes path))))
      (should (eq first (org-glance-version:observe dir "a")))
      (f-write-text "* Other" 'utf-8-unix path)
      (set-file-times path mtime)
      (let ((changed (org-glance-version:observe dir "a")))
        (should-not (eq first changed))
        (should-not (org-glance-version:valid
                     (car (org-glance-version-observation:history changed)))))
      (let ((contents "* External"))
        (org-glance-test--write-family-event
         dir "external"
         (list :version 2 :event "snapshot-published" :headline "a"
               :id "external" :parents (vector (org-glance-version:id root))
               :contentSha256 (secure-hash 'sha256 contents)
               :created "2026-11-09T00:00:00Z" :producer "external") contents))
      (should (= 2 (length (org-glance-version-observation:history
                            (org-glance-version:observe dir "a"))))))))

(ert-deftest org-glance-test:family-revalidation-work-contract ()
  "Bound a linear family's reuse to four stat calls at every history depth."
  (dolist (depth '(1 8 32 512))
    (with-temp-directory dir
      (let (parent)
        (dotimes (_ depth)
          (setq parent
                (list (org-glance-version:id
                       (org-glance-version:write-snapshot
                        dir "a" parent "test" "* Snapshot")))))
        (let* ((org-glance-version--observations (make-hash-table :test #'equal))
               (held (org-glance-version:observe dir "a"))
               (attributes (symbol-function 'file-attributes))
               (stats 0))
          (cl-letf (((symbol-function 'file-attributes)
                     (lambda (&rest args)
                       (cl-incf stats) (apply attributes args))))
            (should (eq held (org-glance-version:observe dir "a"))))
          (should (<= 1 stats 4)))))))

(ert-deftest org-glance-test:family-frontier-builds-only-on-reuse ()
  "Build a frontier once when an observation is reused."
  (with-temp-directory dir
    (org-glance-version:write-snapshot dir "a" nil "test" "* Root")
    (let ((org-glance-version--observations (make-hash-table :test #'equal))
          (build (symbol-function 'org-glance-version--frontier-proof))
          (builds 0))
      (cl-letf (((symbol-function 'org-glance-version--frontier-proof)
                 (lambda (&rest args) (cl-incf builds) (apply build args))))
        (let ((held (org-glance-version:observe dir "a")))
          (should (= 0 builds))
          (cl-letf (((symbol-function 'org-glance-version:leaves)
                     (lambda (&rest _) (ert-fail "Reuse walked family history"))))
            (dotimes (_ 3)
              (should (eq held (org-glance-version:observe dir "a")))))
          (should (= 1 builds)))))))

(ert-deftest org-glance-test:family-frontier-keeps-exhaustive-repair ()
  "Reuse immutable ancestry; detect historical damage during exhaustive repair."
  (with-temp-directory dir
    (let* ((root (org-glance-version:write-snapshot dir "a" nil "test" "* Root"))
           (_ (org-glance-version:write-snapshot
               dir "a" (list (org-glance-version:id root)) "test" "* Leaf"))
           (org-glance-version--observations (make-hash-table :test #'equal))
           (held (org-glance-version:observe dir "a"))
           (path (org-glance-version:data-file dir (org-glance-version:id root))))
      (f-write-text "* Damaged ancestor" 'utf-8-unix path)
      (should (eq held (org-glance-version:observe dir "a")))
      (should-not (org-glance-version--observation-current-p held t))
      (let ((repaired (org-glance-version:observe
                       dir "a" (org-glance-version-observation:inventory held) t)))
        (should-not (eq held repaired))
        (should-not (org-glance-version:valid
                     (cl-find (org-glance-version:id root)
                              (org-glance-version-observation:history repaired)
                              :key #'org-glance-version:id :test #'equal)))))))

(ert-deftest org-glance-test:family-frontier-detects-source-and-inventory-changes ()
  "Invalidate leaf damage, legacy writes, event retirement and symlink sources."
  (dolist (change '(envelope payload legacy retire symlink))
    (with-temp-directory dir
      (let* ((root (org-glance-version:write-snapshot dir "a" nil "test" "* Root"))
             (org-glance-version--observations (make-hash-table :test #'equal))
             (held (org-glance-version:observe dir "a"))
             (event (org-glance-version:directory root))
             (data (f-join event "data.org")))
        (pcase change
          ('envelope (f-write-text "{}" 'utf-8-unix (f-join event "meta.json")))
          ('payload (delete-file data))
          ('legacy (f-write-text "* Legacy" 'utf-8-unix (f-join dir "data.org")))
          ('retire (delete-directory event t))
          ('symlink
           (rename-file data (f-join dir "target.org"))
           (make-symbolic-link (f-join dir "target.org") data)))
        (should-not (org-glance-version--observation-current-p held))
        (let ((changed (org-glance-version:observe dir "a")))
          (should-not (eq held changed))
          (when (eq change 'symlink)
            (should-not (eq changed (org-glance-version:observe dir "a")))))))))

(ert-deftest org-glance-test:publication-receipts-detect-hook-corruption ()
  "Verify source mutations after payload writes and final publication."
  (dolist (at '(after-payload-write after-final-rename))
    (with-temp-directory dir
      (let* ((org-glance-version--payloads (make-hash-table :test #'equal))
             (org-glance-version--observations (make-hash-table :test #'equal))
             (org-glance-version--publication-hook
              (lambda (phase)
                (when (eq phase at)
                  (let* ((root (f-join dir "versions"))
                         (published (car (f-directories root)))
                         (file (f-join published "data.org"))
                         (mtime (file-attribute-modification-time (file-attributes file))))
                    (f-write-text "* Other" 'utf-8-unix file)
                    (set-file-times file mtime)))))
             (_ (org-glance-version:write-snapshot dir "a" nil "test" "* First")))
        (should-not (org-glance-version:valid
                     (car (org-glance-version:history dir "a"))))))))

;;; test-version.el ends here
