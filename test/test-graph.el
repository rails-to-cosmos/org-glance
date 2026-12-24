;;; test-graph.el --- Tests for the graph store  -*- lexical-binding: t -*-

(require 'test-helpers)

(ert-deftest org-glance-test:metadata-deserialize-normalizes-json-null ()
  "Glance JSON nulls become absent optional metadata values."
  (let ((metadata
         (org-glance-headline-metadata:deserialize
          '(:id "id1" :state :null :title "Title" :tags [] :hash "hash"
            :schedule :null :deadline :null :priority :null :linked :null
            :propertized :null :encrypted :null :relations [] :links []
            :archived :null :commented :null :range :null :recovery :null))))
    (should-not (org-glance-headline-metadata:state metadata))
    (should-not (org-glance-headline-metadata:schedule metadata))
    (should-not (org-glance-headline-metadata:priority metadata))
    (should-not (org-glance-headline-metadata:recovery metadata))
    (should-not (org-glance-headline-metadata:repeated? metadata))))

(ert-deftest org-glance-test:graph-add-get ()
  "A headline added to the graph is retrievable by id with its fields intact."
  (org-glance-test:with-graph graph
    (let ((headline (org-glance-test:headline "id1" "* TODO foo :a:b:")))
      (org-glance-graph:add graph headline)
      (let ((meta (org-glance-graph:get-headline graph "id1")))
        (should (org-glance-headline-metadata? meta))
        (should (string= "id1"  (org-glance-headline-metadata:id meta)))
        (should (string= "TODO" (org-glance-headline-metadata:state meta)))
        (should (string= "foo"  (org-glance-headline-metadata:title meta)))
        (should (string= (org-glance-headline:hash headline)
                         (org-glance-headline-metadata:hash meta)))
        (should (equal '("a" "b") (org-glance-headline-metadata:tags meta)))))))

(ert-deftest org-glance-test:graph-directory-aliases-share-instance ()
  "Directory spellings with the same truename return one graph instance."
  (with-temp-directory dir
    (should (eq (org-glance-graph dir)
                (org-glance-graph (file-name-as-directory dir))))))

(ert-deftest org-glance-test:graph-get-missing ()
  "Unknown ids return nil."
  (org-glance-test:with-graph graph
    (should (null (org-glance-graph:get-headline graph "nope")))))

(ert-deftest org-glance-test:graph-add-returns-graph ()
  "`add' is chainable: it returns the graph."
  (org-glance-test:with-graph graph
    (should (eq graph (org-glance-graph:add graph (org-glance-test:headline "id1" "* foo"))))))

(ert-deftest org-glance-test:graph-listener-receives-committed-ids ()
  "A graph listener sees its graph's committed ids and no other graph."
  (org-glance-test:with-graph graph
    (org-glance-test:with-graph other
      (let* ((events nil)
             (listener (lambda (_graph changed) (push changed events))))
        (unwind-protect
            (progn
              (org-glance-graph:add-listener graph listener)
              (org-glance-graph:add graph
                (org-glance-test:headline "a" "* Alpha")
                (org-glance-test:headline "b" "* Beta"))
              (org-glance-graph:add other
                (org-glance-test:headline "other" "* Other"))
              (should (equal '(("a" "b")) events)))
          (org-glance-graph:remove-listener graph listener))))))

(ert-deftest org-glance-test:graph-listener-removal-stops-delivery ()
  "Removing a graph listener prevents later commit delivery."
  (org-glance-test:with-graph graph
    (let* ((calls 0)
           (listener (lambda (_graph _changed) (cl-incf calls))))
      (org-glance-graph:add-listener graph listener)
      (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
      (should (= 1 calls))
      (org-glance-graph:remove-listener graph listener)
      (org-glance-graph:add graph (org-glance-test:headline "b" "* Beta"))
      (should (= 1 calls)))))

(ert-deftest org-glance-test:graph-listener-errors-do-not-break-commit ()
  "A failing listener cannot break a commit or suppress another listener."
  (org-glance-test:with-graph graph
    (let* ((called nil)
           (healthy (lambda (_graph _changed) (setq called t)))
           (listener (lambda (_graph _changed) (error "listener failed"))))
      (unwind-protect
          (progn
            (org-glance-graph:add-listener graph healthy)
            (org-glance-graph:add-listener graph listener)
            (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
            (should called)
            (should (org-glance-headline-metadata?
                     (org-glance-graph:get-headline graph "a"))))
        (org-glance-graph:remove-listener graph listener)
        (org-glance-graph:remove-listener graph healthy)))))

(ert-deftest org-glance-test:graph-compaction-emits-structural-change ()
  "A compaction commit reports a structural graph change."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (let* ((events nil)
           (listener (lambda (_graph changed) (push changed events))))
      (unwind-protect
          (progn
            (org-glance-graph:add-listener graph listener)
            (org-glance-graph:compact graph)
            (should (equal '(:structural) events)))
        (org-glance-graph:remove-listener graph listener)))))

(ert-deftest org-glance-test:graph-seal-does-not-double-notify ()
  "A segment roll inside append emits only the append notification."
  (org-glance-test:with-graph graph
    (let* ((events nil)
           (listener (lambda (_graph changed) (push changed events)))
          (org-glance-graph-segment-max-bytes 1)
          (org-glance-graph-compact-segment-count most-positive-fixnum))
      (unwind-protect
          (progn
            (org-glance-graph:add-listener graph listener)
            (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
            (should (equal '(("a")) events)))
        (org-glance-graph:remove-listener graph listener)))))

(ert-deftest org-glance-test:graph-multiple-headlines ()
  "Several headlines coexist and are independently retrievable."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                             (org-glance-test:headline "a" "* TODO alpha")
                             (org-glance-test:headline "b" "* DONE beta"))
    (should (string= "alpha" (org-glance-test:field graph "a" title)))
    (should (string= "beta"  (org-glance-test:field graph "b" title)))))

(ert-deftest org-glance-test:graph-latest-wins ()
  "Re-adding an id appends a record; the last one wins."
  (org-glance-test:with-graph graph
    (let ((headline (org-glance-test:headline "id1" "* TODO foo")))
      (org-glance-graph:add graph headline)
      (should (string= "TODO" (org-glance-test:field graph "id1" state)))
      (org-glance-graph:add graph (org-glance-headline--copy headline :state "DONE"))
      (should (string= "DONE" (org-glance-test:field graph "id1" state)))
      (should (equal '("DONE")
                     (mapcar #'org-glance-headline-metadata:state
                             (org-glance-graph:headlines graph))))
      (org-glance-cache:reconcile-inventory graph t)
      (should (string= "DONE" (org-glance-test:field graph "id1" state))))))

(ert-deftest org-glance-test:graph-delete-idempotent ()
  "Deleting an absent or already-deleted id is a no-op (no extra record)."
  (org-glance-test:with-graph graph
    (org-glance-graph:delete graph "ghost")
    (should (null (org-glance-graph:get-headline graph "ghost")))
    (org-glance-graph:add graph (org-glance-test:headline "id1" "* foo"))
    (org-glance-graph:delete graph "id1")
    (org-glance-graph:delete graph "id1")
    (should (eq 'tombstone (org-glance-graph:get-headline graph "id1")))))

(ert-deftest org-glance-test:graph-utf8-roundtrip ()
  "Non-ASCII titles survive every read path without `json-utf8-decode-error'."
  (org-glance-test:with-graph graph
    (let ((title "Façade — Facebook’s “data” café"))
      (org-glance-graph:add graph (org-glance-test:headline "u1" (concat "* TODO " title)))
      (should (string= title (org-glance-test:field graph "u1" title)))
      (should (string= title (org-glance-headline-metadata:title
                              (car (org-glance-graph:headlines graph)))))
      (should (string= title (org-glance-headline:title
                              (org-glance-graph:headline graph "u1")))))))

(ert-deftest org-glance-test:graph-utf8-chunk-boundary ()
  "Multibyte content spanning a 4096-byte read chunk reads back intact."
  (org-glance-test:with-graph graph
    (let ((title "café—’“”—naïve—Façade"))
      (dotimes (i 50)
        (org-glance-graph:add graph
                                 (org-glance-test:headline (format "k%d" i)
                                                           (format "* TODO %s %d" title i))))
      (dotimes (i 50)
        (let ((meta (org-glance-graph:get-headline graph (format "k%d" i))))
          (should (org-glance-headline-metadata? meta))
          (should (string= (format "%s %d" title i)
                           (org-glance-headline-metadata:title meta))))))))

(ert-deftest org-glance-test:graph-scheduled-roundtrip ()
  "A SCHEDULED timestamp round-trips as a raw string `json-serialize' accepts."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "sid"
                                                             "* TODO sched"
                                                             "SCHEDULED: <2025-01-10 Fri>"))
    (let ((meta (org-glance-graph:get-headline graph "sid")))
      (should (org-glance-headline-metadata? meta))
      (should (string= "<2025-01-10 Fri>" (org-glance-headline-metadata:schedule meta))))))

(ert-deftest org-glance-test:graph-capture-assigns-unique-ids ()
  "Capturing assigns a fresh, unique-per-namespace id to each id-less headline."
  (org-glance-test:with-graph graph
    (org-glance-test:capture graph "* TODO foo :a:\n* TODO bar :b:\n")
    (let ((headlines (org-glance-graph:headlines graph))
          (ids (org-glance-test:ids graph)))
      (should (= 2 (length headlines)))
      (should (-none? #'null ids))
      (should (= 2 (length (-uniq ids)))))))

(ert-deftest org-glance-test:graph-capture-lowercase-fresh-id ()
  "Publish a lowercase ASCII ID when the UUID provider returns capitals."
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-id-uuid)
               (lambda () "ABCDEF01-ABCD-4ABC-8ABC-ABCDEF012345")))
      (org-glance-test:capture graph "* Fresh\n"))
    (should (equal (org-glance-test:ids graph)
                   '("abcdef01-abcd-4abc-8abc-abcdef012345")))))

(ert-deftest org-glance-test:graph-capture-refuses-non-ascii-fresh-id ()
  "Refuse a non-ASCII generated ID before publishing a Headline."
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-id-uuid)
               (lambda () "ÅBCDEF01-ABCD-4ABC-8ABC-ABCDEF012345")))
      (should-error (progn (org-glance-test:capture graph "* Invalid\n") t)
                    :type 'user-error))
    (should-not (org-glance-test:ids graph))))

(ert-deftest org-glance-test:graph-capture-preserves-existing-id ()
  "Capturing keeps an already-present ORG_GLANCE_ID."
  (org-glance-test:with-graph graph
    (org-glance-test:capture graph "* TODO foo\n:PROPERTIES:\n:ORG_GLANCE_ID: Keep-Ä\n:END:\n")
    (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "Keep-Ä")))))

(ert-deftest org-glance-test:graph-capture-stamps-creation-time ()
  "Capture stamps an inactive ORG_GLANCE_CREATION_TIME only when it is absent."
  (org-glance-test:with-graph graph
    (org-glance-test:capture graph
      "* TODO fresh :a:\n* TODO kept :b:\n:PROPERTIES:\n:ORG_GLANCE_CREATION_TIME: [2020-01-01 Wed 09:00]\n:END:\n")
    (let ((ids (org-glance-test:ids graph)))
      (should (= 2 (length ids)))
      (should (string-match-p
               ":ORG_GLANCE_CREATION_TIME: \\[[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9] "
               (org-glance-graph:get-content graph (nth 0 ids))))
      (should (s-contains? "[2020-01-01 Wed 09:00]"
                           (org-glance-graph:get-content graph (nth 1 ids)))))))

(ert-deftest org-glance-test:graph-headlines-skips-tombstones ()
  "`headlines' returns live records only, newest per id."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                             (org-glance-test:headline "a" "* foo")
                             (org-glance-test:headline "b" "* bar"))
    (org-glance-graph:delete graph "a")
    (should (equal '("b") (org-glance-test:ids graph)))))

(ert-deftest org-glance-test:graph-content-roundtrip ()
  "Headline contents persist to the data store and reconstruct fully."
  (org-glance-test:with-graph graph
    (let ((headline (org-glance-test:headline "rt1" "* TODO foo" "body line")))
      (org-glance-graph:add graph headline)
      (should (s-contains? "body line" (org-glance-graph:get-content graph "rt1")))
      (let ((restored (org-glance-graph:headline graph "rt1")))
        (should (org-glance-headline? restored))
        (should (string= "rt1" (org-glance-headline:id restored)))
        (should (string= (org-glance-headline:hash headline)
                         (org-glance-headline:hash restored)))))))

(ert-deftest org-glance-test:graph-content-atomic-write ()
  "`put-content' overwrites the blob atomically, leaving no temp file behind."
  (org-glance-test:with-graph graph
    (org-glance-graph:put-content graph (org-glance-test:headline "aw1" "* foo" "first body"))
    (org-glance-graph:put-content graph (org-glance-test:headline "aw1" "* foo" "second body"))
    (should (s-contains? "second body" (org-glance-graph:get-content graph "aw1")))
    (should-not (s-contains? "first body" (org-glance-graph:get-content graph "aw1")))
    (let ((dir (org-glance-graph:headline-data-path graph "aw1")))
      (should-not (cl-find-if (lambda (f) (s-contains? "data.org.tmp." f))
                              (directory-files dir))))))

(ert-deftest org-glance-test:versioned-write-observes-family-once ()
  "A graph write shares one immutable-family observation across its decisions."
  (org-glance-test:with-graph graph
    (org-glance-graph:put-content
     graph (org-glance-test:headline "once" "* Once" "first"))
    (let* ((dir (org-glance-graph:headline-data-path graph "once"))
           (versions (f-join dir "versions"))
           (censuses 0)
           (original (symbol-function 'f-directories)))
      (cl-letf (((symbol-function 'f-directories)
                 (lambda (path &rest args)
                   (when (equal path versions) (cl-incf censuses))
                   (apply original path args))))
        (org-glance-graph:put-content
         graph (org-glance-test:headline "once" "* Once" "second")))
      (should (= 1 censuses)))))

(ert-deftest org-glance-test:graph-add-family-revalidation-work-contract ()
  "Require one four-stat reuse per add independently of history depth."
  (dolist (depth '(1 8 32 512))
    (org-glance-test:with-graph graph
      (let ((dir (org-glance-test--seed-history graph depth)))
        (let ((checks 0) (stats 0)
              (current (symbol-function 'org-glance-version--observation-current-p))
              (attributes (symbol-function 'file-attributes)))
          (cl-letf (((symbol-function 'org-glance-version--observation-current-p)
                     (lambda (observation &optional exhaustive)
                       (cl-incf checks)
                       (should-not exhaustive)
                       (cl-letf (((symbol-function 'file-attributes)
                                  (lambda (&rest args)
                                    (cl-incf stats) (apply attributes args))))
                         (let ((hit (funcall current observation exhaustive)))
                           (should hit)
                           hit)))))
            (org-glance-graph:add graph (org-glance-test:headline "a" "* Added")))
          (should (= 1 checks))
          (should (= 4 stats)))
        (should (= (1+ depth) (length (org-glance-version:inventory dir))))))))

(ert-deftest org-glance-test:graph-unsafe-id-rejected ()
  "Reject path-unsafe IDs before consulting family storage."
  (org-glance-test:with-graph graph
    (let ((lookup (lambda (&rest _) (throw 'lookup 'consulted))) accepted)
      (cl-letf (((symbol-function 'org-glance-graph:data-paths) lookup)
                ((symbol-function 'file-truename) lookup))
        (dolist (id '("../escape" "a/b" "/absolute" "." "ab." "~" "ab~" "ab~/child" "ab\0x"))
          (unless (eq 'rejected
                      (catch 'lookup
                        (condition-case nil
                            (progn (org-glance-graph:headline-data-path graph id) 'accepted)
                          (error 'rejected))))
            (push id accepted))))
      (should-not (nreverse accepted)))
    (dolist (id '("whitepaper-d41d8cd98f00b204" "abc.def"))
      (should (org-glance-graph:headline-data-path graph id)))))

(ert-deftest org-glance-test:graph-flags-roundtrip ()
  "The `linked?'/`propertized?' projection flags compute at add and round-trip."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                             (org-glance-test:headline "f1" "* foo" "[[https://x.example][x]]" "- k: v")
                             (org-glance-test:headline "f2" "* bar" "plain text, no link"))
    (let ((m1 (org-glance-graph:get-headline graph "f1"))
          (m2 (org-glance-graph:get-headline graph "f2")))
      (should (org-glance-headline-metadata:linked? m1))
      (should (org-glance-headline-metadata:propertized? m1))
      (should (not (org-glance-headline-metadata:linked? m2)))
      (should (not (org-glance-headline-metadata:propertized? m2))))))

(ert-deftest org-glance-test:graph-reindex-populates-flags ()
  "Re-index backfills projection flags onto records written without them."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "r1" "* foo" "[[https://x.example][x]]"))
    (org-glance-graph:insert graph (list (list :id "r1" :state "" :title "foo")))
    (should (not (org-glance-test:field graph "r1" linked?)))
    (org-glance-graph:reindex graph)
    (should (org-glance-test:field graph "r1" linked?))))

(ert-deftest org-glance-test:org-mode-forces-tab-width-8 ()
  "`org-glance--org-mode' forces `tab-width' 8, no tabs, under a default of 4.
`org-glance-headline:metadata' then computes (invariant 12)."
  (let ((orig (default-value 'tab-width)))
    (unwind-protect
        (progn
          (setq-default tab-width 4)
          (with-temp-buffer
            (org-glance--org-mode)
            (should (= tab-width 8))
            (should-not indent-tabs-mode))
          (let ((h (org-glance-test:headline "t1" "* TODO foo" "body")))
            (should (org-glance-headline-metadata? (org-glance-headline:metadata h)))))
      (setq-default tab-width orig))))

(ert-deftest org-glance-test:graph-content-missing ()
  "Reading content for an unknown id returns nil without signaling."
  (org-glance-test:with-graph graph
    (should (null (org-glance-graph:get-content graph "nope")))
    (should (null (org-glance-graph:headline graph "nope")))))

(ert-deftest org-glance-test:graph-headline-tombstoned ()
  "`headline' returns nil for a deleted id even though its blob remains."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "id1" "* foo" "body"))
    (should (org-glance-headline? (org-glance-graph:headline graph "id1")))
    (org-glance-graph:delete graph "id1")
    (should (null (org-glance-graph:headline graph "id1")))
    (should (s-contains? "body" (org-glance-graph:get-content graph "id1")))))

(ert-deftest org-glance-test:graph-states ()
  "`states' returns distinct non-empty todo states, sorted; stateless excluded."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                             (org-glance-test:headline "s1" "* TODO Alpha")
                             (org-glance-test:headline "s2" "* DONE Beta")
                             (org-glance-test:headline "s3" "* TODO Gamma")
                             (org-glance-test:headline "s4" "* Delta"))
    (should (equal '("DONE" "TODO") (org-glance-graph:states graph)))))

;;; In-memory read cache coherence.

(ert-deftest org-glance-test:graph-cache-same-second-add ()
  "An add right after a warmed read is visible even if mtime did not advance."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "c1" "* TODO A"))
    (should (= 1 (length (org-glance-graph:headlines graph)))) ; warms the cache
    (org-glance-graph:add graph (org-glance-test:headline "c2" "* TODO B"))
    (should (= 2 (length (org-glance-graph:headlines graph))))
    (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "c2")))))

(ert-deftest org-glance-test:graph-cache-external-write ()
  "A record appended to the open segment by another writer is observed.
No in-process invalidation fires; the store snapshot detects it (invariant 7)."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "e1" "* TODO A"))
    (should (= 1 (length (org-glance-graph:headlines graph)))) ; warms the cache
    (let ((open (org-glance-graph:headline-meta-path graph)))
      (f-append-text (concat (json-serialize (list :id "e2" :state "TODO" :title "B" :seq 9999))
                             "\n")
                     'utf-8 open))
    (should (= 2 (length (org-glance-graph:headlines graph))))
    (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "e2")))))

(ert-deftest org-glance-test:graph-cache-delete-then-tombstone ()
  "A delete after a warmed read shows as a tombstone and leaves the live set."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "d1" "* TODO A"))
    (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "d1"))) ; warm
    (org-glance-graph:delete graph "d1")
    (should (eq 'tombstone (org-glance-graph:get-headline graph "d1")))
    (should (= 0 (length (org-glance-graph:headlines graph))))))

(ert-deftest org-glance-test:graph-cache-compaction-preserves-family-tombstone ()
  "WAL compaction cannot erase an immutable family Tombstone."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "k1" "* TODO A"))
    (org-glance-graph:delete graph "k1")
    (should (eq 'tombstone (org-glance-graph:get-headline graph "k1"))) ; warm: tombstone
    (org-glance-graph:compact graph)
    (should (eq 'tombstone (org-glance-graph:get-headline graph "k1")))))

(ert-deftest org-glance-test:graph-cache-insertion-order-after-update ()
  "First-sighting order survives a cache rebuild after an in-place update."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
                             (org-glance-test:headline "o1" "* TODO A")
                             (org-glance-test:headline "o2" "* TODO B")
                             (org-glance-test:headline "o3" "* TODO C"))
    (should (equal '("o1" "o2" "o3") (org-glance-test:ids graph)))
    (org-glance-graph:add graph (org-glance-test:headline "o2" "* DONE B2"))
    (let ((metas (org-glance-graph:headlines graph)))
      (should (equal '("o1" "o2" "o3") (org-glance-test:ids graph)))
      (should (equal "DONE" (org-glance-headline-metadata:state (cadr metas)))))))

(ert-deftest org-glance-test:graph-cache-external-compaction-mtime-independent ()
  "An external compaction is detected by segment names alone (invariant 7).
A separate writer struct bypasses the reader's invalidation, and the open and
MANIFEST mtimes are pinned, so only [seg-01] -> [seg-02] differs."
  (org-glance-test:with-graph reader
    (let* ((writer (make-org-glance-graph :directory (org-glance-graph:directory reader)))
           (open (org-glance-graph:headline-meta-path reader))
           (manifest (org-glance-graph--manifest-path reader))
           (pinned 1500000000))
      (org-glance-graph:add writer
                            (org-glance-test:headline "A" "* TODO A")
                            (org-glance-test:headline "B" "* TODO B")
                            (org-glance-test:headline "C" "* TODO C"))
      (org-glance-graph--seal writer)
      (set-file-times open pinned)
      (set-file-times manifest pinned)
      (should (= 3 (length (org-glance-graph:headlines reader))))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline reader "A")))
      (org-glance-graph:delete writer "A")
      (org-glance-graph:compact writer)
      (set-file-times open pinned)
      (set-file-times manifest pinned)
      (should (= 2 (length (org-glance-graph:headlines reader))))
      (should (eq 'tombstone (org-glance-graph:get-headline reader "A"))))))

(ert-deftest org-glance-test:family-case-reindex-hook-isolates-graphs ()
  "A hook consulting another graph must read that graph's own Snapshot."
  (org-glance-test:with-graph first
    (org-glance-test:with-graph second
      (org-glance-graph:add first (org-glance-test:headline "shared" "* First"))
      (org-glance-graph:add second (org-glance-test:headline "shared" "* Second"))
      (let* ((expected (org-glance-graph:get-content second "shared"))
             (observed nil)
             (org-glance-graph-before-append-functions
              (cons (lambda (graph _)
                      (when (eq graph first)
                        (push (org-glance-graph:get-content second "shared") observed)))
                    org-glance-graph-before-append-functions)))
        (org-glance-graph:reindex first)
        (should (equal (list expected) observed))))))

(ert-deftest org-glance-test:reindex-leaves-blobs-alone ()
  "Reindex appends metadata records only: blobs are read, never rewritten."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO A :x:" "body"))
    (let ((blob (org-glance-graph:content-path graph "a"))
          (past (encode-time 0 0 0 1 1 2020)))
      (set-file-times blob past)
      (should (= 1 (org-glance-graph:reindex graph)))
      (should (time-equal-p past (file-attribute-modification-time
                                  (file-attributes blob))))
      (should (equal "A" (org-glance-test:field graph "a" title))))))

(cl-defun org-glance-test:tri-state (graph id)
  "Return GRAPH's answer for ID as nil, `tombstone', or the todo state."
  (let ((r (org-glance-graph:get-headline graph id)))
    (cond ((null r) nil)
          ((eq r 'tombstone) 'tombstone)
          (t (org-glance-headline-metadata:state r)))))

(ert-deftest org-glance-test:graph-cache-patched-not-rebuilt ()
  "An append PATCHES the read cache; the next read never re-scans the WAL.
Rebuilds are counted as `org-glance-graph--read-state' calls."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO A"))
    (should (org-glance-graph:headlines graph))          ; warm the cache
    (let ((rebuilds 0))
      (cl-letf* ((orig (symbol-function 'org-glance-graph--read-state))
                 ((symbol-function 'org-glance-graph--read-state)
                  (lambda (&rest args) (cl-incf rebuilds) (apply orig args))))
        (org-glance-graph:add graph (org-glance-test:headline "b" "* TODO B"))
        (should (equal '("a" "b") (org-glance-test:ids graph)))
        (should (= 0 rebuilds))
        (org-glance-graph:add graph (org-glance-test:headline "a" "* DONE A"))
        (should (equal '("a" "b") (org-glance-test:ids graph)))
        (should (equal "DONE" (org-glance-test:field graph "a" state)))
        (should (= 0 rebuilds))
        (org-glance-graph:delete graph "a")
        (should (equal '("b") (org-glance-test:ids graph)))
        (should (eq 'tombstone (org-glance-graph:get-headline graph "a")))
        (should (= 0 rebuilds))
        ;; a re-add after a tombstone cannot keep its slot -> deliberate rebuild
        (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO A again"))
        (should (equal '("a" "b") (org-glance-test:ids graph)))
        (should (= 1 rebuilds))))))

(ert-deftest org-glance-test:graph-cache-patch-matches-rebuild ()
  "After each random mutation the patched cache answers like a cold rebuild.
Live set, order, states and per-id tri-state must match; the test compares
the two paths rather than trusting either."
  (org-glance-test:with-graph graph
    (random "org-glance-cache-fuzz")            ; deterministic sequence
    (let ((ids '("a" "b" "c" "d" "e"))
          (n 0))
      (dotimes (_ 50)
        (let ((id (nth (random (length ids)) ids)))
          (pcase (random 3)
            (0 (org-glance-graph:add graph (org-glance-test:headline
                                            id (format "* TODO %s %d" id (cl-incf n)))))
            (1 (org-glance-graph:add graph (org-glance-test:headline
                                            id (format "* DONE %s %d" id (cl-incf n)))))
            (_ (org-glance-graph:delete graph id))))
        (let ((live (org-glance-test:ids graph))
              (states (mapcar #'org-glance-headline-metadata:state
                              (org-glance-graph:headlines graph)))
              (tri (mapcar (lambda (i) (org-glance-test:tri-state graph i)) ids))
              (fresh (org-glance-test:reopen graph)))
          (should (equal live (org-glance-test:ids fresh)))
          (should (equal states (mapcar #'org-glance-headline-metadata:state
                                        (org-glance-graph:headlines fresh))))
          (should (equal tri (mapcar (lambda (i) (org-glance-test:tri-state fresh i)) ids))))))))

;;; test-graph.el ends here

(ert-deftest org-glance-test:graph-point-read-work-contract ()
  "Read 100 IDs with one indexed family read and one payload decode per ID."
  (org-glance-test:with-graph graph
    (let ((ids (cl-loop for index below 100 collect (format "point-%03d" index))))
      (apply #'org-glance-graph:add graph
             (mapcar (lambda (id) (org-glance-test:headline id (concat "* " id))) ids))
      (org-glance-graph--ensure-cache graph)
      (org-glance-cache:close-readers graph)
      (let ((families 0) (projections 0) (decoded 0) (deserialized 0)
            (select (symbol-function 'sqlite-select))
            (deserialize (symbol-function 'org-glance-headline-metadata:deserialize))
            (decode (symbol-function 'org-glance-cache--decode-metadata)))
        (cl-letf (((symbol-function 'org-glance-cache:authority)
                   (lambda (&rest _) (ert-fail "Point read requested full authority")))
                  ((symbol-function 'sqlite-select)
                   (lambda (db sql &rest args)
                     (when (string-search "FROM headline_family" sql)
                       (cl-incf families)
                       (should (string-search "JOIN headline_projection" sql))
                       (should (string-search "WHERE headline_family.logical_id=?" sql)))
                     (when (or (string-search "FROM headline_projection" sql)
                               (string-search "JOIN headline_projection" sql))
                       (cl-incf projections)
                       (should (string-search "WHERE headline_family.logical_id=?" sql)))
                     (apply select db sql args)))
                  ((symbol-function 'org-glance-headline-metadata:deserialize)
                   (lambda (record) (cl-incf deserialized) (funcall deserialize record)))
                  ((symbol-function 'org-glance-cache--decode-metadata)
                   (lambda (payload) (cl-incf decoded) (funcall decode payload))))
          (dolist (id ids)
            (should (equal id (org-glance-headline-metadata:id
                               (org-glance-graph:get-headline graph id))))))
        (should (= 100 families))
        (should (= 100 projections))
        (should (= 100 decoded deserialized))))))

(ert-deftest org-glance-test:graph-write-analysis-work-contract ()
  "Parse each written headline once and reuse one observation per phase."
  (org-glance-test:with-graph graph
    (let* ((n 8)
           (headlines (cl-loop for i below n
                               collect (org-glance-test:headline
                                        (format "write-%d" i) "* TODO Write :work:")))
           (parse (symbol-function 'org-glance-headline--from-string))
           (resolve (symbol-function 'org-glance-config:native-context))
           (resolutions 0)
           (observe (symbol-function 'org-glance-version--observe-directories))
           (content (symbol-function 'org-glance-graph:get-content))
           (mode (symbol-function 'org-glance--org-mode))
           (read (symbol-function 'insert-file-contents-literally))
           (leaves (symbol-function 'org-glance-version:leaves))
           (leaf-scans 0) (parses 0) (observations 0) (contents 0) (payload-reads 0) (modes 0))
      (cl-letf (((symbol-function 'org-glance-version:leaves)
                 (lambda (&rest args) (cl-incf leaf-scans) (apply leaves args)))
                ((symbol-function 'org-glance-headline--from-string)
                 (lambda (&rest args) (cl-incf parses) (apply parse args)))
                ((symbol-function 'org-glance-version--observe-directories)
                 (lambda (&rest args) (cl-incf observations) (apply observe args)))
                ((symbol-function 'org-glance-graph:get-content)
                 (lambda (&rest args) (cl-incf contents) (apply content args)))
                ((symbol-function 'org-glance-config:native-context)
                 (lambda (&rest args) (cl-incf resolutions) (apply resolve args)))
                ((symbol-function 'org-glance--org-mode)
                 (lambda () (cl-incf modes) (funcall mode)))
                ((symbol-function 'insert-file-contents-literally)
                 (lambda (path &rest args)
                   (when (equal "data.org" (file-name-nondirectory path))
                     (cl-incf payload-reads))
                   (apply read path args))))
        (apply #'org-glance-graph:add graph headlines)
        (should (= n parses))
        (should (= 1 resolutions))
        (should (= (* 2 n) modes))
        (should (= (* 2 n) observations))
        (should (= observations leaf-scans))
        (should (= 0 contents))
        (should (= 0 payload-reads))
        (setq parses 0 observations 0 contents 0 payload-reads 0 modes 0 leaf-scans 0)
        (should (= n (org-glance-graph:reindex graph)))
        (should (= n parses))
        (should (= n modes))
        (should (= n observations))
        (should (= observations leaf-scans))
        (should (= 0 contents))
        (should (= n payload-reads))))))

(ert-deftest org-glance-test:read-classification-rejects-displaced-writer ()
  "Discard another logical ID's heading override during reconciliation."
  (dolist (legacy '(nil t))
    (org-glance-test:with-graph graph
      (let ((org-glance-cache-classify-on-read t))
        (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
          (org-glance-test:publish-config graph "{\"format\":1}")
          (org-glance-cache:reconcile-inventory graph t)
          (let* ((source (org-glance-test:org-with-id "* TODO Original :work:" "item"))
                 (headline (org-glance-graph--parse-blob graph source))
                 (writer (org-glance-headline--copy headline :state "DONE" :title "Saved")))
            (if legacy
                (progn
                  (org-glance-graph:add graph (org-glance-test:headline "peer" "* TODO Peer :work:"))
                  (org-glance-test:write
                   (f-join (org-glance-graph:headline-data-path graph "item") "data.org") source)
                  (org-glance-graph:insert graph (list (org-glance-headline:metadata writer))))
              (org-glance-graph:add graph writer))
            (should (equal "Saved" (org-glance-graph:title-or-id graph "item")))
            (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
              (sqlite-execute db "UPDATE org_headline SET record=json_set(record,'$.id','other','$.title','Other title') WHERE json_extract(record,'$.id')='item'"))
            (when legacy
              (let ((point (org-glance-graph:live-meta graph "item"))
                    (wal (org-glance-graph:get-headline graph "item"))
                    (rows (org-glance-cache:headlines graph))
                    (tagged (org-glance-cache:headlines-for-filter graph '(:tags ("work")))))
                (should (equal '(nil "Saved" ("peer") ("peer"))
                               (list point (org-glance-headline-metadata:title wal)
                                     (mapcar #'org-glance-headline-metadata:id rows)
                                     (mapcar #'org-glance-headline-metadata:id tagged))))))
            (org-glance-test:publish-config
             graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"OTHER\"]}]}")
            (org-glance-cache:reconcile-inventory graph t)
            (should (equal "Original" (org-glance-graph:title-or-id graph "item")))))))))

(ert-deftest org-glance-test:source-context-keeps-todo-scope-current ()
  "Resolve file declarations and new settings in one source operation."
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config
       graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}],\"tags\":{\"work\":{\"todoCycles\":[{\"active\":[\"REVIEW\"]}]}}}")
      (org-glance-graph--with-source-context
        (cl-flet ((state (source)
                    (org-glance-headline:state (org-glance-graph--parse-blob graph source))))
          (should (equal "PLAN" (state "* PLAN Note :work:")))
          (should (equal "MINE" (state "#+SEQ_TODO: MINE | DONE\n* MINE Note :work:")))
          (should (equal "" (state "* MINE Note :work:")))
          (org-glance-test:publish-config graph "{\"format\":1}")
          (should (equal "" (state "* PLAN Note :work:"))))))))

(ert-deftest org-glance-test:source-context-returns-caller-owned-cycles ()
  "Keep native cycles and their strings independent of source parsing."
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
      (org-glance-graph--with-source-context
        (with-temp-buffer
          (let* ((context (org-glance-config:org-context graph nil))
                 (cycles (funcall context))
                 (expected (prin1-to-string cycles)))
            (let ((separator (car (member "|" (car cycles)))))
              (unwind-protect
                  (progn
                    (aset (cadar cycles) 0 ?Z)
                    (aset separator 0 ?Z)
                    (setcdr (car cycles) '("FOREIGN" "|" "DONE"))
                    (should (equal "" (org-glance-headline:state
                                       (org-glance-graph--parse-blob graph "* Z Note"))))
                    (should (equal "PLAN" (org-glance-headline:state
                                           (org-glance-graph--parse-blob graph "* PLAN Note"))))
                    (should (equal expected (prin1-to-string (funcall context)))))
                (aset separator 0 ?|)))))))))

(ert-deftest org-glance-test:source-context-preserves-caller-owned-values ()
  "Keep content strings, history and leaf lists independently mutable."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "owned" "* First"))
    (org-glance-graph:add graph (org-glance-test:headline "owned" "* Second"))
    (org-glance-graph--with-source-context
      (let* ((dir (org-glance-graph:headline-data-path graph "owned"))
             (contents (org-glance-graph:get-content graph "owned"))
             (history (org-glance-version:history dir "owned"))
             (current (org-glance-version:current dir "owned"))
             (leaf-ids (mapcar #'org-glance-version:id current)))
        (aset contents 0 ?#)
        (setcdr history nil)
        (setcar current nil)
        (should (string-prefix-p "* Second" (org-glance-graph:get-content graph "owned")))
        (should (= 2 (length (org-glance-version:history dir "owned"))))
        (should (equal leaf-ids
                       (mapcar #'org-glance-version:id
                               (org-glance-version:current dir "owned"))))))))

(ert-deftest org-glance-test:local-family-creation-beside-portable-shards ()
  "Place new local families beside existing portable families with shared paths."
  (org-glance-test:with-graph graph
    (org-glance-test:publish-config graph "{\"format\":1}")
    (dolist (pair '(("ablong" "ab") ("xy" "xyversions")))
      (let ((portable (car pair)) (local (cadr pair)))
        (org-glance-graph:add graph (org-glance-test:headline portable "* Portable"))
        (should-error (org-glance-graph:add
                       graph (org-glance-test:headline portable "* Retagged :notification:"))
                      :type 'user-error)
        (let ((before (org-glance-graph:content-path graph portable)))
          (org-glance-graph:add graph (org-glance-test:headline local "* Local :notification:"))
          (should (file-in-directory-p (org-glance-graph:content-path graph local)
                                       (org-glance-graph:local-data-path graph)))
          (should (equal before (org-glance-graph:content-path graph portable)))
          (should (equal "Portable" (org-glance-headline-metadata:title
                                     (org-glance-graph:live-meta graph portable))))
          (should (equal "Local" (org-glance-headline-metadata:title
                                  (org-glance-graph:live-meta graph local)))))))))

(ert-deftest org-glance-test:family-case-unicode-legacy ()
  "A filesystem alias outside ASCII must never expose another legacy blob."
  (org-glance-test:with-graph graph
    (let ((dir (org-glance-graph:headline-data-path graph "abÅ")))
      (org-glance-test:write (f-join dir "data.org")
                             (org-glance-test:org-with-id "* Private" "abÅ"))
      (should-not (org-glance-graph:get-content graph "abå")))))

(ert-deftest org-glance-test:family-write-preserves-logical-id-case ()
  "Keep acknowledged IDs discoverable with their original case."
  (org-glance-test:with-graph graph
    (skip-unless (file-name-case-insensitive-p (org-glance-graph:data-path graph)))
    (let ((dir (org-glance-graph:headline-data-path graph "xy"))
          (content (org-glance-test:org-with-id "* Legacy" "xy")))
      (org-glance-test:write (f-join dir "data.org") content)
      (should (equal content (org-glance-graph:get-content graph "xy")))
      (should-not (org-glance-graph:get-content graph "XY")))
    (dolist (pair '(("ab" "AB") ("mnfirst" "MNsecond")))
      (let ((first (car pair)) (second (cadr pair)))
        (org-glance-graph:add graph (org-glance-test:headline first "* First"))
        (let ((before (org-glance-graph:content-path graph first))
              (published (condition-case nil
                             (progn
                               (org-glance-graph:add graph
                                 (org-glance-test:headline second "* Second"))
                               t)
                           (error nil))))
          (when published
            (should (member second (org-glance-cache--family-ids graph t)))
            (should (equal "Second" (org-glance-headline-metadata:title
                                     (org-glance-graph:live-meta graph second)))))
          (should (equal before (org-glance-graph:content-path graph first)))
          (should (member first (org-glance-cache--family-ids graph t)))
          (should (equal "First" (org-glance-headline-metadata:title
                                  (org-glance-graph:live-meta graph first)))))))))

(ert-deftest org-glance-test:case-checks-have-linear-shard-enumeration-work ()
  "Bound names enumerated while updating existing families in a shared shard."
  (org-glance-test:with-graph graph
    (skip-unless (file-name-case-insensitive-p (org-glance-graph:data-path graph)))
    (let* ((n 16)
           (shard (f-join (org-glance-graph:data-path graph) "zz"))
           (ids (cl-loop for i from 1 to n collect (concat "zz" (make-string i ?a))))
           (initial (mapcar (lambda (id) (org-glance-test:headline id "* Initial")) ids))
           (updates (mapcar (lambda (id) (org-glance-test:headline id "* Changed")) ids))
           (complete (symbol-function 'file-name-all-completions))
           (list-files (symbol-function 'directory-files))
           (entries 0))
      (apply #'org-glance-graph:add graph initial)
      (cl-labels ((count-entries (directory result)
                    (when (equal (directory-file-name directory) shard)
                      (cl-incf entries (length result)))
                    result))
        (cl-letf (((symbol-function 'file-name-all-completions)
                   (lambda (prefix directory)
                     (count-entries directory (funcall complete prefix directory))))
                  ((symbol-function 'directory-files)
                   (lambda (directory &rest options)
                     (count-entries directory (apply list-files directory options)))))
          (apply #'org-glance-graph:add graph updates)))
      (dolist (id ids)
        (should (equal "Changed" (org-glance-headline-metadata:title
                                  (org-glance-graph:live-meta graph id)))))
      (should (<= entries (* 3 n))))))

(ert-deftest org-glance-test:case-rename-between-updates-refuses-stale-spelling ()
  "Revalidate the shard after a sibling is renamed during a batch update."
  (org-glance-test:with-graph graph
    (skip-unless (file-name-case-insensitive-p (org-glance-graph:data-path graph)))
    (org-glance-graph:add graph (org-glance-test:headline "zzfirst" "* First")
                          (org-glance-test:headline "zzsecond" "* Second"))
    (let* ((put (symbol-function 'org-glance-graph:put-content))
           (family (org-glance-graph:headline-data-path graph "zzsecond"))
           (parent (file-name-directory family))
           (tmp (expand-file-name "temporary-spelling" parent))
           (new (expand-file-name "SECOND" parent))
           (before (org-glance-version:inventory family))
           (calls 0))
      (cl-letf (((symbol-function 'org-glance-graph:put-content)
                 (lambda (g h)
                   (when (= 2 (cl-incf calls))
                     (rename-file family tmp)
                     (rename-file tmp new))
                   (funcall put g h))))
        (should-error
         (org-glance-graph:add graph (org-glance-test:headline "zzfirst" "* Changed")
                               (org-glance-test:headline "zzsecond" "* Unwanted"))
         :type 'user-error))
      (should (= 2 calls))
      (should (equal before (org-glance-version:inventory new))))))

(ert-deftest org-glance-test:compaction-preserves-differently-cased-legacy-family ()
  "Keep another legacy family's payload and occurrences while compacting a tombstone."
  (org-glance-test:with-graph graph
    (skip-unless (file-name-case-insensitive-p (org-glance-graph:data-path graph)))
    (let* ((dir (org-glance-graph:headline-data-path graph "xy"))
           (file (f-join dir "data.org"))
           (content (org-glance-test:org-with-id "* Legacy" "xy"))
           (occurrence (f-join dir "occurrences" "20260101T000000.org")))
      (org-glance-test:write file content)
      (org-glance-test:write occurrence content)
      (org-glance-graph:insert
       graph (list (org-glance-headline:metadata (org-glance-test:headline "XY" "* Peer row"))))
      (condition-case nil (org-glance-graph:delete graph "XY") (user-error nil))
      (should (file-regular-p file))
      (should-not (org-glance-version:inventory dir))
      (org-glance-graph:insert graph '((:id "XY" :tombstone t)))
      (org-glance-graph:compact graph)
      (should-not (org-glance-graph:purge-occurrences graph "XY"))
      (dolist (path (list file occurrence))
        (should (file-regular-p path))
        (should (equal (f-read-text path 'utf-8) content))))))

(ert-deftest org-glance-test:case-distinct-families-in-independent-roots ()
  "Resolve the exact family when portable and local names differ only by case."
  (org-glance-test:with-graph graph
    (skip-unless (file-name-case-insensitive-p (org-glance-graph:data-path graph)))
    (dolist (entry (list (list "AB" (org-glance-graph:data-path graph) "* Portable")
                         (list "ab" (org-glance-graph:local-data-path graph) "* Local")))
      (pcase-let ((`(,id ,root ,heading) entry))
        (org-glance-test:write (f-join root id "data.org")
                               (org-glance-test:org-with-id heading id))))
    (dolist (entry '(("AB" "* Portable") ("ab" "* Local")))
      (pcase-let ((`(,id ,heading) entry))
        (should (equal (org-glance-test:org-with-id heading id)
                       (org-glance-graph:get-content graph id)))))))

(provide 'test-graph)
