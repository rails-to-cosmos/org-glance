;;; test-segments.el --- Tests for the segmented (LSM-lite) metadata store  -*- lexical-binding: t -*-

(require 'test-helpers)

(ert-deftest org-glance-test:segments-manifest-bootstrap ()
  "A fresh store gets a MANIFEST with no sealed segments; reopening is a no-op."
  (org-glance-test:with-graph graph
    (should (f-exists? (org-glance-graph--manifest-path graph)))
    (should (null (org-glance-test:sealed-segments graph)))
    (should (null (org-glance-graph:headlines graph)))
    (let ((manifest-before (f-read-text (org-glance-graph--manifest-path graph) 'utf-8)))
      (org-glance-test:reopen graph)
      (should (string= manifest-before
                       (f-read-text (org-glance-graph--manifest-path graph) 'utf-8))))))

(ert-deftest org-glance-test:cold-open-scans-each-wal-record-once ()
  "Opening then reading a graph shares one decoded WAL fold."
  (org-glance-test:with-graph graph
    (dotimes (index 8)
      (org-glance-graph:add
       graph (org-glance-test:headline
              (format "open-once-%d" index) (format "* Row %d" index))))
    (let ((records 0)
          (original (symbol-function 'org-glance-graph--scan-file)))
      (cl-letf (((symbol-function 'org-glance-graph--scan-file)
                 (lambda (held path fn)
                   (funcall original held path
                            (lambda (record)
                              (cl-incf records)
                              (funcall fn record))))))
        (let ((cold (org-glance-test:reopen graph)))
          (should (= 8 (length (org-glance-graph:headlines cold))))
          (should (= 8 records)))))))

(ert-deftest org-glance-test:segments-seal-at-threshold ()
  "The open segment seals into seg-* once it crosses the byte cap."
  (org-glance-test:with-graph graph
    (let ((org-glance-graph-segment-max-bytes 256)
          (org-glance-graph-compact-segment-count 1000)) ; no auto-compact here
      (dotimes (i 8)
        (org-glance-graph:add graph (org-glance-test:headline (format "id%d" i)
                                                                 (format "* Headline number %d" i))))
      (let ((sealed (org-glance-test:sealed-segments graph)))
        (should (>= (length sealed) 1))
        (dolist (name sealed)
          (let ((lines 0))
            (org-glance-graph--scan-file
             graph (f-join (org-glance-graph:meta-path graph) name)
             (lambda (_r) (cl-incf lines)))
            (should (> lines 0))))
        (should (<= (org-glance-test:open-size graph)
                    org-glance-graph-segment-max-bytes))))))

(ert-deftest org-glance-test:segments-never-split-record ()
  "An oversized record/batch lands whole; the cap is soft."
  (org-glance-test:with-graph graph
    (let ((org-glance-graph-segment-max-bytes 64)
          (org-glance-graph-compact-segment-count 1000))
      (org-glance-graph:add graph
                               (org-glance-test:headline "big" (concat "* " (make-string 200 ?x))))
      (let ((meta (org-glance-graph:get-headline graph "big")))
        (should (org-glance-headline-metadata? meta))
        (should (= 200 (length (org-glance-headline-metadata:title meta))))))))

(ert-deftest org-glance-test:segments-multi-segment-read-and-order ()
  "Reads merge all segments: latest-per-id wins, insertion order preserved."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Alpha"))
      (org-glance-graph:add graph (org-glance-test:headline "b" "* Beta"))
      (org-glance-graph:add graph (org-glance-test:headline "c" "* Gamma"))
      (org-glance-graph:add graph (org-glance-test:headline "a" "* DONE Alpha")) ; update across seals
      (org-glance-graph:delete graph "b")
      (should (>= (length (org-glance-test:sealed-segments graph)) 3))
      (should (string= "DONE" (org-glance-test:field graph "a" state)))
      (should (eq 'tombstone (org-glance-graph:get-headline graph "b")))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "c")))
      (should (null (org-glance-graph:get-headline graph "nope")))
      (let ((metas (org-glance-graph:headlines graph)))
        (should (equal '("a" "c") (mapcar #'org-glance-headline-metadata:id metas)))
        (should (string= "DONE" (org-glance-headline-metadata:state (car metas))))))))

(ert-deftest org-glance-test:segments-utf8-across-segments ()
  "Multibyte titles survive seals and cross-segment reads."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "ru" "* Заголовок по-русски"))
      (org-glance-graph:add graph (org-glance-test:headline "emoji" "* Headline 🎯 with emoji"))
      (should (string= "Заголовок по-русски"
                       (org-glance-test:field graph "ru" title)))
      (should (string= "Headline 🎯 with emoji"
                       (org-glance-test:field graph "emoji" title))))))

(ert-deftest org-glance-test:segments-torn-line-recovery ()
  "Reads skip a torn final line, keeping intact records; the next append heals."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "ok" "* Intact"))
    (let ((open (org-glance-graph:headline-meta-path graph)))
      ;; invariant 32: tolerated only as the open segment's FINAL line.
      (f-append-text "{\"id\":\"torn\",\"sta" 'utf-8 open)
      (should (= 1 (length (org-glance-graph:headlines graph))))
      (should (null (org-glance-graph:get-headline graph "torn")))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "ok")))
      (org-glance-graph:add graph (org-glance-test:headline "next" "* After crash"))
      (should (equal '("ok" "next") (org-glance-test:ids graph))))))

(ert-deftest org-glance-test:segments-interrupted-seal-adopted ()
  "A seal that crashed before its MANIFEST commit is adopted on the next open."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "x" "* Sealed data"))
    (let ((open (org-glance-graph:headline-meta-path graph))
          (sealed (org-glance-graph--segment-path graph 1)))
      ;; invariant 2: the crash lands between the rename and the MANIFEST swap.
      (rename-file open sealed)
      (f-touch open)
      (let ((graph (org-glance-test:reopen graph)))
        (should (member (file-name-nondirectory sealed)
                        (org-glance-test:sealed-segments graph)))
        (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "x")))))))

(ert-deftest org-glance-test:segments-crashed-compaction-discarded ()
  "An orphan segment beside a NON-empty open is reaped; pre-crash data stays."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "keep" "* Keep me"))
    (let ((orphan (org-glance-graph--segment-path graph 9)))
      (f-write-text "{\"id\":\"ghost\",\"title\":\"ghost\",\"seq\":999}\n" 'utf-8 orphan)
      (let ((graph (org-glance-test:reopen graph)))
        (should-not (f-exists? orphan))               ; reaped
        (should (null (org-glance-graph:get-headline graph "ghost")))
        (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "keep")))))))

(ert-deftest org-glance-test:segments-legacy-migration ()
  "A bare legacy headlines.jsonl without MANIFEST or seq is adopted in place.
Reads and order are unchanged, and the next insert continues cleanly."
  (with-temp-directory dir
    (let ((meta (f-join dir ".org-glance" "meta")))
      (org-glance-test:write
       (f-join meta "headlines.jsonl")
       (concat "{\"id\":\"l1\",\"state\":\"TODO\",\"title\":\"Legacy один\",\"tags\":[\"work\"],\"hash\":\"h1\"}\n"
               "{\"id\":\"l2\",\"state\":\"\",\"title\":\"Legacy two\",\"tags\":[],\"hash\":\"h2\"}\n"
               "{\"id\":\"l1\",\"state\":\"DONE\",\"title\":\"Legacy один\",\"tags\":[\"work\"],\"hash\":\"h3\"}\n"
               "{\"id\":\"l3\",\"tombstone\":true}")))
    (let ((graph (org-glance-graph dir)))
      (should (f-exists? (org-glance-graph--manifest-path graph)))
      (should (null (org-glance-test:sealed-segments graph)))
      (let ((metas (org-glance-graph:headlines graph)))
        (should (equal '("l1" "l2") (mapcar #'org-glance-headline-metadata:id metas)))
        (should (string= "DONE" (org-glance-headline-metadata:state (car metas))))
        (should (string= "Legacy один" (org-glance-headline-metadata:title (car metas)))))
      (should (eq 'tombstone (org-glance-graph:get-headline graph "l3")))
      (org-glance-graph:insert graph (list (list :id "new" :state "" :title "New" :hash "h4")))
      (should (equal '("l1" "l2" "new") (org-glance-test:ids graph))))))

(ert-deftest org-glance-test:segments-compaction ()
  "Compaction leaves one segment of latest live records and retains immutable families."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "bxlong" "* TODO Alpha" "alpha body"))
      (org-glance-graph:add graph (org-glance-test:headline "bxlong" "* DONE Alpha" "alpha body v2"))
      (org-glance-graph:add graph (org-glance-test:headline "bx" "* Beta" "beta body"))
      (org-glance-graph:delete graph "bx")
      (org-glance-graph--seal graph)              ; push the tombstone out of the open segment
      (should (>= (length (org-glance-test:sealed-segments graph)) 3))
      (should (f-exists? (org-glance-graph:headline-data-path graph "bx")))
      (let* ((dir (org-glance-graph:headline-data-path graph "bx"))
             (events (org-glance-version:inventory dir))
             (files (directory-files-recursively (f-join dir "versions") "."))
             (bytes (mapcar #'f-read-bytes files))
             (occurrences (org-glance-graph:occurrences-path graph "bx")))
        (org-glance-test:write (f-join occurrences "2026-12-06T1100.org") "* Repetition")
        (should (= 2 (length events)))
        (org-glance-graph:compact graph)
        (should (equal events (org-glance-version:inventory dir)))
        (should (equal bytes (mapcar #'f-read-bytes files)))
        (should-not (file-exists-p occurrences)))
      (should (= 1 (length (org-glance-test:sealed-segments graph))))
      (let ((records nil))
        (org-glance-graph--scan-forward graph (lambda (r) (push r records)))
        (should (= 1 (length records)))
        (should (string= "bxlong" (plist-get (car records) :id)))
        (should (string= "DONE" (plist-get (car records) :state))))
      (should (eq 'tombstone (org-glance-graph:get-headline graph "bx")))
      (should (s-contains? "alpha body v2" (org-glance-graph:get-content graph "bxlong"))))))

(ert-deftest org-glance-test:segments-compaction-preserves-order ()
  "Compaction folds in the open segment; updated ids keep first-sighting order."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "a" "* TODO Alpha")) ; seals
      (org-glance-graph:add graph (org-glance-test:headline "b" "* Beta")))      ; seals
    (org-glance-graph:add graph (org-glance-test:headline "a" "* DONE Alpha"))
    (should (equal '("a" "b") (org-glance-test:ids graph)))
    (org-glance-graph:compact graph)
    (let ((metas (org-glance-graph:headlines graph)))
      (should (equal '("a" "b") (mapcar #'org-glance-headline-metadata:id metas)))
      (should (string= "DONE" (org-glance-headline-metadata:state (car metas)))))
    (should (= 1 (length (org-glance-test:sealed-segments graph))))
    (should (= 0 (org-glance-test:open-size graph)))))

(ert-deftest org-glance-test:segments-compaction-noop ()
  "Compacting an already-compact store changes nothing on disk."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
      (org-glance-graph:compact graph))
    (let* ((manifest-path (org-glance-graph--manifest-path graph))
           (before (f-read-text manifest-path 'utf-8)))
      (org-glance-graph:compact graph)
      (should (string= before (f-read-text manifest-path 'utf-8))))))

(ert-deftest org-glance-test:segments-auto-compaction ()
  "Crossing the segment-count threshold triggers compaction from within insert."
  (org-glance-test:with-graph graph
    (let ((org-glance-graph-segment-max-bytes 1)
          (org-glance-graph-compact-segment-count 3))
      (dotimes (i 6)
        (org-glance-graph:add graph (org-glance-test:headline (format "id%d" i)
                                                                 (format "* Number %d" i))))
      (should (< (length (org-glance-test:sealed-segments graph)) 3))
      (should (= 6 (length (org-glance-graph:headlines graph)))))))

(ert-deftest org-glance-test:segments-crashed-compaction-keeps-tombstone ()
  "A compaction crash at the MANIFEST commit never resurrects a deleted id.
The tombstone's only copy is in the open segment, which survives (invariant 2)."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "x" "* TODO Doomed" "body"))  ; seals
      (org-glance-graph:add graph (org-glance-test:headline "y" "* Alive" "body")))       ; seals
    (org-glance-graph:delete graph "x")
      (should (eq 'tombstone (org-glance-graph:get-headline graph "x")))
    (org-glance-test:with-crash-at #'org-glance-graph--write-manifest
      (should-error (org-glance-graph:compact graph)))
    (let ((graph (org-glance-test:reopen graph)))
      (should (eq 'tombstone (org-glance-graph:get-headline graph "x")))
      (should (equal '("y") (org-glance-test:ids graph)))
      (org-glance-graph:compact graph)
    (should (eq 'tombstone (org-glance-graph:get-headline graph "x")))
      (should (= 2 (length (org-glance-version:inventory
                            (org-glance-graph:headline-data-path graph "x")))))
      (should (org-glance-headline-metadata? (org-glance-graph:get-headline graph "y"))))))

(ert-deftest org-glance-test:segments-crashed-compaction-not-adopted ()
  "Heal never adopts compaction debris, even beside an empty open segment."
  (org-glance-test:with-graph graph
    (org-glance-test:with-seal-each-insert
      (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))   ; seals
      (org-glance-graph:add graph (org-glance-test:headline "b" "* Beta")))   ; seals -> open empty
    (let ((segments-before (org-glance-test:sealed-segments graph)))
      (should (= 2 (org-glance-test:count-records graph)))
      (org-glance-test:with-crash-at #'org-glance-graph--write-manifest
        (should-error (org-glance-graph:compact graph)))
      (let ((graph (org-glance-test:reopen graph)))
        (should (equal segments-before (org-glance-test:sealed-segments graph)))
        (should (= 2 (org-glance-test:count-records graph)))
        (should (equal '("a" "b") (org-glance-test:ids graph)))))))

(ert-deftest org-glance-test:segments-freshness-signal ()
  "The `headline-meta-path' mtime advances on insert, delete, seal and compact."
  (org-glance-test:with-graph graph
    (let ((org-glance-graph-segment-max-bytes (* 256 1024))
          (org-glance-graph-compact-segment-count 1000)
          (signal (org-glance-graph:headline-meta-path graph)))
      (cl-flet ((backdate () (set-file-times signal (time-subtract (current-time) 100)))
                (mtime () (file-attribute-modification-time (file-attributes signal))))
        (backdate)
        (let ((before (mtime)))
          (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
          (should (time-less-p before (mtime))))
        (backdate)
        (let ((before (mtime)))
          (org-glance-graph:delete graph "a")
          (should (time-less-p before (mtime))))
        (backdate)
        (let ((before (mtime)))
          (org-glance-graph--seal graph)
          (should (time-less-p before (mtime))))
        (backdate)
        (let ((before (mtime)))
          (org-glance-graph:compact graph)
          (should (time-less-p before (mtime))))))))

(provide 'test-segments)
;;; test-segments.el ends here
