;;; test-cache-readers.el --- Read connection lifecycle -*- lexical-binding: t; -*-

(require 'test-helpers)

(ert-deftest org-glance-test:family-case-warm-upgrade ()
  "A format 2 directory proof may hide an immutable owner under an empty Row."
  (with-temp-directory root
    (let* ((graph (org-glance-graph root))
           (dir (f-join (org-glance-graph:data-path graph) "ar" "ticle")))
      (org-glance-version:write-snapshot
       dir "Article" nil "glance" (org-glance-test:org-with-id "* First" "Article"))
      (org-glance-cache:rebuild graph)
      ;; Reproduce the old cache while retaining its current directory stamps.
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (sqlite-execute db "PRAGMA foreign_keys=ON")
        (sqlite-execute db "DELETE FROM source")
        (sqlite-execute db "DELETE FROM headline_family")
        (sqlite-execute
         db "INSERT INTO headline_family VALUES('article','empty',NULL,'','',0,0)")
        (sqlite-execute db "UPDATE configuration_dependency SET format=2"))
      (org-glance-cache:close-readers graph)
      (remhash (org-glance-graph:directory graph) org-glance-graph:list))
    (let ((graph (org-glance-graph root)))
      (should (equal '("Article") (mapcar #'org-glance-headline-metadata:id
                                          (org-glance-graph:headlines graph))))
      (should (equal "First" (org-glance-headline-metadata:title
                              (org-glance-graph:live-meta graph "Article")))))))

(ert-deftest org-glance-test:family-case-warm-rename ()
  "Directory spelling changes invalidate the path even with identical events."
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-graph:headline-data-path graph "abMixed"))
           (moved (f-join (file-name-directory dir) "mixed"))
           (root (org-glance-version:write-snapshot
                  dir "abMixed" nil "glance" (org-glance-test:org-with-id "* First" "abMixed"))))
      (org-glance-cache:rebuild graph)
      (rename-file dir (concat dir "-temporary"))
      (rename-file (concat dir "-temporary") moved)
      (org-glance-cache:refresh graph)
      (should (equal (f-join moved "versions" (org-glance-version:id root) "data.org")
                     (plist-get (org-glance-cache:material-state graph "abMixed") :path))))))

(ert-deftest org-glance-test:cache-reader-reuses-one-open-for-warm-reads ()
  "One hundred reads share one connection and end every transaction."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-cache:close-readers graph)
    (let ((opens 0) (open (symbol-function 'sqlite-open)) connection)
      (cl-letf (((symbol-function 'sqlite-open)
                 (lambda (&rest args) (cl-incf opens) (apply open args))))
        (dotimes (_ 100)
          (org-glance-cache--read-db
           graph (lambda (db)
                   (if connection (should (eq connection db)) (setq connection db))
                   (should (equal '((1)) (sqlite-select db "PRAGMA query_only"))))))
        (should (= opens 1)))
      (sqlite-execute connection "BEGIN")
      (sqlite-commit connection)
      (org-glance-cache:close-readers graph)
      (should-error (sqlite-select connection "SELECT 1") :type 'error))))

(ert-deftest org-glance-test:cache-reader-sees-external-commits-in-fresh-snapshots ()
  "A reused reader releases its snapshot and sees another connection's commit."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (let (reader)
        (should (equal '(("Alpha"))
                       (org-glance-cache--read-db
                        graph (lambda (db)
                                (setq reader db)
                                (sqlite-select db "SELECT title FROM headline")))))
        (sqlite-execute writer "UPDATE headline SET title='Peer'")
        (should (equal '(("Peer"))
                       (org-glance-cache--read-db
                        graph (lambda (db)
                                (should (eq reader db))
                                (sqlite-select db "SELECT title FROM headline")))))))))

(ert-deftest org-glance-test:cache-reader-errors-and-quits-release-leases ()
  "An aborted callback retires its connection and the next read succeeds."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (dolist (kind '(error quit org-glance-cache-reader-replaced))
      (let (failed (calls 0))
        (condition-case err
            (org-glance-cache--read-db
             graph (lambda (db) (setq failed db) (cl-incf calls)
                     (signal kind '("abort"))))
          ((error quit) (should (eq kind (car err)))))
        (should (= 1 calls))
        (should-error (sqlite-select failed "SELECT 1") :type 'error)
        (should (equal '((1))
                       (org-glance-cache--read-db
                        graph (lambda (db)
                                (should-not (eq db failed))
                                (sqlite-select db "SELECT 1")))))))))

(ert-deftest org-glance-test:cache-reader-nested-reads-preserve-the-outer-snapshot ()
  "A nested read uses a separate connection and leaves its parent pinned."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (let (nested outer)
        (org-glance-cache--read-db
         graph (lambda (db)
                 (setq outer db)
                 (should (equal '(("Alpha")) (sqlite-select db "SELECT title FROM headline")))
                 (sqlite-execute writer "UPDATE headline SET title='Peer'")
                 (org-glance-cache--read-db
                  graph (lambda (other)
                          (setq nested other)
                          (should-not (eq db other))
                          (should (equal '(("Peer")) (sqlite-select other "SELECT title FROM headline")))))
                 (should (equal '(("Alpha")) (sqlite-select db "SELECT title FROM headline")))))
        (should-error (sqlite-select nested "SELECT 1") :type 'error)
        (org-glance-cache--read-db
         graph (lambda (db)
                 (should (eq db outer))
                 (should (equal '(("Peer")) (sqlite-select db "SELECT title FROM headline")))))))))

(ert-deftest org-glance-test:cache-reader-reopens-replaced-and-missing-files ()
  "Reopen replacements and repair missing caches before public point reads."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (let* ((path (org-glance-cache:path graph))
           (replacement (concat path ".replacement"))
           (old (org-glance-cache--read-db graph #'identity)))
      (org-glance-test:with-sqlite (writer path)
        (sqlite-execute writer "VACUUM INTO ?" (vector replacement)))
      (org-glance-cache:close-readers graph)
      (dolist (suffix '("-wal" "-shm"))
        (ignore-errors (delete-file (concat path suffix))))
      (setq old (org-glance-cache--read-db graph #'identity))
      (should (= 1 (length (org-glance-cache:headlines graph))))
      (org-glance-test:with-sqlite (writer replacement)
        (sqlite-execute writer "UPDATE headline_family SET state='deleted'"))
      (rename-file replacement path t)
      (should (equal '(("Alpha"))
                     (org-glance-cache--read-db
                      graph (lambda (db)
                              (should-not (eq db old))
                              (should-not (org-glance-cache--read-projection db))
                              (sqlite-select db "SELECT title FROM headline")))))
      (should-error (sqlite-select old "SELECT 1") :type 'error)
      (org-glance-cache:close-readers graph)
      (delete-file path)
      (should-not (org-glance-cache--read-db graph #'identity t))
      (should-not (file-exists-p path))
      (should (equal "Alpha" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "a"))))
      (should (file-exists-p path)))))

(ert-deftest org-glance-test:cache-reader-reload-retires-pooled-connections ()
  "Reload the cache library and release each reader when its lease ends."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "reload" "* TODO Existing"))
    (let ((library (symbol-file 'org-glance-cache:close-readers 'defun)) idle active)
      (org-glance-cache--read-db graph (lambda (db) (setq idle db)))
      (load library nil t t)
      (should-error (sqlite-select idle "SELECT 1"))
      (org-glance-cache--read-db
       graph
       (lambda (db)
         (setq active db)
         (load library nil t t)
         (should-not org-glance-cache--readers)
         (should (equal '((1)) (sqlite-select db "SELECT 1")))))
      (should-error (sqlite-select active "SELECT 1"))
      (should (equal '("TODO") (org-glance-graph:states graph)))
      (should (equal "Existing" (org-glance-headline-metadata:title
                                  (car (plist-get (org-glance-cache:authority graph) :headlines))))))))

(ert-deftest org-glance-test:cache-reader-retirement-defers-active-close ()
  "Explicit retirement preserves an active transaction until it returns."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (let ((reader (org-glance-cache--read-db
                   graph (lambda (db)
                           (org-glance-cache:close-readers graph)
                           (should (equal '((1)) (sqlite-select db "SELECT 1")))
                           db))))
      (should-error (sqlite-select reader "SELECT 1") :type 'error)
      (should (equal '((1)) (org-glance-cache--read-db
                             graph (lambda (db) (sqlite-select db "SELECT 1"))))))))

(ert-deftest org-glance-test:cache-reader-lru-evicts-idle-connections ()
  "The reader limit evicts the least recently used idle graph."
  (let ((org-glance-cache--readers nil)
        (org-glance-cache--reader-limit 2))
    (org-glance-test:with-graph first
      (org-glance-test:with-graph second
        (org-glance-test:with-graph third
          (dolist (graph (list first second third))
            (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha")))
          (org-glance-cache:close-readers)
          (let ((one (org-glance-cache--read-db first #'identity))
                (two (org-glance-cache--read-db second #'identity)))
            (org-glance-cache--read-db first #'identity)
            (org-glance-cache--read-db third #'identity)
            (should (= 2 (length org-glance-cache--readers)))
            (should (equal '((1)) (sqlite-select one "SELECT 1")))
            (should-error (sqlite-select two "SELECT 1") :type 'error)))))))

(ert-deftest org-glance-test:cache-reader-staging-connections-are-private ()
  "A staging read neither borrows nor retains the ordinary graph reader."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (let* ((live (org-glance-cache--read-db graph #'identity))
           (staged (let ((org-glance-cache--staging-path (org-glance-cache:path graph)))
                     (org-glance-cache--read-db graph #'identity))))
      (should-not (eq live staged))
      (should-error (sqlite-select staged "SELECT 1") :type 'error)
      (should (eq live (org-glance-cache--read-db graph #'identity))))))

(ert-deftest org-glance-test:cache-reader-replacement-during-pin-retries-before-callback ()
  "Replacement during snapshot admission retries without replaying the callback."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (let* ((path (org-glance-cache:path graph))
           (replacement (concat path ".replacement"))
           (identity (symbol-function 'org-glance-cache--file-identity))
           (checks 0) (calls 0))
      (org-glance-test:with-sqlite (writer path)
        (sqlite-execute writer "VACUUM INTO ?" (vector replacement)))
      (org-glance-cache:close-readers graph)
      (cl-letf (((symbol-function 'org-glance-cache--file-identity)
                 (lambda (candidate)
                   (when (= 2 (cl-incf checks))
                     (rename-file replacement path t))
                   (funcall identity candidate))))
        (should (equal '(("Alpha"))
                       (org-glance-cache--read-db
                        graph (lambda (db)
                                (cl-incf calls)
                                (sqlite-select db "SELECT title FROM headline"))))))
      (should (= 1 calls))
      (should (= 4 checks)))))

(ert-deftest org-glance-test:cache-reader-empty-wal-preserves-overview-receipt ()
  "An empty read-created WAL preserves the receipt; a committed frame changes it."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-cache:close-readers graph)
    (let* ((before (org-glance-overview--dependency graph nil))
           (path (org-glance-cache:path graph))
           (wal (concat path "-wal")))
      (org-glance-cache--read-db graph #'identity)
      (should (file-exists-p wal))
      (should (zerop (file-attribute-size (file-attributes wal))))
      (should (equal before (org-glance-overview--dependency graph nil)))
      (org-glance-test:with-sqlite (writer path)
        (sqlite-execute writer "UPDATE headline SET title='Peer'"))
      (should (> (file-attribute-size (file-attributes wal)) 0))
      (should-not (equal before (org-glance-overview--dependency graph nil))))))

(defun org-glance-test--picker-prompt (command)
  "Cancel interactive COMMAND at the prompt and return its collection."
  (org-glance-test:offering (offered (signal 'quit nil))
    (condition-case nil (call-interactively command)
      (quit (or offered (ert-fail "Quit before the picker prompt"))))))

(ert-deftest org-glance-test:picker-progress ()
  "Delay and throttle row feedback, then clear it even on failure."
  (let ((noninteractive nil) (inhibit-message nil)
        (now 0.0) echo messages)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
              ((symbol-function 'current-message) (lambda () echo))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (setq echo (and format (apply #'format format args)))
                 (push echo messages)
                 echo))
              ((symbol-function 'org-glance-cache:headlines)
               (lambda (_graph)
                 (org-glance-cache--map-projection
                  'headlines (lambda (row) (setq now (/ row 1000.0)) row)
                  (number-sequence 1 256)))))
      (should-error
       (org-glance-view:picker-projection
        nil nil (lambda (_rows) (error "Cancelled"))))
      (should (equal messages '(nil "Reading headlines [######------] 50%")))
      (should-not echo))))

(ert-deftest org-glance-test:picker-reuses-final-candidates ()
  "Alternate pickers without rebuilding labels or tags until a peer commit."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* TODO Alpha :work:" "[[https://example.com]]")
      (org-glance-test:headline "b" "* TODO Alpha :work:")
      (org-glance-test:headline "c" "* TODO Charlie :home:" "[[https://example.com]]"))
    (let ((org-glance-graph graph) (org-glance-filter-spec nil)
          (label (symbol-function 'org-glance-material:label))
          (tags (symbol-function 'org-glance-graph:tags))
          (labels 0) (sorts 0))
      (cl-letf (((symbol-function 'org-glance-material:label)
                 (lambda (meta) (cl-incf labels) (funcall label meta)))
                ((symbol-function 'org-glance-graph:tags)
                 (lambda (&rest args) (cl-incf sorts) (apply tags args))))
        (dotimes (round 2)
          (let ((open (org-glance-test--picker-prompt 'org-glance-open))
                (overview (org-glance-test--picker-prompt 'org-glance-overview))
                (material (org-glance-test--picker-prompt 'org-glance-materialize)))
            (should (equal (mapcar #'car open) '("[work] Alpha" "[home] Charlie")))
            (should (equal overview '("home" "work")))
            (should (equal (mapcar #'car material)
                           '("[work] Alpha ·a" "[work] Alpha ·b" "[home] Charlie")))
            (should (equal (mapcar (lambda (entry) (org-glance-headline-metadata:id (cdr entry)))
                                   material)
                           '("a" "b" "c")))
            (if (zerop round)
                (progn
                  (should (and (> labels 0) (> sorts 0)))
                  (setq labels 0 sorts 0)
                  (dolist (collection (list open overview material))
                    (aset (if (consp (car collection)) (caar collection) (car collection)) 0 ?x)
                    (setcar collection nil)
                    (setcdr collection nil)))
              (should (= 0 labels sorts)))))
        (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
          (sqlite-execute writer
                          "UPDATE headline_family SET state='deleted' WHERE logical_id IN ('b','c')"))
        (dolist (command '(org-glance-open org-glance-materialize))
          (should (equal (mapcar #'car (org-glance-test--picker-prompt command))
                         '("[work] Alpha"))))
        (should (equal (org-glance-test--picker-prompt 'org-glance-overview) '("work")))))))

(ert-deftest org-glance-test:picker-respects-live-filters-and-labels ()
  "Recheck dynamic predicates, done keywords and link rendering at each prompt."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* TODO [[id:x][Alpha]]")
      (org-glance-test:headline "b" "* DONE Beta"))
    (let* ((org-glance-graph graph) (org-glance-filter-spec '(:done nil))
           (org-done-keywords '("DONE"))
           (wanted "a")
           (keep (lambda (meta) (equal (org-glance-headline-metadata:id meta) wanted))))
      (cl-flet ((labels () (mapcar #'car (org-glance-test--picker-prompt 'org-glance-materialize))))
        (should (equal (labels) '("Alpha")))
        (let ((org-done-keywords '("TODO"))) (should (equal (labels) '("Beta"))))
        (let ((org-link-bracket-re "never-match"))
          (should (equal (labels) '("[[id:x][Alpha]]"))))
        (should (equal (labels) '("Alpha")))
        (let ((org-glance-filter-spec (list :where keep)))
          (dolist (item '(("a" "Alpha") ("b" "Beta")))
            (setq wanted (car item))
            (should (equal (labels) (cdr item)))
            (should (equal (mapcar #'car (org-glance-material:candidates graph keep))
                           (cdr item)))))))))

(ert-deftest org-glance-test:picker-rechecks-inherited-case-tables ()
  "Reflect changes to an inherited case mapping in tags and labels."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* Alpha :abc:" "[[https://example.com]]"))
    (with-temp-buffer
      (let ((org-glance-graph graph) (org-glance-filter-spec nil)
            (parent (copy-case-table (standard-case-table)))
            (child (make-char-table 'case-table)))
        (set-char-table-parent child parent)
        (set-case-table child)
        (cl-flet ((choices ()
                    (list (org-glance-test--picker-prompt 'org-glance-overview)
                          (caar (org-glance-test--picker-prompt 'org-glance-open))
                          (caar (org-glance-test--picker-prompt 'org-glance-materialize)))))
          (should (equal (choices) '(("abc") "[abc] Alpha" "[abc] Alpha")))
          (aset parent ?a ?z)
          (should (equal (choices) '(("zbc") "[zbc] Alpha" "[zbc] Alpha"))))))))

(ert-deftest org-glance-test:picker-isolates-dynamic-tag-comparisons ()
  "Keep temporary Dash comparisons local to each tag prompt."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* Alpha :home:")
      (org-glance-test:headline "b" "* Beta :work:"))
    (let ((org-glance-graph graph)
          (by-length (lambda (a b) (= (length a) (length b)))))
      (dotimes (_ 2)
        (let ((-compare-fn by-length))
          (should (equal (org-glance-test--picker-prompt 'org-glance-overview) '("home"))))
        (should (equal (org-glance-test--picker-prompt 'org-glance-overview) '("home" "work")))))))

(ert-deftest org-glance-test:picker-budget-covers-done-keyword-setup ()
  "Derive done keywords once under the preparation budget before each prompt."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* TODO Alpha" "[[https://example.com]]"))
    (let ((org-glance-graph graph) (org-glance-filter-spec '(:done nil))
          (resolve (symbol-function 'org-glance--done-keywords))
          (caller (/ org-glance-view:picker-gc-threshold-bytes 2))
          observed)
      (dolist (command '(org-glance-open org-glance-materialize))
        (let ((org-done-keywords nil) (gc-cons-threshold caller) budgets)
          (cl-letf (((symbol-function 'org-glance--done-keywords)
                     (lambda ()
                       (unless org-done-keywords (push gc-cons-threshold budgets))
                       (funcall resolve))))
            (org-glance-test:offering (offered (throw 'prompt gc-cons-threshold))
              (should (= caller (catch 'prompt (call-interactively command))))
              (should (equal (mapcar #'car offered) '("Alpha")))))
          (should (= caller gc-cons-threshold))
          (push (nreverse budgets) observed)))
      (should (equal observed (make-list 2 (list org-glance-view:picker-gc-threshold-bytes)))))))

(ert-deftest org-glance-test:picker-projection-reuses-unchanged-snapshots ()
  "Warm pickers avoid scans and decoding and refresh after peer commits."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "a" "* Alpha :work:")
      (org-glance-test:headline "b" "* Beta :home:"))
    (org-glance-cache:headlines graph)
    (let ((compute (symbol-function 'org-glance-cache--compute-projection))
          (decode (symbol-function 'org-glance-headline-metadata:deserialize))
          (scans 0) (decodes 0))
      (cl-letf (((symbol-function 'org-glance-cache--compute-projection)
                 (lambda (&rest args) (cl-incf scans) (apply compute args)))
                ((symbol-function 'org-glance-headline-metadata:deserialize)
                 (lambda (record) (cl-incf decodes) (funcall decode record))))
        (let ((rows (org-glance-cache:headlines graph)))
          (setcdr rows nil)
          (should (= 2 (length (org-glance-cache:headlines graph)))))
        (dotimes (_ 10)
          (should (= 2 (length (org-glance-material:candidates graph))))
          (let ((org-glance-graph graph))
            (cl-letf (((symbol-function 'completing-read)
                       (lambda (_prompt tags &rest _)
                         (should (equal '("home" "work") tags)) "work")))
              (should (equal "work" (org-glance-view:completing-read-tag))))))
        (should (= 0 scans decodes))
        (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
          (sqlite-execute writer
                          "UPDATE headline_family SET state='deleted' WHERE logical_id='a'"))
        (should (equal '("b") (mapcar #'org-glance-headline-metadata:id
                                     (org-glance-cache:headlines graph))))
        (should (= 1 scans))
        (org-glance-cache:headlines graph)
        (should (= 1 scans))))))

(ert-deftest org-glance-test:authority-reuses-pinned-reader ()
  "Reuse a committed authority snapshot and admit the next peer generation."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-cache:close-readers graph)
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (let ((compute (symbol-function 'org-glance-cache--compute-authority))
            (scans 0))
        (cl-letf (((symbol-function 'org-glance-cache--compute-authority)
                   (lambda (db) (cl-incf scans) (funcall compute db))))
          (let* ((first (org-glance-cache:authority graph))
                 (families (plist-get first :families)))
            (setcar (car families) "caller-owned")
            (should (equal "a" (caar (plist-get (org-glance-cache:authority graph) :families))))
            (should (= 1 scans)))
          (org-glance-cache--read-db
           graph
           (lambda (db)
             (sqlite-execute writer "UPDATE headline_family SET state='deleted' WHERE logical_id='a'")
             (should (equal "live" (cadar (plist-get (org-glance-cache--read-authority db) :families)))))
           nil t)
          (should (equal "deleted" (cadar (plist-get (org-glance-cache:authority graph) :families))))
          (should (= 2 scans)))))))

(ert-deftest org-glance-test:cache-classifies-by-default ()
  "A workflow edit affects default reads before the committed rows refresh."
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (org-glance-graph:add graph (org-glance-test:headline "a" "* PLAN Alpha"))
      (org-glance-test:publish-config graph
       "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
      (cl-flet ((state ()
                  (org-glance-headline-metadata:state
                   (org-glance-graph:live-meta graph "a"))))
        (should (equal "PLAN" (state)))
        (let ((org-glance-cache-classify-on-read nil))
          (should (equal "" (state))))))))

(ert-deftest org-glance-test:classified-picker-reuses-committed-receipts ()
  "Reuse decoded rows and parse only newly recognized heading forms."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (active "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
          (inactive "{\"format\":1,\"todoCycles\":[{\"inactive\":[\"PLAN\"]}]}")
          (plain "{\"format\":1}")
          (parse (symbol-function 'org-element-headline-parser))
          (decode (symbol-function 'org-glance-headline-metadata:deserialize))
          (encode (symbol-function 'org-glance-headline-metadata:serialize))
          (allocate (symbol-function 'generate-new-buffer)))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph active)
        (dolist (entry '(("changed" . "* PLAN [#A] Entry :work:")
                         ("changed-two" . "* PLAN Other :work:")
                         ("stable" . "* TODO Stable :work:")
                         ("tabbed" . "* PLAN\tTabbed :work:")))
          (let ((id (car entry)))
            (org-glance-version:write-snapshot
             (org-glance-graph:headline-data-path graph id) id nil "test"
             (org-glance-test:org-with-id (cdr entry) id) 0)))
        (org-glance-cache:reconcile-inventory graph t)
        (let* ((held (org-glance-cache:headlines graph))
               (filter '(:tags (work)))
               (tagged (org-glance-cache:headlines-for-filter graph filter)))
          (should (equal held tagged))
          (should (equal '("PLAN" "PLAN" "TODO" "") (mapcar #'org-glance-headline-metadata:state held)))
          (dolist (sample (list (list active "PLAN" 0) (list inactive "PLAN" 0)
                                (list plain "" 2) (list active "PLAN" 0) (list plain "" 0)))
            (pcase-let ((`(,config ,state ,expected) sample))
              (org-glance-test:publish-config graph config)
              (let ((parses 0) (decodes 0) (encodes 0) (buffers 0))
                (cl-letf (((symbol-function 'json-parse-string)
                           (lambda (&rest _) (ert-fail "A resident picker decoded JSON")))
                          ((symbol-function 'org-element-headline-parser)
                           (lambda (&rest args) (cl-incf parses) (apply parse args)))
                          ((symbol-function 'generate-new-buffer)
                           (lambda (&rest args) (cl-incf buffers) (apply allocate args)))
                          ((symbol-function 'org-glance-headline-metadata:serialize)
                           (lambda (metadata) (cl-incf encodes) (funcall encode metadata)))
                          ((symbol-function 'org-glance-headline-metadata:deserialize)
                           (lambda (record) (cl-incf decodes) (funcall decode record))))
                  (setq buffers 0)
                  (let ((rows (org-glance-cache:headlines graph)))
                    (should (equal rows (org-glance-cache:headlines-for-filter graph filter)))
                    (should (equal (car rows) (org-glance-cache:headline graph "changed")))
                    (should (equal (list state state "TODO" "") (mapcar #'org-glance-headline-metadata:state rows)))
                    (should (equal (if (equal state "PLAN") "Entry" "PLAN [#A] Entry")
                                   (org-glance-headline-metadata:title (car rows))))
                    (should (eq (unless (string-empty-p state) ?A)
                                (org-glance-headline-metadata:priority (car rows))))))
                (should (= expected parses))
                (should (= 0 decodes encodes))
                (should (= (if (> expected 0) 1 0) buffers)))))
          (should (equal "PLAN" (org-glance-headline-metadata:state (car held)))))))))

(ert-deftest org-glance-test:classified-frame-isolates-nested-point-parser ()
  "Keep held and current rows intact when parsing runs a nested point read."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (parse (symbol-function 'org-element-headline-parser)) nested)
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
        (dolist (entry '(("a" . "* PLAN First :work:") ("b" . "* PLAN Second :work:")))
          (org-glance-version:write-snapshot
           (org-glance-graph:headline-data-path graph (car entry)) (car entry) nil "test"
           (org-glance-test:org-with-id (cdr entry) (car entry)) 0))
        (org-glance-cache:reconcile-inventory graph t)
        (let ((held (org-glance-cache:headlines graph)))
          (org-glance-test:publish-config graph "{\"format\":1}")
          (cl-letf (((symbol-function 'org-element-headline-parser)
                     (lambda (&rest args)
                       (when (and (not nested) (looking-at-p "\\* PLAN First"))
                         (setq nested t)
                         (setq nested (org-glance-cache:headline graph "b")))
                       (apply parse args))))
            (let* ((outer (org-glance-cache:headlines graph))
                   (again (org-glance-cache:headlines graph))
                   (titles (lambda (rows) (mapcar #'org-glance-headline-metadata:title rows))))
              (should (equal "PLAN Second" (org-glance-headline-metadata:title nested)))
              (should (equal '("First" "Second") (funcall titles held)))
              (should (equal '("PLAN First" "PLAN Second") (funcall titles outer)))
              (should (equal outer again)))))))))

(ert-deftest org-glance-test:classified-lease-mixes-points-and-selections ()
  "Share receipt decoding without sharing base and effective read results."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (parse (symbol-function 'json-parse-string)))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph "{\"format\":1}")
        (org-glance-graph:add graph (org-glance-test:headline "a" "* PLAN Alpha :work:"))
        (org-glance-test:publish-config graph
         "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
        (dolist (order '((point searchable live tagged) (tagged live searchable point)))
          (org-glance-cache:close-readers graph)
          (let ((payloads 0))
            (cl-letf (((symbol-function 'json-parse-string)
                       (lambda (text &rest arguments)
                         (when (string-search "_orgHeading" text) (cl-incf payloads))
                         (apply parse text arguments))))
              (org-glance-cache--read-db
               graph
               (lambda (db)
                 (dolist (selector order)
                   (let ((row (pcase selector
                                ('point (org-glance-cache--headline db "a"))
                                ('tagged (car (org-glance-cache--read-tag-candidates db '("work"))))
                                (_ (car (org-glance-cache--read-projection db (eq selector 'live)))))))
                     (should (equal "PLAN" (org-glance-headline-metadata:state row)))
                     (should (equal "Alpha" (org-glance-headline-metadata:title row))))))
               nil t))
            (should (= 1 payloads))))))))

(ert-deftest org-glance-test:classified-lease-validates-dependency-and-receipts ()
  "Repair invalid proofs with covered rows and keep rows with corrupt receipts."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (select (symbol-function 'sqlite-select))
          (proofs 0) (requests 0))
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
        (org-glance-test:publish-config graph "{\"format\":1}")
        (org-glance-graph:add graph (org-glance-test:headline "a" "* PLAN Alpha"))
        (org-glance-cache:reconcile-inventory graph t)
        (org-glance-test:publish-config graph
         "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}"))
      (org-glance-cache:close-readers graph)
      (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
        (let ((old (caar (sqlite-select writer "SELECT fingerprint FROM configuration_dependency"))))
          (cl-letf (((symbol-function 'sqlite-select)
                     (lambda (db sql &rest arguments)
                       (when (string-search "SELECT format,fingerprint FROM configuration_dependency" sql)
                         (cl-incf proofs))
                       (apply select db sql arguments)))
                    ((symbol-function 'org-glance-cache:refresh-async)
                     (lambda (_ &optional initial) (when initial (cl-incf requests)))))
            (dotimes (_ 2)
              (should (equal "Alpha" (org-glance-headline-metadata:title
                                      (org-glance-cache:headline graph "a")))))
            (should (= 1 proofs))
            (should (= 0 requests))
            (sqlite-execute writer "UPDATE configuration_dependency SET fingerprint='malformed'")
            (should (equal "Alpha" (org-glance-headline-metadata:title
                                    (org-glance-cache:headline graph "a"))))
            (should (= 2 proofs))
            (should (= 1 requests))
            (sqlite-execute writer "UPDATE configuration_dependency SET fingerprint=?" (vector old))
            (sqlite-execute writer "UPDATE org_headline SET record=json_set(record,'$._orgTodo',json('[3]'))")
            (sqlite-execute writer "UPDATE headline_projection SET record_payload=json_set(record_payload,'$._orgHeading[1]',3)")
            (should (equal "PLAN Alpha" (org-glance-headline-metadata:title
                                         (car (org-glance-cache:headlines graph)))))
            (should (= 3 proofs))
            (should (= 2 requests))))))))

(defun org-glance-test--classified-shadow-identity (damage)
  "Require the valid family row after DAMAGE changes the shadow identity."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (org-glance-graph:add graph (org-glance-test:headline "1" "* TODO Alpha :work:"))
      (let ((family (org-glance-cache:metadata graph "1")))
        (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
          (sqlite-execute writer (concat "UPDATE org_headline SET record=" damage)))
        (cl-letf (((symbol-function 'org-glance-cache--wait-for-refresh)
                   (lambda (&rest _) (ert-fail "Valid family row required repair")))
                  ((symbol-function 'org-glance-cache:refresh-async)
                   (lambda (&rest _) (ert-fail "Valid family row queued repair"))))
          (should (equal (list family family (list family) (list family) '("TODO"))
                         (list (org-glance-graph:live-meta graph "1")
                               (org-glance-graph:get-headline graph "1")
                               (org-glance-cache:headlines graph)
                               (org-glance-cache:headlines-for-filter graph '(:tags ("work")))
                               (org-glance-graph:states graph)))))))))

(ert-deftest org-glance-test:classified-shadow-tag-membership ()
  "Select the same tagged Rows as a full read with an exact writer override."
  (let ((org-glance-cache-classify-on-read t))
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:with-graph graph
        (org-glance-test:publish-config graph "{\"format\":1}")
        (org-glance-graph:add graph (org-glance-test:headline "managed" "* WAITING Source :other:")
                              (org-glance-test:headline "read" "* READ Story :book:"))
        (org-glance-graph:insert
         graph '((:id "managed" :title "WAITING Source" :state "" :tags ["book"] :archived t)))
        (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"WAITING\"]}]}")
        (let ((spec '(:tags ("book")))
              (row (org-glance-cache:headline graph "managed")))
          (should (equal "WAITING" (org-glance-headline-metadata:state row)))
          (should (org-glance-headline-metadata:archived? row))
          (should (equal '("book") (org-glance-headline-metadata:tag-strings row)))
          (should (equal (mapcar #'org-glance-headline-metadata:id
                                 (cl-remove-if-not (org-glance-filter:predicate spec) (org-glance-cache:headlines graph)))
                         (mapcar #'org-glance-headline-metadata:id
                                 (org-glance-cache:headlines-for-filter graph spec)))))))))

(ert-deftest org-glance-test:classified-shadow-missing-identity ()
  (org-glance-test--classified-shadow-identity "'{}'"))

(ert-deftest org-glance-test:classified-shadow-wrong-identity ()
  (org-glance-test--classified-shadow-identity "json_set(record,'$.id','b')"))

(ert-deftest org-glance-test:classified-shadow-numeric-identity ()
  (org-glance-test--classified-shadow-identity "json_set(record,'$.id',1)"))

(ert-deftest org-glance-test:overview-requires-source-declarations-for-every-row ()
  "Refuse incomplete Overview results while preserving ordinary metadata."
  (dolist (classify '(nil t))
    (org-glance-test:with-graph graph
      (let ((org-glance-cache-classify-on-read classify)
            (filters '((:done t) (:done t :tags ("work")))))
        (org-glance-test:publish-config graph "{\"format\":1}")
        (dolist (id '("a" "b"))
          (org-glance-version:write-snapshot
           (org-glance-graph:headline-data-path graph id) id nil "test"
           (concat "#+TODO: NEXT | LOCAL\n"
                   (org-glance-test:org-with-id "* LOCAL Alpha :work:" id)) 0))
        (org-glance-cache:reconcile-inventory graph t)
        (let ((settings (org-glance-config:current graph)))
          (dolist (filter filters)
            (should (= 2 (length (car (org-glance-overview--json-rows graph filter settings))))))
          (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
            (dolist (receipt '(nil "null" "[3]" "[[9,4,\"NEXT | LOCAL\"]]" "[[1,10,3]]"))
              (dolist (source '(("headline_projection" . "record_payload") ("org_headline" . "record")))
                (let ((column (cdr source)))
                  (sqlite-execute writer
                                  (format "UPDATE %s SET %s=%s WHERE json_extract(%s,'$.id')='a'"
                                          (car source) column
                                          (format (if receipt "json_set(%s,'$._orgTodo',json(?))"
                                                    "json_remove(%s,'$._orgTodo')") column)
                                          column)
                                  (when receipt (vector receipt)))))
              (should (equal "LOCAL" (org-glance-headline-metadata:state
                                      (org-glance-cache:headline graph "a"))))
              (should (= 2 (length (org-glance-cache:headlines graph))))
              (dolist (filter filters)
                (let ((failure (should-error (org-glance-overview--json-rows graph filter settings))))
                  (should (string-search (format org-glance-cache--census-required-format "a")
                                         (error-message-string failure))))))))))))

(ert-deftest org-glance-test:classified-receipts-follow-local-bare-keyword-syntax ()
  "Read a bare keyword receipt authored with the other Org delimiter rule."
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t)
          (source (org-glance-test:org-with-id "* PLAN" "a")))
      (org-glance-test:publish-config graph
       "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}")
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "a") "a" nil "test" source 0)
      (org-glance-cache:reconcile-inventory graph t)
      (let* ((expected (org-glance-graph--parse-blob graph source))
             (bare (equal "PLAN" (org-glance-headline:state expected)))
             (other (if bare (vector "" "PLAN") (vector "PLAN" ""))))
        (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
          (dolist (projection '(("headline_projection" . "record_payload") ("org_headline" . "record")))
            (sqlite-execute writer
                            (format "UPDATE %s SET %s=json_set(%s,'$.state',?,'$.title',?)"
                                    (car projection) (cdr projection) (cdr projection)) other)))
        (let ((point (org-glance-cache:headline graph "a")))
          (should (equal point (car (org-glance-cache:headlines graph))))
          (should (equal (org-glance-headline:state expected) (org-glance-headline-metadata:state point)))
          (should (equal (org-glance-headline:title expected) (org-glance-headline-metadata:title point))))))))

(ert-deftest org-glance-test:picker-projection-keeps-pinned-snapshots ()
  "A peer commit during a read invalidates reuse on the following snapshot."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "a" "* Alpha"))
    (org-glance-cache:headlines graph)
    (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
      (org-glance-cache--read-db
       graph (lambda (db)
               (sqlite-execute writer
                               "UPDATE headline_family SET state='deleted' WHERE logical_id='a'")
               (should (= 1 (length (org-glance-cache--read-projection db))))))
      (org-glance-cache--read-db
       graph (lambda (db)
               (should-not (org-glance-cache--read-projection db)))))))

(ert-deftest org-glance-test:overview-selection-restores-gc-before-prompt ()
  "Overview prepares tags with bounded allocation and restores policy at input."
  (dolist (threshold (list 800000 (* 128 1024 1024)))
    (let ((gc-cons-threshold threshold)
          (org-glance-graph (make-org-glance-graph)))
      (cl-letf (((symbol-function 'org-glance-cache:headlines)
                 (lambda (_graph)
                   (should (= gc-cons-threshold
                              (max threshold (* 64 1024 1024))))
                   (list (make-org-glance-headline-metadata :tags '("work")))))
                ((symbol-function 'completing-read)
                 (lambda (_prompt tags &rest _)
                   (should (= threshold gc-cons-threshold))
                   (car tags))))
        (should (equal "work" (org-glance-view:completing-read-tag)))))))

(ert-deftest org-glance-test:read-classification-picker-drops-deleted-rows ()
  (org-glance-test:with-graph graph
    (let ((org-glance-cache-classify-on-read t))
      (org-glance-graph:add graph
        (org-glance-test:headline "z" "* TODO Zulu :work:")
        (org-glance-test:headline "b" "* TODO Bravo :work:"))
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "a") "a" nil "test" "* TODO Alpha :work:\n" 0)
      (org-glance-cache:reconcile-families graph '("a"))
      (cl-labels ((ids (filter)
                    (mapcar (lambda (item) (org-glance-headline-metadata:id (cdr item)))
                            (org-glance-material:candidates graph filter))))
        (should (equal '("z" "b" "a") (ids nil)))
        (org-glance-graph:delete graph "z")
        (should (equal '("b" "a") (ids nil)))
        (org-glance-test:with-sqlite (writer (org-glance-cache:path graph))
          (sqlite-execute writer
                          "UPDATE headline_family SET state='deleted' WHERE logical_id='a'"))
        (should (equal '("b") (ids nil)))
        (should (equal '("b") (ids (org-glance-filter:predicate '(:tags ("work"))))))))))

(provide 'test-cache-readers)
;;; test-cache-readers.el ends here
