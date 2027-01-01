;;; test-change-log.el --- Change-log codec contracts -*- lexical-binding: t; -*-

(require 'ert)
(require 'test-helpers)
(require 'org-glance-change-log)

(ert-deftest org-glance-change-log-wire-invalid-offset ()
  (let ((bytes (org-glance-change-log:encode "put" "café-β" "root")))
    (should (equal (org-glance-change-log:scan bytes -1)
                   '(:offset -1 :records nil :blocked invalid-offset)))
    (should (equal (org-glance-change-log:scan bytes 31)
                   '(:offset 31 :records nil :blocked invalid-offset)))
    (should (equal (org-glance-change-log:scan bytes 29)
                   '(:offset 29 :records nil :blocked invalid-offset)))))

(ert-deftest org-glance-change-log-wire-effects ()
  (let ((bytes (encode-coding-string
                "[\"1\",\"move-in\",\"family\",\"event\"]\n" 'utf-8-unix)))
    (should (equal (org-glance-change-log:scan bytes 0)
                   '(:offset 0 :records nil :blocked malformed)))))

(ert-deftest org-glance-change-log-wire-bounds ()
  (let* ((family (make-string 4077 ?f))
         (bytes (org-glance-change-log:encode "put" family "e")))
    (should (= (length bytes) 4096))
    (should (equal (org-glance-change-log:scan bytes 0)
                   (list :offset 4096 :records (list (list 4096 "put" family "e"))
                         :blocked nil))))
  (should-error (org-glance-change-log:encode "put" (make-string 4078 ?f) "e"))
  (should (eq (plist-get (org-glance-change-log:scan (make-string 4097 32) 0)
                         :blocked)
              'line-too-large))
  (should (eq (plist-get (org-glance-change-log:scan (make-string 65537 32) 0)
                         :blocked)
              'segment-too-large))
  (should-not (org-glance-change-log:rollover-p 61440 4096))
  (should (org-glance-change-log:rollover-p 61441 4096)))

(ert-deftest org-glance-change-log-wire-segment-names ()
  (let ((case-fold-search t))
    (should (org-glance-change-log:writer-id-p "8f9769d9-e0b2-6b62-6790-111abca2f2a1"))
    (should-not (org-glance-change-log:writer-id-p "8F9769d9-e0b2-6b62-6790-111abca2f2a1"))
    (should-not (org-glance-change-log:writer-id-p "../00000000.jsonl"))
    (should (= (org-glance-change-log:segment-number "00000000.jsonl") 0))
    (should-not (org-glance-change-log:segment-number "1.jsonl"))
    (should-not (org-glance-change-log:segment-number "00000000.JSONL"))))

(defun org-glance-change-log-test--pilot-files (root)
  (when (file-directory-p root)
    (directory-files-recursively root "\\.jsonl\\'")))

(cl-defmacro org-glance-change-log-test--pilot ((graph enabled) &rest body)
  (declare (indent 1))
  `(with-temp-directory root
     (let ((org-glance-change-log-pilot-directory
            (pcase ,enabled
              ('t (file-name-as-directory root))
              ('other (concat root "-other"))))
           (org-glance-cache--change-log-timer nil))
       (let ((,graph (org-glance-graph root)))
         (unwind-protect
             (progn ,@body)
           (when (timerp org-glance-cache--change-log-timer)
             (cancel-timer org-glance-cache--change-log-timer))
           (org-glance-cache:close-readers ,graph)
           (remhash (org-glance-graph:directory ,graph) org-glance-graph:list))))))

(ert-deftest org-glance-change-log-wire-pilot-selection ()
  "Select a graph by its canonical directory only when enabled."
  (with-temp-directory root
    (let ((org-glance-change-log-pilot-directory nil)
          (graph (expand-file-name "graph" root)))
      (make-directory graph)
      (should-not (org-glance-change-log:pilot-p graph))
      (setq org-glance-change-log-pilot-directory (expand-file-name "alias" root))
      (make-symbolic-link graph org-glance-change-log-pilot-directory)
      (should (org-glance-change-log:pilot-p graph)))))

(ert-deftest org-glance-change-log-wire-pilot-save ()
  "Publish the Material child only when opted in, leaving normal saves alone."
  (dolist (enabled '(nil other t))
    (org-glance-change-log-test--pilot (graph enabled)
      (if (eq enabled t)
          (let ((timer org-glance-cache--change-log-timer))
            (should (timerp timer))
            (should (eq graph (org-glance-graph (org-glance-graph:directory graph))))
            (should (eq timer org-glance-cache--change-log-timer)))
        (should-not org-glance-cache--change-log-timer))
      (org-glance-graph:add graph (org-glance-test:headline "café-β" "* Original"))
      (org-glance-test:with-material (buffer graph "café-β")
        (org-glance-test:sed "Original" "Changed")
        (let* ((receipt (org-glance-material:save))
               (event (org-glance-version:id (org-glance-publication:version receipt)))
               (root (f-join (org-glance-graph:directory graph) ".org-glance" "log"))
               (files (org-glance-change-log-test--pilot-files root)))
          (should-not (buffer-modified-p))
          (if (not (eq enabled t))
              (should-not files)
            (should (= 1 (length files)))
            (let ((file (car files)))
              (should (equal "00000000.jsonl" (file-name-nondirectory file)))
              (should (org-glance-change-log:writer-id-p
                       (file-relative-name (directory-file-name (file-name-directory file)) root)))
              (should (equal (org-glance-change-log:encode "put" "café-β" event)
                             (f-read-bytes file))))))))))

(ert-deftest org-glance-change-log-wire-pilot-rollover ()
  "Keep sixteen maximum-size lines together and rotate before the next."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((dir (org-glance-graph:directory graph))
           (id (make-string 4077 ?f))
           (line (org-glance-change-log:encode "put" id "e")))
      (dotimes (_ 17) (org-glance-change-log:append-put dir nil id "e"))
      (let* ((files (sort (org-glance-change-log-test--pilot-files
                           (f-join dir ".org-glance" "log")) #'string<))
             (segments (org-glance-change-log:capture dir)))
        (should (equal '("00000000.jsonl" "00000001.jsonl")
                       (mapcar #'file-name-nondirectory files)))
        (should (equal (apply #'concat (make-list 16 line)) (f-read-bytes (car files))))
        (should (equal line (f-read-bytes (cadr files))))
        (should (= 2 (length segments)))
        (dolist (file files)
          (let ((key (concat "portable/"
                             (file-relative-name file (f-join dir ".org-glance" "log")))))
            (should (equal (f-read-bytes file) (cdr (assoc key segments))))))))))

(ert-deftest org-glance-change-log-wire-pilot-append-failure ()
  "Keep the committed title and receipt when log creation fails."
  (org-glance-change-log-test--pilot (graph t)
    (org-glance-graph:add graph (org-glance-test:headline "held" "* Original"))
    (org-glance-test:with-material (buffer graph "held")
      (let ((log (f-join (org-glance-graph:directory graph) ".org-glance" "log")))
        (when (file-directory-p log) (delete-directory log t))
        (org-glance-test:write log "occupied")
        (org-glance-test:sed "Original" "Changed")
        (let ((receipt (org-glance-material:save)))
          (should (eq 'projection-committed (org-glance-publication:phase receipt)))
          (should-not org-glance-material--pending)
          (should-not (buffer-modified-p))
          (should (equal "occupied" (f-read-text log)))
          (should (equal "Changed" (org-glance-headline-metadata:title
                                    (org-glance-cache:headline graph "held")))))
        (delete-file log)
        (org-glance-test:sed "Changed" "Retry")
        (org-glance-material:save)
        (should (= 1 (length (org-glance-change-log-test--pilot-files log))))))))

(ert-deftest org-glance-change-log-wire-pilot-no-alias ()
  "Reject linked writer and segment paths for capture and append."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((dir (org-glance-graph:directory graph))
           (log (f-join dir ".org-glance" "log"))
           (outside (f-join dir "outside"))
           (alias (f-join log "4277d6b7-7e00-4134-bb48-71e4b81370d8")))
      (org-glance-change-log:append-put dir nil "safe" "event")
      (let* ((segment (car (org-glance-change-log-test--pilot-files log)))
             (target (f-join outside "00000000.jsonl"))
             (bytes (f-read-bytes segment)))
        (make-directory outside)
        (rename-file segment target)
        (make-symbolic-link target segment)
        (make-symbolic-link outside alias)
        (should-not (org-glance-change-log:capture dir))
        (ignore-errors (org-glance-change-log:append-put dir nil "safe" "other"))
        (should (equal bytes (f-read-bytes target)))))))

(ert-deftest org-glance-change-log-wire-pilot-linked-after-discovery ()
  "Reject a directory alias introduced between discovery and capture."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((dir (org-glance-graph:directory graph))
           (outside (f-join dir "outside"))
           (discover (symbol-function 'org-glance-change-log:segments)))
      (org-glance-change-log:append-put dir nil "safe" "event")
      (let ((writer (f-parent (cadar (funcall discover dir)))))
        (org-glance-change-log:append-put dir t "other" "child")
        (cl-letf (((symbol-function 'org-glance-change-log:segments)
                   (lambda (root)
                     (prog1 (funcall discover root)
                       (rename-file writer outside)
                       (make-symbolic-link outside writer)))))
          (let ((capture (org-glance-change-log:capture dir)))
            (should (= 1 (length capture)))
            (should (string-prefix-p "local/" (caar capture)))
            (should (equal (cdar capture) (org-glance-change-log:encode "put" "other" "child")))))
        (should (file-symlink-p writer))))))

(defconst org-glance-change-log-test--peer
  "32ea43e7-cf4f-4f4a-9baa-961be327a529/00000000.jsonl")

(defun org-glance-change-log-test--peer-file (graph &optional local)
  (f-join (org-glance-graph:directory graph) ".org-glance"
          (if local "local/log" "log") org-glance-change-log-test--peer))

(defun org-glance-change-log-test--offset (graph &optional local)
  (org-glance-cache--with-db graph
    (lambda (db)
      (org-glance-cache:log-cursor
       db (concat (if local "local/" "portable/") org-glance-change-log-test--peer)))))

(ert-deftest org-glance-change-log-wire-family-case-independent-puts ()
  "Each root advances its own cursor for a distinct exact owner."
  (org-glance-test:with-graph graph
    (let* ((portable (f-join (org-glance-graph:data-path graph) "Ar" "ticle"))
           (local (f-join (org-glance-graph:local-data-path graph) "ar" "ticle"))
           (notices
            (cl-loop for dir in (list portable local)
                     for id in '("Article" "article")
                     for title in '("Portable" "Local")
                     for event = (org-glance-version:write-snapshot
                                  dir id nil "peer"
                                  (org-glance-test:org-with-id (concat "* " title) id))
                     collect (org-glance-change-log:encode
                              "put" id (org-glance-version:id event)))))
      (cl-loop for scope in '("portable/" "local/")
               for bytes in notices
               do (org-glance-cache:consume-log-segment
                   graph (concat scope org-glance-change-log-test--peer) bytes))
      (should (equal (mapcar #'length notices)
                     (list (org-glance-change-log-test--offset graph)
                           (org-glance-change-log-test--offset graph t))))
      (should (equal '("Portable" "Local")
                     (mapcar (lambda (id)
                               (org-glance-headline-metadata:title
                                (org-glance-cache:headline graph id)))
                             '("Article" "article")))))))

(ert-deftest org-glance-change-log-wire-family-case-unsafe-destination ()
  "A duplicate owner or linked destination must still hold the cursor."
  (org-glance-test:with-graph graph
    (let* ((portable (f-join (org-glance-graph:data-path graph) "Ar" "ticle"))
           (local (f-join (org-glance-graph:local-data-path graph) "Ar" "ticle"))
           (doc (org-glance-test:org-with-id "* First" "Article"))
           (event (org-glance-version:write-snapshot portable "Article" nil "peer" doc))
           (put (org-glance-change-log:encode "put" "Article" (org-glance-version:id event)))
           (key (concat "portable/" org-glance-change-log-test--peer)))
      (org-glance-version:write-snapshot local "Article" nil "peer" doc)
      (should-not (org-glance-cache:consume-log-segment graph key put))
      (rename-file local (concat local "-away"))
      (make-symbolic-link (make-temp-file (concat local "-empty-") t) local)
      (should-not (org-glance-cache:consume-log-segment graph key put))
      (should-not (org-glance-change-log-test--offset graph)))))

(ert-deftest org-glance-change-log-wire-pilot-async-open ()
  "Run cold and warm startup verification outside the calling Emacs."
  (with-temp-directory root
    (let* ((dir (file-truename root))
           (org-glance-change-log-pilot-directory dir)
           (org-glance-cache--refresh-synchronously nil)
           (org-glance-graph:list (make-hash-table :test #'equal))
           (org-glance-cache--change-log-timer nil)
           (org-glance-cache--recovery-publication-hook
            (lambda () (ert-fail "Foreground publication")))
           (graph (make-org-glance-graph :directory dir)))
      (unwind-protect
          (dolist (id '("cold" "warm"))
            (let* ((event (org-glance-version:write-snapshot
                           (org-glance-graph:headline-data-path graph id) id nil "peer"
                           (org-glance-test:org-with-id "* Arrived" id)))
                   (put (org-glance-change-log:encode "put" id (org-glance-version:id event)))
                   (file (org-glance-change-log-test--peer-file graph)))
              (make-directory (file-name-directory file) t)
              (f-append-bytes put file)
              (setq graph (org-glance-test:reopen graph))
              (cl-letf (((symbol-function 'org-glance-cache--poll-change-log)
                         (lambda (_) (ert-fail "Polled before verification"))))
                (org-glance-cache--change-log-tick (org-glance-graph:directory graph)))
              (org-glance-test:await-cache-worker graph)
              (org-glance-cache--inventory-tick)
              (should-not (gethash graph org-glance-cache--refresh-processes))
              (should (timerp org-glance-cache--change-log-timer))
              (should (org-glance-cache:headline graph id))
              (should (equal (file-attribute-size (file-attributes file))
                             (org-glance-change-log-test--offset graph)))
              (org-glance-cache:close-readers graph)))
        (when (timerp org-glance-cache--change-log-timer)
          (cancel-timer org-glance-cache--change-log-timer))
        (remhash (org-glance-graph:directory graph) org-glance-graph:list)))))

(ert-deftest org-glance-change-log-wire-pilot-generation-race ()
  "Recapture notices and preserve another connection's committed progress."
  (org-glance-test:with-graph graph
    (let* ((org-glance-change-log-pilot-directory dir)
           (attempts 0)
           (org-glance-cache--recovery-publication-hook
            (lambda ()
              (when (= 1 (cl-incf attempts))
                (let* ((id "concurrent")
                       (event (org-glance-version:write-snapshot
                               (org-glance-graph:headline-data-path graph id) id nil "peer"
                               (org-glance-test:org-with-id "* Concurrent" id)))
                       (put (org-glance-change-log:encode "put" id (org-glance-version:id event)))
                       (file (org-glance-change-log-test--peer-file graph)))
                  (make-directory (file-name-directory file) t)
                  (f-write-bytes put file)
                  (let ((db (sqlite-open (org-glance-cache:path graph))))
                    (unwind-protect
                        (org-glance-cache:with-log-cursor
                         db (concat "local/" org-glance-change-log-test--peer)
                         :expected nil :next 42 :publish #'ignore)
                      (sqlite-close db))))))))
      (org-glance-cache:refresh-batch dir)
      (should (= 2 attempts))
      (should (org-glance-change-log-test--offset graph))
      (should (= 42 (org-glance-change-log-test--offset graph t)))
      (should (org-glance-cache:headline graph "concurrent")))))

(defun org-glance-change-log-test--race-publication (mode)
  "Race an immutable save against the pilot census as specified by MODE."
  (org-glance-test:with-graph graph
    (let* ((org-glance-change-log-pilot-directory dir)
           (id "concurrent")
           (family (org-glance-graph:headline-data-path graph id))
           (file (org-glance-change-log-test--peer-file graph))
           (check (symbol-function 'org-glance-cache--directory-proof-current-p))
           (exhaust (memq mode '(exhaust epoch standalone)))
           (stop (memq mode '(file-error user-error cancel)))
           (epoch "12345678-2222-4333-8444-555566667777")
           (attempts 0)
           event previous publishing)
      (cl-labels
          ((save ()
             (setq event (org-glance-version:id
                          (org-glance-version:write-snapshot
                           family id (and event (list event)) "peer"
                           (org-glance-test:org-with-id (format "* Revision %d" attempts) id))))
             (f-append-bytes (org-glance-change-log:encode "put" id event) file))
           (live ()
             (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
               (list (org-glance-cache:log-cursor
                      db (concat "portable/" org-glance-change-log-test--peer))
                     (when (sqlite-select db "SELECT name FROM sqlite_master WHERE name='headline_family'")
                       (caar (sqlite-select db "SELECT current_version_id FROM headline_family WHERE logical_id=?"
                                            (vector id))))))))
        (make-directory (file-name-directory file) t)
        (save)
        (if (eq mode 'history)
            (progn
              (org-glance-cache:close-readers graph)
              (delete-file (org-glance-cache:path graph))
              (setq previous '(nil nil)))
          (org-glance-cache:refresh-batch dir)
          (setq previous (live))
          (should (equal previous (list (file-attribute-size (file-attributes file)) event)))
          (save))
        (when (eq mode 'epoch)
          (org-glance-test:epoch-request (org-glance-graph--cache-epoch-path graph) epoch))
        (let ((org-glance-cache--recovery-publication-hook
               (lambda ()
                 (cl-incf attempts)
                 (should (<= attempts org-glance-cache--publication-attempts))
                 (should (equal previous (live)))
                 (pcase mode
                   ((or 'file-error 'user-error) (signal mode '("Publication unavailable")))
                   ('cancel (signal 'quit nil))
                   ('history (setq publishing (= attempts 1)))
                   (_ (when (or (= attempts 1) exhaust) (save)))))))
          (cl-letf (((symbol-function 'org-glance-cache--directory-proof-current-p)
                     (lambda (proof)
                       (prog1 (funcall check proof)
                         (when publishing (setq publishing nil) (save))))))
            (cond
             (exhaust
              (should-error (if (eq mode 'standalone)
                                (org-glance-cache:rebuild graph)
                              (org-glance-cache:refresh-batch dir))
                            :type 'org-glance-cache-rebuild-raced)
              (should (= attempts org-glance-cache--publication-attempts)))
             ((eq mode 'cancel)
              (should (eq 'cancelled (condition-case nil
                                         (org-glance-cache:refresh-batch dir)
                                       (quit 'cancelled)))))
             (stop (should-error (org-glance-cache:refresh-batch dir) :type mode))
             (t
              (org-glance-cache:refresh-batch dir)
              (should (= attempts 2))))))
        (when stop (should (= attempts 1)))
        (when (or exhaust stop)
          (should (equal previous (live)))
          (org-glance-cache:refresh-batch dir))
        (when (eq mode 'epoch)
          (should (equal (list (list epoch)) (org-glance-test:epoch-receipt graph))))
        (should (equal (live) (list (file-attribute-size (file-attributes file)) event)))))))

(ert-deftest org-glance-change-log-wire-pilot-publication-history ()
  (org-glance-change-log-test--race-publication 'history))

(ert-deftest org-glance-change-log-wire-pilot-publication-inventory ()
  (org-glance-change-log-test--race-publication 'inventory))

(ert-deftest org-glance-change-log-wire-pilot-publication-exhaustion ()
  (org-glance-change-log-test--race-publication 'exhaust))

(ert-deftest org-glance-change-log-wire-pilot-publication-hard-error ()
  (dolist (condition '(file-error user-error))
    (org-glance-change-log-test--race-publication condition)))

(ert-deftest org-glance-change-log-wire-pilot-publication-cancel ()
  (org-glance-change-log-test--race-publication 'cancel))

(ert-deftest org-glance-change-log-wire-pilot-publication-epoch-budget ()
  (org-glance-change-log-test--race-publication 'epoch))

(ert-deftest org-glance-change-log-wire-pilot-publication-standalone-budget ()
  (org-glance-change-log-test--race-publication 'standalone))

(ert-deftest org-glance-change-log-wire-pilot-retry-after-failure ()
  "Hold notices through worker failure and cancellation until a successful retry."
  (org-glance-test:with-graph graph
    (let ((org-glance-change-log-pilot-directory dir)
          (root (org-glance-graph:directory graph))
          (org-glance-cache-refresh-interval 60)
          (polls 0))
      (cl-letf (((symbol-function 'org-glance-cache--poll-change-log)
                 (lambda (_) (cl-incf polls))))
        (dolist (table (list org-glance-cache--refresh-failed-at
                             org-glance-cache--refresh-cancelled-at))
          (puthash graph (float-time) table)
          (org-glance-cache--change-log-tick root)
          (should-not (gethash graph org-glance-cache--refresh-processes))
          (should (zerop polls))
          (let ((org-glance-cache-refresh-interval 0))
            (org-glance-cache--change-log-tick root))
          (org-glance-test:await-cache-worker graph)
          (should-not (gethash graph table)))
        (org-glance-cache--change-log-tick root)
        (should (= 1 polls))))))

(ert-deftest org-glance-change-log-wire-pilot-reopen ()
  "A failed first census must not leave a graph with no consumer."
  (with-temp-directory root
    (let* ((org-glance-cache--change-log-timer nil)
           (dir (file-truename root))
           (org-glance-change-log-pilot-directory dir)
           (family (org-glance-graph--family-path
                    (org-glance-graph:data-path (make-org-glance-graph :directory dir)) "cold"))
           (first (org-glance-version:write-snapshot
                   family "cold" nil "peer" (org-glance-test:org-with-id "* First" "cold")))
           interrupted graph)
      (unwind-protect
          (progn
            (let ((org-glance-cache--recovery-publication-hook
                   (lambda () (setq interrupted t) (error "Interrupted census"))))
              (should-error (org-glance-graph dir)))
            (should interrupted)
            (setq graph (org-glance-graph dir))
            (should (timerp org-glance-cache--change-log-timer))
            (should (equal "First" (org-glance-headline-metadata:title
                                    (org-glance-cache:headline graph "cold"))))
            (let* ((next (org-glance-version:write-snapshot
                          family "cold" (list (org-glance-version:id first)) "peer"
                          (org-glance-test:org-with-id "* Second" "cold")))
                   (put (org-glance-change-log:encode "put" "cold" (org-glance-version:id next)))
                   (file (org-glance-change-log-test--peer-file graph)))
              (make-directory (file-name-directory file) t)
              (f-write-bytes put file)
              (timer-event-handler org-glance-cache--change-log-timer)
              (should (equal (length put) (org-glance-change-log-test--offset graph)))
              (should (equal "Second" (org-glance-headline-metadata:title
                                       (org-glance-cache:headline graph "cold"))))))
        (when (timerp org-glance-cache--change-log-timer)
          (cancel-timer org-glance-cache--change-log-timer))
        (when graph (org-glance-cache:close-readers graph))
        (remhash (f-full dir) org-glance-graph:list)))))

(ert-deftest org-glance-change-log-wire-cache-epoch-worker ()
  "Keep verified pilot progress when a live request starts a batch rebuild."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((id "worker")
           (dir (org-glance-graph:headline-data-path graph id))
           (event (org-glance-version:write-snapshot
                   dir id nil "peer" (org-glance-test:org-with-id "* First" id)))
           (put (org-glance-change-log:encode "put" id (org-glance-version:id event)))
           (file (org-glance-change-log-test--peer-file graph))
           (epoch "12345678-2222-4333-8444-555566667777"))
      (make-directory (file-name-directory file) t)
      (f-write-bytes put file)
      (org-glance-cache--poll-change-log graph)
      (should (equal (length put) (org-glance-change-log-test--offset graph)))
      (org-glance-test:epoch-request (f-join root ".org-glance" "cache-epoch.json") epoch)
      (org-glance-cache--poll-change-log graph)
      (org-glance-test:await-cache-worker graph)
      (should (equal (list (list epoch)) (org-glance-test:epoch-receipt graph)))
      (should (equal (length put) (org-glance-change-log-test--offset graph))))))

(ert-deftest org-glance-change-log-wire-pilot-held ()
  "Retry unchanged notices when a payload arrives and keep scope strict."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((dir (org-glance-graph--family-path (org-glance-graph:local-data-path graph) "only"))
           (version (org-glance-version:write-snapshot
                     dir "only" nil "peer" (org-glance-test:org-with-id "* Local" "only")))
           (put (org-glance-change-log:encode "put" "only" (org-glance-version:id version)))
           (payload (org-glance-version:data-file dir (org-glance-version:id version)))
           (away (concat payload ".away"))
           (portable (org-glance-change-log-test--peer-file graph))
           (local (org-glance-change-log-test--peer-file graph t)))
      (rename-file payload away)
      (dolist (file (list portable local))
        (make-directory (file-name-directory file) t)
        (f-write-bytes (concat put (substring put 0 -1)) file))
      (org-glance-cache--poll-change-log graph)
      (should-not (org-glance-change-log-test--offset graph t))
      (let ((held (org-glance-cache:status-delivery graph)))
        (should (eq 'change-log (plist-get held :mode)))
        (should (eq 'pending (plist-get held :state)))
        (should (= 2 (plist-get held :blocked-segments)))
        (should (= (* 2 (1- (* 2 (length put)))) (plist-get held :pending-bytes))))
      (rename-file away payload)
      (org-glance-cache--poll-change-log graph)
      (should (equal (length put) (org-glance-change-log-test--offset graph t)))
      (should (= (- (* 3 (length put)) 2)
                 (plist-get (org-glance-cache:status-delivery graph) :pending-bytes)))
      (f-write-bytes (concat put put "bad\n" put) local)
      (org-glance-cache--poll-change-log graph)
      (should (equal (* 2 (length put)) (org-glance-change-log-test--offset graph t)))
      (should-not (org-glance-change-log-test--offset graph))
      (should (equal "Local" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "only")))))))

(ert-deftest org-glance-change-log-wire-pilot-pending ()
  "Preserve an undone pending save when a peer publishes a later child."
  (org-glance-change-log-test--pilot (graph t)
    (org-glance-graph:add graph (org-glance-test:headline "pending" "* Original"))
    (org-glance-test:with-material (buffer graph "pending")
      (goto-char (point-max))
      (undo-boundary)
      (insert " first edit")
      (undo-boundary)
      (let ((org-glance-version--publication-hook
             (lambda (phase)
               (when (eq phase 'after-final-rename) (error "Interrupted save")))))
        (should-error (org-glance-material:save)))
      (undo-only 1)
      (should-not (buffer-modified-p))
      (let* ((receipt org-glance-material--pending)
             (text (buffer-string))
             (undo buffer-undo-list)
             (first (org-glance-version:id (org-glance-publication:version receipt)))
             (child (org-glance-version:write-snapshot
                     (org-glance-graph:headline-data-path graph "pending") "pending"
                     (list first) "peer" (org-glance-test:org-with-id "* Later" "pending")))
             (put (org-glance-change-log:encode "put" "pending" (org-glance-version:id child)))
             (file (org-glance-change-log-test--peer-file graph)))
        (make-directory (file-name-directory file) t)
        (f-write-bytes put file)
        (org-glance-cache--poll-change-log graph)
        (should (equal (length put) (org-glance-change-log-test--offset graph)))
        (org-glance-view--refresh-when-stale)
        (should org-glance-view--stale)
        (should (eq receipt org-glance-material--pending))
        (should (equal text (buffer-string)))
        (should (eq undo buffer-undo-list))
        (should-not (buffer-modified-p))))))

(ert-deftest org-glance-change-log-wire-pilot-local-save ()
  "Keep local Material notices out of the portable log."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((dir (org-glance-graph--family-path (org-glance-graph:local-data-path graph) "only"))
           (root (org-glance-graph:directory graph)))
      (org-glance-version:write-snapshot
       dir "only" nil "peer" (org-glance-test:org-with-id "* Local" "only"))
      (org-glance-cache:reconcile-inventory graph t)
      (org-glance-test:with-material (buffer graph "only")
        (org-glance-test:sed "Local" "Private")
        (let* ((receipt (org-glance-material:save))
               (event (org-glance-version:id (org-glance-publication:version receipt)))
               (files (org-glance-change-log-test--pilot-files (f-join root ".org-glance/local/log"))))
          (should-not (org-glance-change-log-test--pilot-files (f-join root ".org-glance/log")))
          (should (= 1 (length files)))
          (should (equal (org-glance-change-log:encode "put" "only" event)
                         (f-read-bytes (car files)))))))))

(ert-deftest org-glance-change-log-wire-pilot-idle ()
  "Leave the committed projection and idle clean Material buffer alone."
  (org-glance-change-log-test--pilot (graph t)
    (org-glance-graph:add graph (org-glance-test:headline "idle" "* Stable"))
    (org-glance-test:with-material (buffer graph "idle")
      (let* ((version (plist-get org-glance-material--base :version))
             (put (org-glance-change-log:encode "put" "idle" version))
             (file (org-glance-change-log-test--peer-file graph)))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (make-directory (file-name-directory file) t)
          (f-write-bytes put file)
          (org-glance-cache--poll-change-log graph)
          (should (equal (length put) (org-glance-change-log-test--offset graph)))
          (let ((tick (buffer-chars-modified-tick))
                (generation (sqlite-select db "PRAGMA data_version"))
                (read (symbol-function 'org-glance-change-log:read-segment))
                (reads 0))
            (cl-letf (((symbol-function 'org-glance-change-log:read-segment)
                       (lambda (&rest args) (cl-incf reads) (apply read args))))
              (dotimes (_ 3) (org-glance-cache--poll-change-log graph)))
            (should (zerop reads))
            (should (equal generation (sqlite-select db "PRAGMA data_version")))
            (should (= tick (buffer-chars-modified-tick)))))))))

(defun org-glance-change-log-test--safety-tick (graph)
  "Run the due inventory callback for GRAPH and wait for its worker."
  (puthash graph (- (float-time) org-glance-cache-refresh-interval)
           org-glance-cache--refresh-requested-at)
  (cl-letf (((symbol-function 'org-glance-graph--external-survey)
             (lambda (_) (ert-fail "Pilot probed the legacy relay"))))
    (org-glance-cache--inventory-tick))
  (org-glance-test:await-cache-worker graph)
  (org-glance-cache--inventory-tick)
  (should-not (gethash graph org-glance-cache--refresh-processes)))

(defun org-glance-change-log-test--recover-segment (mode)
  "Recover unannounced immutable rows after the peer log changes in MODE."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-change-log-test--pilot (graph t)
      (let ((file (org-glance-change-log-test--peer-file graph)))
        (cl-labels
            ((publish (id)
               (let ((event (org-glance-version:write-snapshot
                             (org-glance-graph:headline-data-path graph id) id nil "peer"
                             (org-glance-test:org-with-id (concat "* " id) id))))
                 (org-glance-change-log:encode "put" id (org-glance-version:id event)))))
          (let* ((old (publish "first"))
                 (held (length old)))
            (make-directory (file-name-directory file) t)
            (f-write-bytes old file)
            (org-glance-cache--poll-change-log graph)
            (should (= held (org-glance-change-log-test--offset graph)))
            (let ((next (publish "later")))
              (should (= held (length next)))
              (pcase mode
                ('missing (delete-file file))
                ('short (f-write-bytes (substring next 0 -1) file))
                ('replaced (f-write-bytes next file))
                ('regrown
                 (f-write-bytes (substring old 0 -1) file)
                 (org-glance-cache--poll-change-log graph)
                 (f-write-bytes (concat (publish "different") next) file)
                 (should (eq 'invalid-offset
                             (plist-get (org-glance-change-log:scan (f-read-bytes file) held)
                                        :blocked))))))
            (org-glance-cache--poll-change-log graph)
            (should-not (org-glance-cache:headline graph "later"))
            (let ((before (org-glance-change-log:capture root)))
              (org-glance-change-log-test--safety-tick graph)
              (should (equal "later" (org-glance-headline-metadata:title
                                      (org-glance-cache:headline graph "later"))))
              (should (org-glance-cache:headline graph "first"))
              (should (= held (org-glance-change-log-test--offset graph)))
              (should (equal before (org-glance-change-log:capture root))))
            (f-write-bytes (concat old (publish "restored")) file)
            (org-glance-cache--poll-change-log graph)
            (should (org-glance-cache:headline graph "restored"))
            (should (= (file-attribute-size (file-attributes file))
                       (org-glance-change-log-test--offset graph)))))))))

(ert-deftest org-glance-change-log-wire-pilot-safety-missing ()
  (org-glance-change-log-test--recover-segment 'missing))

(ert-deftest org-glance-change-log-wire-pilot-safety-short ()
  (org-glance-change-log-test--recover-segment 'short))

(ert-deftest org-glance-change-log-wire-pilot-safety-replaced ()
  (org-glance-change-log-test--recover-segment 'replaced))

(ert-deftest org-glance-change-log-wire-pilot-safety-regrown ()
  (org-glance-change-log-test--recover-segment 'regrown))

(ert-deftest org-glance-change-log-wire-pilot-safety-missed ()
  "Recover an untouched family without a segment or an editor notification."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-change-log-test--pilot (graph t)
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "quiet") "quiet" nil "peer"
       (org-glance-test:org-with-id "* Unannounced" "quiet"))
      (should-not (org-glance-change-log:capture root))
      (org-glance-change-log-test--safety-tick graph)
      (should (equal "Unannounced" (org-glance-headline-metadata:title
                                    (org-glance-cache:headline graph "quiet"))))
      (org-glance-change-log-test--safety-tick graph)
      (should-not (org-glance-change-log:capture root)))))

(ert-deftest org-glance-change-log-wire-pilot-safety-invalid-offset ()
  "Leave damaged segment bytes alone between consecutive fast polls."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((id "cursor")
           (event (org-glance-version:write-snapshot
                   (org-glance-graph:headline-data-path graph id) id nil "peer"
                   (org-glance-test:org-with-id "* First" id)))
           (put (org-glance-change-log:encode "put" id (org-glance-version:id event)))
           (file (org-glance-change-log-test--peer-file graph))
           (read (symbol-function 'org-glance-change-log:read-segment)))
      (make-directory (file-name-directory file) t)
      (f-write-bytes put file)
      (org-glance-cache--poll-change-log graph)
      (dolist (bytes (list (substring put 0 -1) (concat " " put)
                           (concat (substring put 0 -1) "x")))
        (f-write-bytes bytes file)
        (org-glance-cache--poll-change-log graph)
        (let ((reads 0))
          (cl-letf (((symbol-function 'org-glance-change-log:read-segment)
                     (lambda (&rest args) (cl-incf reads) (apply read args))))
            (dotimes (_ 3) (org-glance-cache--poll-change-log graph)))
          (should (zerop reads)))
        (should (eq 'blocked (plist-get (org-glance-cache:status-delivery graph) :state)))
        (should (= (length put) (org-glance-change-log-test--offset graph))))
      (let ((other (org-glance-change-log-test--peer-file graph t)))
        (make-directory (file-name-directory other) t)
        (f-write-bytes "" other)
        (org-glance-cache--poll-change-log graph)
        (let ((status (org-glance-cache:status-delivery graph)))
          (should (eq 'blocked (plist-get status :state)))
          (should (= 1 (plist-get status :blocked-segments)))))
      (f-write-bytes (concat put put) file)
      (org-glance-cache--poll-change-log graph)
      (should (eq 'idle (plist-get (org-glance-cache:status-delivery graph) :state)))
      (should (= (* 2 (length put)) (org-glance-change-log-test--offset graph))))))

(ert-deftest org-glance-change-log-wire-pilot-safety-throttle ()
  "Honor recent failure and cancellation before queuing a routine census."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-change-log-test--pilot (graph t)
      (org-glance-cache--inventory-tick)
      (should-not (gethash graph org-glance-cache--refresh-processes))
      (dolist (table (list org-glance-cache--refresh-failed-at
                           org-glance-cache--refresh-cancelled-at))
        (puthash graph (- (float-time) org-glance-cache-refresh-interval)
                 org-glance-cache--refresh-requested-at)
        (puthash graph (float-time) table)
        (org-glance-cache--inventory-tick)
        (should-not (gethash graph org-glance-cache--refresh-processes))
        (remhash graph table))
      (org-glance-cache--inventory-tick)
      (org-glance-test:await-cache-worker graph))))

(ert-deftest org-glance-change-log-wire-pilot-worker-refreshes-editors ()
  "Reload clean editors after worker recovery and preserve local drafts."
  (org-glance-change-log-test--pilot (graph t)
    (dolist (id '("clean" "draft"))
      (org-glance-graph:add graph (org-glance-test:headline id "* Before")))
    (org-glance-test:with-material (clean graph "clean")
      (org-glance-test:with-material (draft graph "draft")
        (goto-char (point-max))
        (insert " local edit")
        (let ((text (buffer-string)))
          (dolist (id '("clean" "draft"))
            (let* ((dir (org-glance-graph:headline-data-path graph id))
                   (leaf (car (org-glance-version:current dir id))))
              (org-glance-version:write-snapshot
               dir id (list (org-glance-version:id leaf)) "peer"
               (org-glance-test:org-with-id "* After" id))))
          (let ((org-glance-graph:list (make-hash-table :test #'equal)))
            (puthash (org-glance-graph:directory graph) graph org-glance-graph:list)
            (org-glance-change-log-test--safety-tick graph))
          (should (buffer-modified-p))
          (should (equal text (buffer-string)))))
      (should (string-match-p "After" (buffer-string)))
      (should-not (buffer-modified-p)))))

(ert-deftest org-glance-change-log-wire-pilot-replacement ()
  "Replay an unchanged segment when a generic cache replacement lost its cursor."
  (org-glance-change-log-test--pilot (graph t)
    (let* ((stage (f-join (org-glance-graph:directory graph) "backup.sqlite"))
           (dir (org-glance-graph:headline-data-path graph "peer"))
           (file (org-glance-change-log-test--peer-file graph)))
      (org-glance-cache--with-db graph
        (lambda (db) (sqlite-execute db "VACUUM INTO ?" (vector stage))))
      (let* ((version (org-glance-version:write-snapshot
                       dir "peer" nil "peer" (org-glance-test:org-with-id "* Peer" "peer")))
             (put (org-glance-change-log:encode "put" "peer" (org-glance-version:id version))))
        (make-directory (file-name-directory file) t)
        (f-write-bytes put file)
        (org-glance-cache--poll-change-log graph)
        (should (equal (length put) (org-glance-change-log-test--offset graph)))
        (org-glance-cache:publish-staged (org-glance-cache:path graph) stage)
        (should-not (org-glance-change-log-test--offset graph))
        (org-glance-cache--poll-change-log graph)
        (should (equal (length put) (org-glance-change-log-test--offset graph)))))))

(ert-deftest org-glance-change-log-wire-pilot-own-replacement ()
  "Skip local echoes until a cache replacement needs the saved Snapshot."
  (org-glance-change-log-test--pilot (graph t)
    (org-glance-graph:add graph (org-glance-test:headline "own" "* Before"))
    (let ((stage (f-join (org-glance-graph:directory graph) "backup.sqlite")))
      (org-glance-cache--with-db graph
        (lambda (db) (sqlite-execute db "VACUUM INTO ?" (vector stage))))
      (org-glance-test:with-material (buffer graph "own")
        (org-glance-test:sed "Before" "After")
        (org-glance-material:save)
        (let ((reads 0)
              (read (symbol-function 'org-glance-change-log:read-segment)))
          (cl-letf (((symbol-function 'org-glance-change-log:read-segment)
                     (lambda (&rest args) (cl-incf reads) (apply read args))))
            (org-glance-cache--poll-change-log graph))
          (should (zerop reads)))
        (org-glance-cache:publish-staged (org-glance-cache:path graph) stage)
        (should (equal "Before" (org-glance-headline-metadata:title
                                 (org-glance-cache:headline graph "own"))))
        (org-glance-cache--poll-change-log graph)
        (should (equal "After" (org-glance-headline-metadata:title
                                (org-glance-cache:headline graph "own"))))))))

(ert-deftest org-glance-change-log-wire-pilot-retry-after-rename ()
  "Announce one Material child across source and projection retries."
  (dolist (fault '(after-final-rename after-sqlite-commit))
    (org-glance-change-log-test--pilot (graph t)
      (org-glance-graph:add graph (org-glance-test:headline "retry" "* Original"))
      (org-glance-test:with-material (buffer graph "retry")
        (org-glance-test:sed "Original" "Changed")
        (let* ((interrupt (lambda (phase) (when (eq phase fault) (error "Interrupted save"))))
               (org-glance-version--publication-hook interrupt)
               (org-glance-graph--publication-hook interrupt))
          (should-error (org-glance-material:save)))
        (let* ((receipt org-glance-material--pending)
               (event (org-glance-version:id (org-glance-publication:version receipt)))
               (log (f-join (org-glance-graph:directory graph) ".org-glance/log")))
          (should (eq receipt (org-glance-material:save)))
          (should-not (org-glance-material:save))
          (should (eq receipt (org-glance-graph:publish-edit receipt)))
          (let ((files (org-glance-change-log-test--pilot-files log)))
            (should (= 1 (length files)))
            (should (equal (org-glance-change-log:encode "put" "retry" event)
                           (f-read-bytes (car files))))))))))

(ert-deftest org-glance-change-log-wire-census-preserves-admitted-damage ()
  "Keep admitted recovery visible, holding the notice until its payload arrives."
  (org-glance-test:with-graph graph
    (let* ((id "damage")
           (family (org-glance-graph:headline-data-path graph id))
           (snapshot (lambda (title parents)
                       (org-glance-version:id
                        (org-glance-version:write-snapshot
                         family id parents "peer" (org-glance-test:org-with-id title id)))))
           (child (funcall snapshot "* Later" (list (funcall snapshot "* Earlier" nil))))
           (file (org-glance-version:data-file family child))
           (payload (f-read-bytes file))
           (key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (put (org-glance-change-log:encode "put" id child))
           (capture (lambda () (list (cons key put)))))
      (delete-file file)
      (org-glance-cache:close-readers graph)
      (delete-file (org-glance-cache:path graph))
      (dolist (census '(org-glance-cache:bootstrap-log-cache
                        org-glance-cache:reconcile-log-cache
                        org-glance-cache:reconcile-log-cache))
        (funcall census graph capture)
        (let ((row (org-glance-cache:headline graph id)))
          (should row)
          (should (equal "missing" (org-glance-headline-metadata:recovery row))))
        (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
          (should (equal 0 (org-glance-cache:log-cursor db key)))))
      (f-write-bytes payload file)
      (org-glance-cache:reconcile-log-cache graph capture)
      (should (equal "Later" (org-glance-headline-metadata:title
                              (org-glance-cache:headline graph id))))
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should (equal (length put) (org-glance-cache:log-cursor db key)))))))

(provide 'test-change-log)
;;; test-change-log.el ends here
