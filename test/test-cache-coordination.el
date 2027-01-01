;;; test-cache-coordination.el --- Concurrent cache workers -*- lexical-binding: t; -*-

(require 'org-glance-cache)

(defun org-glance-test--hold-worker (command ready)
  "Start COMMAND and signal READY inside its first reconciliation pass."
  (let* ((pause `(advice-add 'org-glance-cache--refresh-once :before
                             (lambda (&rest _)
                               (write-region "ready" nil ,ready nil 'silent)
                               (sleep-for 60))))
         (worker (make-process
                  :name "cache-owner" :connection-type 'pipe :noquery t
                  :command (append (butlast command 2)
                                   (list "--eval" (prin1-to-string pause))
                                   (last command 2)))))
    (with-timeout (30 (delete-process worker) (ert-fail "Owner did not enter reconciliation"))
      (while (and (process-live-p worker) (not (file-exists-p ready)))
        (accept-process-output worker 0.05)))
    (should (process-live-p worker))
    worker))

(defun org-glance-test--worker-contention (race)
  "Try the same graph through another spelling, forcing a launch RACE if set."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-test:with-graph graph
      (with-temp-directory root
        (let* ((alias (f-join root "alias"))
               (ready (f-join root "ready"))
               (peer (make-org-glance-graph :directory alias))
               (org-glance-graph:list (make-hash-table :test #'equal))
               (command (symbol-function 'org-glance-cache--worker-command))
               (argv (funcall command graph))
               owner)
          (make-symbolic-link (org-glance-graph:directory graph) alias)
          (org-glance-test:write (org-glance-graph:external-path graph) "{\"id\":\"notice\"}\n")
          (unwind-protect
              (progn
                (if race
                    (progn
                      (cl-letf (((symbol-function 'org-glance-cache--worker-command)
                                 (lambda (target)
                                   (prog1 (funcall command target)
                                     (setq owner (org-glance-test--hold-worker argv ready))))))
                        (org-glance-cache:refresh-async peer))
                      (let ((process (gethash peer org-glance-cache--refresh-processes)))
                        (should (processp process))
                        (with-timeout (30 (ert-fail "Contender blocked on owner"))
                          (while (process-live-p process)
                            (accept-process-output process 0.05))))
                      (org-glance-test:check-decision peer :reason 'worker-yielded :trigger 'scheduled))
                  (setq owner (org-glance-test--hold-worker argv ready))
                  (org-glance-test:with-graph other
                    (org-glance-cache:refresh-async other t)
                    (org-glance-test:await-cache-worker other))
                  (org-glance-cache:refresh-async peer t)
                  (org-glance-test:check-decision peer :reason 'admission-busy :trigger 'requested))
                (should (process-live-p owner))
                (should-not (gethash peer org-glance-cache--refresh-processes))
                (should (org-glance-graph--external-pending-p graph))
                (dolist (table (list org-glance-cache--refresh-failed-at
                                     org-glance-cache--refresh-cancelled-at
                                     org-glance-cache--refresh-observations
                                     org-glance-cache--refresh-requested-at))
                  (should-not (gethash peer table))))
            (dolist (process (list owner (gethash peer org-glance-cache--refresh-processes)))
              (when (and process (process-live-p process))
                (kill-process process)
                (while (process-live-p process) (accept-process-output process 0.05)))))
          (puthash alias peer org-glance-graph:list)
          (org-glance-cache--inventory-tick)
          (org-glance-test:await-cache-worker peer)
          (should-not (org-glance-graph--external-pending-p graph)))))))

(ert-deftest org-glance-test:worker-contention-preflight ()
  "Skip a local owner's graph, allow another graph and recover on owner death."
  (org-glance-test--worker-contention nil))

(ert-deftest org-glance-test:worker-contention-race ()
  "A launch race leaves the losing worker retryable and the relay untouched."
  (org-glance-test--worker-contention t))

(ert-deftest org-glance-test:worker-contention-guard-error ()
  "Report a failed guard open once and keep committed reads available."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "held" "* Held"))
    (let ((path (org-glance-cache--refresh-admission-path graph))
          (reported 0) (launched 0))
      (make-directory path t)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (&rest _) (cl-incf reported)))
                ((symbol-function 'make-process)
                 (lambda (&rest _) (cl-incf launched) 'unexpected)))
        (org-glance-cache:refresh-async graph t)
        (should (numberp (gethash graph org-glance-cache--refresh-failed-at)))
        (org-glance-test:check-decision graph :reason 'admission-failed :trigger 'requested)
        (delete-directory path)
        (org-glance-cache:refresh-async graph t)
        (should (equal "Held" (org-glance-headline-metadata:title
                               (org-glance-cache:metadata graph "held"))))
        (should (= 1 reported))
        (should (zerop launched))
        (cl-letf (((symbol-function 'make-process) (lambda (&rest _) (error "Cannot spawn"))))
          (org-glance-cache:retry (org-glance-graph:directory graph)))
        (org-glance-test:check-decision graph :reason 'start-failed :trigger 'retry)
        (should (= 2 reported))))))

(defun org-glance-test--newer-session (graph check &optional fail-open)
  "Run CHECK after another Emacs opens GRAPH by symlink, optionally FAIL-OPEN."
  (with-temp-directory root
    (let* ((alias (f-join root "alias"))
           (ready (f-join root "ready"))
           (open `(let ((noninteractive nil))
                    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
                      ,(if fail-open
                           `(let ((org-glance-graph-required-open-functions
                                   (list (lambda (_) (error "Required hook failed")))))
                              (condition-case err
                                  (progn (org-glance-graph ,alias) (kill-emacs 1))
                                (error (unless (equal (error-message-string err)
                                                      "Required hook failed")
                                         (signal (car err) (cdr err))))))
                         `(org-glance-graph ,alias)))
                    (write-region "ready" nil ,ready nil 'silent)
                    (sleep-for 60)))
           (command (append (butlast (org-glance-cache--worker-command graph) 2)
                            (list "--eval" (prin1-to-string open))))
           (org-glance-graph:list (make-hash-table :test #'equal)))
      (make-symbolic-link (org-glance-graph:directory graph) alias)
      (let ((peer (make-process :name "newer-session" :connection-type 'pipe
                                :command command :noquery t)))
        (unwind-protect
            (progn
              (with-timeout (30 (ert-fail "Second session did not open the graph"))
                (while (and (process-live-p peer) (not (file-exists-p ready)))
                  (accept-process-output peer 0.05)))
              (should (process-live-p peer))
              (puthash (org-glance-graph:directory graph) graph org-glance-graph:list)
              (funcall check)
              (should (process-live-p peer)))
          (when (process-live-p peer)
            (kill-process peer)
            (while (process-live-p peer) (accept-process-output peer 0.05))))))))

(cl-defmacro org-glance-test--with-older-graph (graph &rest body)
  "Open GRAPH as a persistent session and run BODY with one saved headline."
  (declare (indent 1))
  `(let ((noninteractive nil)
         (org-glance-graph:list (make-hash-table :test #'equal)))
     (org-glance-test:with-graph ,graph
       (org-glance-graph:add ,graph (org-glance-test:headline "held" "* Held"))
       (org-glance-cache:reconcile-inventory ,graph)
       ,@body)))

(ert-deftest org-glance-test:session-point-read-unregistered ()
  "A warm batch read has no session lease to look up."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "held" "* Held"))
    (should (org-glance-graph:live-meta graph "held"))
    (let ((lookup (symbol-function 'org-glance-session--lookup)) (calls 0))
      (cl-letf (((symbol-function 'org-glance-session--lookup)
                 (lambda (root) (cl-incf calls) (funcall lookup root))))
        (dotimes (_ 10) (should (org-glance-graph:live-meta graph "held"))))
      (should (zerop calls)))))

(ert-deftest org-glance-test:session-point-read-burst ()
  "Bound lease directory probes independently of the number of readers."
  (org-glance-test--with-older-graph graph
    (let* ((directory (org-glance-session:directory (org-glance-graph:directory graph)))
           (attributes (symbol-function 'file-attributes))
           (now (+ (float-time) org-glance-session--probe-seconds))
           (probes 0))
      (cl-letf (((symbol-function 'float-time) (lambda (&optional _) now))
                ((symbol-function 'file-attributes)
                 (lambda (file &rest args)
                   (when (equal file directory) (cl-incf probes))
                   (apply attributes file args))))
        (dotimes (_ 10) (should (org-glance-graph:live-meta graph "held"))))
      (should (<= probes 1)))))

(ert-deftest org-glance-test:older-session-read-warning ()
  "Keep cache and canonical reads available with one warning per handoff."
  (org-glance-test--with-older-graph graph
    (let ((warnings 0))
      (cl-letf (((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (org-glance-test--newer-session
         graph
         (lambda ()
           (should (org-glance-graph:live-meta graph "held"))
           (should (= 1 warnings))
           (dotimes (_ 2)
             (should (equal "Held" (org-glance-headline-metadata:title
                                    (org-glance-cache:metadata graph "held"))))
             (should (string-prefix-p "* Held" (org-glance-graph:get-content graph "held"))))
           (should (= 1 warnings))))
        (org-glance-graph:add graph (org-glance-test:headline "again" "* Again"))
        (should (org-glance-cache:metadata graph "again"))))))

(ert-deftest org-glance-test:older-session-late-open ()
  "An older process joining late may read before any bootstrap write."
  (org-glance-test:with-graph initial
    (org-glance-graph:add initial (org-glance-test:headline "held" "* Held"))
    (org-glance-test--newer-session
     initial
     (lambda ()
       (let ((noninteractive nil)
             (org-glance-graph:list (make-hash-table :test #'equal))
             (path (org-glance-graph:headline-meta-path initial))
             (touch (symbol-function 'f-touch))
             (heal (symbol-function 'org-glance-graph--heal))
             writes)
         (cl-letf (((symbol-function 'f-touch)
                    (lambda (file &rest args)
                      (when (equal file path) (push 'touch writes))
                      (apply touch file args)))
                   ((symbol-function 'org-glance-graph--heal)
                    (lambda (graph) (push 'heal writes) (funcall heal graph))))
           (let ((graph (org-glance-graph (org-glance-graph:directory initial))))
             (should (org-glance-cache:metadata graph "held"))
             (should-not writes))))))))

(ert-deftest org-glance-test:older-session-automatic-work ()
  "Pause routine, urgent and pilot work on the displaced graph alone."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let ((directory (org-glance-graph:directory graph))
             launched polled)
         (cl-letf (((symbol-function 'make-process)
                    (lambda (&rest _) (setq launched t) 'queued-process))
                   ((symbol-function 'org-glance-cache--poll-change-log)
                    (lambda (_) (setq polled t))))
           (org-glance-cache--inventory-tick)
           (org-glance-cache:refresh-async graph t)
           (remhash graph org-glance-cache--refresh-processes)
           (let ((org-glance-change-log-pilot-directory directory))
             (org-glance-cache--change-log-tick directory))
           (should-not (delq nil (list launched polled)))
           (org-glance-test:with-graph independent
             (org-glance-cache:refresh-async independent t)
             (should launched))))))))

(ert-deftest org-glance-test:status-displaced-report ()
  "Read status after another Emacs takes ownership and refuse a retry."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (should-not (org-glance-session:current-p dir :retry t))
       (should (eq 'read-only (car (org-glance-session:status (org-glance-graph:directory graph)))))
       (org-glance-cache:refresh-async graph t)
       (org-glance-test:check-decision graph :reason 'owner :trigger 'requested)
       (save-window-excursion
         (org-glance-test:with-open report (org-glance-status dir)
           (with-current-buffer report
             (should (derived-mode-p 'table-view-mode))
             (should (string-search "Read-only" header-line-format))
             (should (string-match-p "read-only" (org-glance-test:table-cell "health:session" "phase")))
             (should (string-match-p "owner" (org-glance-test:table-cell "health:scheduler" "phase")))
             (should-error (call-interactively (key-binding (kbd "r"))) :type 'user-error)
             (should-not (gethash graph org-glance-cache--refresh-processes)))))))))

(ert-deftest org-glance-test:older-session-explicit-reconciliation ()
  "Reject manual repair while another interactive session has precedence."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let (allowed)
         (dolist (fn '(org-glance-cache:reconcile-inventory org-glance-cache:rebuild
                       org-glance-cache:refresh org-glance-graph:refresh-external))
           (condition-case nil
               (progn (funcall fn graph) (push fn allowed))
             (user-error nil)))
         (should-not allowed))))
    (org-glance-cache:reconcile-inventory graph)))

(ert-deftest org-glance-test:older-session-yields-worker ()
  "Withdraw the older ticket without treating the handoff as user cancellation."
  (org-glance-test--with-older-graph graph
    (let ((root (org-glance-graph:directory graph))
          (command (symbol-function 'org-glance-cache--worker-command))
          (ready (f-join dir "ready"))
          worker)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'org-glance-cache--worker-command)
                       (lambda (target)
                         (let ((args (funcall command target))
                               (pause `(advice-add
                                        'org-glance-cache--refresh-once :before
                                        (lambda (&rest _)
                                          (write-region "ready" nil ,ready nil 'silent)
                                          (while (file-exists-p org-glance-cache--worker-ticket)
                                            (sleep-for 0.05))
                                          (org-glance-cache--check-cancel)))))
                           (append (butlast args 2)
                                   (list "--eval" (prin1-to-string pause)) (last args 2))))))
              (org-glance-cache:refresh-async graph t))
            (setq worker (gethash graph org-glance-cache--refresh-processes))
            (with-timeout (30 (ert-fail "Older worker did not start"))
              (while (and (process-live-p worker) (not (file-exists-p ready)))
                (accept-process-output worker 0.05)))
            (should (process-live-p worker))
            (org-glance-test--newer-session
             graph
             (lambda ()
               (org-glance-cache--inventory-tick)
               (should-not (file-exists-p (process-get worker 'ticket)))
               (with-timeout (30 (ert-fail "Owner did not yield"))
                 (while (process-live-p worker) (accept-process-output worker 0.05)))
               (should-not (org-glance-job:active root))
               (should (eq 'yielded (org-glance-job-outcome (car (org-glance-job:recent root)))))
               (should-not (gethash graph org-glance-cache--refresh-cancelled-at))
               (should-not (gethash graph org-glance-cache--refresh-failed-at)))))
        (when (and worker (process-live-p worker)) (delete-process worker))))))

(ert-deftest org-glance-test:older-session-init ()
  "Opening the older session cannot create absent settings."
  (org-glance-test:with-graph initial
    (org-glance-test--newer-session
     initial
     (lambda ()
       (let* ((noninteractive nil)
              (org-glance-plugins nil)
              (org-glance-graph:list (make-hash-table :test #'equal))
              (default-directory (org-glance-graph:directory initial))
              (path (expand-file-name "settings/glance.json" default-directory)))
         (setenv "GLANCE_CONFIG_FILE" path)
         (org-glance-init default-directory)
         (should-not (file-exists-p path)))))))

(ert-deftest org-glance-test:older-session-manual-workers ()
  "Disallow starting explicit repair processes from the displaced session."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let ((directory (org-glance-graph:directory graph))
             launched)
         (cl-letf (((symbol-function 'make-process)
                    (lambda (&rest _) (setq launched t) (error "Unexpected child"))))
           (should-error (org-glance-reindex directory) :type 'user-error)
           (should-error (org-glance-rebuild-cache directory) :type 'user-error)
           (should-not launched)))))))

(ert-deftest org-glance-test:older-session-empty-projection ()
  "An unverified empty index needs a diagnostic in an older session."
  (org-glance-test--with-older-graph graph
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "DELETE FROM headline_projection")
      (org-glance-test--newer-session
       graph
       (lambda ()
         (let ((before (sqlite-select db "PRAGMA data_version")))
           (should-error (org-glance-cache:headlines graph) :type 'user-error)
           (should (equal before (sqlite-select db "PRAGMA data_version")))))))))

(ert-deftest org-glance-test:older-session-first-pilot-tick ()
  "The pilot may run before the first routine callback after takeover."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let ((org-glance-change-log-pilot-directory (org-glance-graph:directory graph))
             polled)
         (cl-letf (((symbol-function 'org-glance-cache--poll-change-log)
                    (lambda (_) (setq polled t))))
           (org-glance-cache--change-log-tick org-glance-change-log-pilot-directory))
         (should-not polled))))))

(ert-deftest org-glance-test:older-session-notice-commit ()
  "Keep a notice and its projection pending if ownership changes after observation."
  (org-glance-test--with-older-graph graph
    (let* ((id "peer")
           (event (org-glance-version:write-snapshot
                   (org-glance-graph:headline-data-path graph id) id nil "peer"
                   (org-glance-test:org-with-id "* Peer" id)))
           (segment "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (bytes (org-glance-change-log:encode "put" id (org-glance-version:id event)))
           (publish (symbol-function 'org-glance-cache:with-log-cursor))
           reached)
      (cl-letf (((symbol-function 'org-glance-cache:with-log-cursor)
                 (lambda (&rest args)
                   (org-glance-test--newer-session
                    graph (lambda () (setq reached t) (apply publish args))))))
        (condition-case nil
            (org-glance-cache:consume-log-segment graph segment bytes)
          (user-error nil)))
      (should reached)
      (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
        (should-not (org-glance-cache:log-cursor db segment))
        (should-not (sqlite-select db "SELECT 1 FROM headline_family WHERE logical_id='peer'")))
      (should (= (length bytes) (org-glance-cache:consume-log-segment graph segment bytes))))))

(ert-deftest org-glance-test:older-session-failed-peer-open ()
  "A failed first open leaves no lease that can displace an existing session."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph (lambda () (org-glance-cache:reconcile-inventory graph)) t)))

(ert-deftest org-glance-test:older-session-write-boundaries ()
  "Block every publication before it mutates the older session's graph."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let* ((revision (org-glance-config-file:revision (org-glance-config:snapshot graph)))
              (notice (org-glance-graph:external-path graph))
              (original (org-glance-graph:get-content graph "held"))
              (spent (f-join (org-glance-graph--external-spent-path graph) "old.jsonl"))
              allowed)
         (org-glance-test:write spent "{}\n")
         (org-glance-test:write notice "{\"id\":\"held\"}\n")
         (dolist (call (list (list #'org-glance-checkpoint:seal graph)
                             (list #'org-glance-graph:reindex graph)
                             (list #'org-glance-graph:clear-spent-external graph)
                             (list #'org-glance-graph:reset-external graph)
                             (list #'org-glance-graph:insert graph '((:id "ghost" :tombstone t)))
                             (list #'org-glance-graph:migrate-versions graph)
                             (list #'org-glance-graph:compact graph)
                             (list #'org-glance-graph:cache-write graph "probe" t)
                             (list #'org-glance-config:set-tree-setting
                                   graph "inboxTag" "new" :expected revision)
                             (list #'org-glance-graph:add graph
                                   (org-glance-test:headline "blocked" "* Blocked"))
                             (list #'org-glance-graph:delete graph "held")))
           (condition-case nil
               (progn (apply (car call) (cdr call)) (push (car call) allowed))
             (user-error nil)))
         (should-not allowed)
         (should (file-exists-p spent))
         (should (org-glance-graph--external-pending-p graph))
         (should-not (org-glance-graph:get-content graph "blocked"))
         (should (equal original (org-glance-graph:get-content graph "held")))
         (should (equal revision (org-glance-config-file:revision
                                  (org-glance-config:snapshot graph)))))))))

(ert-deftest org-glance-test:older-session-write-material-draft ()
  "Preserve the older editor and retry its exact draft after owner death."
  (org-glance-test--with-older-graph graph
    (org-glance-test:with-material (buffer graph "held")
      (goto-char (point-max))
      (insert "\nPrivate draft\n")
      (let ((draft (buffer-string))
            (saved (org-glance-graph:get-content graph "held")))
        (org-glance-test--newer-session
         graph
         (lambda ()
           (with-current-buffer buffer
             (should-error (org-glance-test:save) :type 'user-error)
             (should (buffer-modified-p))
             (should (equal draft (buffer-string)))
             (should (equal saved (org-glance-graph:get-content graph "held"))))))
        (org-glance-test:save)
        (should (string-search "Private draft" (org-glance-graph:get-content graph "held")))))))

(ert-deftest org-glance-test:older-session-write-read-sidecars ()
  "Read derived properties without publishing a sidecar."
  (org-glance-test--with-older-graph graph
    (org-glance-property-index:clear graph)
    (org-glance-test--newer-session
     graph
     (lambda ()
       (org-glance-property-index:ensure graph '("held"))
       (should (org-glance-cache:metadata graph "held"))
       (should-not (file-exists-p (org-glance-property-index--file graph)))))))

(ert-deftest org-glance-test:older-session-write-metrics ()
  "Keep tag counts available without migrating or seeding metrics."
  (org-glance-test--with-older-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "tagged" "* Tagged :work:"))
    (let ((file (org-glance-tag-metrics--file graph))
          (legacy (org-glance-graph:config-file graph "tag-metrics.eld")))
      (delete-file file)
      (org-glance-test--newer-session
       graph
       (lambda ()
         (org-glance-test:write legacy "nil")
         (let ((metrics (cdr (assoc "work" (org-glance-tag-metrics:all graph)))))
           (should (= 1 (plist-get metrics :count)))
           (should (equal '(t nil) (mapcar #'file-exists-p (list legacy file))))))))))

(ert-deftest org-glance-test:older-session-write-overview ()
  "A cold Overview and its refresh render without publishing an artifact."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let ((org-glance-graph graph))
         (save-window-excursion
           (org-glance-test:with-open buffer (org-glance-overview:visit graph)
             (with-current-buffer buffer
               (org-glance-overview:refresh)
               (should (string-search "Held" (buffer-string)))
               (should-not (file-exists-p (org-glance-overview:cache-path graph)))))))))))

(ert-deftest org-glance-test:older-session-write-overview-collision ()
  "Leave an unrelated draft occupying the previous Overview name intact."
  (org-glance-test--with-older-graph graph
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let ((org-glance-graph graph) name)
         (save-window-excursion
           (org-glance-test:with-open first (org-glance-overview:visit graph)
             (setq name (buffer-name first)))
           (org-glance-test:with-open draft (generate-new-buffer name)
             (with-current-buffer draft (insert "Private draft"))
             (org-glance-test:with-open second (org-glance-overview:visit graph)
               (should (equal "Private draft" (with-current-buffer draft (buffer-string))))
               (should (buffer-modified-p draft))
               (should (string-search "Held" (with-current-buffer second (buffer-string))))))))))))

(ert-deftest org-glance-test:older-session-write-agenda ()
  "Keep Agenda readable in memory and release each passive source."
  (org-glance-test--with-older-graph graph
    (org-glance-graph:add graph (org-glance-test:headline
                                 "agenda" "* TODO MyTestAgenda"
                                 (format-time-string "SCHEDULED: <%Y-%m-%d %a>")))
    (org-glance-test--newer-session
     graph
     (lambda ()
       (let ((org-glance-graph graph)
             (org-agenda-buffer-name "*Test Org Agenda*")
             previous)
         (save-window-excursion
           (dotimes (_ 2)
             (org-glance-agenda)
             (should (derived-mode-p 'org-agenda-mode))
             (should (string-search "MyTestAgenda" (buffer-string)))
             (when previous (should-not (file-exists-p previous)))
             (with-current-buffer org-glance-overview--agenda-source
               (should buffer-read-only)
               (setq previous buffer-file-name)
               (should-not (file-in-directory-p previous (org-glance-graph:directory graph)))
               (should (zerop (file-attribute-size (file-attributes previous))))))
           (kill-buffer (current-buffer))
           (should-not (file-exists-p previous))
           (should-not (file-exists-p (org-glance-overview:cache-path graph)))))))))

(ert-deftest org-glance-test:older-session-write-reset ()
  "Keep the committed relay position intact when reset is refused."
  (org-glance-test--with-older-graph graph
    (let* ((path (org-glance-graph:external-path graph))
           (cursor (org-glance-graph--external-cursor-path path)))
      (org-glance-test:write path "{\"id\":\"held\"}\n")
      (org-glance-graph:refresh-external graph)
      (let ((before (f-read-bytes cursor)))
        (org-glance-test--newer-session
         graph
         (lambda ()
           (should-error (org-glance-graph:reset-external graph) :type 'user-error)
           (should (equal before (and (file-exists-p cursor) (f-read-bytes cursor))))))))))

(ert-deftest org-glance-test:older-session-write-aliased-paths ()
  "Recognize paths inside a displaced graph even through an alias."
  (org-glance-test--with-older-graph graph
    (with-temp-directory root
      (let* ((dir (org-glance-graph:directory graph))
             (alias (f-join root "alias"))
             (family (org-glance-graph:headline-data-path graph "held"))
             (aliased (f-join alias (file-relative-name family dir)))
             (legacy (org-glance-graph:headline-data-path graph "legacy"))
             (parent (org-glance-version:id (car (org-glance-version:current family "held"))))
             (text (org-glance-graph:get-content graph "held"))
             (event (org-glance-version:write-snapshot family "held" (list parent) "peer" text))
             (metadata (f-join dir "old.metadata.el"))
             (meta (org-glance-graph:meta-path graph)))
        (make-symbolic-link dir alias)
        (org-glance-test--newer-session
         graph
         (lambda ()
           (let ((process-environment (copy-sequence process-environment))
                 (control (f-join root "new-control")))
             (setenv "GLANCE_CONFIG_FILE" (f-join control "config.json"))
             (should-error (org-glance-config-file:initialize alias) :type 'user-error)
             (should-not (file-exists-p control)))
           (org-glance-test:write metadata "legacy")
           (org-glance-test:write (f-join legacy "data.org")
                                  (org-glance-test:org-with-id "* Legacy" "legacy"))
           (delete-file (f-join meta "SCHEMA"))
           (let (allowed)
             (dolist (call (list (list #'org-glance-config-file:write alias :expected nil :change #'identity)
                                 (list #'org-glance-migrate alias)
                                 (list #'org-glance-change-log:append-put alias nil "held"
                                       (org-glance-version:id event))
                                 (list #'org-glance-version:prune aliased "held" 1)
                                 (list #'org-glance-version:write-snapshot aliased "held" nil "peer" text)
                                 (list #'org-glance-version:migrate-legacy legacy "legacy")
                                 (list #'org-glance-storage:migrate meta)))
               (condition-case nil
                   (progn (apply (car call) (cdr call)) (push (car call) allowed))
                 (user-error nil)))
             (should-not allowed))
           (should (file-exists-p metadata))
           (should (file-exists-p (f-join legacy "data.org")))
           (should-not (file-exists-p (f-join meta "SCHEMA")))
           (should (file-directory-p (org-glance-version:path family parent)))
           (should-not (org-glance-change-log:segments dir))))))))

(ert-deftest org-glance-test:older-session-write-repetition ()
  "Keep repeat history and the authored body untouched while displaced."
  (org-glance-test--with-older-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "repeat" "* DONE Routine"
                                "SCHEDULED: <2026-06-07 Sun +1d>" "Private entry"))
    (org-glance-test:with-material (buffer graph "repeat")
      (org-glance-test--newer-session
       graph
       (lambda ()
         (with-current-buffer buffer
           (goto-char (point-min))
           (let ((org-glance-repeat-history-depth 7))
             (condition-case nil (org-glance-material:snapshot-on-repeat)
               (user-error nil)))
           (should-not (org-glance-graph:occurrences graph "repeat"))
           (should (string-search "Private entry" (buffer-string)))))))))

(ert-deftest org-glance-test:older-session-write-staged ()
  "Keep the committed index when an older session submits a prepared stage."
  (org-glance-test--with-older-graph graph
    (with-temp-directory root
      (let ((path (org-glance-cache:path graph))
            (stage (f-join root "stage.sqlite3")))
        (org-glance-test:with-sqlite (db path)
          (sqlite-execute db "VACUUM INTO ?" (vector stage))
          (org-glance-test--newer-session
           graph
           (lambda ()
             (let ((before (sqlite-select db "PRAGMA data_version")))
               (should-error (org-glance-cache:publish-staged path stage) :type 'user-error)
               (should (equal before (sqlite-select db "PRAGMA data_version")))))))))))

(ert-deftest org-glance-test:older-session-write-family-alias ()
  "An alias directly to a family cannot bypass its graph's session."
  (org-glance-test--with-older-graph graph
    (with-temp-directory root
      (let ((alias (f-join root "family"))
            (dir (org-glance-graph:headline-data-path graph "held")))
        (make-symbolic-link dir alias)
        (org-glance-test--newer-session
         graph
         (lambda ()
           (let ((before (directory-files-recursively dir "." t)))
             (should-error (org-glance-version:write-snapshot
                            alias "held" nil "peer" (org-glance-graph:get-content graph "held"))
                           :type 'user-error)
             (should (equal before (directory-files-recursively dir "." t))))))))))

(ert-deftest org-glance-test:older-session-write-archive ()
  "Leave old snapshot payloads in place when archive is refused."
  (org-glance-test--with-older-graph graph
    (let* ((dir (org-glance-graph:headline-data-path graph "held"))
           (parent (org-glance-version:id (car (org-glance-version:current dir "held"))))
           (active (org-glance-version:data-file dir parent)))
      (org-glance-version:write-snapshot dir "held" (list parent) "peer"
                                         (org-glance-graph:get-content graph "held"))
      (org-glance-test--newer-session
       graph
       (lambda ()
         (should-error (org-glance-version:archive-old-snapshots
                        (org-glance-graph:directory graph) dir "held" 1 nil nil)
                       :type 'user-error)
         (should (file-exists-p active)))))))

(defun org-glance-test--race-pilot-worker (again)
  "Race all pilot publication attempts, then repeat when AGAIN is non-nil."
  (org-glance-test:with-graph graph
    (let* ((root (org-glance-graph:directory graph))
           (org-glance-change-log-pilot-directory root)
           (id "concurrent")
           (family (org-glance-graph:headline-data-path graph id))
           (text (org-glance-test:org-with-id "* First" id))
           (parent (org-glance-version:id
                    (org-glance-version:write-snapshot family id nil "peer" text)))
           (segment "32ea43e7-cf4f-4f4a-9baa-961be327a529/00000000.jsonl")
           (file (f-join root ".org-glance" "log" segment))
           (key (concat "local/" segment))
           (path (org-glance-cache:path graph))
           (attempts (f-join dir "attempts"))
           (command (symbol-function 'org-glance-cache--worker-command))
           (race `(setq org-glance-cache--recovery-publication-hook
                        (lambda ()
                          (write-region "x" nil ,attempts t 'silent)
                          (let ((n (file-attribute-size (file-attributes ,attempts))))
                            (if (= n 2)
                                (org-glance-version:write-snapshot
                                 ,family ,id (list ,parent) "peer" ,text)
                              (let ((db (sqlite-open ,path)))
                                (unwind-protect
                                    (org-glance-cache:with-log-cursor
                                     db ,key :expected (org-glance-cache:log-cursor db ,key)
                                     :next n :publish #'ignore)
                                  (sqlite-close db)))))))))
      (org-glance-cache:refresh-batch root)
      (cl-labels
          ((offset ()
             (org-glance-test:with-sqlite (db path)
               (org-glance-cache:log-cursor db (concat "portable/" segment))))
           (race-worker (run)
             (cl-letf (((symbol-function 'org-glance-cache--worker-command)
                        (lambda (target)
                          (let ((args (funcall command target)))
                            (append (butlast args 2)
                                    (list "--eval" (prin1-to-string race)) (last args 2))))))
               (if (= run 1) (org-glance-cache:refresh-async graph t)
                 (org-glance-cache--change-log-tick root)))
             (let ((worker (gethash graph org-glance-cache--refresh-processes)))
               (should (processp worker))
               (with-timeout (30 (ert-fail "Pilot did not finish"))
                 (while (process-live-p worker) (accept-process-output worker 0.05)))
               (should-not (zerop (process-exit-status worker))))
             (should (gethash graph org-glance-cache--refresh-failed-at))
             (should (= (* run org-glance-cache--publication-attempts)
                        (file-attribute-size (file-attributes attempts))))
             (should-not (offset))))
        (race-worker 1)
        (let* ((head (org-glance-version:id (car (org-glance-version:current family id))))
               (version (org-glance-version:write-snapshot
                         family id (list head) "peer" (org-glance-test:org-with-id "* New" id)))
               (put (org-glance-change-log:encode "put" id (org-glance-version:id version))))
          (make-directory (file-name-directory file) t)
          (f-write-bytes put file)
          (when again
            (race-worker 2)
            (dotimes (_ 3) (org-glance-cache--change-log-tick root))
            (should-not (gethash graph org-glance-cache--refresh-processes))
            (should-not (offset)))
          (let ((org-glance-cache-refresh-interval (if again 0 org-glance-cache-refresh-interval)))
            (org-glance-cache--change-log-tick root))
          (org-glance-test:await-cache-worker graph)
          (should-not (gethash graph org-glance-cache--refresh-failed-at))
          (should (equal (length put) (offset)))
          (should (equal "New" (org-glance-headline-metadata:title
                                (org-glance-cache:headline graph id)))))))))

(ert-deftest org-glance-test:pilot-exhausted-worker-prompt ()
  "Resume notice delivery on the first scheduled retry after transient drift."
  (org-glance-test--race-pilot-worker nil))

(ert-deftest org-glance-test:pilot-exhausted-worker-bound ()
  "A second racing worker holds notices until the regular throttle expires."
  (org-glance-test--race-pilot-worker t))

;;; test-cache-coordination.el ends here
