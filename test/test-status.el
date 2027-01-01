;;; test-status.el --- Maintenance progress and reports -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-glance)
(require 'org-glance-job)

(defun org-glance-test--status-filter (close-log)
  "Feed fragmented worker output, closing the log first when CLOSE-LOG is set."
  (let* ((log (generate-new-buffer " *status-log*"))
         (worker (make-pipe-process :name "status-test" :noquery t :buffer log))
         (line "org-glance: cache reconcile: census (1/3 families, 0.1s)"))
    (unwind-protect
        (progn
          (when close-log (kill-buffer log))
          (org-glance-cache--progress-filter worker (substring line 0 10))
          (should-not (process-get worker 'progress))
          (org-glance-cache--progress-filter
           worker (concat (substring line 10) (if close-log "\n" "\nother output\n")))
          (should (equal line (process-get worker 'progress)))
          (unless close-log
            (should (equal (concat line "\nother output\n")
                           (with-current-buffer log (buffer-string))))))
      (delete-process worker)
      (when (buffer-live-p log) (kill-buffer log)))))

(ert-deftest org-glance-test:status-coalesced-output ()
  (org-glance-test--status-filter nil))

(ert-deftest org-glance-test:status-closed-log ()
  (org-glance-test--status-filter t))

(ert-deftest org-glance-test:status-wire-phases ()
  "Decode complete phases across arbitrary chunks, preserving human output."
  (with-temp-directory root
    (with-temp-buffer
      (let* ((worker (make-pipe-process :name "status-wire" :buffer (current-buffer)))
             (job (org-glance-job:begin root 'reconcile 'scheduled worker))
             (wire (concat "\036org-glance-job {\"at\":10,\"phase\":\"scan\",\"completed\":0}\n"
                           "diagnostic\n"
                           "\036org-glance-job {\"at\":11,\"phase\":\"scan\",\"completed\":5,"
                           "\"total\":10,\"counters\":{\"visited\":5}}\n"
                           "\036org-glance-job {\"at\":12,\"phase\":\"verify\",\"family\":\"item\","
                           "\"completed\":3,\"total\":9,\"unit\":\"events\"}\ntail")))
        (unwind-protect
            (progn
              (org-glance-cache--progress-filter worker (substring wire 0 7))
              (should-not (org-glance-job-phase job))
              (org-glance-cache--progress-filter worker (substring wire 7))
              (org-glance-job:flush worker)
              (should (equal "diagnostic\ntail" (buffer-string)))
              (let ((scan (car (org-glance-job-phases job)))
                    (phase (org-glance-job-phase job)))
                (should (equal '(10 11 12 0 5 10)
                               (mapcar (lambda (k) (plist-get scan k))
                                       '(:started :updated :finished :first-count :completed :total))))
                (should (equal "item" (plist-get phase :family)))
                (should (equal "events" (plist-get phase :unit)))
                (should (equal '(:visited 5) (org-glance-job-counters job))))
              (org-glance-job:record job '(:attempt 2))
              (should (= 2 (org-glance-job-attempt job)))
              (should-not (org-glance-job-counters job))
              (should-not (org-glance-job-phase job)))
          (org-glance-job:finish job 'failed)
          (delete-process worker))))))

(ert-deftest org-glance-test:status-bounded-history ()
  "Retain the newest runs and phase samples within the configured bounds."
  (with-temp-directory root
    (dotimes (_ org-glance-job--recent-limit)
      (org-glance-job:finish (org-glance-job:begin root 'reconcile 'scheduled) 'complete))
    (let ((job (org-glance-job:begin root 'reconcile 'startup)))
      (dotimes (index (1+ org-glance-job--phase-limit))
        (org-glance-job:record job (list :phase "verify" :unit "events"
                                         :family (number-to-string index))))
      (org-glance-job:finish job 'failed)
      (should (= org-glance-job--recent-limit (length (org-glance-job:recent root))))
      (should (eq job (car (org-glance-job:recent root))))
      (should (= org-glance-job--phase-limit (length (org-glance-job-phases job))))
      (should (equal "1" (plist-get (car (last (org-glance-job-phases job))) :family))))))

(ert-deftest org-glance-test:status-quiet-startup ()
  "Record a warm startup without echoing routine worker chatter."
  (org-glance-test:with-graph graph
    (org-glance-cache:rebuild graph)
    (let ((root (org-glance-graph:directory graph))
          (org-glance-cache--refresh-synchronously nil)
          announcements)
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (when (and format (string-prefix-p "org-glance:" (apply #'format format args)))
                     (push (apply #'format format args) announcements)))))
        (org-glance-cache--refresh-on-open graph)
        (let ((job (org-glance-job:active root)))
          (should (eq 'startup (org-glance-job-trigger job)))
          (should (eq 'reconcile (org-glance-job-kind job)))
          (org-glance-cache:refresh-async graph t)
          (should (equal (list job) (org-glance-job:active-runs root)))
          (org-glance-test:await-cache-worker graph)
          (should (eq job (car (org-glance-job:recent root))))
          (should (eq 'no-work (org-glance-job-outcome job)))
          (should (<= (org-glance-job-started job) (org-glance-job-finished job)))))
      (should-not announcements))))

(ert-deftest org-glance-test:status-concurrent-runs ()
  "Retire each job once and preserve other active runs and graphs."
  (with-temp-directory root
    (with-temp-directory other
      (let ((first (org-glance-job:begin root 'reconcile 'scheduled))
            (second (org-glance-job:begin root 'reindex 'manual))
            (peer (org-glance-job:begin other 'reconcile 'scheduled)))
        (org-glance-job:finish first 'failed)
        (org-glance-job:finish first 'complete)
        (should (equal (list second) (org-glance-job:active-runs root)))
        (should (equal (list peer) (org-glance-job:active-runs other)))
        (org-glance-job:finish second 'complete)
        (org-glance-job:finish peer 'cancelled)
        (should (equal '(complete failed) (mapcar #'org-glance-job-outcome
                                                (org-glance-job:recent root))))
        (should (equal (list peer) (org-glance-job:recent other)))))))

(defun org-glance-test--stale-status-action (key)
  "Check that KEY refuses to use an incompatible runtime after display."
  (cl-letf (((symbol-function 'org-glance-cache:status-problems) nil))
    (let ((err (should-error (call-interactively (key-binding (kbd key))) :type 'user-error)))
      (should (string-match-p "restart" (error-message-string err))))))

(ert-deftest org-glance-test:status-missing-runtime ()
  "Explain a missing cache API and recover when it becomes available."
  (with-temp-directory parent
    (let ((dir (f-join parent "unopened")))
      (save-window-excursion
        (org-glance-test:with-open report
            (cl-letf (((symbol-function 'org-glance-cache:status-problems) nil))
              (org-glance-status dir))
          (with-current-buffer report
            (should (table-view--goto-id "health:runtime"))
            (should (string-match-p "restart" (buffer-string)))
            (should-not (table-view--goto-id "cache"))
            (cl-letf (((symbol-function 'org-glance-cache:status-problems) nil))
              (org-glance-status--tick)
              (call-interactively (key-binding (kbd "RET")))
              (org-glance-test:with-open details (current-buffer)
                (should-not (eq details report))
                (should (string-search "org-glance-cache:status-problems" (buffer-string)))))
            (switch-to-buffer report)
            (call-interactively (key-binding (kbd "g")))
            (should (table-view--goto-id "cache"))
            (should-not (file-exists-p dir))))))))

(ert-deftest org-glance-test:status-missing-display ()
  "Keep runtime guidance accessible after a view or job API disappears."
  (with-temp-directory root
    (save-window-excursion
      (cl-letf (((symbol-function 'org-glance-view:display-table) nil)
                ((symbol-function 'org-glance-job:latest) nil))
        (org-glance-test:with-open report (org-glance-status root)
          (with-current-buffer report
            (should (string-match-p "restart" (buffer-string)))
            (org-glance-status--tick)
            (should-not (org-glance-status--mode-line))))))))

(ert-deftest org-glance-test:status-mixed-runtime ()
  "Distinguish a split source checkout from two loaded package versions."
  (should (eq 'ready (plist-get (org-glance-health:runtime) :state)))
  (with-temp-directory elpa
    (let* ((old (f-join elpa "org-glance-1.73.3"))
           (new (f-join elpa "org-glance-1.75.0"))
           (original (symbol-function 'symbol-file))
           (load-path (cons new load-path)))
      (make-directory new)
      (with-temp-file (f-join new "org-glance.el") (insert "(error \"Runtime check loaded a package\")"))
      (should (eq 'restart (plist-get (org-glance-health:runtime) :state)))
      (cl-letf (((symbol-function 'symbol-file)
                 (lambda (symbol &optional type)
                   (let ((path (funcall original symbol type)))
                     (if (and path (string-prefix-p "org-glance" (file-name-base path)))
                         (f-join (if (string-match-p "org-glance-\\(job\\|session\\|status\\|health\\)\\."
                                                     (file-name-nondirectory path))
                                     new old)
                                 (file-name-nondirectory path))
                       path)))))
        (let* ((load-history (copy-sequence load-history))
               (runtime (org-glance-health:runtime t))
               (detail (string-join (plist-get runtime :detail) "\n")))
          (should (eq 'mixed (plist-get runtime :state)))
          (should (string-search "1.73.3" detail))
          (should (string-search "1.75.0" detail))
          (should (string-match-p "restart" (plist-get runtime :action))))))))

(ert-deftest org-glance-test:status-passive-report ()
  "Open an unseen graph without initialization or schema changes."
  (with-temp-directory parent
    (let* ((dir (f-join parent "unopened"))
           (root (f-full (file-truename dir)))
           (graph (make-org-glance-graph :directory root))
           (path (org-glance-cache:path graph)))
      (should (commandp 'org-glance-status))
      (cl-letf (((symbol-function 'org-glance-graph)
                 (lambda (&rest _) (ert-fail "Status opened the graph")))
                ((symbol-function 'org-glance-cache:refresh-async)
                 (lambda (&rest _) (ert-fail "Passive status started a worker"))))
        (save-window-excursion
          (org-glance-test:with-open report (org-glance-status dir)
            (with-current-buffer report
              (should (derived-mode-p 'table-view-mode))
              (should buffer-read-only)
              (should (eq 'missing (plist-get (org-glance-cache:status-problems graph) :state)))
              (should-not (file-exists-p dir))
              (make-directory (file-name-directory path) t)
              (org-glance-test:with-sqlite (db path)
                (sqlite-execute db (format "PRAGMA user_version=%d" (1+ org-glance-cache:version))))
              (let ((before (f-read-bytes path)))
                (call-interactively (key-binding (kbd "g")))
                (should (eq 'unsupported (plist-get (org-glance-cache:status-problems graph) :state)))
                (should (equal before (f-read-bytes path))))
              (should-not (org-glance-session:id root))
              (should-not (gethash root org-glance-graph:list)))))))))

(ert-deftest org-glance-test:status-estimate ()
  "Estimate from actual sample deltas and withhold misleading estimates."
  (let ((phase '(:started 10 :first-count 4 :updated 12 :completed 8 :total 20)))
    (pcase-let ((`(,rate . ,left) (org-glance-status--estimate phase)))
      (should (= 2 rate))
      (should (= 6 left)))
    (dolist (change '((:total nil) (:total 0) (:completed 20) (:completed 4)
                      (:completed 1) (:updated 10) (:updated 10.1)))
      (should-not (org-glance-status--estimate (append change phase))))))

(ert-deftest org-glance-test:status-terminal-percent ()
  "Render the percentage through a terminal Emacs mode line."
  (let* ((process-environment (copy-sequence process-environment))
         (probe '(let ((job (org-glance-job:begin temporary-file-directory 'rebuild 'manual)))
                   (org-glance-job:record job '(:phase "Scan" :completed 25 :total 100))
                   (kill-emacs (if (string-search "25/100 25%" (format-mode-line mode-line-format))
                                   0 1))))
         (command (append
                   (list (expand-file-name invocation-name invocation-directory) "-Q" "-nw")
                   (cl-loop for path in (org-glance--batch-worker-load-paths 'org-glance-status)
                            append (list "-L" path))
                   (list "-l" "org-glance" "--eval" (prin1-to-string probe)))))
    (setenv "TERM" "xterm")
    (with-temp-buffer
      (let ((worker (make-process :name "status-terminal" :buffer (current-buffer)
                                  :command command :connection-type 'pty :noquery t)))
        (unwind-protect
            (with-timeout (20 (ert-fail (buffer-string)))
              (while (process-live-p worker) (accept-process-output worker 0.1))
              (ert-info ((buffer-string)) (should (zerop (process-exit-status worker)))))
          (when (process-live-p worker) (delete-process worker)))))))

(ert-deftest org-glance-test:status-slow-progress ()
  "A heartbeat alone cannot renew a stale estimate or imply counted progress."
  (with-temp-directory root
    (let* ((job (org-glance-job:begin root 'reconcile 'scheduled))
           (now (float-time))
           (paused (- now (1+ org-glance-status--slow-seconds))))
      (unwind-protect
          (save-window-excursion
            (setf (org-glance-job-started job) (- paused 2))
            (org-glance-job:record job (list :phase "Scan" :at (- paused 2)
                                             :completed 0 :total 100))
            (org-glance-job:record job (list :phase "Scan" :at paused
                                             :completed 2 :total 100))
            (org-glance-job:record job (list :at now))
            (let* ((row (org-glance-status--job-row job))
                   (timing (table-view--cell row "timing")))
              (should-not (string-search "left" timing))
              (should-not (string-search "/s" timing))
              (should (string-match-p (rx (or "Last count" "Slow")) (table-view--cell row "context")))
              (org-glance-status--inspect nil row)
              (org-glance-test:with-open details (current-buffer)
                (should-not (string-search "estimated" (buffer-string)))
                (should (string-search "Scan" (buffer-string))))
              (should (eq job (org-glance-job:active root)))))
        (org-glance-job:finish job 'complete)))))

(ert-deftest org-glance-test:status-passive-wal ()
  "See peer commits without creating WAL sidecars for a closed cache."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "one" "* One"))
    (org-glance-cache:close-readers graph)
    (let* ((cache (org-glance-graph:cache-path graph))
           (files (directory-files cache)))
      (should (eq 'available (plist-get (org-glance-cache:status-problems graph) :state)))
      (should (plist-get (org-glance-cache:status-history graph "one") :value))
      (should (equal files (directory-files cache))))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "UPDATE headline_family SET verified=0 WHERE logical_id='one'")
      (let ((rows (plist-get (org-glance-cache:status-problems graph) :families)))
        (should (equal "one" (caar rows)))))))

(ert-deftest org-glance-test:status-excludes-staging ()
  "Keep unpublished repairs out of a report refreshed during staging."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "private" "* Private"))
    (org-glance-cache--with-staged-generation
     graph
     (lambda ()
       (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
         (sqlite-execute db "UPDATE headline_family SET verified=0 WHERE logical_id='private'"))
       (let ((report (org-glance-cache:status-problems graph)))
         (should (eq 'available (plist-get report :state)))
         (should-not (plist-get report :families))))
     :publish-if #'ignore)))

(ert-deftest org-glance-test:status-unresolved-limit ()
  "Bound diagnostics and distinguish conflict, damage and incomplete history."
  (org-glance-test:with-graph graph
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (dotimes (index (1+ org-glance-cache--status-family-limit))
        (sqlite-execute db "INSERT INTO headline_family VALUES(?,?,NULL,'x','known',?,0)"
                        (vector (format "item-%04d" index)
                                (pcase index (0 "conflict") (1 "damaged") (_ "live"))
                                (if (< index 2) 1 0))))
      (let* ((report (org-glance-cache:status-problems graph))
             (rows (plist-get report :families)))
        (should (plist-get report :truncated))
        (should (= (length rows) org-glance-cache--status-family-limit))
        (should (equal '("Conflicting versions" "Damaged snapshot" "Incomplete history")
                       (mapcar #'caddr (seq-take rows 3))))))))

(ert-deftest org-glance-test:status-active-report ()
  "Follow a job across the mode line and retain its cell and sort on refresh."
  (org-glance-test:with-graph graph
    (let* ((root (org-glance-graph:directory graph))
           (org-glance-job--active (make-hash-table :test #'equal))
           (log (generate-new-buffer " *status-live*"))
           (worker (make-pipe-process :name "status-active" :buffer log :noquery t))
           (ticket (make-temp-file "status-ticket"))
           (job (org-glance-job:begin root 'reconcile 'scheduled worker log)))
      (unwind-protect
          (save-window-excursion
            (process-put worker 'ticket ticket)
            (org-glance-job:record job '(:phase "Checking" :completed 0))
            (should-not (string-search "0/0" (org-glance-status--mode-line)))
            (org-glance-job:record job '(:phase "Checking" :completed 4 :total 10 :unit "families"))
            (let* ((label (org-glance-status--mode-line))
                   (map (or (get-text-property 0 'local-map label)
                            (get-text-property 0 'keymap label)))
                   (click (lookup-key map [mode-line mouse-1])))
              (should (string-search "4/10" label))
              (should (get-text-property 0 'help-echo label))
              (should (commandp click))
              (org-glance-test:with-open report (org-glance-status root)
                (switch-to-buffer log)
                (call-interactively click)
                (should (eq report (current-buffer)))
                (with-current-buffer report
                  (should (derived-mode-p 'table-view-mode))
                  (let* ((sort '(("task" . t)))
                         (id (cl-find-if (lambda (id) (string-prefix-p "job:" id))
                                         (mapcar (lambda (row) (alist-get 'id row)) table-view--rows))))
                    (should id)
                    (table-view-set-sort sort)
                    (org-glance-test:goto-cell id "progress")
                    (org-glance-job:record job '(:phase "Checking" :completed 8
                                                 :total 10 :unit "families"))
                    (cl-letf (((symbol-function 'org-glance-cache:status-problems)
                               (lambda (_) (ert-fail "A count update reread the same cache"))))
                      (org-glance-status--tick))
                    (should (equal sort (plist-get (table-view-layout) :sort)))
                    (should (equal id (get-text-property (point) 'table-view-id)))
                    (should (equal "progress" (org-glance-view:column-at-point)))
                    (should (string-search "8/10" (org-glance-test:table-cell id "progress")))
                    (call-interactively (key-binding (kbd "l")))
                    (should (eq log (current-buffer)))
                    (switch-to-buffer report)
                    (should (file-exists-p ticket))
                    (cl-letf (((symbol-function 'org-glance-job-p) nil))
                      (org-glance-test--stale-status-action "RET"))
                    (org-glance-test--stale-status-action "c")
                    (should (file-exists-p ticket))
                    (call-interactively (key-binding (kbd "c")))
                    (should-not (file-exists-p ticket))
                    (should (process-live-p worker))))))
            (org-glance-job:finish job 'complete)
            (should-not (org-glance-status--mode-line)))
        (org-glance-job:finish job 'failed)
        (delete-process worker)
        (delete-file ticket)
        (when (buffer-live-p log) (kill-buffer log))))))

(ert-deftest org-glance-test:status-preserves-result ()
  "Keep the completed rebuild visible after quiet follow-up checks."
  (org-glance-test:with-graph graph
    (let* ((root (org-glance-graph:directory graph))
           (job (org-glance-job:begin root 'rebuild 'manual)))
      (org-glance-job:record job '(:counters (:headlines 100)))
      (org-glance-job:finish job 'complete)
      (org-glance-job:finish (org-glance-job:begin root 'reconcile 'index-finished) 'no-work)
      (dotimes (_ org-glance-job--recent-limit)
        (org-glance-job:finish (org-glance-job:begin root 'reconcile 'scheduled) 'no-work))
      (save-window-excursion
        (org-glance-test:with-open report (org-glance-status root)
          (with-current-buffer report
            (should (string-search "Rebuild" (buffer-string)))
            (should (string-search "100" (buffer-string)))
            (table-view--goto-id "cache")
            (call-interactively (key-binding (kbd "h")))
            (org-glance-test:with-open history (current-buffer)
              (should-not (eq report history))
              (should (string-search "No Work" (buffer-string)))
              (should (string-search "Rebuild" (buffer-string))))))))))

(ert-deftest org-glance-test:status-retained-family ()
  "Inspect committed family evidence and retry after an external repair."
  (org-glance-test:with-graph graph
    (let* ((root (org-glance-graph:directory graph))
           (family (org-glance-graph:headline-data-path graph "missing"))
           (id "family:missing")
           (org-glance-cache--refresh-cancelled-at (make-hash-table :test #'eq)))
      (org-glance-graph:add graph (org-glance-test:headline "missing" "* Lost" "Private body"))
      (with-temp-directory saved
        (let ((event (car (org-glance-version:inventory family)))
              (copy (f-join saved "missing")))
          (rename-file family copy)
          (org-glance-cache--reconcile-now graph)
          (save-window-excursion
            (org-glance-test:with-open report (org-glance-status root)
              (with-current-buffer report
                (let* ((problems (org-glance-cache:status-problems graph))
                       (rows (plist-get problems :families)))
                  (should (eq 'available (plist-get problems :state)))
                  (should (equal '(("missing" "Lost"))
                                 (mapcar (lambda (row) (seq-take row 2)) rows)))
                  (should-not (string-empty-p (nth 2 (car rows))))
                  (should-not (string-search "Private body" (prin1-to-string rows))))
                (should (table-view--goto-id id))
                (should (string-search "Lost" (buffer-string)))
                (call-interactively (key-binding (kbd "RET")))
                (org-glance-test:with-open details (current-buffer)
                  (should-not (eq details report))
                  (should (string-search "Incomplete history" (buffer-string)))
                  (should (string-search "missing" (buffer-string))))
                (switch-to-buffer report)
                (should (table-view--goto-id id))
                (org-glance-test--stale-status-action "h")
                (org-glance-test--stale-status-action "r")
                (call-interactively (key-binding (kbd "h")))
                (org-glance-test:with-open history (current-buffer)
                  (should-not (eq report history))
                  (should (string-search event (buffer-string)))
                  (should (table-view--goto-id event))
                  (org-glance-test--stale-status-action "RET")
                  (should-not (string-search "Private body" (buffer-string))))
                (switch-to-buffer report)
                (rename-file copy family)
                (puthash graph (float-time) org-glance-cache--refresh-cancelled-at)
                (should (table-view--goto-id id))
                (call-interactively (key-binding (kbd "r")))
                (org-glance-test:await-cache-worker graph)
                (call-interactively (key-binding (kbd "g")))
                (should-not (table-view--goto-id id))
                (should (org-glance-cache:metadata graph "missing"))))))))))

;;; test-status.el ends here
