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
                           "\"completed\":3,\"total\":9,\"unit\":\"events\"}\n"
                           "\036org-glance-job {\"failed-family\":\"another\"}\ntail")))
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
              (should (equal "another" (org-glance-job-failed-family job)))
              (org-glance-job:record job '(:attempt 2))
              (should-not (org-glance-job-failed-family job))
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
          (org-glance-test:check-decision graph :reason 'started :trigger 'startup)
          (org-glance-cache:refresh-async graph t)
          (org-glance-test:check-decision graph :reason 'worker-active :trigger 'requested)
          (should (eq 'startup (plist-get (org-glance-cache:status-scheduler graph)
                                          :active-trigger)))
          (should (equal (list job) (org-glance-job:active-runs root)))
          (org-glance-test:await-cache-worker graph)
          (should (eq job (car (org-glance-job:recent root))))
          (should (eq 'no-work (org-glance-job-outcome job)))
          (should (<= (org-glance-job-started job) (org-glance-job-finished job)))
          (let* ((check (org-glance-cache:status-source-check graph (org-glance-cache--refresh-stamp graph)))
                 (receipt (org-glance-cache:status-problems graph)))
            (should (equal check (org-glance-job-finished job)))
            (should (eq 'checked (plist-get (org-glance-health:cache receipt check check) :state)))
            (should (eq 'expired
                        (plist-get (org-glance-health:cache
                                    receipt check (+ check org-glance-cache-refresh-interval)) :state)))
            (should-not (org-glance-cache:status-source-check graph '(other-generation))))))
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

(defun org-glance-test--missing-status-api (api)
  "Explain missing API and recover when it becomes available."
  (with-temp-directory parent
    (let ((dir (f-join parent "unopened")))
      (save-window-excursion
        (org-glance-test:with-open report
            (cl-letf (((symbol-function api) nil))
              (org-glance-status dir))
          (with-current-buffer report
            (should (table-view--goto-id "health:runtime"))
            (should (string-match-p "restart" (buffer-string)))
            (should-not (table-view--goto-id "cache"))
            (cl-letf (((symbol-function api) nil))
              (org-glance-status--tick)
              (org-glance-test--stale-status-action "C")
              (org-glance-test--stale-status-action "D")
              (org-glance-test:with-open share (org-glance-status-report dir)
                (with-current-buffer share
                  (should (string-match-p "restart" (buffer-string)))
                  (should-not (string-search dir (buffer-string)))))
              (switch-to-buffer report)
              (call-interactively (key-binding (kbd "RET")))
              (org-glance-test:with-open details (current-buffer)
                (should-not (eq details report))
                (should (string-search (symbol-name api) (buffer-string)))))
            (switch-to-buffer report)
            (call-interactively (key-binding (kbd "g")))
            (should (table-view--goto-id "cache"))
            (should-not (file-exists-p dir))))))))

(ert-deftest org-glance-test:status-missing-runtime ()
  "Keep status available across cache and health library upgrades."
  (mapc #'org-glance-test--missing-status-api
        '(org-glance-cache:status-problems org-glance-health:epoch-file
          org-glance-job:start-read-worker)))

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

(defun org-glance-test--status-observation (id)
  "Return the observation behind row ID of the current status table."
  (let ((row (cl-find id table-view--rows :test #'equal :key (lambda (r) (alist-get 'id r)))))
    (should row)
    (alist-get 'subject row)))

(ert-deftest org-glance-test:status-rebuild-request ()
  "Compare changed markers with the last committed receipt without publication."
  (org-glance-test:with-graph graph
    (let ((path (org-glance-graph--cache-epoch-path graph))
          (first "12345678-2222-4333-8444-555566667777")
          (second "12345678-2222-4333-8444-555566667778"))
      (org-glance-test:epoch-request path first)
      (org-glance-cache:refresh graph)
      (save-window-excursion
        (org-glance-test:with-open report (org-glance-status dir)
          (with-current-buffer report
            (cl-flet ((state ()
                        (org-glance-status--refill)
                        (plist-get (org-glance-test--status-observation "health:epoch") :state)))
              (should (eq 'applied (state)))
              (org-glance-test:epoch-request path second)
              (should (eq 'pending (state)))
              (should (eq 'attention (plist-get (org-glance-test--status-observation
                                                 "health:attention") :state)))
              (should (table-view--goto-id "health:epoch"))
              (call-interactively (key-binding (kbd "RET")))
              (org-glance-test:with-open details (current-buffer)
                (should (string-search first (buffer-string)))
                (should (string-search second (buffer-string))))
              (switch-to-buffer report)
              (org-glance-test:write path "{broken")
              (should (eq 'invalid (state)))
              (org-glance-test:write path (make-string (1+ org-glance-health--epoch-byte-limit) ?x))
              (should (eq 'unavailable (state)))
              (delete-file path)
              (should (eq 'marker-missing (state)))
              (should (equal (list (list first)) (org-glance-test:epoch-receipt graph))))))))))

(ert-deftest org-glance-test:status-source-unverified ()
  "Avoid a freshness claim or a scan after an unannounced source arrives."
  (org-glance-test:with-graph graph
    (org-glance-cache:rebuild graph)
    (org-glance-test:write (f-join dir ".org-glance" "data" "zz" "new" "data.org")
                           "* New\n:PROPERTIES:\n:ORG_GLANCE_ID: zznew\n:END:\n")
    (should-not (plist-get (org-glance-cache:status-problems graph) :families))
    (let ((deny (lambda (&rest _) (ert-fail "Status ran verification or changed graph state"))))
      (cl-letf (((symbol-function 'org-glance-cache:needs-reconciliation-p) deny)
                ((symbol-function 'org-glance-cache:refresh-async) deny)
                ((symbol-function 'org-glance-cache:apply-rebuild-request) deny)
                ((symbol-function 'org-glance-graph--map-family-directories) deny)
                ((symbol-function 'org-glance-config:refresh) deny)
                ((symbol-function 'org-glance-session:current-p) deny))
        (save-window-excursion
          (org-glance-test:with-open report (org-glance-status dir)
            (with-current-buffer report
              (call-interactively (key-binding (kbd "g")))
              (should (eq 'unverified (plist-get (org-glance-test--status-observation "cache") :state)))
              (should (string-match-p "unverified" (org-glance-test:table-cell "cache" "phase")))
              (should (eq org-glance-cache:version
                          (plist-get (org-glance-cache:status-problems graph) :schema))))))))))

(ert-deftest org-glance-test:status-configuration ()
  "Report edited JSON, retained settings and stale parsing receipts separately."
  (org-glance-test:with-graph graph
    (org-glance-test:publish-config graph "{\"format\":1}")
    (org-glance-cache:rebuild graph)
    (let ((accepted (org-glance-graph:-config graph)))
      (save-window-excursion
        (org-glance-test:with-open report (org-glance-status dir)
          (with-current-buffer report
            (cl-flet ((state ()
                        (org-glance-status--refill)
                        (plist-get (org-glance-test--status-observation "health:configuration") :state)))
              (should (eq 'accepted (state)))
              (org-glance-test:write (org-glance-config-file:path dir) "{broken")
              (should (eq 'changed (state)))
              (should-not (org-glance-graph:-config-error graph))
              (should (eq accepted (org-glance-graph:-config graph)))
              (org-glance-config:refresh graph)
              (should (org-glance-graph:-config-error graph))
              (should (eq 'fallback (state)))
              (org-glance-test:publish-config graph "{\"format\":1}")
              (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
                (sqlite-execute db "UPDATE configuration_dependency SET fingerprint='obsolete'"))
              (call-interactively (key-binding (kbd "g")))
              (should (eq 'stale (state)))
              (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
                (sqlite-execute db "DELETE FROM configuration_dependency"))
              (call-interactively (key-binding (kbd "g")))
              (should (eq 'unknown (state))))))))))

(ert-deftest org-glance-test:status-scheduler ()
  "Explain cancellation and failure through the retry boundary."
  (org-glance-test:with-graph graph
    (let ((now (float-time))
          (org-glance-cache--refresh-cancelled-at (make-hash-table :test #'eq))
          (org-glance-cache--refresh-failed-at (make-hash-table :test #'eq)))
      (pcase-dolist (`(,state . ,table) (list (cons 'cancelled org-glance-cache--refresh-cancelled-at)
                                             (cons 'failed org-glance-cache--refresh-failed-at)))
        (puthash graph now table)
        (let ((org-glance-cache--refresh-trigger 'configuration))
          (org-glance-cache:refresh-async graph t)
          (org-glance-test:check-decision
           graph :reason (if (eq state 'failed) 'failure-backoff 'cancellation-cooldown)
           :trigger 'configuration))
        (should (eq state (plist-get (org-glance-cache:status-scheduler graph now) :state)))
        (should (eq 'retry-due
                    (plist-get (org-glance-cache:status-scheduler
                                graph (+ now org-glance-cache-refresh-interval)) :state)))
        (should (equal now (gethash graph table)))
        (remhash graph table))
      (puthash graph (- now org-glance-cache-refresh-interval)
               org-glance-cache--refresh-cancelled-at)
      (puthash graph now org-glance-cache--refresh-failed-at)
      (let ((retry (org-glance-cache:status-scheduler graph now)))
        (should (eq 'failed (plist-get retry :state)))
        (should (= (+ now org-glance-cache-refresh-interval) (plist-get retry :not-before)))))))

(ert-deftest org-glance-test:status-interval ()
  "Keep a real suppression distinct from elapsed time on the report clock."
  (org-glance-test:with-graph graph
    (let* ((now (float-time))
           (due (+ now org-glance-cache-refresh-interval))
           (org-glance-cache--inventory-timer (run-with-timer 3600 nil #'ignore)))
      (unwind-protect
          (progn
            (puthash graph now org-glance-cache--refresh-requested-at)
            (org-glance-cache:refresh-async graph)
            (org-glance-test:check-decision graph :reason 'interval :trigger 'scheduled)
            (cl-flet ((state (at) (plist-get (org-glance-cache:status-scheduler graph at) :state)))
              (should (eq 'waiting (state now)))
              (should-not (eq 'overdue (state due)))
              (should (eq 'overdue (state (+ due org-glance-cache-notification-interval 1)))))
            (save-window-excursion
              (org-glance-test:with-open report (org-glance-status dir)
                (with-current-buffer report
                  (should (table-view--goto-id "health:scheduler"))
                  (call-interactively (key-binding (kbd "RET")))
                  (org-glance-test:with-open detail (current-buffer)
                    (should (string-match-p "routine interval" (buffer-string)))
                    (should (string-match-p "scheduled" (buffer-string)))))))
            (should (equal now (gethash graph org-glance-cache--refresh-requested-at))))
        (cancel-timer org-glance-cache--inventory-timer)))))

(ert-deftest org-glance-test:status-trends ()
  "Count completed reconciliations and attribute only confirmed failures."
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph)))
      (dotimes (_ 2)
        (let* ((job (org-glance-job:begin root 'reconcile 'configuration))
               (org-glance-job--reporter (lambda (record) (org-glance-job:record job record)))
               (work (org-glance-cache--counted
                      "Projection" '("good" "broken")
                      (lambda (id) (when (equal id "broken") (error "Private diagnostic")))
                      :family #'identity)))
          (funcall work "good")
          (should-error (funcall work "broken"))
          (org-glance-job:finish job 'failed)))
      (let ((job (org-glance-job:begin root 'reconcile 'scheduled)))
        (org-glance-job:record job '(:counters (:projected 99)))
        (org-glance-job:record job '(:phase "Projection" :family "sample" :attempt 2
                                     :counters (:projected 3)))
        (org-glance-job:finish job 'failed))
      (org-glance-job:finish (org-glance-job:begin root 'reconcile 'scheduled) 'no-work)
      (org-glance-job:finish (org-glance-job:begin root 'rebuild 'manual) 'complete)
      (dolist (job (org-glance-job:recent root))
        (setf (org-glance-job-started job) (- (org-glance-job-finished job) 2)))
      (let ((stats (org-glance-job:status-trends root)))
        (should (= 4 (plist-get stats :runs)))
        (should (= 1 (plist-get stats :no-work)))
        (should (= 3 (plist-get stats :failed)))
        (should (= 1 (plist-get stats :retried)))
        (should (= 8 (plist-get stats :elapsed)))
        (should (equal '((:projected . 3)) (plist-get stats :work)))
        (should (equal '(("broken" . 2)) (plist-get stats :families)))
        (should (= 2 (alist-get 'configuration (plist-get stats :triggers)))))
      (save-window-excursion
        (org-glance-test:with-open report (org-glance-status root)
          (with-current-buffer report
            (let* ((row (org-glance-test--status-observation "health:trends"))
                   (detail (string-join (plist-get row :detail) "\n")))
              (should (string-match-p "repeated" (plist-get row :context)))
              (should (string-match-p "configuration" detail))
              (should (string-search "broken" detail))
              (should-not (string-match-p "sample\\|Private diagnostic" detail)))
            (org-glance-job:finish (org-glance-job:begin root 'reconcile 'scheduled) 'no-work)
            (org-glance-status--refill)
            (should (= 5 (plist-get (org-glance-test--status-observation "health:trends")
                                    :runs)))))))))

(ert-deftest org-glance-test:status-workspace ()
  "Scope drafts and flagged views to one canonical graph without reading text."
  (org-glance-test:with-graph graph
    (org-glance-test:with-graph peer
      (dolist (owner (list graph peer))
        (org-glance-graph:add owner (org-glance-test:headline "private-id" "* Private title")))
      (let ((root (org-glance-graph:directory graph))
            (alias (copy-org-glance-graph graph)))
        (org-glance-test:with-material (other peer "private-id")
          (goto-char (point-max))
          (insert " peer edit")
          (should (zerop (plist-get (org-glance-material:status-workspace root) :dirty)))
          (org-glance-test:with-material (editor graph "private-id")
            (goto-char (point-max))
            (insert " private-text")
            (org-glance-test:with-open indirect (clone-indirect-buffer nil nil)
              (let ((undo buffer-undo-list) (text (buffer-string)))
                (should (= 1 (plist-get (org-glance-material:status-workspace root) :dirty)))
                (with-temp-buffer
                  (org-glance-view:register alias :stale-fn (lambda () (ert-fail "Unexpected probe")))
                  (org-glance-view:mark-graph-stale alias)
                  (should (= 1 (plist-get (org-glance-view:status-workspace root) :stale)))
                  (save-window-excursion
                    (org-glance-test:with-open report (org-glance-status root)
                      (with-current-buffer report
                        (let ((state (org-glance-test--status-observation "health:workspace")))
                          (should (eq 'attention (plist-get state :state)))
                          (should (= 1 (plist-get state :stale)))
                          (should (= 1 (plist-get state :dirty)))
                          (should-not (string-match-p "private" (prin1-to-string state))))
                        (should (table-view--goto-id "health:workspace"))
                        (call-interactively (key-binding (kbd "RET")))
                        (org-glance-test:with-open details (current-buffer)
                          (should (string-match-p "stale" (buffer-string)))
                          (should-not (string-match-p "private" (buffer-string)))))))
                  (should org-glance-view--stale))
                (should (eq undo buffer-undo-list))
                (should (equal text (buffer-string)))))))))))

(ert-deftest org-glance-test:status-transaction-lock ()
  "Observe settings and migration locks without acquiring or removing them."
  (org-glance-test:with-graph graph
    (let ((path (concat (org-glance-config-file:path dir) ".lock")))
      (save-window-excursion
        (org-glance-test:with-open report (org-glance-status dir)
          (with-current-buffer report
            (cl-flet ((state ()
                        (org-glance-status--refill)
                        (plist-get (org-glance-test--status-observation "health:transactions") :state)))
              (should (eq 'idle (state)))
              (org-glance-config-file:with-lock
               dir (lambda ()
                     (should (eq 'attention (state)))
                     (should (file-directory-p path))))
              (should (eq 'idle (state)))
              (should-not (file-exists-p path))
              (let ((lock (expand-file-name "SCHEMA.lock" (org-glance-graph:meta-path graph))))
                (make-directory lock t)
                (should (eq 'attention (state)))
                (should (file-directory-p lock))
                (delete-directory lock)
                (should (eq 'idle (state)))))))))))

(ert-deftest org-glance-test:status-delivery ()
  "Use the last external poll, respecting graph and transport boundaries."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-test:with-graph graph
      (let* ((file (org-glance-graph:external-path graph))
             (cursor (org-glance-graph--external-cursor-path file))
             (deny (lambda (&rest _) (ert-fail "Status ran a synchronization poll"))))
        (let ((org-glance-cache--batch-refresh graph))
          (should (eq 'unobserved (plist-get (org-glance-cache:status-delivery graph) :state)))
          (let ((org-glance-cache--schema-repairs (list graph)))
            (org-glance-cache--inventory-tick)
            (org-glance-test:check-decision graph :reason 'schema-active :trigger 'scheduled))
          (org-glance-cache--inventory-tick)
          (should (eq 'idle (plist-get (org-glance-cache:status-delivery graph) :state)))
          (org-glance-test:write file "{\"id\":\"private-id\"}\n")
          (org-glance-cache--inventory-tick)
          (org-glance-test:check-decision graph :reason 'batch-active :trigger 'external))
        (let ((seen (org-glance-cache:status-delivery graph)))
          (should (eq 'external (plist-get seen :mode)))
          (should (eq 'pending (plist-get seen :state)))
          (should (numberp (plist-get seen :observed-at)))
          (cl-letf (((symbol-function 'org-glance-graph--external-survey) deny)
                    ((symbol-function 'org-glance-change-log:segments) deny)
                    ((symbol-function 'org-glance-graph:refresh-external) deny))
            (save-window-excursion
              (org-glance-test:with-open report (org-glance-status dir)
                (with-current-buffer report
                  (call-interactively (key-binding (kbd "g")))
                  (let ((row (org-glance-test--status-observation "health:synchronization")))
                    (should (eq 'pending (plist-get row :state)))
                    (should-not (string-search "private-id" (prin1-to-string row)))))))
            (let* ((org-glance-change-log-pilot-directory dir)
                   (pilot (org-glance-cache:status-delivery graph)))
              (should (eq 'change-log (plist-get pilot :mode)))
              (should (eq 'unobserved (plist-get pilot :state))))
            (should (equal seen (org-glance-cache:status-delivery graph)))
            (should-not (file-exists-p cursor))))))))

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
              (dolist (id '("health:configuration" "health:scheduler"
                            "health:synchronization" "health:transactions"))
                (should (eq 'unobserved (plist-get (org-glance-test--status-observation id) :state))))
              (should (eq 'missing (plist-get (org-glance-cache:status-problems graph) :state)))
              (should-not (file-exists-p dir))
              (make-directory (file-name-directory path) t)
              (org-glance-test:with-sqlite (db path)
                (sqlite-execute db (format "PRAGMA user_version=%d" (1+ org-glance-cache:version))))
              (org-glance-test:epoch-request (org-glance-graph--cache-epoch-path graph)
                                             "12345678-2222-4333-8444-555566667777")
              (let ((before (f-read-bytes path)))
                (call-interactively (key-binding (kbd "g")))
                (should (eq 'unsupported (plist-get (org-glance-cache:status-problems graph) :state)))
                (should (eq 'unknown (plist-get (org-glance-test--status-observation "health:epoch") :state)))
                (should (equal before (f-read-bytes path))))
              (should-not (org-glance-session:id root))
              (should-not (gethash root org-glance-graph:list)))))))))

(defun org-glance-test--status-tree (root)
  "Record ROOT's directory entries, modification times and file contents."
  (mapcar (lambda (path)
            (list path (file-attribute-modification-time (file-attributes path))
                  (when (file-regular-p path) (secure-hash 'sha256 (f-read-bytes path)))))
          (directory-files-recursively root "." t)))

(cl-defun org-glance-test--await-check (root &key (kind 'check) (outcome 'complete))
  "Wait for ROOT's KIND of read-only check, verify OUTCOME and return its job."
  (let* ((job (org-glance-job:active root))
         (worker (org-glance-job-process job))
         (ticket (process-get worker 'ticket)))
    (should (eq kind (org-glance-job-kind job)))
    (should (processp worker))
    (cl-letf (((symbol-function 'org-glance-cache--inventory-tick) #'ignore))
      (with-timeout (30 (ert-fail "Read-only check timed out"))
        (while (process-live-p worker) (accept-process-output worker 0.05))))
    (should-not (file-exists-p ticket))
    (should (eq job (car (org-glance-job:recent root))))
    (should (eq outcome (org-glance-job-outcome job)))
    (org-glance-status--refill)
    job))

(ert-deftest org-glance-test:status-check ()
  "Compare source and cache without acquiring writer admission or repairing."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "one" "* Existing"))
    (org-glance-cache:rebuild graph)
    (org-glance-cache:close-readers graph)
    (let* ((root (org-glance-graph:directory graph))
           (guard (org-glance-session:try-lock (org-glance-cache--refresh-admission-path graph)))
           (before (org-glance-test--status-tree root)))
      (unwind-protect
          (save-window-excursion
            (should guard)
            (org-glance-test:with-open dashboard (org-glance-status root)
              (with-current-buffer dashboard
                (cl-flet ((state (&optional id)
                            (plist-get (org-glance-test--status-observation
                                        (or id "health:verification")) :state))
                          (prior (age)
                            (let ((job (org-glance-job:begin root 'reconcile 'scheduled)))
                              (org-glance-job:finish job 'no-work)
                              (setf (org-glance-job-finished job) (- (float-time) age)
                                    (org-glance-job-started job) (org-glance-job-finished job))
                              (puthash graph (org-glance-cache--refresh-stamp graph)
                                       org-glance-cache--refresh-observations))))
                  (should (eq 'unobserved (state)))
                  (prior (1+ org-glance-cache-refresh-interval))
                  (call-interactively (key-binding (kbd "C")))
                  (should (eq 'running (state)))
                  (should (eq (org-glance-job-process (org-glance-job:active root))
                              (org-glance-status-check root)))
                  (org-glance-test--await-check root)
                  (should (eq 'current (state)))
                  (should (eq 'checked (state "cache")))
                  (should (equal before (org-glance-test--status-tree root)))
                  (org-glance-test:write (f-join dir ".org-glance" "data" "zz" "new" "data.org")
                                         "* New\n:PROPERTIES:\n:ORG_GLANCE_ID: zznew\n:END:\n")
                  (call-interactively (key-binding (kbd "D")))
                  (org-glance-test--await-check root :kind 'doctor)
                  (should (eq 'stale (state)))
                  (should-not (eq 'checked (state "cache")))
                  (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
                    (sqlite-execute db "UPDATE headline_family SET verified=0 WHERE logical_id='one'"))
                  (org-glance-test:epoch-request (org-glance-graph--cache-epoch-path graph)
                                                 "12345678-2222-4333-8444-555566667777")
                  (setq before (org-glance-test--status-tree root))
                  (org-glance-status--refill)
                  (dolist (id '("health:verification" "health:doctor" "health:statistics"))
                    (should (eq 'changed (state id))))
                  (should-not (eq 'checked (state "cache")))
                  (prior 1)
                  (should (table-view--goto-id "health:verification"))
                  (cl-letf (((symbol-function 'org-glance-cache:retry)
                             (lambda (_) (ert-fail "Retried the check through a writer"))))
                    (call-interactively (key-binding (kbd "r"))))
                  (let* ((job (org-glance-test--await-check root))
                         (result (org-glance-job-check job)))
                    (should (eq 'stale (state)))
                    (should-not (eq 'checked (state "cache")))
                    (should (eq 'available (plist-get result :cache)))
                    (should (eq 'stale (plist-get result :projection)))
                    (should (eq 'pending (plist-get result :epoch)))
                    (should (eq 'stale (plist-get result :inventory))))
                  (should (equal before (org-glance-test--status-tree root)))
                  (should-not (gethash graph org-glance-cache--refresh-processes))))))
        (when guard (sqlite-close guard))))))

(ert-deftest org-glance-test:status-reader-scheduler ()
  "Preserve cooldown and active maintenance when diagnostics overlap."
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph))
          (org-glance-job--active (make-hash-table :test #'equal))
          (org-glance-cache--refresh-cancelled-at (make-hash-table :test #'eq)))
      (puthash graph (float-time) org-glance-cache--refresh-cancelled-at)
      (let ((previous (org-glance-cache:status-scheduler graph)))
        (should (eq 'cancelled (plist-get previous :state)))
        (org-glance-job:begin root 'doctor 'manual)
        (should (equal previous (org-glance-cache:status-scheduler graph))))
      (org-glance-job:begin root 'reconcile 'external)
      (org-glance-job:begin root 'check 'manual)
      (let ((now (org-glance-cache:status-scheduler graph)))
        (should (eq 'reconcile (plist-get now :active)))
        (should (eq 'external (plist-get now :active-trigger)))))))

(ert-deftest org-glance-test:status-ticket-cleanup ()
  "Retire all terminal workers even when a ticket cannot be deleted."
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph))
          (org-glance-job--active (make-hash-table :test #'equal))
          (org-glance--reindex-processes (make-hash-table :test #'equal))
          (org-glance-cache--refresh-processes (make-hash-table :test #'eq))
          (org-glance-job--recent (make-hash-table :test #'equal)))
      (dolist (kind '(reconcile reindex doctor))
        (let ((process (make-pipe-process :name "maintenance" :noquery t))
              sentinel)
          (delete-process process)
          (cl-letf (((symbol-function 'make-temp-file) (lambda (&rest _) root))
                    ((symbol-function 'make-process)
                     (lambda (&rest args) (setq sentinel (plist-get args :sentinel)) process))
                    ((symbol-function 'org-glance-cache--refresh-admission-available-p) #'always)
                    ((symbol-function 'org-glance-cache--session-active-p) #'always))
            (pcase kind
              ('reconcile (org-glance-cache:refresh-async graph t))
              ('doctor (org-glance-doctor root))
              ('reindex
               (puthash root process org-glance--reindex-processes)
               (process-put process 'ticket root)
               (org-glance-job:begin root kind 'manual process)
               (setq sentinel (apply-partially #'org-glance--reindex-finished root graph)))))
          (should sentinel)
          (let ((job (process-get process 'org-glance-job)))
            (should job)
            (cl-letf (((symbol-function 'process-status) (lambda (_) 'signal)))
              (funcall sentinel process "failed"))
            (when-let* ((log (org-glance-job-log job)) ((buffer-live-p log))) (kill-buffer log))
            (should (eq 'failed (org-glance-job-outcome job))))))
      (should-not (org-glance-job:active root))
      (should-not (gethash graph org-glance-cache--refresh-processes))
      (should-not (gethash root org-glance--reindex-processes)))))

(ert-deftest org-glance-test:status-check-outcomes ()
  "Cancel a check and fail another without disturbing the scheduler."
  (org-glance-test:with-graph graph
    (org-glance-cache:close-readers graph)
    (let* ((root (org-glance-graph:directory graph))
           (before (org-glance-test--status-tree root))
           (command (symbol-function 'org-glance--batch-worker-command)))
      (save-window-excursion
        (org-glance-test:with-open dashboard (org-glance-status root)
          (with-current-buffer dashboard
            (pcase-dolist (`(,kind ,key ,row ,exit)
                           '((check "C" "health:verification" cancel)
                             (check "C" "health:verification" 1)
                             (check "C" "health:verification" 0)
                             (doctor "D" "health:doctor" cancel)))
              (cl-letf (((symbol-function 'org-glance--batch-worker-command)
                         (lambda (entry args)
                           (let* ((argv (funcall command entry args))
                                  (form (if (eq exit 'cancel)
                                            `(with-timeout (30 (kill-emacs 1))
                                               (while (file-exists-p ,(cadr args)) (sleep-for 0.05)))
                                          `(kill-emacs ,exit))))
                             (append (butlast argv 2) (list "--eval" (prin1-to-string form))
                                     (last argv 2))))))
                (call-interactively (key-binding (kbd key))))
              (when (eq exit 'cancel)
                (let ((id (org-glance-job-id (org-glance-job:active root))))
                  (should (table-view--goto-id (format "job:%d" id))))
                (call-interactively (key-binding (kbd "c"))))
              (let ((outcome (if (eq exit 'cancel) 'cancelled 'failed)))
                (org-glance-test--await-check root :kind kind :outcome outcome)
                (should (eq outcome (plist-get (org-glance-test--status-observation row) :state)))))
            (should-not (gethash graph org-glance-cache--refresh-cancelled-at))
            (should-not (gethash graph org-glance-cache--refresh-failed-at))
            (should (equal before (org-glance-test--status-tree root)))))))))

(ert-deftest org-glance-test:status-graphs ()
  "List registered graphs from memory and open the selected dashboard."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-test:with-graph graph
      (org-glance-test:with-graph other
        (let ((first (org-glance-graph:directory graph))
              (second (org-glance-graph:directory other))
              (deny (lambda (&rest _) (ert-fail "Graph listing read the database or opened a graph"))))
          (save-window-excursion
            (org-glance-test:with-open dashboard (org-glance-status first)
              (cl-letf (((symbol-function 'org-glance-cache:status-problems) deny)
                        ((symbol-function 'org-glance-graph) deny))
                (call-interactively (key-binding (kbd "G"))))
              (org-glance-test:with-open listing (current-buffer)
                (should-not (eq dashboard listing))
                (should (= 2 (length table-view--rows)))
                (should (string-match-p "attention" (org-glance-test:table-cell first "summary")))
                (should (string-match-p "unobserved" (org-glance-test:table-cell second "summary")))
                (should (table-view--goto-id second))
                (call-interactively (key-binding (kbd "RET")))
                (org-glance-test:with-open target (current-buffer)
                  (should-not (eq dashboard target))
                  (should (equal second org-glance-status--root)))))))))))

(ert-deftest org-glance-test:status-attention ()
  "Separate unresolved and failed observations from missing evidence."
  (let* ((receipt '(:state available :families (("private" "title" "Damaged snapshot"))))
         (issues (org-glance-health:cache receipt 10 10))
         (failed (org-glance-health:verification '(:state failed) 10))
         (unknown (org-glance-health:verification nil nil))
         (summary (org-glance-health:attention (list issues failed unknown))))
    (should (eq 'attention (plist-get summary :state)))
    (should (= 2 (plist-get summary :attention)))
    (should (= 1 (plist-get summary :unknown)))
    (should (eq 'unknown (plist-get (org-glance-health:attention (list unknown)) :state)))
    (should-not (string-match-p "private" (prin1-to-string summary)))))

(ert-deftest org-glance-test:status-attention-scheduler ()
  "Flag missing timers for registered graphs expecting automatic refresh."
  (let ((org-glance-graph:list (make-hash-table :test #'equal)))
    (org-glance-test:with-graph graph
      (let ((org-glance-cache--inventory-timer nil)
            (org-glance-cache--change-log-timer nil))
        (cl-flet ((attention ()
                    (plist-get (org-glance-health:attention
                                (list (org-glance-health:scheduler
                                       (org-glance-cache:status-scheduler graph))))
                               :attention)))
          (should (zerop (attention)))
          (let ((noninteractive nil))
            (should (zerop (attention)))
            (let ((org-glance-cache--refresh-synchronously nil))
              (should (= (attention) 1))
              (remhash (org-glance-graph:directory graph) org-glance-graph:list)
              (should (zerop (attention))))))))))

(ert-deftest org-glance-test:status-elapsed ()
  "Keep a short job's elapsed time consistent in both presentations."
  (with-temp-directory root
    (let ((job (org-glance-job:begin root 'check 'manual)))
      (org-glance-job:finish job 'complete)
      (setf (org-glance-job-started job) 100 (org-glance-job-finished job) 100.85)
      (let* ((row (org-glance-status--job-row job))
             (elapsed (alist-get 'timing (alist-get 'cells row)))
             (lines (org-glance-report:lines :jobs (list job)))
             (line (cl-find-if (lambda (item) (string-match-p "complete" item)) lines)))
        (should (string-search (string-replace " " "" elapsed)
                               (string-replace " " "" line)))))))

(ert-deftest org-glance-test:status-doctor ()
  "Verify private and portable payloads and show committed graph counts."
  (org-glance-test:with-graph graph
    (org-glance-test:publish-config graph "{\"format\":1}")
    (org-glance-graph:add graph
      (org-glance-test:headline "private" "* Canary :blue:" "[[glance:local?kind=blocks][Local]]")
      (org-glance-test:headline "arch" "* Archived :ARCHIVE:")
      (org-glance-test:headline "local" "* Local :notification:"))
    (org-glance-cache:rebuild graph)
    (org-glance-cache:close-readers graph)
    (let* ((root (org-glance-graph:directory graph))
           (before (org-glance-test--status-tree root)))
      (save-window-excursion
        (org-glance-test:with-open dashboard (org-glance-status root)
          (with-current-buffer dashboard
            (should (commandp 'org-glance-doctor))
            (call-interactively (key-binding (kbd "D")))
            (should (eq (org-glance-job-process (org-glance-job:active root))
                        (org-glance-doctor root)))
            (let* ((job (org-glance-test--await-check root :kind 'doctor))
                   (result (org-glance-job-check job))
                   (stats (plist-get result :statistics)))
              (should (eq 'current (plist-get result :state)))
              (should (eq 'supported (plist-get result :schema)))
              (should (eq 'ok (plist-get result :integrity)))
              (should (eq 'ok (plist-get result :foreign-keys)))
              (should (equal '(2 1 3 1 2)
                             (mapcar (lambda (key) (plist-get stats key))
                                     '(:live :archived :events :relations :tags))))
              (should (> (plist-get stats :source-bytes) 0))
              (should (> (plist-get stats :cache-bytes) 0)))
            (should (eq 'checked (plist-get (org-glance-test--status-observation "cache") :state)))
            (should (eq 'current (plist-get (org-glance-test--status-observation "health:verification")
                                            :state)))
            (should (equal before (org-glance-test--status-tree root)))
            (should (file-in-directory-p (org-glance-graph:headline-data-path graph "local")
                                         (org-glance-graph:local-data-path graph)))
            (dolist (id '("private" "local"))
              (let* ((family (org-glance-graph:headline-data-path graph id))
                     (event (car (org-glance-version:current family id)))
                     (path (f-join (org-glance-version:directory event) "data.org"))
                     (bytes (f-read-bytes path)))
                (f-write-bytes (concat (substring bytes 0 -1) "~") path)))
            (should (eq 'current (plist-get (org-glance-check:observe graph) :state)))
            (setq before (org-glance-test--status-tree root))
            (should (table-view--goto-id "health:statistics"))
            (cl-letf (((symbol-function 'org-glance-cache:retry)
                       (lambda (_) (ert-fail "Doctor retry reached a writer"))))
              (call-interactively (key-binding (kbd "r"))))
            (let* ((job (org-glance-test--await-check root :kind 'doctor))
                   (findings (plist-get (org-glance-job-check job) :findings))
                   (row (org-glance-test--status-observation "health:doctor")))
              (should (= 2 (plist-get findings :payloads)))
              (should (eq 'stale (plist-get row :state)))
              (should (plist-get row :action)))
            (should (eq 'current (plist-get (org-glance-test--status-observation "health:verification")
                                            :state)))
            (org-glance-test:with-open share (org-glance-status-report root)
              (with-current-buffer share
                (should (string-match-p "payloads  2" (buffer-string)))
                (should-not (string-match-p "canary\\|run the read-only status check" (buffer-string)))))
            (should (equal before (org-glance-test--status-tree root)))))))))

(ert-deftest org-glance-test:status-doctor-database ()
  "Expose integrity, foreign key and storage faults without migration."
  (org-glance-test:with-graph graph
    (org-glance-cache:rebuild graph)
    (org-glance-cache:close-readers graph)
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "PRAGMA foreign_keys=OFF")
      (sqlite-execute db "INSERT INTO edge VALUES ('absent','other','blocks','row')")
      (sqlite-execute db "PRAGMA ignore_check_constraints=ON")
      (sqlite-execute db "INSERT INTO configuration_dependency VALUES (2,1,'bad')"))
    (let ((before (org-glance-test--status-tree dir))
          (result (org-glance-doctor:observe graph)))
      (should (eq 'failed (plist-get result :integrity)))
      (should (eq 'failed (plist-get result :foreign-keys)))
      (should-not (eq 'current (plist-get result :state)))
      (should (equal before (org-glance-test--status-tree dir))))
    (let ((path (f-join (org-glance-graph:meta-path graph) "SCHEMA")))
      (org-glance-test:write path "{\"version\":999}")
      (let ((before (org-glance-test--status-tree dir))
            (result (org-glance-doctor:observe graph)))
        (should (eq 'unsupported (plist-get result :schema)))
        (should-not (eq 'current (plist-get result :state)))
        (should (equal before (org-glance-test--status-tree dir)))))))

(ert-deftest org-glance-test:status-doctor-lineage ()
  "Distinguish a missing parent from an unreadable event envelope."
  (org-glance-test:with-graph graph
    (let* ((dir (org-glance-test--seed-history graph 2))
           (head (car (org-glance-version:current dir "a")))
           (parent (org-glance-version:path dir (car (org-glance-version:parents head)))))
      (org-glance-cache:rebuild graph)
      (org-glance-cache:close-readers graph)
      (delete-directory parent t)
      (let ((findings (plist-get (org-glance-doctor:observe graph) :findings)))
        (should (> (plist-get findings :parents) 0)))
      (org-glance-test:write (f-join (org-glance-version:directory head) "meta.json") "{bad")
      (let ((findings (plist-get (org-glance-doctor:observe graph) :findings)))
        (should (> (plist-get findings :envelopes) 0))))))

(ert-deftest org-glance-test:status-redaction-allowlist ()
  "Allow known versions and counts while withholding all untrusted strings."
  (let* ((path (propertize "/canary/org-glance-1.73.3/view.el" 'help-echo "Canary property"))
         (runtime (list :key 'runtime :state 'mixed :loaded (list (cons 'view path))
                        :available "/canary/org-glance-1.75.0/client.el"
                        :action "Canary action" :detail '("Canary path")))
         (lines (org-glance-report:lines
                 :observations
                 (list runtime '(:key canary-component :state ready)
                       '(:key workspace :state canary-state :dirty 7 :pending "Canary count")
                       '(:key scheduler :state waiting :decision (:reason interval :trigger canary-trigger))
                       '(:key synchronization :mode canary-mode :pending-bytes -1234))
                 :cache '(:state available :schema "Canary schema"
                          :families (("canary-id" "Canary title" "Canary error")))))
         (text (string-join lines "\n")))
    (dolist (field '("1.73.3" "1.75.0" "Material drafts  7" "interval" "Restart"))
      (should (string-search field text)))
    (should-not (string-match-p "canary\\|-1234" (prin1-to-string text))))
  (let* ((lines (org-glance-report:lines
                 :observations '((:key runtime :state ready) (:key verification :state stale))))
         (actions (cadr (split-string (string-join lines "\n") "Next actions"))))
    (should (string-match-p "reconcil" actions))
    (should-not (string-match-p "run the read-only status check" actions))))

(ert-deftest org-glance-test:status-redacted-report ()
  "Export known facts without copying private data or unknown job fields."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "canary-id" "* Canary title" "Canary text"))
    (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
      (sqlite-execute db "UPDATE headline_family SET verified=0 WHERE logical_id='canary-id'"))
    (let ((root (org-glance-graph:directory graph))
          (kill-ring '("Canary clipboard"))
          (deny (lambda (&rest _) (ert-fail "Redaction started maintenance or used the clipboard"))))
      (with-temp-buffer
        (insert "Canary log")
        (let ((job (org-glance-job:begin root 'reconcile 'configuration nil (current-buffer))))
          (org-glance-job:record job '(:phase "Canary phase" :failed-family "canary-id"
                                       :event "canary-event" :item "canary-source"
                                       :counters (:projected 37 :canary-field 999777)))
          (org-glance-job:finish job 'failed))
        (org-glance-job:finish (org-glance-job:begin root 'canary-kind 'canary-trigger)
                               'canary-outcome)
        (org-glance-test:write (org-glance-config-file:path root) "Canary malformed settings")
        (save-window-excursion
          (org-glance-test:with-open dashboard (org-glance-status root)
            (with-current-buffer dashboard
              (should (string-match-p "canary" (buffer-string)))
              (cl-letf (((symbol-function 'org-glance-cache:refresh-async) deny)
                        ((symbol-function 'org-glance-status-check) deny)
                        ((symbol-function 'kill-new) deny))
                (call-interactively (key-binding (kbd "R")))
                (org-glance-test:with-open share (current-buffer)
                  (should-not (eq share dashboard))
                  (should buffer-read-only)
                  (should-not buffer-file-name)
                  (let ((text (buffer-string)))
                    (should (string-match-p (rx line-start (+ "*") " ") text))
                    (dolist (field '("Org Glance status report" "Emacs version" "Cache schema"
                                     "Recent outcomes" "failed" "Next actions"
                                     "Unresolved families shown  1"))
                      (should (string-match-p field text)))
                    (should-not (string-search root text))
                    (should-not (string-match-p "canary\\|999777" (prin1-to-string text))))
                  (should (equal kill-ring '("Canary clipboard"))))))))))))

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

(ert-deftest org-glance-test:status-recovers-availability ()
  "Retry temporary diagnostic failure even when the generation is unchanged."
  (org-glance-test:with-graph graph
    (save-window-excursion
      (org-glance-test:with-open report
          (cl-letf (((symbol-function 'sqlite-available-p) #'ignore))
            (org-glance-status dir))
        (with-current-buffer report
          (should (eq 'unavailable (plist-get org-glance-status--diagnostics :state)))
          (org-glance-status--refill)
          (should (eq 'available (plist-get org-glance-status--diagnostics :state))))))))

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
         (should-not (plist-get report :families)))
       (save-window-excursion
         (org-glance-test:with-open report (org-glance-status dir)
           (with-current-buffer report
             (should (eq 'active (plist-get (org-glance-test--status-observation
                                             "health:transactions") :state)))
             (should-not (table-view--goto-id "family:private"))))))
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
      (let ((stats (org-glance-job:status-trends root)))
        (should (= (1- org-glance-job--recent-limit) (plist-get stats :runs)
                   (plist-get stats :routine-no-work))))
      (save-window-excursion
        (org-glance-test:with-open report (org-glance-status root)
          (with-current-buffer report
            (should (string-search "Rebuild" (buffer-string)))
            (should (string-search "100" (buffer-string)))
            (let ((row (org-glance-test--status-observation "health:trends")))
              (should (eq 'quiet (plist-get row :state)))
              (should-not (plist-get row :context)))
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
