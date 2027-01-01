;;; org-glance-job.el --- Local maintenance progress -*- lexical-binding: t; -*-

;;; Commentary:
;; Track maintenance independently of the worker and its presentation.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'rx)
(require 'subr-x)

(declare-function org-glance--batch-worker-command "org-glance-core" (entry-point args))

(defconst org-glance-job--cancelled-exit 130
  "Exit status for cooperatively cancelled workers.")

(defconst org-glance-job--recent-limit 12
  "Maximum completed maintenance runs retained per graph.")

(defconst org-glance-job--phase-limit 32
  "Maximum completed phases retained per maintenance run.")

(defconst org-glance-job--heartbeat-seconds 1
  "Minimum seconds between worker heartbeat records.")

(defconst org-glance-job--record-prefix "\036org-glance-job ")

(defconst org-glance-job:doctor-findings
  '((:families . "Ambiguous or unreadable families")
    (:envelopes . "Invalid or changed envelopes")
    (:parents . "Invalid event ancestry")
    (:payloads . "Invalid or missing payloads")
    (:unindexed . "Events absent from the committed cache")
    (:missing . "Committed events absent from source"))
  "Closed counters for source findings reported by Doctor.")

(defconst org-glance-job:doctor-statistics
  '((:live . "Live headlines") (:archived . "Archived headlines")
    (:events . "Committed immutable events") (:relations . "Resolved relations")
    (:tags . "Distinct collection tags") (:cache-bytes . "Cache and WAL bytes")
    (:source-bytes . "Inspected source and envelope bytes"))
  "Closed counters for committed graph statistics reported by Doctor.")

(cl-defstruct org-glance-job
  id root kind trigger process log pid started updated phase phases counters attempt
  cancel-requested finished outcome failed-family check)

(defvar org-glance-job--next-id 0)
(defvar org-glance-job--active (make-hash-table :test #'equal))
(defvar org-glance-job--recent (make-hash-table :test #'equal))
(defvar org-glance-job--reporter nil
  "Function accepting a structured progress record, or nil outside a run.")

(defvar org-glance-job--heartbeat-at nil
  "Time of the current worker's last heartbeat.")

(defvar org-glance-job--checkpoint-function nil
  "Function checking whether the current operation may continue.")

(defvar org-glance-job--sample-at nil
  "Time of the current operation's last sampled progress.")

(defvar org-glance-job--log-buffer nil
  "Diagnostic buffer for the current foreground job.")

(defun org-glance-job:active-runs (root)
  "Return running jobs for canonical graph ROOT, newest first."
  (gethash root org-glance-job--active))

(defun org-glance-job:active (root)
  "Return the newest running job for canonical graph ROOT."
  (car (org-glance-job:active-runs root)))

(defun org-glance-job:latest (&optional root)
  "Return ROOT's active job or the latest active job across local graphs."
  (or (org-glance-job:active root)
      (let (latest)
        (maphash (lambda (_root jobs)
                   (let ((job (car jobs)))
                     (when (or (not latest)
                               (> (org-glance-job-started job) (org-glance-job-started latest)))
                       (setq latest job))))
                 org-glance-job--active)
        latest)))

(defun org-glance-job:recent (root)
  "Return completed jobs for canonical graph ROOT, newest first."
  (gethash root org-glance-job--recent))

(defun org-glance-job:find-run (root kind &optional active-only)
  "Return ROOT's newest active or completed job of KIND.
When ACTIVE-ONLY is non-nil, look only at active runs."
  (or (cl-find kind (org-glance-job:active-runs root) :key #'org-glance-job-kind)
      (unless active-only
        (cl-find kind (org-glance-job:recent root) :key #'org-glance-job-kind))))

(defun org-glance-job:latest-result (root)
  "Return ROOT's newest meaningful result, falling back to a quiet check."
  (let ((recent (org-glance-job:recent root)))
    (or (cl-find-if (lambda (job) (not (eq (org-glance-job-outcome job) 'no-work))) recent)
        (car recent))))

(defun org-glance-job:status-trends (root)
  "Summarize ROOT's retained completed reconciliation runs."
  (let ((runs 0) (retried 0) (quiet 0) (elapsed 0)
        outcomes triggers work-triggers families work)
    (dolist (job (org-glance-job:recent root))
      (when (eq (org-glance-job-kind job) 'reconcile)
        (let ((result (org-glance-job-outcome job))
              (trigger (org-glance-job-trigger job))
              (family (org-glance-job-failed-family job))
              (counters (org-glance-job-counters job)))
          (cl-incf runs)
          (cl-incf elapsed (max 0 (- (org-glance-job-finished job)
                                     (org-glance-job-started job))))
          (cl-incf (alist-get result outcomes 0))
          (cl-incf (alist-get trigger triggers 0))
          (when (and (memq result '(complete failed))
                     (not (memq trigger '(nil scheduled requested))))
            (cl-incf (alist-get trigger work-triggers 0)))
          (when (> (org-glance-job-attempt job) 1) (cl-incf retried))
          (when (and (eq trigger 'scheduled) (eq result 'no-work)) (cl-incf quiet))
          (when (and family (eq result 'failed))
            (cl-incf (alist-get family families 0 nil #'equal)))
          (dolist (key '(:inventoried :verified :projected :unresolved :notices :publications))
            (when-let* ((value (plist-get counters key))
                        ((numberp value)))
              (cl-incf (alist-get key work 0) value))))))
    (list :runs runs :elapsed elapsed :retried retried :routine-no-work quiet
          :no-work (alist-get 'no-work outcomes 0) :failed (alist-get 'failed outcomes 0)
          :outcomes outcomes :triggers triggers :work-triggers work-triggers :families families :work work)))

(defun org-glance-job--detach-log ()
  "Detach the maintenance process when its diagnostics buffer closes."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (set-process-buffer process nil)))

(defun org-glance-job:begin (root kind trigger &optional process log)
  "Start KIND of maintenance for ROOT from TRIGGER.
Record PROCESS and its LOG buffer when supplied.  Return the new job."
  (let* ((now (float-time))
         (job (make-org-glance-job :id (cl-incf org-glance-job--next-id)
                                  :root root :kind kind :trigger trigger
                                  :process process :log log
                                  :pid (if process (process-id process) (emacs-pid))
                                  :started now :updated now :attempt 1)))
    (when process (process-put process 'org-glance-job job))
    (when (buffer-live-p log)
      (with-current-buffer log
        (add-hook 'kill-buffer-hook #'org-glance-job--detach-log nil t)))
    (push job (gethash root org-glance-job--active))
    job))

(defun org-glance-job--close-phase (job at)
  "Close JOB's running phase at AT and retain it in phase history."
  (when-let* ((phase (org-glance-job-phase job)))
    (setf (plist-get phase :finished) at
          (org-glance-job-phase job) nil
          (org-glance-job-phases job)
          (cl-subseq (cons phase (org-glance-job-phases job))
                     0 (min org-glance-job--phase-limit
                            (1+ (length (org-glance-job-phases job))))))))

(defun org-glance-job:finish (job outcome)
  "Retire JOB with OUTCOME and retain it in its graph's recent history."
  (when (and job (null (org-glance-job-finished job)))
    (let* ((root (org-glance-job-root job))
           (now (float-time))
           (active (delq job (gethash root org-glance-job--active)))
           (recent (cons job (gethash root org-glance-job--recent))))
      (org-glance-job--close-phase job now)
      (setf (org-glance-job-outcome job) outcome
            (org-glance-job-finished job) now
            (org-glance-job-process job) nil)
      (if active (puthash root active org-glance-job--active)
        (remhash root org-glance-job--active))
      (when-let* ((expired (nth org-glance-job--recent-limit recent)))
        (when (and (not (eq (org-glance-job-outcome expired) 'no-work))
                   (cl-every (lambda (run) (or (eq run expired)
                                             (eq (org-glance-job-outcome run) 'no-work)))
                             recent))
          (setq expired (nth (1- org-glance-job--recent-limit) recent)))
        (when-let* ((log (org-glance-job-log expired))
                    ((buffer-live-p log))
                    ((not (get-buffer-window log t))))
          (kill-buffer log))
        (setq recent (delq expired recent)))
      (puthash root recent org-glance-job--recent))))

(defun org-glance-job:record (job record)
  "Apply structured progress RECORD to the active JOB."
  (when (and job (null (org-glance-job-finished job)))
    (let ((at (or (plist-get record :at) (float-time)))
          (attempt (or (plist-get record :attempt) (org-glance-job-attempt job)))
          (name (plist-get record :phase))
          (phase (org-glance-job-phase job)))
      (when (/= attempt (org-glance-job-attempt job))
        (org-glance-job--close-phase job at)
        (setf phase nil (org-glance-job-counters job) nil (org-glance-job-failed-family job) nil
              (org-glance-job-attempt job) attempt))
      (when name
        (unless (and (equal name (plist-get phase :name))
                     (or (not (equal (plist-get record :unit) "events"))
                         (equal (plist-get record :family) (plist-get phase :family)))
                     (>= (or (plist-get record :completed) 0)
                         (or (plist-get phase :completed) 0)))
          (org-glance-job--close-phase job at)
          (setq phase (list :name name :attempt attempt
                            :started at :first-count (plist-get record :completed)
                            :finished nil)))
        (setf (plist-get phase :completed) (plist-get record :completed)
              (plist-get phase :total) (plist-get record :total)
              (plist-get phase :unit) (plist-get record :unit)
              (plist-get phase :family) (plist-get record :family)
              (plist-get phase :event) (plist-get record :event)
              (plist-get phase :item) (plist-get record :item)
              (plist-get phase :updated) at
              (org-glance-job-phase job) phase))
      (when (equal (plist-get record :trigger) "epoch")
        (setf (org-glance-job-trigger job) 'epoch))
      (when-let* ((failed (plist-get record :failed-family)) ((stringp failed)))
        (setf (org-glance-job-failed-family job) failed))
      (when-let* ((check (plist-get record :check)))
        (setf (org-glance-job-check job) (org-glance-job--check-value check)))
      (cl-loop for (key value) on (plist-get record :counters) by #'cddr
               do (setf (plist-get (org-glance-job-counters job) key) value))
      (setf (org-glance-job-updated job) at))))

(defun org-glance-job--check-value (record)
  "Admit known verification fields from a worker RECORD."
  (let (result)
    (dolist (field '((:state current stale unavailable changed)
                     (:verification-state current stale unavailable changed)
                     (:cache available missing unsupported unavailable)
                     (:inventory current stale unavailable)
                     (:projection coherent stale unavailable)
                     (:schema supported legacy unsupported unavailable)
                     (:integrity ok failed unavailable)
                     (:foreign-keys ok failed unavailable)
                     (:epoch none applied pending marker-missing invalid unavailable unknown)))
      (when-let* ((key (car field))
                  (raw (plist-get record key))
                  (value (cl-find raw (cdr field) :key #'symbol-name :test #'equal)))
        (setq result (plist-put result key value))))
    (dolist (group (list (cons :findings org-glance-job:doctor-findings)
                         (cons :statistics org-glance-job:doctor-statistics)))
      (when-let* ((raw (plist-get record (car group)))
                  ((proper-list-p raw))
                  (counts (cl-loop for (key . _) in (cdr group)
                                   for value = (plist-get raw key)
                                   when (natnump value) append (list key value))))
        (setq result (plist-put result (car group) counts))))
    (when-let* ((generation (plist-get record :generation))
                ((stringp generation))
                ((string-match-p (rx string-start (= 64 xdigit) string-end) generation)))
      (setq result (plist-put result :generation generation)))
    result))

(cl-defun org-glance-job:report
    (&key phase completed total unit family event item counters attempt trigger failed-family check)
  "Report known maintenance progress to the current run's reporter.
PHASE groups COMPLETED and TOTAL in UNIT, optionally scoped to FAMILY.
EVENT names an immutable event, and ITEM names another source being processed.
COUNTERS are absolute values for this ATTEMPT.  TRIGGER can refine its cause.
FAILED-FAMILY names the family being processed when an operation failed.
CHECK records a bounded result from a read-only verification."
  (when org-glance-job--reporter
    (funcall org-glance-job--reporter
             (list :at (float-time) :phase phase :completed completed :total total
                   :unit unit :family family :event event :item item :counters counters
                   :attempt attempt :trigger trigger :failed-family failed-family :check check))))

(defun org-glance-job:checkpoint ()
  "Check whether the current maintenance operation may continue."
  (when org-glance-job--checkpoint-function
    (funcall org-glance-job--checkpoint-function)))

(defun org-glance-job:sample (completed total &rest fields)
  "Report FIELDS at completion or once per heartbeat interval.
COMPLETED and TOTAL are the phase's known counts."
  (when org-glance-job--reporter
    (let ((now (float-time)))
      (when (or (eql completed total)
                (>= (- now (or org-glance-job--sample-at 0)) org-glance-job--heartbeat-seconds))
        (org-glance-job:checkpoint)
        (setq org-glance-job--sample-at now)
        (apply #'org-glance-job:report :completed completed :total total fields)))))

(defun org-glance-job:heartbeat ()
  "Report that a worker reached a yield point, at most once per second."
  (when org-glance-job--reporter
    (let ((now (float-time)))
      (when (>= (- now (or org-glance-job--heartbeat-at 0)) org-glance-job--heartbeat-seconds)
        (setq org-glance-job--heartbeat-at now)
        (funcall org-glance-job--reporter (list :at now))))))

(defun org-glance-job:write (record)
  "Write RECORD as one structured line to the batch process output."
  (message "%s%s" org-glance-job--record-prefix (json-serialize record :null-object nil)))

(defun org-glance-job:receive (process text)
  "Consume progress in PROCESS output TEXT and return complete human log lines."
  (let* ((output (concat (process-get process 'org-glance-job--partial) text))
         (start 0) newline lines)
    (while (setq newline (string-search "\n" output start))
      (let ((line (substring output start newline)))
        (if (string-prefix-p org-glance-job--record-prefix line)
            (condition-case nil
                (org-glance-job:record
                 (process-get process 'org-glance-job)
                 (json-parse-string (substring line (length org-glance-job--record-prefix))
                                    :object-type 'plist :null-object nil))
              (error nil))
          (push (concat line "\n") lines)))
      (setq start (1+ newline)))
    (process-put process 'org-glance-job--partial (substring output start))
    (apply #'concat (nreverse lines))))

(defun org-glance-job:flush (process)
  "Retain PROCESS's final unterminated diagnostic line."
  (when-let* ((partial (process-get process 'org-glance-job--partial))
              ((buffer-live-p (process-buffer process)))
              ((not (string-empty-p partial)))
              ((not (string-prefix-p org-glance-job--record-prefix partial))))
    (internal-default-process-filter process partial))
  (process-put process 'org-glance-job--partial nil))

(defun org-glance-job:filter (process text)
  "Apply PROCESS's reports from TEXT and keep complete diagnostics.
Return the diagnostic lines for any compatibility consumer."
  (let ((lines (org-glance-job:receive process text)))
    (when (and (buffer-live-p (process-buffer process)) (not (string-empty-p lines)))
      (internal-default-process-filter process lines))
    lines))

(defun org-glance-job:request-cancel (process)
  "Withdraw the live PROCESS's cancellation ticket and return non-nil."
  (when-let* (((processp process))
              ((process-live-p process))
              (ticket (process-get process 'ticket)))
    (delete-file ticket)
    (when-let* ((job (process-get process 'org-glance-job)))
      (setf (org-glance-job-cancel-requested job) t))
    t))

(defun org-glance-job:cancel-log ()
  "Request that the worker producing this log stop at its next checkpoint."
  (interactive)
  (unless (org-glance-job:request-cancel (get-buffer-process (current-buffer)))
    (user-error "No maintenance worker is running for this log"))
  (message "org-glance: stopping maintenance at the next checkpoint"))

(defun org-glance-job:release-ticket (ticket)
  "Release a temporary TICKET after launch failure or worker termination.
TICKET can be a process whose ticket is withdrawn once."
  (when (processp ticket)
    (let ((process ticket))
      (setq ticket (unless (process-get process 'org-glance-ticket-released)
                     (process-put process 'org-glance-ticket-released t)
                     (process-get process 'ticket)))))
  (when ticket
    (condition-case err
        (delete-file ticket)
      (file-error (message "org-glance: could not remove maintenance ticket: %s"
                           (error-message-string err))))))

(defun org-glance-job--read-worker-finished (process _event)
  "Retire PROCESS and release its cancellation ticket."
  (when (memq (process-status process) '(exit signal failed))
    (org-glance-job:flush process)
    (org-glance-job:release-ticket process)
    (let* ((job (process-get process 'org-glance-job))
           (exit (and (eq (process-status process) 'exit) (process-exit-status process))))
      (org-glance-job:finish
       job (cond ((eq exit org-glance-job--cancelled-exit) 'cancelled)
                 ((and (eq exit 0) job (plist-get (org-glance-job-check job) :state)) 'complete)
                 (t 'failed))))))

(defun org-glance-job:start-read-worker (root kind entry)
  "Run read-only ENTRY for ROOT as KIND, reusing an active worker of KIND."
  (or (cl-loop for job in (org-glance-job:active-runs root)
               for process = (org-glance-job-process job)
               when (and (eq (org-glance-job-kind job) kind) (processp process)
                         (process-live-p process)) return process)
      (let ((log (generate-new-buffer (format "*org-glance %s:%s*" kind (sxhash-equal root))))
            ticket process)
        (with-current-buffer log
          (special-mode)
          (use-local-map (copy-keymap special-mode-map))
          (local-set-key (kbd "C-c C-k") #'org-glance-job:cancel-log))
        (condition-case err
            (unwind-protect
                (progn
                  (setq ticket (make-temp-file "org-glance-check-"))
                  (setq process
                        (make-process :name (format "org-glance-%s" kind) :buffer log
                                      :command (org-glance--batch-worker-command entry (list root ticket))
                                      :connection-type 'pipe :coding 'utf-8-unix :noquery t
                                      :filter #'org-glance-job:filter
                                      :sentinel #'org-glance-job--read-worker-finished))
                  (process-put process 'ticket ticket)
                  (org-glance-job:begin root kind 'manual process log)
                  process)
              (unless process (org-glance-job:release-ticket ticket)))
          (error
           (org-glance-job:failed-start root kind 'manual log (error-message-string err))
           (user-error "Org Glance could not start the read-only worker. See its log."))))))

(defun org-glance-job:note (text)
  "Append diagnostic TEXT to the current foreground maintenance log."
  (when (buffer-live-p org-glance-job--log-buffer)
    (with-current-buffer org-glance-job--log-buffer
      (let ((inhibit-read-only t))
        (save-excursion
          (goto-char (point-max))
          (insert text "\n"))))))

(defun org-glance-job:failed-start (root kind trigger log text)
  "Record a launch failure for ROOT's KIND and TRIGGER in LOG with TEXT."
  (let ((job (org-glance-job:begin root kind trigger nil log))
        (org-glance-job--log-buffer log))
    (setf (org-glance-job-pid job) nil)
    (org-glance-job:note text)
    (org-glance-job:finish job 'failed)))

(defun org-glance-job:run (root kind function)
  "Run foreground maintenance FUNCTION for ROOT and KIND.
Return FUNCTION's integer result while preserving errors and interruption."
  (let* ((log (generate-new-buffer (format "*org-glance %s:%s*" kind (sxhash-equal root))))
         (job (org-glance-job:begin root kind 'manual nil log))
         (org-glance-job--log-buffer log)
         (org-glance-job--sample-at nil)
         (org-glance-job--reporter
          (lambda (record)
            (org-glance-job:record job record)
            (when-let* ((phase (plist-get record :phase)))
              (let ((done (plist-get record :completed))
                    (total (plist-get record :total))
                    (unit (plist-get record :unit)))
                (org-glance-job:note
                 (string-join
                  (delq nil (list phase (and done (if total (format "%d/%d" done total)
                                                    (number-to-string done)))
                                  unit (or (plist-get record :family) (plist-get record :item))))
                  " "))))))
         (outcome 'failed))
    (with-current-buffer log (special-mode))
    (org-glance-job:note root)
    (unwind-protect
        (condition-case err
            (let* ((result (funcall function))
                   (counts (org-glance-job-counters job)))
              (setq outcome
                    (cond ((> (or (plist-get counts :skipped) 0) 0) 'partial)
                          ((and (zerop result)
                                (zerop (or (plist-get counts :sources) 0))
                                (zerop (or (plist-get counts :backed-up) 0)))
                           'no-work)
                          (t 'complete)))
              result)
          (quit
           (setq outcome 'cancelled)
           (signal (car err) (cdr err)))
          (error
           (org-glance-job:note (error-message-string err))
           (signal (car err) (cdr err))))
      (org-glance-job:note (symbol-name outcome))
      (org-glance-job:finish job outcome))))

(provide 'org-glance-job)
;;; org-glance-job.el ends here
