;;; org-glance-report.el --- Redacted health report -*- lexical-binding: t; -*-

;;; Commentary:
;; Project local evidence to fixed labels, enum values and bounded counts.

;;; Code:

(require 'cl-lib)
(require 'rx)
(require 'subr-x)
(require 'org-glance-job)

(defconst org-glance-report--components
  '((runtime "Runtime" ready missing mixed restart)
    (attention "Health summary" attention unknown clear)
    (cache "Cache" checked unverified expired missing unsupported unavailable)
    (verification "Verification" unobserved running current stale changed unavailable cancelled failed)
    (doctor "Doctor" unobserved running current stale changed unavailable cancelled failed)
    (statistics "Statistics" observed partial changed unavailable)
    (plugins "Plugins" ready attention unavailable unobserved)
    (epoch "Rebuild request" none applied pending marker-missing invalid unavailable unknown)
    (configuration "Configuration" accepted stale fallback rejected unobserved changed unavailable unknown)
    (scheduler "Scheduler" unobserved running read-only cancelled failed waiting retry-due idle inactive overdue)
    (session "Session" owner read-only unregistered)
    (workspace "Workspace" clear attention unobserved)
    (transactions "Transactions" unobserved idle active attention)
    (synchronization "Synchronization" unobserved idle pending blocked)
    (trends "Recent work" unobserved quiet observed))
  "Closed component labels and state values permitted in a support report.")

(defconst org-glance-report--kinds '(reconcile reindex rebuild check doctor migration version-migration))
(defconst org-glance-report--outcomes '(complete no-work failed partial cancelled yielded))
(defconst org-glance-report--triggers
  '(scheduled startup requested manual configuration external epoch retry stale-read index-finished))
(defconst org-glance-report--decisions
  '(owner batch-active rebuild-active schema-active worker-active index-active worker-yielded
          cancellation-cooldown failure-backoff interval admission-busy admission-failed start-failed
          graph-unavailable poll-failed started))

(defconst org-glance-report--count-limit (1- (ash 1 32))
  "Largest count or duration represented in a redacted report.")

(defun org-glance-report--number (value)
  "Return VALUE as a bounded nonnegative number, or nil."
  (and (numberp value) (<= 0 value org-glance-report--count-limit) value))

(defun org-glance-report--enum (value allowed)
  "Return VALUE's fixed enum spelling when ALLOWED."
  (if (memq value allowed) (symbol-name value) "unknown"))

(defun org-glance-report--path-version (path)
  "Return only a package version encoded in the directory containing PATH."
  (when-let* (((stringp path))
              (directory (file-name-directory path))
              (leaf (file-name-nondirectory (directory-file-name directory)))
              ((string-match (rx string-start "org-glance-"
                                 (group (1+ digit) (1+ "." (1+ digit))) string-end)
                             leaf)))
    (substring-no-properties (match-string 1 leaf))))

(defun org-glance-report--versions (runtime)
  "Return package version labels from RUNTIME's packaged origins."
  (let ((loaded (cl-loop for entry in (plist-get runtime :loaded)
                         when (consp entry) collect (org-glance-report--path-version (cdr entry))))
        (available (org-glance-report--path-version (plist-get runtime :available))))
    (list (format "Package versions  %s"
                  (or (when-let* ((versions (delete-dups (delq nil loaded))))
                        (string-join versions ", "))
                      "unknown"))
          (format "Package on load path  %s" (or available "unknown")))))

(defun org-glance-report--counts (value fields)
  "Return approved FIELDS with bounded counts from VALUE."
  (cl-loop for (key . label) in fields
           for count = (org-glance-report--number (plist-get value key))
           when count collect (format "%s  %.0f" label count)))

(defun org-glance-report--job-line (job)
  "Return one redacted outcome line for JOB."
  (let* ((start (org-glance-job-started job))
         (finish (org-glance-job-finished job))
         (elapsed (and (numberp start) (numberp finish)
                       (org-glance-report--number (- finish start)))))
    (format "%s  %s  %s"
            (org-glance-report--enum (org-glance-job-kind job) org-glance-report--kinds)
            (org-glance-report--enum (org-glance-job-outcome job) org-glance-report--outcomes)
            (if elapsed (format "%d s" (floor elapsed)) "duration unknown"))))

(defun org-glance-report--actions (observations)
  "Return fixed next actions for OBSERVATIONS."
  (cl-flet ((state (key) (plist-get (alist-get key observations) :state)))
    (cond
     ((not (eq (state 'runtime) 'ready)) '("Restart Emacs with a single Org Glance installation."))
     (t
      (or (delq nil (list
                     (when (memq (state 'epoch) '(pending marker-missing invalid))
                       "Inspect the rebuild request in Org Glance status.")
                     (when (memq (state 'configuration) '(fallback rejected changed stale))
                       "Inspect the configuration in Org Glance status.")
                     (when (eq (state 'workspace) 'attention)
                       "Review drafts, pending publications and stale views in the Workspace row.")
                     (when (eq (state 'plugins) 'attention)
                       "Inspect plugin load failures and findings in the Plugins row.")
                     (when (and (eq (state 'scheduler) 'inactive)
                                (plist-get (alist-get 'scheduler observations) :expected))
                       "Inspect the inactive automatic scheduler in Org Glance status.")
                     (pcase (state 'doctor)
                       ('stale "Review local Doctor findings before choosing a recovery action.")
                       ((or 'unobserved 'changed 'unavailable 'failed 'cancelled)
                        "Run Doctor for a read-only check of stored evidence and source payloads."))
                     (pcase (state 'verification)
                       ('stale "Inspect the check findings and review the sources before reconciling.")
                       ('unavailable "Inspect the committed cache and inventory evidence in Org Glance status.")
                       ((or 'unobserved 'changed 'failed 'cancelled)
                        "Run the read-only status check to gather current evidence."))))
          '("Inspect the status table for local details."))))))

(cl-defun org-glance-report:lines (&key observations cache jobs)
  "Return redacted report lines for OBSERVATIONS, CACHE and recent JOBS."
  (let ((by-key (mapcar (lambda (entry) (cons (plist-get entry :key) entry)) observations)))
    (cl-flet ((item (key) (alist-get key by-key)))
      (let* ((runtime (item 'runtime))
             (scheduler (item 'scheduler))
             (decision (plist-get scheduler :decision))
             (sync (item 'synchronization))
             (verification (item 'verification))
             (doctor (item 'doctor))
             (statistics (item 'statistics))
             (schema (org-glance-report--number (plist-get cache :schema)))
             (outcomes (cl-loop for job in jobs when (org-glance-job-p job)
                                collect (org-glance-report--job-line job))))
        (append
         (list "#+title: Org Glance status report"
               "" "* Environment" (format "Emacs version  %d.%d" emacs-major-version emacs-minor-version))
         (org-glance-report--versions runtime)
         (list (format "Cache schema  %s" (or schema "unknown")) "" "* Components")
         (cl-loop for (key label . allowed) in org-glance-report--components
                  for observation = (item key)
                  when observation collect
                  (format "%s  %s" label (org-glance-report--enum (plist-get observation :state) allowed)))
         (when decision
           (list (format "Scheduler decision  %s"
                         (org-glance-report--enum (plist-get decision :reason) org-glance-report--decisions))
                 (format "Scheduler trigger  %s"
                         (org-glance-report--enum (plist-get decision :trigger) org-glance-report--triggers))))
         (when sync
           (list (format "Delivery mode  %s"
                         (org-glance-report--enum (plist-get sync :mode) '(external change-log)))
                 (format "Delivery evidence recorded  %s" (if (numberp (plist-get sync :observed-at)) "yes" "no"))))
         (when verification
           (list "Check scope  Committed directory inventory, projection and rebuild request"))
         (cl-loop for (key label . allowed) in
                  '((:cache "Check cache" available missing unsupported unavailable)
                    (:inventory "Check inventory" current stale unavailable)
                    (:projection "Check projection" coherent stale unavailable)
                    (:epoch "Check rebuild request" none applied pending marker-missing invalid unavailable unknown))
                  for value = (plist-get verification key)
                  when value collect (format "%s  %s" label (org-glance-report--enum value allowed)))
         (cl-loop for (key label . allowed) in
                  '((:schema "Doctor canonical schema" supported legacy unsupported unavailable)
                    (:integrity "Doctor SQLite integrity" ok failed unavailable)
                    (:foreign-keys "Doctor SQLite foreign keys" ok failed unavailable))
                  for value = (plist-get doctor key)
                  when value collect (format "%s  %s" label (org-glance-report--enum value allowed)))
         (list "" "* Counts")
         (when (and (eq (plist-get cache :state) 'available) (listp (plist-get cache :families)))
           (list (format "Unresolved families shown  %d%s" (length (plist-get cache :families))
                         (if (plist-get cache :truncated) "+" ""))))
         (org-glance-report--counts
          (item 'workspace) '((:dirty . "Material drafts") (:pending . "Pending publications")
                              (:drafts . "Settings drafts") (:stale . "Stale views")))
         (org-glance-report--counts
          sync '((:pending-bytes . "Observed pending bytes") (:blocked-segments . "Observed held segments")))
         (org-glance-report--counts
          (item 'trends) '((:runs . "Retained reconciliation runs") (:failed . "Failed runs")
                           (:retried . "Retried runs") (:routine-no-work . "Quiet routine checks")
                           (:elapsed . "Time across retained reconciliation runs (s)")))
         (org-glance-report--counts
          (item 'attention) '((:attention . "Components needing attention") (:unknown . "Components with incomplete evidence")))
         (org-glance-report--counts
          (item 'plugins) '((:enabled . "Enabled plugins observed") (:loaded . "Loaded plugins observed")
                            (:failed . "Plugin load failures") (:unloaded . "Unloaded plugins observed")
                            (:contributions . "Plugin observations") (:attention . "Plugin findings")
                            (:unavailable . "Unavailable plugin observations")))
         (when-let* ((findings (plist-get doctor :findings)))
           (append (list "" "* Last Doctor source findings")
                   (org-glance-report--counts findings org-glance-job:doctor-findings)))
         (when (memq (plist-get statistics :state) '(observed partial changed))
           (append (list "" "* Last Doctor statistics")
                   (org-glance-report--counts statistics org-glance-job:doctor-statistics)))
         (list "" "* Recent outcomes")
         (or outcomes '("None recorded"))
         (list "" "* Next actions")
         (mapcar (lambda (action) (concat "- " action))
                 (org-glance-report--actions by-key)))))))

(provide 'org-glance-report)
;;; org-glance-report.el ends here
