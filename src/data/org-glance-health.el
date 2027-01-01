;;; org-glance-health.el --- Passive health observations -*- lexical-binding: t; -*-

;;; Commentary:
;; Collect health evidence without opening a graph or loading its libraries.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function org-glance-graph:decode-cache-epoch "org-glance-graph" (text path))
(declare-function org-glance-plugin-feature "org-glance" (plugin))

(defvar org-glance-cache--configuration-format)
(defvar org-glance-cache-refresh-interval)

(defvar org-glance-job:doctor-findings)
(defvar org-glance-job:doctor-statistics)
(defvar org-glance-plugins)
(defvar org-glance--plugin-load-failures)

(cl-defun org-glance-health:observation (key state summary &key detail action)
  "Describe health item KEY in STATE with SUMMARY, DETAIL and ACTION."
  (list :key key :state state :summary summary :detail detail :action action))

(defconst org-glance-health--epoch-byte-limit 4096
  "Largest epoch file read by the passive status report, in bytes.")

(defconst org-glance-health--configuration-byte-limit (* 1024 1024)
  "Largest configuration file read by the passive report, in bytes.")

(defun org-glance-health--file-stamp (attributes)
  "Return the file identity and mutation evidence in ATTRIBUTES."
  (when attributes
    (list (file-attribute-type attributes)
          (file-attribute-inode-number attributes)
          (file-attribute-device-number attributes)
          (file-attribute-size attributes)
          (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes))))

(cl-defun org-glance-health:observe-file (path previous &key limit read)
  "Observe PATH through READ when its stamp differs from PREVIOUS.
Read at most LIMIT bytes and verify that the observation stayed stable."
  (condition-case nil
      (let* ((attributes (file-attributes path 'string))
             (stamp (org-glance-health--file-stamp attributes))
             (identity (cons path stamp)))
        (if (equal identity (plist-get previous :identity))
            previous
          (append
           (list :identity identity)
           (cond
            ((not attributes) (list :state 'absent))
            ((or (file-attribute-type attributes)
                 (> (file-attribute-size attributes) limit)
                 (not (file-regular-p path)))
             (list :state 'unavailable))
            (t
             (with-temp-buffer
               (set-buffer-multibyte nil)
               (insert-file-contents-literally path nil 0 limit)
               (if (equal stamp (org-glance-health--file-stamp (file-attributes path 'string)))
                   (condition-case nil
                       (list :state 'available :value (funcall read (buffer-string)))
                     (error (list :state 'invalid)))
                 (list :state 'unavailable))))))))
    (file-error (list :state 'unavailable))))

(defun org-glance-health:epoch-file (path previous)
  "Return PATH's bounded epoch observation, reusing PREVIOUS if stable."
  (org-glance-health:observe-file
   path previous :limit org-glance-health--epoch-byte-limit
   :read (lambda (bytes)
           (org-glance-graph:decode-cache-epoch (decode-coding-string bytes 'utf-8) path))))

(defun org-glance-health:configuration-file (path previous)
  "Return PATH's observed content revision, reusing PREVIOUS if stable."
  (org-glance-health:observe-file path previous :limit org-glance-health--configuration-byte-limit
                                 :read (lambda (bytes) (secure-hash 'sha256 bytes))))

(defun org-glance-health:epoch (file cache)
  "Describe the rebuild FILE and its receipt in CACHE."
  (let* ((file-state (plist-get file :state))
         (cache-state (plist-get cache :state))
         (requested (plist-get file :value))
         (applied (plist-get cache :applied-epoch))
         (state (cond ((memq file-state '(invalid unavailable)) file-state)
                      ((and requested (eq cache-state 'missing)) 'pending)
                      ((not (eq cache-state 'available)) 'unknown)
                      ((and applied (not requested)) 'marker-missing)
                      ((not requested) 'none)
                      ((equal requested applied) 'applied)
                      (t 'pending))))
    (org-glance-health:observation
     'epoch state
     (pcase state
       ('pending "Pending request") ('applied "Request applied")
       ('marker-missing "Marker missing") ('invalid "Invalid marker")
       ('unavailable "Marker unavailable") ('unknown "Receipt unconfirmed")
       (_ "No request"))
     :detail (list (format "Requested  %s" (or requested "none observed"))
                   (format "Applied  %s"
                           (or applied (if (memq cache-state '(available missing))
                                           "none" "unavailable"))))
     :action (pcase state
               ('pending "Use r to request reconciliation.")
               ('marker-missing "Restore the marker or run glance cache invalidate.")
               ('invalid "Resolve the marker before retrying reconciliation.")))))

(defun org-glance-health:configuration (accepted file cache)
  "Compare ACCEPTED settings, the observed FILE and CACHE dependency."
  (let* ((accepted-state (plist-get accepted :state))
         (file-state (plist-get file :state))
         (receipt (plist-get cache :configuration))
         (matches (equal receipt (list org-glance-cache--configuration-format
                                       (plist-get accepted :key))))
         (state (cond
                 ((memq accepted-state '(fallback rejected unobserved)) accepted-state)
                 ((eq file-state 'unavailable) 'unavailable)
                 ((not (equal (plist-get accepted :revision) (plist-get file :value))) 'changed)
                 ((or (not receipt) (not (eq (plist-get cache :state) 'available))) 'unknown)
                 ((not matches) 'stale)
                 (t 'accepted))))
    (org-glance-health:observation
     'configuration state
     (pcase state
       ('fallback "Last good settings") ('rejected "Settings rejected")
       ('changed "Unaccepted file changes") ('unobserved "Settings unobserved")
       ('unavailable "File unavailable") ('unknown "Dependency unconfirmed")
       ('stale "Cache settings stale") (_ "Settings accepted"))
     :detail (delq nil
                   (list (plist-get accepted :path) (plist-get accepted :error)
                         (when (eq (plist-get cache :state) 'available)
                           (cond ((not receipt) "The committed cache has no dependency receipt.")
                                 ((not (plist-get accepted :key)) "No parsing key has been accepted here.")
                                 (matches "The committed cache uses the accepted parsing settings.")
                                 (t "The committed cache uses different parsing settings.")))))
     :action (cond
              ((memq state '(fallback rejected)) "Correct the settings file before retrying.")
              ((and (memq state '(stale unknown)) (eq (plist-get cache :state) 'available))
               "Use r to request reconciliation.")))))

(defun org-glance-health:cache (cache checked now)
  "Describe CACHE and source evidence CHECKED at or before NOW."
  (let* ((committed (plist-get cache :state))
         (issues (plist-get cache :families))
         (state (cond ((not (eq committed 'available)) committed)
                      ((or (not checked) (< now checked)) 'unverified)
                      ((>= (- now checked) org-glance-cache-refresh-interval) 'expired)
                      (t 'checked))))
    (append (org-glance-health:observation
             'cache state
             (pcase state
               ('missing "No committed cache") ('unsupported "Schema unsupported")
               ('unavailable "Diagnostics unavailable")
               ('unverified "Sources unverified") ('expired "Last check expired")
               (_ (if issues "Unresolved families" "Source check recorded")))
             :detail (delq nil
                           (list (when-let* ((schema (plist-get cache :schema)))
                                   (format "Cache schema  %d" schema))
                                 (when checked
                                   (format "Last source check  %s" (format-time-string "%F %T" checked)))
                                 (when (eq committed 'available)
                                   (if issues (format "%d unresolved families shown" (length issues))
                                     "The committed projection shows no unresolved families."))))
             :action (when (memq state '(unverified expired missing))
                       "Use r to request reconciliation."))
            (list :unresolved (length issues)))))

(defun org-glance-health--decision-label (reason)
  "Describe a scheduler decision with REASON."
  (pcase reason
    ('owner "Another session owns the graph")
    ('batch-active "Batch already active")
    ('rebuild-active "Rebuild active")
    ('schema-active "Schema migration")
    ('worker-active "Worker already active")
    ('index-active "Manual index active")
    ('worker-yielded "Worker yielded")
    ('cancellation-cooldown "Cancellation cooldown")
    ('failure-backoff "Failure backoff")
    ('interval "Routine interval")
    ('admission-busy "Admission busy")
    ('admission-failed "Admission failed")
    ('start-failed "Worker start failed")
    ('graph-unavailable "Graph unavailable")
    ('poll-failed "Inventory poll failed")
    ('started "Worker started")))

(defun org-glance-health:scheduler (evidence)
  "Describe local scheduler EVIDENCE and its retry boundary."
  (let* ((state (plist-get evidence :state))
         (decision (plist-get evidence :decision))
         (reason (org-glance-health--decision-label (plist-get decision :reason)))
         (active (plist-get evidence :active-trigger)))
    (append
     (org-glance-health:observation
     'scheduler state
     (pcase state
       ('running "Worker running") ('read-only "Paused for owner")
       ('cancelled "Cancellation cooldown") ('failed "Failure backoff")
       ('retry-due "Retry due") ('waiting "Waiting for interval")
       ('overdue "Routine check overdue")
       ('inactive "Timers inactive") ('unobserved "Schedule unobserved") (_ "Ready to check"))
     :detail
     (append
      (list (format "Inventory timer  %s" (if (plist-get evidence :inventory) "active" "inactive"))
            (format "Change-log timer  %s" (if (plist-get evidence :change-log) "active" "inactive")))
      (when active (list (format "Active trigger  %s" active)))
      (when reason
        (list (format "Last decision  %s" reason)
              (format "Request trigger  %s" (plist-get decision :trigger))
              (format "Decision recorded  %s"
                      (format-time-string "%F %T" (plist-get decision :observed-at)))))
      (cl-loop for (key . label) in '((:requested-at . "Latest request")
                                     (:cancelled-at . "Cancelled")
                                     (:failed-at . "Failed")
                                     (:not-before . "Normal retry boundary"))
               for value = (plist-get evidence key) when value collect
               (format "%s  %s" label (format-time-string "%F %T" value))))
     :action (cond ((memq state '(cancelled failed retry-due))
                    "Use r to request an explicit retry.")
                   ((and (eq state 'inactive) (plist-get evidence :expected))
                    "Inspect the scheduler. An expected automatic timer is inactive.")))
     (list :decision decision :expected (plist-get evidence :expected)
           :context (or (and active (symbol-name active)) reason)))))

(defun org-glance-health:trends (evidence)
  "Describe bounded local reconciliation EVIDENCE."
  (let* ((runs (plist-get evidence :runs))
         (quiet (plist-get evidence :routine-no-work))
         (no-work (plist-get evidence :no-work))
         (elapsed (plist-get evidence :elapsed))
         (repeated (cl-remove-if-not (lambda (entry) (> (cdr entry) 1))
                                     (plist-get evidence :work-triggers)))
         (state (cond ((= runs 0) 'unobserved) ((= runs quiet) 'quiet) (t 'observed))))
    (append
     (org-glance-health:observation
      'trends state
      (pcase state
        ('unobserved "No reconciliation runs")
        ('quiet (format "%d quiet routine checks" quiet))
        (_ (format "%d runs · %d no work" runs no-work)))
      :detail
      (when (> runs 0)
        (append
         (list (format "Retained reconciliation runs  %d" runs)
               (format "Routine checks with no work  %d" quiet)
               (format "Runs with publication retries  %d" (plist-get evidence :retried))
               (format "Time across retained runs  %s"
                       (if (< 0 elapsed 1) "under 1 s" (format "%.0f s" elapsed))))
         (cl-loop for (outcome . count) in (plist-get evidence :outcomes)
                  collect (format "Outcome %s  %d" outcome count))
         (cl-loop for (trigger . count) in (plist-get evidence :triggers)
                  collect (format "Trigger %s  %d" trigger count))
         (cl-loop for (trigger . count) in repeated
                  collect (format "Repeated trigger with work or failure  %s (%d runs)" trigger count))
         (cl-loop for (family . count) in (plist-get evidence :families)
                  collect (format "Failure while processing %s  %d" family count))
         (cl-loop for (key . count) in (plist-get evidence :work)
                  collect (format "Reported %s  %d" (substring (symbol-name key) 1) count)))))
     (list :context (cond ((cl-some (lambda (entry) (> (cdr entry) 1))
                                   (plist-get evidence :families)) "Repeated failure")
                          (repeated "Repeated trigger")))
     evidence)))

(defun org-glance-health:verification (result checked &optional doctor)
  "Describe the last read-only RESULT at CHECKED, optionally from DOCTOR."
  (let ((state (or (plist-get result :state) 'unobserved)))
    (append
     (org-glance-health:observation
      'verification state
      (pcase state
        ('running "Check running") ('current "Inventory check passed")
        ('stale "Last check found issues") ('changed "Evidence changed")
        ('unavailable "Evidence unavailable") ('cancelled "Check cancelled")
        ('failed "Check failed") (_ "No read-only check"))
      :detail (append
               (when checked (list (format "Check finished  %s" (format-time-string "%F %T" checked))))
               (when doctor (list "Evidence from the last Doctor run"))
               (list "Scope  Committed directory inventory, projection and rebuild request")
               (cl-loop for (key . label) in '((:cache . "Committed cache")
                                              (:inventory . "Source inventory")
                                              (:projection . "Projection")
                                              (:epoch . "Rebuild request"))
                        for value = (plist-get result key) when value collect
                        (format "%s  %s" label value)))
      :action (if (eq state 'stale)
                  "Inspect the findings and review the sources before reconciling."
                "Use C to check the currently committed evidence."))
     (list :checked-at checked :source (when doctor 'doctor))
     result)))

(cl-defun org-glance-health:doctor (result checked &key statistics)
  "Describe Doctor's RESULT recorded at CHECKED, or its STATISTICS."
  (let* ((state (or (plist-get result :state) 'unobserved))
         (counts (plist-get result (if statistics :statistics :findings)))
         (labels (if statistics org-glance-job:doctor-statistics org-glance-job:doctor-findings)))
    (append
     (org-glance-health:observation
      (if statistics 'statistics 'doctor)
      (if statistics
          (cond ((eq state 'changed) 'changed)
                ((not counts) 'unavailable)
                ((cl-every (lambda (item) (plist-member counts (car item))) labels) 'observed)
                (t 'partial))
        state)
      (if statistics
          (cond ((eq state 'changed) "Evidence changed")
                ((and (plist-member counts :live) (plist-member counts :archived))
                 (format "%d live, %d archived" (plist-get counts :live) (plist-get counts :archived)))
                (counts "Some counts unavailable")
                (t "Statistics unavailable"))
        (pcase state
          ('running "Doctor running") ('current "Last Doctor check passed")
          ('stale "Doctor found issues") ('changed "Evidence changed")
          ('unavailable "Evidence unavailable") ('cancelled "Doctor cancelled")
          ('failed "Doctor failed") (_ "Doctor has not run")))
      :detail (append
               (when checked (list (format "Doctor finished  %s" (format-time-string "%F %T" checked))))
               (unless statistics
                 (cl-loop for (key . label) in '((:schema . "Canonical storage schema")
                                                 (:integrity . "SQLite integrity")
                                                 (:foreign-keys . "SQLite foreign keys")
                                                 (:inventory . "Directory inventory")
                                                 (:projection . "Committed projection")
                                                 (:epoch . "Rebuild request"))
                          for value = (plist-get result key) when value collect
                          (format "%s  %s" label value)))
               (cl-loop for (key . label) in labels
                        for value = (plist-get counts key)
                        when (or value statistics)
                        collect (format "%s  %s" label (or value "Unavailable"))))
      :action (if (and (not statistics) (eq state 'stale))
                  "Press l for the Doctor log. Review source and cache findings before recovery."
                "Use D for a read-only Doctor run."))
     (list :checked-at checked)
     (if statistics counts
       (cl-loop for (key value) on result by #'cddr
                unless (eq key :statistics) append (list key value))))))

(defconst org-glance-health--plugin-limit 24
  "Maximum configured plugin entries inspected per observation.")

(defconst org-glance-health--plugin-evidence-limit 64
  "Maximum retained plugin observations across graphs.")

(defconst org-glance-health--plugin-count-limit (1- (ash 1 32))
  "Largest count accepted from a status plugin.")

(defvar org-glance-health--plugin-evidence nil
  "Bounded recent plugin observations keyed by graph, plugin and category.")

(defun org-glance-health:publish-plugin-health (plugin root key state &optional count)
  "Record an enabled, loaded PLUGIN's observed STATE and COUNT for ROOT.
KEY is service, storage, synchronization or configuration.
STATE is ready, attention or unavailable.  Return non-nil on acceptance."
  (when (and (symbolp plugin)
             (memq plugin (bound-and-true-p org-glance-plugins))
             (fboundp 'org-glance-plugin-feature)
             (featurep (org-glance-plugin-feature plugin))
             (stringp root)
             (not (file-remote-p root))
             (memq key '(service storage synchronization configuration))
             (memq state '(ready attention unavailable))
             (or (null count) (and (natnump count) (<= count org-glance-health--plugin-count-limit))))
    (let* ((identity (list (directory-file-name (file-truename root)) plugin key))
           (previous (assoc identity org-glance-health--plugin-evidence)))
      (setq org-glance-health--plugin-evidence
            (cons (cons identity (cons state count))
                  (delq previous org-glance-health--plugin-evidence)))
      (when-let* ((tail (nthcdr (1- org-glance-health--plugin-evidence-limit)
                                org-glance-health--plugin-evidence)))
        (setcdr tail nil)))
    t))

(defun org-glance-health:plugins (root)
  "Describe configured plugin loading and published observations for ROOT."
  (if (not (and (boundp 'org-glance-plugins) (fboundp 'org-glance-plugin-feature)))
      (org-glance-health:observation 'plugins 'unobserved "Plugins unobserved")
    (let ((enabled 0) (loaded 0) (failed 0) (unloaded 0) (contributed 0)
          (attention 0) (unavailable 0) names detail truncated)
      (cl-loop for plugin in org-glance-plugins for index from 0
               if (= index org-glance-health--plugin-limit) do (setq truncated t) and return nil
               else when (and (symbolp plugin) (not (memq plugin names))) do
               (let* ((failure (alist-get plugin (bound-and-true-p org-glance--plugin-load-failures)))
                      (state (cond ((eq failure 'failed-provided) 'failed)
                                   ((featurep (org-glance-plugin-feature plugin)) 'loaded)
                                   (t (or failure 'unloaded)))))
                 (push plugin names)
                 (cl-incf enabled)
                 (pcase state
                   ('loaded (cl-incf loaded))
                   ('unloaded (cl-incf unloaded))
                   (_ (cl-incf failed)))
                 (push (format "%s  %s" plugin state) detail)))
      (dolist (evidence org-glance-health--plugin-evidence)
        (pcase-let ((`((,directory ,plugin ,key) ,state . ,count) evidence))
          (when (and (equal (directory-file-name root) directory)
                     (memq plugin names)
                     (featurep (org-glance-plugin-feature plugin)))
            (cl-incf contributed)
            (pcase state
              ('attention (cl-incf attention))
              ('unavailable (cl-incf unavailable)))
            (push (format "%s %s  %s%s" plugin key state (if count (format " (%d)" count) "")) detail))))
      (append
       (org-glance-health:observation
        'plugins (cond ((or (> failed 0) (> attention 0)) 'attention)
                       ((or truncated (> unloaded 0) (> unavailable 0)) 'unavailable)
                       (t 'ready))
        (cond ((> failed 0) (format "%d failed to load" failed))
              ((> attention 0) (format "%d plugin findings" attention))
              ((> unloaded 0) (format "%d not loaded" unloaded))
              ((> unavailable 0) "Plugin evidence absent")
              (truncated "Plugin list truncated")
              ((zerop enabled) "No enabled plugins")
              (t (format "%d loaded" loaded)))
        :detail (nreverse detail)
        :action (when (> failed 0) "Inspect enabled plugins and Emacs Messages."))
       (list :enabled enabled :loaded loaded :failed failed :unloaded unloaded
             :contributions contributed :attention attention :unavailable unavailable :truncated truncated)))))

(defconst org-glance-health--attention-states
  '((cache missing unsupported unavailable)
    (verification stale failed) (doctor stale failed) (epoch pending marker-missing invalid)
    (configuration stale fallback rejected changed) (scheduler failed retry-due overdue)
    (workspace attention) (transactions attention) (synchronization pending blocked)
    (plugins attention))
  "Observed states requiring attention in a graph report.")

(defconst org-glance-health--unknown-states
  '(unobserved unknown unverified expired unavailable changed partial)
  "States with incomplete or expired evidence.")

(defun org-glance-health:attention (observations)
  "Summarize attention and unknown evidence from OBSERVATIONS."
  (let (attention unknown)
    (dolist (observation observations)
      (let ((key (plist-get observation :key))
            (state (plist-get observation :state)))
        (cond ((or (memq state (alist-get key org-glance-health--attention-states))
                   (and (eq key 'scheduler) (eq state 'inactive) (plist-get observation :expected))
                   (and (eq key 'cache) (> (or (plist-get observation :unresolved) 0) 0)))
               (push key attention))
              ((memq state org-glance-health--unknown-states)
               (push key unknown)))))
    (append
     (org-glance-health:observation
      'attention (cond (attention 'attention) (unknown 'unknown) (t 'clear))
      (format "%d attention, %d unknown" (length attention) (length unknown))
      :detail (append
               (when attention (list (format "Review  %s" (mapconcat #'symbol-name (reverse attention) ", "))))
               (when unknown (list (format "Evidence incomplete  %s"
                                           (mapconcat #'symbol-name (reverse unknown) ", "))))))
     (list :attention (length attention) :unknown (length unknown)))))

(cl-defun org-glance-health:workspace (&key material views)
  "Describe in-memory MATERIAL and VIEWS evidence for one workspace."
  (let* ((evidence (append material views))
         (pending (plist-get material :pending))
         (drafts (+ (plist-get material :dirty) (or (plist-get views :drafts) 0)))
         (stale (plist-get views :stale))
         (state (cond ((cl-some (lambda (key) (> (or (plist-get evidence key) 0) 0))
                               '(:dirty :pending :active :drafts :stale)) 'attention)
                      ((not (plist-get evidence :drafts)) 'unobserved)
                      (t 'clear))))
    (append
     (org-glance-health:observation
      'workspace state
      (cond ((> pending 0) (format "%d pending publication%s" pending (if (= pending 1) "" "s")))
            ((> drafts 0) (format "%d local draft%s" drafts (if (= drafts 1) "" "s")))
            ((> stale 0) (format "%d stale view%s" stale (if (= stale 1) "" "s")))
            ((eq state 'attention) "Operation active")
            ((eq state 'unobserved) "Settings drafts unknown")
            (t "No local work flagged"))
      :detail (cl-loop for (key . label) in '((:dirty . "Material drafts")
                                             (:pending . "Pending publications")
                                             (:active . "Active Material operations")
                                             (:drafts . "Settings drafts")
                                             (:stale . "Stale views"))
                       collect (format "%s  %s" label (or (plist-get evidence key) "unknown")))
      :action (when (eq state 'attention)
                "Check the affected editors and refresh stale views when ready."))
     evidence)))

(cl-defun org-glance-health:transactions (&key material local scheduler settings-lock schema-lock)
  "Describe MATERIAL, LOCAL, SCHEDULER and shared lock evidence.
SETTINGS-LOCK and SCHEMA-LOCK denote observed lock paths."
  (let* ((pending (> (plist-get material :pending) 0))
         (active (or local (> (plist-get material :active) 0)))
         (lock (or settings-lock schema-lock))
         (state (cond (active 'active)
                      ((or pending lock) 'attention)
                      ((plist-get scheduler :active) 'active)
                      ((eq (plist-get scheduler :state) 'unobserved) 'unobserved)
                      (t 'idle))))
    (append
     (org-glance-health:observation
      'transactions state
      (cond (active "Local operation active")
            (pending "Publication incomplete")
            (schema-lock "Schema lock present")
            (settings-lock "Settings lock present")
            ((eq state 'active) "Maintenance running")
            ((eq state 'unobserved) "Work unobserved")
            (t "No local operation seen"))
      :detail (delq nil
                    (list (when pending "A Material editor holds a publication receipt to finish.")
                          (when settings-lock "The settings lock is present. Its owner and liveness are unconfirmed.")
                          (when schema-lock "The schema lock is present. Its owner and liveness are unconfirmed.")
                          (when (plist-get scheduler :active)
                            (format "Maintenance  %s" (plist-get scheduler :active)))))
      :action (when pending "Use Save in the affected Material editor to resume publication."))
     (list :lock (and lock t) :schema-lock (and schema-lock t)))))

(defun org-glance-health:synchronization (evidence)
  "Describe delivery mode and the last poll's EVIDENCE."
  (let ((state (plist-get evidence :state))
        (mode (plist-get evidence :mode))
        (observed (plist-get evidence :observed-at)))
    (append
     (org-glance-health:observation
      'synchronization state
      (pcase state
        ('pending "Notices pending")
        ('blocked (if (eq (plist-get evidence :reason) 'epoch)
                      "Waiting for rebuild" "Segments held"))
        ('idle "Quiet at last poll")
        (_ "Delivery unobserved"))
      :detail (append
               (list (if (eq mode 'change-log) "Mode  Change-log pilot" "Mode  EXTERNAL notices"))
               (when observed (list (format "Evidence recorded  %s" (format-time-string "%F %T" observed))))
               (cl-loop for (key . label) in '((:pending-bytes . "Bytes held in inspected segments")
                                              (:blocked-segments . "Segments held or unreadable")
                                              (:settled-segments . "Remembered segment stamps"))
                        for value = (plist-get evidence key) when value collect
                        (format "%s  %d" label value)))
      :action (when (eq (plist-get evidence :reason) 'epoch)
                "Inspect the Rebuild request row."))
     evidence)))

(defconst org-glance-health--runtime-libraries
  '((org-glance . org-glance-init)
    (org-glance-core . org-glance--batch-worker-command)
    (org-glance-cache . org-glance-cache:path)
    (org-glance-check . org-glance-check:worker)
    (org-glance-config . org-glance-config:current)
    (org-glance-doctor . org-glance-doctor:worker)
    (org-glance-graph . org-glance-graph:directory)
    (org-glance-health . org-glance-health:runtime)
    (org-glance-job . org-glance-job:active)
    (org-glance-material . org-glance-material:preview)
    (org-glance-report . org-glance-report:lines)
    (org-glance-session . org-glance-session:id)
    (org-glance-settings . org-glance-settings:visit)
    (org-glance-view . org-glance-view:display-table)
    (org-glance-status . org-glance-status))
  "Loaded org-glance libraries and the functions identifying their origins.")

(defconst org-glance-health--runtime-apis
  '(org-glance-graph:directory make-org-glance-graph
    org-glance-cache--refresh-stamp org-glance-cache:status-problems
    org-glance-cache:status-history org-glance-cache:retry
    org-glance-job:latest org-glance-job:active-runs org-glance-job:latest-result
    org-glance-job-p org-glance-job-id org-glance-job-cancel-requested
    org-glance-job-attempt org-glance-job-counters org-glance-job-finished
    org-glance-job-kind org-glance-job-log org-glance-job-outcome org-glance-job-phase
    org-glance-job-phases org-glance-job-pid org-glance-job-process org-glance-job-root
    org-glance-job-started org-glance-job-trigger org-glance-job-updated
    org-glance-job:recent org-glance-job:active org-glance-job:request-cancel
    org-glance-material:preview org-glance-session:status
    org-glance-view:display-table org-glance-view:point-context
    org-glance-view:restore-point)
  "Functions required to open and use a fully capable status report.")

(defvar org-glance-health--runtime-snapshot nil
  "Cached loaded libraries and the library selected by the current load path.")

(defun org-glance-health--runtime-root (file)
  "Return the installation or source-checkout directory owning FILE."
  (let* ((directory (file-name-directory (file-truename file)))
         (source-root
          (when (or (string-suffix-p "/src/data/" directory)
                    (string-suffix-p "/src/view/" directory))
            (file-name-directory
             (directory-file-name (file-name-directory (directory-file-name directory)))))))
    (if (and source-root (file-exists-p (expand-file-name "org-glance.el" source-root)))
        source-root
      directory)))

(defun org-glance-health--runtime-sources (&optional refresh)
  "Return observed org-glance paths and origins, rechecking on REFRESH."
  (let* ((snapshot org-glance-health--runtime-snapshot)
         (same-loads (and snapshot (eq load-history (nth 0 snapshot)))))
    (unless (and (not refresh) same-loads (equal load-path (nth 1 snapshot)))
      (let* ((loaded (if same-loads (nth 2 snapshot)
                       (cl-loop for (feature . function) in org-glance-health--runtime-libraries
                                for source = (and (featurep feature) (symbol-file function 'defun))
                                when source collect (cons feature source))))
             (available (locate-library "org-glance"))
             (roots (if same-loads (nth 4 snapshot)
                      (delete-dups (mapcar (lambda (entry)
                                            (org-glance-health--runtime-root (cdr entry)))
                                          loaded)))))
        (setq org-glance-health--runtime-snapshot
              (list load-history (copy-sequence load-path) loaded available roots
                    (and available (org-glance-health--runtime-root available))
                    (append (mapcar (lambda (entry) (format "%s  %s" (car entry) (cdr entry)))
                                    loaded)
                            (when available (list (format "On the load path  %s" available))))))))
    (cddr org-glance-health--runtime-snapshot)))

(defun org-glance-health--runtime-state (sources missing)
  "Return runtime health from SOURCES and MISSING status functions."
  (let ((roots (nth 2 sources)) (available-root (nth 3 sources)))
    (cond ((cdr roots) 'mixed)
          (missing 'missing)
          ((and roots available-root (not (equal (car roots) available-root))) 'restart)
          (t 'ready))))

(defun org-glance-health:runtime-ready-p ()
  "Return non-nil if loaded libraries can provide full status."
  (eq 'ready (org-glance-health--runtime-state
              (org-glance-health--runtime-sources)
              (or (not (boundp 'org-glance-graph:list))
                  (cl-some (lambda (function) (not (fboundp function)))
                           org-glance-health--runtime-apis)))))

(defun org-glance-health:runtime (&optional refresh)
  "Observe loaded org-glance origins and status capabilities.
Check the current load path again when REFRESH is non-nil."
  (let* ((sources (org-glance-health--runtime-sources refresh))
         (loaded (car sources))
         (available (cadr sources))
         (missing (append (cl-remove-if #'fboundp org-glance-health--runtime-apis)
                          (unless (boundp 'org-glance-graph:list) '(org-glance-graph:list))))
         (state (org-glance-health--runtime-state sources missing))
         (action (unless (eq state 'ready)
                   "Restart Emacs with a single org-glance installation on the load path.")))
    (append
     (org-glance-health:observation
      'runtime state
      (pcase state
        ('mixed "Mixed installations")
        ('missing "Status APIs unavailable")
        ('restart "Restart to use package")
        (_ "Ready"))
      :detail (append (nth 4 sources)
               (when missing (list (format "Unavailable APIs  %s"
                                           (mapconcat #'symbol-name missing ", ")))))
      :action action)
     (list :loaded loaded :available available :missing missing))))

(provide 'org-glance-health)
;;; org-glance-health.el ends here
