;;; org-glance-status.el --- Maintenance report -*- lexical-binding: t; -*-

;;; Commentary:
;; Show local jobs and committed diagnostics without opening the graph.

;;; Code:

(require 'cl-lib)
(require 'f)
(require 'org-glance-check)
(require 'org-glance-doctor)
(require 'org-glance-health)
(require 'org-glance-job)
(require 'org-glance-material)
(require 'org-glance-report)
(require 'org-glance-view)

(declare-function org-glance-reindex "org-glance" (&optional directory))
(declare-function org-glance-rebuild-cache "org-glance" (&optional directory))
(declare-function org-glance-migrate "org-glance" (&optional directory))
(declare-function org-glance-migrate-versions "org-glance" (&optional directory))

(defconst org-glance-status--bar-width 8)
(defconst org-glance-status--refresh-seconds 1)
(defconst org-glance-status--sample-seconds 1)
(defconst org-glance-status--slow-seconds 5)

(defconst org-glance-status--health-apis
  '(org-glance-health:runtime org-glance-health:runtime-ready-p
                              org-glance-health:observation org-glance-health:cache org-glance-health:epoch
                              org-glance-health:configuration org-glance-health:scheduler
                              org-glance-health:epoch-file org-glance-health:configuration-file
                              org-glance-health:workspace org-glance-health:transactions org-glance-health:synchronization
                              org-glance-health:trends org-glance-job:status-trends org-glance-job-failed-family
                              org-glance-health:verification org-glance-health:doctor
                              org-glance-health:plugins org-glance-health:attention
                              org-glance-job-check org-glance-job:find-run org-glance-job:start-read-worker
                              org-glance-check:generation org-glance-check:worker org-glance-check:run
                              org-glance-doctor:worker
                              org-glance-cache:status-verification org-glance-cache:proof-entry-current-p
                              org-glance-material:status-workspace org-glance-view:status-workspace
                              org-glance-cache:status-delivery org-glance-cache:status-local-operation-p
                              org-glance-config-file:status-lock org-glance-storage:status-lock org-glance-graph:meta-path
                              org-glance-cache:status-scheduler org-glance-cache:status-source-check
                              org-glance-config:status-observation org-glance-config-file:path
                              org-glance-graph:decode-cache-epoch org-glance-graph--cache-epoch-path)
  "Capabilities required by this status view, including its health helpers.")

(defvar org-glance-status--reports (make-hash-table :test #'equal))
(defvar org-glance-status--timer nil)
(defvar org-glance-status--mode-line-active nil)
(defvar-local org-glance-status--graph nil)
(defvar-local org-glance-status--root nil)
(defvar-local org-glance-status--diagnostics nil)
(defvar-local org-glance-status--diagnostic-stamp nil)
(defvar-local org-glance-status--epoch-file nil)
(defvar-local org-glance-status--configuration-file nil)
(defvar-local org-glance-status--trend-runs nil)
(defvar-local org-glance-status--trends nil)
(defvar-local org-glance-status--check-generation nil)
(defvar-local org-glance-status--rendered nil)

(defconst org-glance-status--spec
  '((title . "org-glance status")
    (columns . (((key . "task") (header . "Task") (type . "text") (sortable . t))
                ((key . "phase") (header . "Phase / issue") (type . "text") (sortable . t))
                ((key . "progress") (header . "Progress") (type . "text"))
                ((key . "timing") (header . "Time / ETA") (type . "text"))
                ((key . "context") (header . "Context") (type . "text"))))
    (actions . (((key . "RET") (command . "inspect") (label . "Inspect"))
                ((key . "C") (command . "check") (label . "Check"))
                ((key . "D") (command . "doctor") (label . "Doctor"))
                ((key . "R") (command . "report") (label . "Report"))
                ((key . "G") (command . "graphs") (label . "Graphs"))
                ((key . "r") (command . "retry") (label . "Retry"))
                ((key . "h") (command . "history") (label . "History"))
                ((key . "l") (command . "log") (label . "Log"))
                ((key . "c") (command . "cancel") (label . "Cancel"))
                ((key . "g") (command . "refresh") (label . "Refresh"))
                ((key . "q") (command . "quit") (label . "Quit"))))))

(defun org-glance-status--short (value width)
  "Render VALUE on one line within WIDTH columns."
  (truncate-string-to-width (replace-regexp-in-string "[[:cntrl:]]+" " " (if (stringp value) value ""))
                            width nil nil "…"))

(defun org-glance-status--duration (seconds)
  "Format elapsed SECONDS for the report."
  (let ((seconds (max 0 (floor seconds))))
    (if (< seconds 60) (format "%ds" seconds)
      (format "%dm%02ds" (/ seconds 60) (% seconds 60)))))

(defun org-glance-status--label (value)
  "Return a human-readable label for VALUE."
  (if value (capitalize (replace-regexp-in-string "-" " " (symbol-name value))) ""))

(defun org-glance-status--estimate (phase)
  "Return (RATE . SECONDS-LEFT) for PHASE with usable count samples."
  (let ((count (plist-get phase :completed))
        (first (plist-get phase :first-count))
        (total (plist-get phase :total))
        (start (plist-get phase :started))
        (update (plist-get phase :updated)))
    (when (and (numberp count) (numberp first) (numberp total) (< first count total)
               start update (>= (- update start) org-glance-status--sample-seconds))
      (let ((rate (/ (float (- count first)) (- update start))))
        (cons rate (/ (- total count) rate))))))

(defun org-glance-status--current-estimate (phase age)
  "Estimate remaining work from PHASE when the latest count's AGE is useful."
  (when (< age org-glance-status--slow-seconds)
    (org-glance-status--estimate phase)))

(defun org-glance-status--progress (phase)
  "Format PHASE's count and progress bar, or indicate ongoing work."
  (let ((done (plist-get phase :completed)) (total (plist-get phase :total)))
    (cond
     ((and (numberp done) (numberp total) (> total 0))
      (let ((full (min org-glance-status--bar-width
                       (floor (* org-glance-status--bar-width done) total))))
        (format "[%s%s] %d/%d" (make-string full ?#)
                (make-string (- org-glance-status--bar-width full) ?-) done total)))
     ((numberp total) (format "%d/%d" (or done 0) total))
     ((and done (> done 0)) (format "%d %s" done (or (plist-get phase :unit) "done")))
     (t "Working…"))))

(defun org-glance-status--percent (phase)
  "Return PHASE's percentage when it has a positive total."
  (let ((done (plist-get phase :completed)) (total (plist-get phase :total)))
    (when (and (numberp done) (numberp total) (> total 0))
      (format " %d%%%%" (min 100 (floor (* 100 done) total))))))

(defun org-glance-status--result-count (job)
  "Describe the main completed work count for JOB."
  (cl-loop for (key . label) in '((:headlines . "headlines") (:families . "families")
                                  (:projected . "families") (:legacy . "legacy roots")
                                  (:notices . "notices") (:sources . "sources"))
           for count = (plist-get (org-glance-job-counters job) key)
           when (and (numberp count) (> count 0)) return (format "%d %s" count label)))

(defun org-glance-status--ownership (root)
  "Describe ROOT's observed session ownership."
  (pcase (org-glance-session:status root)
    (`(owner . ,pid) (format "This Emacs (PID %d)" pid))
    (`(read-only . ,pid)
     (propertize (format "Read-only · Emacs PID %d owns this graph" pid) 'face 'warning))
    (_ "No local session registered")))

(defun org-glance-status--runtime (&optional refresh)
  "Observe the runtime including this view's requirements.
Recheck the available package if REFRESH is non-nil."
  (let* ((missing (cl-remove-if #'fboundp org-glance-status--health-apis))
         (runtime (when (fboundp 'org-glance-health:runtime) (org-glance-health:runtime refresh))))
    (if (and missing (or (not runtime) (eq (plist-get runtime :state) 'ready)))
        (list :key 'runtime :state 'missing :summary "Status APIs unavailable"
              :action "Restart Emacs with a single org-glance installation on the load path."
              :detail (append (plist-get runtime :detail)
                              (list (format "Unavailable APIs  %s"
                                            (mapconcat #'symbol-name missing ", ")))))
      runtime)))

(defun org-glance-status--require-runtime ()
  "Require a coherent runtime before using status backing services."
  (let ((runtime (org-glance-status--runtime)))
    (unless (eq (plist-get runtime :state) 'ready)
      (user-error "%s" (plist-get runtime :action)))))

(defun org-glance-status--graph-for-root (root)
  "Return a known graph or a passive graph object for ROOT."
  (or (gethash root org-glance-graph:list)
      (and (equal root org-glance-status--root) org-glance-status--graph)
      (make-org-glance-graph :directory root)))

(defun org-glance-status--row (id task phase progress time context &optional subject)
  "Build a table row for ID with TASK, PHASE, PROGRESS, TIME and CONTEXT.
Retain SUBJECT for actions on the row."
  `((id . ,id) (subject . ,subject)
    (cells . ((task . ,(org-glance-status--short task 19))
              (phase . ,(org-glance-status--short phase 24))
              (progress . ,(org-glance-status--short progress 23))
              (timing . ,(org-glance-status--short time 15))
              (context . ,(org-glance-status--short context 19))))))

(defun org-glance-status--health-row (observation label &optional context)
  "Build a health row for OBSERVATION with LABEL and CONTEXT."
  (let ((key (plist-get observation :key)))
    (org-glance-status--row (if (eq key 'cache) "cache" (format "health:%s" key))
                            label (plist-get observation :summary) nil nil
                            (or context (plist-get observation :context)
                                (when (plist-get observation :action) "RET for next step"))
                            observation)))

(defun org-glance-status--job-row (job)
  "Return JOB's live or completed table row."
  (let* ((phase (org-glance-job-phase job))
         (finish (org-glance-job-finished job))
         (cancelling (org-glance-job-cancel-requested job))
         (now (or finish (float-time)))
         (age (- now (org-glance-job-updated job)))
         (phase-age (- now (or (plist-get phase :updated) (org-glance-job-started job))))
         (estimate (unless cancelling (org-glance-status--current-estimate phase phase-age))))
    (org-glance-status--row
     (format "job:%d" (org-glance-job-id job))
     (org-glance-status--label (org-glance-job-kind job))
     (cond (finish (org-glance-status--label (org-glance-job-outcome job)))
           (cancelling "Cancelling")
           (t (or (plist-get phase :name) "Starting")))
     (if finish (org-glance-status--result-count job) (org-glance-status--progress phase))
     (if estimate (format "%.1f/s · ~%s" (car estimate) (org-glance-status--duration (cdr estimate)))
       (org-glance-status--duration (- now (org-glance-job-started job))))
     (cond ((and (not finish) (>= age org-glance-status--slow-seconds))
            (format "Quiet %s" (org-glance-status--duration age)))
           ((and (not finish) (plist-get phase :total) (>= phase-age org-glance-status--slow-seconds))
            (format "Last count %s" (org-glance-status--duration phase-age)))
           ((plist-get phase :family))
           ((plist-get phase :item))
           (t (org-glance-status--label (org-glance-job-trigger job))))
     job)))

(defun org-glance-status--refill (&optional buffer)
  "Refresh BUFFER's maintenance table and restore its selected cell."
  (with-current-buffer (or buffer (current-buffer))
    (let* ((runtime (org-glance-status--runtime))
           (ready (eq (plist-get runtime :state) 'ready))
           (point (and (fboundp 'org-glance-view:point-context)
                       (org-glance-view:point-context)))
           (root org-glance-status--root)
           (runtime-row (org-glance-status--health-row runtime "Runtime"
                                                       (unless ready "Restart Emacs")))
           (rows (if ready
                     (append (org-glance-status--maintenance-rows root) (list runtime-row))
                   (list runtime-row))))
      (setq header-line-format (and ready (org-glance-status--ownership root)))
      (unless (equal rows org-glance-status--rendered)
        (setq org-glance-status--rendered rows)
        (table-view-set-rows (current-buffer) rows)
        (table-view-apply-sort)
        (when (and point (fboundp 'org-glance-view:restore-point))
          (apply #'org-glance-view:restore-point point))))))

(defun org-glance-status--maintenance-rows (root)
  "Return ROOT's current maintenance rows using the coherent runtime."
  (let* ((graph (setq org-glance-status--graph (org-glance-status--graph-for-root root)))
         (local (org-glance-cache:status-local-operation-p graph))
         (org-glance-cache--staging-path nil)
         (stamp (org-glance-cache--refresh-stamp graph))
         (now (float-time))
         (active (org-glance-job:active-runs root))
         (last (org-glance-job:latest-result root)))
    (unless (and org-glance-status--diagnostics
                 (not (eq (plist-get org-glance-status--diagnostics :state) 'unavailable))
                 (equal stamp org-glance-status--diagnostic-stamp))
      (setq org-glance-status--diagnostics (org-glance-cache:status-problems graph)
            org-glance-status--diagnostic-stamp stamp))
    (let ((issues (plist-get org-glance-status--diagnostics :families)))
      (let* ((health (org-glance-status--health-rows graph stamp now local))
             (attention (org-glance-health:attention (mapcar (lambda (row) (alist-get 'subject row)) health))))
        (append
         (mapcar #'org-glance-status--job-row active)
         (list (org-glance-status--health-row attention "Health summary"))
         health
         (cl-loop for issue in issues for (id title reason) = issue
                  collect (org-glance-status--row (concat "family:" id) title reason nil nil id issue))
         (when (plist-get org-glance-status--diagnostics :truncated)
           (list (org-glance-status--row "more" "Problems" "Additional families" nil nil nil)))
         (when last (list (org-glance-status--job-row last))))))))

(defun org-glance-status--health-rows (graph stamp now local)
  "Return GRAPH's passive observations from STAMP as of NOW.
LOCAL records whether the current Emacs has active cache maintenance."
  (let* ((cache org-glance-status--diagnostics)
         (root (org-glance-graph:directory graph))
         (scheduler (org-glance-cache:status-scheduler graph now))
         (owner (plist-get scheduler :owner))
         (session (org-glance-status--ownership root))
         (material (org-glance-material:status-workspace root))
         (delivery (org-glance-cache:status-delivery graph))
         (source-check (org-glance-cache:status-source-check graph stamp))
         (source-observed-at source-check)
         verification doctor statistics)
    (setq org-glance-status--epoch-file
          (org-glance-health:epoch-file (org-glance-graph--cache-epoch-path graph)
                                        org-glance-status--epoch-file)
          org-glance-status--configuration-file
          (org-glance-health:configuration-file (org-glance-config-file:path root)
                                                org-glance-status--configuration-file))
    (pcase-let* ((`(,check . ,checked) (org-glance-status--read-result root stamp 'check))
                 (`(,exam . ,examined) (org-glance-status--read-result root stamp 'doctor))
                 (scoped (when-let* ((state (plist-get exam :verification-state)))
                           (plist-put (copy-sequence exam) :state
                                      (if (eq (plist-get exam :state) 'changed) 'changed state)))))
      (setq verification (if (and scoped examined
                                  (or (not check) (and checked (<= checked examined))))
                             (org-glance-health:verification scoped examined t)
                           (org-glance-health:verification check checked))
            doctor (org-glance-health:doctor exam examined)
            statistics (org-glance-health:doctor exam examined :statistics t))
      (dolist (evidence (list (cons check checked) (cons scoped examined)))
        (let ((state (plist-get (car evidence) :state))
              (at (cdr evidence)))
          (when (and at (memq state '(current stale))
                     (or (not source-observed-at) (<= source-observed-at at)))
            (setq source-observed-at at source-check (and (eq state 'current) at))))))
    (list
     (org-glance-status--health-row
      (org-glance-health:cache cache source-check now)
      "Cache")
     (org-glance-status--health-row verification "Verification"
                                    (when-let* ((checked (plist-get verification :checked-at)))
                                      (format-time-string "%m-%d %H:%M" checked)))
     (org-glance-status--health-row doctor "Doctor findings"
                                    (when-let* ((checked (plist-get doctor :checked-at)))
                                      (format-time-string "%m-%d %H:%M" checked)))
     (org-glance-status--health-row (org-glance-health:epoch org-glance-status--epoch-file cache)
                                    "Rebuild request")
     (org-glance-status--health-row
      (org-glance-health:configuration (org-glance-config:status-observation graph)
                                       org-glance-status--configuration-file cache)
      "Configuration")
     (org-glance-status--health-row (org-glance-health:scheduler scheduler) "Scheduler")
     (org-glance-status--health-row
      (org-glance-health:workspace :material material :views (org-glance-view:status-workspace root))
      "Workspace")
     (org-glance-status--health-row
      (org-glance-health:transactions
       :material material :local local :scheduler scheduler
       :settings-lock (org-glance-config-file:status-lock root)
       :schema-lock (org-glance-storage:status-lock (org-glance-graph:meta-path graph)))
      "Transactions")
     (org-glance-status--health-row
      (org-glance-health:synchronization delivery)
      (if (eq (plist-get delivery :mode) 'change-log) "Change-log pilot" "EXTERNAL sync")
      (when-let* ((observed (plist-get delivery :observed-at)))
        (format-time-string "%m-%d %H:%M" observed)))
     (org-glance-status--health-row
      (org-glance-health:observation 'session (or (car owner) 'unregistered)
                                     (pcase (car owner)
                                       ('owner "This Emacs")
                                       ('read-only "Read-only")
                                       (_ "Unregistered"))
                                     :detail (list session))
      "Session" (when owner (format "PID %d" (cdr owner))))
     (org-glance-status--health-row (org-glance-health:plugins root) "Plugins")
     (org-glance-status--health-row statistics "Statistics")
     (org-glance-status--health-row (org-glance-status--trends root) "Recent work"))))

(defun org-glance-status--trends (root)
  "Describe ROOT's retained runs, reusing an unchanged history."
  (let ((runs (org-glance-job:recent root)))
    (unless (and org-glance-status--trends (eq runs org-glance-status--trend-runs))
      (setq org-glance-status--trends (org-glance-health:trends (org-glance-job:status-trends root))
            org-glance-status--trend-runs runs))
    org-glance-status--trends))

(defun org-glance-status--generation (stamp)
  "Return the current report's check generation for committed STAMP."
  (let ((identity (cons stamp (plist-get org-glance-status--epoch-file :identity))))
    (unless (equal identity (car org-glance-status--check-generation))
      (setq org-glance-status--check-generation
            (cons identity (org-glance-check:generation stamp org-glance-status--epoch-file))))
    (cdr org-glance-status--check-generation)))

(defun org-glance-status--read-result (root stamp kind)
  "Return ROOT's active or latest result and time for KIND against STAMP."
  (let* ((job (org-glance-job:find-run root kind))
         (result (and job (org-glance-job-check job)))
         (checked (and job (org-glance-job-finished job))))
    (cons
     (cond ((not job) nil)
           ((not checked) (list :state 'running))
           ((not (eq (org-glance-job-outcome job) 'complete))
            (list :state (org-glance-job-outcome job)))
           ((not (equal (plist-get result :generation)
                        (org-glance-status--generation stamp)))
            (plist-put (copy-sequence result) :state 'changed))
           (t result))
     checked)))

(defun org-glance-status--show-text (title lines)
  "Display LINES in a read-only buffer named TITLE."
  (let ((buffer (get-buffer-create title)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (string-join lines "\n") "\n")
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buffer)))

(defun org-glance-status--phase-detail (phase now)
  "Describe PHASE's duration, work and context as of NOW."
  (let ((done (plist-get phase :completed))
        (total (plist-get phase :total))
        (unit (plist-get phase :unit)))
    (string-join
     (delq nil
           (list (plist-get phase :name)
                 (org-glance-status--duration (- (or (plist-get phase :finished) now)
                                                 (plist-get phase :started)))
                 (when done
                   (string-join (delq nil (list (if total (format "%d/%d" done total)
                                                 (number-to-string done))
                                               unit)) " "))
                 (plist-get phase :family)
                 (or (plist-get phase :event) (plist-get phase :item))))
     " · ")))

(defun org-glance-status--inspect (_id row)
  "Display the full details for ROW."
  (let ((subject (alist-get 'subject row))
        (now (float-time)))
    (when (and subject (not (eq (car-safe subject) :key)))
      (org-glance-status--require-runtime))
    (cond
     ((eq (car-safe subject) :key)
      (org-glance-status--show-text
       "*org-glance health details*"
       (delq nil (append (list (plist-get subject :summary) (plist-get subject :action))
                         (plist-get subject :detail)))))
     ((and subject (org-glance-job-p subject))
      (let* ((end (org-glance-job-finished subject))
             (live (org-glance-job-phase subject))
             (phase-age (- now (or (plist-get live :updated) (org-glance-job-started subject))))
             (cancelling (org-glance-job-cancel-requested subject))
             (estimate (unless cancelling (org-glance-status--current-estimate live phase-age))))
        (org-glance-status--show-text
         "*org-glance run details*"
         (append
          (list (org-glance-status--label (org-glance-job-kind subject))
                (org-glance-job-root subject)
                (format "Trigger %s · attempt %d · PID %s"
                        (org-glance-status--label (org-glance-job-trigger subject))
                        (org-glance-job-attempt subject) (or (org-glance-job-pid subject) "unknown"))
                (format "%s · started %s · elapsed %s"
                        (org-glance-status--label
                         (or (org-glance-job-outcome subject) (if cancelling 'cancelling 'running)))
                        (format-time-string "%F %T" (org-glance-job-started subject))
                        (org-glance-status--duration (- (or end now) (org-glance-job-started subject)))))
          (unless end
            (list (format "Last heartbeat %s ago"
                          (org-glance-status--duration (- now (org-glance-job-updated subject))))
                  (format "Last phase update %s ago"
                          (org-glance-status--duration phase-age))))
          (when estimate
            (list (format "%.1f %s/s · estimated %s left"
                          (car estimate) (or (plist-get live :unit) "items")
                          (org-glance-status--duration (cdr estimate)))))
          (when-let* ((family (org-glance-job-failed-family subject)))
            (list (format "Failure while processing  %s" family)))
          (cl-loop for (key value) on (org-glance-job-counters subject) by #'cddr
                   collect (format "%s  %s" (capitalize (replace-regexp-in-string
                                                          "-" " " (substring (symbol-name key) 1))) value))
          (cons "" (cl-loop for phase in (append (reverse (org-glance-job-phases subject))
                                                (and live (list live)))
                            collect (org-glance-status--phase-detail phase now)))))))
     (subject
      (org-glance-status--show-text "*org-glance family details*"
                                   (list (nth 1 subject) (car subject) (nth 2 subject))))
     (t (user-error "Select a maintenance run or family")))))

(defun org-glance-status--history (_id row)
  "Show committed family History for ROW, or list recent maintenance runs."
  (org-glance-status--require-runtime)
  (let* ((graph org-glance-status--graph)
         (root (org-glance-graph:directory graph))
         (subject (alist-get 'subject row)))
    (if (and subject (not (eq (car-safe subject) :key)) (not (org-glance-job-p subject)))
        (let* ((id (car subject))
               (history (org-glance-cache:status-history graph id)))
          (unless (eq (plist-get history :state) 'available)
            (user-error "The committed history is unavailable"))
          (table-view-display
           "*org-glance family history*"
           `((title . ,(format "History · %s" id))
             (columns . (((key . "event") (header . "Event") (type . "text"))
                         ((key . "kind") (header . "Kind") (type . "text"))
                         ((key . "payload") (header . "Payload") (type . "text"))
                         ((key . "created") (header . "Created") (type . "text"))))
             (actions . (((key . "RET") (command . "preview") (label . "Preview verified snapshot"))))
             (rows . ,(cl-loop for (event kind payload created) in (plist-get history :value)
                               collect `((id . ,event) (cells . ((event . ,event) (kind . ,kind)
                                                               (payload . ,payload) (created . ,created)))))))
           (list (cons "preview" (lambda (event _row)
                                   (org-glance-status--require-runtime)
                                   (unless event (user-error "Select an event"))
                                   (pop-to-buffer (org-glance-material:preview graph id event)))))))
      (table-view-display
       "*org-glance recent maintenance*"
       (append `((title . "org-glance recent maintenance")
                 (subtitle . ,root) (rows . ,(mapcar #'org-glance-status--job-row
                                                    (org-glance-job:recent root))))
               (cl-remove-if (lambda (entry) (memq (car entry) '(title actions))) org-glance-status--spec)
               '((actions . (((key . "RET") (command . "inspect") (label . "Inspect"))
                             ((key . "l") (command . "log") (label . "Log"))))))
       '(("inspect" . org-glance-status--inspect) ("log" . org-glance-status--log))))))

(defun org-glance-status--read-kind (subject)
  "Return the read-only run kind identified by a health SUBJECT."
  (when (eq (car-safe subject) :key)
    (pcase (plist-get subject :key)
      ('verification 'check)
      ((or 'doctor 'statistics) 'doctor))))

(defun org-glance-status--row-job (root subject &optional active-only)
  "Return ROOT's job for SUBJECT, limiting to active jobs if ACTIVE-ONLY."
  (cond ((org-glance-job-p subject) subject)
        ((org-glance-status--read-kind subject)
         (org-glance-job:find-run root (or (plist-get subject :source)
                                          (org-glance-status--read-kind subject))
                                  active-only))
        ((not subject)
         (or (org-glance-job:active root) (unless active-only (org-glance-job:latest-result root))))
        ((and (not active-only) (eq (car-safe subject) :key))
         (or (org-glance-job:active root) (org-glance-job:latest-result root)))))

(defun org-glance-status--log (_id row)
  "Visit the diagnostics log for ROW or the latest active run."
  (org-glance-status--require-runtime)
  (let* ((root org-glance-status--root)
         (subject (alist-get 'subject row))
         (job (org-glance-status--row-job root subject))
         (log (and (org-glance-job-p job) (org-glance-job-log job))))
    (unless (buffer-live-p log) (user-error "The run's log is unavailable"))
    (pop-to-buffer log)))

(defun org-glance-status--cancel (_id row)
  "Request that ROW's worker or the active worker stop at a checkpoint."
  (org-glance-status--require-runtime)
  (let* ((root org-glance-status--root)
         (job (org-glance-status--row-job root (alist-get 'subject row) t)))
    (unless (and (org-glance-job-p job)
                 (org-glance-job:request-cancel (org-glance-job-process job)))
      (user-error "Select an active maintenance worker"))
    (org-glance-status--refill)
    (message "org-glance: stopping maintenance at the next checkpoint")))

(defun org-glance-status--retry (_id row)
  "Retry ROW's maintenance operation or request a complete reconciliation."
  (org-glance-status--require-runtime)
  (let* ((root org-glance-status--root)
         (subject (alist-get 'subject row))
         (kind (if (org-glance-job-p subject) (org-glance-job-kind subject)
                 (org-glance-status--read-kind subject)))
         (function (pcase kind
                     ('reindex #'org-glance-reindex)
                     ('rebuild #'org-glance-rebuild-cache)
                     ('migration #'org-glance-migrate)
                     ('version-migration #'org-glance-migrate-versions)
                     ('check #'org-glance-status-check)
                     ('doctor #'org-glance-doctor)
                     (_ #'org-glance-cache:retry))))
    (when (and (eq (car-safe subject) :key)
               (memq (plist-get subject :key) '(attention plugins)))
      (user-error "Inspect the selected health row for next steps"))
    (unless (fboundp function)
      (user-error "Load org-glance before retrying this operation"))
    (let ((result (funcall function root)))
      (when (and (eq function #'org-glance-cache:retry) (not (processp result)))
        (user-error "Reconciliation could not start; check for active maintenance")))
    (org-glance-status--refill)))

(defun org-glance-status--refresh (_id _row)
  "Reread the committed status and refresh the table."
  (setq org-glance-status--diagnostics nil
        org-glance-status--epoch-file nil
        org-glance-status--configuration-file nil)
  (org-glance-status--runtime t)
  (org-glance-status--refill))

(defun org-glance-status--quit (_id _row)
  "Close the maintenance report window."
  (quit-window t))

(defun org-glance-status--current-root (directory)
  "Return canonical DIRECTORY or the graph root at point."
  (let ((context (or org-glance-status--graph (bound-and-true-p org-glance-view--graph))))
    (f-full (file-truename (or directory org-glance-status--root
                              (and context (fboundp 'org-glance-graph:directory)
                                   (org-glance-graph:directory context))
                              org-glance-directory)))))

;;;###autoload
(defun org-glance-status-check (&optional directory)
  "Verify DIRECTORY in a cancellable read-only worker and return its process."
  (interactive)
  (org-glance-status--require-runtime)
  (let* ((root (org-glance-status--current-root directory))
         (process (org-glance-job:start-read-worker root 'check #'org-glance-check:worker)))
    (when (called-interactively-p 'interactive) (org-glance-status root))
    process))

(defun org-glance-status--check (_id _row)
  "Start or follow the read-only check of the report's graph."
  (org-glance-status-check org-glance-status--root)
  (org-glance-status--refill))

;;;###autoload
(defun org-glance-doctor (&optional directory)
  "Inspect DIRECTORY's actual immutable sources in a read-only worker."
  (interactive)
  (org-glance-status--require-runtime)
  (let* ((root (org-glance-status--current-root directory))
         (process (org-glance-job:start-read-worker root 'doctor #'org-glance-doctor:worker)))
    (when (called-interactively-p 'interactive) (org-glance-status root))
    process))

(defun org-glance-status--doctor (_id _row)
  "Start or follow Doctor for the report's graph."
  (org-glance-doctor org-glance-status--root)
  (org-glance-status--refill))

(defun org-glance-status--graphs (_id _row)
  "Display registered graphs and their already observed status."
  (org-glance-status--require-runtime)
  (table-view-display
   "*org-glance graphs*"
   `((title . "Registered Org Glance graphs")
     (columns . (((key . "graph") (header . "Graph") (type . "text"))
                 ((key . "owner") (header . "Session") (type . "text"))
                 ((key . "job") (header . "Active job") (type . "text"))
                 ((key . "summary") (header . "Last dashboard summary") (type . "text"))))
     (actions . (((key . "RET") (command . "open") (label . "Open status"))))
     (rows . ,(cl-loop for root in (sort (hash-table-keys org-glance-graph:list) #'string<)
                       for buffer = (gethash root org-glance-status--reports)
                       for rows = (and (buffer-live-p buffer)
                                       (buffer-local-value 'org-glance-status--rendered buffer))
                       for summary = (cl-find "health:attention" rows :key (lambda (row) (alist-get 'id row))
                                              :test #'equal)
                       for job = (org-glance-job:active root)
                       collect `((id . ,root) (cells . ((graph . ,(abbreviate-file-name root))
                                                        (owner . ,(org-glance-status--ownership root))
                                                        (job . ,(when job (org-glance-status--label (org-glance-job-kind job))))
                                                        (summary . ,(or (alist-get 'phase (alist-get 'cells summary))
                                                                        "Unobserved"))))))))
   (list (cons "open" (lambda (root _row) (org-glance-status root))))))

;;;###autoload
(defun org-glance-status-report (&optional directory)
  "Open a redacted support report for DIRECTORY in a read-only buffer."
  (interactive)
  (let* ((root (org-glance-status--current-root directory))
         (runtime (org-glance-status--runtime))
         (lines
          (with-temp-buffer
            (setq default-directory (file-name-as-directory root)
                  org-glance-status--root root)
            (let* ((ready (eq (plist-get runtime :state) 'ready))
                   (rows (when ready (org-glance-status--maintenance-rows root)))
                   (observations
                    (cons runtime
                          (cl-loop for row in rows
                                   for subject = (alist-get 'subject row)
                                   when (eq (car-safe subject) :key) collect subject))))
              (org-glance-report:lines :observations observations
                                        :cache org-glance-status--diagnostics
                                        :jobs (when ready (org-glance-job:recent root))))))
         (buffer (org-glance-status--show-text "*org-glance status report*"
                                               (mapcar #'substring-no-properties lines))))
    (with-current-buffer buffer (setq default-directory (file-name-as-directory temporary-file-directory)))
    buffer))

(defun org-glance-status--report (_id _row)
  "Display a redacted support report for the selected graph."
  (org-glance-status-report org-glance-status--root))

(defun org-glance-status--mode-line ()
  "Return a clickable indicator for the newest local maintenance run."
  (when-let* ((latest (and (fboundp 'org-glance-job:latest) (org-glance-job:latest)))
              ((cl-every #'fboundp org-glance-status--health-apis))
              ((org-glance-health:runtime-ready-p)))
    (let* ((preferred (or org-glance-status--graph (bound-and-true-p org-glance-view--graph)
                          org-glance-graph))
           (job (or (and preferred (org-glance-job:active (org-glance-graph:directory preferred)))
                    latest)))
      (let* ((phase (org-glance-job-phase job))
             (root (org-glance-job-root job))
             (map (make-sparse-keymap))
             (quiet (>= (- (float-time) (org-glance-job-updated job))
                        org-glance-status--slow-seconds)))
        (define-key map [mode-line mouse-1] (lambda () (interactive) (org-glance-status root)))
        (propertize (format " Glance %s %s%s%s "
                            (org-glance-status--short
                             (if (org-glance-job-cancel-requested job) "Cancelling"
                               (or (plist-get phase :name) "Starting")) 18)
                            (org-glance-status--progress phase) (or (org-glance-status--percent phase) "")
                            (if quiet " · quiet" ""))
                    'help-echo "mouse-1: open org-glance status"
                    'mouse-face 'mode-line-highlight 'local-map map 'keymap map)))))

(defun org-glance-status--tick ()
  "Refresh visible maintenance tables and their mode-line indicator."
  (maphash (lambda (root buffer)
             (cond ((not (buffer-live-p buffer)) (remhash root org-glance-status--reports))
                   ((get-buffer-window buffer t) (org-glance-status--refill buffer))))
           org-glance-status--reports)
  (let ((active (and (fboundp 'org-glance-job:latest) (org-glance-job:latest))))
    (when (or active org-glance-status--mode-line-active) (force-mode-line-update t))
    (setq org-glance-status--mode-line-active active)))

;;;###autoload
(defun org-glance-status (&optional directory)
  "Open the live maintenance report for DIRECTORY without opening its graph."
  (interactive)
  (let* ((runtime (org-glance-status--runtime t))
         (ready (eq (plist-get runtime :state) 'ready))
         (root (org-glance-status--current-root directory))
         (buffer (gethash root org-glance-status--reports)))
    (if (buffer-live-p buffer)
        (progn (switch-to-buffer buffer) (org-glance-status--refill buffer))
      (let ((name (format "*org-glance status:%s*" (abbreviate-file-name root)))
            (spec (cons (cons 'subtitle root) org-glance-status--spec))
            (commands
             '(("inspect" . org-glance-status--inspect) ("history" . org-glance-status--history)
               ("log" . org-glance-status--log) ("cancel" . org-glance-status--cancel)
               ("check" . org-glance-status--check) ("report" . org-glance-status--report)
               ("doctor" . org-glance-status--doctor) ("graphs" . org-glance-status--graphs)
               ("retry" . org-glance-status--retry) ("refresh" . org-glance-status--refresh)
               ("quit" . org-glance-status--quit)))
            (fill (lambda (target)
                    (with-current-buffer target
                      (setq org-glance-status--root root
                            default-directory (file-name-as-directory root))
                      (org-glance-status--refill target)))))
        (setq buffer (if ready
                         (org-glance-view:display-table
                          (org-glance-status--graph-for-root root) name spec commands fill)
                       (table-view-display name spec commands fill))))
      (puthash root buffer org-glance-status--reports))
    buffer))

(add-to-list 'global-mode-string '(:eval (org-glance-status--mode-line)) t)
(unless (or noninteractive (timerp org-glance-status--timer))
  (setq org-glance-status--timer
        (run-with-timer org-glance-status--refresh-seconds org-glance-status--refresh-seconds
                        #'org-glance-status--tick)))

(provide 'org-glance-status)
;;; org-glance-status.el ends here
