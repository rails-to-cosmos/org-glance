;;; org-glance-health.el --- Passive health observations -*- lexical-binding: t; -*-

;;; Commentary:
;; Collect health evidence without opening a graph or loading its libraries.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(cl-defun org-glance-health:observation (key state summary &key detail action)
  "Describe health item KEY in STATE with SUMMARY, DETAIL and ACTION."
  (list :key key :state state :summary summary :detail detail :action action))

(defconst org-glance-health--runtime-libraries
  '((org-glance . org-glance-init)
    (org-glance-core . org-glance--batch-worker-command)
    (org-glance-cache . org-glance-cache:path)
    (org-glance-config . org-glance-config:current)
    (org-glance-graph . org-glance-graph:directory)
    (org-glance-job . org-glance-job:active)
    (org-glance-material . org-glance-material:preview)
    (org-glance-session . org-glance-session:id)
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
