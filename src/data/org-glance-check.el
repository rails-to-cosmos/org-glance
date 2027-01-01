;;; org-glance-check.el --- Read-only graph verification -*- lexical-binding: t; -*-

;;; Commentary:
;; Verify committed evidence in a batch worker using a passive graph object.

;;; Code:

(require 'cl-lib)
(require 'org-glance-cache)
(require 'org-glance-health)
(require 'org-glance-job)

(defun org-glance-check:generation (stamp marker)
  "Identify the observed cache STAMP and rebuild MARKER."
  (secure-hash 'sha256 (prin1-to-string (list stamp (plist-get marker :identity)))))

(defun org-glance-check--inventory (graph proof)
  "Compare GRAPH's source directories with the committed PROOF."
  (let* ((roots (mapcar #'directory-file-name (org-glance-graph:data-paths graph)))
         (total (length proof)))
    (if (not (cl-every (lambda (root) (assoc root proof)) roots))
        'unavailable
      (org-glance-job:report :phase "Checking source inventory" :completed 0
                             :total total :unit "directories")
      (cl-loop for entry in proof
               for done from 1
               for path = (car entry)
               unless (and (stringp path) (file-name-absolute-p path)
                           (not (file-remote-p path))
                           (cl-some (lambda (root)
                                      (or (equal path root) (file-in-directory-p path root)))
                                    roots))
               return 'unavailable
               unless (org-glance-cache:proof-entry-current-p entry)
               return 'stale
               do (org-glance-job:sample done total :phase "Checking source inventory"
                                          :unit "directories")
               finally return 'current))))

(cl-defun org-glance-check:observe (graph &key query inspect)
  "Verify GRAPH's projection, inventory and rebuild receipt.
Run QUERY on the committed cache and pass its result to INSPECT with GRAPH."
  (org-glance-job:report :phase "Reading committed evidence")
  (org-glance-job:checkpoint)
  (let* ((stamp (org-glance-cache--refresh-stamp graph))
         (path (org-glance-graph--cache-epoch-path graph))
         (marker (org-glance-health:epoch-file path nil))
         (receipt (org-glance-cache:status-verification graph query))
         (cache (plist-get receipt :state))
         (evidence (plist-get receipt :value))
         (projection (or (plist-get evidence :projection) 'unavailable))
         (inventory (if (eq cache 'available)
                        (org-glance-check--inventory graph (plist-get evidence :proof))
                      'unavailable))
         (epoch (plist-get (org-glance-health:epoch
                            marker (list :state cache :applied-epoch (plist-get evidence :applied-epoch)))
                           :state))
         (extra (when inspect (funcall inspect graph (plist-get evidence :extra))))
         (scoped
          (cond
           ((or (eq (plist-get extra :state) 'changed)
                (not (equal stamp (org-glance-cache--refresh-stamp graph)))
                (not (equal marker (org-glance-health:epoch-file path marker)))) 'changed)
           ((or (eq inventory 'stale) (eq projection 'stale)
                (memq epoch '(pending marker-missing invalid))) 'stale)
           ((and (eq inventory 'current) (eq projection 'coherent)
                 (memq epoch '(applied none))) 'current)
           (t 'unavailable)))
         (state
          (cond ((not inspect) scoped)
                ((eq scoped 'changed) 'changed)
                ((or (eq scoped 'stale) (eq (plist-get extra :state) 'stale)) 'stale)
                ((eq (plist-get extra :state) 'current) scoped)
                (t 'unavailable))))
    (org-glance-job:checkpoint)
    (append (list :state state :cache cache :inventory inventory :projection projection :epoch epoch
                  :generation (org-glance-check:generation stamp marker))
            (when inspect (list :verification-state scoped))
            (cl-loop for (key value) on extra by #'cddr
                     unless (eq key :state) append (list key value)))))

(defun org-glance-check:worker (root ticket)
  "Verify ROOT in batch, polling TICKET and emitting a structured result."
  (org-glance-check:run root ticket #'org-glance-check:observe))

(defun org-glance-check:run (root ticket observe)
  "Run OBSERVE on a passive ROOT and poll TICKET for cancellation."
  (let ((org-glance-job--reporter #'org-glance-job:write)
        (org-glance-job--checkpoint-function #'org-glance-cache--check-cancel)
        (org-glance-cache--worker-ticket ticket))
    (condition-case nil
        (let ((result (funcall observe (make-org-glance-graph :directory root))))
          (org-glance-job:report
           :check (cl-loop for (key value) on result by #'cddr
                           append (list key (if (symbolp value) (symbol-name value) value))))
          (message "Org Glance verification finished: %s" (plist-get result :state)))
      (quit (kill-emacs org-glance-job--cancelled-exit)))))

(provide 'org-glance-check)
;;; org-glance-check.el ends here
