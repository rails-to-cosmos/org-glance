;; -*- lexical-binding: t -*-

;;; org-glance-view.el --- shared coherence for graph views

;;; Commentary:
;; Both halves of view coherence (invariant 10): PUSH flag-stale, PULL refresh.

;;; Code:

(require 'cl-lib)
(require 'dash)
(require 'org-glance-core)
(require 'table-view)
(require 'org-glance-utils)
(require 'org-glance-graph)
(require 'org-glance-cache)

(declare-function org-glance-settings:status-draft-p "org-glance-settings" (buffer root))

(defconst org-glance-view--progress-interval 0.1)
(defconst org-glance-view:picker-gc-threshold-bytes (* 64 1024 1024))
(defconst org-glance-view:state-message-format "State: %s")
(defconst org-glance-view:no-state-label "(none)")
(defconst org-glance-view:title-prompt "Title: ")

(defvar-local org-glance-view--graph nil
  "The graph this buffer is a view of; its presence marks an org-glance view.")

(defvar-local org-glance-view--stale nil
  "Non-nil when this view is behind the store (the `glance:stale' lighter).")

(defvar-local org-glance-view--pending-changes nil
  "Committed ids awaiting refresh, or `:structural'.")

(defvar-local org-glance-view--stale-fn nil
  "Nullary predicate of the current view: non-nil when it is behind the store.")

(defvar-local org-glance-view--reload-fn nil
  "Nullary thunk of the current view: re-fill it from the graph.")

(defvar-local org-glance-view--mtime nil
  "Store mtime snapshot taken at this view's last fill (its freshness anchor).")

(cl-defun org-glance-view:snapshot-mtime (path)
  "Record PATH's mtime as the current view's freshness anchor."
  (setq-local org-glance-view--mtime (org-glance--file-mtime path)))

(cl-defun org-glance-view:stale-vs-file? (path)
  "Non-nil when the view's fill predates PATH's last change.
A missing snapshot or PATH counts as stale (invariant 10)."
  (let ((mtime (org-glance--file-mtime path)))
    (or (null org-glance-view--mtime)
        (null mtime)
        (time-less-p org-glance-view--mtime mtime))))

(defun org-glance-view:picker-case-key ()
  "Return the case tables used to derive current picker labels."
  (let ((table (current-case-table)))
    (list table (char-table-extra-slot table 0) (char-table-extra-slot table 1)
          (char-table-extra-slot table 2))))

(cl-defun org-glance-view:picker-projection (graph kind build &key key)
  "Build GRAPH choices with BUILD and report slow metadata reads.
Reuse choices for KIND and KEY when KIND is non-nil.  Clear the progress
bar before returning or propagating an error or quit."
  (let* ((next (+ (float-time) org-glance-view--progress-interval))
         (shown nil)
         (org-glance-cache:projection-progress
          (unless (or noninteractive inhibit-message)
            (lambda (group done total)
              (let ((now (float-time)))
                (when (>= now next)
                  (setq next (+ now org-glance-view--progress-interval))
                  (let ((filled (/ (* 12 done) total))
                        (message-log-max nil))
                    (setq shown
                          (message "Reading %s [%s%s] %d%%" group
                                   (make-string filled ?#) (make-string (- 12 filled) ?-)
                                   (/ (* 100 done) total))))))))))
    (unwind-protect
        (if kind
            (org-glance-cache:picker-projection graph kind build :key key)
          (funcall build (org-glance-cache:headlines graph)))
      (when (and shown (equal shown (current-message)))
        (message nil)))))

(cl-defun org-glance-view:completing-read-tag (&optional (prompt "Tag (empty for all): "))
  "Prompt with PROMPT for a tag from the graph's headlines; empty input = nil."
  (org-glance-ensure-init)
  (let* ((tags (let* ((gc-cons-threshold
                       (max gc-cons-threshold org-glance-view:picker-gc-threshold-bytes))
                      (build (lambda (rows) (org-glance-graph:tags org-glance-graph rows))))
                 (mapcar #'copy-sequence
                         (org-glance-view:picker-projection
                          org-glance-graph (unless -compare-fn 'tags) build
                          :key (org-glance-view:picker-case-key)))))
         (choice (completing-read prompt tags)))
    (unless (string-empty-p choice) choice)))

(defcustom org-glance-view-fill-frame t
  "When non-nil, opening an overview or table view fills the frame.
The view's window becomes the sole one; nil leaves the layout untouched."
  :group 'org-glance
  :type 'boolean)

(cl-defun org-glance-view:fill-frame (&optional already-in-view)
  "Delete the other windows when `org-glance-view-fill-frame' is non-nil.
Call right after displaying a view; act only when it is in the selected window
and ALREADY-IN-VIEW is nil (non-nil for a filter change or `T' in a view).  A
`delete-other-windows' signal is only messaged, even under `debug-on-error'."
  (when (and org-glance-view-fill-frame
             (not already-in-view)
             (eq (window-buffer) (current-buffer)))
    (condition-case err
        (delete-other-windows)
      (error (message "org-glance: fill-frame skipped: %S" err)))))

(cl-defun org-glance-view:register (graph &key stale-fn reload-fn)
  "Mark the current buffer a fresh view of GRAPH and wire its coherence.
:STALE-FN is a nullary predicate, non-nil when behind the store; :RELOAD-FN
re-fills the view.  Refresh on every display or selection (invariant 10)."
  (setq-local org-glance-view--graph graph
              org-glance-view--stale nil
              org-glance-view--pending-changes nil
              org-glance-view--stale-fn stale-fn
              org-glance-view--reload-fn reload-fn)
  (add-hook 'window-buffer-change-functions #'org-glance-view--refresh-when-stale nil t)
  (add-hook 'window-selection-change-functions #'org-glance-view--refresh-when-stale nil t))

(cl-defun org-glance-view--mark-stale ()
  "Flag the current view buffer as behind the store (lighter only; no rebuild)."
  (unless org-glance-view--stale
    (setq org-glance-view--stale t)
    (force-mode-line-update)))

(cl-defun org-glance-view:mark-fresh ()
  "Clear the current view's stale flag, after a refresh re-filled it."
  (setq org-glance-view--pending-changes nil)
  (when org-glance-view--stale
    (setq org-glance-view--stale nil)
    (force-mode-line-update)))

(defun org-glance-view:status-workspace (root)
  "Count ROOT's notified stale views and outstanding Settings drafts."
  (let ((stale 0) (drafts 0)
        (settings (fboundp 'org-glance-settings:status-draft-p)))
    (dolist (buffer (buffer-list))
      (when-let* (((buffer-local-value 'org-glance-view--stale buffer))
                  (graph (buffer-local-value 'org-glance-view--graph buffer))
                  ((equal root (org-glance-graph:directory graph))))
        (cl-incf stale))
      (when (and settings (org-glance-settings:status-draft-p buffer root))
        (cl-incf drafts)))
    (list :stale stale :drafts (unless (and (featurep 'org-glance-settings) (not settings)) drafts))))

(cl-defun org-glance-view:mark-graph-stale (graph &optional changed)
  "Flag every open view buffer of GRAPH stale, touching no disk, rows or point.
CHANGED accumulates bounded commit ids, or `:structural'.  Each view clears the
flag on its next refresh (display boundary or `g')."
  (dolist (buffer (buffer-list))
    (when (eq (buffer-local-value 'org-glance-view--graph buffer) graph)
      (with-current-buffer buffer
        (setq org-glance-view--pending-changes
              (cond
               ((or (eq changed :structural)
                    (eq org-glance-view--pending-changes :structural))
                :structural)
               ((listp changed)
                (delete-dups
                 (append org-glance-view--pending-changes changed)))
               (t org-glance-view--pending-changes)))
        (org-glance-view--mark-stale)))))

(cl-defun org-glance-view--graph-committed (graph changed)
  "Flag GRAPH's open views stale for CHANGED Rows after an in-process commit."
  (org-glance-view:mark-graph-stale graph changed))

(cl-defun org-glance-view--refresh-when-stale (&optional window)
  "Re-fill WINDOW's (or the current) view iff it is behind the store.
A modified file-backed buffer is only flagged stale (invariant 11); reload
errors are demoted (invariant 9)."
  (with-current-buffer (if (windowp window) (window-buffer window) (current-buffer))
    (when (and org-glance-view--stale-fn
               (or org-glance-view--stale
                   (funcall org-glance-view--stale-fn)))
      (if (or (bound-and-true-p org-glance-material--busy)
              (bound-and-true-p org-glance-material--pending)
              (and (buffer-modified-p)
                   (or buffer-file-name
                       (bound-and-true-p org-glance-material-mode))))
          (org-glance-view--mark-stale)
        (org-glance--with-demoted-errors "org-glance: view refresh failed: %S"
          (funcall org-glance-view--reload-fn))))))

(cl-pushnew '(org-glance-view--stale " glance:stale") mode-line-misc-info :test #'equal)

(cl-defun org-glance-view:pick-occurrence (graph id)
  "Completing-read one of ID's occurrence snapshots in GRAPH; open it read-only.
The buffer is named by the headline's title (else ID) and the stamp."
  (let ((title (org-glance-graph:title-or-id graph id))
        (occurrences (org-glance-graph:occurrences graph id)))
    (unless occurrences
      (user-error "No occurrence history for this headline (see `org-glance-repeat-history-depth')"))
    (let* ((stamp (completing-read "Occurrence: " (mapcar #'car occurrences) nil t))
           (path (alist-get stamp occurrences nil nil #'string=))
           (buf (get-buffer-create (format "*org-glance-occurrence: %s [%s]*" title stamp))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (f-read-text path 'utf-8))
          (org-mode)
          (goto-char (point-min)))
        (read-only-mode 1))
      (switch-to-buffer buf))))

(cl-defun org-glance-view:column-at-point ()
  "Return the `table-view' column key under point, or nil."
  (get-text-property (point) 'table-view-col))

(cl-defun org-glance-view:point-context ()
  "Return point's position in a `table-view' buffer as (ID LINE COL).
Capture it before a refill; restore with `org-glance-view:restore-point'."
  (list (get-text-property (point) 'table-view-id)
        (line-number-at-pos)
        (org-glance-view:column-at-point)))

(cl-defun org-glance-view:restore-point (id line &optional col)
  "Return point to row ID, else to screen LINE; COL re-lands on that cell.
Every table refill restores the (row, cell) pair (invariant 24)."
  (unless (and id (table-view--goto-id id))
    (goto-char (point-min))
    (forward-line (1- line)))
  (when col (table-view--goto-cell col)))

(cl-defun org-glance-view:display-table (graph name spec handlers fill-fn
                                               &key stale-fn reload-fn)
  "Display a `table-view' buffer NAME over GRAPH and return it.
SPEC, HANDLERS and FILL-FN go to `table-view-display'; `default-directory' is
GRAPH's root; the seeded sort applies; the frame fills unless entered from
another view.  STALE-FN and RELOAD-FN register pull refresh, else `g' only."
  (let* ((from-view (and org-glance-view--graph t))
         (buf (table-view-display name spec handlers fill-fn)))
    (with-current-buffer buf
      (setq default-directory (file-name-as-directory (org-glance-graph:directory graph)))
      (when stale-fn
        (org-glance-view:register graph :stale-fn stale-fn :reload-fn reload-fn))
      (table-view-apply-sort)
      (org-glance-view:fill-frame from-view))
    buf))

(defconst org-glance-view--stale-message
  "Headline no longer in graph (view is stale; press `g' to refresh)"
  "The `user-error' both staleness guards below raise.")

(cl-defun org-glance-view:live-headline (graph id)
  "Return the live `org-glance-headline' for ID in GRAPH; `user-error' if gone."
  (let* ((metadata (org-glance-cache:headline graph id))
         (contents (and metadata (not (eq metadata 'tombstone))
                        (org-glance-graph:get-content graph id))))
    (or (and contents
             (org-glance-graph--reparse-blob graph metadata contents))
        (user-error "%s" org-glance-view--stale-message))))

(cl-defun org-glance-view:live-metadata (graph id)
  "Return the live headline metadata for ID in GRAPH; `user-error' if gone."
  (or (org-glance-graph:live-meta graph id)
      (user-error "%s" org-glance-view--stale-message)))

(add-hook 'org-glance-graph-after-commit-functions
          #'org-glance-view--graph-committed)

(provide 'org-glance-view)
;;; org-glance-view.el ends here
