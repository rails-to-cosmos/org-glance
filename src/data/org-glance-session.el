;;; org-glance-session.el --- Local automatic graph ownership -*- lexical-binding: t; -*-

;;; Commentary:
;; Coordinate participating Emacs sessions without changing graph files.

;;; Code:

(require 'cl-lib)
(require 'sqlite)

(define-error 'org-glance-session-displaced "A newer Emacs session owns this graph" 'user-error)

(defconst org-glance-session--id
  (format "%020d-%012d" (car (time-convert before-init-time 1000000)) (emacs-pid)))

(defconst org-glance-session--probe-seconds 1
  "Seconds between lease liveness polls when the directory is unchanged.")

(defconst org-glance-session--read-probe-seconds 0.1
  "Seconds passive readers can reuse a session observation.")

(defconst org-glance-session--cleanup-seconds 60
  "Minimum seconds between sweeps of completed session leases.")

(defvar org-glance-session--state-directory nil
  "Optional directory for this host's private coordination files.")

(defvar org-glance-session--inherited-id nil
  "Parent session ID inherited by an automatic worker, or nil.")

(cl-defstruct org-glance-session--lease
  id directory database stamp winner probe-after read-at cleanup-after warned)

(defvar org-glance-session--leases (make-hash-table :test #'equal))

(defun org-glance-session--root (root)
  "Canonicalize graph ROOT for ownership checks."
  (directory-file-name (file-truename root)))

(defun org-glance-session:directory (root)
  "Return the local coordination directory for graph ROOT."
  (expand-file-name
   (secure-hash 'sha256 (concat (system-name) "\0" (org-glance-session--root root)))
   (or org-glance-session--state-directory "~/.cache/org-glance/sessions")))

(defun org-glance-session:try-lock (path)
  "Acquire the SQLite guard at PATH without waiting, or return nil when busy.
Closing the returned connection releases the lock."
  (make-directory (file-name-directory path) t)
  (let ((db (sqlite-open path))
        acquired)
    (unless db (error "Cannot open cache reconciliation guard %s" path))
    (unwind-protect
        (condition-case err
            (progn
              (sqlite-execute db "PRAGMA busy_timeout=0")
              (sqlite-execute db "BEGIN IMMEDIATE")
              (setq acquired t)
              db)
          (sqlite-error
           (unless (or (eq (car err) 'sqlite-locked-error)
                       (equal (cadr err) "database is locked"))
             (signal (car err) (cdr err)))
           nil))
      (unless acquired (sqlite-close db)))))

(defun org-glance-session--lease-file (directory id extension)
  "Return ID's file with EXTENSION under DIRECTORY."
  (expand-file-name (concat id extension) directory))

(defun org-glance-session--release (lease)
  "Withdraw LEASE and close its registration."
  (let ((directory (org-glance-session--lease-directory lease))
        (id (org-glance-session--lease-id lease)))
    (when-let* ((db (org-glance-session--lease-database lease)))
      (ignore-errors (delete-file (org-glance-session--lease-file directory id ".ready")))
      (sqlite-close db)
      (ignore-errors (delete-file (org-glance-session--lease-file directory id ".sqlite3"))))))

(defun org-glance-session--release-all ()
  "Withdraw this Emacs session's ownership on exit."
  (maphash (lambda (_root lease) (org-glance-session--release lease)) org-glance-session--leases))

(add-hook 'kill-emacs-hook #'org-glance-session--release-all)

(defun org-glance-session--clean-dead (directory)
  "Remove abandoned registrations in DIRECTORY after acquiring their locks."
  (dolist (marker (directory-files directory t
                                   (rx string-start (= 20 digit) "-" (= 12 digit) ".ready" string-end)))
    (let ((path (org-glance-session--lease-file directory (file-name-base marker) ".sqlite3")))
      (when-let* (((file-exists-p path))
                  (db (org-glance-session:try-lock path)))
        (unwind-protect
            (ignore-errors (delete-file marker))
          (sqlite-close db))
        (ignore-errors (delete-file path))))))

(defun org-glance-session:register (root)
  "Register this interactive process for ROOT once."
  (unless (or noninteractive org-glance-session--inherited-id (not (sqlite-available-p)))
    (let ((root (org-glance-session--root root)))
      (unless (gethash root org-glance-session--leases)
        (let* ((directory (org-glance-session:directory root))
               (id org-glance-session--id)
               (path (org-glance-session--lease-file directory id ".sqlite3"))
               (database (org-glance-session:try-lock path)))
          (unless database (error "Cannot register cache session at %s" path))
          (let ((lease (make-org-glance-session--lease :id id :directory directory :database database)))
            (unwind-protect
                (progn
                  ;; Publish only a lease already held on its original inode.
                  (write-region "" nil (org-glance-session--lease-file directory id ".ready")
                                nil 'silent)
                  (puthash root lease org-glance-session--leases)
                  (org-glance-session:sweep root))
              (unless (gethash root org-glance-session--leases)
                (org-glance-session--release lease)))))))))

(defun org-glance-session--lookup (root)
  "Look up ROOT's lease with a canonical fallback for aliased paths."
  (or (gethash (directory-file-name root) org-glance-session--leases)
      (unless (zerop (hash-table-count org-glance-session--leases))
        (gethash (org-glance-session--root root) org-glance-session--leases))))

(defun org-glance-session:with-registration (root open)
  "Register ROOT for OPEN and withdraw a new lease on failed opening."
  (let ((existing (org-glance-session--lookup root))
        opened)
    (unwind-protect
        (progn
          (org-glance-session:register root)
          (prog1 (funcall open) (setq opened t)))
      (unless (or existing opened)
        (let ((key (org-glance-session--root root)))
          (when-let* ((lease (gethash key org-glance-session--leases)))
            (remhash key org-glance-session--leases)
            (org-glance-session--release lease)))))))

(defun org-glance-session:sweep (root)
  "Occasionally remove ROOT's dead session markers and lock files."
  (when-let* ((lease (org-glance-session--lookup root))
              ((org-glance-session--lease-database lease))
              (now (float-time))
              ((>= now (or (org-glance-session--lease-cleanup-after lease) 0))))
    (setf (org-glance-session--lease-cleanup-after lease)
          (+ now org-glance-session--cleanup-seconds))
    (org-glance-session--clean-dead (org-glance-session--lease-directory lease))))

(defun org-glance-session:id (root)
  "Return the current caller's registered session ID for ROOT, if any."
  (or org-glance-session--inherited-id
      (when-let* ((lease (org-glance-session--lookup root)))
        (org-glance-session--lease-id lease))))

(defun org-glance-session:status (root)
  "Return ROOT's last observed local lease as (STATE . PID).
Use only the in-memory registration and winner."
  (when-let* ((lease (gethash (directory-file-name root) org-glance-session--leases)))
    (let ((winner (org-glance-session--lease-winner lease)))
      (if (or (null winner) (equal winner (org-glance-session--lease-id lease)))
          (cons 'owner (emacs-pid))
        (cons 'read-only (string-to-number (car (last (split-string winner "-")))))))))

(defun org-glance-session--live-p (lease id)
  "Return non-nil if ID has a live SQLite lease in LEASE's directory."
  (or (and (equal id (org-glance-session--lease-id lease))
           (org-glance-session--lease-database lease))
      (let ((path (org-glance-session--lease-file
                   (org-glance-session--lease-directory lease) id ".sqlite3")))
        (when (file-exists-p path)
          (if-let* ((db (org-glance-session:try-lock path)))
              (progn (sqlite-close db) nil)
            t)))))

(defun org-glance-session--winner (lease stamp)
  "Find LEASE's youngest live peer and remember directory STAMP."
  (let* ((directory (org-glance-session--lease-directory lease))
         (ours (org-glance-session--lease-id lease))
         (peers (when stamp
                  (reverse (directory-files directory nil
                                            (rx string-start (= 20 digit) "-" (= 12 digit) ".ready" string-end))))))
    (setf (org-glance-session--lease-stamp lease) stamp
          (org-glance-session--lease-winner lease)
          (cl-loop for peer in peers
                   for id = (file-name-base peer)
                   until (string< id ours)
                   when (org-glance-session--live-p lease id) return id)
          (org-glance-session--lease-probe-after lease) (+ (float-time) org-glance-session--probe-seconds))))

(cl-defun org-glance-session:current-p (root &key retry cached)
  "Return non-nil if the caller can own ROOT and warn a displaced parent once.
RETRY forces a liveness check. CACHED skips periodic probes on unchanged
directories."
  (let* ((root (directory-file-name root))
         (lease (or (org-glance-session--lookup root)
                    (when org-glance-session--inherited-id
                      (puthash (org-glance-session--root root) (make-org-glance-session--lease
                                     :id org-glance-session--inherited-id
                                     :directory (org-glance-session:directory root))
                               org-glance-session--leases)))))
    (or (null lease)
        (let* ((ours (org-glance-session--lease-id lease))
               (due (org-glance-session--lease-probe-after lease)))
          (let* ((attributes (file-attributes (org-glance-session--lease-directory lease)))
                 (stamp (and attributes (cons (file-attribute-modification-time attributes)
                                              (file-attribute-status-change-time attributes)))))
            (when (or retry (null due) (and (not cached) (>= (float-time) due))
                      (not (equal stamp (org-glance-session--lease-stamp lease))))
              (org-glance-session--winner lease stamp)))
          (let* ((winner (org-glance-session--lease-winner lease))
                 (current (equal ours winner)))
            (when (and (org-glance-session--lease-database lease)
                       (not current)
                       (not (equal winner (org-glance-session--lease-warned lease))))
              (setf (org-glance-session--lease-warned lease) winner)
              (display-warning
               'org-glance
               (format "A newer Emacs session (PID %s) owns %s. This session stays read-only until it exits."
                       (if winner (string-to-number (car (last (split-string winner "-")))) "unknown")
                       root)))
            (when current (setf (org-glance-session--lease-warned lease) nil))
            current)))))

(defun org-glance-session:read-current-p (root)
  "Observe ROOT's owner for a passive read, reusing a short-lived hint.
Call `org-glance-session:require-current' before any write."
  (cond
   (org-glance-session--inherited-id (org-glance-session:current-p root))
   ((zerop (hash-table-count org-glance-session--leases)) t)
   (t
    (let ((lease (org-glance-session--lookup root)))
      (or (null lease)
          (let ((observed (org-glance-session--lease-read-at lease))
                (now (float-time)))
            (if (and observed (<= observed now)
                     (< (- now observed) org-glance-session--read-probe-seconds))
                (equal (org-glance-session--lease-id lease)
                       (org-glance-session--lease-winner lease))
              (prog1 (org-glance-session:current-p root)
                (setf (org-glance-session--lease-read-at lease) now)))))))))

(defun org-glance-session:require-current (root)
  "Refuse a mutation of ROOT when a newer session owns it."
  (unless (org-glance-session:current-p root :retry t)
    (signal 'org-glance-session-displaced (list root))))

(defun org-glance-session:require-path (path)
  "Check session ownership for PATH inside a managed graph store."
  (when (or org-glance-session--inherited-id
            (not (zerop (hash-table-count org-glance-session--leases))))
    (dolist (candidate (delete-dups (list path (file-truename path))))
      (when-let* ((directory (locate-dominating-file
                              candidate (lambda (parent)
                                          (equal ".org-glance" (file-name-nondirectory
                                                                (directory-file-name parent)))))))
        (org-glance-session:require-current (file-name-directory (directory-file-name directory)))))))

(provide 'org-glance-session)
;;; org-glance-session.el ends here
