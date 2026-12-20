;;; test-change-log-interop.el --- Shared change-log byte fixtures -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-glance-change-log)
(require 'org-glance-cache)
(require 'org-glance-checkpoint)
(require 'test-helpers)
(require 'org-glance-graph)
(require 'org-glance-version)

(defun org-glance-change-log-test--fixture-path (name)
  (let ((directory (getenv "GLANCE_CHANGE_LOG_FIXTURE")))
    (unless directory
      (error "Set GLANCE_CHANGE_LOG_FIXTURE to Glance's change-log fixtures"))
    (expand-file-name name directory)))

(defun org-glance-change-log-test--fixture (name)
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally (org-glance-change-log-test--fixture-path name))
    (buffer-string)))

(ert-deftest org-glance-change-log-wire-complete ()
  (let* ((bytes (org-glance-change-log-test--fixture "v1.jsonl"))
         (records '((30 "put" "café-β" "root")
                    (65 "put" "café-β" "sibling-b")
                    (100 "put" "café-β" "sibling-a")
                    (135 "put" "café-β" "sibling-b")
                    (173 "delete" "café-β" "tombstone"))))
    (should (equal (org-glance-change-log:scan bytes 0)
                   (list :offset 173 :records records :blocked nil)))
    (should (equal bytes (mapconcat
                          (lambda (record)
                            (apply #'org-glance-change-log:encode (cdr record)))
                          records "")))
    (should (equal (org-glance-change-log:scan bytes 30)
                   (list :offset 173 :records (cdr records) :blocked nil)))))

(ert-deftest org-glance-change-log-wire-blocked-and-retry ()
  (dolist (entry '(("v1-torn.jsonl" . torn-tail)
                   ("v1-unsupported.jsonl" . unsupported)
                   ("v1-malformed.jsonl" . malformed)
                   ("v1-invalid-utf8.jsonl" . malformed)))
    (let ((bytes (org-glance-change-log-test--fixture (car entry)))
          (problem (cdr entry)))
      (should (equal (org-glance-change-log:scan bytes 0)
                     (list :offset 30 :records '((30 "put" "café-β" "root"))
                           :blocked problem)))
      (should (equal (org-glance-change-log:scan bytes 30)
                     (list :offset 30 :records nil :blocked problem))))))

(ert-deftest org-glance-change-log-wire-unsafe-identifiers ()
  (let ((bytes (org-glance-change-log-test--fixture "v1-unsafe-identifiers.jsonl")))
    (dolist (line (split-string bytes "\n" t))
      (ert-info (line)
        (should (equal (org-glance-change-log:scan (concat line "\n") 0)
                       '(:offset 0 :records nil :blocked malformed)))))))

(defun org-glance-change-log-test--notices (name)
  (let ((scan (org-glance-change-log:scan
               (org-glance-change-log-test--fixture name) 0)))
    (should-not (plist-get scan :blocked))
    (mapcar #'cdr (plist-get scan :records))))

(defun org-glance-change-log-test--family (root scope notice)
  (org-glance-graph--family-path
   (expand-file-name (if (eq scope 'portable)
                         ".org-glance/data"
                       ".org-glance/local/data")
                     root)
   (nth 1 notice)))

(defun org-glance-change-log-test--deliver-part (root scope notice name)
  (let* ((event (nth 2 notice))
         (family (org-glance-change-log-test--family root scope notice))
         (target (expand-file-name (concat "versions/" event) family))
         (source (org-glance-change-log-test--fixture-path
                  (concat "history/" event "/" name))))
    (make-directory target t)
    (copy-file source (expand-file-name name target))))

(defun org-glance-change-log-test--deliver-snapshot (root scope notice)
  (org-glance-change-log-test--deliver-part root scope notice "meta.json")
  (org-glance-change-log-test--deliver-part root scope notice "data.org"))

(defun org-glance-change-log-test--leaves (root scope notice)
  (mapcar (lambda (version)
            (list (org-glance-version:id version) (org-glance-version:kind version)
                  (and (org-glance-version:valid version) t)))
          (org-glance-version:current
           (org-glance-change-log-test--family root scope notice) (nth 1 notice))))

(defun org-glance-change-log-test--history (root scope notice)
  (let ((versions (org-glance-version:history
                   (org-glance-change-log-test--family root scope notice)
                   (nth 1 notice))))
    (sort (mapcar (lambda (version)
                    (list (org-glance-version:id version)
                          (org-glance-version:kind version)
                          (org-glance-version:parents version)
                          (and (org-glance-version:valid version) t)))
                  versions)
          (lambda (left right) (string-lessp (car left) (car right))))))

(ert-deftest org-glance-change-log-wire-history ()
  (cl-destructuring-bind (root-put sibling-b sibling-a duplicate-b deletion)
      (org-glance-change-log-test--notices "v1.jsonl")
    (should (equal sibling-b duplicate-b))
    (dolist (order (list (list sibling-b sibling-a) (list sibling-a sibling-b)))
      (let ((root (make-temp-file "change-log-history-" t))
            (first (car order))
            (other (cadr order))
            (conflict '(("sibling-a" snapshot t) ("sibling-b" snapshot t))))
        (unwind-protect
            (cl-flet ((leaves (notice)
                        (org-glance-change-log-test--leaves root 'portable notice)))
              (should-not (leaves root-put))
              (org-glance-change-log-test--deliver-snapshot root 'portable root-put)
              (should (equal (leaves root-put) '(("root" snapshot t))))
              (should (equal (leaves first) '(("root" snapshot t))))
              (org-glance-change-log-test--deliver-part root 'portable first "meta.json")
              (should (equal (leaves first) (list (list (nth 2 first) 'snapshot nil))))
              (org-glance-change-log-test--deliver-part root 'portable first "data.org")
              (should (equal (leaves first) (list (list (nth 2 first) 'snapshot t))))
              (should (equal (leaves other) (leaves first)))
              (org-glance-change-log-test--deliver-snapshot root 'portable other)
              (should (equal (leaves other) conflict))
              (should (equal (leaves duplicate-b) conflict))
              (should (equal (leaves deletion) conflict))
              (org-glance-change-log-test--deliver-part root 'portable deletion "meta.json")
              (should (equal (leaves deletion) '(("tombstone" tombstone t))))
              (should (equal (leaves duplicate-b) '(("tombstone" tombstone t))))
              (should (equal (org-glance-change-log-test--history root 'portable duplicate-b)
                             '(("root" snapshot nil t)
                               ("sibling-a" snapshot ("root") t)
                               ("sibling-b" snapshot ("root") t)
                               ("tombstone" tombstone ("sibling-a" "sibling-b") t)))))
          (delete-directory root t))))))

(ert-deftest org-glance-change-log-wire-relocation-authorities ()
  (cl-destructuring-bind (put)
      (org-glance-change-log-test--notices "v1-relocate-local.jsonl")
    (cl-destructuring-bind (delete)
        (org-glance-change-log-test--notices "v1-relocate-portable.jsonl")
      (should (equal put '("put" "café-β" "root")))
      (should (equal delete '("delete" "café-β" "root")))
      (let* ((root (make-temp-file "change-log-relocation-" t))
             (source (org-glance-change-log-test--family root 'portable delete))
             (destination (org-glance-change-log-test--family root 'local put)))
        (unwind-protect
            (progn
              (org-glance-change-log-test--deliver-snapshot root 'portable put)
              (should (equal (org-glance-change-log-test--leaves root 'portable delete)
                             '(("root" snapshot t))))
              (should-not (org-glance-change-log-test--leaves root 'local put))
              (make-directory (file-name-directory destination) t)
              (rename-file source destination)
              (should-not (org-glance-change-log-test--leaves root 'portable delete))
              (should (equal (org-glance-change-log-test--leaves root 'local put)
                             '(("root" snapshot t)))))
          (delete-directory root t))))))

(ert-deftest org-glance-change-log-wire-segment-consumption ()
  (let ((put (org-glance-change-log-test--fixture "v1-relocate-local.jsonl"))
        (delete (org-glance-change-log-test--fixture "v1-relocate-portable.jsonl"))
        (notice '("put" "café-β" "root"))
        (segment "/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl"))
    (dolist (order '((portable local nil) (portable local t)
                     (local portable nil) (local portable t)))
      (org-glance-test:with-graph graph
        (cl-destructuring-bind (source destination destination-first) order
          (let* ((root (org-glance-graph:directory graph))
                 (from (org-glance-change-log-test--family root source notice))
                 (to (org-glance-change-log-test--family root destination notice))
                 (source-key (concat (symbol-name source) segment))
                 (destination-key (concat (symbol-name destination) segment))
                 (payload (org-glance-version:data-file to "root"))
                 (seed '(("café-β" "root" 1))))
            (org-glance-change-log-test--deliver-snapshot root source notice)
            (cl-labels ((consume (key bytes)
                          (org-glance-cache:consume-log-segment graph key bytes))
                        (published ()
                          (let ((db (sqlite-open (org-glance-cache:path graph))))
                            (unwind-protect
                                (sqlite-select db "SELECT logical_id,current_version_id,verified FROM headline_family ORDER BY logical_id")
                              (sqlite-close db))))
                        (accept-destination ()
                          (should (equal (length put) (consume destination-key put)))))
              (should (equal (length put) (consume source-key put)))
              (should (equal seed (published)))
              (let* ((neighbor
                      (org-glance-version:write-snapshot
                       (org-glance-change-log-test--family root source
                                                           '("put" "neighbor" "unused"))
                       "neighbor" nil "test"
                       "* Neighbor\n:PROPERTIES:\n:ORG_GLANCE_ID: neighbor\n:END:\n"))
                     (event (org-glance-version:id neighbor))
                     (bytes (concat put delete (org-glance-change-log:encode "put" "neighbor" event))))
                (cl-flet ((check-held ()
                            (should (equal (length put) (consume source-key bytes)))
                            (should (equal seed (published))))
                          (accept-source ()
                            (should (equal (length bytes) (consume source-key bytes)))))
                  (when destination-first
                    (should-not (consume destination-key put)))
                  (check-held)
                  (org-glance-change-log-test--deliver-snapshot root destination notice)
                  (check-held)
                  (should-not (consume destination-key put))
                  (delete-directory to t)
                  (rename-file from to)
                  (delete-file payload)
                  (check-held)
                  (should-not (consume destination-key put))
                  (write-region "* Damaged payload\n" nil payload nil 'silent)
                  (check-held)
                  (should-not (consume destination-key put))
                  (copy-file (org-glance-change-log-test--fixture-path "history/root/data.org")
                             payload t)
                  (org-glance-cache--with-db
                   graph
                   (lambda (db)
                     (sqlite-execute db "CREATE TRIGGER stop_family BEFORE DELETE ON headline_family BEGIN SELECT RAISE(ABORT, 'interrupted'); END")))
                  (should-error (if destination-first
                                    (consume destination-key put)
                                  (consume source-key bytes))
                                :type 'sqlite-error)
                  (should (equal seed (published)))
                  (org-glance-cache--with-db
                   graph
                   (lambda (db)
                     (should (equal (length put) (org-glance-cache:log-cursor db source-key)))
                     (should-not (org-glance-cache:log-cursor db destination-key))
                     (sqlite-execute db "DROP TRIGGER stop_family")))
                  (if destination-first
                      (progn (accept-destination) (accept-source))
                    (accept-source) (accept-destination))
                  (should (equal (append seed (list (list "neighbor" event 1))) (published)))
                  (accept-source))))))))))

(ert-deftest org-glance-change-log-wire-segment-tombstone ()
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph))
          (bytes (org-glance-change-log-test--fixture "v1.jsonl"))
          (key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl"))
      (dolist (event '("root" "sibling-a" "sibling-b"))
        (org-glance-change-log-test--deliver-snapshot root 'portable
                                                      (list "put" "café-β" event)))
      (should (equal 135 (org-glance-cache:consume-log-segment graph key bytes)))
      (org-glance-change-log-test--deliver-part root 'portable
                                                '("delete" "café-β" "tombstone") "meta.json")
      (should (equal (length bytes) (org-glance-cache:consume-log-segment graph key bytes)))
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (should (equal '(("deleted" "tombstone" 1))
                        (sqlite-select db "SELECT state,current_version_id,verified FROM headline_family"))))))))

(defun org-glance-change-log-test--held-relocation (scenario)
  "Keep the old projection and position until SCENARIO resolves."
  (org-glance-test:with-graph graph
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (notice '("put" "café-β" "root"))
           (child '("put" "café-β" "sibling-a"))
           (root (org-glance-graph:directory graph))
           (source (org-glance-change-log-test--family root 'portable notice))
           (destination (org-glance-change-log-test--family root 'local notice))
           (put (apply #'org-glance-change-log:encode notice))
           (child-put (apply #'org-glance-change-log:encode child))
           (accepted (concat put child-put))
           (bytes (concat accepted (org-glance-change-log-test--fixture
                                    "v1-relocate-portable.jsonl"))))
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (org-glance-change-log-test--deliver-snapshot root 'portable child)
      (should (equal (length accepted)
                     (org-glance-cache:consume-log-segment graph key accepted)))
      (make-directory (file-name-directory destination) t)
      (rename-file source destination)
      (let ((inventory (symbol-function 'org-glance-version:inventory))
            (directory (org-glance-version:path destination "sibling-a"))
            (stash (expand-file-name "held" root))
            arrived)
        (pcase scenario
          ('payload (delete-file (org-glance-version:data-file destination "sibling-a")))
          ('legacy (make-directory (expand-file-name "data.org" source) t))
          ('missing (rename-file directory stash))
          ('divergent
           (let ((path (expand-file-name "meta.json" directory)))
             (rename-file path stash)
             (with-temp-file path
               (insert-file-contents stash)
               (search-forward "fixture")
               (replace-match "different-writer"))))
          ('alias
           (rename-file destination stash)
           (make-symbolic-link stash destination)))
        (cl-letf (((symbol-function 'org-glance-version:inventory)
                   (lambda (path)
                     (prog1 (funcall inventory path)
                       (when (and (eq scenario 'arrival) (equal path source)
                                  (not arrived))
                         (setq arrived t)
                         (org-glance-change-log-test--deliver-snapshot
                          root 'portable notice))))))
          (should (equal (length accepted)
                         (org-glance-cache:consume-log-segment graph key bytes))))
        (let ((reader (sqlite-open (org-glance-cache:path graph))))
          (unwind-protect
              (progn
                (should (equal (length accepted)
                               (org-glance-cache:log-cursor reader key)))
                (should (equal '(("sibling-a" "live" 1))
                               (sqlite-select reader "SELECT current_version_id,state,verified FROM headline_family"))))
            (sqlite-close reader)))
        (pcase scenario
          ('arrival
           (should arrived)
           (should (equal (length accepted)
                          (org-glance-cache:consume-log-segment graph key bytes)))
           (delete-directory source t))
          ('payload (org-glance-change-log-test--deliver-part root 'local child "data.org"))
          ('legacy (delete-directory source t))
          ('missing (rename-file stash directory))
          ('divergent (rename-file stash (expand-file-name "meta.json" directory) t))
          ('alias
           (delete-file destination)
           (rename-file stash destination)))
        (should (equal (length bytes)
                       (org-glance-cache:consume-log-segment graph key bytes)))))))

(ert-deftest org-glance-change-log-wire-source-reappears-during-relocation ()
  "Hold a delete when the previously absent source reappears after listing."
  (org-glance-change-log-test--held-relocation 'arrival))

(ert-deftest org-glance-change-log-wire-relocation-needs-current-payload ()
  "Retain the verified child when only its relocated parent is readable."
  (org-glance-change-log-test--held-relocation 'payload))

(ert-deftest org-glance-change-log-wire-relocation-needs-admitted-event ()
  "Keep admitted History when a previously seen event directory is absent."
  (org-glance-change-log-test--held-relocation 'missing))

(ert-deftest org-glance-change-log-wire-relocation-needs-same-event ()
  "Hold a relocated child whose retained event ID now names another producer."
  (org-glance-change-log-test--held-relocation 'divergent))

(ert-deftest org-glance-change-log-wire-relocation-needs-direct-family ()
  "Refuse a symlink standing in for the destination family."
  (org-glance-change-log-test--held-relocation 'alias))

(ert-deftest org-glance-change-log-wire-relocation-needs-absent-legacy-source ()
  "Keep the source position while an unreadable legacy path is present."
  (org-glance-change-log-test--held-relocation 'legacy))

(ert-deftest org-glance-change-log-wire-reuses-published-envelopes ()
  "Encode each observed event once when checking a retained Unicode family."
  (org-glance-test:with-graph graph
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (root (org-glance-graph:directory graph))
           (first '("put" "café-β" "root"))
           (child '("put" "café-β" "sibling-a"))
           (seed (apply #'org-glance-change-log:encode first))
           (bytes (concat seed (apply #'org-glance-change-log:encode child)))
           (encode-event (symbol-function 'org-glance-cache--event-envelope))
           encoded)
      (org-glance-change-log-test--deliver-snapshot root 'portable first)
      (should (equal (length seed) (org-glance-cache:consume-log-segment graph key seed)))
      (org-glance-change-log-test--deliver-snapshot root 'portable child)
      (cl-letf (((symbol-function 'org-glance-cache--event-envelope)
                 (lambda (event)
                   (push (org-glance-version:id event) encoded)
                   (funcall encode-event event))))
        (should (equal (length bytes) (org-glance-cache:consume-log-segment graph key bytes))))
      (should (equal '("root" "sibling-a") (sort encoded #'string<))))))

(defun org-glance-change-log-test--check-private (graph)
  "The held Snapshot cannot serve as current material or travel in a checkpoint."
  (should-not (org-glance-cache:headline graph "café-β"))
  (should-not (cl-find "café-β" (org-glance-graph:headlines graph)
                       :key #'org-glance-headline-metadata:id :test #'equal))
  (should-not (plist-get (org-glance-cache:material-state graph "café-β") :available))
  (should-not (org-glance-cache:material-path graph "café-β"))
  (should-not (org-glance-cache:material-content graph "café-β"))
  (org-glance-cache--with-db graph
    (lambda (db)
      (dolist (table (org-glance-checkpoint--export-tables graph db))
        (let ((rows (prin1-to-string (plist-get table :rows))))
          (should-not (string-match-p "café-β" rows))
          (should-not (string-match-p "/ca/fé-β/" rows)))))))

(ert-deftest org-glance-change-log-wire-census-retains-held-move ()
  "Publish unrelated changes without losing a held delete or verified Snapshot."
  (org-glance-test:with-graph graph
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (other "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000001.jsonl")
           (root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (put (apply #'org-glance-change-log:encode notice))
           (source (org-glance-change-log-test--family root 'portable notice))
           (dest (org-glance-change-log-test--family root 'local notice))
           (neighbor (org-glance-change-log-test--family root 'portable '("put" "neighbor" "none"))))
      (cl-labels
          ((edit (title parents)
             (org-glance-version:id
              (org-glance-version:write-snapshot
               neighbor "neighbor" parents "test"
               (format "* %s\n:PROPERTIES:\n:ORG_GLANCE_ID: neighbor\n:END:\n" title))))
           (consume (k b) (org-glance-cache:consume-log-segment graph k b))
           (read-state ()
             (let ((db (sqlite-open (org-glance-cache:path graph))))
               (unwind-protect
                   (list (org-glance-cache:log-cursor db key)
                         (org-glance-cache:log-cursor db other)
                         (sqlite-select db "SELECT logical_id,state,current_version_id,verified FROM headline_family ORDER BY logical_id")
                         (sqlite-select db "SELECT path,payload_state FROM headline_payload_observation WHERE logical_id='café-β' AND event_id='root'"))
                 (sqlite-close db)))))
        (let* ((first (edit "Neighbor" nil))
               (other-put (org-glance-change-log:encode "put" "neighbor" first))
               (bytes (concat put (org-glance-change-log:encode "delete" "café-β" "root") other-put)))
          (org-glance-change-log-test--deliver-snapshot root 'portable notice)
          (org-glance-cache:reconcile-inventory graph t)
          (should (= (length put) (consume key put)))
          (make-directory (file-name-directory dest) t)
          (rename-file source dest)
          (delete-file (org-glance-version:data-file dest "root"))
          (should (= (length put) (consume key bytes)))
          (should (= (length other-put) (consume other other-put)))
          (let* ((second (edit "Revised" (list first)))
                 (families `(("café-β" "live" "root" 1) ("neighbor" "live" ,second 1)))
                 (held (list (length put) (length other-put) families
                             (list (list (org-glance-version:data-file source "root") "available")))))
            (dolist (complete '(nil t))
              (org-glance-cache:reconcile-inventory graph complete)
              (org-glance-change-log-test--check-private graph))
            (let* ((observed (read-state))
                   (pending (consume key bytes)))
              (org-glance-change-log-test--deliver-part root 'local notice "data.org")
              (let ((retry (consume key bytes)))
                (should (equal held observed))
                (should (equal (length put) pending))
                (should (equal (length bytes) retry))
                (should (equal (list retry (length other-put) families
                                     (list (list (org-glance-version:data-file dest "root") "available")))
                               (read-state)))))))))))

(ert-deftest org-glance-change-log-wire-census-awaits-missing-destination ()
  "A missing source alone cannot invalidate a verified pending move."
  (org-glance-test:with-graph graph
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (put (apply #'org-glance-change-log:encode notice))
           (bytes (concat put (org-glance-change-log:encode "delete" "café-β" "root"))))
      (let ((default-directory root)
            (git (executable-find "git")))
        (cl-labels ((commit (label)
                      (when git
                        (should (zerop (process-file git nil nil nil "add" "-A")))
                        (should (zerop (process-file git nil nil nil "-c" "user.name=Test"
                                                    "-c" "user.email=test@example.invalid"
                                                    "commit" "-qm" label))))))
          (org-glance-change-log-test--deliver-snapshot root 'portable notice)
          (when git (should (zerop (process-file git nil nil nil "init" "-q"))))
          (commit "Source")
          (org-glance-cache:reconcile-inventory graph t)
          (should (= (length put) (org-glance-cache:consume-log-segment graph key put)))
          (delete-directory (org-glance-change-log-test--family root 'portable notice) t)
          (commit "Source removed")
          (should (= (length put) (org-glance-cache:consume-log-segment graph key bytes)))
          (dolist (complete '(nil t))
            (org-glance-cache:reconcile-inventory graph complete)
            (org-glance-change-log-test--check-private graph)
            (org-glance-cache--with-db graph
              (lambda (db)
                (should (equal (length put) (org-glance-cache:log-cursor db key)))
                (should (equal '(("live" "root" 1))
                               (sqlite-select db "SELECT state,current_version_id,verified FROM headline_family"))))))))
      (org-glance-change-log-test--deliver-snapshot root 'local notice)
      (should (= (length bytes) (org-glance-cache:consume-log-segment graph key bytes))))))

(defun org-glance-change-log-test--held-source (part)
  "Keep admitted evidence when source PART changes during a pending move."
  (org-glance-test:with-graph graph
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (source (org-glance-change-log-test--family root 'portable notice))
           (dest (org-glance-change-log-test--family root 'local notice))
           (file (expand-file-name part (org-glance-version:path source "root")))
           (put (apply #'org-glance-change-log:encode notice))
           (bytes (concat put (org-glance-change-log:encode "delete" "café-β" "root"))))
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (should (= (length put) (org-glance-cache:consume-log-segment graph key put)))
      (should (= (length put) (org-glance-cache:consume-log-segment graph key bytes)))
      (with-temp-buffer
        (if (equal part "meta.json")
            (progn (insert-file-contents file)
                   (search-forward "fixture")
                   (replace-match "different-writer"))
          (insert "* Damaged payload\n"))
        (write-region nil nil file nil 'silent))
      (dolist (complete '(nil t))
        (org-glance-cache:reconcile-inventory graph complete)
        (org-glance-change-log-test--check-private graph)
        (should-not (org-glance-cache:headlines graph))
        (should-not (org-glance-cache:live-headlines graph))
        (org-glance-cache--with-db graph
          (lambda (db)
            (should (equal (length put) (org-glance-cache:log-cursor db key)))
            (should (equal '(("live" 1 "fixture" "available"))
                           (sqlite-select db "SELECT f.state,f.verified,e.producer,p.payload_state FROM headline_family f JOIN headline_event e USING(logical_id) JOIN headline_payload_observation p USING(logical_id,event_id)"))))))
      (copy-file (org-glance-change-log-test--fixture-path (concat "history/root/" part)) file t)
      (make-directory (file-name-directory dest) t)
      (rename-file source dest)
      (should (= (length bytes) (org-glance-cache:consume-log-segment graph key bytes))))))

(ert-deftest org-glance-change-log-wire-census-retains-source-identity ()
  (org-glance-change-log-test--held-source "meta.json"))

(ert-deftest org-glance-change-log-wire-census-retains-source-payload ()
  (org-glance-change-log-test--held-source "data.org"))

(ert-deftest org-glance-change-log-wire-census-generic-replacement-resets ()
  "A generic replacement cannot import the staged cache's private position."
  (org-glance-test:with-graph graph
    (let* ((key "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")
           (root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (put (apply #'org-glance-change-log:encode notice))
           (stage (expand-file-name "replacement.sqlite" root)))
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (should (= (length put) (org-glance-cache:consume-log-segment graph key put)))
      (org-glance-cache--with-db graph
        (lambda (db) (sqlite-execute db "VACUUM INTO ?" (vector stage))))
      (org-glance-cache:publish-staged (org-glance-cache:path graph) stage)
      (let ((db (sqlite-open (org-glance-cache:path graph))))
        (unwind-protect
            (progn
              (should-not (org-glance-cache:log-cursor db key))
              (should-not (sqlite-select db "SELECT name FROM sqlite_master WHERE name=?"
                                         (vector org-glance-cache--log-cursor-table)))
              (should (equal '(("live" "root" 1))
                             (sqlite-select db "SELECT state,current_version_id,verified FROM headline_family"))))
          (sqlite-close db)))
      (should (= (length put) (org-glance-cache:consume-log-segment graph key put))))))

(cl-defmacro org-glance-change-log-test--cold (graph &rest body)
  (declare (indent 1))
  `(org-glance-test:with-graph ,graph
     (org-glance-cache:close-readers ,graph)
     (delete-file (org-glance-cache:path ,graph))
     ,@body))

(defconst org-glance-change-log-test--portable
  "portable/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")

(defconst org-glance-change-log-test--local
  "local/8f9769d9-e0b2-6b62-6790-111abca2f2a1/00000000.jsonl")

(defun org-glance-change-log-test--published (graph)
  (let ((db (sqlite-open (org-glance-cache:path graph))))
    (unwind-protect
        (list (org-glance-cache:log-cursor db org-glance-change-log-test--portable)
              (org-glance-cache:log-cursor db org-glance-change-log-test--local)
              (when (sqlite-select db "SELECT name FROM sqlite_master WHERE name='headline_family'")
                (sqlite-select db "SELECT logical_id,current_version_id,verified FROM headline_family ORDER BY logical_id")))
      (sqlite-close db))))

(ert-deftest org-glance-change-log-wire-bootstrap-move ()
  "Verify a moved Snapshot and an unannounced neighbor before draining a child."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (child '("put" "café-β" "sibling-a"))
           (put (apply #'org-glance-change-log:encode notice))
           (old (concat put (org-glance-change-log:encode "delete" "café-β" "root")))
           (new (concat put (apply #'org-glance-change-log:encode child)))
           (neighbor (org-glance-change-log-test--family root 'portable '(nil "neighbor")))
           (event (org-glance-version:id
                   (org-glance-version:write-snapshot
                    neighbor "neighbor" nil "test"
                    "* Neighbor\n:PROPERTIES:\n:ORG_GLANCE_ID: neighbor\n:END:\n")))
           (calls 0))
      (org-glance-change-log-test--deliver-snapshot root 'local notice)
      (org-glance-cache:bootstrap-log-cache
       graph
       (lambda ()
         (cl-incf calls)
         (when (= calls 2)
           (should (equal (list 63 30 (list '("café-β" "root" 1)
                                            (list "neighbor" event 1)))
                          (org-glance-change-log-test--published graph)))
           (org-glance-change-log-test--deliver-snapshot root 'local child))
         (list (cons org-glance-change-log-test--portable old)
               (cons org-glance-change-log-test--local
                     (if (= calls 1) (substring new 0 -1) new)))))
      (should (= calls 2))
      (should (equal (list 63 65 (list '("café-β" "sibling-a" 1)
                                       (list "neighbor" event 1)))
                     (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-bootstrap-delayed-move ()
  "Resume at the old put after the only remaining authority arrives."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (key org-glance-change-log-test--portable)
           (bytes (concat (apply #'org-glance-change-log:encode notice)
                          (org-glance-change-log:encode "delete" "café-β" "root"))))
      (org-glance-cache:bootstrap-log-cache graph (lambda () (list (cons key bytes))))
      (should (equal '(0 nil nil) (org-glance-change-log-test--published graph)))
      (org-glance-change-log-test--deliver-part root 'local notice "meta.json")
      (should (= 0 (org-glance-cache:consume-log-segment graph key bytes)))
      (org-glance-change-log-test--deliver-part root 'local notice "data.org")
      (should (= 0 (org-glance-cache:consume-log-segment graph key bytes)))
      (let ((org-glance-cache--recovery-publication-hook
             (lambda ()
               (org-glance-cache:consume-log-segment
                graph org-glance-change-log-test--local
                (apply #'org-glance-change-log:encode notice)))))
        (should-error (org-glance-cache:reconcile-log-cache
                       graph (lambda () (list (cons key bytes))))))
      (should (equal '(0 30 (("café-β" "root" 1)))
                     (org-glance-change-log-test--published graph)))
      (org-glance-cache:reconcile-log-cache graph (lambda () (list (cons key bytes))))
      (should (equal '(63 30 (("café-β" "root" 1)))
                     (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-bootstrap-incomplete-history ()
  "Hold a child with missing ancestry even when its own bytes verify."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "sibling-a"))
           (key org-glance-change-log-test--portable)
           (bytes (apply #'org-glance-change-log:encode notice)))
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (org-glance-cache:bootstrap-log-cache graph (lambda () (list (cons key bytes))))
      (should (equal 0 (car (org-glance-change-log-test--published graph))))
      (org-glance-change-log-test--deliver-snapshot root 'portable '("put" "café-β" "root"))
      (should (= 35 (org-glance-cache:consume-log-segment graph key bytes))))))

(ert-deftest org-glance-change-log-wire-bootstrap-rollback ()
  "Interrupt the live commit, restart, and refuse a rewind."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (put (apply #'org-glance-change-log:encode notice))
           (capture (lambda () (list (cons org-glance-change-log-test--portable put)
                                     (cons org-glance-change-log-test--local ""))))
           (commit (symbol-function 'sqlite-commit))
           publishing interrupted)
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (let ((org-glance-cache--recovery-publication-hook (lambda () (setq publishing t))))
        (cl-letf (((symbol-function 'sqlite-commit)
                   (lambda (db)
                     (when publishing
                       (setq interrupted t)
                       (error "Interrupted publication"))
                     (funcall commit db))))
          (should-error (org-glance-cache:bootstrap-log-cache graph capture))))
      (should interrupted)
      (should (equal '(nil nil nil) (org-glance-change-log-test--published graph)))
      (org-glance-cache:bootstrap-log-cache graph capture)
      (should-error (org-glance-cache:bootstrap-log-cache graph #'ignore))
      (should (equal '(30 0 (("café-β" "root" 1)))
                     (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-bootstrap-rival ()
  "Preserve a competing first cursor installed while preparing the census."
  (org-glance-change-log-test--cold graph
    (let* ((notice '("put" "café-β" "root"))
           (put (apply #'org-glance-change-log:encode notice))
           (org-glance-cache--recovery-publication-hook
            (lambda ()
              (let (org-glance-cache--recovery-publication-hook)
                (org-glance-cache:consume-log-segment
                 graph org-glance-change-log-test--portable put)))))
      (org-glance-change-log-test--deliver-snapshot
       (org-glance-graph:directory graph) 'portable notice)
      (should-error (org-glance-cache:bootstrap-log-cache
                     graph (lambda () (list (cons org-glance-change-log-test--local "")))))
      (should (equal '(30 nil (("café-β" "root" 1)))
                     (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-bootstrap-restart ()
  "Keep a legacy title and resume an incomplete segment after publication."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (key org-glance-change-log-test--portable)
           (put (apply #'org-glance-change-log:encode notice))
           published)
      (org-glance-test:write (f-join (org-glance-graph:headline-data-path graph "legacy")
                                     "data.org")
                             "* Legacy\n")
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (should-error
       (org-glance-cache:bootstrap-log-cache
        graph
        (lambda ()
          (when published (error "Interrupted after publication"))
          (setq published t)
          (list (cons key (substring put 0 -1))))))
      (org-glance-cache:close-readers graph)
      (should (equal 0 (car (org-glance-change-log-test--published graph))))
      (should (equal "Legacy" (org-glance-headline-metadata:title
                               (org-glance-cache:headline graph "legacy"))))
      (should (= 30 (org-glance-cache:consume-log-segment graph key put))))))

(ert-deftest org-glance-change-log-wire-bootstrap-unsafe ()
  "Refuse ambiguous segment identities and hold unsafe wire records."
  (org-glance-change-log-test--cold graph
    (let ((key org-glance-change-log-test--portable)
          (unsafe (org-glance-change-log-test--fixture "v1-unsafe-identifiers.jsonl")))
      (dolist (input (list (list (cons "../bad" unsafe))
                           (list (cons key unsafe) (cons key unsafe))))
        (should-error (org-glance-cache:bootstrap-log-cache graph (lambda () input))))
      (org-glance-cache:bootstrap-log-cache graph (lambda () (list (cons key unsafe))))
      (should (equal '(0 nil nil) (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-bootstrap-new-segment ()
  "Drain a concurrent writer even while another segment waits for History."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (pending (cons org-glance-change-log-test--portable
                          (org-glance-change-log:encode "put" "missing" "root")))
           (new (cons org-glance-change-log-test--local
                      (apply #'org-glance-change-log:encode notice)))
           (calls 0))
      (org-glance-cache:bootstrap-log-cache
       graph
       (lambda ()
         (if (= (cl-incf calls) 1)
             (list pending)
           (org-glance-change-log-test--deliver-snapshot root 'local notice)
           (list pending new))))
      (should (equal '(0 30 (("café-β" "root" 1)))
                     (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-bootstrap-source-changes ()
  "Roll back if a verified Snapshot becomes a symlink during preparation."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (family (org-glance-change-log-test--family root 'portable notice))
           (file (org-glance-version:data-file family "root"))
           (key org-glance-change-log-test--portable)
           (put (apply #'org-glance-change-log:encode notice))
           (org-glance-cache--recovery-publication-hook
            (lambda ()
              (rename-file file (concat file ".saved"))
              (make-symbolic-link (concat file ".saved") file))))
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (should-error (org-glance-cache:bootstrap-log-cache graph (lambda () (list (cons key put)))))
      (should (file-symlink-p file))
      (should (equal '(nil nil nil) (org-glance-change-log-test--published graph))))))

(ert-deftest org-glance-change-log-wire-census-retains-tombstone ()
  "Preserve an admitted Tombstone when a producer changes under the same ID."
  (dolist (mode '(complete explicit upgrade first-segment))
    (org-glance-test:with-graph graph
      (let* ((root (org-glance-graph:directory graph))
             (notice '("delete" "café-β" "tombstone"))
             (key org-glance-change-log-test--portable)
             (bytes (if (eq mode 'complete)
                        (org-glance-change-log-test--fixture "v1.jsonl")
                      (apply #'org-glance-change-log:encode notice)))
             (family (org-glance-change-log-test--family root 'portable notice))
             (path (f-join family "versions" "tombstone" "meta.json")))
        (dolist (event '("root" "sibling-a" "sibling-b"))
          (let ((snapshot (list "put" "café-β" event)))
            (if (eq mode 'complete)
                (org-glance-change-log-test--deliver-snapshot root 'portable snapshot)
              (org-glance-change-log-test--deliver-part root 'portable snapshot "meta.json"))))
        (org-glance-change-log-test--deliver-part root 'portable notice "meta.json")
        (if (eq mode 'first-segment)
            (progn
              (org-glance-cache:close-readers graph)
              (delete-file (org-glance-cache:path graph))
              (org-glance-cache:bootstrap-log-cache graph #'ignore))
          (should (= (length bytes) (org-glance-cache:consume-log-segment graph key bytes))))
        (cl-labels ((accepted ()
                      (org-glance-cache--with-db
                       graph
                       (lambda (db)
                         (list (org-glance-cache:log-cursor db key)
                               (sqlite-select db "SELECT envelope FROM headline_event WHERE event_id='tombstone'"))))))
          (let* ((before (accepted))
                 (original (f-read-text path))
                 (tail (if (car before) (concat bytes bytes) bytes))
                 (capture (lambda () (list (cons key tail)))))
            (should (cadr before))
            (when (eq mode 'upgrade)
              ;; Version 608089f retained the envelope this way after disappearance.
              (org-glance-cache--with-db
               graph
               (lambda (db)
                 (sqlite-execute db "UPDATE headline_family SET verified=0,reconciled_epoch=?"
                                 (vector (secure-hash 'sha256 ""))))))
            (org-glance-test:write path (string-replace "fixture" "another" original))
            (if (eq mode 'complete)
                (org-glance-cache:reconcile-inventory graph t)
              (org-glance-cache:reconcile-log-cache graph capture))
            (should (equal (if (eq mode 'first-segment) (cons 0 (cdr before)) before)
                           (accepted)))
            (org-glance-test:write path original)
            (org-glance-cache:reconcile-log-cache graph capture)
            (should (equal (cons (length tail) (cdr before)) (accepted)))))))))

(defun org-glance-change-log-test--prior-admission (mode)
  "Keep live evidence in MODE through source loss and a later passive census."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("put" "café-β" "root"))
           (key org-glance-change-log-test--portable)
           (put (apply #'org-glance-change-log:encode notice))
           (family (org-glance-change-log-test--family root 'portable notice))
           (away (f-join root "away"))
           (path (f-join family "versions" "root" "meta.json")))
      (org-glance-change-log-test--deliver-snapshot root 'portable notice)
      (if (eq mode 'legacy)
          (org-glance-cache:reconcile-inventory graph t)
        (org-glance-cache:bootstrap-log-cache graph #'ignore))
      (rename-file family away)
      (org-glance-cache:reconcile-inventory graph t)
      (rename-file away family)
      (org-glance-test:write path (string-replace "fixture" "another" (f-read-text path)))
      (unless (eq mode 'legacy)
        (org-glance-cache:reconcile-inventory graph t))
      (org-glance-cache:reconcile-log-cache graph (lambda () (list (cons key put))))
      (should (equal 0 (car (org-glance-change-log-test--published graph))))
      (org-glance-cache:reconcile-inventory graph t)
      (org-glance-cache--with-db
       graph
       (lambda (db)
         (should (equal '(("fixture"))
                        (sqlite-select db "SELECT producer FROM headline_event WHERE event_id='root'")))
         (should (equal 0 (org-glance-cache:log-cursor db key))))))))

(ert-deftest org-glance-change-log-wire-bootstrap-prior-admission ()
  (org-glance-change-log-test--prior-admission 'cold))

(ert-deftest org-glance-change-log-wire-bootstrap-legacy-admission ()
  (org-glance-change-log-test--prior-admission 'legacy))

(ert-deftest org-glance-change-log-wire-census-deleted-idle ()
  "Recheck the deleted Leaf even when no event directory changed."
  (org-glance-change-log-test--cold graph
    (let* ((root (org-glance-graph:directory graph))
           (notice '("delete" "café-β" "tombstone"))
           (key org-glance-change-log-test--portable)
           (bytes (apply #'org-glance-change-log:encode notice))
           (family (org-glance-change-log-test--family root 'portable notice))
           (payload (org-glance-version:data-file family "tombstone"))
           (meta (f-join family "versions" "tombstone" "meta.json")))
      (dolist (event '("root" "sibling-a" "sibling-b" "tombstone"))
        (org-glance-change-log-test--deliver-part
         root 'portable (list nil "café-β" event) "meta.json"))
      (org-glance-cache:bootstrap-log-cache graph (lambda () (list (cons key bytes))))
      (cl-labels ((current ()
                    (org-glance-cache--with-db graph
                      (lambda (db)
                        (sqlite-select db "SELECT state,reconciled_epoch IS NOT NULL FROM headline_family")))))
        (should (equal '(("deleted" 1)) (current)))
        (let ((original (f-read-text meta)))
          (org-glance-test:write meta (string-replace "fixture" "another" original))
          (org-glance-cache:reconcile-inventory graph)
          (should (equal '(("deleted" 0)) (current)))
          (org-glance-test:write meta original)
          (org-glance-cache:reconcile-inventory graph)
          (should (equal '(("deleted" 1)) (current))))
        (org-glance-test:write payload "* Unexpected\n")
        (org-glance-cache:reconcile-inventory graph)
        (should (equal '(("deleted" 0)) (current)))
        (delete-file payload)
        (org-glance-cache:reconcile-inventory graph)
        (should (equal '(("deleted" 1)) (current)))))))

(provide 'test-change-log-interop)
;;; test-change-log-interop.el ends here
