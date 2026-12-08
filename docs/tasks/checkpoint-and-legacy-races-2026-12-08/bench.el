;;; bench.el --- Checkpoint and migration timing fixtures -*- lexical-binding: t; -*-

(require 'bench-runner)
(require 'org-glance-checkpoint)

(defun og-review-bench-title-fingerprint (titles)
  (unless (= (length titles) org-glance-bench--size)
    (error "Checkpoint has wrong headline count"))
  (org-glance-bench:fingerprint (sort titles #'string<)))

(defun og-review-bench-seal ()
  (org-glance-test:with-graph graph
    (org-glance-bench:build graph org-glance-bench--size)
    (org-glance-cache:reconcile-inventory graph t)
    (org-glance-bench:measure
     "authority" "seal checkpoint"
     (lambda () (org-glance-checkpoint:seal graph "synthetic-bench"))
     :before
     (lambda ()
       (let ((dir (org-glance-checkpoint--root graph)))
         (when (file-directory-p dir) (delete-directory dir t))))
     :fingerprint
     (lambda (receipt)
       (let* ((artifact (org-glance-checkpoint--decode
                         (org-glance-checkpoint--decompress
                          (org-glance-checkpoint--read-bytes
                           (plist-get receipt :object)))))
              (table (cl-find "headline" (plist-get artifact :tables)
                              :key (lambda (entry) (plist-get entry :name))
                              :test #'equal))
              (titles (mapcar (lambda (row)
                                (org-glance-checkpoint--row-value table row "title"))
                              (plist-get table :rows))))
         (og-review-bench-title-fingerprint titles)))
     :counters
     (lambda (receipt)
       (let ((descriptor (org-glance-checkpoint--decode
                          (org-glance-checkpoint--read-bytes
                           (plist-get receipt :descriptor)))))
         (list :rows (plist-get receipt :rows)
               :authority-files (length (plist-get (plist-get descriptor :source) :files))))))
    (org-glance-bench:measure
     "authority" "hydrate exact checkpoint"
     (lambda () (org-glance-checkpoint:hydrate graph))
     :before
     (lambda ()
       (org-glance-cache:close-readers graph)
       (let ((cache (org-glance-cache:path graph)))
         (dolist (suffix '("" "-wal" "-shm"))
           (let ((path (concat cache suffix)))
             (when (file-exists-p path) (delete-file path))))))
     :fingerprint
     (lambda (receipt)
       (unless (eq 'exact (plist-get receipt :kind)) (error "Expected exact hydration"))
       (og-review-bench-title-fingerprint
        (mapcar #'org-glance-headline-metadata:title
                (plist-get (org-glance-cache:authority graph) :headlines))))
     :counters (lambda (receipt) (list :rows (plist-get receipt :rows))))))

(defun og-review-bench-migrate ()
  (org-glance-test:with-graph graph
    (let ((paths
           (cl-loop for i below org-glance-bench--size
                    for id = (format "legacy-%06d" i)
                    for dir = (org-glance-graph:headline-data-path graph id)
                    collect (cons dir
                                  (format "* Legacy %d\n:PROPERTIES:\n:ORG_GLANCE_ID: %s\n:END:\n"
                                          i id)))))
      (org-glance-bench:measure
       "authority" "migrate legacy roots"
       (lambda () (org-glance-graph:migrate-versions graph))
       :before
       (lambda ()
         (dolist (entry paths)
           (let* ((dir (car entry))
                  (versions (f-join dir "versions")))
             (when (file-directory-p versions) (delete-directory versions t))
             (org-glance-test:write (f-join dir "data.org") (cdr entry)))))
       :fingerprint #'org-glance-bench:fingerprint
       :counters
       (lambda (migrated)
         (list :migrated migrated
               :published (cl-loop for (dir . _) in paths
                                   sum (length (org-glance-version:inventory dir)))
               :remaining-legacy (cl-count-if
                                  (lambda (entry)
                                    (file-regular-p (f-join (car entry) "data.org")))
                                  paths)))))))

(defun og-review-bench-authority ()
  (let ((org-glance-bench--size (car org-glance-bench:sizes)))
    (og-review-bench-seal)
    (og-review-bench-migrate)))

(with-eval-after-load 'bench-runner
  (add-to-list 'org-glance-bench:harnesses
               '(authority "bench-runner" og-review-bench-authority)))
