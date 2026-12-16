;;; worker.el -*- lexical-binding: t; -*-
(require 'org-glance-cache)
(defvar org-glance-cache-classify-on-read)
(defun o4-check-worker (command enabled)
  (org-glance-test:with-graph graph
    (let* ((org-glance-cache-classify-on-read enabled)
           (dir (org-glance-graph:directory graph))
           (marker (expand-file-name "observed" dir))
           (launch (symbol-function 'make-process))
           (probe (prin1-to-string
                   `(progn
                      (require 'org-glance-cache)
                      (advice-add 'org-glance-cache--context-record :before
                                  (lambda (&rest _)
                                    (with-temp-file ,marker
                                      (prin1 org-glance-cache-classify-on-read (current-buffer)))))))))
      (org-glance-version:write-snapshot
       (org-glance-graph:headline-data-path graph "item") "item" nil "test"
       (org-glance-test:org-with-id "* TODO Worker" "item") 0)
      (cl-letf (((symbol-function 'make-process)
                 (lambda (&rest args)
                   (let ((argv (plist-get args :command)))
                     (apply launch (plist-put args :command
                                            (append (butlast argv 2) (list "--eval" probe)
                                                    (last argv 2)))))))
                ((symbol-function 'org-glance--reindex-finished) (if (eq command #'org-glance-reindex) (symbol-function 'org-glance--reindex-finished) #'ignore)))
        (let ((process (if command (funcall command dir)
                         (org-glance-cache:refresh-async graph t)
                         (gethash graph org-glance-cache--refresh-processes))))
          (while (process-live-p process) (accept-process-output process 0.1))
          (when (eq command #'org-glance-reindex) (org-glance-cache--wait-for-refresh graph))
          (unless (zerop (process-exit-status process))
            (ert-fail (with-current-buffer (process-buffer process) (buffer-string))))))
      (let ((db (sqlite-open (org-glance-cache:path graph))))
        (unwind-protect
            (should (equal (make-list (if (eq command #'org-glance-reindex) 1 2) (list (and enabled "array")))
                           (sqlite-select db "SELECT json_type(record,'$._orgHeading') FROM org_headline UNION ALL SELECT json_type(record_payload,'$._orgHeading') FROM headline_projection")))
          (sqlite-close db)))
      (should (equal (format "%S" enabled) (f-read-text marker))))))
(ert-deftest o4-refresh-on () (o4-check-worker nil t))
(ert-deftest o4-rebuild-on () (o4-check-worker #'org-glance-rebuild-cache t))
(ert-deftest o4-reindex-on () (o4-check-worker #'org-glance-reindex t))
(ert-deftest o4-refresh-off () (o4-check-worker nil nil))
(ert-deftest o4-rebuild-off () (o4-check-worker #'org-glance-rebuild-cache nil))
(ert-deftest o4-reindex-off () (o4-check-worker #'org-glance-reindex nil))
