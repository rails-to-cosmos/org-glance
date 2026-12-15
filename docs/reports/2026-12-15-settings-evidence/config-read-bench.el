;;; Settings read comparison -*- lexical-binding: t -*-
(require 'test-helpers)
(require 'org-glance-config)
(require 'benchmark)
(let* ((process-environment (copy-sequence process-environment))
       (config-root (make-temp-file "settings-bench-" t)))
  (unwind-protect
      (progn
        (setenv "GLANCE_CONFIG_FILE" (expand-file-name "config.json" config-root))
        (setenv "XDG_CONFIG_HOME" config-root)
        (org-glance-test:with-graph graph
          (org-glance-test:publish-config graph
           "{\"format\":1,\"todoCycles\":[{\"active\":[\"TODO\",\"PLAN\"],\"inactive\":[\"DONE\"]}],\"workflowGraphTags\":{\"gate\":\"review\"},\"tags\":{\"review\":{\"storage\":\"local\"}}}")
          (dolist (workload '(("current" 50000 . org-glance-config:current)
                              ("cache-key" 50000 . org-glance-config:cache-key)
                              ("unchanged-refresh" 100 . org-glance-config:refresh)))
            (let ((count (cadr workload)) (run (cddr workload)) samples gc-times gc-counts)
              (dotimes (_ 100) (funcall run graph))
              (dotimes (_ 15)
                (garbage-collect)
                (let* ((result (benchmark-run 1 (dotimes (_ count) (funcall run graph))))
                       (us (* 1000000.0 (/ (car result) count))))
                  (push us samples)
                  (push (nth 1 result) gc-counts)
                  (push (nth 2 result) gc-times)))
              (let ((ordered (sort (copy-sequence samples) #'<)))
                (princ (json-serialize
                        `((workload . ,(car workload)) (iterations . ,count)
                          (unit . "us/op") (p50 . ,(nth 7 ordered))
                          (p95 . ,(nth 14 ordered)) (samples . ,(vconcat (nreverse samples)))
                          (gcCounts . ,(vconcat (nreverse gc-counts)))
                          (gcSeconds . ,(vconcat (nreverse gc-times))))))
                (terpri))))))
    (delete-directory config-root t)))
