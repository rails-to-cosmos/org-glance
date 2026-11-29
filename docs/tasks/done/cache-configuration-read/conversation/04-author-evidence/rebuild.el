;;; rebuild.el --- Cache rebuild timing after a settings edit -*- lexical-binding: t; -*-

(require 'bench-graph)

(defun org-glance-cache-rebuild-bench (graph)
  (let ((inhibit-message t)
        (message-log-max nil)
        (stage (symbol-function 'org-glance-cache--reconcile-in-stage))
        (make-process (symbol-function 'make-process))
        (config (org-glance-config-file:path (org-glance-graph:directory graph)))
        samples counters collections pauses)
    (dotimes (index (org-glance-bench:rounds))
      (let* ((plan (cl-evenp index))
             (title (if plan "Title" "PLAN Title"))
             (gc-count 0) (gc-mark 0) (censuses 0) (launches 0)
             pause-samples started count)
        (org-glance-test:write config
         (if plan "{\"format\":1,\"todoCycles\":[{\"active\":[\"PLAN\"]}]}"
           "{\"format\":1}"))
        (garbage-collect)
        (setq gc-count gcs-done gc-mark gc-elapsed)
        (let ((post-gc-hook (cons (lambda ()
                                    (push (* 1000 (- gc-elapsed gc-mark)) pause-samples)
                                    (setq gc-mark gc-elapsed))
                                  post-gc-hook)))
          (cl-letf (((symbol-function 'org-glance-cache--reconcile-in-stage)
                     (lambda (&rest args) (cl-incf censuses) (apply stage args)))
                    ((symbol-function 'make-process)
                     (lambda (&rest args)
                       (when (equal (plist-get args :name) "org-glance-cache-refresh")
                         (cl-incf launches))
                       (apply make-process args))))
            (setq started (float-time)
                  count (org-glance-cache:rebuild graph))
            (push (* 1000 (- (float-time) started)) samples)))
        (push (- gcs-done gc-count) collections)
        (push (apply #'max 0 pause-samples) pauses)
        (push (list :censuses censuses :refresh-worker-launches launches) counters)
        (unless (and (= count 101)
                     (org-glance-cache--configuration-current-p graph)
                     (equal title (org-glance-headline-metadata:title
                                   (org-glance-cache:headline graph "classified"))))
          (error "Rebuild did not publish current settings and all rows"))))
    (princ (concat
            "OG_REBUILD_JSON "
            (json-serialize
             (list :samples-ms (vconcat (nreverse samples))
                   :work (vconcat (nreverse counters))
                   :gc-counts (vconcat (nreverse collections))
                   :max-gc-pause-ms (vconcat (nreverse pauses))))
            "\n"))))

(org-glance-test--run-isolated
 (lambda (_)
   (org-glance-test:with-graph graph
     (org-glance-bench:build graph 100)
     (org-glance-graph:add graph
       (org-glance-test:headline "classified" "* PLAN Title"))
     (org-glance-cache-rebuild-bench graph)))
 nil)
