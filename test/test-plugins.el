;;; test-plugins.el --- Tests for the plugin loader  -*- lexical-binding: t -*-

(require 'test-helpers)

(ert-deftest org-glance-test:plugins-loader-is-demoted ()
  "`org-glance--load-plugins' requires each listed plugin.
An unknown or broken one is skipped without breaking init (invariant 9)."
  (let ((org-glance-plugins '(no-such-plugin-xyz)))
    (org-glance--load-plugins))                    ; must not signal
  (let* ((loaded nil)
         (org-glance-plugins '(fake)))
    (cl-letf (((symbol-function 'require)
               (lambda (feature &rest _) (setq loaded feature))))
      (org-glance--load-plugins))
    (should (eq 'org-glance-fake loaded))))

(ert-deftest org-glance-test:plugin-enable-reports-missing-package ()
  "Enabling a plugin whose package is absent errors and records nothing."
  (let ((org-glance-plugins nil))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "nope-xyz")))
      (should-error (call-interactively #'org-glance-plugin-enable) :type 'user-error))
    (should-not org-glance-plugins)))

(ert-deftest org-glance-test:plugin-enable-records-and-loads ()
  "A present plugin loads and joins `org-glance-plugins'; batch skips saving."
  (let ((org-glance-plugins nil))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fake"))
              ((symbol-function 'require) (lambda (&rest _) t)))
      (call-interactively #'org-glance-plugin-enable))
    (should (equal '(fake) org-glance-plugins))))

(ert-deftest org-glance-test:plugin-enable-nothing-left-to-offer ()
  "With every known plugin already enabled, `I' reports that and never prompts."
  (let ((org-glance-plugins (copy-sequence org-glance-plugins-available))
        (prompted nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (setq prompted t) "")))
      (should-error (call-interactively #'org-glance-plugin-enable) :type 'user-error))
    (should-not prompted)))

(ert-deftest org-glance-test:plugin-disable ()
  "`U' drops the chosen plugin from `org-glance-plugins'; batch skips saving.
With none enabled it reports so and never prompts."
  (let ((org-glance-plugins '(fake other)))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fake")))
      (call-interactively #'org-glance-plugin-disable))
    (should (equal '(other) org-glance-plugins)))
  (let ((org-glance-plugins nil)
        (prompted nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _) (setq prompted t) "")))
      (should-error (call-interactively #'org-glance-plugin-disable) :type 'user-error))
    (should-not prompted)))

(ert-deftest org-glance-test:status-plugin-health ()
  "Observe plugin failures, recovery and graph-specific findings passively."
  (org-glance-test:with-graph graph
    (let ((root (org-glance-graph:directory graph))
          (org-glance-plugins '(canary))
          (org-glance--plugin-load-failures nil)
          (org-glance-health--plugin-evidence nil)
          (feature (symbol-function 'featurep))
          (original-require (symbol-function 'require))
          (attempts 0)
          loaded)
      (cl-letf (((symbol-function 'featurep)
                 (lambda (name &rest args)
                   (if (eq name 'org-glance-canary) loaded (apply feature name args))))
                ((symbol-function 'require)
                 (lambda (name &rest args)
                   (if (eq name 'org-glance-canary)
                       (progn (cl-incf attempts) (if loaded name (error "Canary plugin error")))
                     (apply original-require name args)))))
        (should (= 1 (plist-get (org-glance-health:plugins root) :unloaded)))
        (should-not (org-glance-health:publish-plugin-health 'canary root 'service 'ready))
        (org-glance--load-plugins)
        (should (= 1 (plist-get (org-glance-health:plugins root) :failed)))
        (setq loaded t)
        (should (= 1 (plist-get (org-glance-health:plugins root) :loaded)))
        (org-glance-plugin-enable 'canary)
        (let ((state (org-glance-health:plugins root)))
          (should (= 1 (plist-get state :loaded)))
          (should (zerop (plist-get state :failed))))
        (should (org-glance-health:publish-plugin-health 'canary root 'service 'unavailable))
        (let ((row (org-glance-health:plugins root)))
          (should (eq 'unavailable (plist-get row :state)))
          (should (= 1 (plist-get row :unavailable)))
          (should (eq 'unknown (plist-get (org-glance-health:attention (list row)) :state))))
        (should (org-glance-health:publish-plugin-health 'canary root 'service 'ready))
        (should (org-glance-health:publish-plugin-health 'canary root 'service 'attention 7))
        (should-not (org-glance-health:publish-plugin-health 'canary root 'private-key 'ready))
        (should-not (org-glance-health:publish-plugin-health 'canary root 'storage "Private text"))
        (should-not (org-glance-health:publish-plugin-health 'canary root 'storage 'ready -1))
        (with-temp-directory peer
          (should (zerop (plist-get (org-glance-health:plugins peer) :contributions))))
        (save-window-excursion
          (org-glance-test:with-open dashboard (org-glance-status root)
            (with-current-buffer dashboard
              (call-interactively (key-binding (kbd "g")))
              (should (table-view--goto-id "health:plugins"))
              (let ((row (org-glance-health:plugins root)))
                (should (eq 'attention (plist-get row :state)))
                (should (= 1 (plist-get row :contributions))))
              (org-glance-test:with-open share (org-glance-status-report root)
                (with-current-buffer share
                  (should (string-match-p "plugins" (buffer-string)))
                  (should-not (string-match-p "canary" (buffer-string))))))))
        (should (= 2 attempts))
        (org-glance-plugin-disable 'canary)
        (should-not (org-glance-health:publish-plugin-health 'canary root 'service 'attention))
        (should (zerop (plist-get (org-glance-health:plugins root) :contributions)))))))

(ert-deftest org-glance-test:status-plugin-bounds ()
  "Bound registration, filtering and retained plugin observations."
  (with-temp-directory root
    (let ((org-glance-plugins (make-list (1+ org-glance-health--plugin-limit) 'cache))
          (org-glance-health--plugin-evidence nil))
      (should (plist-get (org-glance-health:plugins root) :truncated))
      (should-not (org-glance-health:publish-plugin-health
                   'cache root 'service 'ready (1+ org-glance-health--plugin-count-limit)))
      (dotimes (index (1+ org-glance-health--plugin-evidence-limit))
        (should (org-glance-health:publish-plugin-health
                 'cache (f-join root (number-to-string index)) 'service 'ready)))
      (should (= org-glance-health--plugin-evidence-limit
                 (length org-glance-health--plugin-evidence)))
      (should-not (directory-files root nil directory-files-no-dot-files-regexp)))))

(ert-deftest org-glance-test:transient-plugins-description ()
  "The System heading names enabled plugins and marks those that failed to load.
Report load failures without retrying the plugin (invariant 9)."
  (let ((org-glance-plugins nil))
    (should (string-search org-glance-transient--no-plugins-label
                           (org-glance-transient--plugins-description))))
  (let ((org-glance-plugins '(no-such-plugin-xyz)))
    (should (string-search (format org-glance-transient--plugin-not-loaded-format
                                   'no-such-plugin-xyz)
                           (org-glance-transient--plugins-description))))
  (let ((org-glance-plugins '(fake)))
    (cl-letf (((symbol-function 'featurep)
               (lambda (f &rest _) (eq f 'org-glance-fake))))
      (let ((text (org-glance-transient--plugins-description)))
        (should (s-contains? "fake" text))
        (should-not (string-search (format org-glance-transient--plugin-not-loaded-format 'fake)
                                   text))))))

(provide 'test-plugins)
;;; test-plugins.el ends here
