;;; test-config-state.el --- Native settings snapshots -*- lexical-binding: t -*-

(require 'ert)
(require 'test-config-env
         (expand-file-name "test-config-env.el" (file-name-directory load-file-name)))
(require 'test-helpers)
(require 'org-glance-config)

(ert-deftest org-glance-config-state-test-warm-read-work ()
  (let* ((org-glance-configuration '(("todoCycles" . [(("active" . ["PLAN(p!)"]))])))
         (snapshot (org-glance-config-state:read nil))
         (unexpected (lambda (&rest _) (ert-fail "Warm read performed I/O or rebuilt a snapshot"))))
    (cl-letf (((symbol-function 'directory-files) unexpected)
              ((symbol-function 'insert-file-contents) unexpected)
              ((symbol-function 'insert-file-contents-literally) unexpected)
              ((symbol-function 'org-glance-config-state:from-alist) unexpected))
      (dotimes (_ 100)
        (should (eq snapshot (org-glance-config-state:read nil snapshot)))))))

(ert-deftest org-glance-config-state-test-native-values-and-detached-observation ()
  (let* ((word (copy-sequence "PLAN"))
         (org-glance-configuration
          `(("future" . [9007199254740993 :false t "文🙂"])
            ("tree" . (("repositoryAutosync" . :false)))
            ("todoCycles" . [(("active" . [,word]) ("inactive" . []))])))
         (held (org-glance-config-state:read nil))
         (object (org-glance-config-state:object held))
         (cycle (aref (gethash "todoCycles" object) 0)))
    (should (equal [9007199254740993 :false t "文🙂"] (gethash "future" object)))
    (should (eq :false (gethash "repositoryAutosync" (gethash "tree" object))))
    (should (equal [] (gethash "inactive" cycle)))
    (should-not (gethash "format" object))
    (should (equal (org-glance-config-state:revision held)
                   (org-glance-config-state:revision
                    (org-glance-config-state:from-alist (reverse org-glance-configuration)))))
    (aset word 0 ?S)
    (let ((next (org-glance-config-state:read nil held)))
      (should (equal ["PLAN"] (gethash "active" cycle)))
      (should (equal ["SLAN"] (gethash "active" (aref (gethash "todoCycles"
                                                             (org-glance-config-state:object next)) 0))))
      (should-not (equal (org-glance-config-state:revision held)
                         (org-glance-config-state:revision next))))))

(ert-deftest org-glance-config-state-test-rejects-malformed-settings ()
  (dolist (bad '([1] ((tree . t)) (("x" . 0) ("x" . 1))
                 (("tree" . (("duplicate" . :false) ("duplicate" . "again"))))
                 (("todoCycles" . ("PLAN"))) (("x" . invalid))))
    (should-error (org-glance-config-state:from-alist bad) :type 'org-glance-config-error))
  (let ((cycle (vector nil)))
    (aset cycle 0 cycle)
    (should-error (org-glance-config-state:from-alist (list (cons "loop" cycle)))
                  :type 'org-glance-config-error)))

(ert-deftest org-glance-config-state-test-checks-revision-before-and-after-callback ()
  (let ((org-glance-configuration nil)
        (custom-file nil)
        (peer '(("template" . "* Peer"))))
    (should-not (org-glance-config-state:revision (org-glance-config-state:read nil)))
    (should-error
     (org-glance-config-state:write
      nil :expected nil :change (lambda (object)
                                  (puthash "template" "* Mine" object)
                                  (setq org-glance-configuration peer)
                                  object))
     :type 'org-glance-config-conflict)
    (should-error
     (org-glance-config-state:write
      nil :expected nil :change (lambda (_) (ert-fail "Stale callback ran")))
     :type 'org-glance-config-conflict)
    (should (eq peer org-glance-configuration))))

(ert-deftest org-glance-config-state-test-failed-publication-preserves-original ()
  (let* ((org-glance-configuration '(("tree" . (("inboxTag" . "before")))))
         (before (org-glance-config-state:read nil))
         (revision (org-glance-config-state:revision before))
         (custom-file (expand-file-name "custom.el" temporary-file-directory)))
    (cl-letf (((symbol-function 'customize-save-variable)
               (lambda (variable value &rest _)
                 (set variable value)
                 (error "Custom save failed"))))
      (should-error
       (org-glance-config-state:write
        nil :expected revision :change (lambda (object)
                                         (puthash "inboxTag" "after" (gethash "tree" object))
                                         object)))
      (should (eq before (org-glance-config-state:read nil before)))
      (should-error
       (org-glance-config-state:write
        nil :expected revision :change (lambda (object)
                                         (puthash "headlineHistoryDepth" -1 (gethash "tree" object))
                                         object))
       :type 'org-glance-config-error)
      (should (eq before (org-glance-config-state:read nil before))))))

(defun org-glance-config-state-test--save-custom (root save)
  "SAVE or reload a Custom file in an isolated Emacs under ROOT."
  (let ((user-init-file (expand-file-name "init.el" root))
        (custom-file (expand-file-name "custom.el" root)))
    (should-not org-glance-configuration)
    (if save
        (org-glance-config-state:write
         nil :expected nil :change (lambda (object) (puthash "template" "* Saved 文" object) object))
      (load custom-file nil t t))
    (should (file-exists-p custom-file))
    (should-not (file-exists-p user-init-file))
    (should (equal '(("template" . "* Saved 文")) org-glance-configuration))))

(ert-deftest org-glance-config-state-test-separate-custom-file ()
  (with-temp-directory root
    (let ((load-path (cons (file-name-directory (symbol-file 'org-glance-config-state-test--save-custom))
                           load-path)))
      (dolist (save '(t nil))
        (with-temp-buffer
          (let* ((command (org-glance--batch-worker-command
                           'org-glance-config-state-test--save-custom (list root save)))
                 (status (apply #'call-process (car command) nil t nil (cdr command))))
            (ert-info ((buffer-string)) (should (zerop status)))))))))

(ert-deftest org-glance-config-state-test-startup-and-save-ignore-glance-files ()
  (with-temp-directory root
    (let* ((process-environment (copy-sequence process-environment))
           (org-glance-directory (expand-file-name "tree" root))
           (org-glance-configuration '(("tree" . (("inboxTag" . "native")))))
           (user-init-file (expand-file-name "init.el" root))
           (custom-file nil)
           (xdg (expand-file-name "xdg" root))
           (explicit (expand-file-name "selected/config.json" root))
           (paths (list explicit
                        (expand-file-name "glance/config.json" xdg)
                        (expand-file-name "glance/Config.hs" xdg)
                        (expand-file-name ".config/glance/config.json" root)
                        (expand-file-name ".config/glance/Config.hs" root)
                        (expand-file-name ".org-glance/config.json" org-glance-directory)
                        (expand-file-name "Config.hs" org-glance-directory)
                        user-init-file))
           accesses)
      (setenv "HOME" root)
      (setenv "XDG_CONFIG_HOME" xdg)
      (dolist (selected (list explicit nil))
        (setenv "GLANCE_CONFIG_FILE" selected)
        (let ((file-name-handler-alist
               (cons (cons (regexp-opt paths)
                           (lambda (operation &rest _)
                             (push operation accesses)
                             (error "Unexpected settings file access")))
                     file-name-handler-alist)))
          (org-glance-init org-glance-directory)
          (let ((graph org-glance-graph))
            (should (equal "native" (gethash "inboxTag" (org-glance-settings:tree
                                                        (org-glance-config:current graph)))))
            (org-glance-config:set-tree-setting
             graph "headlineHistoryDepth" (if selected 4 5)
             :expected (org-glance-config-state:revision (org-glance-config:snapshot graph)))
            (should (= (if selected 4 5) (org-glance-graph--headline-history-depth graph)))))
        (should-not accesses)
        (dolist (path paths) (should-not (file-exists-p path)))))))

(ert-deftest org-glance-config-state-test-refuses-init-as-custom-file ()
  (with-temp-directory root
    (let* ((user-init-file (expand-file-name "init.el" root))
           (custom-file user-init-file)
           (org-glance-configuration nil))
      (org-glance-test:write user-init-file ";; untouched\n")
      (should-error
       (org-glance-config-state:write
        nil :expected nil :change (lambda (object) (puthash "template" "* Save" object) object))
       :type 'user-error)
      (should-not org-glance-configuration)
      (should (equal ";; untouched\n" (f-read-text user-init-file 'utf-8-unix))))))

(when (org-glance-config-test:getenv "BENCH")
  (ert-deftest org-glance-config-state-test-read-baseline ()
    (let ((fixture (org-glance-config-test:getenv "READ_FIXTURE")))
      (unless fixture (ert-skip "Set OG_CONFIG_READ_FIXTURE for timing fixtures"))
      (let* ((org-glance-configuration
              (org-glance-test:config-value (f-read-text fixture 'utf-8-unix)))
             (snapshot (org-glance-config-state:read nil))
             samples)
        (dotimes (_ 20) (org-glance-config-state:read nil snapshot))
        (dotimes (_ 31)
          (let ((before (float-time)))
            (dotimes (_ 100)
              (should (eq snapshot (org-glance-config-state:read nil snapshot))))
            (push (* 10 (- (float-time) before)) samples)))
        (setq samples (nreverse samples))
        (let ((ordered (sort (copy-sequence samples) #'<)))
          (princ (json-serialize
                  `((schema . "org-glance.config-state-read-baseline/1")
                    (runtime . "emacs")
                    (bytes . ,(file-attribute-size (file-attributes fixture)))
                    (warmups . 20) (readsPerSample . 100)
                    (samplesMsPerRead . ,(vconcat samples))
                    (p50Ms . ,(nth 15 ordered)) (p95Ms . ,(nth 29 ordered))
                    (revision . ,(org-glance-config-state:revision snapshot)))))
          (terpri))))))

(provide 'test-config-state)
;;; test-config-state.el ends here
