;;; reload.el --- In-process source update over live cache reader -*- lexical-binding:t -*-
(require 'org-glance-cache)
(defvar org-glance-cache-classify-on-read)
(ert-deftest o4-live-reader-upgrade ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "item" "* TODO Existing :work:"))
    (let* ((held (org-glance-cache:headlines graph))
           (reader (car org-glance-cache--readers))
           (target (getenv "O4_TARGET"))
           (scenario (getenv "O4_SCENARIO")))
      (should (equal "Existing" (org-glance-headline-metadata:title (car held))))
      (should (integerp (aref reader 4)))
      (message "Warmed reader length=%S projection-version=%S" (length reader) (aref reader 4))
      (dolist (name (if (getenv "O4_SINGLE") '("org-glance-cache")
                      '("org-glance-headline" "org-glance-graph" "org-glance-tag-config"
                        "org-glance-config" "org-glance-cache" "org-glance-checkpoint")))
        (load (expand-file-name (concat "src/data/" name ".el") target) nil t t))
      (message "Reader after source reload retained=%S new-layout-length=%S"
               (and (memq reader org-glance-cache--readers) t)
               (length (funcall (symbol-function 'org-glance-cache--make-reader))))
      (when (getenv "O4_RETIRE") (org-glance-cache:close-readers))
      (let* ((org-glance-cache-classify-on-read (equal scenario "classified"))
             (rows (pcase scenario
                     ("authority" (plist-get (org-glance-cache:authority graph) :headlines))
                     ("states" (progn (should (equal '("TODO") (org-glance-graph:states graph)))
                                      (org-glance-cache:headlines graph)))
                     (_ (org-glance-cache:headlines graph)))))
        (should (equal "Existing" (org-glance-headline-metadata:title (car rows))))
        (should (equal "Existing" (org-glance-headline-metadata:title (car held))))))))
