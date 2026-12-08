(setq org-glance-clipboard-osx--publisher
      (with-temp-buffer
        (insert-file-contents (expand-file-name "declared-publisher.js"
                                         (file-name-directory load-file-name)))
        (string-replace "$.NSPasteboard.pasteboardWithName('org.glance.review.debug')"
                        "$.NSPasteboard.generalPasteboard" (buffer-string))))
(ert-run-tests-batch-and-exit "clipboard-mac-native")
