;;; org-glance-clipboard-osx.el --- macOS clipboard availability -*- lexical-binding: t -*-

;;; Commentary:
;; Refuse confidential copying on macOS until crash-safe cleanup is available.

;;; Code:

(defconst org-glance-clipboard-osx--copy-error
  "Confidential copying is unavailable on macOS: crash-safe clipboard cleanup is unsupported")

(defun org-glance-clipboard-osx:copy (_value)
  "Refuse confidential clipboard publication on macOS."
  (user-error "%s" org-glance-clipboard-osx--copy-error))

(provide 'org-glance-clipboard-osx)
;;; org-glance-clipboard-osx.el ends here
