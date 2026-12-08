;;; org-glance-clipboard-osx.el --- macOS clipboard availability -*- lexical-binding: t -*-

;;; Commentary:
;; Refuse confidential copying on macOS until crash-safe cleanup is available.

;;; Code:

(defun org-glance-clipboard-osx:copy (_value)
  "Refuse confidential clipboard publication on macOS."
  (user-error
   "Confidential copying is unavailable on macOS: crash-safe clipboard cleanup is unsupported"))

(provide 'org-glance-clipboard-osx)
;;; org-glance-clipboard-osx.el ends here
