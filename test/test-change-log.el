;;; test-change-log.el --- Change-log codec contracts -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-glance-change-log)

(ert-deftest org-glance-change-log-wire-invalid-offset ()
  (let ((bytes (org-glance-change-log:encode "put" "café-β" "root")))
    (should (equal (org-glance-change-log:scan bytes -1)
                   '(:offset -1 :records nil :blocked invalid-offset)))
    (should (equal (org-glance-change-log:scan bytes 31)
                   '(:offset 31 :records nil :blocked invalid-offset)))
    (should (equal (org-glance-change-log:scan bytes 29)
                   '(:offset 29 :records nil :blocked invalid-offset)))))

(ert-deftest org-glance-change-log-wire-effects ()
  (let ((bytes (encode-coding-string
                "[\"1\",\"move-in\",\"family\",\"event\"]\n" 'utf-8-unix)))
    (should (equal (org-glance-change-log:scan bytes 0)
                   '(:offset 0 :records nil :blocked malformed)))))

(ert-deftest org-glance-change-log-wire-bounds ()
  (let* ((family (make-string 4077 ?f))
         (bytes (org-glance-change-log:encode "put" family "e")))
    (should (= (length bytes) 4096))
    (should (equal (org-glance-change-log:scan bytes 0)
                   (list :offset 4096 :records (list (list 4096 "put" family "e"))
                         :blocked nil))))
  (should-error (org-glance-change-log:encode "put" (make-string 4078 ?f) "e"))
  (should (eq (plist-get (org-glance-change-log:scan (make-string 4097 32) 0)
                         :blocked)
              'line-too-large))
  (should (eq (plist-get (org-glance-change-log:scan (make-string 65537 32) 0)
                         :blocked)
              'segment-too-large))
  (should-not (org-glance-change-log:rollover-p 61440 4096))
  (should (org-glance-change-log:rollover-p 61441 4096)))

(ert-deftest org-glance-change-log-wire-segment-names ()
  (let ((case-fold-search t))
    (should (org-glance-change-log:writer-id-p "8f9769d9-e0b2-6b62-6790-111abca2f2a1"))
    (should-not (org-glance-change-log:writer-id-p "8F9769d9-e0b2-6b62-6790-111abca2f2a1"))
    (should-not (org-glance-change-log:writer-id-p "../00000000.jsonl"))
    (should (= (org-glance-change-log:segment-number "00000000.jsonl") 0))
    (should-not (org-glance-change-log:segment-number "1.jsonl"))
    (should-not (org-glance-change-log:segment-number "00000000.JSONL"))))

(provide 'test-change-log)
;;; test-change-log.el ends here
