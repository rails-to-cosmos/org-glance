;;; test-clipboard-osx-pending.el --- Pending macOS publication tests -*- lexical-binding: t -*-

;; Load explicitly against a candidate supporting the strict publication contract.

(require 'ert)
(require 'org-glance-clipboard-osx)

(defconst org-glance-test--clipboard-directory
  (file-name-directory (or load-file-name buffer-file-name)))

(ert-deftest org-glance-test:clipboard-mac-cleanup-race-model ()
  "Preserve concurrent copies under AppKit's conditional-write contract."
  (skip-unless (executable-find "node"))
  (with-temp-buffer
    (insert org-glance-clipboard-osx--prelude)
    (should (zerop (call-process-region
                    (point-min) (point-max) (executable-find "node") nil t nil
                    (expand-file-name "test-clipboard-osx-cleanup.js"
                                      org-glance-test--clipboard-directory))))))

(ert-deftest org-glance-test:clipboard-mac-native-cleanup-race ()
  "Preserve a native replacement between cleanup's final check and write."
  (skip-unless (eq system-type 'darwin))
  (let ((script (with-temp-buffer
                  (insert org-glance-clipboard-osx--prelude)
                  (insert-file-contents
                   (expand-file-name "clipboard-osx-cleanup-native.js"
                                     org-glance-test--clipboard-directory))
                  (buffer-string))))
    (with-temp-buffer
      (should (zerop (call-process
                      "/usr/bin/osascript" nil t nil "-l" "JavaScript" "-e" script
                      (format "org.glance.test.%s" (random most-positive-fixnum)))))
      (should (equal "ok" (string-trim (buffer-string)))))))

(ert-deftest org-glance-test:clipboard-mac-dispatch ()
  "Keep the secret out of JXA's arguments and require readiness acknowledgement."
  (let ((system-type 'darwin) sent command ready)
    (cl-letf (((symbol-function 'org-glance-clipboard--send)
               (lambda (value arguments &rest options)
                 (setq sent value command arguments ready (plist-get options :ready)))))
      (org-glance-clipboard:copy "credential"))
    (should (equal sent "credential"))
    (should-not (string-match-p "credential" (mapconcat #'identity command " ")))
    (should-not ready)
    (should (equal (car command) "/usr/bin/osascript"))))

(ert-deftest org-glance-test:clipboard-mac-native-expiry ()
  "Exercise AppKit markers and expiry on an isolated named macOS pasteboard."
  (skip-unless (eq system-type 'darwin))
  (let* ((org-glance-clipboard-ttl 3)
         (name (format "org.glance.test.%s" (random most-positive-fixnum)))
         (board (format "$.NSPasteboard.pasteboardWithName($('%s'))" name))
         (script (string-replace "$.NSPasteboard.generalPasteboard" board
                                 org-glance-clipboard-osx--script))
         (publisher (string-replace "$.NSPasteboard.generalPasteboard" board
                                    org-glance-clipboard-osx--publisher))
         (process (org-glance-clipboard--send
                   "test credential"
                   (list "/usr/bin/osascript" "-l" "JavaScript" "-e" script "3" publisher))))
    (unwind-protect
        (progn
          (with-temp-buffer
            (should
             (zerop
              (call-process
               "/usr/bin/osascript" nil t nil "-l" "JavaScript" "-e"
               (concat "ObjC.import('AppKit'); var b = " board ";"
                       "JSON.stringify({text:ObjC.unwrap(b.stringForType($.NSPasteboardTypeString)),"
                       "types:ObjC.deepUnwrap(b.types)})"))))
            (let ((result (json-parse-string (buffer-string) :object-type 'alist)))
              (should (equal "test credential" (alist-get 'text result)))
              (should (member "org.nspasteboard.ConcealedType"
                              (append (alist-get 'types result) nil)))
              (should (member "org.nspasteboard.TransientType"
                              (append (alist-get 'types result) nil)))))
          (let ((deadline (+ (float-time) 6)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process 0.05)))
          (should-not (process-live-p process))
          (should (zerop (process-exit-status process)))
          (with-temp-buffer
            (should
             (zerop
              (call-process
               "/usr/bin/osascript" nil t nil "-l" "JavaScript" "-e"
               (concat "ObjC.import('AppKit'); var b = " board ";"
                       "!ObjC.unwrap(b.stringForType($.NSPasteboardTypeString))"))))
            (should (equal "true" (string-trim (buffer-string))))))
      (org-glance-clipboard--stop process))))

(defun org-glance-test:mac-lease ()
  "Start an isolated ten-second macOS lease and return its process and board."
  (let* ((board (format "$.NSPasteboard.pasteboardWithName($('org.glance.test.%s'))"
                        (random most-positive-fixnum)))
         (script (string-replace "$.NSPasteboard.generalPasteboard" board
                                 org-glance-clipboard-osx--script))
         (publisher (string-replace "$.NSPasteboard.generalPasteboard" board
                                    org-glance-clipboard-osx--publisher)))
    (list (org-glance-clipboard--send
           "test credential" (list "/usr/bin/osascript" "-l" "JavaScript" "-e"
                                   script "10" publisher))
          board)))

(defun org-glance-test:mac-eval (board expression)
  "Return EXPRESSION evaluated against the isolated pasteboard BOARD."
  (with-temp-buffer
    (should (zerop (call-process
                    "/usr/bin/osascript" nil t nil "-l" "JavaScript" "-e"
                    (concat "ObjC.import('AppKit'); var b = " board ";" expression))))
    (string-trim (buffer-string))))

(ert-deftest org-glance-test:clipboard-mac-native-helper-termination ()
  "Clear previously read text when either publisher or guardian is killed."
  (skip-unless (eq system-type 'darwin))
  (dolist (victim '(publisher guardian))
    (pcase-let ((`(,process ,board) (org-glance-test:mac-lease)))
      (unwind-protect
          (progn
            (should (equal "test credential" (org-glance-test:mac-eval
                                              board "ObjC.unwrap(b.stringForType($.NSPasteboardTypeString))")))
            (let ((pid (if (eq victim 'guardian)
                           (process-id process)
                         (with-temp-buffer
                           (should (zerop (call-process
                                           "pgrep" nil t nil "-P"
                                           (number-to-string (process-id process)))))
                           (string-to-number (buffer-string))))))
              (should (> pid 1))
              (signal-process pid 'SIGKILL))
            (let ((deadline (+ (float-time) 3)) empty)
              (while (and (not empty) (< (float-time) deadline))
                (setq empty (equal "true" (org-glance-test:mac-eval
                                          board "!ObjC.unwrap(b.stringForType($.NSPasteboardTypeString))")))
                (unless empty (sleep-for .05)))
              (should empty)))
        (org-glance-clipboard--stop process)
        (org-glance-test:mac-eval board "b.clearContents; true")))))

(ert-deftest org-glance-test:clipboard-mac-native-replacement-preserved ()
  "Leave a subsequent pasteboard owner intact when the lease terminates."
  (skip-unless (eq system-type 'darwin))
  (pcase-let ((`(,process ,board) (org-glance-test:mac-lease)))
    (unwind-protect
        (progn
          (org-glance-test:mac-eval
           board "b.clearContents; b.setStringForType('replacement', $.NSPasteboardTypeString)")
          (let ((deadline (+ (float-time) 3)))
            (while (and (process-live-p process) (< (float-time) deadline))
              (accept-process-output process .05)))
          (should-not (process-live-p process))
          (should (equal "replacement" (org-glance-test:mac-eval
                                        board "ObjC.unwrap(b.stringForType($.NSPasteboardTypeString))"))))
      (org-glance-clipboard--stop process)
      (org-glance-test:mac-eval board "b.clearContents; true"))))
