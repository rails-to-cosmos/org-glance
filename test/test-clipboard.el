;;; test-clipboard.el --- Extraction confidentiality contracts -*- lexical-binding: t -*-

(require 'ert)
(require 'org-glance-material)
(require 'org-glance-table)
(require 'org-glance-clipboard-osx)
(require 'org-glance-clipboard-linux-wayland)
(require 'org-glance-clipboard-linux-x)

(defconst org-glance-test--clipboard-directory
  (file-name-directory (or load-file-name buffer-file-name)))

(ert-deftest org-glance-test:clipboard-native-linux-lifecycle ()
  "Run the Linux protocol, storage and process-lifetime contracts."
  (skip-unless (eq system-type 'gnu/linux))
  (skip-unless (executable-find "python3"))
  (with-temp-buffer
    (let ((status (call-process
                   (executable-find "python3") nil t nil "-B"
                   (expand-file-name "test-clipboard-native.py"
                                     org-glance-test--clipboard-directory))))
      (unless (zerop status) (ert-fail (buffer-string))))))

(ert-deftest org-glance-test:clipboard-delayed-failure-needs-ack ()
  "Refuse a helper that stays alive briefly and then fails publication."
  (skip-unless (executable-find "python3"))
  (should-error
   (org-glance-clipboard--send
    "credential" (list (executable-find "python3") "-c"
                       "import sys,time; sys.stdin.read(); time.sleep(.2); sys.exit(1)"))
   :type 'user-error))

(ert-deftest org-glance-test:clipboard-extract-then-confidential-paste ()
  "Paste an extracted value without importing it into the kill ring."
  (let ((kill-ring '("previous")) clipboard)
    (cl-letf (((symbol-function 'org-glance-clipboard:copy)
               (lambda (value) (setq clipboard value)))
              ((symbol-function 'gui-get-selection)
               (lambda (&rest _) clipboard)))
      (org-glance-material:extract-pairs '(("password" . "credential")) "password")
      (with-temp-buffer
        (buffer-enable-undo)
        (org-glance-clipboard:paste)
        (should (equal "credential" (buffer-string))))
      (setq clipboard nil)
      (should (equal '("previous") kill-ring)))))

(ert-deftest org-glance-test:clipboard-ordinary-paste-retains-value ()
  "Record the ordinary-yank limitation after extraction and clipboard expiry."
  (let ((kill-ring '("previous")) (kill-ring-yank-pointer nil) clipboard)
    (cl-letf (((symbol-function 'org-glance-clipboard:copy)
               (lambda (value) (setq clipboard value))))
      (org-glance-material:extract-pairs '(("password" . "credential")) "password"))
    (let ((interprogram-paste-function (lambda () clipboard)))
      (with-temp-buffer (yank)))
    (setq clipboard nil)
    (should (member "credential" kill-ring))))

(ert-deftest org-glance-test:extract-confidential ()
  "Copy ordinary properties without retaining or displaying their values."
  (let ((kill-ring '("previous")) copied messages)
    (cl-letf (((symbol-function 'org-glance-clipboard:copy)
               (lambda (value) (setq copied value)))
              ((symbol-function 'message)
               (lambda (format &rest args)
                 (push (apply #'format format args) messages))))
      (should (equal "credential"
                     (org-glance-material:extract-pairs
                      '(("password" . "credential")) "password")))
      (should (equal copied "credential"))
      (should (equal kill-ring '("previous")))
      (should-not (string-match-p "credential" (format "%s" messages))))))

(ert-deftest org-glance-test:extract-decrypts-before-picker ()
  "Prompt for the password before offering encrypted property names."
  (let ((headline (org-glance-headline:encrypt
                   (org-glance-test:headline "secret" "* Secret"
                                             "- password: credential") "pw"))
        events copied)
    (cl-letf (((symbol-function 'read-passwd)
               (lambda (&rest _) (push 'password events) "pw"))
              ((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (push 'picker events)
                 (should (assoc "password" choices))
                 "password"))
              ((symbol-function 'org-glance-clipboard:copy)
               (lambda (value) (setq copied value))))
      (org-glance-material:extract headline)
      (should (equal '(picker password) events))
      (should (equal "credential" copied)))))

(ert-deftest org-glance-test:extract-unknown-key ()
  "Refuse missing properties before touching the clipboard."
  (cl-letf (((symbol-function 'org-glance-clipboard:copy)
             (lambda (_) (ert-fail "Copied a missing property"))))
    (should-error (org-glance-material:extract-pairs '(("a" . "b")) "absent")
                  :type 'user-error)))

(ert-deftest org-glance-test:clipboard-unsupported-refuses ()
  "Refuse unsupported sessions without exporting through the kill ring."
  (let ((system-type 'gnu/linux) (window-system nil)
        (process-environment nil) (kill-ring '("previous")))
    (should-error (org-glance-clipboard:copy "secret") :type 'user-error)
    (should (equal kill-ring '("previous")))))

(ert-deftest org-glance-test:extract-wrong-password ()
  "Leave the clipboard untouched when decryption fails."
  (let ((headline (org-glance-headline:encrypt
                   (org-glance-test:headline "secret" "* Secret"
                                             "- password: credential") "pw")))
    (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (copy-sequence "wrong")))
              ((symbol-function 'org-glance-clipboard:copy)
               (lambda (_) (ert-fail "Copied after failed decryption")))
              ((symbol-function 'completing-read)
               (lambda (&rest _) (ert-fail "Picked before decryption"))))
      (should-error (org-glance-material:extract headline) :type 'user-error))))

(ert-deftest org-glance-test:extract-table-encrypted ()
  "Decrypt table extraction without caching plaintext or changing storage."
  (org-glance-test:with-graph graph
    (org-glance-graph:add
     graph (org-glance-headline:encrypt
            (org-glance-test:headline "secret" "* Secret"
                                      "- password: credential") "pw"))
    (let ((before (org-glance-graph:get-content graph "secret")) copied)
      (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (copy-sequence "pw")))
                ((symbol-function 'completing-read) (lambda (&rest _) "password"))
                ((symbol-function 'org-glance-clipboard:copy)
                 (lambda (value) (setq copied value))))
        (org-glance-table--act-extract graph "secret"))
      (should (equal "credential" copied))
      (should (equal before (org-glance-graph:get-content graph "secret")))
      (should-not (org-glance-property-index:body graph "secret")))))

(ert-deftest org-glance-test:extract-sealed-material ()
  "Extract from a sealed live buffer while preserving its contents and edits."
  (org-glance-test:with-graph graph
    (org-glance-graph:add
     graph (org-glance-headline:encrypt
            (org-glance-test:headline "secret" "* Secret"
                                      "- password: credential") "pw"))
    (org-glance-test:with-material (buffer graph "secret")
      (goto-char (point-max))
      (insert "\nPublic unsaved edit\n")
      (let ((before (buffer-string)) copied)
        (cl-letf (((symbol-function 'read-passwd) (lambda (&rest _) (copy-sequence "pw")))
                  ((symbol-function 'completing-read) (lambda (&rest _) "password"))
                  ((symbol-function 'org-glance-clipboard:copy)
                   (lambda (value) (setq copied value))))
          (org-glance-material:extract-here))
        (should (equal "credential" copied))
        (should (equal before (buffer-string)))
        (should (buffer-modified-p))))))

(ert-deftest org-glance-test:extract-table-warm-work-contract ()
  "Read a cached ordinary property with zero blob reads or parses."
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph
      (org-glance-test:headline "plain" "* Plain" "- author: Tolkien"))
    (org-glance-property-index:body graph "plain")
    (let (copied)
      (cl-letf (((symbol-function 'org-glance-graph:get-content)
                 (lambda (&rest _) (ert-fail "Warm extraction read a blob")))
                ((symbol-function 'org-glance-headline--from-string)
                 (lambda (&rest _) (ert-fail "Warm extraction parsed a blob")))
                ((symbol-function 'completing-read) (lambda (&rest _) "author"))
                ((symbol-function 'org-glance-clipboard:copy)
                 (lambda (value) (push value copied))))
        (org-glance-table--act-extract graph "plain"))
      (should (equal '("Tolkien") copied)))))

(ert-deftest org-glance-test:clipboard-helper-private-transport ()
  "Send Unicode and newlines through stdin without creating an output buffer."
  (skip-unless (executable-find "python3"))
  (let* ((secret "credential λ\nsecond line")
         (process
          (org-glance-clipboard--send
           secret
           (list (executable-find "python3") "-c"
                 "import sys,time; s=sys.stdin.read(); print('rea' if s == 'credential λ\\nsecond line' else 'bad',end='',flush=True); time.sleep(.01); print('dy',flush=True); time.sleep(30)")
           :ready "ready")))
    (unwind-protect
        (progn
          (should-not (process-buffer process))
          (should-not (member secret (process-command process)))
          (should (process-live-p process)))
      (org-glance-clipboard--stop process))
    (should-not (process-live-p process))))

(ert-deftest org-glance-test:clipboard-helper-failure-private ()
  "Suppress helper diagnostics that could contain plaintext."
  (skip-unless (executable-find "python3"))
  (should-error
   (org-glance-clipboard--send
    "credential" (list (executable-find "python3") "-c"
                       "import sys; print(sys.stdin.read(),flush=True); sys.exit(1)")
    :ready "ready")
   :type 'user-error))

(ert-deftest org-glance-test:clipboard-linux-independent-memory-helper ()
  "Use acknowledged memory helpers without wl-copy or Emacs expiry timers."
  (let ((system-type 'gnu/linux))
    (dolist (backend '("wayland" "x11"))
      (let ((process-environment
             (and (equal backend "wayland") '("WAYLAND_DISPLAY=test")))
            (window-system (and (equal backend "x11") 'x))
            sent command options)
        (cl-letf (((symbol-function 'executable-find) (lambda (_) "/usr/bin/python3"))
                  ((symbol-function 'org-glance-clipboard--send)
                   (lambda (value arguments &rest keywords)
                     (setq sent value command arguments options keywords)))
                  ((symbol-function 'run-at-time)
                   (lambda (&rest _) (ert-fail "Expiry depends on Emacs timers"))))
          (org-glance-clipboard:copy "credential λ"))
        (should (equal sent (encode-coding-string "credential λ" 'utf-8-unix)))
        (should (equal (nth 4 command) backend))
        (should (equal (nth 5 command) (number-to-string (length sent))))
        (should (eq (plist-get options :coding) 'no-conversion))
        (should-not (string-match-p "credential" (mapconcat #'identity command " ")))))))

(defun org-glance-test:mac-eval (board expression)
  "Return EXPRESSION evaluated against the isolated pasteboard BOARD."
  (with-temp-buffer
    (should (zerop (call-process
                    "/usr/bin/osascript" nil t nil "-l" "JavaScript" "-e"
                    (concat "ObjC.import('AppKit'); var b = " board ";" expression))))
    (string-trim (buffer-string))))

(defconst org-glance-test--mac-copy-error
  "Confidential copying is unavailable on macOS: crash-safe clipboard cleanup is unsupported")

(defun org-glance-test--check-mac-refusal (copy)
  "Check that COPY refuses before reaching an external transport."
  (let ((system-type 'darwin)
        (org-glance-clipboard-ttl 10)
        (unexpected (lambda (&rest _) (ert-fail "Copy attempted external output"))))
    (cl-letf (((symbol-function 'org-glance-clipboard--send) unexpected)
              ((symbol-function 'make-process) unexpected)
              ((symbol-function 'call-process) unexpected)
              ((symbol-function 'call-process-region) unexpected)
              ((symbol-function 'process-send-string) unexpected)
              ((symbol-function 'gui-set-selection) unexpected)
              ((symbol-function 'kill-new) unexpected))
      (should (equal (list 'user-error org-glance-test--mac-copy-error)
                     (should-error (funcall copy "synthetic credential")
                                   :type 'user-error))))))

(ert-deftest org-glance-test:clipboard-mac-refuses-public-copy ()
  "Refuse public macOS copying before disclosing the value."
  (org-glance-test--check-mac-refusal #'org-glance-clipboard:copy))

(ert-deftest org-glance-test:clipboard-mac-refuses-direct-copy ()
  "Refuse direct macOS copying before disclosing the value."
  (org-glance-test--check-mac-refusal #'org-glance-clipboard-osx:copy))

(ert-deftest org-glance-test:clipboard-mac-native-refusal-preserves-board ()
  "Preserve existing native pasteboard text on refused confidential copy."
  (skip-unless (eq system-type 'darwin))
  (let ((board (format "$.NSPasteboard.pasteboardWithName($('org.glance.test.%s'))"
                       (random most-positive-fixnum)))
        (send (symbol-function 'org-glance-clipboard--send))
        (org-glance-clipboard-ttl 10))
    (unwind-protect
        (progn
          (org-glance-test:mac-eval
           board "b.clearContents; b.setStringForType('prior value', $.NSPasteboardTypeString)")
          (cl-letf (((symbol-function 'org-glance-clipboard--send)
                     (lambda (value command &rest options)
                       (unless (equal (car command) "/usr/bin/osascript")
                         (ert-fail "Unexpected native transport"))
                       (apply send value
                              (mapcar (lambda (arg)
                                        (string-replace "$.NSPasteboard.generalPasteboard"
                                                        board arg))
                                      command)
                              options))))
            (let ((error (should-error (org-glance-clipboard:copy "synthetic credential")
                                       :type 'user-error)))
              (should (equal "prior value" (org-glance-test:mac-eval
                                            board "ObjC.unwrap(b.stringForType($.NSPasteboardTypeString))")))
              (should (equal (list 'user-error org-glance-test--mac-copy-error) error)))))
      (org-glance-test:mac-eval board "b.releaseGlobally; true"))))
