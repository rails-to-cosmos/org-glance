;;; test-settings.el --- JSON settings editor contracts -*- lexical-binding: t -*-

(require 'test-helpers)
(require 'org-glance-settings)

(defun org-glance-settings-test--object (graph)
  "Read GRAPH's saved configuration object."
  (org-glance-config-file:object (org-glance-config-file:read (org-glance-graph:directory graph))))

(defmacro org-glance-settings-test--with-editor (tag json &rest body)
  "Open TAG's settings over JSON in a disposable GRAPH, then run BODY."
  (declare (indent 2))
  `(org-glance-test:with-graph graph
     (org-glance-test:publish-config graph ,json)
     (save-window-excursion
       (let ((buffer (org-glance-settings:visit graph ,tag)))
         (unwind-protect
             (with-current-buffer buffer ,@body)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (let ((kill-buffer-query-functions nil)) (kill-buffer buffer)))))))))

(ert-deftest org-glance-settings-test-workflow-writer-accepts-observed-absence ()
  (org-glance-test:with-graph graph
    (let* ((root (org-glance-graph:directory graph))
           (path (org-glance-config-file:path root))
           (values (make-hash-table :test 'equal)))
      (puthash "title" "First book" values)
      (should-error (org-glance-config:write-workflow graph "book" values)
                    :type 'user-error)
      (should-error (org-glance-config:write-workflow graph "book" values :expected "")
                    :type 'user-error)
      (should-not (file-exists-p path))
      (let* ((saved (org-glance-config:write-workflow graph "book" values :expected nil))
             (bytes (with-temp-buffer (insert-file-contents-literally path) (buffer-string))))
        (should (stringp (org-glance-config-file:revision saved)))
        (should (equal "First book"
                       (gethash "title" (gethash "book" (gethash "tags" (org-glance-config-file:object saved))))))
        (puthash "title" "Stale replacement" values)
        (should-error (org-glance-config:write-workflow graph "book" values :expected nil)
                      :type 'org-glance-config-conflict)
        (should (equal bytes (with-temp-buffer (insert-file-contents-literally path) (buffer-string))))))))

(ert-deftest org-glance-settings-test-scope-writer-preserves-peers-and-case ()
  (org-glance-test:with-graph graph
    (org-glance-test:publish-config
     graph "{\"format\":1,\"tags\":{\"Book\":{\"title\":\"Old\",\"template\":\"Keep\"},\"other\":{\"storage\":\"local\"}},\"clients\":{\"glance\":{\"theme\":\"dark\",\"keyBindings\":{\"table:next-row\":[\"v\"],\"future:command\":[\"C-c z\"]}}},\"extension\":42}")
    (let* ((before (org-glance-config-file:read (org-glance-graph:directory graph)))
           (values (org-glance-settings--scope before "book")))
      (puthash "title" "New 文" values)
      (org-glance-config:write-workflow graph "BOOK" values :expected (org-glance-config-file:revision before))
      (let* ((object (org-glance-settings-test--object graph)) (tags (gethash "tags" object)))
        (should (equal "New 文" (gethash "title" (gethash "Book" tags))))
        (should (equal "Keep" (gethash "template" (gethash "Book" tags))))
        (should-not (gethash "book" tags))
        (should (equal "local" (gethash "storage" (gethash "other" tags))))
        (should (equal "dark" (gethash "theme" (gethash "glance" (gethash "clients" object)))))
        (should (org-glance-config-file--equal
                 (gethash "glance" (gethash "clients" object))
                 (gethash "glance" (gethash "clients" (org-glance-config-file:object before)))))
        (should (= 42 (gethash "extension" object))))
      (should-error (org-glance-config:write-workflow graph "book" values
                                                    :expected (org-glance-config-file:revision before))
                    :type 'org-glance-config-conflict))))

(ert-deftest org-glance-settings-test-one-save-publishes-compound-draft ()
  (org-glance-settings-test--with-editor "book"
      "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Old\",\"template\":\"* %?\\r\\nBody 文\"}},\"clients\":{\"glance\":{\"theme\":\"light\"}}}"
    (let ((before (org-glance-config-file:revision
                   (org-glance-config-file:read (org-glance-graph:directory graph)))))
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "New")))
        (org-glance-settings--edit "title" nil))
      (org-glance-settings--edit "todoCycles" nil)
      (let ((answers '("PLAN(p)" "END(e)")))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) (pop answers))))
          (org-glance-settings--add nil nil)))
      (org-glance-settings--back nil nil)
      (org-glance-settings--edit "template" nil)
      (table-view--goto-id "1") (table-view--goto-cell "text")
      (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Changed 文")))
        (org-glance-settings--edit "1" nil))
      (should (equal before (org-glance-config-file:revision
                             (org-glance-config-file:read (org-glance-graph:directory graph)))))
      (should (= 1 (plist-get (org-glance-view:status-workspace (org-glance-graph:directory graph))
                              :drafts)))
      (let ((publish (symbol-function 'org-glance-config-file--publish)) (writes 0))
        (cl-letf (((symbol-function 'org-glance-config-file--publish)
                   (lambda (&rest args) (cl-incf writes) (apply publish args))))
          (org-glance-settings--save nil nil))
        (should (= 1 writes)))
      (should (zerop (plist-get (org-glance-view:status-workspace (org-glance-graph:directory graph))
                                :drafts)))
      (let ((saved (gethash "book" (gethash "tags" (org-glance-settings-test--object graph)))))
        (should (equal "New" (gethash "title" saved)))
        (should (equal "* %?\r\nChanged 文" (gethash "template" saved)))
        (should (equal ["PLAN(p)"] (gethash "active" (aref (gethash "todoCycles" saved) 0)))))
      (should-not (org-glance-settings--dirty org-glance-settings--session)))))

(ert-deftest org-glance-settings-test-stale-save-retains-draft-until-explicit-reload ()
  (org-glance-settings-test--with-editor "book" "{\"format\":1}"
    (let ((session org-glance-settings--session))
      (puthash "title" "Draft" (org-glance-settings-draft-values session))
      (org-glance-test:publish-config graph "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Peer\"}}}")
      (should-error (org-glance-settings--save nil nil) :type 'org-glance-config-conflict)
      (should (equal "Draft" (gethash "title" (org-glance-settings-draft-values session))))
      (should (equal "Peer" (gethash "title" (gethash "book" (gethash "tags" (org-glance-settings-test--object graph))))))
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (signal 'quit nil))))
        (should (condition-case nil (progn (org-glance-settings--reload nil nil) nil) (quit t))))
      (should (eq session org-glance-settings--session))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) org-glance-settings--current-label)))
        (org-glance-settings--reload nil nil))
      (should (equal "Peer" (gethash "title" (org-glance-settings-draft-values org-glance-settings--session))))
      (should-not (org-glance-settings--dirty org-glance-settings--session)))))

(ert-deftest org-glance-settings-test-rebase-keeps-draft-and-adopts-unedited-peer-fields ()
  (org-glance-settings-test--with-editor "book" "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Old\"}}}"
    (puthash "title" "Draft" (org-glance-settings-draft-values org-glance-settings--session))
    (org-glance-test:publish-config
     graph "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Peer\",\"template\":\"Peer template\"}}}")
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices _predicate require-match &rest _)
                 (should require-match)
                 (should (equal (list org-glance-settings--current-label
                                      org-glance-settings--draft-label)
                                choices))
                 org-glance-settings--draft-label)))
      (org-glance-settings--reload nil nil))
    (let ((values (org-glance-settings-draft-values org-glance-settings--session)))
      (should (equal "Draft" (gethash "title" values)))
      (should (equal "Peer template" (gethash "template" values))))
    (org-glance-settings--save nil nil)
    (let ((saved (gethash "book" (gethash "tags" (org-glance-settings-test--object graph)))))
      (should (equal "Draft" (gethash "title" saved)))
      (should (equal "Peer template" (gethash "template" saved))))))

(ert-deftest org-glance-settings-test-failed-apply-keeps-saved-revision-for-retry ()
  (org-glance-settings-test--with-editor "book" "{\"format\":1}"
    (puthash "title" "Durable" (org-glance-settings-draft-values org-glance-settings--session))
    (cl-letf (((symbol-function 'org-glance-config:refresh) (lambda (&rest _) (error "Injected apply failure"))))
      (should-error (org-glance-settings--save nil nil)))
    (let ((receipt (org-glance-settings-draft-revision org-glance-settings--session))
          (publish (symbol-function 'org-glance-config-file--publish)) (writes 0))
      (should (equal receipt (org-glance-config-file:revision
                              (org-glance-config-file:read (org-glance-graph:directory graph)))))
      (should (org-glance-settings--dirty org-glance-settings--session))
      (cl-letf (((symbol-function 'org-glance-config-file--publish)
                 (lambda (&rest args) (cl-incf writes) (apply publish args))))
        (org-glance-settings--save nil nil))
      (should (= writes 0))
      (should-not (org-glance-settings--dirty org-glance-settings--session)))))

(ert-deftest org-glance-settings-test-parent-filter-mark-and-cell-are-restored ()
  (org-glance-settings-test--with-editor "book" "{\"format\":1}"
    (table-view-filter org-glance-settings--todo-cycles-label)
    (table-view--goto-id "todoCycles") (table-view--goto-cell "value")
    (table-view-mark-toggle)
    (table-view--goto-id "todoCycles") (table-view--goto-cell "value")
    (let ((point (org-glance-view:point-context)))
      (org-glance-settings--edit "todoCycles" nil)
      (should (equal "todoCycles" org-glance-settings--page))
      (org-glance-settings--back nil nil)
      (should (equal org-glance-settings--todo-cycles-label table-view--filter))
      (should (equal '("todoCycles") table-view--marks))
      (should (equal point (org-glance-view:point-context))))))

(ert-deftest org-glance-settings-test-reset-noop-invalid-candidate-and-line-endings ()
  (org-glance-settings-test--with-editor nil "{\"format\":1,\"extension\":42}"
    (let ((publish (symbol-function 'org-glance-config-file--publish)) (writes 0))
      (org-glance-settings--reset "template" nil)
      (cl-letf (((symbol-function 'org-glance-config-file--publish)
                 (lambda (&rest args) (cl-incf writes) (apply publish args))))
        (org-glance-settings--save nil nil))
      (should (= 0 writes)))
    (puthash "todoCycles" [nil] (org-glance-settings-draft-values org-glance-settings--session))
    (should-error (org-glance-settings--save nil nil) :type 'org-glance-config-error)
    (should-not (gethash "todoCycles" (org-glance-settings-test--object graph)))
    (remhash "todoCycles" (org-glance-settings-draft-values org-glance-settings--session))
    (org-glance-settings--edit "template" nil)
    (should (equal '("inherited" "new") (mapcar (lambda (row) (alist-get 'id row)) table-view--rows)))
    (should-error (org-glance-settings--delete "inherited" nil) :type 'user-error)
    (should-not (gethash "template" (org-glance-settings-draft-values org-glance-settings--session)))
    (dolist (text '("" "a" "a\r\n\r\nb\r" "文\n🙂\r\nlast"))
      (let ((items (org-glance-settings--lines text)))
        (org-glance-settings--set-items items)
        (should (equal text (gethash "template" (org-glance-settings-draft-values org-glance-settings--session))))))
    (should-error (org-glance-settings--set-items '(("one" . "") ("two" . "\n"))) :type 'user-error)
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (should-not (org-glance-settings--kill-query)))))

(ert-deftest org-glance-settings-test-line-decomposition-law-covers-mixed-input ()
  (let ((seed 42) (seen (make-hash-table :test 'equal)) (alphabet [97 13 10 20013]))
    (dotimes (n 120)
      (let* ((text (apply #'string
                          (cl-loop repeat (mod n 33) collect
                                   (progn (setq seed (mod (+ (* seed 1664525) 1013904223) 4294967296))
                                          (aref alphabet (mod (/ seed 256) 4))))))
             (lines (org-glance-settings--lines text)))
        (should (equal text (mapconcat (lambda (line) (concat (car line) (cdr line))) lines "")))
        (dolist (line lines)
          (should-not (string-match-p "[\r\n]" (car line)))
          (should (rassoc (cdr line) org-glance-settings--endings))
          (puthash (cdr line) t seen))
        (dolist (line (butlast lines)) (should-not (equal (cdr line) "")))))
    (dolist (ending '("" "\r" "\n" "\r\n")) (should (gethash ending seen)))))

(ert-deftest org-glance-settings-test-appended-line-keeps-text-and-uses-existing-ending ()
  (org-glance-settings-test--with-editor "book"
      "{\"format\":1,\"tags\":{\"book\":{\"template\":\"first\\r\\nlast\"}}}"
    (org-glance-settings--edit "template" nil)
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "new")))
      (org-glance-settings--add nil nil))
    (should (equal "first\r\nlast\r\nnew\r\n"
                   (gethash "template" (org-glance-settings-draft-values org-glance-settings--session))))
    (table-view--goto-id "2") (table-view--goto-cell "order")
    (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "1")))
      (org-glance-settings--edit "2" nil))
    (org-glance-settings--delete "1" nil)
    (should (equal "new\r\nlast\r\n"
                   (gethash "template" (org-glance-settings-draft-values org-glance-settings--session))))))

(ert-deftest org-glance-settings-test-tag-entrypoint-and-existing-draft-reentry ()
  (org-glance-settings-test--with-editor "book" "{\"format\":1}"
    (let ((org-glance-graph graph) (session org-glance-settings--session))
      (puthash "title" "Keep draft" (org-glance-settings-draft-values session))
      (org-glance-tag-config-edit "book")
      (should (eq session org-glance-settings--session))
      (should (equal "Keep draft" (gethash "title" (org-glance-settings-draft-values session)))))))

(ert-deftest org-glance-settings-test-empty-completion-preserves-storage-and-ending ()
  (org-glance-settings-test--with-editor "book"
      "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Old\",\"template\":\"Keep\\r\\n\"}}}"
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
      (should-error (org-glance-settings--edit "storage" nil) :type 'user-error)
      (should-not (gethash "storage" (org-glance-settings-draft-values org-glance-settings--session)))
      (org-glance-settings--edit "template" nil)
      (table-view--goto-id "0") (table-view--goto-cell "ending")
      (should-error (org-glance-settings--edit "0" nil) :type 'user-error)
      (should (equal "Keep\r\n" (gethash "template" (org-glance-settings-draft-values org-glance-settings--session))))
      (org-glance-settings--back nil nil))))

(ert-deftest org-glance-settings-test-empty-conflict-choice-retains-entire-draft ()
  (org-glance-settings-test--with-editor "book"
      "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Old\"}}}"
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "")))
      (let ((session org-glance-settings--session))
        (puthash "title" "Draft" (org-glance-settings-draft-values session))
        (org-glance-test:publish-config graph "{\"format\":1,\"tags\":{\"book\":{\"title\":\"Peer\"}}}")
        (should-error (org-glance-settings--reload nil nil) :type 'user-error)
        (should (eq session org-glance-settings--session))
        (should (equal "Draft" (gethash "title" (org-glance-settings-draft-values session))))))))

(ert-deftest org-glance-settings-test-system-and-named-system-tag-have-distinct-drafts-and-saves ()
  (dolist (first '(nil "system"))
    (org-glance-settings-test--with-editor first
        "{\"format\":1,\"template\":\"System\",\"tags\":{\"system\":{\"template\":\"Tag\"}}}"
      (let* ((first-buffer (current-buffer)) (first-session org-glance-settings--session)
             (second (if first nil "system")) (second-buffer nil))
        (puthash "template" "Retained first draft" (org-glance-settings-draft-values first-session))
        (unwind-protect
            (progn
              (setq second-buffer (org-glance-settings:visit graph second))
              (should-not (eq first-buffer second-buffer))
              (should (equal second (org-glance-settings-draft-tag org-glance-settings--session)))
              (should (equal (if second "Tag" "System")
                             (gethash "template" (org-glance-settings-draft-values org-glance-settings--session))))
              (puthash "template" "Saved second" (org-glance-settings-draft-values org-glance-settings--session))
              (org-glance-settings--save nil nil)
              (let ((object (org-glance-settings-test--object graph)))
                (should (equal (if second "System" "Saved second") (gethash "template" object)))
                (should (equal (if second "Saved second" "Tag")
                               (gethash "template" (gethash "system" (gethash "tags" object))))))
              (should (eq first-buffer (org-glance-settings:visit graph first)))
              (should (eq first-session org-glance-settings--session))
              (should (equal "Retained first draft" (gethash "template" (org-glance-settings-draft-values first-session))))
              (org-glance-settings--reload nil nil)
              (org-glance-settings--save nil nil)
              (let ((object (org-glance-settings-test--object graph)))
                (should (equal (if first "Saved second" "Retained first draft") (gethash "template" object)))
                (should (equal (if first "Retained first draft" "Saved second")
                               (gethash "template" (gethash "system" (gethash "tags" object)))))))
          (when (and second-buffer (not (eq second-buffer first-buffer)) (buffer-live-p second-buffer))
            (with-current-buffer second-buffer
              (let ((kill-buffer-query-functions nil)) (kill-buffer second-buffer)))))))))

(ert-deftest org-glance-settings-test-refuses-unowned-buffer-reuse ()
  (org-glance-settings-test--with-editor "book" "{\"format\":1}"
    (let ((text (buffer-string)))
      (setq org-glance-settings--session nil)
      (should-error (org-glance-settings:visit graph "book") :type 'user-error)
      (should (equal text (buffer-string))))))

(ert-deftest org-glance-settings-test-first-editor-save-publishes-shared-json ()
  "A fresh tree opens Settings and saves through the shared JSON writer."
  (org-glance-test:with-graph graph
    (let* ((root (org-glance-graph:directory graph))
           (path (org-glance-config-file:path root))
           (source (expand-file-name "notes.org" root)))
      (org-glance-test:write source "* TODO Keep exact bytes\n")
      (should (org-glance-config:current graph))
      (should-not (org-glance-config-file:revision (org-glance-config:snapshot graph)))
      (save-window-excursion
        (let ((buffer (org-glance-settings:visit graph "book")))
          (unwind-protect
              (with-current-buffer buffer
                (puthash "title" "First book" (org-glance-settings-draft-values org-glance-settings--session))
                (org-glance-settings--save nil nil)
                (should (stringp (org-glance-config-file:revision (org-glance-config:snapshot graph))))
                (should (equal "First book" (gethash "title" (gethash "book" (gethash "tags" (org-glance-settings-test--object graph)))))))
            (when (buffer-live-p buffer) (kill-buffer buffer)))))
      (should (file-exists-p path))
      (should-not (file-exists-p (expand-file-name ".org-glance/config" root)))
      (should (equal "* TODO Keep exact bytes\n" (f-read-text source 'utf-8-unix))))))

(ert-deftest org-glance-settings-test-unmigrated-input-decline-uses-defaults ()
  "Declining migration retains retired inputs and warns once per session."
  (with-temp-directory root
    (let ((legacy (expand-file-name ".org-glance/config/system.org" root))
          (org-glance-config--migration-offered (make-hash-table :test 'equal))
          (noninteractive nil)
          (prompts 0) (warnings 0))
      (org-glance-test:write legacy "#+TODO: PLAN | DONE\n")
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (cl-incf prompts) nil))
                ((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (let ((graph (org-glance-graph root)))
          (cl-letf (((symbol-function 'org-glance-config--retired-inputs-p)
                     (lambda (&rest _) (ert-fail "Decline rescanned retired files"))))
            (dotimes (_ 3) (org-glance-config:refresh graph)))
          (should-not (org-glance-settings:cycles (org-glance-config:current graph)))
          (should-not (org-glance-graph:-config-error graph))))
      (should (= prompts 1))
      (should (= warnings 1))
      (should-not (file-exists-p (org-glance-config-file:path root)))
      (should (equal "#+TODO: PLAN | DONE\n" (f-read-text legacy 'utf-8-unix))))))

(ert-deftest org-glance-settings-test-unmigrated-batch-never-prompts ()
  "Batch startup ignores retired settings with a warning and no stdin read."
  (with-temp-directory root
    (org-glance-test:write (expand-file-name ".org-glance/config/system.org" root)
                          "#+TODO: PLAN | DONE\n")
    (let ((noninteractive t) (warnings 0) (prompts 0))
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (cl-incf prompts) nil))
                ((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (should (org-glance-config:current (org-glance-graph root))))
      (should (zerop prompts))
      (should (= warnings 1))
      (should-not (file-exists-p (org-glance-config-file:path root))))))

(ert-deftest org-glance-settings-test-unmigrated-prompt-failure-uses-defaults ()
  "Cancellation or an unavailable prompt permits startup with a warning."
  (dolist (condition '(quit error))
    (with-temp-directory root
      (org-glance-test:write (expand-file-name ".org-glance/config/system.org" root)
                            "#+TODO: PLAN | DONE\n")
      (let ((noninteractive nil) (warnings 0))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (signal condition nil)))
                  ((symbol-function 'display-warning)
                   (lambda (&rest _) (cl-incf warnings))))
          (should (org-glance-config:current (org-glance-graph root))))
        (should (= warnings 1))
        (should-not (file-exists-p (org-glance-config-file:path root)))))))

(ert-deftest org-glance-settings-test-unmigrated-input-confirm-imports ()
  "Confirmed migration preserves workflows, layouts and original files."
  (with-temp-directory root
    (let* ((directory (expand-file-name ".org-glance/config" root))
           (system (expand-file-name "system.org" directory))
           (tag (expand-file-name "tags/book.org" directory))
           (columns (expand-file-name "table-columns.eld" directory))
           (views (expand-file-name "table-views.eld" directory))
           (refs (expand-file-name "table-refs.eld" directory))
           (noninteractive nil) (prompts 0))
      (org-glance-test:write system
       "#+TODO: PLAN(p) | FINISHED(f)\n#+GLANCE_HEADLINE_HISTORY_DEPTH: 0\n#+GLANCE_DEFAULT_FILTER: tag:book\n#+GLANCE_REPOSITORY_AUTOSYNC: yes\n#+GLANCE_STATE_COLORS: dark PLAN=#abcdef\n")
      (org-glance-test:write tag
       "#+TITLE: Books\n#+TODO: READING | READ\n* READING %?\n")
      (org-glance-test:write columns
       "((\"book\" :columns ((\"AUTHOR\" . \"Author\")) :hidden (\"State\")))")
      (org-glance-test:write views
       "((\"(:tags (book))\" :columns (\"Title\" \"State\") :sort ((\"Title\" . t)))) ; layout\n")
      (org-glance-test:write refs
       "((\"anchor/book\" :columns nil :hidden nil :order (\"Title\") :sort ((\"Title\")) :applied 12))")
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (cl-incf prompts) t)))
        (let* ((graph (org-glance-graph root))
               (settings (org-glance-config:current graph))
               (snapshot (org-glance-config:snapshot graph))
               (book (cadr (assoc "book" (org-glance-settings:tags settings)))))
          (should (org-glance-config-file:revision snapshot))
          (should (equal '((("PLAN(p)") "FINISHED(f)")) (org-glance-settings:cycles settings)))
          (should (= 0 (org-glance-graph--headline-history-depth graph)))
          (should (eq t (gethash "repositoryAutosync" (org-glance-settings:tree settings))))
          (should (equal "tag:book" (gethash "default" (org-glance-settings:views settings))))
          (should (equal "#abcdef" (gethash "PLAN" (gethash "dark" (org-glance-settings:colors settings)))))
          (should (equal "Books" (org-glance-tag-config:title book)))
          (should (equal "* READING %?" (org-glance-tag-config:template book)))
          (should (equal '(("book" :columns (("AUTHOR" . "Author")) :hidden ("State")))
                         (org-glance-table-config:entries snapshot :section "tableColumns")))
          (should (equal '(("(:tags (book))" :columns ("Title" "State") :sort (("Title" . t))))
                         (org-glance-table-config:entries snapshot :section "tableViews")))
          (should (equal '(("anchor/book" :columns nil :hidden nil :order ("Title")
                             :sort (("Title")) :applied 12))
                         (org-glance-table-config:entries snapshot :section "tableRefs")))
          (org-glance-config:refresh graph)))
      (should (= 1 prompts))
      (dolist (file (list system tag columns views refs)) (should (file-exists-p file))))))

(ert-deftest org-glance-settings-test-unmigrated-invalid-input-warns-and-defaults ()
  "An import failure retains every input and permits startup with defaults."
  (dolist (text '("((\"book\" :hidden (\"State\"))) (message \"extra\")"
                  "((\"book\" :hidden (\"State\"))) ("
                  "#1=(#1#)"))
    (with-temp-directory root
      (let ((noninteractive nil) (warnings 0)
            (file (expand-file-name ".org-glance/config/table-columns.eld" root)))
        (org-glance-test:write file text)
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'display-warning)
                   (lambda (&rest _) (cl-incf warnings))))
          (should (org-glance-config:current (org-glance-graph root))))
        (should (= warnings 1))
        (should-not (file-exists-p (org-glance-config-file:path root)))
        (should (equal text (f-read-text file 'utf-8-unix)))))))

(ert-deftest org-glance-settings-test-migration-keeps-peer-json ()
  "A JSON publication during confirmation takes precedence over migration."
  (with-temp-directory root
    (let ((noninteractive nil) (warnings 0)
          (json "{\"format\":1,\"todoCycles\":[{\"active\":[\"PEER\"]}]}"))
      (org-glance-test:write (expand-file-name ".org-glance/config/system.org" root)
                            "#+TODO: OLD | DONE\n")
      (cl-letf (((symbol-function 'yes-or-no-p)
                 (lambda (&rest _)
                   (org-glance-test:write (org-glance-config-file:path root) json) t))
                ((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (let ((settings (org-glance-config:current (org-glance-graph root))))
          (should (equal '((("PEER"))) (org-glance-settings:cycles settings)))))
      (should (= warnings 1))
      (should (equal json (f-read-text (org-glance-config-file:path root) 'utf-8-unix))))))

(ert-deftest org-glance-settings-test-migration-preserves-emacs-fallback ()
  "Import global Emacs sequences and active-only tag cycles with their meaning."
  (with-temp-directory root
    (let ((noninteractive nil)
          (org-todo-keywords '((sequence "WAIT(w)" "END(e)"))))
      (org-glance-test:write (expand-file-name ".org-glance/config/tags/project.org" root)
       "#+begin_src org\n#+TODO: FAKE | NO\n,* Fake template\n#+end_src\n#+TODO: PLAN\n* %?\n")
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
        (let* ((settings (org-glance-config:current (org-glance-graph root)))
               (entry (assoc "project" (org-glance-settings:tags settings))))
          (should (equal '((("WAIT(w)") "END(e)")) (org-glance-settings:cycles settings)))
          (should (equal '((("PLAN"))) (nth 2 entry)))
          (should (equal "* %?" (org-glance-tag-config:template (cadr entry)))))))))

(ert-deftest org-glance-settings-test-migration-keeps-unsaved-json-draft ()
  "A dirty JSON draft prevents migration publication and remains editable."
  (with-temp-directory root
    (org-glance-test:write (expand-file-name ".org-glance/config/system.org" root)
                          "#+TODO: PLAN | DONE\n")
    (with-temp-buffer
      (set-visited-file-name (org-glance-config-file:path root) t)
      (insert "Unfinished JSON draft")
      (let ((noninteractive nil) (warnings 0))
        (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                  ((symbol-function 'display-warning)
                   (lambda (&rest _) (cl-incf warnings))))
          (should (org-glance-config:current (org-glance-graph root))))
        (should (= warnings 1))
        (should-not (file-exists-p buffer-file-name))
        (should (buffer-modified-p))
        (should (equal "Unfinished JSON draft" (buffer-string)))))))

(ert-deftest org-glance-settings-test-migration-refuses-linked-inputs ()
  "A linked retired input remains untouched and falls back to defaults."
  (with-temp-directory root
    (let ((file (expand-file-name "outside.org" root))
          (link (expand-file-name ".org-glance/config/system.org" root))
          (noninteractive nil) (warnings 0))
      (org-glance-test:write file "#+TODO: OUTSIDE | DONE\n")
      (make-directory (file-name-directory link) t)
      (make-symbolic-link file link)
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'display-warning)
                 (lambda (&rest _) (cl-incf warnings))))
        (should (org-glance-config:current (org-glance-graph root))))
      (should (= warnings 1))
      (should (file-symlink-p link))
      (should-not (file-exists-p (org-glance-config-file:path root))))))

(ert-deftest org-glance-settings-test-json-authority-skips-migration-work ()
  "Published JSON avoids legacy enumeration, parsing and prompts on refresh."
  (with-temp-directory root
    (org-glance-test:write (org-glance-config-file:path root) "{\"format\":1}")
    (org-glance-test:write (expand-file-name ".org-glance/config/system.org" root)
                          "#+TODO: IGNORED | DONE\n")
    (let ((scans 0) (prompts 0))
      (cl-letf (((symbol-function 'org-glance-config--retired-inputs-p)
                 (lambda (&rest _) (cl-incf scans) nil))
                ((symbol-function 'yes-or-no-p)
                 (lambda (&rest _) (cl-incf prompts) nil)))
        (let ((graph (org-glance-graph root)))
          (dotimes (_ 20) (org-glance-config:refresh graph))
          (should-not (org-glance-settings:cycles (org-glance-config:current graph)))))
      (should (zerop scans))
      (should (zerop prompts)))))

(provide 'test-settings)
;;; test-settings.el ends here
