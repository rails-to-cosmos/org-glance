;;; test-helpers.el --- Helpers for org-glance -*- lexical-binding: t; -*-
(defconst org-glance-test--root
  (file-name-directory (directory-file-name
                        (file-name-directory (or load-file-name buffer-file-name)))))

(dolist (directory '("" "src/data" "src/view"))
  (let ((path (expand-file-name directory org-glance-test--root)))
    (setq load-path (cons path (delete path load-path)))))
(setq load-prefer-newer t)

(require 'ert)
(require 'test-config-env
         (expand-file-name "test-config-env.el" (file-name-directory load-file-name)))
(require 's)
(require 'org-glance)

(setq org-glance-cache--refresh-synchronously t)

(ert-deftest org-glance-test:loads-checkout-libraries ()
  "Load the entry point and both source layers from this checkout."
  (dolist (entry '((org-glance-init . "")
                   (org-glance-graph:add . "src/data")
                   (org-glance-material:open . "src/view")))
    (should (file-equal-p
             (file-name-directory (symbol-file (car entry) 'defun))
             (expand-file-name (cdr entry) org-glance-test--root)))))

(cl-defmacro with-temp-directory (dir &rest body)
  "Bind symbol DIR to a fresh temporary directory, run BODY, then delete it."
  (declare (indent 1))
  `(let ((,dir (make-temp-file "temp-dir-" t)))
     (unwind-protect
         (progn ,@body)
       (delete-directory ,dir t))))

(defun org-glance-test--run-isolated (run test)
  "Call RUN on TEST with private defaults for implicit initialization."
  (with-temp-directory root
    (let ((process-environment (copy-sequence process-environment))
          (default-directory (expand-file-name default-directory))
          (abbreviated-home-dir nil)
          (org-glance-session--leases (make-hash-table :test #'equal))
          (org-glance-directory (expand-file-name "graph" root))
          (org-glance-configuration nil)
          (custom-file nil)
          (org-glance-graph nil))
      (setenv "HOME" root)
      (setenv "GLANCE_CONFIG_FILE" nil)
      (setenv "XDG_CONFIG_HOME" (expand-file-name "config" root))
      (unwind-protect (funcall run test)
        (org-glance-session--release-all)))))

(defun org-glance-test:run-suite (&optional selector)
  "Run batch ERT for optional SELECTOR with isolated application defaults."
  (advice-add 'ert-run-test :around #'org-glance-test--run-isolated)
  (unwind-protect
      (ert-run-tests-batch-and-exit selector)
    (advice-remove 'ert-run-test #'org-glance-test--run-isolated)))

(defun org-glance-test:await-cache-worker (graph)
  "Await GRAPH's scheduled worker and require a successful exit."
  (let ((process (gethash graph org-glance-cache--refresh-processes)))
    (should (processp process))
    (with-timeout (30 (ert-fail "Cache worker exceeded its test deadline"))
      (while (process-live-p process) (accept-process-output process 0.1)))
    (should (zerop (process-exit-status process)))))

(cl-defun org-glance-test:save ()
  "Save the current buffer without its echo-area noise."
  (let ((inhibit-message t)) (save-buffer)))

(cl-defun org-glance-test:write (path text)
  "Write TEXT to PATH, creating parent directories."
  (f-mkdir-full-path (f-dirname path))
  (f-write-text text 'utf-8 path))

(defun org-glance-test:publish-config (graph text)
  "Install fixture TEXT and refresh GRAPH's live settings."
  (setq org-glance-configuration (org-glance-test:config-value text))
  (org-glance-config:refresh graph))

(defmacro org-glance-test:count-custom-saves (expected &rest body)
  "Check that BODY saves the native settings EXPECTED times."
  (declare (indent 1))
  `(let ((custom-file (expand-file-name "custom.el" org-glance-directory))
         (saves 0))
     (cl-letf (((symbol-function 'customize-save-variable)
                (lambda (variable value &rest _)
                  (should (eq variable 'org-glance-configuration))
                  (cl-incf saves)
                  (set variable value))))
       ,@body)
     (should (= ,expected saves))))

(cl-defun org-glance-test:conflict-open (ours theirs)
  "Return text git left conflict-marked with OURS over THEIRS.
OURS and THEIRS are newline-terminated line strings; the sole marker speller."
  (concat "<<<<<<< HEAD\n" ours "=======\n" theirs ">>>>>>> other-machine\n"))

(cl-defmacro org-glance-test:session (&rest body)
  (declare (indent 0))
  `(with-temp-directory org-glance-directory
     (let ((process-environment (copy-sequence process-environment))
           (org-glance-configuration nil)
           (custom-file nil))
       (org-glance-init org-glance-directory)
       ,@body)))

(cl-defun org-glance-test--write-family-event (dir id fields &optional contents)
  "Write event ID with FIELDS and optional CONTENTS under DIR."
  (let ((target (org-glance-version:path dir id)))
    (f-mkdir-full-path target)
    (when contents
      (f-write-text contents 'utf-8 (f-join target "data.org")))
    (f-write-text (concat (json-serialize fields) "\n") 'utf-8
                  (f-join target "meta.json"))))

(cl-defun org-glance-test--reject-left (dir &key headline parent left right)
  "Write sibling snapshots for HEADLINE under DIR and reject the left one.
Both descend from PARENT and carry LEFT and RIGHT as their respective text."
  (let ((created "2026-10-10T00:00:00Z"))
    (pcase-dolist (`(,id . ,contents) (list (cons "left" left) (cons "right" right)))
      (org-glance-test--write-family-event
       dir id
       (list :version 2 :event "snapshot-published" :headline headline
             :id id :parents (vector parent)
             :contentSha256 (secure-hash 'sha256 contents)
             :created created :producer "glance")
       contents))
    (org-glance-test--write-family-event
     dir "reject-left"
     (list :version 2 :event "leaves-rejected" :headline headline
           :id "reject-left" :targets ["left"]
           :observedLeaves ["left" "right"] :contentSha256 nil
           :created created :producer "glance"))))

(cl-defmacro org-glance-test:with-sqlite ((db path) &body body)
  "Bind DB to a new connection to PATH and close it when BODY exits."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(let ((,db (sqlite-open ,path)))
     (unwind-protect (progn ,@body)
       (sqlite-close ,db))))

(defun org-glance-test:epoch-request (file epoch)
  "Request EPOCH in FILE as a remote client would."
  (org-glance-test:write
   file (json-serialize (list :version 1 :epoch epoch :reason "manual"))))

(defun org-glance-test:epoch-receipt (graph)
  "Read GRAPH's committed receipt independently of its active cache."
  (org-glance-test:with-sqlite (db (org-glance-cache:path graph))
    (sqlite-select db "SELECT epoch FROM cache_rebuild_receipt")))

(cl-defmacro org-glance-test:with-graph (graph &rest body)
  "Create a graph in a fresh temp directory, bind it to GRAPH, run BODY."
  (declare (indent 1))
  `(with-temp-directory dir
     (let ((,graph (org-glance-graph dir)))
       (unwind-protect
           (progn ,@body)
         (when (fboundp 'org-glance-cache:close-readers)
           (org-glance-cache:close-readers ,graph))
         (remhash (org-glance-graph:directory ,graph)
                  org-glance-graph:list)))))

(cl-defun org-glance-test:headline (id &rest lines)
  "Build an `org-glance-headline' carrying ID from LINES.
LINES is heading, planning, then body lines; the id drawer follows planning."
  (apply #'org-glance-test:headline-props id (car lines) nil (cdr lines)))

(cl-defun org-glance-test:change-todo-live (graph id &optional arg)
  "Run `org-glance-material:change-todo-live' on GRAPH's ID with ARG.
Return the state its synchronous no-note path finalizes, or nil."
  (let ((origin (generate-new-buffer " *ctl-origin*"))
        (result 'unset))
    (unwind-protect
        (progn
          (with-current-buffer origin
            (org-glance-material:change-todo-live
             graph id arg (lambda (state) (setq result state))))
          (unless (eq result 'unset) result))
      (kill-buffer origin))))

(cl-defun org-glance-test:capture (graph text)
  "Capture TEXT (org source) into GRAPH via a temp buffer."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (org-glance-graph:capture graph (current-buffer))))

(defun org-glance-test:ids (graph)
  "Return the ids of GRAPH's live headlines, in first-sighting order."
  (mapcar #'org-glance-headline-metadata:id (org-glance-graph:headlines graph)))

(cl-defun org-glance-test:filter-ids (graph filter)
  "Return the ids of GRAPH's headlines matching FILTER, in graph order."
  (mapcar #'org-glance-headline-metadata:id
          (seq-filter (org-glance-filter:predicate filter)
                      (org-glance-graph:headlines graph))))

(cl-defun org-glance-test:store-mtime (graph seconds)
  "Set GRAPH's headline-meta mtime SECONDS relative to now.
Negative SECONDS makes existing caches read fresh; positive, stale."
  (set-file-times (org-glance-graph:headline-meta-path graph)
                  (time-add (current-time) seconds)))

(cl-defun org-glance-test:sealed-segments (graph)
  "Return the names of the sealed segments GRAPH's MANIFEST lists."
  (org-glance-graph--sealed-segments graph))

(cl-defun org-glance-test:count-records (graph)
  "Return how many records a forward scan of GRAPH's store yields."
  (let ((n 0))
    (org-glance-graph--scan-forward graph (lambda (_r) (cl-incf n)))
    n))

(cl-defmacro org-glance-test:with-crash-at (fn &rest body)
  "Run BODY with FN signalling, simulating a crash at that commit point."
  (declare (indent 1))
  `(cl-letf (((symbol-function ,fn)
              (lambda (&rest _) (error "simulated crash at commit"))))
     ,@body))

(cl-defun org-glance-test:simulate-material-save (graph id contents)
  "Write CONTENTS to ID's blob in GRAPH, then run `org-glance-material:sync'."
  (let ((path (org-glance-graph:content-path graph id)))
    (org-glance-test:write path contents)
    (with-temp-buffer
      (setq-local org-glance-material--graph graph
                  org-glance-material--id id)
      (let ((buffer-file-name path))
        (org-glance-material:sync)))))

(cl-defun org-glance-test:open-size (graph)
  "Return the byte size of GRAPH's open segment file, or 0 if absent."
  (org-glance--file-size (org-glance-graph:headline-meta-path graph)))

(cl-defun org-glance-test:sed (from to)
  "From `point-min', find regexp FROM in the current buffer, replace with TO."
  (goto-char (point-min))
  (re-search-forward from)
  (replace-match to))

(cl-defun org-glance-test:org-with-id (heading id &optional body)
  "Return org text: HEADING, ORG_GLANCE_ID drawer for ID, then optional BODY."
  (format "%s\n:PROPERTIES:\n:ORG_GLANCE_ID: %s\n:END:\n%s"
          heading id (if body (concat body "\n") "")))

(defun org-glance-test--seed-history (graph depth)
  "Write DEPTH snapshots of headline a to GRAPH and return its directory."
  (let ((dir (org-glance-graph:headline-data-path graph "a")) parents)
    (dotimes (index depth)
      (let ((text (org-glance-test:org-with-id (format "* History %d" index) "a")))
        (setq parents
              (list (org-glance-version:id
                     (org-glance-version:write-snapshot dir "a" parents "test" text))))))
    (org-glance-cache:reconcile-families graph '("a"))
    (should (= depth (length (org-glance-version:inventory dir))))
    dir))

(cl-defmacro org-glance-test:with-material ((buffer graph id &rest opts) &rest body)
  "Materialize ID from GRAPH into BUFFER and run BODY there.
OPTS pass to `org-glance-material:open'; exit explicitly discards BUFFER."
  (declare (indent 1))
  `(let ((,buffer (org-glance-material:open ,graph ,id ,@opts)))
     (unwind-protect
         (with-current-buffer ,buffer ,@body)
       (org-glance--discard-buffer ,buffer))))

(cl-defmacro org-glance-test:with-note-origin ((origin) &rest body)
  "Bind ORIGIN to a fresh origin buffer; kill it and any *Org Note* after BODY."
  (declare (indent 1))
  `(let ((,origin (generate-new-buffer " *note-origin*")))
     (unwind-protect (progn ,@body)
       (when (buffer-live-p ,origin) (kill-buffer ,origin))
       (when (get-buffer "*Org Note*") (kill-buffer "*Org Note*")))))

(cl-defmacro org-glance-test:with-overview ((buf graph filter) &rest body)
  "Visit GRAPH's overview for FILTER as BUF around BODY, then kill it.
Binds `org-glance-graph' to GRAPH dynamically."
  (declare (indent 1))
  `(let* ((org-glance-graph ,graph)
          (,buf (org-glance-overview:visit ,graph ,filter)))
     (unwind-protect (progn ,@body)
       (when (buffer-live-p ,buf)
         (with-current-buffer ,buf (set-buffer-modified-p nil))
         (kill-buffer ,buf)))))

(cl-defmacro org-glance-test:counting-renders ((counter &optional (return "")) &rest body)
  "Run BODY with `org-glance-overview:render' stubbed to count into COUNTER.
COUNTER starts at 0; the stub returns RETURN."
  (declare (indent 1))
  `(let ((,counter 0))
     (cl-letf (((symbol-function 'org-glance-overview:render)
                (lambda (&rest _) (cl-incf ,counter) ,return)))
       ,@body)))

(cl-defmacro org-glance-test:with-failing-ingest (id &rest body)
  "Run BODY with `org-glance-graph:add' erroring only on calls that add ID."
  (declare (indent 1))
  `(let ((orig (symbol-function 'org-glance-graph:add)))
     (cl-letf (((symbol-function 'org-glance-graph:add)
                (lambda (graph &rest headlines)
                  (if (cl-some (lambda (h) (string= ,id (org-glance-headline:id h)))
                               headlines)
                      (error "simulated ingest failure")
                    (apply orig graph headlines)))))
       ,@body)))

(cl-defmacro org-glance-test:with-open (buf open-form &rest body)
  "Bind BUF to OPEN-FORM, run BODY, then kill BUF if still live."
  (declare (indent 2))
  `(let ((,buf ,open-form))
     (unwind-protect (progn ,@body)
       (when (buffer-live-p ,buf) (kill-buffer ,buf)))))

(cl-defmacro org-glance-test:with-table ((graph &optional filter context) &rest body)
  "Run BODY in GRAPH's table for FILTER and reference CONTEXT, then kill it."
  (declare (indent 1) (debug ((form &optional form form) body)))
  (let ((buf (gensym "table-buf")))
    `(org-glance-test:with-shown (,buf)
       (setq ,buf (org-glance-table:visit ,graph ,filter :context ,context))
       (with-current-buffer ,buf ,@body))))

(cl-defun org-glance-test:table-col-keys (&optional (buf (current-buffer)))
  "Return the display-order column keys of table BUF, default current buffer."
  (with-current-buffer buf
    (mapcar (lambda (c) (alist-get 'key c)) (table-view--columns table-view--spec))))

(cl-defun org-glance-test:goto-cell (id key)
  "Move point to row ID's KEY cell in the current table and assert its column."
  (table-view--goto-id id)
  (table-view--goto-cell key)
  (should (equal key (get-text-property (point) 'table-view-col))))

(cl-defun org-glance-test:table-cell (id key &optional (buf (current-buffer)))
  "Return cell KEY of row ID in table BUF, default current buffer."
  (with-current-buffer buf
    (table-view--cell (cl-find id table-view--rows
                               :key (lambda (r) (alist-get 'id r)) :test #'equal)
                      key)))

(cl-defmacro org-glance-test:offering ((coll answer) &rest body)
  "Stub `completing-read' around BODY, recording the last collection in COLL.
Each prompt returns ANSWER, a form that may read COLL, e.g. `(caar coll)'.
Complement of `org-glance-test:answering', whose stubs cannot see arguments."
  (declare (indent 1) (debug ((symbolp form) body)))
  `(let (,coll)
     (cl-letf (((symbol-function 'completing-read)
                (lambda (_p c &rest _) (setq ,coll c) ,answer)))
       ,@body)))

(cl-defmacro org-glance-test:with-shown ((var) &rest body)
  "Run BODY with `switch-to-buffer'/`pop-to-buffer' stubbed to set VAR.
VAR holds the last buffer shown, which the stubs still return.  Exit kills
every shown buffer, modified flags cleared, so none leaks into later tests."
  (declare (indent 1) (debug ((symbolp) body)))
  (let ((all (gensym "shown-all")))
    `(let (,var ,all)
       (unwind-protect
           (cl-letf (((symbol-function 'switch-to-buffer)
                      (lambda (b &rest _) (push b ,all) (setq ,var b) b))
                     ((symbol-function 'pop-to-buffer)
                      (lambda (b &rest _) (push b ,all) (setq ,var b) b)))
             ,@body)
         (dolist (b ,all)
           (when (buffer-live-p b)
             (with-current-buffer b (set-buffer-modified-p nil))
             (kill-buffer b)))))))

(cl-defun org-glance-test:headline-props (id heading props &rest body)
  "Build a headline carrying ID from HEADING, PROPS and BODY.
BODY's leading SCHEDULED:/DEADLINE:/CLOSED: lines follow HEADING, then a
drawer of ORG_GLANCE_ID and the (KEY . VALUE) PROPS, then the rest of BODY."
  (let* ((planning (seq-take-while
                    (lambda (l) (string-match-p "^\\(SCHEDULED\\|DEADLINE\\|CLOSED\\):" l))
                    body))
         (rest (seq-drop body (length planning))))
    (apply #'org-glance-headline--from-lines
           (append (list heading) planning
                   (list ":PROPERTIES:" (format ":ORG_GLANCE_ID: %s" id))
                   (mapcar (lambda (kv) (format ":%s: %s" (car kv) (cdr kv))) props)
                   (list ":END:")
                   rest))))

(defun org-glance-test:first-row-id ()
  "Move point to the current table's first data row and return its id."
  (goto-char (point-min))
  (table-view--goto-first-row)
  (get-text-property (point) 'table-view-id))

(defun org-glance-test:mark-rows (&rest ids)
  "Toggle the table mark on each row in IDS."
  (dolist (id ids)
    (table-view--goto-id id)
    (call-interactively #'table-view-mark-toggle)))

(cl-defmacro org-glance-test:answering (bindings &rest body)
  "Stub each FN of BINDINGS ((FN VALUE)...) to a constant VALUE around BODY."
  (declare (indent 1))
  `(cl-letf ,(mapcar (lambda (b)
                       `((symbol-function ',(car b)) (lambda (&rest _) ,(cadr b))))
                     bindings)
     ,@body))

(cl-defmacro org-glance-test:with-repeat ((buf graph id depth) &rest body)
  "Materialize ID from GRAPH with repeat-history DEPTH and quiet repeat logs."
  (declare (indent 1))
  `(let ((org-glance-repeat-history-depth ,depth)
         (org-log-repeat nil)
         (org-log-done nil))
     (org-glance-test:with-material (,buf ,graph ,id) ,@body)))

(defun org-glance-test:complete-repetition ()
  "Complete the current repetition (state to DONE; org advances the repeater)."
  (goto-char (point-min))
  (org-todo "DONE"))

(defun org-glance-test:offered-ids (candidates)
  "Return the sorted headline ids of a picker's (label . metadata) CANDIDATES."
  (sort (mapcar (lambda (c) (org-glance-headline-metadata:id (cdr c))) candidates)
        #'string<))

(cl-defmacro org-glance-test:field (graph id field)
  "Return GRAPH's stored FIELD for ID; FIELD is an unquoted metadata slot name."
  `(,(intern (format "org-glance-headline-metadata:%s" field))
    (org-glance-graph:get-headline ,graph ,id)))

(cl-defmacro org-glance-test:with-todo-done (&rest body)
  "Run BODY under a plain TODO/DONE cycle with done-logging off."
  (declare (indent 0))
  `(let ((org-todo-keywords '((sequence "TODO" "DONE")))
         (org-log-done nil))
     ,@body))

(cl-defmacro org-glance-test:with-seal-each-insert (&rest body)
  "Run BODY with every insert sealing its segment and auto-compaction off."
  (declare (indent 0))
  `(let ((org-glance-graph-segment-max-bytes 1)
         (org-glance-graph-compact-segment-count 1000))
     ,@body))

(cl-defun org-glance-test:meta-cell (graph id key)
  "Return the KEY cell of ID's `org-glance-table' row derived fresh from GRAPH.
`org-glance-test:table-cell' reads a table buffer's row instead."
  (alist-get key (alist-get 'cells
                            (org-glance-table--row (org-glance-graph:get-headline graph id)))))

(defun org-glance-test:row-ids (rows)
  "Return the `id' cell of each row in ROWS."
  (mapcar (lambda (r) (alist-get 'id r)) rows))

(cl-defmacro org-glance-test:assert-fills-frame (visit-form)
  "Assert VISIT-FORM fills the frame iff `org-glance-view-fill-frame' is set.
VISIT-FORM must return the view buffer, displayed via `switch-to-buffer'."
  `(save-window-excursion
     (dolist (case '((t . 1) (nil . 2)))
       (delete-other-windows) (split-window)          ; two windows before the visit
       (let* ((org-glance-view-fill-frame (car case))
              (buf ,visit-form))
         (unwind-protect
             (progn
               (should (eq (window-buffer) buf))       ; the view is what's shown
               (should (= (cdr case) (length (window-list)))))
           (when (buffer-live-p buf) (kill-buffer buf)))))))

(defun org-glance-test:reopen (graph)
  "Drop GRAPH from the instance cache and re-open it (running heal/migration)."
  (let ((dir (org-glance-graph:directory graph)))
    (remhash dir org-glance-graph:list)
    (org-glance-graph dir)))

(cl-defun org-glance-test:legacy-encrypt (headline password)
  "Return HEADLINE re-parsed with its whole body as legacy PASSWORD ciphertext."
  (org-glance-headline--from-string
   (org-glance-headline:with-contents headline
     (org-end-of-meta-data t)
     (let* ((beg (point))
            (cipher (aes-encrypt-buffer-or-string
                     (buffer-substring-no-properties beg (point-max)) password)))
       (delete-region beg (point-max))
       (insert cipher))
     (buffer-string))))

(provide 'test-helpers)
;;; test-helpers.el ends here
