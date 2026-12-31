;;; org-glance-store-import.el --- Offline legacy store import -*- lexical-binding: t; -*-

;;; Commentary:
;; Reconcile legacy deletion evidence in a stopped, disposable graph copy.

;;; Code:

(require 'org-glance-checkpoint)
(require 'org-glance-config)

(defconst org-glance-store-import--producer "org-glance-legacy-import")
(defconst org-glance-store-import--receipt-name "legacy-store-import.json")
(defconst org-glance-store-import--receipt-schema 1)

(defun org-glance-store-import--unsafe (path)
  "Refuse unreadable, unsupported or indirect input at PATH."
  (user-error "Unsafe legacy store input at %s" path))

(defun org-glance-store-import--safe-path (root path)
  "Refuse any unsafe component of PATH below ROOT."
  (unless (or (equal root path)
              (and (string-prefix-p (file-name-as-directory root) path)
                   (not (file-symlink-p path))
                   (or (not (file-exists-p path)) (file-readable-p path))
                   (org-glance-store-import--safe-path
                    root (directory-file-name (file-name-directory path)))))
    (org-glance-store-import--unsafe path))
  t)

(defun org-glance-store-import--file-proof (root path)
  "Return the relative name, size and digest of input PATH under ROOT."
  (org-glance-store-import--safe-path root path)
  (when (file-exists-p path)
    (unless (file-regular-p path) (org-glance-store-import--unsafe path))
    (let ((stamp (org-glance-storage--record-stamp path))
          (digest (org-glance-cache--file-digest path)))
      (unless (and stamp (equal stamp (org-glance-storage--record-stamp path)))
        (user-error "Legacy store input changed while reading %s" path))
      (list (file-relative-name path root) (car stamp) digest))))

(defun org-glance-store-import--tree-proof (root directory excluded)
  "Return evidence for DIRECTORY under ROOT, skipping exact EXCLUDED paths."
  (org-glance-store-import--safe-path root directory)
  (when (file-exists-p directory)
    (unless (file-accessible-directory-p directory)
      (org-glance-store-import--unsafe directory))
    (delq nil
          (mapcar (lambda (path)
                    (org-glance-store-import--safe-path root path)
                    (unless (member path excluded)
                      (if (file-directory-p path)
                          (org-glance-store-import--tree-proof root path excluded)
                        (org-glance-store-import--file-proof root path))))
                  (directory-files directory t directory-files-no-dot-files-regexp)))))

(defun org-glance-store-import--record-id (record path)
  "Validate the identity of RECORD read at PATH."
  (let ((id (and (listp record) (plist-get record :id))))
    (condition-case nil
        (org-glance-graph--validate-family-id id)
      (error (user-error "Invalid headline ID %S in %s" id path)))
    (unless (memq (plist-get record :tombstone) '(nil :null :false t))
      (user-error "Invalid deletion for headline %s in %s" id path))
    id))

(defun org-glance-store-import--wal (graph)
  "Read GRAPH's complete physical WAL and return latest records and evidence."
  (let* ((root (org-glance-graph:directory graph))
         (meta (org-glance-graph:meta-path graph))
         (manifest (expand-file-name "MANIFEST" meta))
         (proof (org-glance-store-import--file-proof root manifest))
         (record (and proof (org-glance-storage--read-record manifest)))
         (segments (plist-get record :segments))
         (sources (make-hash-table :test #'equal)))
    (unless (and proof (vectorp segments)
                 (cl-every (lambda (name)
                             (and (stringp name)
                                  (string-match-p org-glance-graph--segment-name-re name)))
                           segments)
                 (org-glance-version--distinct-p (append segments nil)))
      (user-error "Cannot verify legacy WAL MANIFEST at %s" manifest))
    (org-glance-storage:require-version 'manifest (or (plist-get record :version) 2))
    (let* ((paths (append (mapcar (lambda (name) (expand-file-name name meta)) segments)
                          (list (expand-file-name "headlines.jsonl" meta))))
           (evidence (mapcar (apply-partially #'org-glance-store-import--file-proof root) paths)))
      (unless (cl-every #'identity evidence)
        (user-error "Missing legacy WAL segment listed at %s" manifest))
      (let ((state
             (org-glance-graph--read-state
              graph
              (lambda (active visit)
                (cl-mapc
                 (lambda (path source)
                   (let ((ordinal 0)
                         (size (nth 1 source)))
                     (unless (or (zerop size)
                                 (with-temp-buffer
                                   (set-buffer-multibyte nil)
                                   (insert-file-contents-literally path nil (1- size) size)
                                   (equal (buffer-string) "\n")))
                       (user-error "Incomplete legacy WAL record at %s" path))
                     (org-glance-graph--scan-file
                      active path
                      (lambda (entry)
                        (let ((id (org-glance-store-import--record-id entry path)))
                          (puthash id (list (car source) (cl-incf ordinal) (nth 2 source)) sources)
                          (funcall visit entry)))
                      :end size :digest (nth 2 source))))
                 paths evidence)))))
        (list (plist-get state :records) sources (cons proof evidence))))))

(defun org-glance-store-import--external (graph)
  "Read GRAPH's verified unread EXTERNAL records and their evidence."
  (let* ((root (org-glance-graph:directory graph))
         (meta (org-glance-graph:meta-path graph))
         (live (expand-file-name org-glance-graph--external-name meta))
         (sources (make-hash-table :test #'equal))
         survey evidence)
    (org-glance-store-import--safe-path root live)
    (dolist (path (org-glance-graph--external-sources graph))
      (let* ((cursor-path (org-glance-graph--external-cursor-path path))
             (source (org-glance-store-import--file-proof root path))
             (mark (org-glance-store-import--file-proof root cursor-path))
             (cursor (and mark
                          (with-temp-buffer
                            (insert-file-contents-literally cursor-path)
                            (looking-at-p (rx string-start (* blank) (+ digit) (+ blank))))
                          (org-glance-graph--external-cursor path))))
        (when (or source mark) (push (list source mark) evidence))
        (when (and mark (not (and source cursor)))
          (user-error "Cannot verify legacy EXTERNAL cursor at %s" cursor-path))
        (when source
          (let ((tail
                 (org-glance-graph--external-bytes
                  path
                  (lambda ()
                    (let ((offset (or (plist-get cursor :offset) 0))
                          (size (- (point-max) (point-min))))
                      (unless (and (= size (nth 1 source))
                                   (equal (nth 2 source) (secure-hash 'sha256 (current-buffer)))
                                   (<= offset size)
                                   (or (null cursor)
                                       (equal (org-glance-graph--external-digests offset)
                                              (list :window (plist-get cursor :window)
                                                    :prefix (plist-get cursor :prefix))))
                                   (or (zerop offset) (eq ?\n (char-before (1+ offset))))
                                   (or (zerop size) (eq ?\n (char-before (point-max)))))
                        (user-error "Cannot verify complete legacy EXTERNAL input at %s" path))
                      (goto-char (1+ offset))
                      (while (not (eobp))
                        (let* ((line (decode-coding-string
                                      (buffer-substring (point) (line-end-position)) 'utf-8))
                               (record (json-parse-string line :object-type 'plist))
                               (id (org-glance-store-import--record-id record path)))
                          (puthash id (list (car source) (1- (point)) (nth 2 source)) sources))
                        (forward-line 1))
                      (list (decode-coding-string
                             (buffer-substring (1+ offset) (point-max)) 'utf-8)))))))
            (unless tail (user-error "Cannot read legacy EXTERNAL at %s" path))
            (push (list path nil tail) survey)))))
    (list (plist-get (org-glance-graph--read-external graph (nreverse survey)) :entries)
          sources (nreverse evidence))))

(defun org-glance-store-import--sqlite-evidence (root path)
  "Return admitted History rows and original file proof for SQLite PATH."
  (let* ((proof (org-glance-store-import--file-proof root path))
         (wal (org-glance-store-import--file-proof root (concat path "-wal")))
         (journal (org-glance-store-import--file-proof root (concat path "-journal"))))
    (when (or journal (and (not proof) wal))
      (user-error "Unresolved SQLite transaction at %s" path))
    (when proof
      (let* ((scratch (make-temp-file "org-glance-store-import-" t))
             (copy (expand-file-name "cache.sqlite3" scratch)))
        (unwind-protect
            (progn
              (copy-file path copy)
              (when wal (copy-file (concat path "-wal") (concat copy "-wal")))
              (unless (and (equal (nth 2 proof) (org-glance-cache--file-digest copy))
                           (or (not wal) (equal (nth 2 wal)
						(org-glance-cache--file-digest (concat copy "-wal")))))
                (user-error "SQLite evidence changed while copying %s" path))
              (let ((db (sqlite-open copy)))
                (unwind-protect
                    (progn
                      (when (equal (file-name-nondirectory path) "org-glance.sqlite3")
                        (org-glance-cache--require-supported-version db))
                      (list (sqlite-select db "SELECT logical_id,event_id,envelope FROM headline_event")
                            (list proof wal)))
                  (sqlite-close db))))
          (delete-directory scratch t))))))

(defun org-glance-store-import--same-envelope-p (version evidence)
  "Return whether VERSION matches a shared projection EVIDENCE row."
  (let* ((raw (json-parse-string evidence :object-type 'plist :array-type 'list :null-object nil))
         (claimed (org-glance-version--candidate
                   (org-glance-version:path (org-glance-version:directory version)
                                            (org-glance-version:id version))
                   (org-glance-version:headline version) raw)))
    (when (and claimed (equal (org-glance-version:producer claimed) "legacy")
               (equal (org-glance-version:producer version) "migration")
               (eq 'snapshot (org-glance-version:kind claimed))
               (equal (org-glance-version:id claimed)
                      (org-glance-version:legacy-id (org-glance-version:headline claimed)
                                                    (org-glance-version:content-sha256 claimed))))
      (setf (org-glance-version:producer claimed) "migration"))
    (and claimed (equal (org-glance-cache--event-envelope-fields version)
                        (org-glance-cache--event-envelope-fields claimed)))))

(defun org-glance-store-import--verify-rows (rows histories source)
  "Check every admitted row in ROWS against HISTORIES, citing SOURCE."
  (pcase-dolist (`(,id ,event ,envelope) rows)
    (unless (and (stringp id) (stringp event) (stringp envelope)
                 (when-let* ((version (cl-find event (gethash id histories)
                                               :key #'org-glance-version:id :test #'equal)))
                   (condition-case nil
                       (org-glance-store-import--same-envelope-p version envelope)
                     (json-error nil))))
      (user-error "Cannot verify admitted event %s for headline %s from %s" event id source))))

(defun org-glance-store-import--history (graph id location)
  "Verify ID's complete History at LOCATION in GRAPH."
  (let* ((dirs (org-glance-graph--location-directories location))
         (inventory (cl-mapcan #'org-glance-version:inventory dirs))
         (observation (org-glance-cache--log-observe location id))
         (history (org-glance-version-observation:history observation))
         (legacy (org-glance-version-observation:legacy observation))
         (events (make-hash-table :test #'equal)))
    (dolist (version history)
      (puthash (org-glance-version:id version) version events))
    (unless (and (org-glance-version--distinct-p inventory)
                 (cl-every (lambda (event) (gethash event events)) inventory)
                 (org-glance-version--split-closed-p history))
      (user-error "Incomplete History for headline %s" id))
    (when legacy (org-glance-cache--legacy-metadata graph id))
    history))

(defun org-glance-store-import--histories (graph)
  "Return GRAPH's observed histories keyed by exact headline ID."
  (let* ((paths (make-hash-table :test #'equal))
         (histories (make-hash-table :test #'equal))
         (org-glance-graph--family-census
          (make-org-glance-graph--location-snapshot :graph graph :paths paths)))
    (dolist (root (org-glance-graph:data-paths graph))
      (org-glance-graph--map-family-directories
       (lambda (spelling dir)
         (let ((inventory (org-glance-version:inventory dir)))
           (when (or inventory (file-exists-p (expand-file-name "data.org" dir)))
             (org-glance-store-import--record-id (list :id spelling) dir)
             (unless (org-glance-graph--family-owner dir spelling inventory)
               (user-error "No exact owner for headline %s at %s" spelling dir)))))
       root))
    (dolist (id (org-glance-cache--family-ids graph t))
      (org-glance-store-import--record-id (list :id id) (gethash id paths))
      (puthash id (org-glance-store-import--history graph id (gethash id paths)) histories))
    histories))

(defun org-glance-store-import--verified-receipt (graph path)
  "Read GRAPH's saved reservation at PATH and validate its exact event identity."
  (when (file-exists-p path)
    (let* ((record (org-glance-storage--read-record path))
           (entries (plist-get record :events)))
      (unless (and (eql (plist-get record :schema) org-glance-store-import--receipt-schema)
                   (stringp (plist-get record :frontier)) (vectorp entries))
        (org-glance-store-import--unsafe path))
      (let ((seen (make-hash-table :test #'equal)) versions)
        (dolist (entry (append entries nil))
          (let* ((envelope (plist-get entry :envelope))
                 (id (plist-get envelope :headline))
                 (event (plist-get envelope :id)))
            (org-glance-store-import--record-id (list :id id) path)
            (unless (and (stringp event)
                         (string-match-p
                          (rx string-start (= 8 hex) "-" (= 4 hex) "-7" (= 3 hex)
                              "-" (any "89ab") (= 3 hex) "-" (= 12 hex) string-end)
                          event)
                         (not (gethash id seen))
                         (vectorp (plist-get entry :evidence))
                         (= 3 (length (plist-get entry :evidence))))
              (org-glance-store-import--unsafe path))
            (let* ((dir (org-glance-graph--family-path (org-glance-graph:data-path graph) id))
                   (final (org-glance-version:path dir event))
                   (version (org-glance-version--candidate
                             final id (plist-put (copy-sequence envelope) :parents nil))))
              (unless (and version (= 2 (org-glance-version:schema version))
                           (equal (plist-get envelope :parents) [])
                           (eq (org-glance-version:kind version) 'tombstone)
                           (equal (org-glance-version:producer version) org-glance-store-import--producer))
                (org-glance-store-import--unsafe path))
              (puthash id t seen)
              (push (cons version (plist-get entry :evidence)) versions))))
        (cons (plist-get record :frontier) (nreverse versions))))))

(defun org-glance-store-import--deletions (graph wal external histories)
  "Plan GRAPH's source-free deletions using WAL, EXTERNAL and HISTORIES."
  (let ((records (make-hash-table :test #'equal))
        (deletions (make-hash-table :test #'equal))
        (keys (make-hash-table :test #'equal))
        plan)
    (dolist (record (car wal))
      (let ((id (plist-get record :id)))
        (puthash id t records)
        (when (eq t (plist-get record :tombstone))
          (puthash id (gethash id (nth 1 wal)) deletions))))
    (pcase-dolist (`(,id . ,kind) (car external))
      (when (eq kind 'tombstone)
        (unless (or (gethash id records) (gethash id histories))
          (user-error "Cannot attest EXTERNAL deletion for unknown headline %s" id))
        (puthash id (gethash id (nth 1 external)) deletions)))
    (maphash (lambda (id _)
               (unless (or (gethash id histories) (gethash id deletions))
                 (user-error "No recoverable source for live WAL headline %s" id)))
             records)
    (maphash
     (lambda (id evidence)
       (let* ((history (gethash id histories))
              (current (org-glance-version:candidates history))
              (root (org-glance-graph:data-path graph))
              (key (org-glance-graph--family-key id)))
         (when (or (gethash key keys)
                   (cl-some (lambda (authority)
                              (let ((entry (org-glance-graph--authority-family authority id t)))
                                (and entry (not (equal id (car entry))))))
                            (org-glance-graph:data-paths graph)))
           (user-error "Ambiguous storage spelling for deleted headline %s" id))
         (puthash key t keys)
         (cond
          ((and current (cl-every (lambda (event)
                                    (eq (org-glance-version:kind event) 'tombstone)) current))
           (when (cl-some (lambda (event)
                            (and (eq (org-glance-version:kind event) 'snapshot)
                                 (equal (org-glance-version:producer event) "legacy"))) history)
             (user-error "Residual legacy source for deleted headline %s" id)))
          (history (user-error "History contradicts deletion of headline %s" id))
          (t
           (dolist (authority (org-glance-graph:data-paths graph))
             (let* ((family (org-glance-graph--family-path authority id))
                    (path (expand-file-name "data.archive" family)))
               (when (file-exists-p path)
                 (user-error "Residual authored source for deleted headline %s at %s" id path))))
           (let ((path (org-glance-graph--headline-data-path graph id t)))
             (unless (equal path (org-glance-graph--family-path root id))
               (user-error "Ambiguous publication location for headline %s" id))
             (push (list id path evidence) plan)))))) deletions)
    (sort plan (lambda (a b) (string< (car a) (car b))))))

(defun org-glance-store-import--envelope-bytes (version)
  "Encode VERSION exactly as written by the immutable publisher."
  (encode-coding-string (concat (json-serialize (org-glance-version--plist version)) "\n")
                        'utf-8-unix))

(defun org-glance-store-import--reserved-output (root reservation)
  "Return RESERVATION's final path and any interrupted staging paths below ROOT."
  (let* ((version (car reservation))
         (final (org-glance-version:directory version))
         (parent (file-name-directory final)))
    (org-glance-store-import--safe-path root final)
    (cons final
          (when (file-directory-p parent)
            (let ((expected (org-glance-store-import--envelope-bytes version)))
              (cl-loop for stage in (directory-files
                                    parent t (rx string-start ".version-" (+ alnum) string-end))
                       for meta = (expand-file-name "meta.json" stage)
                       when (and (org-glance-store-import--safe-path root stage)
                                 (file-accessible-directory-p stage)
                                 (let ((files (directory-files stage nil directory-files-no-dot-files-regexp)))
                                   (or (null files)
                                       (and (equal files '("meta.json"))
                                            (org-glance-store-import--safe-path root meta)
                                            (file-regular-p meta)
                                            (<= (file-attribute-size (file-attributes meta))
                                                (length expected))
                                            (string-prefix-p (org-glance-checkpoint--read-bytes meta)
                                                             expected)))))
                       collect stage))))))

(defun org-glance-store-import--published-p (version histories)
  "Verify reserved VERSION if already published in HISTORIES."
  (when-let* ((id (org-glance-version:headline version))
              (published (cl-find (org-glance-version:id version) (gethash id histories)
                                  :key #'org-glance-version:id :test #'equal)))
    (unless (and (org-glance-version:valid published)
                 (equal (org-glance-version:directory published)
                        (org-glance-version:directory version))
                 (equal (org-glance-cache--file-digest
                         (expand-file-name "meta.json" (org-glance-version:directory published)))
                        (secure-hash 'sha256 (org-glance-store-import--envelope-bytes version))))
      (user-error "Divergent reserved Tombstone for headline %s" id))
    t))

(defun org-glance-store-import--preflight (graph receipt)
  "Verify all inputs in GRAPH and return a plan bound to the observed frontier.
RECEIPT contains any previously reserved event identities."
  (let ((org-glance-version--observations nil)
        (org-glance-version--payloads nil)
        (org-glance-version--inventories nil))
    (org-glance-graph--with-source-context
     (let* ((root (org-glance-graph:directory graph))
            (meta (org-glance-graph:meta-path graph))
            (data (mapcar (lambda (path) (expand-file-name path root))
                          '(".org-glance/data" ".org-glance/local/data")))
            (reserved (cdr receipt))
            (excluded (cl-mapcan (apply-partially #'org-glance-store-import--reserved-output root)
                                 reserved))
            (source-proof (mapcar (lambda (path) (org-glance-store-import--tree-proof root path excluded))
                                  data))
            (schema (org-glance-store-import--file-proof root (expand-file-name "SCHEMA" meta)))
            (wal (org-glance-store-import--wal graph))
            (external (org-glance-store-import--external graph))
            (checkpoint-root (org-glance-checkpoint--root graph))
            (checkpoints (org-glance-store-import--tree-proof root checkpoint-root nil))
            (histories (org-glance-store-import--histories graph))
            (planned (org-glance-store-import--deletions graph wal external histories))
            pending cache-proof)
       (dolist (name '("org-glance.sqlite3" "glance-index.sqlite3" "glance.sqlite3"))
         (let* ((path (org-glance-graph:cache-file graph name))
		(evidence (org-glance-store-import--sqlite-evidence root path)))
           (org-glance-store-import--verify-rows (car evidence) histories path)
           (push (cadr evidence) cache-proof)))
       (dolist (descriptor (org-glance-checkpoint--descriptors graph))
         (let* ((artifact (org-glance-checkpoint--read-artifact graph descriptor))
		(rows (org-glance-checkpoint--table-rows
                       (plist-get artifact :tables) "headline_event" "logical_id" "event_id" "envelope")))
           (org-glance-store-import--verify-rows rows histories (plist-get descriptor :descriptorPath))))
       (dolist (entry reserved)
         (let* ((version (car entry))
		(id (org-glance-version:headline version)))
           (unless (org-glance-store-import--published-p version histories)
             (unless (when-let* ((deletion (assoc id planned)))
                       (equal (cdr entry) (apply #'vector (nth 2 deletion))))
               (user-error "Reserved deletion evidence changed for headline %s" id))
             (push entry pending))))
       (let ((frontier (secure-hash 'sha256 (prin1-to-string
                                             (list schema (nth 2 wal) (nth 2 external)
                                                   source-proof checkpoints cache-proof)))))
         (when (and pending (not (equal (car receipt) frontier)))
           (user-error "Legacy store inputs changed since reservation at %s" meta))
         (when (and receipt
                    (cl-set-difference (mapcar #'car planned)
                                       (mapcar (lambda (entry) (org-glance-version:headline (car entry)))
                                               pending)
                                       :test #'equal))
           (user-error "Legacy store has additional deletions after reservation at %s" meta))
         (list :frontier frontier :planned planned :pending pending))))))

(defun org-glance-store-import--reserve (path frontier planned)
  "Write a receipt to PATH binding new events for PLANNED to FRONTIER."
  (let ((versions
         (mapcar (lambda (entry)
                   (pcase-let ((`(,id ,dir ,evidence) entry))
                     (cons (org-glance-version:prepare dir id :kind 'tombstone
                                                       :producer org-glance-store-import--producer)
                           (apply #'vector evidence))))
                 planned)))
    (org-glance--atomic-write
     path (concat (json-serialize
                   (list :schema org-glance-store-import--receipt-schema :frontier frontier
                         :events (vconcat
                                  (mapcar (lambda (pair)
                                            (list :envelope (org-glance-version--plist (car pair))
                                                  :evidence (cdr pair)))
                                          versions))))
                  "\n") nil)
    versions))

;;;###autoload
(cl-defun org-glance-store-import:run (directory &key apply)
  "Inspect DIRECTORY's stopped legacy store copy and plan its deletion import.
With APPLY, reserve and publish attested Tombstones after revalidating all
inputs.  On interruption, resume the saved reservation.  Preserve original
WAL, notification cursors, snapshots, private caches and journal bytes.
Return the verified frontier, planned deletions and publication count."
  (unless (and (stringp directory) (not (file-remote-p directory))
               (file-accessible-directory-p directory))
    (user-error "Supply a local stopped store copy"))
  (let* ((root (directory-file-name (file-truename directory)))
         (graph (make-org-glance-graph :directory root))
         (meta (expand-file-name ".org-glance/meta" root))
         (path (expand-file-name org-glance-store-import--receipt-name meta))
         (lock (concat path ".lock")))
    (org-glance-store-import--safe-path root path)
    (unless (and (file-accessible-directory-p meta) (not (gethash root org-glance-graph:list)))
      (user-error "Supply a stopped graph copy with a legacy WAL at %s" root))
    (org-glance-store-import--file-proof root (expand-file-name "SCHEMA" meta))
    (org-glance-storage:check meta)
    (if (not apply)
        (org-glance-store-import--preflight graph (org-glance-store-import--verified-receipt graph path))
      (org-glance-session:require-current root)
      (condition-case nil
          (make-directory lock)
        (file-already-exists (user-error "Legacy store import is locked at %s" lock)))
      (unwind-protect
          (let* ((receipt (org-glance-store-import--verified-receipt graph path))
                 (plan (org-glance-store-import--preflight graph receipt))
                 (frontier (plist-get plan :frontier))
                 (planned (plist-get plan :planned))
                 (pending (plist-get plan :pending))
                 (published 0))
            (when (or planned pending)
              (unless (equal plan (org-glance-store-import--preflight graph receipt))
                (user-error "Legacy store inputs changed before publication at %s" root))
              (dolist (entry (or pending (org-glance-store-import--reserve path frontier planned)))
                (let* ((version (car entry))
                       (id (org-glance-version:headline version))
                       (dir (org-glance-graph--writable-family-directory graph id)))
                  (unless (equal (org-glance-version:path dir (org-glance-version:id version))
                                 (org-glance-version:directory version))
                    (user-error "Legacy store publication location changed for headline %s" id))
                  (org-glance-version--publish version nil)
                  (cl-incf published))))
            (plist-put plan :published published))
        (delete-directory lock)))))

(defun org-glance-store-import:batch ()
  "Run the offline import from batch Emacs with DIRECTORY and optional --apply."
  (let* ((args command-line-args-left)
         (directory (car args))
         (apply (equal (cdr args) '("--apply"))))
    (unless (and noninteractive directory (not (string-prefix-p "--" directory))
                 (or apply (null (cdr args))))
      (user-error "Usage: org-glance-store-import:batch DIRECTORY [--apply]"))
    (setq command-line-args-left nil)
    (let ((result (org-glance-store-import:run directory :apply apply)))
      (princ (format "Verified frontier %s\n" (plist-get result :frontier)))
      (dolist (entry (plist-get result :planned))
        (princ (format "Attested deletion %s\n" (car entry))))
      (princ (if apply
                 (format "Published %d Tombstones\n" (plist-get result :published))
               "Preview complete\n")))))

(provide 'org-glance-store-import)
;;; org-glance-store-import.el ends here
