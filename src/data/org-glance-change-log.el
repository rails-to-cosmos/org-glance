;;; org-glance-change-log.el --- Managed family notice framing and private offsets -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
(require 'org-id)
(require 'seq)
(require 'sqlite)
(require 'subr-x)

(defconst org-glance-change-log:line-limit 4096)
(defconst org-glance-change-log:segment-limit 65536)
(defconst org-glance-change-log:empty-cursor
  (cons 0 (secure-hash 'sha256 ""))
  "Position and SHA-256 of an empty consumed prefix.")

(defun org-glance-change-log:writer-id-p (id)
  "Return non-nil when ID is a canonical writer directory name."
  (let ((case-fold-search nil))
    (and (stringp id)
         (string-match-p
          "\\`[0-9a-f]\\{8\\}\\(?:-[0-9a-f]\\{4\\}\\)\\{3\\}-[0-9a-f]\\{12\\}\\'" id))))

(defun org-glance-change-log:segment-number (name)
  "Read a canonical segment NAME, or return nil."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\([0-9]\\{8\\}\\)\\.jsonl\\'" name)
      (string-to-number (match-string 1 name)))))

(defun org-glance-change-log:rollover-p (held next)
  "Report whether NEXT bytes exceed a segment holding HELD bytes."
  (> (+ held next) org-glance-change-log:segment-limit))

(defun org-glance-change-log--id-p (id)
  (and (stringp id)
       (> (length id) 0)
       (not (equal id "."))
       (not (string-search ".." id))
       (not (cl-some
             (lambda (char)
               (or (= char ?/) (= char ?\\)
                   (< char 32) (<= 127 char 159)
                   (<= #xd800 char #xdfff) (> char #x10ffff)))
             id))))

(defun org-glance-change-log--valid-notice-p (effect family event)
  (and (member effect '("put" "delete" "move-in" "move-out"))
       (org-glance-change-log--id-p family)
       (org-glance-change-log--id-p event)))

(defun org-glance-change-log:encode (effect family event)
  "Encode one complete v1 notice with EFFECT, FAMILY and EVENT."
  (unless (org-glance-change-log--valid-notice-p effect family event)
    (error "Invalid change-log notice"))
  (let ((raw (encode-coding-string
              (concat (json-serialize (vector "1" effect family event)) "\n")
              'utf-8-unix)))
    (when (> (length raw) org-glance-change-log:line-limit)
      (error "Change-log notice exceeds the line limit"))
    raw))

(defun org-glance-change-log--decode (raw)
  (let ((text (decode-coding-string raw 'utf-8-unix)))
    (if (or (string-prefix-p (unibyte-string #xef #xbb #xbf) raw)
            (string-search "\r" text)
            (cl-some (lambda (char) (or (<= #xd800 char #xdfff)
                                       (> char #x10ffff))) text))
        'malformed
      (condition-case nil
          (let ((fields (json-parse-string text :object-type 'hash-table
                                           :array-type 'array :null-object :null)))
            (cond
             ((and (vectorp fields) (> (length fields) 0)
                   (stringp (aref fields 0)) (not (equal (aref fields 0) "1")))
              'unsupported)
             ((and (vectorp fields) (= (length fields) 4)
                   (equal (aref fields 0) "1")
                   (org-glance-change-log--valid-notice-p
                    (aref fields 1) (aref fields 2) (aref fields 3)))
              (list (aref fields 1) (aref fields 2) (aref fields 3)))
             (t 'malformed)))
        (json-error 'malformed)))))

(defun org-glance-change-log:scan (raw cursor)
  "Read notices in unibyte RAW after CURSOR without advancing durable state.
Return a plist with :cursor, :records and :blocked.  Each record starts
with its ending byte offset.  A divergent cursor returns :replaced.
An oversized segment returns :segment-too-large."
  (when (multibyte-string-p raw)
    (error "Change-log input must be unibyte"))
  (let ((size (length raw))
        (from (car cursor))
        records blocked)
    (cond
     ((> size org-glance-change-log:segment-limit)
      (list :cursor cursor :blocked 'segment-too-large))
     ((or (< from 0) (> from size)
          (and (> from 0) (/= (aref raw (1- from)) ?\n))
          (not (equal (cdr cursor)
                      (secure-hash 'sha256 raw 0 from))))
      (list :cursor cursor :blocked 'replaced))
     (t
      (while (and (< from size) (not blocked))
        (let ((lf (string-search "\n" raw from)))
          (cond
           ((> (- (if lf (1+ lf) size) from) org-glance-change-log:line-limit)
            (setq blocked 'line-too-large))
           ((not lf) (setq blocked 'torn-tail))
           (t
            (let ((notice (org-glance-change-log--decode (substring raw from lf))))
              (if (symbolp notice)
                  (setq blocked notice)
                (setq from (1+ lf))
                (push (cons from notice) records)))))))
      (list :cursor (if (= from (car cursor)) cursor
                      (org-glance-change-log:cursor-at raw from))
            :records (nreverse records)
            :blocked blocked)))))

(defun org-glance-change-log:initialise (db)
  "Install private change-log cursors and pending observations on DB."
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_cursor (segment TEXT PRIMARY KEY, byte_offset INTEGER NOT NULL, prefix_sha256 TEXT NOT NULL)")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_pending (segment TEXT NOT NULL, byte_offset INTEGER NOT NULL, notice TEXT NOT NULL, PRIMARY KEY(segment, byte_offset))")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_detached_pending (segment TEXT NOT NULL, byte_offset INTEGER NOT NULL, notice TEXT NOT NULL, retired_prefix TEXT NOT NULL, PRIMARY KEY(segment,byte_offset,retired_prefix))"))

(defun org-glance-change-log:cursor (db segment)
  "Read the committed cursor for SEGMENT from DB."
  (when-let* ((row (car (sqlite-select
                        db "SELECT byte_offset,prefix_sha256 FROM change_log_cursor WHERE segment=?"
                        (vector segment)))))
    (cons (car row) (cadr row))))

(defun org-glance-change-log:cursors (db)
  "Return DB's saved cursor positions by segment key."
  (mapcar (lambda (row) (cons (car row) (cons (nth 1 row) (nth 2 row))))
          (sqlite-select db "SELECT segment,byte_offset,prefix_sha256 FROM change_log_cursor")))

(defun org-glance-change-log:write-progress (db segment expected next pending)
  "Write NEXT and PENDING for SEGMENT in the caller's row transaction.
EXPECTED is the acquired position, or nil for an unseen segment.  A
changed committed cursor aborts the caller's transaction.  Each PENDING
entry holds an ending offset followed by its UTF-8-decoded notice text."
  (unless (equal expected (org-glance-change-log:cursor db segment))
    (error "Change-log cursor advanced during observation: %s" segment))
  (dolist (entry pending)
    (sqlite-execute db "INSERT INTO change_log_pending(segment,byte_offset,notice) VALUES(?,?,?)"
                    (vector segment (car entry) (cdr entry))))
  (sqlite-execute db "INSERT INTO change_log_cursor(segment,byte_offset,prefix_sha256) VALUES(?,?,?) ON CONFLICT(segment) DO UPDATE SET byte_offset=excluded.byte_offset,prefix_sha256=excluded.prefix_sha256"
                  (vector segment (car next) (cdr next))))

(defun org-glance-change-log:reset-cursors (db expired)
  "Retire EXPIRED cursor positions in the authoritative publication transaction."
  (dolist (entry expired)
    (let ((key (car entry))
          (expected (cdr entry)))
      (unless (equal expected (org-glance-change-log:cursor db key))
        (error "Change-log cursor advanced during reset: %s" key))
      (sqlite-execute db "INSERT OR IGNORE INTO change_log_detached_pending SELECT segment,byte_offset,notice,? FROM change_log_pending WHERE segment=?"
                      (vector (cdr expected) key))
      (sqlite-execute db "DELETE FROM change_log_pending WHERE segment=?" (vector key))
      (sqlite-execute db "DELETE FROM change_log_cursor WHERE segment=?" (vector key)))))

(defun org-glance-change-log:pending-page (db position)
  "Read up to 64 pending rows in DB after POSITION."
  (pcase-let ((`(,key ,end ,retired) position))
    (sqlite-select db "SELECT segment,byte_offset,notice,'' AS retired_prefix FROM (SELECT segment,byte_offset,notice FROM change_log_pending WHERE (segment,byte_offset)>(?,?) ORDER BY segment,byte_offset LIMIT 64) UNION ALL SELECT segment,byte_offset,notice,retired_prefix FROM (SELECT segment,byte_offset,notice,retired_prefix FROM change_log_detached_pending WHERE (segment,byte_offset,retired_prefix)>(?,?,?) ORDER BY segment,byte_offset,retired_prefix LIMIT 64) ORDER BY segment,byte_offset,retired_prefix LIMIT 64"
                   (vector key end key end retired))))

(defun org-glance-change-log:pending-p (db)
  "Return whether DB has any unresolved notices."
  (sqlite-select db "SELECT 1 FROM change_log_pending UNION ALL SELECT 1 FROM change_log_detached_pending LIMIT 1"))

(defun org-glance-change-log:retire-pending (db row)
  "Retire ROW from DB in its publishing transaction, when still current."
  (if (string-empty-p (nth 3 row))
      (sqlite-execute db "DELETE FROM change_log_pending WHERE segment=? AND byte_offset=? AND notice=?"
                      (vconcat (seq-take row 3)))
    (sqlite-execute db "DELETE FROM change_log_detached_pending WHERE segment=? AND byte_offset=? AND notice=? AND retired_prefix=?"
                    (vconcat row)))
  (= 1 (caar (sqlite-select db "SELECT changes()"))))

(defun org-glance-change-log:pending-record (line)
  "Decode saved pending LINE into an effect, family and event."
  (cdar (plist-get (org-glance-change-log:scan
                    (encode-coding-string line 'utf-8-unix)
                    org-glance-change-log:empty-cursor)
                   :records)))

(defun org-glance-change-log:mode ()
  "Return the session's managed-family delivery mode."
  (pcase (getenv "GLANCE_CHANGE_LOG")
    ("dual" 'dual)
    ("only" 'only)
    (_ 'legacy)))

(defun org-glance-change-log--stream (root scope)
  (expand-file-name (if (eq scope 'portable) ".org-glance/log" ".org-glance/local/log") root))

(cl-defun org-glance-change-log--entries (directory accepts matches)
  (when (and (file-directory-p directory) (not (file-symlink-p directory)))
    (cl-loop for name in (directory-files directory nil nil)
             for path = (expand-file-name name directory)
             when (and (funcall matches name) (funcall accepts path) (not (file-symlink-p path)))
             collect name)))

(defun org-glance-change-log:segments (root)
  "Return (identity path) entries for ROOT's portable and private streams."
  (cl-loop for scope in '(portable local)
           for base = (org-glance-change-log--stream root scope)
           append
           (cl-loop for writer in (org-glance-change-log--entries
                                   base #'file-directory-p #'org-glance-change-log:writer-id-p)
                    for directory = (expand-file-name writer base)
                    append
                    (cl-loop for file in (org-glance-change-log--entries
                                          directory #'file-regular-p #'org-glance-change-log:segment-number)
                             collect (list (format "%s/%s/%s" scope writer file)
                                           (expand-file-name file directory))))))

(defun org-glance-change-log:segment-absent-p (root key)
  "Return non-nil when ROOT conclusively lacks the scoped segment KEY."
  (pcase (split-string key "/")
    (`(,scope ,writer ,name)
     (let ((storage (pcase scope ("portable" 'portable) ("local" 'local))))
       (when (and storage (org-glance-change-log:writer-id-p writer)
                  (org-glance-change-log:segment-number name))
         (let* ((base (org-glance-change-log--stream root storage))
                (directory (expand-file-name writer base)))
           (unless (file-symlink-p base)
             (org-glance-change-log:path-absent-p (expand-file-name name directory)))))))))

(defun org-glance-change-log:path-absent-p (path)
  "Return non-nil when PATH's parent's listing proves absence."
  (let* ((path (directory-file-name path))
         (parent (file-name-directory path))
         (name (file-name-nondirectory path)))
    (unless (file-symlink-p (directory-file-name parent))
      (condition-case nil
          (not (directory-files parent nil (concat "\\`" (regexp-quote name) "\\'") t 1))
        (file-missing t)
        (file-error nil)))))

(defun org-glance-change-log:segment-stamp (key path)
  "Return PATH's observed file stamp under its stream KEY."
  (when-let* ((attributes (file-attributes path)))
    (append (list key (file-attribute-size attributes)
                  (file-attribute-inode-number attributes))
            (time-convert (file-attribute-modification-time attributes) 'list)
            (time-convert (file-attribute-status-change-time attributes) 'list))))

(defun org-glance-change-log:read-segment (path)
  "Read the bounded raw byte prefix at PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path nil 0 (1+ org-glance-change-log:segment-limit))
    (buffer-string)))

(defun org-glance-change-log:capture-prefixes (root)
  "Capture the complete supported prefixes visible in ROOT before its census."
  (cl-loop for (key path) in (condition-case nil (org-glance-change-log:segments root) (file-error nil))
           for bytes = (condition-case nil (org-glance-change-log:read-segment path) (file-error nil))
           for scan = (and bytes (org-glance-change-log:scan bytes org-glance-change-log:empty-cursor))
           for records = (plist-get scan :records)
           when records collect
           (let ((begin 0))
             (list key (plist-get scan :cursor)
                   (cl-loop for (end effect family event) in records
                            collect (list end effect family event
                                          (decode-coding-string (substring bytes begin end) 'utf-8-unix))
                            do (setq begin end))))))

(defun org-glance-change-log:cursor-at (raw end)
  "Return the cursor for byte END of RAW."
  (cons end (secure-hash 'sha256 raw 0 end)))

(cl-defstruct org-glance-change-log--writer directory (number 0) (bytes 0))

(defvar org-glance-change-log--writers (make-hash-table :test #'equal)
  "Process-owned writer by stream directory.")

(defun org-glance-change-log--claim-writer (base)
  (make-directory base t)
  (when (file-symlink-p base)
    (error "Change-log directory is a symlink: %s" base))
  (let ((directory (expand-file-name (downcase (org-id-uuid)) base)))
    (condition-case nil
        (progn
          (make-directory directory)
          (make-org-glance-change-log--writer :directory directory))
      (file-already-exists (org-glance-change-log--claim-writer base)))))

(defun org-glance-change-log--writer-path (writer)
  (expand-file-name (format "%08d.jsonl" (org-glance-change-log--writer-number writer))
                    (org-glance-change-log--writer-directory writer)))

(defun org-glance-change-log--append (base bytes)
  (let* ((writer (or (gethash base org-glance-change-log--writers)
                     (puthash base (org-glance-change-log--claim-writer base)
                              org-glance-change-log--writers)))
         (path (org-glance-change-log--writer-path writer))
         (held (org-glance-change-log--writer-bytes writer))
         (attributes (file-attributes path)))
    (when (or (org-glance-change-log:rollover-p held (length bytes))
              (/= (if attributes (file-attribute-size attributes) 0) held))
      (if (= (org-glance-change-log--writer-number writer) 99999999)
          (setq writer (puthash base (org-glance-change-log--claim-writer base)
                               org-glance-change-log--writers))
        (cl-incf (org-glance-change-log--writer-number writer))
        (setf (org-glance-change-log--writer-bytes writer) 0))
      (setq path (org-glance-change-log--writer-path writer)))
    (let ((from (org-glance-change-log--writer-bytes writer))
          (coding-system-for-write 'no-conversion)
          (write-region-inhibit-fsync nil))
      (write-region bytes nil path 'append 'silent)
      (cl-incf (org-glance-change-log--writer-bytes writer) (length bytes))
      (cons path from))))

(defun org-glance-change-log--relay-directory (root)
  (expand-file-name ".org-glance/local/relay/org-glance" root))

(defun org-glance-change-log--require-relay-directory (root)
  (dolist (path '(".org-glance/local" ".org-glance/local/relay" ".org-glance/local/relay/org-glance"))
    (when (file-symlink-p (expand-file-name path root))
      (error "Change-log relay directory is a symlink"))))

(defconst org-glance-change-log--pending-name "\\`[0-9a-f]\\{64\\}\\.pending\\'")

(defun org-glance-change-log--pending-name (bytes)
  (concat (secure-hash 'sha256 bytes) ".pending"))

(defun org-glance-change-log:queue-event (root version-path effect family event)
  "Commit the local relay obligation for EFFECT, FAMILY and EVENT before rename."
  (unless (eq (org-glance-change-log:mode) 'legacy)
    (org-glance-change-log--require-relay-directory root)
    (let* ((local (file-in-directory-p version-path (expand-file-name ".org-glance/local" root)))
           (scope (encode-coding-string (if local "local\n" "portable\n") 'utf-8-unix))
           (bytes (concat scope (org-glance-change-log:encode effect family event)))
           (directory (org-glance-change-log--relay-directory root)))
      (make-directory directory t)
      (let ((temp (make-temp-file (expand-file-name ".queue-" directory)))
            (coding-system-for-write 'no-conversion)
            (write-region-inhibit-fsync nil))
        (unwind-protect
            (progn
              (write-region bytes nil temp nil 'silent)
              (rename-file temp (expand-file-name (org-glance-change-log--pending-name bytes) directory) t)
              t)
          (when (file-exists-p temp) (delete-file temp)))))))

(defun org-glance-change-log:relay-stamp (root)
  "Return the directory identity and mutation stamp for ROOT's outbox."
  (unless (equal (getenv "GLANCE_TEST_CHANGE_LOG_RELAY") "pause")
    (let ((directory (org-glance-change-log--relay-directory root)))
      (when (file-directory-p directory)
        (org-glance-change-log:segment-stamp 'relay directory)))))

(defun org-glance-change-log:relay-pending-p (root)
  "Return whether ROOT has a named relay obligation."
  (let ((case-fold-search nil))
    (directory-files (org-glance-change-log--relay-directory root) nil
                     org-glance-change-log--pending-name t 1)))

(defun org-glance-change-log--read-obligation (path name)
  (let* ((bytes (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally path nil 0 (+ org-glance-change-log:line-limit 10))
                  (buffer-string)))
         (at (string-search "\n" bytes))
         (scope (and at (pcase (substring bytes 0 at) ("portable" 'portable) ("local" 'local))))
         (line (and scope (substring bytes (1+ at))))
         (scan (and line (org-glance-change-log:scan line org-glance-change-log:empty-cursor)))
         (records (plist-get scan :records)))
    (unless (and (= 1 (length records)) (not (plist-get scan :blocked))
                 (equal name (org-glance-change-log--pending-name bytes)))
      (error "Invalid change-log obligation"))
    (list scope (cdar records) line)))

(defun org-glance-change-log:family-path (root scope family)
  "Return FAMILY's scoped data directory within ROOT."
  (let* ((base (expand-file-name (if (eq scope 'local) ".org-glance/local/data" ".org-glance/data") root))
         (shard (if (> (length family) 2)
                    (concat (substring family 0 2) "/" (substring family 2))
                  family)))
    (expand-file-name shard base)))

(defun org-glance-change-log--relay-source (root scope family event)
  (expand-file-name (concat "versions/" event "/meta.json")
                    (org-glance-change-log:family-path root scope family)))

(defun org-glance-change-log:drain-relay (root appended)
  "Deliver ROOT's committed obligations, calling APPENDED after each append."
  (let ((mode (getenv "GLANCE_TEST_CHANGE_LOG_RELAY"))
        (case-fold-search nil)
        (directory (org-glance-change-log--relay-directory root)))
    (unless (equal mode "pause")
      (org-glance-change-log--require-relay-directory root)
      (when (file-directory-p directory)
        (dolist (name (directory-files directory nil org-glance-change-log--pending-name))
          (let ((path (expand-file-name name directory)))
            (when (and (file-regular-p path) (not (file-symlink-p path)))
              (condition-case problem
                  (pcase-let* ((`(,scope (,_ ,family ,event) ,line)
                                (org-glance-change-log--read-obligation path name)))
                    (when (file-regular-p (org-glance-change-log--relay-source root scope family event))
                      (let* ((written (org-glance-change-log--append (org-glance-change-log--stream root scope) line))
                             (segment (car written))
                             (writer (file-name-nondirectory (directory-file-name (file-name-directory segment))))
                             (key (format "%s/%s/%s" scope writer (file-name-nondirectory segment))))
                        (when (equal mode "after-append") (signal-process (emacs-pid) 9))
                        (let* ((before (org-glance-change-log:segment-stamp key segment))
                               (bytes (org-glance-change-log:read-segment segment))
                               (stable (and (equal before (org-glance-change-log:segment-stamp key segment))
                                            (equal (cadr before) (length bytes))
                                            before)))
                          (funcall appended family event (list key (cdr written) line bytes stable)))
                        (delete-file path))))
                (file-missing nil)
                (error (message "org-glance: change-log relay will retry: %s" (error-message-string problem)))))))))))

(defun org-glance-change-log:account-owned-snapshot (db appended)
  "Account contiguous APPENDED bytes when their exact projection is current.
A gap or changed prefix leaves the offset for the ordinary reader.
Return the observed stamp if the complete segment was accounted."
  (pcase-let* ((`(,key ,start ,record ,bytes ,stamp) appended)
               (end (+ start (length record)))
               (held (org-glance-change-log:cursor db key))
               (cursor (or held org-glance-change-log:empty-cursor)))
    (when (and (= (car cursor) start)
               (<= end (length bytes) org-glance-change-log:segment-limit)
               (or (zerop start) (= (aref bytes (1- start)) ?\n))
               (equal cursor (org-glance-change-log:cursor-at bytes start))
               (eq t (compare-strings record 0 nil bytes start end)))
      (org-glance-change-log:write-progress db key held (org-glance-change-log:cursor-at bytes end) nil)
      (when (= end (length bytes)) stamp))))

(provide 'org-glance-change-log)
;;; org-glance-change-log.el ends here
