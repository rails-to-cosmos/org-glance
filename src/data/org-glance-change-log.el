;;; org-glance-change-log.el --- Managed family notice framing and private offsets -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)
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
                      (secure-hash 'sha256 (substring raw 0 from)))))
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
                      (cons from (secure-hash 'sha256 (substring raw 0 from))))
            :records (nreverse records)
            :blocked blocked)))))

(defun org-glance-change-log:initialise (db)
  "Install private change-log cursors and pending observations on DB."
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_cursor (segment TEXT PRIMARY KEY, byte_offset INTEGER NOT NULL, prefix_sha256 TEXT NOT NULL)")
  (sqlite-execute db "CREATE TABLE IF NOT EXISTS change_log_pending (segment TEXT NOT NULL, byte_offset INTEGER NOT NULL, notice TEXT NOT NULL, PRIMARY KEY(segment, byte_offset))"))

(defun org-glance-change-log:cursor (db segment)
  "Read the committed cursor for SEGMENT from DB."
  (when-let* ((row (car (sqlite-select
                        db "SELECT byte_offset,prefix_sha256 FROM change_log_cursor WHERE segment=?"
                        (vector segment)))))
    (cons (car row) (cadr row))))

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

(provide 'org-glance-change-log)
;;; org-glance-change-log.el ends here
