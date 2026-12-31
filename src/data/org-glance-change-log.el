;;; org-glance-change-log.el --- Shared managed-family notice framing -*- lexical-binding: t; -*-

(require 'org-glance-session)
(require 'cl-lib)
(require 'json)
(require 'org-id)
(require 'subr-x)

(defconst org-glance-change-log:line-limit 4096)
(defconst org-glance-change-log:segment-limit 65536)
(defconst org-glance-change-log--last-segment-number 99999999)

(defun org-glance-change-log:writer-id-p (id)
  "Return non-nil when ID is a canonical writer directory name."
  (let ((case-fold-search nil))
    (and (stringp id)
         (string-match-p
          "\\`[0-9a-f]\\{8\\}\\(?:-[0-9a-f]\\{4\\}\\)\\{3\\}-[0-9a-f]\\{12\\}\\'" id))))

(defun org-glance-change-log:segment-number (name)
  "Read the canonical segment number from NAME, or return nil."
  (let ((case-fold-search nil))
    (when (string-match "\\`\\([0-9]\\{8\\}\\)\\.jsonl\\'" name)
      (string-to-number (match-string 1 name)))))

(defun org-glance-change-log:rollover-p (held next)
  "Return non-nil if adding NEXT bytes to HELD exceeds the segment limit."
  (> (+ held next) org-glance-change-log:segment-limit))

(defun org-glance-change-log--non-scalar-p (char)
  "Return non-nil when CHAR is outside the Unicode scalar range."
  (or (<= #xd800 char #xdfff) (> char #x10ffff)))

(defun org-glance-change-log--id-p (id)
  "Return non-nil when ID is safe as a wire path component."
  (and (not (string-empty-p id))
       (not (equal id "."))
       (not (string-prefix-p "~" id))
       (not (string-search ".." id))
       (not (cl-some
             (lambda (char)
               (or (= char ?/) (= char ?\\)
                   (< char 32) (<= 127 char 159)
                   (org-glance-change-log--non-scalar-p char)))
             id))))

(defun org-glance-change-log--valid-notice-p (effect family event)
  "Return non-nil when EFFECT, FAMILY and EVENT form a v1 notice."
  (and (member effect '("put" "delete"))
       (org-glance-change-log--id-p family)
       (org-glance-change-log--id-p event)
       (or (<= (length family) 2)
           (let ((suffix (substring family 2)))
             (and (not (equal suffix "."))
                  (not (string-prefix-p "~" suffix)))))))

(defun org-glance-change-log:encode (effect family event)
  "Encode EFFECT, FAMILY and EVENT as one UTF-8 notice ending in LF."
  (unless (org-glance-change-log--valid-notice-p effect family event)
    (error "Invalid change-log notice"))
  (let ((raw (encode-coding-string
              (concat (json-serialize (vector "1" effect family event)) "\n")
              'utf-8-unix)))
    (when (> (length raw) org-glance-change-log:line-limit)
      (error "Change-log notice exceeds the line limit"))
    raw))

(defun org-glance-change-log--decode (raw)
  "Decode the unibyte line RAW, returning a notice or a failure symbol."
  (let ((text (decode-coding-string raw 'utf-8-unix)))
    (if (or (string-prefix-p (unibyte-string #xef #xbb #xbf) raw)
            (string-search "\r" text)
            (cl-some #'org-glance-change-log--non-scalar-p text))
        'malformed
      (condition-case nil
          (let ((fields (json-parse-string text :object-type 'hash-table
                                           :array-type 'array :null-object :null)))
            (cond
             ((not (and (vectorp fields) (= (length fields) 4)
                        (cl-every #'stringp fields))) 'malformed)
             ((not (equal (aref fields 0) "1")) 'unsupported)
             ((org-glance-change-log--valid-notice-p
               (aref fields 1) (aref fields 2) (aref fields 3))
              (list (aref fields 1) (aref fields 2) (aref fields 3)))
             (t 'malformed)))
        (json-error 'malformed)))))

(defun org-glance-change-log--offset-valid-p (raw offset)
  "Return non-nil if OFFSET is a record boundary in unibyte RAW."
  (and (<= 0 offset (length raw))
       (or (zerop offset) (= (aref raw (1- offset)) ?\n))))

(defun org-glance-change-log:scan (raw offset)
  "Scan unibyte segment RAW from byte OFFSET.
Return a plist with :offset, :records and :blocked.  Each record starts
with its ending byte offset.  Stop at the first unreadable record."
  (when (multibyte-string-p raw)
    (error "Change-log input must be unibyte"))
  (let ((size (length raw))
        records blocked)
    (cond
     ((> size org-glance-change-log:segment-limit)
      (setq blocked 'segment-too-large))
     ((not (org-glance-change-log--offset-valid-p raw offset))
      (setq blocked 'invalid-offset))
     (t
      (while (and (< offset size) (not blocked))
        (let ((lf (string-search "\n" raw offset)))
          (cond
           ((>= (- (or lf size) offset) org-glance-change-log:line-limit)
            (setq blocked 'line-too-large))
           ((not lf) (setq blocked 'torn-tail))
           (t
            (let ((notice (org-glance-change-log--decode (substring raw offset lf))))
              (if (symbolp notice)
                  (setq blocked notice)
                (setq offset (1+ lf))
                (push (cons offset notice) records)))))))))
    (list :offset offset :records (nreverse records) :blocked blocked)))

(defvar org-glance-change-log--writers (make-hash-table :test #'equal)
  "Segment incarnation, number and bytes by opted-in graph and scope.")

(defcustom org-glance-change-log-pilot-directory nil
  "Select one graph directory for experimental title delivery.
Set an absolute path before opening the graph.  Nil keeps ordinary delivery.
Restart Emacs after changing the selection."
  :group 'org-glance
  :type '(choice (const :tag "Ordinary delivery" nil) directory))

(defun org-glance-change-log:pilot-p (root)
  "Return non-nil when ROOT is the selected pilot graph."
  (when-let* ((dir org-glance-change-log-pilot-directory)
              ((file-name-absolute-p dir)))
    (or (equal (file-name-as-directory dir) (file-name-as-directory root))
        (equal (file-name-as-directory (file-truename dir))
               (file-name-as-directory (file-truename root))))))

(defun org-glance-change-log--directories (root local)
  "Return ordered log ancestors for ROOT and LOCAL."
  (let* ((store (expand-file-name ".org-glance" root))
         (base (if local (expand-file-name "local" store) store)))
    (append (if local (list store base) (list store))
            (list (expand-file-name "log" base)))))

(defun org-glance-change-log--direct-directory-p (path)
  "Return non-nil for a direct, accessible PATH."
  (and (not (file-symlink-p path)) (file-accessible-directory-p path)))

(defun org-glance-change-log:append-put (root local id event)
  "Append a scoped ID EVENT notice after its Snapshot committed in ROOT."
  (org-glance-session:require-current root)
  (let* ((bytes (org-glance-change-log:encode "put" id event))
         (key (cons (file-truename root) local))
         (held (or (gethash key org-glance-change-log--writers)
                   (list (downcase (org-id-uuid)) 0 0)))
         (writer (car held))
         (number (nth 1 held))
         (size (nth 2 held))
         (ancestors (org-glance-change-log--directories root local))
         (directory (expand-file-name writer (car (last ancestors)))))
    (when (org-glance-change-log:rollover-p size (length bytes))
      (setq number (1+ number) size 0))
    (condition-case err
        (progn
          (unless (<= number org-glance-change-log--last-segment-number)
            (error "Change-log segment number exhausted"))
          (dolist (path (append ancestors (list directory)))
            (unless (or (file-exists-p path) (file-symlink-p path))
              (condition-case nil (make-directory path) (file-already-exists nil)))
            (unless (org-glance-change-log--direct-directory-p path)
              (error "Unsafe change-log directory")))
          (let* ((file (expand-file-name (format "%08d.jsonl" number) directory))
                 (attributes (file-attributes file 'integer)))
            (unless (and (not (file-symlink-p file))
                         (if attributes
                             (and (file-regular-p file)
                                  (= 1 (file-attribute-link-number attributes))
                                  (= size (file-attribute-size attributes)))
                           (= size 0)))
              (error "Changed change-log segment"))
            (let ((coding-system-for-write 'no-conversion))
              (write-region bytes nil file t 'silent)))
          (puthash key (list writer number (+ size (length bytes)))
                   org-glance-change-log--writers)
          t)
      (error
       (puthash key (list writer (1+ number) 0) org-glance-change-log--writers)
       (signal (car err) (cdr err))))))

(defun org-glance-change-log--names (directory)
  "Return DIRECTORY entries, with unreadable directories isolated."
  (condition-case nil (directory-files directory nil nil t) (file-error nil)))

(defun org-glance-change-log--segment-stamp (file)
  "Return FILE's mutation stamp when it is a direct, singly linked segment."
  (let ((attributes (file-attributes file 'integer)))
    (when (and attributes (not (file-symlink-p file))
               (file-regular-p file) (= 1 (file-attribute-link-number attributes)))
      (list (file-attribute-size attributes)
            (file-attribute-modification-time attributes)
            (file-attribute-status-change-time attributes)
            (file-attribute-inode-number attributes)
            (file-attribute-device-number attributes)))))

(defun org-glance-change-log:own-writers (root)
  "Return this process's writer incarnations for ROOT."
  (let ((canonical (file-truename root)))
    (delq nil (mapcar (lambda (local)
                       (car (gethash (cons canonical local) org-glance-change-log--writers)))
                     '(nil t)))))

(defun org-glance-change-log:retire-writers (root)
  "Finish this process's writer incarnations after a cursor reset in ROOT."
  (let ((canonical (file-truename root)))
    (dolist (local '(nil t))
      (remhash (cons canonical local) org-glance-change-log--writers))))

(defun org-glance-change-log:segments (root)
  "Return ROOT's direct segment keys, paths, stamps and ancestor paths."
  (cl-loop for local in '(nil t)
           for parents = (org-glance-change-log--directories root local)
           for directory = (car (last parents))
           for scope = (if local "local" "portable")
           when (cl-every #'org-glance-change-log--direct-directory-p parents)
           append
           (cl-loop for writer in (org-glance-change-log--names directory)
                    for path = (expand-file-name writer directory)
                    for ancestors = (append parents (list path))
                    when (and (org-glance-change-log:writer-id-p writer)
                              (org-glance-change-log--direct-directory-p path))
                    append
                    (cl-loop for name in (org-glance-change-log--names path)
                             for file = (expand-file-name name path)
                             for stamp = (and (org-glance-change-log:segment-number name)
                                              (org-glance-change-log--segment-stamp file))
                             when stamp collect
                             (list (concat scope "/" writer "/" name) file stamp ancestors)))))

(defun org-glance-change-log:read-segment (file stamp ancestors)
  "Read bounded unibyte bytes from FILE with STAMP and direct ANCESTORS."
  (unless (and (cl-every #'org-glance-change-log--direct-directory-p ancestors)
               (equal stamp (org-glance-change-log--segment-stamp file)))
    (signal 'file-error (list "Unsafe or changed change-log segment" file)))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'no-conversion))
      (insert-file-contents-literally file nil 0
                                      (1+ org-glance-change-log:segment-limit)))
    (unless (and (cl-every #'org-glance-change-log--direct-directory-p ancestors)
                 (equal stamp (org-glance-change-log--segment-stamp file)))
      (signal 'file-error (list "Changed change-log segment during read" file)))
    (buffer-string)))

(defun org-glance-change-log:capture (root)
  "Return scoped bounded segment bytes in ROOT."
  (delq nil
        (mapcar (pcase-lambda (`(,key ,file ,stamp ,ancestors))
                  (condition-case nil
                      (cons key (org-glance-change-log:read-segment file stamp ancestors))
                    (file-error nil)))
                (org-glance-change-log:segments root))))

(provide 'org-glance-change-log)
;;; org-glance-change-log.el ends here
