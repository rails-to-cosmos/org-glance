;; -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'dash)
(require 'f)
(require 'json)
(require 'org)
(require 'org-id)

(require 'org-glance-core)
(require 'org-glance-change-log)
(require 'org-glance-utils)
(require 'org-glance-headline)
(require 'org-glance-job)
(require 'org-glance-version)
(require 'org-glance-storage)
(require 'org-glance-session)

(declare-function org-glance-cache:apply-rebuild-request "org-glance-cache" (graph))
(declare-function org-glance-cache:headline "org-glance-cache")
(declare-function org-glance-cache:live-headlines "org-glance-cache")
(declare-function org-glance-cache:material-state "org-glance-cache")
(declare-function org-glance-cache:material-content "org-glance-cache" (graph id))

(defvar org-glance-graph:list (make-hash-table :test #'equal)
  "Registered instances of `org-glance-graph' in current session.")

(defvar org-glance-graph--parsed-blobs nil
  "Exact content analyses shared within one write operation.")

(defvar org-glance-graph--checked-storage nil
  "Graphs whose canonical formats were checked for the current operation.")

(defvar org-glance-graph--family-components nil
  "Stamped directory spellings observed during one source operation.")

(defvar org-glance-graph--protect-family-spelling nil
  "Whether a batch refuses a change to an already seen family spelling.")

(cl-defstruct org-glance-graph--location-snapshot graph paths)

(cl-defstruct org-glance-graph--split-location root directories)

(defun org-glance-graph--paths-for-graph (graph snapshot)
  "Return SNAPSHOT's paths when it belongs to GRAPH."
  (when (and snapshot (eq graph (org-glance-graph--location-snapshot-graph snapshot)))
    (org-glance-graph--location-snapshot-paths snapshot)))

(defvar org-glance-graph--family-census nil
  "Exact owners and physical paths from the current complete census.")

(defvar org-glance-graph--reindex-locations nil
  "Family paths resolved while collecting the current reindex batch.")

(defvar org-glance-graph--reindex-location-proof nil
  "Directory stamps proving the current reindex batch's path selections.")

(defvar org-glance-graph--family-events-function #'org-glance-version:inventory
  "Function returning the published event IDs below a family directory.")

(defvar org-glance-config--native-scope nil
  "Most recent declaration-free native TODO scope in the current operation.")

(defmacro org-glance-graph--with-source-context (&rest body)
  "Run BODY with operation-local family, payload and parsing observations."
  (declare (indent 0))
  `(let ((org-glance-config--native-scope
          (or org-glance-config--native-scope (list nil)))
         (org-glance-graph--parsed-blobs
          (or org-glance-graph--parsed-blobs (make-hash-table :test #'equal)))
         (org-glance-version--observations
          (or org-glance-version--observations (make-hash-table :test #'equal)))
         (org-glance-version--payloads
          (or org-glance-version--payloads (make-hash-table :test #'equal)))
         (org-glance-version--inventories
          (or org-glance-version--inventories (make-hash-table :test #'equal)))
         (org-glance-graph--checked-storage
          (or org-glance-graph--checked-storage (make-hash-table :test #'eq))))
     ,@body))

;; invariant 7: single user, no mutex / locking.
(declare-function org-glance-config:current "org-glance-config")
(declare-function org-glance-config:local-tags-p "org-glance-config")
(defvar org-glance-config--retention-depth-key)
(declare-function org-glance-settings:tree "org-glance-config")

(cl-defstruct (org-glance-graph (:predicate org-glance-graph?)
                                   (:conc-name org-glance-graph:))
  (directory org-glance-directory :read-only t :type directory)
  ;; invariant 1: storage ordinal only -- never ordering, never in metadata.
  (seq 0 :type integer)
  (-paths nil)
  (-meta-cache nil)
  (-config :unread)
  (-config-error nil)
  (-deferred nil))

(defcustom org-glance-graph-segment-max-bytes (* 256 1024)
  "Soft cap, in bytes, on the open metadata segment before it is sealed.
Checked after each insert's whole batch, never split, so one may overshoot it."
  :group 'org-glance
  :type 'integer)

(defcustom org-glance-graph-compact-segment-count 4
  "Sealed-segment count that triggers automatic compaction.
A very large value disables it; then use \\[org-glance-graph-compact]."
  :group 'org-glance
  :type 'integer)

(cl-defstruct (org-glance-headline-metadata (:predicate org-glance-headline-metadata?)
                                               (:conc-name org-glance-headline-metadata:))
  (id nil :read-only t :type string)
  (state nil :read-only t :type string)
  (title nil :read-only t :type string)
  (tags nil :read-only t :type list)
  (hash nil :read-only t :type string)
  (schedule nil :read-only t :type string)
  (deadline nil :read-only t :type string)
  (priority nil :read-only t :type number)
  (linked? nil :read-only t :type boolean)
  (propertized? nil :read-only t :type boolean)
  (encrypted? nil :read-only t :type boolean)
  (relations nil :read-only t :type list)
  (links nil :read-only t :type list)
  (archived? nil :read-only t :type boolean)
  (commented? nil :read-only t :type boolean)
  (range nil :read-only t :type list)
  (recovery nil :read-only t :type string))

(defconst org-glance-headline-metadata:fields
  ;; SLOT          JSON-KEY      FROM-HEADLINE                                                ENCODE       DECODE
  `((id            :id           ,#'org-glance-headline:id                                 nil          nil)
    (state         :state        ,#'org-glance-headline:state                              nil          nil)
    (title         :title        ,#'org-glance-headline:title                              nil          nil)
    (tags          :tags         ,#'org-glance-headline:tags                               strings-vector strings-list)
    (hash          :hash         :hash                                                     nil          nil)
    (schedule      :schedule     ,#'org-glance-headline:schedule                           nil          nil)
    (deadline      :deadline     ,#'org-glance-headline:deadline                           nil          nil)
    (priority      :priority     ,#'org-glance-headline:priority                           nil          nil)
    (linked?       :linked       :linked                                                   nil          bool)
    (propertized?  :propertized  :propertized                                              nil          bool)
    (encrypted?    :encrypted    :encrypted                                                nil          bool)
    (relations     :relations    :relations                                                edges-vector edges-list)
    (links         :links        :links                                                    strings-vector strings-list)
    (archived?     :archived     ,#'org-glance-headline:archived?                          nil          bool)
    (commented?    :commented    ,#'org-glance-headline:commented?                         nil          bool)
    (range         :range        :range                                                    strings-vector strings-list)
    (recovery      :recovery     ,(lambda (_headline) nil)                                 nil          nil))
  "Single source of truth for the metadata projection's shape (invariant 4).
Drives `org-glance-headline:metadata', `serialize' and `deserialize'; a new
field is one row here plus one struct slot, checked at load.  FROM-HEADLINE is
a headline function or a keyword naming an `org-glance-headline--content-facts'
fact.  Row order is the JSON key order: append new fields at the end.")

(cl-defun org-glance-headline-metadata--check-fields (slots fields)
  "Signal unless FIELDS is a valid field table for struct SLOTS; else return t.
Checks slot ORDER, known FROM facts and vector ENCODE kinds (invariant 4).
SLOTS is `cl-struct-slot-info' minus its tag slot; runs at load."
  (org-glance--check-struct-field-order
   :slots slots :fields fields :subject "metadata")
  (cl-loop for (slot _json from encode) in fields
           for type = (plist-get (cddr (assq slot slots)) :type)
           do (when (and (keywordp from)
                         (not (memq from org-glance-headline--content-fact-keys)))
                (error "org-glance: metadata field %S reads unknown content fact %S"
                       slot from))
              (when (and (eq type 'list)
                         (not (memq encode '(strings-vector edges-vector))))
                (error "org-glance: list-valued metadata field %S needs a vector ENCODE kind, got %S"
                       slot encode)))
  t)

(org-glance-headline-metadata--check-fields
 (cdr (cl-struct-slot-info 'org-glance-headline-metadata))
 org-glance-headline-metadata:fields)

(cl-defun org-glance-headline-metadata--encode (kind value)
  "Coerce VALUE for serialization per ENCODE kind KIND.
Lists become vectors, the only shape `json-serialize' writes as an array."
  (pcase kind
    ('strings-vector (apply #'vector (org-glance--strings value)))
    ('edges-vector (apply #'vector
                          (mapcar (lambda (e) (if (cdr e) (vector (car e) (cdr e))
                                             (vector (car e))))
                                  value)))
    (_ value)))

(defsubst org-glance-headline-metadata--decode (kind value)
  "Coerce deserialized VALUE per DECODE kind KIND.
Edge kinds canonicalize to dash-slugs here (invariant 13)."
  (let ((value (unless (eq value :null) value)))
    (pcase kind
      ('bool (eq t value))
      ('strings-list (append value nil))
      ('edges-list (cl-loop for edge across (or value [])
                            for e = (append edge nil)
                            collect (cons (car e)
                                          (when (cadr e) (org-glance--kind-slug (cadr e))))))
      (_ value))))

(cl-defun org-glance-headline:metadata (headline)
  (cl-check-type headline org-glance-headline)
  (let ((facts (org-glance-headline--content-facts headline)))
    (apply #'make-org-glance-headline-metadata
           (cl-loop for (slot _json from) in org-glance-headline-metadata:fields
                    append (list (intern (concat ":" (symbol-name slot)))
                                 (if (keywordp from)
                                     (plist-get facts from)
                                   (funcall from headline)))))))

(cl-defun org-glance-headline:metadata* (obj)
  "Return OBJ's metadata, whether OBJ is metadata or a headline."
  (cl-typecase obj
    (org-glance-headline-metadata obj)
    (org-glance-headline (org-glance-headline:metadata obj))))

(cl-defun org-glance-headline-metadata:tag-strings (metadata)
  "Return METADATA's tags as distinct downcased strings (invariant 13).
Total over fresh symbol tags and deserialized strings, even in a vector."
  (delete-dups
   (mapcar #'org-glance--downcased-string
           (append (org-glance-headline-metadata:tags metadata) nil))))

(cl-defun org-glance-headline-metadata:relation-targets (metadata)
  "Return METADATA's distinct relation target ids, the `car' of each edge."
  (delete-dups (mapcar #'car (org-glance-headline-metadata:relations metadata))))

(cl-defun org-glance-headline-metadata:serialize* (obj)
  "Return OBJ as a record plist, serializing metadata; signal on anything else."
  (cl-typecase obj
    (org-glance-headline-metadata (org-glance-headline-metadata:serialize obj))
    (list obj)
    (t (error "Unable to determine object spec: %s" (prin1-to-string obj)))))

(cl-defun org-glance-headline-metadata:serialize (metadata)
  (cl-check-type metadata org-glance-headline-metadata)
  (cl-loop for (slot json _from encode) in org-glance-headline-metadata:fields
           for value = (cl-struct-slot-value 'org-glance-headline-metadata slot metadata)
           append (list json (org-glance-headline-metadata--encode encode value))))

(defconst org-glance-headline-metadata--decode-fields
  (cl-loop for (slot json _from _encode decode) in org-glance-headline-metadata:fields
           collect (list (intern (concat ":" (symbol-name slot))) json decode))
  "Constructor keywords and decode kinds derived from the metadata schema.")

(cl-defun org-glance-headline-metadata:deserialize (data)
  "Decode DATA, treating stored `glance:' links as relations on read.
Older records classified those links as plain links; this leaves the WAL
untouched while making their relation view current (invariant 5)."
  (cl-check-type data list)
  (let (edges plain)
    (dolist (link (org-glance-headline-metadata--decode
                   'strings-list (plist-get data :links)))
      (let ((edge (and (string-match
                        "\\`\\[\\[glance:\\([^]]+\\)\\]\\(?:\\[[^]]*\\]\\)?\\]\\'" link)
                       (org-glance--link-edge "glance" (match-string 1 link)))))
        (if edge (push edge edges) (push link plain))))
    (setq edges (nreverse edges)
          plain (nreverse plain))
    (apply #'make-org-glance-headline-metadata
           (cl-loop for (keyword json decode) in org-glance-headline-metadata--decode-fields
                    collect keyword
                    collect (if (eq keyword :links) plain
                              (let ((value (org-glance-headline-metadata--decode
                                            decode (plist-get data json))))
                                (if (eq keyword :relations)
                                    (delete-dups (append value edges))
                                  value)))))))

(cl-defun org-glance-headline-metadata:done? (metadata)
  "Non-nil if METADATA's state is a done keyword (per `org-done-keywords')."
  (cl-check-type metadata org-glance-headline-metadata)
  (not (null (member (org-glance-headline-metadata:state metadata) org-done-keywords))))

(cl-defun org-glance-headline-metadata:active? (metadata)
  "Non-nil if METADATA is not done, per its always-present `state'."
  (cl-check-type metadata org-glance-headline-metadata)
  (not (org-glance-headline-metadata:done? metadata)))

(cl-defun org-glance--done-keywords ()
  "Return `org-done-keywords', or derive it when unset outside an Org buffer.
The fallback reads the global `org-todo-keywords' in a scratch Org buffer.
Callers bind `org-done-keywords' to this around `done?'/`active?' checks; a
view's `:done-keywords' filter clause overrides it."
  (or org-done-keywords
      (with-temp-buffer
        (delay-mode-hooks (org-mode))
        org-done-keywords)))

(cl-defun org-glance-graph--path (graph key thunk)
  "Return GRAPH's path for KEY, computed once by THUNK and memoized.
Store paths depend only on the read-only `directory' slot."
  (or (plist-get (org-glance-graph:-paths graph) key)
      (let ((v (funcall thunk)))
        (setf (org-glance-graph:-paths graph)
              (plist-put (org-glance-graph:-paths graph) key v))
        v)))

(defvar org-glance-graph-required-open-functions nil
  "Run required GRAPH initialization before a new graph becomes usable.")

(defvar org-glance-graph-after-open-functions nil
  "Abnormal hook run with GRAPH once it is freshly constructed and WAL-healed.
Runs at the end of `org-glance-graph', after caching the instance; side indexes
heal their own git conflicts here.  Errors are demoted (invariant 9).")

(defun org-glance-graph--check-storage (graph)
  "Refuse unsupported canonical formats once per GRAPH write operation."
  (unless (and org-glance-graph--checked-storage
               (gethash graph org-glance-graph--checked-storage))
    (org-glance-storage:check (org-glance-graph:meta-path graph))
    (org-glance-graph--sealed-segments graph)
    (when org-glance-graph--checked-storage
      (puthash graph t org-glance-graph--checked-storage))))

(defvar org-glance-graph-after-passive-open-functions nil
  "Run after opening a session-displaced graph without store bootstrap.")

(defun org-glance-graph--initialize (graph)
  "Bootstrap GRAPH's writable store and run its usual open hooks."
  (let ((directory (org-glance-graph:directory graph))
        (deferred (org-glance-graph:-deferred graph))
        initialised)
    (setf (org-glance-graph:-deferred graph) nil)
    (unwind-protect
        (progn
          (f-mkdir-full-path directory)
          (require 'org-glance-config)
          (org-glance-config:current graph)
          (f-mkdir-full-path (org-glance-graph:data-path graph))
          (f-mkdir-full-path (org-glance-graph:meta-path graph))
          (f-touch (org-glance-graph:headline-meta-path graph))
          (org-glance-graph--ensure-gitattributes graph)
          (org-glance-graph--ensure-gitignore graph)
          (org-glance-graph--resolve-jsonl-conflicts graph)
          (org-glance-graph--migrate-maybe graph)
          (org-glance-graph--reconcile-manifest graph)
          (org-glance-graph--heal graph)
          (org-glance-storage:migrate (org-glance-graph:meta-path graph))
          (puthash directory graph org-glance-graph:list)
          (run-hook-with-args 'org-glance-graph-required-open-functions graph)
          (setq initialised t))
      (unless initialised
        (if deferred (setf (org-glance-graph:-deferred graph) t)
          (remhash directory org-glance-graph:list))))
    (org-glance--with-demoted-errors "org-glance: after-open hook: %S"
      (run-hook-with-args 'org-glance-graph-after-open-functions graph))))

(cl-defun org-glance-graph (&optional (directory org-glance-directory))
  (cl-check-type directory string)
  (let* ((directory (-> directory (file-truename) (f-full)))
         (known (gethash directory org-glance-graph:list))
         (graph (or known (make-org-glance-graph :directory directory))))
    (org-glance-graph--check-storage graph)
    (org-glance-session:with-registration
     directory
     (lambda ()
       (if (org-glance-session:current-p directory)
           (when (or (not known) (org-glance-graph:-deferred graph))
             (org-glance-graph--initialize graph))
         (unless known
           (setf (org-glance-graph:-deferred graph) t)
           (puthash directory graph org-glance-graph:list)
           (run-hook-with-args 'org-glance-graph-after-passive-open-functions graph)))
       graph))))

(defun org-glance-graph--require-current (graph)
  "Require ownership of GRAPH and finish deferred store bootstrap."
  (org-glance-session:require-current (org-glance-graph:directory graph))
  (when (org-glance-graph:-deferred graph)
    (org-glance-graph--initialize graph)))

(defun org-glance-graph--check-write-storage (graph)
  "Require ownership of GRAPH and validate its writable storage formats."
  (org-glance-graph--require-current graph)
  (org-glance-graph--check-storage graph))

(cl-defun org-glance-graph:insert (graph meta)
  (declare (indent 1))
  (cl-check-type meta list)
  (cl-check-type (car meta) (or list org-glance-headline-metadata))
  (org-glance-graph--with-source-context
    (let ((org-glance-graph--family-components
           (or org-glance-graph--family-components
               (and (cdr meta) (make-hash-table :test #'equal)))))
      (org-glance-graph--append graph meta))))

;;; Segmented (LSM-lite) metadata store

(cl-defun org-glance-graph--open-segment-path (graph)
  "Return GRAPH's open append segment, which is `headline-meta-path'."
  (org-glance-graph:headline-meta-path graph))

(cl-defun org-glance-graph--manifest-path (graph)
  (org-glance-graph--path
   graph :manifest
   (lambda () (-> (f-join (org-glance-graph:meta-path graph) "MANIFEST") (file-truename)))))

(defconst org-glance-graph--segment-stem "seg-"
  "Prefix of a sealed segment's basename.
`--segment-path', `--segment-name-re' and `--ensure-gitattributes' use it.")

(cl-defun org-glance-graph--segment-path (graph gen)
  (-> (f-join (org-glance-graph:meta-path graph)
              (format "%s%010d.jsonl" org-glance-graph--segment-stem gen))
      (file-truename)))

(defconst org-glance-graph--segment-name-re
  (concat "\\`" (regexp-quote org-glance-graph--segment-stem)
          "\\([0-9]+\\)\\.jsonl\\'")
  "Matches a sealed segment basename; group 1 is its generation number.")

(cl-defun org-glance-graph--segment-generation (name)
  "Return the generation of sealed segment basename NAME, or nil."
  (when (string-match org-glance-graph--segment-name-re name)
    (string-to-number (match-string 1 name))))

(cl-defun org-glance-graph--sealed-segments (graph)
  "Return GRAPH's live sealed segment basenames, oldest first, per the MANIFEST.
An absent or unparseable MANIFEST reads as none."
  (let ((path (org-glance-graph--manifest-path graph)))
    (when (f-exists? path)
      (condition-case err
          (let ((record (org-glance-storage--read-record path)))
            (when (plist-member record :version)
              (org-glance-storage:require-version 'manifest (plist-get record :version)))
            (append (plist-get record :segments) nil))
        (org-glance-storage-unsupported
         (signal (car err) (cdr err)))
        (error nil)))))

(cl-defun org-glance-graph--write-manifest (graph segments)
  "Atomically write SEGMENTS, basenames oldest first, as GRAPH's MANIFEST.
This swap commits the live sealed-segment set (invariant 2)."
  (org-glance-graph--check-write-storage graph)
  (org-glance--atomic-write
   (org-glance-graph--manifest-path graph)
   (concat (json-serialize (list :version 2 :segments (apply #'vector segments))) "\n")))

(cl-defun org-glance-graph--live-segments (graph &optional newest-first)
  "Return GRAPH's existing live segment paths, oldest first and open last.
NEWEST-FIRST reverses the order.  Orphans outside the MANIFEST are omitted."
  (let* ((meta (org-glance-graph:meta-path graph))
         (sealed (cl-loop for name in (org-glance-graph--sealed-segments graph)
                          for p = (file-truename (f-join meta name))
                          when (f-exists? p) collect p))
         (open (org-glance-graph--open-segment-path graph))
         (all (append sealed (when (f-exists? open) (list open)))))
    (if newest-first (reverse all) all)))

(cl-defun org-glance-graph--segment-names (graph)
  "Return GRAPH's sealed segment basenames on disk, listed or not."
  (directory-files (org-glance-graph:meta-path graph) nil
                   org-glance-graph--segment-name-re))

(cl-defun org-glance-graph--next-generation (graph)
  "Return 1 + the highest sealed generation among GRAPH's segment filenames."
  (1+ (or (cl-loop for f in (org-glance-graph--segment-names graph)
                   maximize (org-glance-graph--segment-generation f))
          0)))

(cl-defun org-glance-graph--scan-file (graph path fn &key end digest)
  "Call FN on each non-empty UTF-8 JSON record in GRAPH's segment PATH, top-down.
Stop at byte END and verify the raw DIGEST when supplied."
  (when (f-exists? path)
    (let ((tolerate-torn (string= path (org-glance-graph--open-segment-path graph))))
      (with-temp-buffer
        (if digest
            (insert (with-temp-buffer
                      (set-buffer-multibyte nil)
                      (insert-file-contents-literally path nil nil end)
                      (unless (equal digest (secure-hash 'sha256 (current-buffer)))
                        (error "Org-glance: checkpoint WAL changed: %s" path))
                      (decode-coding-string (buffer-string) 'utf-8)))
          (let ((coding-system-for-read 'utf-8))
            (insert-file-contents path nil nil end)))
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
            (unless (string-empty-p line)
              (condition-case err
                  (funcall fn (json-parse-string line :object-type 'plist))
                (json-error
                 (unless (and tolerate-torn (= (line-end-position) (point-max)))
                   (signal (car err) (cdr err)))))))
          (forward-line 1))))))

(cl-defun org-glance-graph--scan-forward (graph fn)
  "Call FN on every record in GRAPH's live segments, oldest first, open last."
  (dolist (seg (org-glance-graph--live-segments graph))
    (org-glance-graph--scan-file graph seg fn)))

(cl-defun org-glance-graph--read-state (graph &optional (scan #'org-glance-graph--scan-forward))
  "Decode GRAPH's WAL through SCAN into records, count and maximum sequence."
  (let ((latest (make-hash-table :test 'equal))
        (order nil)
        (total 0)
        (max-seq 0))
    (funcall scan
     graph (lambda (record)
             (cl-incf total)
             (when-let* ((seq (plist-get record :seq)))
               (setq max-seq (max max-seq seq)))
             (let ((id (plist-get record :id)))
               (unless (gethash id latest) (push id order))
               (puthash id record latest))))
    (list :records (cl-loop for id in (nreverse order)
                            collect (gethash id latest))
          :total total
          :max-seq max-seq)))

(cl-defun org-glance-graph--latest-records (graph)
  "Return (RECORDS . TOTAL): the latest record per id, first-sighting order.
RECORDS includes tombstones (invariant 1); TOTAL counts every raw record in
GRAPH's live segments."
  (let ((state (org-glance-graph--read-state graph)))
    (cons (plist-get state :records) (plist-get state :total))))

;;; In-memory read cache

(cl-defun org-glance-graph--store-snapshot (graph)
  "Return GRAPH's store state as (OPEN-MTIME OPEN-SIZE SEALED-SEGMENTS).
Two snapshots compare with `equal'.  The open segment's mtime and size catch an
append or a reset; the sealed segment NAMES, read fresh from the MANIFEST, catch
a seal or a compaction on any clock (invariant 7)."
  (let ((oa (file-attributes (org-glance-graph--open-segment-path graph))))
    (list (and oa (file-attribute-modification-time oa))
          (and oa (file-attribute-size oa))
          (org-glance-graph--sealed-segments graph))))

(cl-defun org-glance-graph--invalidate-cache (graph)
  "Drop GRAPH's read cache; in-process mutations call this (invariant 7)."
  (setf (org-glance-graph:-meta-cache graph) nil))

(cl-defun org-glance-graph--cache-records (graph records)
  "Install GRAPH's read cache from latest WAL RECORDS."
  (let ((by-id (make-hash-table :test 'equal))
        (live-by-id (make-hash-table :test 'equal))
        live)
    (dolist (record records)
      (let ((id (plist-get record :id)))
        (puthash id record by-id)
        (unless (plist-get record :tombstone)
          (let ((metadata (org-glance-headline-metadata:deserialize record)))
            (puthash id metadata live-by-id)
            (push metadata live)))))
    (setf (org-glance-graph:-meta-cache graph)
          (list :snapshot (org-glance-graph--store-snapshot graph)
                :by-id by-id :live-by-id live-by-id :live live))))

(cl-defun org-glance-graph--patch-cache (graph records)
  "Fold just-appended RECORDS into GRAPH's read cache, then re-stamp its snapshot.
RECORDS are the plists `--append' wrote, in write order; a cold cache stays
cold.  An unknown id is pushed onto LIVE, which is newest-first; a live id is
replaced in place; a tombstone leaves LIVE and stays in BY-ID (invariant 30).
A re-added tombstoned id, its first-sighting slot gone, or any other doubt
invalidates the cache instead."
  (when-let* ((cache (org-glance-graph:-meta-cache graph))
              (live-by-id (plist-get cache :live-by-id)))
    (let ((by-id (plist-get cache :by-id))
          (live (plist-get cache :live))
          (bail nil))
      (cl-loop for record in records
               for id = (plist-get record :id)
               for prev = (gethash id by-id)
               until bail
               do (cond
                   ((and prev (plist-get prev :tombstone)
                         (not (plist-get record :tombstone)))
                    (setq bail t))
                   (t
                    (puthash id record by-id)
                    (if (plist-get record :tombstone)
                        (progn
                          (remhash id live-by-id)
                          (setq live (cl-remove-if
                                      (lambda (m) (equal id (org-glance-headline-metadata:id m)))
                                      live)))
                      (let ((metadata (org-glance-headline-metadata:deserialize record)))
                        (puthash id metadata live-by-id)
                        (if (null prev)
                            (push metadata live)
                          (let ((cell (cl-member id live :key #'org-glance-headline-metadata:id
                                                 :test #'equal)))
                            (if cell (setcar cell metadata) (setq bail t)))))))))
      (if bail
          (org-glance-graph--invalidate-cache graph)
        (setf (org-glance-graph:-meta-cache graph)
              (list :snapshot (org-glance-graph--store-snapshot graph)
                    :by-id by-id :live-by-id live-by-id :live live))))))

(cl-defun org-glance-graph--ensure-cache (graph)
  "Return GRAPH's read cache, rebuilding it iff the store snapshot changed.
BY-ID includes tombstones.  LIVE-BY-ID and the newest-first LIVE list share
read-only metadata.  The isolated worker reconciles external events."
  (let ((snap (org-glance-graph--store-snapshot graph))
        (cache (org-glance-graph:-meta-cache graph)))
    (unless (and (plist-get cache :live-by-id) (equal (plist-get cache :snapshot) snap))
      (org-glance-graph--cache-records
       graph (car (org-glance-graph--latest-records graph)))
      (setq cache (org-glance-graph:-meta-cache graph)))
    cache))

(cl-defun org-glance-graph--ensure-newline-terminated (path)
  "Terminate PATH's final JSON record or discard its torn tail."
  (let ((size (org-glance--file-size path)))
    (when (and (> size 0) (not (equal (f-read-bytes path (1- size) size) "\n")))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally path)
        (goto-char (point-max))
        (let ((tail (line-beginning-position)))
          (condition-case nil
              (progn
                (ignore (json-parse-string
                         (decode-coding-string
                          (buffer-substring-no-properties tail (point-max)) 'utf-8)
                         :object-type 'plist))
                (f-append-text "\n" 'utf-8 path))
            (json-error
             (org-glance--atomic-write
              path (buffer-substring-no-properties (point-min) tail) t 'no-conversion))))))))

(defvar org-glance-graph-before-append-functions nil
  "Abnormal hook run with GRAPH and SPECS just before SPECS append to the WAL.
SPECS are metadata structs and tombstone plists; the read cache still shows the
pre-append state.  Errors are demoted (invariant 9).")

(defvar org-glance-graph-after-append-functions nil
  "Abnormal hook run with GRAPH and SPECS after SPECS reach the WAL.
Side indexes update here when they need the graph's new read-cache state.")

(defvar org-glance-graph-after-family-append-functions nil
  "Abnormal hook required to commit GRAPH's family projection after SPECS.
Errors reach the writer after the immutable event and WAL record remain
durable for retry.  Auxiliary indexes use the error-demoted after-append hook.")

(defvar org-glance-graph-after-commit-functions nil
  "Abnormal hook run with GRAPH and CHANGED after an observable commit.
CHANGED is a list of logical ids, or `:structural' when no bounded id list
describes the change.  Errors are demoted so consumers cannot break writes.")

(defvar org-glance-graph--listeners nil
  "Registered entries of (GRAPH CALLBACK WRAPPER).")

(cl-defun org-glance-graph:add-listener (graph callback)
  "Call CALLBACK with GRAPH and CHANGED after GRAPH commits.
Registering the same CALLBACK for GRAPH more than once has no effect."
  (cl-check-type graph org-glance-graph)
  (cl-check-type callback function)
  (unless (cl-find-if (lambda (entry)
                        (and (eq graph (nth 0 entry))
                             (eq callback (nth 1 entry))))
                      org-glance-graph--listeners)
    (let ((wrapper (lambda (changed-graph changed)
                     (when (eq graph changed-graph)
                       (funcall callback changed-graph changed)))))
      (push (list graph callback wrapper) org-glance-graph--listeners)
      (add-hook 'org-glance-graph-after-commit-functions wrapper)))
  callback)

(cl-defun org-glance-graph:remove-listener (graph callback)
  "Stop CALLBACK receiving commit notifications for GRAPH."
  (cl-check-type graph org-glance-graph)
  (let ((matches (cl-remove-if-not
                  (lambda (entry)
                    (and (eq graph (nth 0 entry))
                         (eq callback (nth 1 entry))))
                  org-glance-graph--listeners)))
    (dolist (entry matches)
      (remove-hook 'org-glance-graph-after-commit-functions (nth 2 entry)))
    (setq org-glance-graph--listeners
          (cl-set-difference org-glance-graph--listeners matches :test #'eq)))
  callback)

(cl-defun org-glance-graph--notify-commit (graph changed)
  "Notify error-isolated consumers that GRAPH committed CHANGED."
  (run-hook-wrapped
   'org-glance-graph-after-commit-functions
   (lambda (listener)
     (org-glance--with-demoted-errors "org-glance: after-commit listener: %S"
       (funcall listener graph changed))
     nil)))

(cl-defstruct (org-glance-publication
               (:conc-name org-glance-publication:))
  graph id version contents metadata revision source-version source-digest
  (phase 'prepared) frontier (require-candidate t))

(defvar org-glance-graph--edit-publication nil
  "Receipt supplying the exact source during an edit's compatibility projection.")

(defvar org-glance-graph--publication-hook nil
  "Function called after local projection commit and before live publication.")

(cl-defun org-glance-graph--publication-point (phase)
  (when org-glance-graph--publication-hook
    (funcall org-glance-graph--publication-hook phase)))

(cl-defun org-glance-graph--append (graph specs)
  "Append SPECS to GRAPH's open segment, then maybe seal and compact.
SPECS are metadata structs or bare plists; each gets a fresh monotonic `seq'."
  (org-glance-graph--check-write-storage graph)
  (org-glance--with-demoted-errors "org-glance: before-append hook: %S"
    (run-hook-with-args 'org-glance-graph-before-append-functions graph specs))
  (let ((open (org-glance-graph--open-segment-path graph))
        (written nil))
    (org-glance-graph--ensure-newline-terminated open)
    (cl-loop for spec in specs
             for record = (plist-put (copy-sequence (org-glance-headline-metadata:serialize* spec))
                                     :seq (cl-incf (org-glance-graph:seq graph)))
             collect record into records
             collect (json-serialize record) into jsons
             finally (progn (f-append-text (concat (s-join "\n" jsons) "\n") 'utf-8 open)
                            (when org-glance-graph--edit-publication
                              (setf (org-glance-publication:phase
                                     org-glance-graph--edit-publication)
                                    'wal-appended))
                            (setq written records)))
    ;; Seal/compact first: compaction REWRITES records; no patch expresses that.
    (org-glance-graph--maybe-seal graph)
    (org-glance-graph--maybe-compact graph)
    (org-glance-graph--patch-cache graph written)
    (run-hook-with-args
     'org-glance-graph-after-family-append-functions graph specs)
    (org-glance-graph--publication-point 'after-sqlite-commit)
    (org-glance-graph--publication-point 'before-live-frame-publication)
    (org-glance--with-demoted-errors "org-glance: after-append hook: %S"
      (run-hook-with-args 'org-glance-graph-after-append-functions graph specs))
    (org-glance-graph--notify-commit
     graph
     (delete-dups
      (mapcar (lambda (spec)
                (if (org-glance-headline-metadata? spec)
                    (org-glance-headline-metadata:id spec)
                  (plist-get spec :id)))
              specs)))))

(cl-defun org-glance-graph--maybe-seal (graph)
  (let ((open (org-glance-graph--open-segment-path graph)))
    (when (> (org-glance--file-size open) org-glance-graph-segment-max-bytes)
      (org-glance-graph--seal graph))))

(cl-defun org-glance-graph--seal (graph)
  "Seal GRAPH's full open segment into an immutable seg-<gen>.
The MANIFEST swap commits; a crash before it leaves an unlisted seg-<gen> that
`--heal' adopts.  Leaves the read cache to its caller, `--append'."
  (let* ((open (org-glance-graph--open-segment-path graph))
         (sealed (org-glance-graph--segment-path graph (org-glance-graph--next-generation graph))))
    (rename-file open sealed)           ; atomic: a complete file becomes immutable
    (f-touch open)                      ; fresh empty open segment (bumps the signal mtime)
    (org-glance-graph--write-manifest
     graph (append (org-glance-graph--sealed-segments graph)
                   (list (file-name-nondirectory sealed))))))

(cl-defun org-glance-graph--maybe-compact (graph)
  (when (>= (length (org-glance-graph--sealed-segments graph))
            org-glance-graph-compact-segment-count)
    (org-glance-graph:compact graph)))

(cl-defun org-glance-graph:store-path (graph)
  "Return GRAPH's hidden store root, dot-prefixed to keep `org-agenda' out."
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--path
   graph :store
   (lambda () (-> (f-join (org-glance-graph:directory graph) ".org-glance") (file-truename)))))

(cl-defun org-glance-graph:data-path (graph)
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--path
   graph :data
   (lambda () (-> (f-join (org-glance-graph:store-path graph) "data") (file-truename)))))

(cl-defun org-glance-graph:local-data-path (graph)
  "Return GRAPH's machine-local immutable-family data root."
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--path
   graph :local-data
   (lambda ()
     (-> (f-join (org-glance-graph:store-path graph) "local" "data")
         (file-truename)))))

(cl-defun org-glance-graph:data-paths (graph)
  "Return GRAPH's portable and machine-local family data roots."
  (list (org-glance-graph:data-path graph)
        (org-glance-graph:local-data-path graph)))

(cl-defun org-glance-graph:meta-path (graph)
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--path
   graph :meta
   (lambda () (-> (f-join (org-glance-graph:store-path graph) "meta") (file-truename)))))

(cl-defun org-glance-graph:config-file (graph name)
  "Return the path of GRAPH's synced config sidecar NAME, which may not exist.
User-authored state lives under `config/', derived caches under `cache/'."
  (cl-check-type graph org-glance-graph)
  (f-join (org-glance-graph:store-path graph) "config" name))

(cl-defun org-glance-graph:cache-path (graph)
  "Return GRAPH's `cache/' directory, deletable whole (invariant 5)."
  (cl-check-type graph org-glance-graph)
  (f-join (org-glance-graph:store-path graph) "cache"))

(cl-defun org-glance-graph:cache-read (graph name)
  "Read GRAPH's derived-cache sidecar NAME, or nil when absent.
Public sidecar API with `org-glance-graph:cache-write' (invariant 23)."
  (let ((path (org-glance-graph:cache-file graph name)))
    (when (f-exists? path) (org-glance--read-eld path))))

(cl-defun org-glance-graph:cache-write (graph name value)
  "Persist VALUE as GRAPH's derived-cache sidecar NAME; return VALUE."
  (org-glance-graph--require-current graph)
  (org-glance--write-eld (org-glance-graph:cache-file graph name) value)
  value)

(cl-defun org-glance-graph:cache-file (graph name)
  "Return the path of GRAPH's derived-cache sidecar NAME under `cache/'.
The directory is per-machine and git-ignored (`--ensure-gitignore')."
  (cl-check-type graph org-glance-graph)
  (f-join (org-glance-graph:cache-path graph) name))

(cl-defun org-glance-graph:headline-meta-path (graph)
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--path
   graph :headline-meta
   (lambda () (-> (f-join (org-glance-graph:meta-path graph) "headlines.jsonl") (file-truename)))))

(defsubst org-glance-graph--family-path (data id)
  "Return the path for validated ID below DATA."
  (if (> (length id) 2)
      (f-join data (substring id 0 2) (substring id 2))
    (f-join data id)))

(defun org-glance-graph--child-directories (directory)
  "Return DIRECTORY's immediate real child directories."
  (when (file-directory-p directory)
    (cl-remove-if-not
     (lambda (path) (and (file-directory-p path) (not (file-symlink-p path))))
     (directory-files directory t directory-files-no-dot-files-regexp))))

(cl-defun org-glance-graph--map-family-directories
    (visit root &key (children #'org-glance-graph--child-directories))
  "Call VISIT with each candidate family ID and directory below ROOT.
Use CHILDREN to enumerate immediate directories during the traversal."
  (dolist (path (funcall children root))
    (let ((prefix (file-name-nondirectory path)))
      (when (<= (length prefix) 2) (funcall visit prefix path))
      (when (= (length prefix) 2)
        (dolist (leaf (funcall children path))
          (funcall visit (concat prefix (file-name-nondirectory leaf)) leaf))))))

(defun org-glance-graph--family-key (name)
  "Fold ASCII letters in NAME and retain all other characters literally."
  (let ((case-fold-search nil))
    (if (string-match-p "[A-Z]" name)
        (let ((key (copy-sequence name)))
          (dotimes (index (length key))
            (let ((letter (aref key index)))
              (when (<= ?A letter ?Z)
                (aset key index (+ letter (- ?a ?A))))))
          key)
      name)))

(defun org-glance-graph--validate-family-id (id)
  "Signal an error if ID cannot safely address a family path."
  (cl-check-type id string)
  (when (or (string-empty-p id) (string-match-p "[/\0]\\|\\.\\." id)
            (equal id ".") (eq (aref id 0) ?~)
            (and (> (length id) 2)
                 (or (eq (aref id 2) ?~)
                     (and (= (length id) 3) (eq (aref id 2) ?.)))))
    (error "Unsafe ORG_GLANCE_ID for content-addressable path: %S" id)))

(cl-defun org-glance-graph:headline-data-path (graph id)
  "Return ID's physical directory in GRAPH, or nil for another owner's path."
  (when-let* ((path (org-glance-graph--headline-data-path graph id)))
    (file-truename path)))

(defun org-glance-graph--headline-data-path (graph id &optional write local read-split)
  "Return GRAPH's physical directory for ID.
WRITE refuses conflicting ownership.  LOCAL directs new writes to local storage."
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--validate-family-id id)
  (let* ((roots (org-glance-graph:data-paths graph))
         (census (and (not write)
                      (org-glance-graph--paths-for-graph graph org-glance-graph--family-census)))
         (known (and census (gethash id census)))
         (reindex (org-glance-graph--paths-for-graph graph org-glance-graph--reindex-locations))
         (org-glance-graph--reindex-location-proof
          (and reindex org-glance-graph--reindex-location-proof))
         (locations (unless known
                      (mapcar (lambda (root)
                                (org-glance-graph--authority-family root id read-split))
                              roots)))
         (owned (cl-remove-if-not (lambda (entry) (equal (car entry) id)) locations)))
    (when (and read-split (org-glance-graph--split-location-p (cdar owned))
               (cl-some (lambda (entry) (and entry (not (car entry)))) locations))
      (user-error "Unresolved storage location for split headline %s" id))
    (pcase owned
      ('()
       (or (when known
             (when (and (org-glance-graph--split-location-p known) (not read-split))
               (org-glance-graph--split-read-only id))
             known)
           (let ((authored (org-glance-graph--family-path
                            (if local (cadr roots) (car roots)) id)))
             (if (or (nth (if local 1 0) locations)
                     (and (file-directory-p authored)
                          (not (org-glance-graph--exact-family-components-p authored id))))
                 (when write (user-error "Headline %s conflicts with an existing spelling" id))
               authored))))
      (`((,_ . ,path))
       (when reindex (puthash id path reindex))
       path)
      (_ (org-glance-graph--duplicate-family-error
          id (cl-mapcan (lambda (entry) (org-glance-graph--location-directories (cdr entry)))
                        owned))))))

(defun org-glance-graph--split-read-only (id)
  "Refuse a single writable directory for split headline ID."
  (user-error "Headline %s spans multiple storage locations and is read-only" id))

(defun org-glance-graph--headline-location (graph id)
  "Return ID's physical location in GRAPH, including a split read location."
  (let ((location (org-glance-graph--headline-data-path graph id nil nil t)))
    (if (stringp location) (file-truename location) location)))

(defun org-glance-graph--location-directories (location)
  "Return a fresh list of physical directories in LOCATION."
  (if (org-glance-graph--split-location-p location)
      (copy-sequence (org-glance-graph--split-location-directories location))
    (list location)))

(defun org-glance-graph--observe-split (location id)
  "Observe ID at the physical directories in split LOCATION."
  (let ((root (org-glance-graph--split-location-root location))
        (directories (org-glance-graph--split-location-directories location)))
    (condition-case err
        (org-glance-version:observe-split root directories id)
      ((user-error file-error)
       (org-glance-graph--ambiguous-family-locations id root directories
                                                    (error-message-string err))))))

(cl-defun org-glance-graph--event-directory (graph id event &key split-indexes)
  "Return the real directory for ID's EVENT in GRAPH.
SPLIT-INDEXES shares verified locations within one graph-bound operation."
  (if-let* ((index (and split-indexes (gethash id split-indexes))))
      (gethash event index)
    (let ((location (org-glance-graph--headline-location graph id)))
      (if (org-glance-graph--split-location-p location)
          (let ((locations (org-glance-version-observation:locations
                            (org-glance-graph--observe-split location id))))
            (when split-indexes
              (let ((index (make-hash-table :test #'equal)))
                (dolist (entry locations) (puthash (car entry) (cdr entry) index))
                (puthash id index split-indexes)))
            (cdr (assoc event locations)))
        (org-glance-version:path location event)))))

(defun org-glance-graph--record-reindex-location (path)
  "Retain PATH's first observed directory stamp during a reindex batch."
  (when (and org-glance-graph--reindex-location-proof
             (eq :unseen (gethash path org-glance-graph--reindex-location-proof :unseen)))
    (puthash path (or (org-glance-storage--record-stamp path) (file-symlink-p path))
             org-glance-graph--reindex-location-proof)))

(defun org-glance-graph--directory-entry-names (directory)
  "Return DIRECTORY's current names indexed by ASCII comparison key."
  (let* ((path (directory-file-name directory))
         (stamp (org-glance-storage--record-stamp path))
         (held (and stamp (gethash path org-glance-graph--family-components))))
    (if (and held (equal stamp (car held))) (cdr held)
      (let ((entries (make-hash-table :test #'equal)))
        (dolist (name (directory-files directory nil directory-files-no-dot-files-regexp t))
          (push name (gethash (org-glance-graph--family-key name) entries)))
        (unless (equal stamp (org-glance-storage--record-stamp path))
          (user-error "Headline parent changed during spelling check: %s" directory))
        (when stamp
          (puthash path (cons stamp entries) org-glance-graph--family-components))
        entries))))

(defun org-glance-graph--matching-family-names (directory key)
  "List only names matching KEY's ASCII case variants in DIRECTORY."
  (let ((case-fold-search nil))
    (directory-files
     directory nil
     (concat "\\`"
             (mapconcat (lambda (letter)
                          (if (<= ?a letter ?z)
                              (string ?\[ letter (- letter (- ?a ?A)) ?\])
                            (regexp-quote (string letter))))
                        key "")
             "\\'") t)))

(defun org-glance-graph--matching-family-components (directory name)
  "Return physical entry paths in DIRECTORY matching NAME's ASCII spelling."
  (org-glance-graph--record-reindex-location directory)
  (when (file-directory-p directory)
    (let* ((key (org-glance-graph--family-key name))
           (held (and org-glance-graph--protect-family-spelling
                      (gethash (directory-file-name directory)
                               org-glance-graph--family-components)))
           (before (and held (gethash key (cdr held))))
           (present (and (or (not org-glance-graph--family-components)
                             org-glance-graph--protect-family-spelling)
                         (file-attributes (f-join directory name))))
           (current
            (cond
             ((and org-glance-graph--family-components
                   (or (not org-glance-graph--protect-family-spelling) present))
              (gethash key (org-glance-graph--directory-entry-names directory)))
             ((or present (not (file-name-case-insensitive-p directory)))
              (org-glance-graph--matching-family-names directory key)))))
      (when (and before current (not (equal before current)))
        (user-error "Headline spelling changed during publication below %s" directory))
      (mapcar (apply-partially #'f-join directory) current))))

(defun org-glance-graph--family-source-title (payload &optional key)
  "Return the first heading title in PAYLOAD.
With KEY, require any declared legacy ID to match its comparison name."
  (org-glance-headline:with-contents (org-glance-version--payload-text payload)
    (when (org-glance-headline--locate-root-heading)
      (let ((id (and key (org-entry-get nil "ORG_GLANCE_ID")))
            (title (org-trim (org-get-heading t t t t))))
        (when (and (not (string-empty-p title))
                   (or (not id) (equal key (org-glance-graph--family-key id))))
          (org-glance--title-clean title))))))

(defun org-glance-graph--family-diagnostic-envelope (directory key)
  "Return DIRECTORY's matching event envelope for KEY, if readable."
  (ignore-errors
    (let ((meta (f-join directory "meta.json")))
      (when-let* (((not (file-symlink-p directory)))
                  ((not (file-symlink-p meta)))
                  ((file-regular-p meta))
                  (version (org-glance-version--stored-envelope directory))
                  ((equal key (org-glance-graph--family-key
                               (org-glance-version:headline version)))))
        version))))

(defun org-glance-graph--family-diagnostic-snapshot-title (version)
  "Return VERSION's heading title from its verified local Snapshot bytes."
  (ignore-errors
    (when-let* (((eq 'snapshot (org-glance-version:kind version)))
                (path (org-glance-version--snapshot-source
                       (org-glance-version:directory version)))
                ((not (org-glance-version:purge-file-p path)))
                ((not (file-symlink-p path)))
                ((file-regular-p path))
                (payload (org-glance-version--read-payload path))
                ((equal (org-glance-version:content-sha256 version)
                        (org-glance-version--payload-digest payload))))
      (org-glance-graph--family-source-title payload))))

(defun org-glance-graph--family-diagnostic-title (directory id)
  "Find a readable title for ID directly in DIRECTORY after a conflict.
Use a verified candidate Snapshot or matching legacy data."
  (ignore-errors
    (when (equal directory (file-truename directory))
      (let ((key (org-glance-graph--family-key id))
            (versions (f-join directory "versions"))
            (legacy (f-join directory "data.org")))
        (or (when (and (not (file-symlink-p versions)) (file-directory-p versions))
              (let* ((org-glance-version--recovering-legacy directory)
                     (history
                      (cl-loop for event in (org-glance-version:inventory directory)
                               for path = (expand-file-name (concat "./" event) versions)
                               for envelope = (org-glance-graph--family-diagnostic-envelope path key)
                               when envelope collect envelope)))
                (cl-some #'org-glance-graph--family-diagnostic-snapshot-title
                         (org-glance-version:candidates history))))
            (when (and (not (file-symlink-p legacy)) (file-regular-p legacy))
              (org-glance-graph--family-source-title
               (org-glance-version--read-payload legacy) key)))))))

(defun org-glance-graph--family-diagnostic-label (id paths)
  "Return ID followed by distinct readable titles from PATHS."
  (let ((print-escape-control-characters t))
    (if-let* ((titles (delete-dups
                       (delq nil
                             (mapcar (lambda (path)
                                       (org-glance-graph--family-diagnostic-title path id))
                                     paths)))))
        (format "%s (%s)" id (mapconcat #'prin1-to-string titles ", "))
      id)))

(defun org-glance-graph--ambiguous-family-locations (id root paths &optional reason)
  "Report competing PATHS for ID below ROOT."
  (let ((paths (sort (copy-sequence paths) #'string<)))
    (user-error "Ambiguous locations for headline %s below %s: %s%s"
                (org-glance-graph--family-diagnostic-label id paths) root
                (mapconcat (lambda (path) (file-relative-name path root)) paths ", ")
                (if reason (concat ". " reason) ""))))

(defun org-glance-graph--duplicate-family-error (id paths)
  "Report ID's duplicate portable and local storage PATHS."
  (user-error "Headline %s exists in portable and local storage: %s"
              (org-glance-graph--family-diagnostic-label id paths)
              (string-join paths ", ")))

(defun org-glance-graph--family-owner (path spelling inventory &optional claims)
  "Return PATH's exact owner among INVENTORY entries matching SPELLING.
Use the physical spelling for legacy data until publication proves its owner.
CLAIMS are pending legacy migration directories under PATH."
  (let ((key (org-glance-graph--family-key spelling))
        (legacy (f-join path "data.org"))
        (total (and org-glance-version--observation-progress (length inventory)))
        (completed 0)
        owners)
    (when (file-regular-p legacy) (push path claims))
    (dolist (event inventory)
      (when-let* ((envelope (org-glance-version--stored-envelope
                            (org-glance-version:path path event)))
                  (id (org-glance-version:headline envelope))
                  ((equal key (org-glance-graph--family-key id))))
        (cl-pushnew id owners :test #'equal))
      (when total
        (funcall org-glance-version--observation-progress
                 "reading envelopes for" spelling (cl-incf completed) total event)))
    (when (and claims (not (member spelling owners)))
      (unless (and (car owners) (null (cdr owners))
                   (cl-every
                    (lambda (claim)
                      (and (not (file-symlink-p claim))
                           (org-glance-graph--published-legacy-root-p
                            path (f-join claim "data.org") (car owners) inventory)))
                    claims))
        (push spelling owners)))
    (when (cdr owners)
      (user-error "Ambiguous owners for headline path %s" path))
    (car owners)))

(defun org-glance-graph--published-legacy-root-p (path legacy id inventory)
  "Confirm PATH already has ID's immutable root for the exact LEGACY bytes."
  (when-let* (((not (file-symlink-p legacy)))
              (payload (org-glance-version--read-payload legacy))
              (digest (org-glance-version--payload-digest payload))
              (event (org-glance-version:legacy-id id digest))
              ((member event inventory))
              (directory (org-glance-version:path path event))
              (data (org-glance-version--snapshot-source directory))
              ((not (or (org-glance-version:purge-file-p data)
                        (file-symlink-p directory)
                        (file-symlink-p (f-join directory "meta.json"))
                        (file-symlink-p data))))
              (envelope (org-glance-version--stored-envelope directory)))
    (and (equal id (org-glance-version:headline envelope))
         (eq 'snapshot (org-glance-version:kind envelope))
         (null (org-glance-version:parents envelope))
         (equal digest (org-glance-version:content-sha256 envelope))
         (equal digest
                (org-glance-version--payload-digest
                 (org-glance-version--read-payload data))))))

(defun org-glance-graph--authority-family (root id &optional read-split)
  "Return the occupied (OWNER . PATH) for ID below ROOT, or nil.
An occupied path without a usable owner returns a nil OWNER.
With READ-SPLIT, return a split location for a common exact owner."
  (let* ((sharded (> (length id) 2))
         (first (if sharded (substring id 0 2) id))
         (paths (org-glance-graph--matching-family-components root first))
         occupied)
    (when sharded
      (setq paths
            (cl-mapcan
             (lambda (shard)
               (if (file-symlink-p shard) (list shard)
                 (org-glance-graph--matching-family-components shard (substring id 2))))
             paths)))
    (dolist (path paths)
      (pcase (car (file-attributes path))
       ((pred stringp) (push (cons nil path) occupied))
       ('t
        (org-glance-graph--record-reindex-location path)
        (org-glance-graph--record-reindex-location (f-join path "versions"))
        (let* ((spelling (if sharded
                             (concat (f-filename (file-name-directory path)) (f-filename path))
                           (f-filename path)))
               claims
               (inventory
                (condition-case nil
                    (funcall org-glance-graph--family-events-function path)
                  (org-glance-version-migration-pending
                   (setq claims (org-glance-version--legacy-claims (f-join path "versions")))
                   (let ((org-glance-version--recovering-legacy path))
                     (org-glance-version:inventory path)))))
               (owner (org-glance-graph--family-owner path spelling inventory claims)))
          (when (or owner inventory claims)
            (push (cons owner path) occupied))))))
    (if (cdr occupied)
        (let ((owner (caar occupied))
              (directories (sort (mapcar #'cdr occupied) #'string<)))
          (if (and read-split owner
                   (cl-every (lambda (entry) (equal owner (car entry))) occupied))
              (cons owner (make-org-glance-graph--split-location
                           :root root :directories directories))
            (org-glance-graph--ambiguous-family-locations id root directories)))
      (car occupied))))

(defun org-glance-graph--ensure-family-component (path)
  "Create PATH or require an existing directory with the exact spelling."
  (condition-case nil
      (make-directory path)
    (file-already-exists
     (unless (and (file-directory-p path) (org-glance-graph--exact-component-p path))
       (user-error "Headline path conflicts with an existing spelling: %s" path)))))

(defun org-glance-graph--exact-component-p (path)
  "Return non-nil when PATH's basename has its exact spelling on disk."
  (let ((name (file-name-nondirectory path))
        (parent (file-name-directory path)))
    (if org-glance-graph--family-components
        (member name (gethash (org-glance-graph--family-key name)
                              (org-glance-graph--directory-entry-names parent)))
      (let ((case-fold-search nil))
        (directory-files parent nil (concat "\\`" (regexp-quote name) "\\'") t 1)))))

(defun org-glance-graph--exact-family-components-p (path id)
  "Match PATH's physical components for ID without a filesystem heuristic."
  (and (org-glance-graph--exact-component-p path)
       (or (<= (length id) 2)
           (org-glance-graph--exact-component-p
            (directory-file-name (file-name-directory path))))))

(defun org-glance-graph--writable-family-directory (graph id)
  "Return GRAPH's directory for ID or refuse conflicting ownership."
  (file-truename (org-glance-graph--headline-data-path graph id t)))

(defun org-glance-graph--ensure-family-directory (path id)
  "Create PATH for validated ID and protect its spelling on insensitive volumes."
  (if (file-name-case-insensitive-p path)
      (let ((parent (directory-file-name (file-name-directory path))))
        (if (> (length id) 2)
            (progn (f-mkdir-full-path (file-name-directory parent))
                   (org-glance-graph--ensure-family-component parent))
          (f-mkdir-full-path parent))
        (org-glance-graph--ensure-family-component path))
    (f-mkdir-full-path path)))

(defun org-glance-graph--version-family-id (data path)
  "Return the logical family ID of event file PATH below DATA, or nil."
  (let ((root (file-name-as-directory (expand-file-name data)))
        (directory (org-glance-version:family-directory path)))
    (when (and directory (string-prefix-p root directory))
      (pcase (split-string (substring directory (length root)) "/" t)
        (`(,id) (when (<= (length id) 2) id))
        (`(,prefix ,suffix) (when (= (length prefix) 2) (concat prefix suffix)))))))

(defconst org-glance-graph--current-variants-format "Headline %s has %d current variants")

(defconst org-glance-graph--localization-required-format
  "Local tags require explicit localization of family %s")

(cl-defun org-glance-graph:content-path (graph id)
  "Return ID's sole current Snapshot path or its legacy creation path in GRAPH.
Signal a `user-error' when ID has concurrent leaves of either kind."
  (when-let* ((location (org-glance-graph--headline-location graph id)))
    (org-glance-graph--current-source
     id location (and (org-glance-graph--split-location-p location)
                      (org-glance-graph--observe-split location id)))))

(defun org-glance-graph--current-source (id location &optional split)
  "Return ID's current source from LOCATION or verified SPLIT observation."
  (let ((leaves (if split
                    (org-glance-version:candidates
                     (org-glance-version-observation:history split)
                     :leaves (org-glance-version-observation:leaves split))
                  (org-glance-version:current location id))))
      (when (cdr leaves)
        (user-error org-glance-graph--current-variants-format id (length leaves)))
      (if (and leaves (eq 'snapshot (org-glance-version:kind (car leaves))))
          (unless (org-glance-version:source-state (car leaves))
            (or (org-glance-version:source-path (car leaves))
                (f-join (org-glance-version:directory (car leaves)) "data.org")))
        (unless split (f-join location "data.org")))))

(cl-defun org-glance-graph--headline-history-depth (graph)
  "Return GRAPH's configured History display depth."
  (gethash "headlineHistoryDepth"
           (org-glance-settings:tree (org-glance-config:current graph))))

(defun org-glance-graph--archive-family (graph dir id &optional observation new)
  "Apply GRAPH's retention to DIR for ID using OBSERVATION and published NEW."
  (when-let* ((settings (org-glance-config:current graph))
              (depth (gethash org-glance-config--retention-depth-key
                              (org-glance-settings:tree settings)))
              ((and (> depth 0)
                    (or (not observation)
                        (>= (length (org-glance-version-observation:inventory observation)) depth)))))
    (org-glance--with-demoted-errors "org-glance: archiving Headline History: %S"
      (unless (cl-some (lambda (root)
                         (and (not (file-in-directory-p dir root))
                              (org-glance-graph--authority-family root id)))
                       (org-glance-graph:data-paths graph))
        (org-glance-version:archive-old-snapshots
         (org-glance-graph:directory graph) dir id depth observation new)))))

(cl-defun org-glance-graph--observation-for-write (dir id)
  "Return ID's observation in DIR after migrating its legacy root."
  (condition-case nil
      (let ((observation (org-glance-version:observe dir id)))
        (if (org-glance-version-observation:legacy observation)
            (progn
              (org-glance-version:migrate-legacy dir id)
              (org-glance-version:observe dir id))
          observation))
    (org-glance-version-migration-pending
     (org-glance-version:migrate-legacy dir id)
     (org-glance-version:observe dir id))))

(cl-defun org-glance-graph:prepare-edit
    (graph &key id contents metadata expected-frontier revision
           source-version source-digest (require-candidate t))
  "Prepare GRAPH's publication receipt for ID without publishing an event.
Capture sealed CONTENTS, METADATA, EXPECTED-FRONTIER and authored REVISION.
SOURCE-VERSION and SOURCE-DIGEST identify the editing source.
REQUIRE-CANDIDATE refuses a source rejected before publication."
  (org-glance-graph--check-storage graph)
  (let* ((dir (org-glance-graph--writable-family-directory graph id))
         (settings (org-glance-config:current graph)))
    (unless (and (equal id (org-glance-headline-metadata:id metadata))
                 (equal id (org-glance-headline:id
                            (org-glance-graph--parse-blob graph contents))))
      (error "Publication content and metadata must identify the logical headline"))
    (unless (stringp (json-serialize (org-glance-headline-metadata:serialize metadata)))
      (error "Invalid publication metadata"))
    (when (and settings
               (org-glance-config:local-tags-p
                settings (append (org-glance-headline-metadata:tags metadata) nil))
               (file-in-directory-p dir (org-glance-graph:data-path graph)))
      (user-error org-glance-graph--localization-required-format id))
    (make-org-glance-publication
     :graph graph :id id :contents contents :metadata metadata :revision revision
     :source-version source-version :source-digest source-digest
     :require-candidate require-candidate
     :version (org-glance-version:prepare
               dir id :parents expected-frontier :producer "org-glance"
               :kind 'snapshot :contents contents))))

(defun org-glance-graph--validate-edit-source (receipt observation)
  "Refuse RECEIPT when its editing source changed in OBSERVATION."
  (let* ((history (org-glance-version-observation:history observation))
         (leaves (org-glance-version-observation:leaves observation))
         (source (cl-find (org-glance-publication:source-version receipt)
                          history :key #'org-glance-version:id :test #'equal)))
    (unless (and (equal (sort (mapcar #'org-glance-version:id leaves) #'string<)
                        (org-glance-version:parents (org-glance-publication:version receipt)))
                 source (org-glance-version:valid source)
                 (or (not (org-glance-version:source-path source))
                     (equal (org-glance-version:source-path source)
                            (org-glance-version--snapshot-source
                             (org-glance-version:directory source))))
                 (or (not (org-glance-publication:require-candidate receipt))
                     (memq source (org-glance-version:candidates history :leaves leaves)))
                 (equal (org-glance-publication:source-digest receipt)
                        (org-glance-version:content-sha256 source)))
      (user-error org-glance-version:save-refused-format (org-glance-publication:id receipt)))))

(cl-defun org-glance-graph:publish-edit (receipt)
  "Publish or complete RECEIPT's exact event and return RECEIPT.
Errors and quits leave RECEIPT retryable, including after event rename."
  (org-glance-graph--with-source-context
    (org-glance-graph--check-write-storage (org-glance-publication:graph receipt))
    (unless (eq 'projection-committed (org-glance-publication:phase receipt))
      (let* ((graph (org-glance-publication:graph receipt))
             (id (org-glance-publication:id receipt))
             (version (org-glance-publication:version receipt))
             (final (org-glance-version:directory version))
             (dir (org-glance-graph--writable-family-directory graph id)))
        (unless (equal final (org-glance-version:path dir (org-glance-version:id version)))
          (user-error "Headline %s changed storage location; save refused" id))
        (if (file-exists-p final)
            (progn
              (unless (and
                     (equal (f-read-text (f-join final "meta.json") 'utf-8-unix)
                            (concat (json-serialize
                                     (org-glance-version--plist version)) "\n"))
                     (equal (secure-hash
                             'sha256 (f-read-text (org-glance-version--snapshot-source final) 'utf-8-unix))
                            (org-glance-version:content-sha256 version)))
                (error "Published event %s failed recovery verification"
                       (org-glance-version:id version)))
              (org-glance-graph--archive-family graph dir id))
          (let ((observation (org-glance-version:observe dir id)))
            (org-glance-graph--validate-edit-source receipt observation)
            (when-let* ((legacy (org-glance-version-observation:legacy observation)))
              (org-glance-version:migrate-legacy
               dir id :expected-digest (org-glance-version:content-sha256 legacy))
              (setq observation (org-glance-version:observe dir id))
              (org-glance-graph--validate-edit-source receipt observation))
            (org-glance-version--publish
             version (org-glance-publication:contents receipt) observation
             (apply-partially #'org-glance-graph--message-digest graph))
            (org-glance-graph--archive-family graph dir id observation version)))
        (when (and (eq 'prepared (org-glance-publication:phase receipt))
                   (org-glance-change-log:pilot-p (org-glance-graph:directory graph)))
          (org-glance--with-demoted-errors "org-glance: change-log append: %S"
            (org-glance-change-log:append-put
             (org-glance-graph:directory graph)
             (file-in-directory-p dir (org-glance-graph:local-data-path graph))
             id (org-glance-version:id version))))
        (setf (org-glance-publication:phase receipt) 'event-published)
        (let ((org-glance-graph--edit-publication receipt))
          (org-glance-graph:insert graph (list (org-glance-publication:metadata receipt))))
        (let ((state (org-glance-cache:material-state graph id)))
          (unless (plist-get state :verified)
            (error "Headline %s was published; family projection needs recovery" id))
          (setf (org-glance-publication:frontier receipt) (plist-get state :frontier)
                (org-glance-publication:phase receipt) 'projection-committed
                (org-glance-publication:contents receipt) nil))))
    receipt))

(cl-defun org-glance-graph:put-content (graph headline)
  "Persist HEADLINE's contents atomically under GRAPH's store, keyed by its id.
Return the file path, or nil if HEADLINE has no id."
  (org-glance-graph--with-source-context
    (org-glance-graph--check-write-storage graph)
    (cl-check-type graph org-glance-graph)
    (cl-check-type headline org-glance-headline)
    (when-let* ((id (org-glance-headline:id headline)))
      (let* ((settings (org-glance-config:current graph))
             (local (and settings (org-glance-config:local-tags-p
                                   settings (org-glance-headline:tags headline))))
             (path (org-glance-graph--headline-data-path graph id t local))
             (_ (when (and local (file-in-directory-p path (org-glance-graph:data-path graph)))
                  (user-error org-glance-graph--localization-required-format id)))
             (_ (org-glance-graph--ensure-family-directory path id))
             (dir (file-truename path))
             (observation (org-glance-graph--observation-for-write dir id))
             (history (org-glance-version-observation:history observation))
             (leaves (org-glance-version-observation:leaves observation)))
        (let* ((candidates (org-glance-version:candidates history :leaves leaves))
               (_ (when (> (length candidates) 1)
                    (user-error org-glance-graph--current-variants-format
                                id (length candidates))))
               (parents (mapcar #'org-glance-version:id leaves))
               (contents (org-glance-headline:contents headline))
               (version (org-glance-version:write-snapshot
                         dir id parents "org-glance" contents
                         nil observation
                         (apply-partially #'org-glance-graph--message-digest graph))))
          (org-glance-graph--archive-family graph dir id observation version)
          (f-join (org-glance-version:directory version) "data.org"))))))

(cl-defun org-glance-graph--get-payload (graph id &optional single-location)
  "Return ID's observed payload in GRAPH, including a tombstoned Snapshot.
SINGLE-LOCATION refuses split sources for mutation callers."
  (let ((org-glance-version--payloads
         (or org-glance-version--payloads (make-hash-table :test #'equal)))
        (org-glance-version--inventories
         (or org-glance-version--inventories (make-hash-table :test #'equal))))
    (cl-check-type graph org-glance-graph)
    (cl-check-type id string)
    (when-let* ((location (if single-location (org-glance-graph:headline-data-path graph id)
                            (org-glance-graph--headline-location graph id))))
      (let* ((split (and (org-glance-graph--split-location-p location)
                         (org-glance-graph--observe-split location id)))
             (path (org-glance-graph--current-source id location split)))
        (if (and path (or split (f-file? path)))
            (if split (gethash path org-glance-version--payloads)
              (org-glance-version--read-payload path))
          (when-let* ((history (if split (org-glance-version-observation:history split)
                                 (and path (org-glance-version:history location id))))
                      (held (cl-loop for version in (reverse history)
                                   for source = (or (org-glance-version:source-path version)
                                                    (f-join (org-glance-version:directory version) "data.org"))
                                   when (and (not (org-glance-version:source-state version))
                                             (f-file? source))
                                   return source)))
            (if split (gethash held org-glance-version--payloads)
              (org-glance-version--read-payload held))))))))

(cl-defun org-glance-graph:get-content (graph id)
  "Return ID's stored contents in GRAPH, even if tombstoned, or nil if none.
Exact version Row IDs read their digest-verified projected source."
  (if (string-search "/" id)
      (progn
        (require 'org-glance-cache)
        (org-glance-cache:material-content graph id))
    (when-let* ((payload (org-glance-graph--get-payload graph id)))
      (copy-sequence (org-glance-version--payload-text payload)))))

(cl-defun org-glance-graph:make-id (graph)
  "Return a fresh lowercase UUIDv4 for GRAPH.
Reject invalid generator output.  Writes select the storage root."
  (cl-check-type graph org-glance-graph)
  (cl-loop while t
           for generated = (org-id-uuid)
           for id = (let ((case-fold-search nil))
                      (unless (and (stringp generated)
                                   (string-match-p
                                    (rx string-start (= 8 (any "0-9A-Fa-f")) "-"
                                        (= 4 (any "0-9A-Fa-f")) "-"
                                        "4" (= 3 (any "0-9A-Fa-f")) "-"
                                        (any "89ABab") (= 3 (any "0-9A-Fa-f")) "-"
                                        (= 12 (any "0-9A-Fa-f")) string-end)
                                    generated))
                        (user-error "Headline ID generator returned an invalid UUIDv4"))
                      (org-glance-graph--family-key generated))
           for data-path = (org-glance-graph:headline-data-path graph id)
           when (and data-path (not (f-exists? data-path)))
           return id))

(defun org-glance-graph--migration-identity (directory spelling published sources)
  "Return ID and source digests for SOURCES migrating into DIRECTORY.
Use SPELLING when a source has no ID and no PUBLISHED owner exists."
  (let ((key (org-glance-graph--family-key spelling))
        (owner published)
        digests)
    (dolist (source sources)
      (let ((path (f-join source "data.org")))
        (when (or (file-symlink-p source) (file-symlink-p path))
          (user-error "Unsafe legacy migration path: %s" path))
        (let* ((payload (org-glance-version--read-payload path))
               (declared
                (condition-case err
                    (org-glance-headline:with-contents
                        (org-glance-version--payload-contents payload)
                      (when (org-glance-headline--locate-root-heading)
                        (org-entry-get nil "ORG_GLANCE_ID")))
                  (org-glance-headline-no-heading
                   (unless (and published
                                (let ((org-glance-version--recovering-legacy directory))
                                  (org-glance-graph--published-legacy-root-p
                                   directory path published
                                   (org-glance-version:inventory directory))))
                     (signal (car err) (cdr err))))))
               (id (or declared published spelling)))
          (unless (and (equal key (org-glance-graph--family-key id))
                       (or (null owner) (equal owner id)))
            (user-error "Legacy Headline %s conflicts with storage owner at %s" id path))
          (setq owner id)
          (push (cons source (org-glance-version--payload-digest payload)) digests))))
    (cons owner digests)))

(defun org-glance-graph--migrate-family (scope other spelling directory)
  "Migrate DIRECTORY under SCOPE and refuse a duplicate owner below OTHER.
SPELLING is DIRECTORY's path-derived family name."
  (let* ((claims (org-glance-version--legacy-claims (f-join directory "versions")))
         (sources (if (file-regular-p (f-join directory "data.org"))
                      (cons directory claims)
                    claims)))
    (when sources
      (let* ((entry (org-glance-graph--authority-family scope spelling))
             (published (let ((org-glance-version--recovering-legacy (and claims directory)))
                          (and (org-glance-version:inventory directory) (car entry))))
             (identity (org-glance-graph--migration-identity directory spelling published sources))
             (id (car identity)))
        (when-let* ((duplicate (org-glance-graph--authority-family other id))
                    ((equal id (car duplicate))))
          (org-glance-graph--duplicate-family-error id (list directory (cdr duplicate))))
        (org-glance-version:migrate-legacy directory id
                                          :expected-sources (cdr identity))))))

(defconst org-glance-graph--cache-epoch-name ".org-glance/cache-epoch.json")

(defun org-glance-graph--cache-epoch-path (graph)
  "Return GRAPH's synchronized cache rebuild marker path."
  (expand-file-name org-glance-graph--cache-epoch-name
                    (org-glance-graph:directory graph)))

(defun org-glance-graph--may-be-git-repository-p (directory)
  "Return non-nil if Git may govern DIRECTORY or its ancestors."
  (or (cl-some #'getenv '("GIT_DIR" "GIT_WORK_TREE" "GIT_COMMON_DIR" "GIT_INDEX_FILE"))
      (file-remote-p directory)
      (condition-case nil
          (cl-labels
              ((visit (dir)
                 (let ((parent (file-name-directory (directory-file-name dir))))
                   (or (not (file-accessible-directory-p dir))
                       (file-attributes (expand-file-name ".git" dir))
                       (file-attributes (expand-file-name "HEAD" dir))
                       (and (not (equal dir parent)) (visit parent))))))
            (visit (file-name-as-directory (file-truename directory))))
        (file-error t))))

(defun org-glance-graph--require-resolved-cache-epoch (graph)
  "Refuse a cache epoch in GRAPH's unmerged Git index."
  (when-let* ((directory (org-glance-graph:directory graph))
              ((org-glance-graph--may-be-git-repository-p directory))
              ((executable-find "git")))
    (with-temp-buffer
      (let ((default-directory directory))
        (when (and (equal 0 (process-file "git" nil (list (current-buffer) nil)
                                         nil "ls-files" "-u" "--"
                                         org-glance-graph--cache-epoch-name))
                   (> (buffer-size) 0))
          (error "Conflicted cache epoch at %s"
                 (org-glance-graph--cache-epoch-path graph)))))))

(defun org-glance-graph--cache-epoch-object (text path)
  "Parse TEXT as the contents of PATH's cache epoch file."
  (condition-case err
      (json-parse-string text :object-type 'alist)
    (json-parse-error
     (error "Invalid cache epoch at %s: %s" path (error-message-string err)))))

(defun org-glance-graph--cache-epoch-value (object path)
  "Validate a cache epoch OBJECT from PATH and return its UUID."
  (let ((epoch (and (consp object) (alist-get 'epoch object)))
        (reason (and (consp object) (alist-get 'reason object)))
        (case-fold-search t))
    (unless (and (consp object) (eql (alist-get 'version object) 1)
                 (stringp epoch)
                 (string-match-p
                  (rx string-start (= 8 xdigit) "-" (= 4 xdigit) "-"
                      (= 4 xdigit) "-" (= 4 xdigit) "-" (= 12 xdigit)
                      string-end)
                  epoch)
                 (stringp reason) (not (string-empty-p (string-trim reason))))
      (error "Invalid cache epoch at %s (expected version 1, UUID and reason)" path))
    epoch))

(defun org-glance-graph:decode-cache-epoch (text path)
  "Read the cache epoch UUID from TEXT for PATH without consulting Git."
  (org-glance-graph--cache-epoch-value (org-glance-graph--cache-epoch-object text path) path))

(defun org-glance-graph--requested-cache-epoch (graph)
  "Read GRAPH's requested UUID, refusing malformed or conflicted records."
  (let* ((path (org-glance-graph--cache-epoch-path graph))
         (record (condition-case nil
                     (with-temp-buffer
                       (insert-file-contents path)
                       (list (org-glance-graph--cache-epoch-object (buffer-string) path)))
                   (file-missing nil))))
    (when record
      (org-glance-graph--require-resolved-cache-epoch graph)
      (org-glance-graph--cache-epoch-value (car record) path))))

(defun org-glance-graph--publish-cache-epoch (graph reason)
  "Publish GRAPH's next requested rebuild with diagnostic REASON."
  (org-glance-graph--require-current graph)
  (org-glance-graph--require-resolved-cache-epoch graph)
  (let ((org-id-method 'uuid))
    (org-glance--atomic-write
     (org-glance-graph--cache-epoch-path graph)
     (json-serialize (list :version 1 :epoch (downcase (org-id-uuid)) :reason reason)))))

(cl-defun org-glance-graph:migrate-versions (graph)
  "Migrate legacy blobs in GRAPH and return the converted family count.
Preserve earlier conversions on interruption and report pending invalidation."
  (org-glance-graph--with-source-context
    (org-glance-graph--check-write-storage graph)
    (let ((org-glance-graph--family-components (make-hash-table :test #'equal))
          (roots (org-glance-graph:data-paths graph))
          (count 0)
          (checked 0)
          published)
      (org-glance-graph--require-resolved-cache-epoch graph)
      (org-glance-job:report :phase "Checking legacy families" :completed 0 :unit "families")
      (condition-case err
          (progn
            (dolist (data roots)
              (let ((other (if (equal data (car roots)) (cadr roots) (car roots))))
                (org-glance-graph--map-family-directories
                 (lambda (spelling directory)
                   (let ((inhibit-quit t))
                     (when (org-glance-graph--migrate-family data other spelling directory)
                       (cl-incf count)
                       (org-glance-job:report :counters (list :families count))))
                   (org-glance-job:sample (cl-incf checked) nil
                                          :phase "Checking legacy families"
                                          :unit "families" :family spelling))
                 data)))
            (when (> count 0)
              (org-glance-job:report :phase "Publishing rebuild request")
              (let ((inhibit-quit t))
                (org-glance-graph--publish-cache-epoch graph "migration")
                (setq published t)))
            (org-glance-job:report :counters (list :checked checked :families count))
            count)
        ((error quit)
         (when (and (> count 0) (not published))
           (let ((notice (format "Migration changed files.  After recovery, run glance cache invalidate %s"
                                 (org-glance-graph:directory graph))))
             (org-glance-job:note notice)
             (message "%s" notice)))
         (signal (car err) (cdr err)))))))

(cl-defun org-glance-graph:add (graph &rest headlines)
  "Add HEADLINES, each a headline or pre-built metadata, to GRAPH; return GRAPH.
Full headlines also persist their contents (invariant 5)."
  (org-glance-graph--with-source-context
    (cl-check-type graph org-glance-graph)
    (org-glance-graph--require-current graph)
    (when headlines
      (setq headlines (mapcar (lambda (headline)
                                (if (org-glance-headline? headline)
                                    (org-glance-headline--normalized-tags headline)
                                  headline))
                              headlines))
      ;; invariant 5: metadata FIRST, so a projection error writes nothing.
      (let ((specs (mapcar #'org-glance-headline:metadata* headlines))
            (org-glance-graph--family-components (make-hash-table :test #'equal))
            (org-glance-graph--protect-family-spelling t))
        (dolist (headline headlines)
          (when (org-glance-headline? headline)
            (org-glance-graph:put-content graph headline)))
        (org-glance-graph:insert graph specs)))
    graph))

(declare-function org-glance-cache:family-headline "org-glance-cache" (graph id &optional compatibility))

(cl-defun org-glance-graph:get-headline (graph id)
  "Return the most recent metadata for ID in GRAPH, from the committed cache.
Return `tombstone' if ID was deleted, or nil if unknown (invariant 30)."
  (cl-check-type graph org-glance-graph)
  (cl-check-type id string)
  (let* ((cache (org-glance-graph--ensure-cache graph))
         (wal (gethash id (plist-get cache :live-by-id)))
         (record (unless wal (gethash id (plist-get cache :by-id))))
         (hash (if wal (org-glance-headline-metadata:hash wal) (plist-get record :hash)))
         (family (and (fboundp 'org-glance-cache:family-headline)
                      (org-glance-cache:family-headline graph id (stringp hash))))
         (projected (nth 2 family)))
    (cond
     ((and record (plist-get record :tombstone) (not (nth 1 family))) 'tombstone)
     (family
      (cond
       ((equal "deleted" (car family)) 'tombstone)
       (projected
        (if (car family)
            (org-glance-graph--prefer-family-metadata projected wal (nth 3 family))
          (org-glance-graph--prefer-legacy-heading projected wal)))
       (t nil)))
     (t wal))))

(cl-defun org-glance-graph:live-meta (graph id)
  "Return GRAPH's metadata for ID, or nil when unknown or tombstoned.
The read-only collapse of `org-glance-graph:get-headline' (invariant 30)."
  (let ((meta (if (fboundp 'org-glance-cache:headline)
                  (org-glance-cache:headline graph id)
                (org-glance-graph:get-headline graph id))))
    (and (org-glance-headline-metadata? meta) meta)))

(cl-defun org-glance-graph:headline (graph id)
  "Return the live `org-glance-headline' stored for ID in GRAPH, or nil.
Parses the stored contents; nil for an unknown or tombstoned ID."
  (cl-check-type graph org-glance-graph)
  (cl-check-type id string)
  (when-let* ((meta (org-glance-graph:live-meta graph id)))
    (when-let* ((contents (org-glance-graph:get-content graph id)))
      (org-glance-graph--reparse-blob graph meta contents))))

(cl-defun org-glance-graph--tombstone-spec (graph id)
  "Return the record deleting ID in GRAPH, or nil if it is unknown or deleted.
The guard `org-glance-graph:delete' shares with the fold (invariant 30)."
  (unless (memq (org-glance-graph:get-headline graph id) '(nil tombstone))
    (list :id id :tombstone t)))

(cl-defun org-glance-graph--wal-tombstone-spec (graph id)
  "Return a compatibility tombstone while WAL ID is still live."
  (let ((record (gethash id (plist-get (org-glance-graph--ensure-cache graph)
                                        :by-id))))
    (when (and record (not (plist-get record :tombstone)))
      (list :id id :tombstone t))))

(cl-defun org-glance-graph:delete (graph id)
  "Append a tombstone for ID to GRAPH unless ID is absent or already deleted."
  (org-glance-graph--check-write-storage graph)
  (cl-check-type graph org-glance-graph)
  (cl-check-type id string)
  (when-let* ((spec (org-glance-graph--tombstone-spec graph id)))
    (let* ((dir (org-glance-graph--writable-family-directory graph id))
           (observation (org-glance-graph--observation-for-write dir id))
           (history (org-glance-version-observation:history observation))
           (leaves (org-glance-version-observation:leaves observation)))
      (let ((candidates (org-glance-version:candidates history :leaves leaves)))
        (when (> (length candidates) 1)
          (user-error org-glance-graph--current-variants-format id
                      (length candidates)))
        (let ((version (org-glance-version:write-tombstone
                        dir id (mapcar #'org-glance-version:id leaves) "org-glance" nil observation)))
          (org-glance-graph--archive-family graph dir id observation version))))
    (org-glance-graph:insert graph (list spec))))

(cl-defun org-glance-graph--wal-headlines (graph)
  "Return GRAPH's compatibility-WAL metadata projection."
  (reverse (plist-get (org-glance-graph--ensure-cache graph) :live)))

(cl-defun org-glance-headline-metadata--copy-heading
    (metadata &key state title tags priority archived commented)
  "Copy METADATA with STATE, TITLE, TAGS, PRIORITY, ARCHIVED and COMMENTED."
  (apply #'make-org-glance-headline-metadata
         (cl-loop for (slot) in org-glance-headline-metadata:fields
                  for (keyword) in org-glance-headline-metadata--decode-fields
                  collect keyword
                  collect (pcase slot
                            ('state state)
                            ('title title)
                            ('tags tags)
                            ('priority priority)
                            ('archived? archived)
                            ('commented? commented)
                            (_ (cl-struct-slot-value 'org-glance-headline-metadata slot metadata))))))

(cl-defun org-glance-graph--repair-heading-facts
    (metadata &key state title priority commented)
  "Use reobserved STATE, TITLE, PRIORITY and COMMENTED values in METADATA."
  (if (and (equal state (org-glance-headline-metadata:state metadata))
           (equal title (org-glance-headline-metadata:title metadata))
           (eql priority (org-glance-headline-metadata:priority metadata))
           (eq commented (org-glance-headline-metadata:commented? metadata)))
      metadata
    (let ((record (org-glance-headline-metadata:serialize metadata)))
      (setq record (plist-put record :state state)
            record (plist-put record :title title)
            record (plist-put record :priority priority)
            record (plist-put record :commented (if commented t :false)))
      (org-glance-headline-metadata:deserialize record))))

(defun org-glance-graph--with-parsed-heading (metadata headline)
  "Use parsed HEADLINE's heading fields in METADATA."
  (org-glance-graph--repair-heading-facts
   metadata :state (org-glance-headline:state headline)
   :title (org-glance-headline:title headline)
   :priority (org-glance-headline:priority headline)
   :commented (org-glance-headline:commented? headline)))

(defun org-glance-graph--with-projected-heading (metadata projection)
  "Use PROJECTION's heading fields in METADATA."
  (if (equal metadata projection) metadata
    (org-glance-graph--repair-heading-facts
     metadata :state (org-glance-headline-metadata:state projection)
     :title (org-glance-headline-metadata:title projection)
     :priority (org-glance-headline-metadata:priority projection)
     :commented (org-glance-headline-metadata:commented? projection))))

(cl-defun org-glance-graph--prefer-family-metadata (family wal &optional raw-wal)
  "Choose FAMILY unless WAL is compatible.
RAW-WAL repairs heading facts in an unprojected, content-hash-matched record."
  (cond
   ((null wal) family)
   ((null (org-glance-headline-metadata:hash wal)) wal)
   ((equal (org-glance-headline-metadata:hash family)
           (org-glance-headline-metadata:hash wal))
    (if raw-wal
        (org-glance-graph--with-projected-heading wal family)
      wal))
   (t family)))

(defun org-glance-graph--prefer-legacy-heading (legacy wal)
  "Use LEGACY's heading fields when WAL describes the same legacy payload."
  (if (and legacy wal
           (org-glance-headline-metadata:hash wal)
           (equal (org-glance-headline-metadata:hash legacy)
                  (org-glance-headline-metadata:hash wal)))
      (org-glance-graph--with-projected-heading wal legacy)
    wal))

(defun org-glance-graph--compatibility-metadata (family ordinary wal)
  "Choose FAMILY or enrich compatible WAL heading fields from ORDINARY."
  (let ((hash (org-glance-headline-metadata:hash wal)))
    (cond
     ((null hash) wal)
     ((not (equal hash (org-glance-headline-metadata:hash family))) family)
     ((and ordinary (equal hash (org-glance-headline-metadata:hash ordinary)))
      (org-glance-graph--with-projected-heading wal ordinary))
     (t wal))))

(cl-defun org-glance-graph:headlines (graph)
  "Return all live headline metadata in GRAPH, latest record per id.
Ordered by first insertion.  The list is fresh, so callers may sort it
destructively; the read-only structs are shared with the cache."
  (cl-check-type graph org-glance-graph)
  (let* ((wal (org-glance-graph--wal-headlines graph))
         (authority (and (fboundp 'org-glance-cache:authority)
                         (org-glance-cache:authority graph)))
         (families (plist-get authority :families))
         (projected (plist-get authority :headlines))
         (ordinary-rows (plist-get authority :ordinary))
         (ordinary (when ordinary-rows
                     (let ((by-id (make-hash-table :test #'equal :size (length ordinary-rows))))
                       (dolist (meta ordinary-rows by-id)
                         (puthash (org-glance-headline-metadata:id meta) meta by-id)))))
         (hidden (make-hash-table :test #'equal))
         (family-rows
          (make-hash-table :test #'equal :size (length projected)))
         (wal-ids (make-hash-table :test #'equal :size (length wal))))
    (dolist (family families)
      (when (equal (cadr family) "deleted")
        (puthash (car family) t hidden)))
    (dolist (id (plist-get authority :retained))
      (puthash id t hidden))
    (dolist (meta projected)
      (let ((id (org-glance-headline-metadata:id meta)))
        (unless (gethash id family-rows)
          (puthash id meta family-rows))))
    (append
     (delq nil
           (mapcar
            (lambda (meta)
              (let* ((id (org-glance-headline-metadata:id meta))
                     (family (gethash id family-rows))
                     (compatible (and ordinary (gethash id ordinary))))
                (puthash id t wal-ids)
                (cond
                 ((gethash id hidden) nil)
                 (family (org-glance-graph--compatibility-metadata family compatible meta))
                 (compatible (org-glance-graph--prefer-legacy-heading compatible meta))
                 (t meta))))
            wal))
     (cl-remove-if
      (lambda (meta)
        (gethash (org-glance-headline-metadata:id meta) wal-ids))
      projected))))

(cl-defun org-glance-graph--distinct (graph extract &optional ids)
  "Return the sorted distinct strings EXTRACT yields over GRAPH's live metadata.
EXTRACT returns a list per metadata; IDS, when non-nil, limits the fold."
  (cl-check-type graph org-glance-graph)
  (org-glance--sorted-distinct
   (cl-loop for meta in (org-glance-graph--metas graph ids)
            append (funcall extract meta))))

(cl-defun org-glance-graph:tags (graph &optional (metas nil metas-supplied-p))
  "Return the sorted distinct tags across GRAPH's live headlines.
Use precomputed METAS when supplied."
  (if metas-supplied-p
      (org-glance--sorted-distinct
       (cl-loop for meta in metas
                append (org-glance-headline-metadata:tag-strings meta)))
    (org-glance-graph--distinct graph #'org-glance-headline-metadata:tag-strings)))

(cl-defun org-glance-graph:states (graph)
  "Return the sorted distinct non-empty todo states of GRAPH's live headlines.
Use the cache's committed logical rows when its reader is available."
  (if (fboundp 'org-glance-cache:live-headlines)
      (org-glance--sorted-distinct
       (cl-loop for meta in (org-glance-cache:live-headlines graph)
                for state = (org-glance-headline-metadata:state meta)
                when (org-glance--present-string? state) collect state))
    (org-glance-graph--distinct
     graph (lambda (meta)
             (let ((state (org-glance-headline-metadata:state meta)))
               (when (org-glance--present-string? state) (list state)))))))

(defconst org-glance--org-repeater-re "[.+]\\+?0*[1-9][0-9]*[hdwmy]"
  "Matches a nonzero org repeater cookie, such as +1d, ++1w or .+2m.")

(cl-defun org-glance-headline-metadata:repeated? (metadata)
  "Non-nil when METADATA's schedule or deadline carries a repeater cookie.
Repeaters on body-only timestamps are invisible here."
  (cl-check-type metadata org-glance-headline-metadata)
  (cl-some (lambda (ts) (and ts (string-match-p org-glance--org-repeater-re ts)))
           (list (org-glance-headline-metadata:schedule metadata)
                 (org-glance-headline-metadata:deadline metadata))))

(cl-defun org-glance-graph:occurrences-path (graph id)
  "Return the directory of ID's occurrence snapshots in GRAPH, maybe absent.
Return nil for another ID's case alias.  The directory holds one immutable
`<STAMP>.org' per completed repetition (invariant 5)."
  (when-let* ((dir (org-glance-graph:headline-data-path graph id)))
    (f-join dir "occurrences")))

(cl-defun org-glance-graph:occurrences (graph id)
  "Return ID's occurrence snapshots in GRAPH as (STAMP . PATH), newest first.
The filenames are the index; STAMP sorts lexically."
  (sort (mapcar (lambda (path) (cons (f-base path) path))
                (org-glance-graph--occurrence-files
                 (org-glance-graph:occurrences-path graph id)))
        (lambda (a b) (string> (car a) (car b)))))

(defun org-glance-graph--occurrence-files (dir)
  "Return the occurrence snapshots directly below DIR."
  (when (and dir (file-directory-p dir))
    (cl-remove-if-not
     (lambda (path)
       (and (file-regular-p path) (not (equal (file-name-nondirectory path) "data.org"))))
     (directory-files dir t "\\.org\\'" t))))

(defun org-glance-graph:purge-occurrences (graph id)
  "Delete ID's occurrence snapshots in GRAPH and return whether any were removed."
  (org-glance-graph--require-current graph)
  (when-let* ((dir (org-glance-graph:occurrences-path graph id)))
    (org-glance-graph--purge-occurrences-in dir)))

(defun org-glance-graph--purge-occurrences-in (dir)
  "Remove occurrence snapshots in DIR and return whether any were removed."
  (if (file-symlink-p dir)
      (progn (delete-file dir) t)
    (let ((files (org-glance-graph--occurrence-files dir)))
      (mapc #'delete-file files)
      (when (and (file-directory-p dir) (directory-empty-p dir))
        (delete-directory dir))
      (and files t))))

(cl-defun org-glance-graph--metas (graph &optional ids)
  "Return GRAPH's live metadata, or just that of IDS, skipping unknown ones."
  (if ids
      (delq nil (mapcar (lambda (id) (org-glance-graph:live-meta graph id)) ids))
    (org-glance-graph:headlines graph)))

(cl-defun org-glance-graph:edge-kinds (graph &optional ids)
  "Return the sorted distinct relation kinds across GRAPH's live headlines.
With IDS, restrict the fold to those headlines."
  (org-glance-graph--distinct
   graph (lambda (meta) (-keep #'cdr (org-glance-headline-metadata:relations meta)))
   ids))

(cl-defun org-glance-graph:title-or-id (graph id)
  "Return ID's headline title in GRAPH, or ID itself when the headline is gone."
  (if-let* ((meta (org-glance-graph:live-meta graph id)))
      (org-glance-headline-metadata:title meta)
    id))

(defconst org-glance-graph--reindex-batch 500
  "Headlines per metadata-append batch during `org-glance-graph:reindex'.")

(cl-defun org-glance-graph:reindex (graph)
  "Re-derive metadata for every live headline in GRAPH from its stored blob.
Blobs are only read (invariant 5); records append in batches, compacting once
at the end.  Return the number of headlines re-indexed."
  (org-glance-graph--with-source-context
    (org-glance-graph--require-current graph)
    (cl-check-type graph org-glance-graph)
    (let* ((org-glance-version--exhaustive-revalidation t)
           (org-glance-graph--family-components (make-hash-table :test #'equal))
           (locations (make-hash-table :test #'equal))
           (org-glance-graph--reindex-locations
            (make-org-glance-graph--location-snapshot :graph graph :paths locations))
           (org-glance-graph--reindex-location-proof (make-hash-table :test #'equal))
           (metas (org-glance-graph:headlines graph))
           (total (length metas))
           (reporter (and metas (make-progress-reporter "org-glance: re-indexing... " 0 total)))
           (org-glance-graph-compact-segment-count most-positive-fixnum)
           (batch nil) (fill 0) (n 0) (committed 0))
      (org-glance-job:report :phase "Reindexing headlines" :completed 0 :total total :unit "headlines")
      (cl-flet ((flush ()
                  (when batch
                    (org-glance-job:checkpoint)
                    (org-glance-job:report :phase "Appending metadata")
                    (let ((org-glance-graph--family-census
                           (when (cl-loop for path being the hash-keys
                                          of org-glance-graph--reindex-location-proof
                                          using (hash-values stamp)
                                          always (equal stamp
                                                        (or (org-glance-storage--record-stamp path)
                                                            (file-symlink-p path))))
                             org-glance-graph--reindex-locations))
                          (org-glance-graph--reindex-location-proof nil))
                      (org-glance-graph:insert graph (nreverse batch)))
                    (cl-incf committed fill)
                    (org-glance-job:report :counters (list :headlines committed))
                    (clrhash locations)
                    (clrhash org-glance-graph--reindex-location-proof)
                    (clrhash org-glance-graph--parsed-blobs)
                    (clrhash org-glance-version--observations)
                    (clrhash org-glance-version--payloads)
                    (clrhash org-glance-graph--checked-storage)
                    (setq batch nil fill 0))))
        (cl-loop for meta in metas
                 for i from 1
                 for id = (org-glance-headline-metadata:id meta)
                 for source = (org-glance-graph--get-payload graph id t)
                 for contents = (and source (org-glance-version--payload-contents source))
                 when contents
                 do (push (org-glance-headline:metadata*
                           (org-glance-graph--parse-blob graph contents))
                          batch)
                 (cl-incf n)
                 (when (= org-glance-graph--reindex-batch (cl-incf fill)) (flush))
                 end
                 do (when reporter (progress-reporter-update reporter i))
                 (org-glance-job:sample i total :phase "Reindexing headlines" :unit "headlines"
                                        :family id :counters (list :scanned i))
                 finally (flush)))
      (org-glance-job:checkpoint)
      (org-glance-job:report :phase "Compacting metadata")
      (org-glance-graph:compact graph)
      (when reporter (progress-reporter-done reporter))
      n)))

;;; External writers: `meta/EXTERNAL.jsonl' -- invariants 33-34, hazards H2-H3

(defconst org-glance-graph--external-name "EXTERNAL.jsonl"
  "Basename of the `meta/' file listing ids an external writer moved or deleted.
Its line format is frozen with glance's `Data.Org.External' (invariant 33).")

(defconst org-glance-graph--external-generation-stem "EXTERNAL-"
  "Prefix of a rotated notification generation's basename.
`--external-generation-path' and `--external-generation-re' build on it.")

(defconst org-glance-graph--external-generation-re
  (concat "\\`" (regexp-quote org-glance-graph--external-generation-stem)
          "\\([0-9]+\\)\\.jsonl\\'")
  "Match a rotated notification generation; group 1 is its number.")

(cl-defun org-glance-graph:external-path (graph)
  "Path of GRAPH's external-write notification file (may not exist)."
  (cl-check-type graph org-glance-graph)
  (org-glance-graph--path
   graph :external
   (lambda () (f-join (org-glance-graph:meta-path graph)
                 org-glance-graph--external-name))))

(cl-defun org-glance-graph--external-cursor-path (path)
  "Return the path of notification file PATH's cursor, named off PATH."
  (concat (file-name-sans-extension path) ".cursor"))

(cl-defun org-glance-graph--external-generation-path (graph gen)
  "Return the path of GRAPH's rotated notification generation GEN.
GEN is zero-padded, so name order is generation order."
  (f-join (org-glance-graph:meta-path graph)
          (format "%s%010d.jsonl" org-glance-graph--external-generation-stem gen)))

(defconst org-glance-graph--external-window-bytes 4096
  "Bytes before a cursor's offset that the pending check hashes.
It keeps the poll's cost flat in file size; free to shrink, constrained upward
by invariant 34.")

(cl-defun org-glance-graph--external-digest (beg end)
  "Return the SHA-1 of the current unibyte buffer's bytes from BEG to END.
Every cursor digest is minted and verified here."
  (secure-hash 'sha1 (current-buffer) beg end))

(cl-defun org-glance-graph--external-window-beg (offset)
  "Return the first byte of the window a cursor at OFFSET is verified over.
The fold's minting and the poll's reading must both ask here."
  (max 0 (- offset org-glance-graph--external-window-bytes)))

(cl-defun org-glance-graph--external-digests (offset)
  "Return the digest plist a cursor at OFFSET records over the current buffer.
The buffer holds the notification file whole and unibyte.  `:window' hashes
from `--external-window-beg' OFFSET to OFFSET, `:prefix' from 0 to OFFSET.  The
range clamps, so a caller must refuse an offset past the end first."
  (let* ((end (min (+ (point-min) offset) (point-max)))
         (beg (min (+ (point-min) (org-glance-graph--external-window-beg offset))
                   end)))
    (list :window (org-glance-graph--external-digest beg end)
          :prefix (org-glance-graph--external-digest (point-min) end))))

(cl-defun org-glance-graph--external-bytes (path fn &optional refused)
  "Call FN in a unibyte buffer holding notification file PATH; return its value.
Return REFUSED without calling FN when PATH cannot be read whole: absent,
unreadable, a directory or a dangling symlink."
  (with-temp-buffer
    (if (org-glance--insert-bytes path)
        (funcall fn)
      refused)))

(cl-defun org-glance-graph--external-cursor (path)
  "Return notification file PATH's cursor plist (invariant 34), or nil.
The plist holds `:offset', `:window' and `:prefix'.  Nil when the cursor is
absent, unreadable, garbled, short of two digests or at a negative offset."
  (let ((cursor (org-glance-graph--external-cursor-path path)))
    (pcase (condition-case nil
               (split-string (s-trim (f-read-text cursor 'utf-8)) nil t)
             (file-error nil))
      (`(,offset ,window ,prefix)
       (let ((n (string-to-number offset)))
         (and (integerp n) (>= n 0)
              (list :offset n :window window :prefix prefix))))
      (_ nil))))

(cl-defun org-glance-graph--external-window (path offset)
  "Return the digest of notification file PATH's window up to OFFSET, or nil.
Reads only the window.  Nil when the read comes up short or the byte before
OFFSET is not a newline, an assertion kept off the fold path (invariant 34)."
  (let ((beg (org-glance-graph--external-window-beg offset)))
    (with-temp-buffer
      (org-glance--insert-bytes path beg offset)
      (and (= (- (point-max) (point-min)) (- offset beg))
           (or (= offset 0) (eq ?\n (char-before (point-max))))
           (org-glance-graph--external-digest (point-min) (point-max))))))

(cl-defun org-glance-graph--external-folded-in
    (path &optional (cursor (org-glance-graph--external-cursor path)))
  "Return how many bytes of notification file PATH are folded, per CURSOR.
The current buffer holds PATH whole and unibyte; CURSOR defaults to PATH's own.
Return 0 unless the offset lies within the buffer and both recorded digests
match `--external-digests' there (invariant 34)."
  (or (and cursor
           (let ((offset (plist-get cursor :offset)))
             (and (<= offset (- (point-max) (point-min)))
                  (let ((have (org-glance-graph--external-digests offset)))
                    (and (string= (plist-get cursor :window)
                                  (plist-get have :window))
                         (string= (plist-get cursor :prefix)
                                  (plist-get have :prefix))
                         offset)))))
      0))

(cl-defun org-glance-graph--external-folded (path)
  "Read notification file PATH and return how many of its bytes are folded.
An unreadable file has folded 0.  `glance''s interop harness calls this; no
production path does."
  (org-glance-graph--external-bytes
   path (lambda () (org-glance-graph--external-folded-in path)) 0))

(cl-defun org-glance-graph--external-drained?
    (path &optional (cursor (org-glance-graph--external-cursor path)))
  "Non-nil when notification file PATH is folded to its end, judged by a window.
CURSOR defaults to PATH's own.  Requires the offset to be PATH's size, a
newline before it and the window to hash as recorded; with no cursor, an empty
PATH.  Bounded, so nothing destructive may ask it (invariant 34)."
  (if (null cursor)
      (= 0 (org-glance--file-size path))
    (let ((offset (plist-get cursor :offset)))
      (and (= offset (org-glance--file-size path))
           (equal (plist-get cursor :window)
                  (org-glance-graph--external-window path offset))))))

(cl-defun org-glance-graph--external-folded-whole? (path)
  "Non-nil when every byte of notification file PATH is folded, exactly.
Rotation asks only this, retiring what it blesses and re-folding the rest.
Size and verified prefix come from one read, with no newline assertion; a
failed read answers nil."
  (org-glance-graph--external-bytes
   path
   (lambda ()
     (= (- (point-max) (point-min))
        (org-glance-graph--external-folded-in path)))
   nil))

(cl-defun org-glance-graph--external-refold (path)
  "Drop notification file PATH's cursor, so the next fold takes PATH whole.
Re-folding is idempotent (invariant 33); an absent cursor is no error."
  (ignore-errors (f-delete (org-glance-graph--external-cursor-path path))))

(cl-defun org-glance-graph--external-generation (name)
  "Return the generation number of rotated notification basename NAME, or nil."
  (when (string-match org-glance-graph--external-generation-re name)
    (string-to-number (match-string 1 name))))

(cl-defun org-glance-graph--external-generations (graph)
  "Return GRAPH's rotated notification generation basenames, oldest first."
  (directory-files (org-glance-graph:meta-path graph) nil
                   org-glance-graph--external-generation-re))

(cl-defun org-glance-graph--external-sources (graph)
  "Return GRAPH's notification files, generations oldest first, the live last.
The order drains each generation before the live file.  A spent generation
under `meta/spent/' is never listed."
  (let ((meta (org-glance-graph:meta-path graph)))
    (append (mapcar (lambda (name) (f-join meta name))
                    (org-glance-graph--external-generations graph))
            (list (org-glance-graph:external-path graph)))))

(cl-defun org-glance-graph--external-spent-path (graph &optional name)
  "Return GRAPH's spent-generation directory `meta/spent/', or NAME inside it.
Beside the generations, so retirement is one atomic rename (invariant 34)."
  (let ((dir (f-join (org-glance-graph:meta-path graph) "spent")))
    (if name (f-join dir name) dir)))

(cl-defun org-glance-graph--external-move (from to)
  "Rename FROM to TO, refusing to clobber; return non-nil when it moved.
Any `file-error' (FROM gone, TO present, unwritable) leaves both in place."
  (condition-case nil
      (progn (rename-file from to nil) t)
    (file-error nil)))

(cl-defun org-glance-graph--external-retire (graph name)
  "Move spent generation NAME out of GRAPH's live meta dir into `spent/'.
Moves the cursor first, then the file (invariant 34); nothing prunes
`spent/'.  Return non-nil when the file moved."
  (let ((meta (org-glance-graph:meta-path graph))
        (spent (org-glance-graph--external-spent-path graph)))
    (f-mkdir-full-path spent)
    (org-glance-graph--external-move
     (org-glance-graph--external-cursor-path (f-join meta name))
     (org-glance-graph--external-cursor-path (f-join spent name)))
    (org-glance-graph--external-move (f-join meta name) (f-join spent name))))

(cl-defun org-glance-graph:clear-spent-external (&optional (graph (org-glance-ensure-init)))
  "Delete GRAPH's spent notification generations; return how many files went.
Interactively, confirm first.  Nothing else prunes `meta/spent/'.  To re-fold a
suspect generation instead, move its `.jsonl' alone back into `meta/'."
  (interactive)
  (org-glance-graph--require-current graph)
  (let* ((dir (org-glance-graph--external-spent-path graph))
         (files (when (f-directory? dir)
                  (directory-files dir nil directory-files-no-dot-files-regexp)))
         (n (length files)))
    (if (and files
             (or (not (called-interactively-p 'any))
                 (y-or-n-p (format "Delete %d spent notification file(s) under %s? "
                                   n dir))))
        (progn (f-delete dir t)
               (when (called-interactively-p 'any)
                 (message "org-glance: cleared %d spent notification file%s"
                          n (if (= n 1) "" "s")))
               n)
      0)))

(cl-defun org-glance-graph--set-external-cursor (path offset digests)
  "Record OFFSET, hashed as DIGESTS, as the folded prefix of file PATH.
Writes `OFFSET WINDOW PREFIX' atomically, the layout `--external-cursor' reads.
DIGESTS must come from the fold's own read (`--external-tail'); this hashes
nothing and is never guarded with `max' (invariant 34)."
  (org-glance--atomic-write
   (org-glance-graph--external-cursor-path path)
   (format "%d %s %s\n" offset
           (plist-get digests :window) (plist-get digests :prefix))))

(cl-defun org-glance-graph--external-tail
    (path &optional (cursor (org-glance-graph--external-cursor path)))
  "Return notification file PATH's unfolded bytes as (TEXT END DIGESTS), or nil.
CURSOR defaults to PATH's own.  END is PATH's size as this one read saw it, and
DIGESTS come from the same buffer.  Nothing owed returns (\"\" END), a failed
read nil; rotation tells the two apart."
  (org-glance-graph--external-bytes
   path
   (lambda ()
     (let ((size (- (point-max) (point-min)))
           (from (org-glance-graph--external-folded-in path cursor)))
       (if (>= from size)
           (list "" size)
         (list (decode-coding-string
                (buffer-substring-no-properties (+ (point-min) from) (point-max))
                'utf-8)
               size
               (org-glance-graph--external-digests size)))))
   nil))

(cl-defun org-glance-graph--external-survey (graph)
  "Return one (PATH DRAINED TAIL) reading per notification source of GRAPH.
DRAINED is `--external-drained?''s bounded answer; TAIL is `--external-tail''s,
read only when DRAINED is nil.  Poll and fold share it (invariant 34)."
  (mapcar (lambda (path)
            (let* ((cursor (org-glance-graph--external-cursor path))
                   (drained (org-glance-graph--external-drained? path cursor)))
              (list path drained
                    (unless drained
                      (org-glance-graph--external-tail path cursor)))))
          (org-glance-graph--external-sources graph)))

(defun org-glance-graph--external-tail-text (tail)
  "Return the unread text in TAIL when it contains bytes."
  (let ((text (car tail)))
    (unless (or (null text) (string-empty-p text)) text)))

(cl-defun org-glance-graph--external-took (survey path)
  "Return the offset a fold over SURVEY takes PATH's cursor to, or nil.
Nil unless SURVEY read PATH whole and found bytes owed."
  (let ((tail (nth 2 (assoc path survey))))
    (when (org-glance-graph--external-tail-text tail) (cadr tail))))

(cl-defun org-glance-graph--read-external (graph &optional survey)
  "Read GRAPH's pending notification bytes as a plist of ids and new cursors.
SURVEY defaults to a fresh `--external-survey'.  Each id gets one `:entries'
cons (ID . KIND), KIND `edit' or `tombstone', placed at its first sighting and
carrying its last (invariant 33); unparseable lines are skipped.  `:marks'
holds, per source with bytes, the (PATH OFFSET DIGESTS) its cursor moves to."
  (let ((kinds (make-hash-table :test 'equal))
        order marks)
    (pcase-dolist (`(,path ,_drained ,tail)
                   (or survey (org-glance-graph--external-survey graph)))
      (when-let* ((text (org-glance-graph--external-tail-text tail)))
        (push (cons path (cdr tail)) marks)
        (dolist (line (split-string text "\n" t))
          (condition-case nil
              (let ((object (json-parse-string line :object-type 'plist)))
                (when-let* ((id (plist-get object :id)))
                  ;; `(eq t ...)': JSON false and null read as :false and :null
                  (let ((kind (if (eq t (plist-get object :tombstone))
                                  'tombstone
                                'edit)))
                    (unless (gethash id kinds) (push id order))
                    (puthash id kind kinds))))
            (json-error nil)))))
    (list :entries (mapcar (lambda (id) (cons id (gethash id kinds)))
                           (nreverse order))
          :marks (nreverse marks))))

(cl-defun org-glance-graph--external-pending-p (graph &optional survey)
  "Non-nil when any of GRAPH's notification sources is not drained.
SURVEY defaults to a fresh `--external-survey'."
  (cl-notevery #'cadr (or survey (org-glance-graph--external-survey graph))))

(defun org-glance-graph--external-work-p (graph)
  "Return non-nil if GRAPH has notification bytes a worker can spend."
  (cl-some (lambda (source) (and (org-glance-graph--external-tail-text (nth 2 source)) t))
           (org-glance-graph--external-survey graph)))

(defcustom org-glance-graph-external-max-bytes (* 1024 1024)
  "Size in bytes at which `meta/EXTERNAL.jsonl' rotates to a generation.
It bounds what one fold hashes and what a lost cursor re-folds; the idle poll's
cost is independent of it."
  :group 'org-glance
  :type 'integer)

(cl-defun org-glance-graph--rotate-external-maybe (graph survey)
  "Rotate GRAPH's notification file to a generation once it is worth doing.
SURVEY is the fold's own reading; rotation fires once this fold took the live
file to `org-glance-graph-external-max-bytes' or more (`--external-took').
Every existing generation but the newest retires if SURVEY read it whole or
`--external-folded-whole?' holds, else re-folds.  The cursor, then the file,
move to the next generation (invariant 34)."
  (let* ((path (org-glance-graph:external-path graph))
         (drained (org-glance-graph--external-took survey path)))
    (when (and drained (>= drained org-glance-graph-external-max-bytes))
      (let* ((meta (org-glance-graph:meta-path graph))
             (generations (org-glance-graph--external-generations graph))
             (next (1+ (apply #'max 0 (mapcar #'org-glance-graph--external-generation
                                              generations))))
             (born (org-glance-graph--external-generation-path graph next)))
        (dolist (name (butlast generations))
          (let ((old (f-join meta name)))
            (if (or (nth 2 (assoc old survey))
                    (org-glance-graph--external-folded-whole? old))
                (org-glance-graph--external-retire graph name)
              (org-glance-graph--external-refold old))))
        (let ((cursor (org-glance-graph--external-cursor-path path)))
          (when (f-exists? cursor)
            (rename-file cursor (org-glance-graph--external-cursor-path born) t)))
        (rename-file path born t)))))

;; Reached by name: `org-glance-config' depends on this module.
(declare-function org-glance-config--scope-keywords "org-glance-config")
(declare-function org-glance-config:org-context "org-glance-config")
(declare-function org-glance-config--org-context "org-glance-config")
(declare-function org-glance-config:cache-key "org-glance-config")

(defvar org-glance-config--pending-context)

(defun org-glance-graph--message-digest (graph contents)
  "Hash a protected Message in GRAPH's Org parsing context."
  (let ((org-glance-config--pending-context
         (org-glance-config:org-context graph (org-glance-headline--content-tags contents))))
    (org-glance-version--message-digest contents)))

(cl-defun org-glance-graph--parse-blob (graph contents)
  "Parse CONTENTS in GRAPH using its authored collection tags."
  (org-glance-graph--parse-in-scope
   graph (delete-dups (mapcar #'symbol-name (org-glance-headline--content-tags contents)))
   contents))

(cl-defun org-glance-graph--reparse-blob (graph meta contents)
  "Parse CONTENTS as META's headline in GRAPH, sharing exact write analyses."
  (org-glance-graph--parse-in-scope
   graph (org-glance-headline-metadata:tag-strings meta) contents))

(defun org-glance-graph--parse-in-scope (graph tags contents)
  "Parse GRAPH's CONTENTS in the ordered TAGS scope."
  (let* ((settings (org-glance-config:current graph))
         (cycles (and settings (org-glance-config--scope-keywords settings tags)))
         (org-glance-config--pending-context (org-glance-config--org-context graph tags t))
         (org-todo-keywords
          (if cycles
              (mapcar (lambda (cycle) (cons (car cycle) (mapcar #'copy-sequence (cdr cycle))))
                      cycles)
            org-todo-keywords))
         (key (and org-glance-graph--parsed-blobs
                   (list (org-glance-graph:directory graph)
                         (org-glance-config:cache-key graph) tags (or cycles (copy-tree org-todo-keywords))
                         (copy-sequence org-glance-headline:hash-ignore-properties)
                         (org-glance-headline--hash-log-drawers) contents)))
         (held (and key (gethash key org-glance-graph--parsed-blobs))))
    (or held
        (let ((headline (org-glance-headline--from-string contents)))
          (when key (puthash key headline org-glance-graph--parsed-blobs))
          headline))))

(defconst org-glance-graph--unknown-or-deleted-reason "unknown or deleted")

(cl-defun org-glance-graph:refresh-external (&optional (graph (org-glance-ensure-init))
                                                       survey)
  "Fold the entries an external writer moved back into GRAPH's metadata.
GRAPH defaults to the session's. SURVEY is made here when nil. A WRITE
re-derives its id from the blob on disk, ingesting an unknown id and never
resurrecting a tombstoned one (invariant 30); a DELETE appends the tombstone
`org-glance-graph:delete' would.  Unusable notes are skipped with a message and
still spent.  Records land in one append, cursors move after (invariant 33),
then the file may rotate.  Return the number of entries refreshed."
  (interactive)
  (org-glance-graph--require-current graph)
  (when (fboundp 'org-glance-cache:apply-rebuild-request)
    (org-glance-cache:apply-rebuild-request graph))
  (let* ((survey (or survey (org-glance-graph--external-survey graph)))
         (read (org-glance-graph--read-external graph survey))
         (entries (plist-get read :entries))
         (dispositions
          (when (and entries (fboundp 'org-glance-cache:reconcile-families))
            (org-glance-cache:reconcile-families
             graph
             (cl-loop for (id . kind) in entries unless (eq kind 'tombstone) collect id)
             :relay t)))
         (specs nil)
         (skipped 0))
    (pcase-dolist (`(,id . ,kind) entries)
      (let ((source (and dispositions (gethash id dispositions)))
            spec reason)
        (cond
         ((eq kind 'tombstone)
          (setq spec (org-glance-graph--wal-tombstone-spec graph id)
                reason org-glance-graph--unknown-or-deleted-reason))
         ((eq source :conflict)
          (setq reason "multiple current variants"))
         ((eq source :no-current)
          (setq reason "no current Snapshot"))
         (t
          (let ((cached (and (fboundp 'org-glance-cache:headline)
                             (org-glance-cache:headline graph id))))
            (if (eq cached 'tombstone)
                (setq reason "already deleted")
              (condition-case nil
                  (if-let* ((contents (or source (org-glance-graph:get-content graph id))))
                      (let ((basis (if (org-glance-headline-metadata? cached) cached
                                     (org-glance-headline:metadata*
                                      (org-glance-graph--reparse-blob
                                       graph (make-org-glance-headline-metadata :tags []) contents)))))
                        (setq spec (org-glance-headline:metadata*
                                    (org-glance-graph--reparse-blob graph basis contents))))
                    (setq reason "no stored blob"))
                (org-glance-headline-no-heading (setq reason "the blob did not parse")))))))
        (if spec
            (push spec specs)
          (cl-incf skipped)
          (message "org-glance: refresh-external skips %s (%s)" id reason))))
    (when specs
      (org-glance-graph:insert graph (nreverse specs)))
    ;; BYTES, never entries: an all-unparseable file would be re-read forever.
    (pcase-dolist (`(,path ,offset ,digests) (plist-get read :marks))
      (org-glance-graph--set-external-cursor path offset digests))
    (org-glance-graph--rotate-external-maybe graph survey)
    (let ((n (- (length entries) skipped)))
      (when (called-interactively-p 'any)
        (message "org-glance: refreshed %d external entr%s%s"
                 n (if (= n 1) "y" "ies")
                 (if (> skipped 0) (format ", skipped %d" skipped) "")))
      n)))

(cl-defun org-glance-graph:reset-external
    (&optional (graph (org-glance-ensure-init)))
  "Drop every notification cursor in GRAPH, then fold the family from byte zero.
Recovers writes a past fold spent without ingesting.  Re-folding a known id is a
no-op; a folded delete whose id was since re-created deletes it again.  Spent
generations are not reached.  Return the count `refresh-external' folded."
  (interactive)
  (org-glance-graph--require-current graph)
  (dolist (path (org-glance-graph--external-sources graph))
    (org-glance-graph--external-refold path))
  (let ((n (org-glance-graph:refresh-external graph)))
    (when (called-interactively-p 'any)
      (message "org-glance: reset external, refolded %d entr%s"
               n (if (= n 1) "y" "ies")))
    n))

;;; Store bootstrap / recovery / compaction

(cl-defun org-glance-graph--ensure-gitattributes (graph)
  "Keep GRAPH's WAL allowlist in `.gitattributes'.
Remove the retired broad JSONL rule, preserve unrelated lines, and append any
missing built-in WAL rule (invariant 8)."
  (let* ((path (f-join (org-glance-graph:meta-path graph) ".gitattributes"))
         (required (mapcar (lambda (glob) (format "%s merge=union" glob))
                           (list (file-name-nondirectory
                                  (org-glance-graph--open-segment-path graph))
                                 (concat org-glance-graph--segment-stem "*.jsonl"))))
         (text (if (f-exists? path) (f-read-text path 'utf-8) ""))
         (lines (split-string text "\n" nil))
         (kept (--remove (string= (string-trim it) "*.jsonl merge=union") lines))
         (clean (mapconcat #'identity kept "\n"))
         (have (split-string clean "\n" t "[ \t\r]+"))
         (missing (--remove (member it have) required))
         (next (concat clean
                       (if (or (string-empty-p clean) (s-ends-with? "\n" clean)) "" "\n")
                       (when missing (concat (mapconcat #'identity missing "\n") "\n")))))
    (unless (string= text next)
      (org-glance--atomic-write path next))))

(defconst org-glance-graph--gitignore-lines
  '("local/" "cache/" "meta/EXTERNAL*.jsonl" "meta/EXTERNAL*.cursor" "meta/spent/"
    "meta/COMPLETIONS.jsonl" "meta/projections/")
  "Store-relative paths `--ensure-gitignore' keeps out of git.
`cache/' and `meta/projections/' are derived; the notification family includes
the live file, rotated generations, their cursors and `meta/spent/'.")

(cl-defun org-glance-graph--ensure-gitignore (graph)
  "Git-ignore GRAPH's per-machine files, appending any line the store lacks.
Each missing line of `org-glance-graph--gitignore-lines' joins the end; a line
removed by hand returns at the next open.  Ignoring never untracks: a committed
family needs `git rm --cached' by hand (invariant 34, hazard H3)."
  (let* ((path (f-join (org-glance-graph:store-path graph) ".gitignore"))
         (text (if (f-exists? path) (f-read-text path 'utf-8) ""))
         (have (split-string text "\n" t "[ \t\r]+"))
         (missing (--remove (member it have) org-glance-graph--gitignore-lines)))
    (when missing
      (org-glance--atomic-write
       path
       (concat text
               (if (or (string-empty-p text) (s-ends-with? "\n" text)) "" "\n")
               (mapconcat #'identity missing "\n") "\n")))
    (org-glance-graph--ensure-private-git-exclude graph)))

(cl-defun org-glance-graph--ensure-private-git-exclude (graph)
  "Keep the generated store ignore file outside ordinary Git adds."
  (let ((default-directory (org-glance-graph:directory graph)))
    (when-let* ((git (executable-find "git"))
                (paths (condition-case nil
                           (process-lines git "rev-parse" "--show-toplevel"
                                          "--git-path" "info/exclude")
                         (error nil)))
                (repository (car paths))
                (path (cadr paths)))
      (let* ((absolute (expand-file-name path default-directory))
             (text (if (f-exists? absolute) (f-read-text absolute 'utf-8) ""))
             (control (f-join (org-glance-graph:store-path graph) ".gitignore"))
             (rule (concat "/" (file-relative-name control repository)))
             (have (split-string text "\n" t "[ \t\r]+")))
        (unless (member rule have)
          (org-glance--atomic-write
           absolute
           (concat text
                   (if (or (string-empty-p text) (s-ends-with? "\n" text)) "" "\n")
                   rule "\n")))))))

(cl-defun org-glance-graph--manifest-broken? (text)
  "Non-nil when MANIFEST TEXT cannot be trusted as the live segment set.
Broken is nil, blank, conflict-marked, unparseable or lacking `:segments'."
  (or (null text)
      (string-empty-p (string-trim text))
      (org-glance--conflict-marked? text)
      (condition-case err
          (let ((record (json-parse-string text :object-type 'plist)))
            (when (plist-member record :version)
              (org-glance-storage:require-version 'manifest (plist-get record :version)))
            (not (vectorp (plist-get record :segments))))
        (org-glance-storage-unsupported
         (signal (car err) (cdr err)))
        (error t))))

(cl-defun org-glance-graph--reconcile-manifest (graph)
  "Rebuild GRAPH's MANIFEST from the on-disk segments when it is broken.
A valid MANIFEST stays byte-stable (invariant 3).  The rebuild lists every
non-empty seg-*.jsonl, oldest first.  Runs before `--heal', which would reap a
synced-in segment still unlisted."
  (let* ((path (org-glance-graph--manifest-path graph))
         (text (when (f-exists? path) (f-read-text path 'utf-8))))
    (when (org-glance-graph--manifest-broken? text)
      (let ((meta (org-glance-graph:meta-path graph)))
        (org-glance-graph--write-manifest
         graph
         (sort (cl-loop for name in (org-glance-graph--segment-names graph)
                        when (> (org-glance--file-size (f-join meta name)) 0)
                        collect name)
               #'string<))))))

(cl-defun org-glance-graph--conflicted-jsonl-files (graph)
  "Return the paths of GRAPH's WAL segments that carry git conflict markers.
An allowlist by name, the open segment and `seg-<gen>.jsonl', since this runs
before `--reconcile-manifest' (invariant 8)."
  (let ((meta (org-glance-graph:meta-path graph))
        (open (file-name-nondirectory (org-glance-graph--open-segment-path graph))))
    (cl-loop for name in (directory-files meta nil "\\.jsonl\\'")
             when (or (string= name open)
                      (org-glance-graph--segment-generation name))
             when (org-glance--conflict-marked?
                   (f-read-text (f-join meta name) 'utf-8))
             collect (f-join meta name))))

(cl-defun org-glance-graph--union-resolve-file (path)
  "Strip git conflict markers from PATH by union merge; return blocks resolved.
Both sides' lines survive, so last-wins reading collapses duplicate ids."
  (let* ((text (f-read-text path 'utf-8))
         (blocks (cl-count-if (lambda (l) (string-prefix-p "<<<<<<<" l))
                              (split-string text "\n"))))
    (f-write-text (org-glance--strip-conflict-markers text) 'utf-8 path)
    blocks))

(cl-defun org-glance-graph--resolve-jsonl-conflicts (graph)
  "Resolve git conflict markers in GRAPH's WAL segments by union merge.
Per `org-glance-conflict-resolution', `ask' prompts, `union' acts, nil signals."
  (when-let* ((files (org-glance-graph--conflicted-jsonl-files graph)))
    (let ((names (mapconcat #'file-name-nondirectory files ", ")))
      (org-glance--resolve-conflict
       names
       (lambda ()
         (let ((blocks (cl-loop for path in files
                                sum (org-glance-graph--union-resolve-file path))))
           (message "org-glance: union-resolved %d git conflict block(s) in %s"
                    blocks names)))))))

(cl-defun org-glance-graph--migrate-maybe (graph)
  "Write GRAPH's initial empty MANIFEST if it has none.
This adopts `headlines.jsonl' in place as the open segment; idempotent."
  (unless (f-exists? (org-glance-graph--manifest-path graph))
    (org-glance-graph--write-manifest graph nil)))

(cl-defun org-glance-graph--gc-orphans (graph)
  "Delete GRAPH's stale *.tmp.* files and any seg-*.jsonl the MANIFEST omits."
  (let ((meta (org-glance-graph:meta-path graph))
        (live (org-glance-graph--sealed-segments graph)))
    (dolist (f (directory-files meta nil nil t))
      (when (or (string-match-p "\\.tmp\\." f)
                (and (org-glance-graph--segment-generation f) (not (member f live))))
        (ignore-errors (f-delete (f-join meta f)))))))

(cl-defun org-glance-graph--open-empty? (graph)
  "Non-nil when GRAPH's open segment is empty or absent."
  (= 0 (org-glance--file-size (org-glance-graph--open-segment-path graph))))

(cl-defun org-glance-graph--segment-seqs (graph name)
  "Return the `seq' ordinals recorded in GRAPH's sealed segment basename NAME."
  (let (seqs)
    (org-glance-graph--scan-file
     graph (file-truename (f-join (org-glance-graph:meta-path graph) name))
     (lambda (r) (when-let* ((s (plist-get r :seq))) (push s seqs))))
    seqs))

(cl-defun org-glance-graph--heal (graph)
  "Recover GRAPH from an interrupted seal and re-derive session state.
With an empty open segment, adopt each unlisted seg-* newer than every listed
one whose `seq' ordinals no listed segment holds; compaction debris shares
them (invariant 1).  Reap other orphans; idempotent."
  (let* ((listed (org-glance-graph--sealed-segments graph))
         (listed-max (or (cl-loop for n in listed
                                  maximize (org-glance-graph--segment-generation n))
                         0))
         (open-empty (org-glance-graph--open-empty? graph))
         (adopt (and open-empty
                     (cl-loop for f in (org-glance-graph--segment-names graph)
                              when (and (not (member f listed))
                                        (> (org-glance-graph--segment-generation f) listed-max))
                              collect f))))
    (when adopt
      (let ((listed-seqs (make-hash-table :test 'eql)))
        (dolist (name listed)
          (dolist (s (org-glance-graph--segment-seqs graph name))
            (puthash s t listed-seqs)))
        (setq adopt (cl-loop for f in adopt
                             unless (cl-some (lambda (s) (gethash s listed-seqs))
                                             (org-glance-graph--segment-seqs graph f))
                             collect f))))
    (when adopt
      (org-glance-graph--write-manifest graph (append listed (sort adopt #'string<)))))
  (org-glance-graph--ensure-newline-terminated (org-glance-graph--open-segment-path graph))
  (let ((state (org-glance-graph--read-state graph)))
    (setf (org-glance-graph:seq graph) (plist-get state :max-seq))
    (org-glance-graph--gc-orphans graph)
    (org-glance-graph--cache-records graph (plist-get state :records))))

(defun org-glance-graph--compact-dead-content (graph id)
  "Remove ID's obsolete legacy data and occurrences in GRAPH.
Preserve the immutable event history."
  (when-let* ((dir (org-glance-graph:headline-data-path graph id)))
    (let ((inventory (org-glance-version:inventory dir)))
      (when (or (null inventory)
                (pcase (org-glance-version:current dir id)
                  (`(,version) (eq 'tombstone (org-glance-version:kind version)))))
        (org-glance-graph--purge-occurrences-in (f-join dir "occurrences"))
        (unless inventory
          (let ((legacy (f-join dir "data.org")))
            (when (file-regular-p legacy) (delete-file legacy)))
          (when (and (file-directory-p dir) (directory-empty-p dir))
            (delete-directory dir)))))))

(cl-defun org-glance-graph:compact (graph)
  "Merge all of GRAPH's segments into one, dropping superseded and dead records.
Retain immutable events and clean obsolete data.  Commit the MANIFEST before
emptying the open segment (invariant 2).  Leave an already compact store alone.
Return the live record count."
  (org-glance-graph--with-source-context
    (org-glance-graph--check-write-storage graph)
    (cl-check-type graph org-glance-graph)
    (let* ((sealed-names (org-glance-graph--sealed-segments graph))
           (open (org-glance-graph--open-segment-path graph))
           (open-empty (org-glance-graph--open-empty? graph))
           (fold (org-glance-graph--latest-records graph))
           (total (cdr fold))
           (committed nil))
      (let (emit dead-ids)
        (dolist (record (car fold))
          (if (plist-get record :tombstone)
              (push (plist-get record :id) dead-ids)
            (push record emit)))
        (setq emit (nreverse emit))
        (unless (and (<= (length sealed-names) 1) open-empty
                     (null dead-ids) (= total (length emit)))
          (let (new-names)
            (when emit
              (let* ((gen (org-glance-graph--next-generation graph))
                     (newseg (org-glance-graph--segment-path graph gen)))
                (org-glance--atomic-write
                 newseg (concat (s-join "\n" (mapcar #'json-serialize emit)) "\n") nil)
                (setq new-names (list (file-name-nondirectory newseg)))))
            ;; invariant 2: commit BEFORE truncating the open segment.
            (org-glance-graph--write-manifest graph new-names)
            (org-glance--atomic-write open "")
            (setq committed t)))
        (dolist (id dead-ids)
          (ignore-errors (org-glance-graph--compact-dead-content graph id)))
        (org-glance-graph--gc-orphans graph)
        (org-glance-graph--invalidate-cache graph)
        (when committed
          (org-glance-graph--notify-commit graph :structural))
        (length emit)))))

(cl-defun org-glance-graph:capture-buffer (&optional (buffer (current-buffer)))
  "Return a list of `org-glance-headline' parsed from BUFFER."
  (cl-check-type buffer buffer)
  (with-current-buffer buffer
    (let ((org-priority-regexp org-glance-headline--priority-regexp)
          (org-element-use-cache nil))
      (cl-loop for element in (org-element-map (org-element-parse-buffer 'headline)
                                               'headline #'identity)
               collect (org-glance-headline--from-element element)))))

(defun org-glance-graph--creation-stamp ()
  "Return now as an inactive org timestamp, glance's `[YYYY-MM-DD Dow HH:MM]'."
  (format-time-string "[%Y-%m-%d %a %H:%M]"))

(cl-defun org-glance-graph:capture (graph &optional (buffer (current-buffer)))
  "Ingest BUFFER into GRAPH and return GRAPH.
Stamp every headline lacking one with a fresh ORG_GLANCE_ID, likewise
ORG_GLANCE_CREATION_TIME, then add them all to GRAPH."
  (cl-check-type graph org-glance-graph)
  (with-current-buffer buffer
    (org-with-wide-buffer
     (org-glance-tag:normalize-buffer)
     (org-map-entries
      (lambda ()
        ;; Marker: the first put drifts point, so nil pom reads the NEXT entry.
        (let ((heading (point-marker)))
          (unless (org-entry-get heading "ORG_GLANCE_ID")
            (org-entry-put heading "ORG_GLANCE_ID" (org-glance-graph:make-id graph)))
          (unless (org-entry-get heading "ORG_GLANCE_CREATION_TIME")
            (org-entry-put heading "ORG_GLANCE_CREATION_TIME"
                           (org-glance-graph--creation-stamp)))
          (set-marker heading nil))))))
  (apply #'org-glance-graph:add graph (org-glance-graph:capture-buffer buffer)))

(provide 'org-glance-graph)
