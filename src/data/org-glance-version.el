;; -*- lexical-binding: t -*-

;;; org-glance-version.el --- Immutable headline version DAG

(require 'org-glance-session)
(require 'cl-lib)
(require 'f)
(require 'json)
(require 'org-glance-headline)
(require 'subr-x)
(require 'org-glance-storage)

(cl-defstruct (org-glance-version (:predicate org-glance-version?)
                                  (:conc-name org-glance-version:))
  schema headline id kind parents targets observed-leaves content-sha256
  created producer directory valid message-seal-sha256 source-path source-state)

(cl-defstruct (org-glance-version-observation
               (:conc-name org-glance-version-observation:))
  inventory history leaves payloads proof frontier directory legacy (reusable t)
  locations authority directories)

(defvar org-glance-version--exhaustive-revalidation nil
  "Whether maintenance revalidates every recorded family path.")

(defvar org-glance-version--observations nil
  "Family observations shared within one write operation.")

(defvar org-glance-version--payloads nil
  "Attribute-guarded payloads shared within one write operation.")

(defvar org-glance-version--inventories nil
  "Stamped event-directory inventories shared within one operation.")

(defvar org-glance-version--observed-paths nil
  "Read-time source stamps collected for the current family observation.")

(defvar org-glance-version--observed-symlink nil
  "Whether the current family observation read a symlink source.")

(defvar org-glance-version--observation-progress nil
  "Report phase, family ID, completed count, total count and current event.")

(defconst org-glance-version--archive-name "data.archive")
(defconst org-glance-version--purge-name "payload-purged.json")
(defconst org-glance-version--snapshot-copy-names
  (list "data.org" org-glance-version--archive-name))
(defconst org-glance-version--event-file-names
  (cons "meta.json" (append org-glance-version--snapshot-copy-names
                            (list org-glance-version--purge-name))))

(define-error 'org-glance-version-migration-pending "Legacy migration needs recovery")

(defconst org-glance-version--legacy-claim-prefix ".version-legacy-")

(defvar org-glance-version--recovering-legacy nil
  "Family directory whose pending migration the current writer is recovering.")

(defun org-glance-version--record-path (path attributes)
  "Record PATH's read-time ATTRIBUTES in the current observation."
  (when org-glance-version--observed-paths
    (puthash path attributes org-glance-version--observed-paths)))

(defun org-glance-version--record-current-path (path)
  "Record PATH's current stamp when an observation will be retained."
  (when org-glance-version--observed-paths
    (org-glance-version--record-path path (org-glance-version--payload-attributes-at path))))

(cl-defstruct org-glance-version--payload attributes contents text digest envelope)

(defun org-glance-version--make-payload (bytes attributes)
  "Decode exact BYTES and attach their digest and source ATTRIBUTES."
  (let ((contents (decode-coding-string bytes 'utf-8-unix))
        (text (decode-coding-string bytes 'utf-8)))
    (make-org-glance-version--payload
     :attributes attributes :contents contents
     :text (if (equal contents text) contents text)
     :digest (secure-hash 'sha256 bytes))))

(defun org-glance-version--payload-stamp (attributes)
  "Return the identity and mutation stamp from ATTRIBUTES, or nil if absent."
  (when attributes
    (list (file-attribute-size attributes)
          (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes)
          (file-attribute-inode-number attributes)
          (file-attribute-device-number attributes))))

(defun org-glance-version--payload-attributes-at (path)
  "Return PATH's stamp and mark a symlink source as non-reusable."
  (let ((attributes (file-attributes path)))
    (if (stringp (file-attribute-type attributes))
        (progn
          (when org-glance-version--observed-paths
            (setq org-glance-version--observed-symlink t))
          nil)
      (org-glance-version--payload-stamp attributes))))

(defun org-glance-version--observation-key (directory headline)
  "Return DIRECTORY and HEADLINE's operation-local observation key."
  (cons (file-name-as-directory (expand-file-name directory)) headline))

(defun org-glance-version--invalidate-observation (directory headline)
  "Forget DIRECTORY and HEADLINE's observation after mutation."
  (when org-glance-version--observations
    (remhash (org-glance-version--observation-key directory headline)
             org-glance-version--observations)))

(defun org-glance-version--read-payload (path)
  "Return PATH's digest and decoded text; signal on a changing read."
  (let* ((attributes (org-glance-version--payload-attributes-at path))
         (held (and org-glance-version--payloads
                    (gethash path org-glance-version--payloads))))
    (if (and attributes held
             (equal attributes (org-glance-version--payload-attributes held)))
        (progn (org-glance-version--record-path path attributes) held)
      (let* ((bytes (f-read-bytes path))
             (payload (org-glance-version--make-payload bytes attributes)))
        (when (and attributes
                   (not (equal attributes (org-glance-version--payload-attributes-at path))))
          (error "Snapshot changed while reading %s" path))
        (org-glance-version--record-path path attributes)
        (when (and attributes org-glance-version--payloads)
          (puthash path payload org-glance-version--payloads))
        payload))))

(defun org-glance-version--observation-current-p (observation &optional exhaustive)
  "Return non-nil when OBSERVATION's frontier stamps still agree.
With EXHAUSTIVE, compare every recorded source stamp."
  (and (org-glance-version-observation:reusable observation)
       (let ((proof
              (if (or exhaustive (org-glance-version-observation:locations observation))
                  (org-glance-version-observation:proof observation)
                (or (org-glance-version-observation:frontier observation)
                    (setf (org-glance-version-observation:frontier observation)
                          (org-glance-version--frontier-proof observation))))))
         (and proof
              (cl-loop for path being the hash-keys of proof
                       using (hash-values stamp)
                       always (let ((attributes (file-attributes path)))
                                (and (not (stringp (file-attribute-type attributes)))
                                     (equal stamp
                                            (org-glance-version--payload-stamp attributes)))))))))

(defun org-glance-version--frontier-proof (observation)
  "Return OBSERVATION's recorded root, legacy and structural leaf stamps."
  (let* ((proof (org-glance-version-observation:proof observation))
         (frontier (make-hash-table :test #'equal))
         (directory (org-glance-version-observation:directory observation)))
    (when proof
      (dolist (path (list (f-join directory "versions")
                         (f-join directory "data.org")))
        (puthash path (gethash path proof) frontier))
      (dolist (version (org-glance-version-observation:leaves observation))
        (let ((dir (org-glance-version:directory version)))
          (dolist (path (list (or (org-glance-version:source-path version)
                                 (f-join dir "data.org"))
                              (f-join dir "meta.json")))
            (puthash path (gethash path proof) frontier))))
      frontier)))

(cl-defun org-glance-version:path (headline-dir version-id)
  "Return VERSION-ID's immutable directory below HEADLINE-DIR."
  (f-join headline-dir "versions" version-id))

(cl-defun org-glance-version:data-file (headline-dir version-id)
  "Return VERSION-ID's snapshot file below HEADLINE-DIR."
  (f-join (org-glance-version:path headline-dir version-id) "data.org"))

(defun org-glance-version--snapshot-source (directory)
  "Return DIRECTORY's authoritative Snapshot path, including an intentional purge."
  (let ((active (f-join directory "data.org"))
        (archive (f-join directory org-glance-version--archive-name))
        (purge (f-join directory org-glance-version--purge-name)))
    (dolist (path (list active archive purge))
      (org-glance-version--record-current-path path))
    (cond
     ((or (file-exists-p purge) (file-symlink-p purge)) purge)
     ((or (file-exists-p active) (file-symlink-p active)) active)
     ((or (file-exists-p archive) (file-symlink-p archive)) archive)
     (t active))))

(defun org-glance-version:resolve-source-path (path)
  "Resolve recorded event PATH to its current Snapshot source or purge receipt.
Return a legacy source path as given."
  (if (org-glance-version:file-p path)
      (org-glance-version--snapshot-source (file-name-directory path))
    path))

(defun org-glance-version:purge-file-p (path)
  "Return non-nil if PATH names a Snapshot purge receipt."
  (equal (file-name-nondirectory path) org-glance-version--purge-name))

(defun org-glance-version--purge-state (version path)
  "Return the purge observation for VERSION at PATH."
  (if (and (eq (org-glance-version:kind version) 'snapshot)
           (not (file-symlink-p path))
           (condition-case nil
               (let ((marker (json-parse-string
                              (org-glance-version--payload-contents
                               (org-glance-version--read-payload path))
                              :object-type 'plist)))
                 (and (= (length marker) 6)
                      (equal (plist-get marker :version) 1)
                      (equal (plist-get marker :id) (org-glance-version:id version))
                      (equal (plist-get marker :contentSha256)
                             (org-glance-version:content-sha256 version))))
             (error nil)))
      "purged"
    "unparseable"))

(cl-defun org-glance-version:legacy-id (headline digest)
  "Return HEADLINE and DIGEST's deterministic UUIDv5 migration id."
  (let* ((namespace (apply #'unibyte-string
                           '(#x6b #xa7 #xb8 #x10 #x9d #xad #x11 #xd1
                             #x80 #xb4 #x00 #xc0 #x4f #xd4 #x30 #xc8)))
         (hex (secure-hash 'sha1
                           (concat namespace (encode-coding-string headline 'utf-8)
                                   "\0" (encode-coding-string digest 'utf-8))))
         (bytes (substring hex 0 32)))
    (org-glance-version--uuid (org-glance-version--stamp bytes ?5))))

(cl-defun org-glance-version--uuid-v7 ()
  "Return a UUIDv7 string."
  (let* ((millis (floor (* 1000 (float-time))))
         (time-hex (format "%012x" millis))
         (random-hex (apply #'concat
                            (cl-loop repeat 10 collect (format "%02x" (random 256))))))
    (org-glance-version--uuid
     (org-glance-version--stamp (concat time-hex random-hex) ?7))))

(cl-defun org-glance-version--stamp (hex version)
  "Set UUID VERSION and variant bits in the first 32 characters of HEX."
  (let ((out (copy-sequence (substring hex 0 32))))
    (aset out 12 version)
    (aset out 16 (aref "89ab" (% (string-to-number (substring out 16 17) 16) 4)))
    out))

(cl-defun org-glance-version--uuid (hex)
  "Format 32 hexadecimal characters HEX as a UUID."
  (format "%s-%s-%s-%s-%s" (substring hex 0 8) (substring hex 8 12)
          (substring hex 12 16) (substring hex 16 20) (substring hex 20 32)))

(cl-defun org-glance-version--plist (version)
  "Return VERSION's portable metadata plist."
  (if (= 2 (org-glance-version:schema version))
      (append
       (list :version 2
            :event (pcase (org-glance-version:kind version)
                     ('snapshot "snapshot-published")
                     ('tombstone "tombstone-published"))
            :headline (org-glance-version:headline version)
            :id (org-glance-version:id version)
            :parents (apply #'vector (org-glance-version:parents version))
            :contentSha256 (org-glance-version:content-sha256 version)
            :created (org-glance-version:created version)
            :producer (org-glance-version:producer version))
       (when-let* ((seal (org-glance-version:message-seal-sha256 version)))
         (list :messageSealSha256 seal)))
    (list :version 1
          :headline (org-glance-version:headline version)
          :id (org-glance-version:id version)
          :kind (symbol-name (org-glance-version:kind version))
          :parents (apply #'vector (org-glance-version:parents version))
          :contentSha256 (org-glance-version:content-sha256 version)
          :created (org-glance-version:created version)
          :producer (org-glance-version:producer version))))

(cl-defun org-glance-version--valid-content-p (version payload)
  "Return non-nil when VERSION's payload agrees with its envelope."
  (condition-case nil
      (let* ((kind (org-glance-version:kind version))
            (digest (org-glance-version:content-sha256 version))
            (present (car payload))
            (contents (cdr payload)))
        (cond
         ((eq kind 'tombstone) (and (null digest) (not present)))
         ((eq kind 'rejection) (and (null digest) (not present)))
         ((eq kind 'snapshot)
          (and digest present contents
               (equal digest (secure-hash 'sha256 contents))))
         (t nil)))
    (error nil)))

(cl-defun org-glance-version--distinct-p (values)
  (= (length values) (length (delete-dups (copy-sequence values)))))

(cl-defun org-glance-version--strings-p (values)
  (and (listp values) (cl-every #'stringp values)))

(cl-defun org-glance-version--version-event-p (version)
  (memq (org-glance-version:kind version) '(snapshot tombstone)))

(cl-defun org-glance-version--candidate (dir headline raw)
  "Decode structurally local RAW metadata at DIR for HEADLINE."
  (when (and (listp raw) (integerp (plist-get raw :version))
             (> (plist-get raw :version) 2))
    (org-glance-storage:require-version 'headline-event (plist-get raw :version)))
  (condition-case nil
      (let* ((schema (plist-get raw :version))
             (id (plist-get raw :id))
             (kind-name (if (= schema 1)
                            (plist-get raw :kind)
                          (plist-get raw :event)))
             (kind (pcase kind-name
                     ((or "snapshot" "snapshot-published") 'snapshot)
                     ((or "tombstone" "tombstone-published") 'tombstone)
                     ("leaves-rejected" 'rejection)))
             (parents (if (eq kind 'rejection) nil (plist-get raw :parents)))
             (targets (and (eq kind 'rejection) (plist-get raw :targets)))
             (observed (and (eq kind 'rejection)
                            (plist-get raw :observedLeaves)))
             (digest (plist-get raw :contentSha256))
             (version (make-org-glance-version
                       :schema schema :headline headline :id id :kind kind
                       :parents parents :targets targets :observed-leaves observed
                       :content-sha256 digest :created (plist-get raw :created)
                       :producer (plist-get raw :producer) :directory dir
                       :message-seal-sha256
                       (when (plist-member raw :messageSealSha256)
                         (or (plist-get raw :messageSealSha256) :invalid)))))
        (when (and (memq schema '(1 2)) kind (stringp id) (stringp headline)
                   (equal headline (plist-get raw :headline))
                   (equal (f-filename dir) id)
                   (stringp (org-glance-version:created version))
                   (stringp (org-glance-version:producer version))
                   (org-glance-version--strings-p parents)
                   (org-glance-version--distinct-p parents)
                   (not (member id parents))
                   (pcase kind
                     ('snapshot (stringp digest))
                     ('tombstone (null digest))
                     ('rejection
                      (and (= schema 2) (null digest)
                           (org-glance-version--strings-p targets)
                           (org-glance-version--strings-p observed)
                           (org-glance-version--distinct-p targets)
                           (org-glance-version--distinct-p observed)
                           (cl-every (lambda (target) (member target observed)) targets)
                           (cl-some (lambda (leaf) (not (member leaf targets)))
                                    observed)))))
          version))
    (error nil)))

(cl-defun org-glance-version:prepare
    (headline-dir headline &key parents producer kind contents)
  "Allocate a KIND event for HEADLINE below HEADLINE-DIR without writing.
Capture PARENTS, PRODUCER and CONTENTS' digest in the returned envelope."
  (let* ((id (org-glance-version--uuid-v7))
         (final (org-glance-version:path headline-dir id))
         (created (format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))
         (version (make-org-glance-version
                   :schema 2 :headline headline :id id :kind kind
                   :parents (sort (copy-sequence parents) #'string<)
                   :content-sha256 (and contents (secure-hash 'sha256 contents))
                   :created created :producer producer :directory final :valid t)))
    version))

(cl-defun org-glance-version--write
    (headline-dir headline parents producer kind contents observation digest)
  "Create one immutable KIND version, optionally holding CONTENTS."
  (org-glance-version--publish
   (org-glance-version:prepare headline-dir headline :parents parents
                              :producer producer :kind kind :contents contents)
   contents observation digest))

(defvar org-glance-version--publication-hook nil
  "Function called with each immutable event publication phase.")

(cl-defun org-glance-version--publication-point (phase)
  (when org-glance-version--publication-hook
    (funcall org-glance-version--publication-hook phase)))

(defun org-glance-version--message-family-seal (observation)
  "Return OBSERVATION's trusted Message seal, or refuse damaged seals."
  (let (expected)
    (dolist (entry (org-glance-version-observation:history observation))
      (when-let* ((seal (org-glance-version:message-seal-sha256 entry)))
        (unless (and (= (org-glance-version:schema entry) 2)
                     (eq (org-glance-version:kind entry) 'snapshot)
                     (stringp seal)
                     (let ((case-fold-search nil))
                       (string-match-p (rx string-start (= 64 (in "0-9a-f")) string-end)
                                       seal))
                     (or (null expected) (equal expected seal)))
          (user-error "Message History contains an invalid or conflicting seal"))
        (setq expected seal)))
    expected))

(defun org-glance-version--message-digest (contents)
  "Hash the protected heading and exact drawer and body in CONTENTS."
  (org-glance-headline:with-contents contents
    (unless (and (looking-at-p (rx "* "))
                 (save-excursion
                   (and (search-forward "\n" nil t)
                        (not (re-search-forward (rx line-start "* ") nil t)))))
      (user-error "Cannot read one Message Headline to verify its seal"))
    (let ((title (org-get-heading t t))
          (body (buffer-substring-no-properties (1+ (line-end-position)) (point-max))))
      (secure-hash 'sha256 (encode-coding-string (concat "* " title "\n" body) 'utf-8-unix)))))

(cl-defun org-glance-version--publish (version contents &optional observation digest)
  "Publish VERSION atomically, optionally storing CONTENTS."
  (org-glance-session:require-path (org-glance-version:directory version))
  (let* ((final (org-glance-version:directory version))
         (parent (f-parent final))
         (observed (or observation
                       (org-glance-version:observe
                        (f-parent parent) (org-glance-version:headline version))))
         (seal (org-glance-version--message-family-seal observed)))
    (when seal
      (let* ((digest (or digest #'org-glance-version--message-digest))
             (history (org-glance-version-observation:history observed))
             (leaves (org-glance-version-observation:leaves observed))
             (payloads (org-glance-version-observation:payloads observed)))
        (unless (and contents (eq 'snapshot (org-glance-version:kind version))
                     (= 2 (org-glance-version:schema version))
                     (equal seal (funcall digest contents))
                     (cl-every
                      (lambda (candidate)
                        (or (org-glance-version:message-seal-sha256 candidate)
                            (when-let* ((source (cdr (gethash (org-glance-version:id candidate)
                                                             payloads))))
                              (and (org-glance-version:valid candidate)
                                   (equal seal (funcall digest source))))))
                      (org-glance-version:candidates history :leaves leaves)))
          (user-error "This Message is sealed; capture a correction instead")))
      (setf (org-glance-version:message-seal-sha256 version) seal))
    (f-mkdir-full-path parent)
    (let ((temp (make-temp-file (f-join parent ".version-") t)) payload envelope-payload)
      (unwind-protect
          (progn
            (org-glance-version--publication-point 'before-temp-write)
            (when contents
              (let ((coding-system-for-write 'utf-8-unix))
                (write-region contents nil (f-join temp "data.org") nil 'silent))
              (when org-glance-version--payloads
                (let ((bytes (encode-coding-string contents 'utf-8-unix)))
                  (setq payload
                        (org-glance-version--make-payload
                         bytes (org-glance-version--payload-attributes-at
                                (f-join temp "data.org")))))))
            (org-glance-version--publication-point 'after-payload-write)
            (let ((coding-system-for-write 'utf-8-unix)
                  (envelope (concat (json-serialize (org-glance-version--plist version)) "\n")))
              (write-region envelope nil (f-join temp "meta.json") nil 'silent)
              (when org-glance-version--payloads
                (setq envelope-payload
                      (org-glance-version--make-payload
                       (encode-coding-string envelope 'utf-8-unix)
                       (org-glance-version--payload-attributes-at (f-join temp "meta.json"))))))
            (org-glance-version--publication-point 'after-envelope-write)
            (rename-file temp final)
            (org-glance-version--invalidate-observation
             (f-parent parent) (org-glance-version:headline version))
            (dolist (entry (list (cons "data.org" payload) (cons "meta.json" envelope-payload)))
              (let ((file (f-join final (car entry))) (source (cdr entry)))
                (when (and source (org-glance-version--payload-attributes source)
                           (equal (org-glance-version--payload-attributes source)
                                  (org-glance-version--payload-attributes-at file)))
                  (puthash file source org-glance-version--payloads))))
            (org-glance-version--publication-point 'after-final-rename)
            (setq temp nil))
        (when (and temp (f-exists? temp)) (delete-directory temp t))))
    version))

(cl-defun org-glance-version:write-snapshot
    (headline-dir headline parents producer contents &optional _depth observation digest)
  "Create a snapshot version below HEADLINE-DIR."
  (org-glance-version--write
   headline-dir headline parents producer 'snapshot contents observation digest))

(cl-defun org-glance-version:write-tombstone
    (headline-dir headline parents producer &optional _depth observation)
  "Create a tombstone version below HEADLINE-DIR."
  (org-glance-version--write
   headline-dir headline parents producer 'tombstone nil observation nil))

(cl-defun org-glance-version:read (headline-dir headline)
  "Read HEADLINE's valid version metadata below HEADLINE-DIR."
  (cl-remove-if-not
   (lambda (version)
     (and (org-glance-version--version-event-p version)
          (org-glance-version:valid version)))
   (org-glance-version:history headline-dir headline)))

(cl-defun org-glance-version:history (headline-dir headline)
  "Read HEADLINE's identifiable version history below HEADLINE-DIR.
Each returned node carries payload integrity in its `valid' slot."
  (copy-sequence
   (org-glance-version-observation:history
    (org-glance-version:observe headline-dir headline))))

(cl-defun org-glance-version:observe
    (headline-dir headline &optional (inventory nil inventory-supplied-p)
                  (exhaustive org-glance-version--exhaustive-revalidation))
  "Observe HEADLINE in HEADLINE-DIR with optional INVENTORY.
Reuse a current operation snapshot; treat its returned contents as immutable.
With EXHAUSTIVE, revalidate every source, including historical versions."
  (let* ((key (org-glance-version--observation-key headline-dir headline))
         (held (and org-glance-version--observations
                    (gethash key org-glance-version--observations))))
    (if (and held (org-glance-version--observation-current-p held exhaustive)
             (or (not inventory-supplied-p)
                 (equal inventory (org-glance-version-observation:inventory held))))
        held
      (let* ((org-glance-version--observed-paths
              (and org-glance-version--observations (make-hash-table :test #'equal)))
             (org-glance-version--observed-symlink nil)
             (root (f-join headline-dir "versions"))
             (_ (org-glance-version--record-current-path root))
             (inventory (if inventory-supplied-p
                            inventory
                          (org-glance-version:inventory headline-dir)))
             (directories (mapcar (lambda (event) (f-join root event)) inventory))
             (observation (org-glance-version--observe-directories
                           headline-dir headline inventory directories)))
        (setf (org-glance-version-observation:proof observation)
              org-glance-version--observed-paths
              (org-glance-version-observation:directory observation) headline-dir
              (org-glance-version-observation:reusable observation)
              (not org-glance-version--observed-symlink))
        (when org-glance-version--observations
          (puthash key observation org-glance-version--observations))
        observation))))

(cl-defun org-glance-version:inventory (headline-dir)
  "Return HEADLINE-DIR's published immutable event-directory names."
  (let* ((root (f-join headline-dir "versions"))
         (cache (and (not (equal org-glance-version--recovering-legacy headline-dir))
                     org-glance-version--inventories))
         (stamp (and cache (org-glance-storage--record-stamp root)))
         (held (and stamp (gethash root cache))))
    (if (and held (equal stamp (car held))) (cdr held)
      (let ((inventory (org-glance-version--scan-inventory headline-dir root)))
        (when stamp
          (unless (equal stamp (org-glance-storage--record-stamp root))
            (user-error "Headline inventory changed while reading %s" headline-dir))
          (puthash root (cons stamp inventory) cache))
        inventory))))

(defun org-glance-version--split-closed-p (history)
  "Check every event reference and parent edge in split HISTORY."
  (let ((versions (make-hash-table :test #'equal))
        (children (make-hash-table :test #'equal))
        roots)
    (dolist (version history)
      (when (org-glance-version--version-event-p version)
        (let ((id (org-glance-version:id version))
              (parents (org-glance-version:parents version)))
          (puthash id (length parents) versions)
          (if parents
              (dolist (parent parents) (push id (gethash parent children)))
            (push id roots)))))
    (and (cl-every (lambda (version)
                     (cl-every (lambda (id) (gethash id versions))
                               (append (org-glance-version:parents version)
                                       (org-glance-version:targets version)
                                       (org-glance-version:observed-leaves version))))
                   history)
         (progn
           (while roots
             (let ((id (pop roots)))
               (dolist (child (gethash id children))
                 (when (zerop (cl-decf (gethash child versions)))
                   (push child roots)))
               (remhash id versions)))
           (zerop (hash-table-count versions))))))

(defun org-glance-version--split-event-safe-p (directory)
  "Record DIRECTORY and check that its event files are direct and regular."
  (org-glance-version--record-current-path directory)
  (and (not (file-symlink-p directory)) (file-directory-p directory)
       (cl-every
        (lambda (name)
          (let ((path (f-join directory name)))
            (org-glance-version--record-current-path path)
            (and (not (file-symlink-p path))
                 (or (file-regular-p path)
                     (and (not (equal name "meta.json")) (not (file-exists-p path)))))))
        org-glance-version--event-file-names)))

(defun org-glance-version--split-copies-match-p (version)
  "Check every present Snapshot copy of VERSION against its envelope."
  (or (not (eq 'snapshot (org-glance-version:kind version)))
      (cl-every (lambda (name)
                  (let ((path (f-join (org-glance-version:directory version) name)))
                    (or (equal path (org-glance-version:source-path version))
                        (not (file-exists-p path))
                        (and (not (file-symlink-p path))
                             (file-regular-p path)
                             (equal (org-glance-version:content-sha256 version)
                                    (org-glance-version--payload-digest
                                     (org-glance-version--read-payload path)))))))
                org-glance-version--snapshot-copy-names)))

(defun org-glance-version--split-payload-readable-p (version payloads)
  "Check that VERSION's bytes in PAYLOADS parse as a stored Headline."
  (or (not (eq 'snapshot (org-glance-version:kind version)))
      (ignore-errors
        (org-glance-headline--from-string
         (cdr (gethash (org-glance-version:id version) payloads))))))

(defun org-glance-version:observe-split (root directories headline)
  "Verify HEADLINE's immutable history across DIRECTORIES below ROOT.
Return its exact event locations and exhaustive proof.  Refuse any uncertainty."
  (let* ((key (list root directories headline))
         (held (and org-glance-version--observations
                    (gethash key org-glance-version--observations))))
    (if (and held (org-glance-version--observation-current-p held t))
        held
      (let ((org-glance-version--observed-paths (make-hash-table :test #'equal))
            (org-glance-version--observed-symlink nil)
            (org-glance-version--inventories nil)
            (seen (make-hash-table :test #'equal))
            locations)
        (org-glance-version--record-current-path root)
        (dolist (directory directories)
          (let ((versions (f-join directory "versions"))
                (legacy (f-join directory "data.org"))
                (parent (directory-file-name (file-name-directory directory))))
            (dolist (path (list parent directory versions legacy))
              (org-glance-version--record-current-path path))
            (unless (and (string-prefix-p (file-name-as-directory root) directory)
                         (equal versions (file-truename versions))
                         (file-accessible-directory-p versions)
                         (not (or (file-exists-p legacy) (file-symlink-p legacy)))
                         (cl-notany #'file-symlink-p
                                    (directory-files versions t directory-files-no-dot-files-regexp t)))
              (user-error "Unsafe split family location for headline %s: %s" headline directory))
            (let ((events (org-glance-version:inventory directory)))
              (unless events
                (user-error "No events at split family location for headline %s: %s" headline directory))
              (dolist (event events)
                (let ((path (expand-file-name (concat "./" event) versions)))
                  (unless (and (not (gethash event seen))
                               (org-glance-version--split-event-safe-p path))
                    (user-error "Invalid split family event for headline %s: %s" headline path))
                  (puthash event t seen)
                  (push (cons event path) locations))))))
        (setq locations (sort locations (lambda (a b) (string< (car a) (car b)))))
        (let* ((preflight (copy-hash-table org-glance-version--observed-paths))
               (first (car directories))
               (org-glance-version--recovering-legacy first)
               (observation (org-glance-version--observe-directories
                             first headline (mapcar #'car locations) (mapcar #'cdr locations)))
               (history (org-glance-version-observation:history observation)))
          (setf (org-glance-version-observation:directory observation) first
                (org-glance-version-observation:locations observation) locations
                (org-glance-version-observation:authority observation) root
                (org-glance-version-observation:directories observation) directories
                (org-glance-version-observation:proof observation) org-glance-version--observed-paths
                (org-glance-version-observation:reusable observation) (not org-glance-version--observed-symlink))
          (unless (and (= (length history) (length locations))
                       (cl-every #'org-glance-version:valid history)
                       (cl-every #'org-glance-version--split-copies-match-p history)
                       (cl-every (lambda (entry)
                                   (org-glance-version--split-payload-readable-p
                                    entry (org-glance-version-observation:payloads observation)))
                                 history)
                       (org-glance-version--split-closed-p history)
                       (cl-loop for path being the hash-keys of preflight
                                using (hash-values stamp)
                                always (equal stamp (gethash path org-glance-version--observed-paths)))
                       (org-glance-version--observation-current-p observation t))
            (user-error "Incomplete or damaged split family history for headline %s" headline))
          (when org-glance-version--observations
            (puthash key observation org-glance-version--observations))
          observation)))))

(defun org-glance-version--scan-inventory (headline-dir root)
  "List published immutable events of HEADLINE-DIR below ROOT."
  (let* ((parent (file-name-directory (directory-file-name (expand-file-name headline-dir))))
         (shared (equal (file-name-nondirectory (directory-file-name parent)) "data")))
    (when (f-directory? root)
      (sort
       (mapcar #'file-name-nondirectory
               (cl-remove-if
                (lambda (path)
                  (let ((name (file-name-nondirectory path)))
                    (when (and (not (equal org-glance-version--recovering-legacy
                                           headline-dir))
                               (org-glance-version--legacy-claim-p path))
                      (signal 'org-glance-version-migration-pending (list headline-dir)))
                    (or (file-symlink-p path)
                        (string-prefix-p ".version-" name)
                        (string-suffix-p ".tmp" name)
                        (and shared
                             (not (string-match-p
                                   (rx string-start (= 8 hex) "-" (= 4 hex) "-"
                                       (= 4 hex) "-" (= 4 hex) "-" (= 12 hex) string-end)
                                   name))
                             (not (file-regular-p (f-join path "meta.json")))
                             (not (file-regular-p (f-join path "data.org")))))))
                (f-directories root)))
       #'string<))))

(defun org-glance-version--stored-envelope (directory)
  "Read and validate the event envelope in DIRECTORY without its payload."
  (when-let* ((payload (condition-case nil
                         (org-glance-version--read-payload (f-join directory "meta.json"))
                       (error nil))))
    (cdr (or (org-glance-version--payload-envelope payload)
             (setf (org-glance-version--payload-envelope payload)
                   (cons t
                         (when-let* ((raw (condition-case nil
                                              (json-parse-string
                                               (org-glance-version--payload-text payload)
                                               :object-type 'plist :array-type 'list
                                               :null-object nil :false-object nil)
                                            (error nil))))
                           (org-glance-version--candidate
                            directory (and (listp raw) (plist-get raw :headline))
                            raw))))))))

(defun org-glance-version--read-candidate (dir headline payload)
  "Read DIR's event for exact HEADLINE and verify it against PAYLOAD."
  (when-let* ((envelope (org-glance-version--stored-envelope dir))
              ((equal headline (org-glance-version:headline envelope)))
              (version (copy-org-glance-version envelope)))
    (setf (org-glance-version:valid version)
          (org-glance-version--valid-content-p version payload))
    version))

(cl-defun org-glance-version--observe-directories
    (headline-dir headline inventory directories)
  (let* ((root (f-join headline-dir "versions"))
         (payloads (make-hash-table :test #'equal))
         (total (and org-glance-version--observation-progress (length directories)))
         (candidates
          (when (f-directory? root)
            (cl-loop for dir in (sort directories #'string<)
                     for completed from 1
                     for meta = (f-join dir "meta.json")
                     for data = (org-glance-version--snapshot-source dir)
                     for purge = (org-glance-version:purge-file-p data)
                     do (org-glance-version--record-current-path meta)
                     for payload = (condition-case nil
                                       (if (and (not purge) (f-file? data))
                                           (cons t (org-glance-version--payload-contents
                                                    (org-glance-version--read-payload data)))
                                         (cons nil nil))
                                     (error (cons t nil)))
                     do (puthash (file-name-nondirectory dir) payload payloads)
                     when total
                     do (funcall org-glance-version--observation-progress
                                 "reading Snapshots for" headline completed total
                                 (file-name-nondirectory dir))
                     when (f-exists? meta)
                     for candidate = (org-glance-version--read-candidate dir headline payload)
                     when candidate
                     collect (progn
                               (setf (org-glance-version:source-path candidate) data)
                               (when purge
                                 (setf (org-glance-version:valid candidate) nil
                                       (org-glance-version:source-state candidate)
                                       (org-glance-version--purge-state candidate data)))
                               candidate))))
         (versions (cl-remove-if-not #'org-glance-version--version-event-p
                                     candidates))
         (known (mapcar #'org-glance-version:id versions))
         (changed t)
         stored
         (legacy (unless (equal org-glance-version--recovering-legacy headline-dir)
                   (org-glance-version--record-current-path (f-join headline-dir "data.org"))
                   (org-glance-version--legacy headline-dir headline))))
    (while changed
      (let ((closed
             (cl-remove-if
              (lambda (version)
                (and (= 2 (org-glance-version:schema version))
                     (cl-some (lambda (parent) (not (member parent known)))
                              (org-glance-version:parents version))))
              versions)))
        (setq changed (/= (length closed) (length versions))
              versions closed
              known (mapcar #'org-glance-version:id versions))))
    (setq stored
          (cl-remove-if
           (lambda (event)
             (and (eq 'rejection (org-glance-version:kind event))
                  (cl-some (lambda (ref) (not (member ref known)))
                           (append (org-glance-version:targets event)
                                   (org-glance-version:observed-leaves event)))))
           candidates))
    (setq stored
          (cl-remove-if
           (lambda (event)
             (and (org-glance-version--version-event-p event)
                  (not (member (org-glance-version:id event) known))))
           stored))
    (let ((history
           (if (and legacy
                    (not (cl-find (org-glance-version:id legacy) stored
                                  :key #'org-glance-version:id :test #'equal)))
               (cons legacy stored)
             stored)))
      (make-org-glance-version-observation
       :inventory inventory :payloads payloads :history history :legacy legacy
       :leaves (org-glance-version:leaves history)))))

(defun org-glance-version--legacy-root (headline-dir headline payload)
  "Return HEADLINE's legacy root in HEADLINE-DIR for PAYLOAD."
  (let ((digest (org-glance-version--payload-digest payload)))
    (make-org-glance-version
     :schema 1 :headline headline
     :id (org-glance-version:legacy-id headline digest)
     :kind 'snapshot :parents nil :content-sha256 digest
     :created "1970-01-01T00:00:00Z" :producer "legacy"
     :directory headline-dir :valid t)))

(cl-defun org-glance-version--legacy (headline-dir headline)
  "Return HEADLINE's implicit legacy root below HEADLINE-DIR."
  (let ((data (f-join headline-dir "data.org")))
    (when (f-file? data)
      (condition-case nil
          (org-glance-version--legacy-root
           headline-dir headline (org-glance-version--read-payload data))
        (error nil)))))

(defun org-glance-version--legacy-claim-p (directory)
  "Recognize DIRECTORY containing an unfinished legacy migration."
  (and (string-prefix-p org-glance-version--legacy-claim-prefix
                        (file-name-nondirectory directory))
       (or (file-symlink-p directory)
           (let ((data (f-join directory "data.org")))
             (or (file-exists-p data) (file-symlink-p data))))))

(defun org-glance-version--claim-legacy (data root)
  "Move DATA atomically to an exclusive migration directory below ROOT."
  (make-directory root t)
  (let ((claim (make-temp-file (f-join root org-glance-version--legacy-claim-prefix) t)))
    (unwind-protect
        (progn
          (rename-file data (f-join claim "data.org"))
          claim)
      (unless (org-glance-version--legacy-claim-p claim)
        (ignore-errors (delete-directory claim))))))

(defun org-glance-version--check-migration (version)
  "Verify an existing migration VERSION before retiring its claim."
  (let* ((directory (org-glance-version:directory version))
         (data (org-glance-version--snapshot-source directory))
         (meta (f-join directory "meta.json")))
    (when (org-glance-version:purge-file-p data)
      (user-error "Migration root has a purge receipt: %s" directory))
    (unless (and (not (file-symlink-p directory))
                 (not (file-symlink-p data))
                 (not (file-symlink-p meta))
                 (equal (org-glance-version:content-sha256 version)
                        (org-glance-version--payload-digest
                         (org-glance-version--read-payload data)))
                 (equal (concat (json-serialize (org-glance-version--plist version)) "\n")
                        (org-glance-version--payload-contents
                         (org-glance-version--read-payload meta))))
      (error "Invalid migration root already exists: %s" directory))))

(defun org-glance-version--migration-observation (directory headline)
  "Observe HEADLINE's published history in DIRECTORY during migration."
  (let ((org-glance-version--recovering-legacy directory)
        (org-glance-version--observations nil))
    (org-glance-version:observe directory headline)))

(defun org-glance-version--restore-legacy-claim (directory claim)
  "Restore CLAIM to DIRECTORY's vacant legacy name."
  (let ((path (f-join claim "data.org"))
        (target (f-join directory "data.org")))
    (when (and (not (file-symlink-p claim)) (not (file-symlink-p path))
               (file-regular-p path)
               (condition-case nil
                   (progn (add-name-to-file path target) t)
                 (file-already-exists
                  (and (not (file-symlink-p target)) (file-equal-p path target)))))
      (delete-file path)
      (delete-directory claim))))

(defconst org-glance-version:save-refused-format "Headline %s changed; save refused")

(cl-defun org-glance-version--publish-legacy-claim
    (directory headline claim &key expected-digest)
  "Publish HEADLINE's CLAIM in DIRECTORY, then retire it.
Refuse publication if CLAIM differs from EXPECTED-DIGEST when supplied."
  (let ((path (f-join claim "data.org")))
    (unless (and (not (file-symlink-p claim)) (not (file-symlink-p path))
                 (file-regular-p path))
      (error "Unsafe legacy migration claim: %s" path))
    (let* ((payload (org-glance-version--read-payload path))
           (contents (org-glance-version--payload-contents payload))
           (version (org-glance-version--legacy-root directory headline payload))
           (final (org-glance-version:path directory (org-glance-version:id version))))
      (when (and expected-digest
                 (not (equal expected-digest (org-glance-version--payload-digest payload))))
        (org-glance-version--restore-legacy-claim directory claim)
        (user-error org-glance-version:save-refused-format headline))
      (setf (org-glance-version:producer version) "migration"
            (org-glance-version:directory version) final)
      (unless (equal (org-glance-version:content-sha256 version)
                     (secure-hash 'sha256 (encode-coding-string contents 'utf-8-unix)))
        (error "Cannot preserve exact legacy bytes: %s" path))
      (unless (file-exists-p final)
        (condition-case err
            (org-glance-version--publish
             version contents
             (org-glance-version--migration-observation directory headline))
          (file-already-exists nil)
          (user-error
           (org-glance-version--restore-legacy-claim directory claim)
           (signal (car err) (cdr err)))))
      (condition-case err
          (org-glance-version--check-migration version)
        (user-error
         (org-glance-version--restore-legacy-claim directory claim)
         (signal (car err) (cdr err))))
      (unless (equal (org-glance-version--payload-attributes payload)
                     (org-glance-version--payload-attributes-at path))
        (error "Legacy migration claim changed: %s" path))
      (delete-file path)
      (delete-directory claim)
      (org-glance-version--invalidate-observation directory headline)
      version)))

(defconst org-glance-version--unsafe-migration-path-format
  "Unsafe legacy migration path: %s")

(defun org-glance-version--legacy-claims (root)
  "Return the pending legacy claim directories under event ROOT."
  (when (file-directory-p root)
    (cl-remove-if-not
     #'org-glance-version--legacy-claim-p
     (directory-files root t (concat "\\`" org-glance-version--legacy-claim-prefix)))))

(defun org-glance-version--validate-migration-history (directory headline)
  "Refuse unreadable or foreign immutable events for HEADLINE in DIRECTORY."
  (let ((org-glance-version--recovering-legacy directory))
    (dolist (event (org-glance-version:inventory directory))
      (unless (equal headline
                     (when-let* ((entry (org-glance-version--stored-envelope
                                         (org-glance-version:path directory event))))
                       (org-glance-version:headline entry)))
        (user-error "Invalid migration event %s for headline %s" event headline)))))

(cl-defun org-glance-version:migrate-legacy
    (headline-dir headline &key expected-digest expected-sources)
  "Claim HEADLINE's legacy data atomically, then publish deterministic roots.
EXPECTED-DIGEST restricts migration to one previously observed source.
EXPECTED-SOURCES pairs observed source directories with their digests.
Return the last root.  Interrupted claims remain recoverable in HEADLINE-DIR."
  (org-glance-session:require-path headline-dir)
  (let* ((data (f-join headline-dir "data.org"))
         (root (f-join headline-dir "versions"))
         (claims (org-glance-version--legacy-claims root))
         (sources (if (file-regular-p data) (cons headline-dir claims) claims))
         new-claim version)
    (when expected-sources
      (unless (and (= (length sources) (length expected-sources))
                   (cl-every (lambda (source) (assoc source expected-sources)) sources))
        (user-error org-glance-version:save-refused-format headline))
      (org-glance-version--validate-migration-history headline-dir headline))
    (when sources
      (when (and claims expected-digest)
        (signal 'org-glance-version-migration-pending (list headline-dir)))
      (when (file-symlink-p root)
        (error org-glance-version--unsafe-migration-path-format root))
      (when (org-glance-version--message-family-seal
             (org-glance-version--migration-observation headline-dir headline))
        (dolist (claim claims)
          (org-glance-version--restore-legacy-claim headline-dir claim))
        (user-error "A sealed Message cannot migrate a legacy Snapshot"))
      (when (file-regular-p data)
        (when (file-symlink-p data)
          (error org-glance-version--unsafe-migration-path-format data))
        (when (and expected-sources (not (assoc headline-dir expected-sources)))
          (user-error org-glance-version:save-refused-format headline))
        (setq new-claim (org-glance-version--claim-legacy data root))
        (push new-claim claims))
      (dolist (claim claims)
        (when expected-sources
          (org-glance-version--validate-migration-history headline-dir headline))
        (let ((digest (or expected-digest
                          (cdr (assoc (if (equal claim new-claim) headline-dir claim)
                                      expected-sources)))))
          (setq version (org-glance-version--publish-legacy-claim
                         headline-dir headline claim :expected-digest digest)))))
    version))

(cl-defun org-glance-version:leaves (versions)
  "Return VERSIONS not named as another version's parent."
  (let ((versions (cl-remove-if-not #'org-glance-version--version-event-p versions))
        (parents (make-hash-table :test #'equal)))
    (dolist (version versions)
      (dolist (parent (org-glance-version:parents version))
        (puthash parent t parents)))
    (cl-remove-if (lambda (version)
                    (gethash (org-glance-version:id version) parents))
                  versions)))

(cl-defun org-glance-version:current (headline-dir headline)
  "Return a fresh list of HEADLINE's unrejected structural leaves.
Include leaves with damaged payloads."
  (let ((observation (org-glance-version:observe headline-dir headline)))
    (copy-sequence
     (org-glance-version:candidates
      (org-glance-version-observation:history observation)
      :leaves (org-glance-version-observation:leaves observation)))))

(cl-defun org-glance-version:candidates
    (history &key (leaves (org-glance-version:leaves history)))
  "Return HISTORY's unrejected candidates from structural LEAVES.
Derive LEAVES from HISTORY when omitted."
  (let ((rejected (cl-loop for event in history
                           when (eq 'rejection (org-glance-version:kind event))
                           append (org-glance-version:targets event))))
    (cl-remove-if (lambda (version)
                    (member (org-glance-version:id version) rejected))
                  leaves)))

(defun org-glance-version:archive-old-snapshots (root dir headline depth observation new)
  "Archive HEADLINE payloads in DIR outside DEPTH generations below ROOT.
Add newly published NEW to the earlier OBSERVATION when supplied.
Verify direct paths and an admitted family before moving exact Snapshot bytes."
  (org-glance-session:require-current root)
  (when (and (> depth 0)
             (or (not observation)
                 (>= (length (org-glance-version-observation:inventory observation)) depth)))
    (let* ((org-glance-version--exhaustive-revalidation t)
           (inventory (org-glance-version:inventory dir))
           (legacy (f-join dir "data.org"))
           (observation (when (> (length inventory) depth)
                          (or observation (org-glance-version:observe dir headline inventory t))))
           (history (and observation (org-glance-version-observation:history observation)))
           (history (if new (cons new history) history))
           (before (and observation (org-glance-version-observation:leaves observation)))
           (leaves (if new
                       (cons new (cl-remove-if
                                  (lambda (leaf)
                                    (member (org-glance-version:id leaf)
                                            (org-glance-version:parents new)))
                                  before))
                     before))
           (by-id (make-hash-table :test #'equal))
           (kept (make-hash-table :test #'equal))
           (frontier (mapcar #'org-glance-version:id leaves))
           announced)
      (when (and observation (> (length history) depth) frontier
                 (file-in-directory-p dir root)
                 (equal (directory-file-name (expand-file-name dir))
                        (directory-file-name (file-truename dir)))
                 (not (or (file-exists-p legacy) (file-symlink-p legacy)))
                 (equal (sort (mapcar #'org-glance-version:id history) #'string<)
                        inventory)
                 (cl-every #'org-glance-version:valid leaves)
                 (org-glance-version-observation:reusable observation))
        (dolist (version history)
          (puthash (org-glance-version:id version) version by-id))
        (dotimes (_ depth)
          (when frontier
            (setq frontier
                  (cl-loop for id in frontier
                           unless (gethash id kept)
                           append (progn
                                    (puthash id t kept)
                                    (org-glance-version:parents (gethash id by-id)))))))
        (dolist (version history)
          (let* ((event (org-glance-version:id version))
                 (directory (org-glance-version:path dir event))
                 (active (f-join directory "data.org"))
                 (archive (f-join directory org-glance-version--archive-name)))
            (when (and (eq (org-glance-version:kind version) 'snapshot)
                       (not (gethash event kept)) (org-glance-version:valid version)
                       (equal active (org-glance-version:source-path version))
                       (not (or (file-symlink-p active) (file-symlink-p archive)
                                (file-exists-p archive)))
                       (equal directory (directory-file-name (file-truename directory)))
                       (not (file-symlink-p (f-join directory "meta.json")))
                       (equal (org-glance-version--plist version)
                              (org-glance-version--plist
                               (org-glance-version--stored-envelope directory)))
                       (equal active (org-glance-version--snapshot-source directory))
                       (not (or (file-exists-p legacy) (file-symlink-p legacy)))
                       (equal (org-glance-version:content-sha256 version)
                              (org-glance-version--payload-digest
                               (org-glance-version--read-payload active))))
              (unless announced
                (let ((print-escape-newlines t))
                  (message "org-glance: archiving Snapshots for %S" headline))
                (setq announced t))
              (rename-file active archive)
              (org-glance-version--invalidate-observation dir headline))))))))

(cl-defun org-glance-version:prune (headline-dir headline depth)
  "Retain DEPTH generations of HEADLINE history and return removed ids.
Zero keeps all history.  A family with several structural leaves is unchanged."
  (org-glance-session:require-path headline-dir)
  (when (> depth 0)
    (let* ((observation (org-glance-version:observe headline-dir headline))
           (history (org-glance-version-observation:history observation))
           (leaves (org-glance-version-observation:leaves observation)))
      (when (= 1 (length leaves))
        (let ((by-id (make-hash-table :test #'equal))
              (kept (make-hash-table :test #'equal))
              (frontier (list (org-glance-version:id (car leaves))))
              (remaining (1- depth))
              removed)
          (dolist (version history)
            (puthash (org-glance-version:id version) version by-id))
          (puthash (car frontier) t kept)
          (while (and (> remaining 0) frontier)
            (setq frontier
                  (delete-dups
                   (cl-loop for id in frontier
                            for version = (gethash id by-id)
                            when version
                            append (cl-remove-if-not
                                    (lambda (parent) (gethash parent by-id))
                                    (org-glance-version:parents version)))))
            (dolist (id frontier) (puthash id t kept))
            (setq remaining (1- remaining)))
          (dolist (version history (nreverse removed))
            (let ((id (org-glance-version:id version)))
              (when (and (not (gethash id kept))
                         (equal (org-glance-version:directory version)
                                (org-glance-version:path headline-dir id)))
                (delete-directory (org-glance-version:directory version) t)
                (org-glance-version--invalidate-observation headline-dir headline)
                (push id removed)))))))))

(cl-defun org-glance-version:snapshot-leaves (headline-dir headline)
  "Return HEADLINE's current snapshot versions below HEADLINE-DIR."
  (cl-remove-if-not
   (lambda (version) (eq 'snapshot (org-glance-version:kind version)))
   (org-glance-version:current headline-dir headline)))

(defconst org-glance-version--file-suffix
  (concat "/versions/[^/]+/" (regexp-opt org-glance-version--event-file-names) "\\'"))

(cl-defun org-glance-version:file-p (path)
  "Return non-nil when PATH is an immutable version data or metadata file."
  (string-match-p org-glance-version--file-suffix (expand-file-name path)))

(defun org-glance-version:family-directory (path)
  "Return the absolute family directory enclosing event file PATH, or nil."
  (let ((absolute (expand-file-name path))
        (case-fold-search nil))
    (save-match-data
      (when (string-match org-glance-version--file-suffix absolute)
        (substring absolute 0 (match-beginning 0))))))

(provide 'org-glance-version)
;;; org-glance-version.el ends here
