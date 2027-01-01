;;; org-glance-config-state.el --- Native settings snapshots -*- lexical-binding: t -*-

(require 'cl-lib)
(require 'subr-x)
(require 'org-glance-session)

(declare-function org-glance-config:decode "org-glance-config" (snapshot))

(define-error 'org-glance-config-error "Invalid org-glance configuration")
(define-error 'org-glance-config-conflict "Configuration changed" 'org-glance-config-error)

(defcustom org-glance-configuration nil
  "Configure org-glance with a nested alist of string-keyed properties.
Use vectors for collections, t for true, and :false for false.  For example,
\='((\"todoCycles\" . [((\"active\" . [\"PLAN(p!)\"]))])).
An explicit settings save updates this value for the session.  A separate
`custom-file' also enables saving it for future sessions."
  :group 'org-glance
  :type 'sexp)

(cl-defstruct (org-glance-config-state
               (:constructor org-glance-config-state--make)
               (:conc-name org-glance-config-state:))
  revision object source validated)

(defconst org-glance-config-state--nesting-limit 128)

(defvar org-glance-config-state--current nil
  "Most recently prepared snapshot of the session's settings.")

(defun org-glance-config-state--check-depth (depth)
  "Refuse settings nested beyond the limit at DEPTH."
  (when (> depth org-glance-config-state--nesting-limit)
    (signal 'org-glance-config-error '("Configuration nesting exceeds 128 levels"))))

(defun org-glance-config-state--scalar (value)
  "Copy scalar setting VALUE or signal an error."
  (cond ((stringp value) (substring-no-properties value))
        ((or (integerp value)
             (and (floatp value) (< (abs value) 1.0e+INF))
             (memq value '(t :false :null))) value)
        (t (signal 'org-glance-config-error '("Invalid Lisp settings value")))))

(defun org-glance-config-state--convert (value depth)
  "Convert native VALUE at DEPTH into a detached internal setting."
  (org-glance-config-state--check-depth depth)
  (cond
   ((listp value)
    (unless (proper-list-p value)
      (signal 'org-glance-config-error '("Expected a settings alist")))
    (let ((object (make-hash-table :test #'equal)))
      (dolist (entry value object)
        (unless (and (consp entry) (stringp (car entry)))
          (signal 'org-glance-config-error '("Settings keys must be strings")))
        (let ((key (substring-no-properties (car entry))))
          (when (gethash key object)
            (signal 'org-glance-config-error (list (concat "Duplicate settings key: " key))))
          (puthash key (org-glance-config-state--convert (cdr entry) (1+ depth)) object)))))
   ((vectorp value)
    (vconcat (mapcar (lambda (item) (org-glance-config-state--convert item (1+ depth))) value)))
   (t (org-glance-config-state--scalar value))))

(defun org-glance-config-state--to-alist (value depth)
  "Copy internal VALUE at DEPTH into a canonical native setting."
  (org-glance-config-state--check-depth depth)
  (cond
   ((hash-table-p value)
    (let ((keys (hash-table-keys value)))
      (unless (cl-every #'stringp keys)
        (signal 'org-glance-config-error '("Settings keys must be strings")))
      (mapcar (lambda (key)
                (cons (substring-no-properties key)
                      (org-glance-config-state--to-alist (gethash key value) (1+ depth))))
              (sort keys #'string<))))
   ((vectorp value)
    (vconcat (mapcar (lambda (item) (org-glance-config-state--to-alist item (1+ depth))) value)))
   (t (org-glance-config-state--scalar value))))

(defun org-glance-config-state--copy-source (value)
  "Deeply copy validated native VALUE for the warm-read check."
  (cond ((listp value)
         (mapcar (lambda (entry)
                   (cons (substring-no-properties (car entry))
                         (org-glance-config-state--copy-source (cdr entry))))
                 value))
        ((vectorp value) (vconcat (mapcar #'org-glance-config-state--copy-source value)))
        ((stringp value) (substring-no-properties value))
        (t value)))

(defun org-glance-config-state:from-alist (value)
  "Prepare a detached snapshot from native settings VALUE."
  (unless (listp value)
    (signal 'org-glance-config-error '("Expected a settings alist")))
  (let* ((object (org-glance-config-state--convert value 0))
         (canonical (org-glance-config-state--to-alist object 0))
         (print-length nil) (print-level nil) (print-circle nil)
         (print-quoted nil) (print-escape-newlines t) (print-escape-control-characters t)
         (print-escape-multibyte nil) (print-escape-nonascii nil)
         (float-output-format nil))
    (org-glance-config-state--make
     :object object :source (org-glance-config-state--copy-source value)
     :revision (and canonical
                    (secure-hash 'sha256 (encode-coding-string (prin1-to-string canonical) 'utf-8-unix))))))

(defun org-glance-config-state:read (_root &optional observed)
  "Return current Lisp settings, reusing an unchanged OBSERVED snapshot."
  (cond ((and observed (equal org-glance-configuration (org-glance-config-state:source observed)))
         observed)
        ((and org-glance-config-state--current
              (equal org-glance-configuration
                     (org-glance-config-state:source org-glance-config-state--current)))
         org-glance-config-state--current)
        (t (setq org-glance-config-state--current
                 (org-glance-config-state:from-alist org-glance-configuration)))))

(defun org-glance-config-state--equal (left right)
  "Compare settings LEFT and RIGHT independent of object order."
  (cond
   ((hash-table-p left)
    (and (hash-table-p right)
         (= (hash-table-count left) (hash-table-count right))
         (cl-loop for key being the hash-keys of left using (hash-values value)
                  always (org-glance-config-state--equal value (gethash key right :missing)))))
   ((vectorp left)
    (and (vectorp right) (= (length left) (length right))
         (cl-loop for a across left for b across right
                  always (org-glance-config-state--equal a b))))
   (t (equal left right))))

(defun org-glance-config-state--check-revision (snapshot expected)
  "Refuse publication if SNAPSHOT does not match EXPECTED."
  (unless (equal (org-glance-config-state:revision snapshot) expected)
    (signal 'org-glance-config-conflict (list expected (org-glance-config-state:revision snapshot)))))

(defun org-glance-config-state--glance-path-p (path)
  "Return non-nil if PATH is in a Glance settings directory."
  (let* ((xdg (getenv "XDG_CONFIG_HOME"))
         (directories (list (expand-file-name "~/.config/glance"))))
    (when (and xdg (file-name-absolute-p xdg))
      (push (expand-file-name "glance" xdg) directories))
    (cl-some (lambda (directory)
               (or (equal path directory)
                   (string-prefix-p (file-name-as-directory directory) path)))
             directories)))

(defun org-glance-config-state--save (value)
  "Save VALUE through the explicitly selected Custom file, or set it in memory."
  (when custom-file
    (when (file-remote-p custom-file)
      (user-error "Choose a separate local custom-file for org-glance settings"))
    (let ((selected (expand-file-name custom-file)))
      (when (org-glance-config-state--glance-path-p selected)
        (user-error "Choose a separate custom-file for org-glance settings"))
      (let ((path (file-truename selected)))
        (when (or (org-glance-config-state--glance-path-p path)
                  (and user-init-file (not (file-remote-p user-init-file))
                       (or (equal path (expand-file-name user-init-file))
                           (file-equal-p path user-init-file))))
          (user-error "Choose a separate custom-file for org-glance settings"))))
    (let ((org-glance-configuration org-glance-configuration))
      (customize-save-variable 'org-glance-configuration value)))
  (setq org-glance-configuration value))

(cl-defun org-glance-config-state:write (root &key expected change)
  "Publish CHANGE if ROOT is current and the revision still matches EXPECTED.
CHANGE receives a detached object and returns the candidate settings."
  (when root (org-glance-session:require-current root))
  (let ((current (org-glance-config-state:read root)))
    (org-glance-config-state--check-revision current expected)
    (let* ((private (org-glance-config-state--convert (org-glance-config-state:source current) 0))
           (candidate (funcall change private)))
      (unless (hash-table-p candidate)
        (signal 'org-glance-config-error '("Expected a settings object")))
      (let* ((value (org-glance-config-state--to-alist candidate 0))
             (next (org-glance-config-state:from-alist value)))
        (require 'org-glance-config)
        (setf (org-glance-config-state:validated next) (org-glance-config:decode next))
        (when root (org-glance-session:require-current root))
        (org-glance-config-state--check-revision (org-glance-config-state:read root current) expected)
        (if (equal (org-glance-config-state:revision next) expected)
            (progn
              (setf (org-glance-config-state:validated current) (org-glance-config-state:validated next))
              current)
          (org-glance-config-state--save value)
          (setq org-glance-config-state--current next))))))

(provide 'org-glance-config-state)
;;; org-glance-config-state.el ends here
