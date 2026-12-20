;;; test-code-conventions.el --- Production Lisp checks -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defconst org-glance-test--source-root
  (expand-file-name ".." (file-name-directory load-file-name)))

(defun org-glance-test--check-numbers (form)
  "Check FORM for hard-coded waits and cache limits."
  (when (and (consp form) (not (eq (car form) 'quote)))
    (let ((values
           (pcase (car form)
             ((or 'run-with-timer 'run-with-idle-timer 'run-at-time
                  'sit-for 'sleep-for)
              (list (cadr form) (caddr form)))
             ('accept-process-output (list (nth 2 form) (nth 3 form)))
             ('with-timeout (list (caadr form)))
             ('+ (when (member '(float-time) (cdr form)) (cdr form)))
             ((or '< '<= '> '>= '=)
              (when (assq 'hash-table-count (cdr form)) (cdr form))))))
      (when (cl-some (lambda (n) (and (numberp n) (not (zerop n)))) values)
        (ert-fail (list "Name the duration or cache limit" form))))
    (while (consp form)
      (org-glance-test--check-numbers (pop form)))))

(ert-deftest org-glance-test:named-durations-and-cache-limits ()
  "Require named nonzero durations and cache limits in production Lisp."
  (let ((default-directory org-glance-test--source-root))
    (dolist (file (cons "org-glance.el" (directory-files-recursively "src" "\\.el\\'")))
      (ert-info (file)
        (with-temp-buffer
          (insert-file-contents file)
          (condition-case nil
              (while t (org-glance-test--check-numbers (read (current-buffer))))
            (end-of-file nil)))))))

;;; test-code-conventions.el ends here
