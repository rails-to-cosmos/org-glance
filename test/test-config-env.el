;;; test-config-env.el --- Configuration fixtures -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'json)

(defun org-glance-config-test:getenv (suffix)
  "Read fixture option SUFFIX from the test environment."
  (getenv (concat "OG_CONFIG_" suffix)))

(defun org-glance-test--native-value (value)
  "Convert fixture VALUE to native settings recursively."
  (cond ((hash-table-p value)
         (cl-loop for key being the hash-keys of value using (hash-values item)
                  collect (cons key (org-glance-test--native-value item))))
        ((vectorp value) (vconcat (mapcar #'org-glance-test--native-value value)))
        (t value)))

(defun org-glance-test:config-value (fixture)
  "Convert parsed or textual FIXTURE to string-keyed alists and vectors."
  (let ((object (if (stringp fixture)
                    (json-parse-string fixture :false-object :false :null-object :null)
                  fixture)))
    (assoc-delete-all "format" (org-glance-test--native-value object))))

(provide 'test-config-env)
;;; test-config-env.el ends here
