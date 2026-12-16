;;; classification-peer.el --- Cross-client classification fixture -*- lexical-binding: t -*-
(require 'cl-lib)
(defvar org-glance-cache-classify-on-read)

(defun org-glance-test:classification-peer ()
  "Emit three fixture observations for the classification-peer.py driver."
  (let* ((root (getenv "IROOT"))
         (org-glance-cache-classify-on-read t)
         (graph (org-glance-graph root))
         (sources '("* PLAN [#A] Zulu :book:"
                    "* DROP Cold :misc:"
                    "* BOOKCYCLE Tag :book:"
                    "* BOOKCYCLE Other :misc:"
                    "#+TODO: HOLD(h) | LOCAL(l)\n* LOCAL Note :misc:"
                    "#+TODO: HOLD | LOCAL\n* PLAN Alpha :misc:"
                    "* GAINS Gain :misc:"
                    "* TODO Normal :misc:"
                    "* COMMENT Marker :misc:"
                    "* DROP COMMENT Body :misc:"
                    "* PLAN Middle :misc:"
                    "* GAINS [#B] GainPriority :misc:"))
         (ids (cl-loop for i from 1 to (length sources)
                       collect (format "aaaa1111-2222-3333-4444-%012d" i))))
    (cl-labels
        ((settings (words)
           (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
             (org-glance-test:publish-config
              graph (format (concat "{\"format\":1,\"todoCycles\":[{\"active\":[%s]}],"
                                    "\"tags\":{\"book\":{\"todoCycles\":[{\"inactive\":[\"BOOKCYCLE\"]}]}}}")
                            words))))
         (point-row (id)
           (let* ((m (org-glance-graph:live-meta graph id))
                  (priority (org-glance-headline-metadata:priority m)))
             (vector (org-glance-headline-metadata:id m) (org-glance-headline-metadata:state m)
                     (org-glance-headline-metadata:title m)
                     (if priority (char-to-string priority) :null)
                     (if (org-glance-headline-metadata:commented? m) t :false))))
         (filtered (word)
           (vconcat (mapcar #'org-glance-headline-metadata:id
                            (org-glance-cache:headlines-for-filter graph (list :state word)))))
         (observe ()
           (princ (json-serialize
                   (vector (vconcat (mapcar #'point-row ids))
                           (vconcat (mapcar #'filtered '("PLAN" "DROP" "GAINS" "LOCAL" "COMMENT"))))))
           (terpri)
           (read-string "")))
      (settings "\"PLAN\",\"DROP\",\"COMMENT\"")
      (cl-mapc (lambda (id src)
                 (org-glance-version:write-snapshot
                  (org-glance-graph:headline-data-path graph id) id nil "test"
                  (concat src "\n:PROPERTIES:\n:ORG_GLANCE_ID: " id "\n:END:\n") 10))
               ids sources)
      (org-glance-cache:reconcile-inventory graph t)
      (observe)
      (settings "\"PLAN\",\"GAINS\"")
      (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore)) (observe))
      (org-glance-cache:reconcile-inventory graph t)
      (observe))))

;;; classification-peer.el ends here
