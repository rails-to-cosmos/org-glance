;;; red.el -*- lexical-binding: t; -*-
(require 'org-glance-cache)
(ert-deftest o4-wal ()
  (org-glance-test:with-graph graph
    (cl-letf (((symbol-function 'org-glance-cache:refresh-async) #'ignore))
      (org-glance-test:publish-config graph "{\"format\":1,\"todoCycles\":[{\"active\":[\"OLD\"]}]}")
      (org-glance-graph:add graph (org-glance-graph--parse-blob graph "* OLD Title\n:PROPERTIES:\n:ORG_GLANCE_ID: item\n:END:\n"))
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal '("OLD") (org-glance-graph:states graph)))
      (org-glance-test:publish-config graph "{\"format\":1}")
      (org-glance-cache:reconcile-inventory graph t)
      (should (equal "" (org-glance-headline-metadata:state (org-glance-graph:live-meta graph "item"))))
      (should-not (org-glance-graph:states graph)))))
(ert-deftest o4-receipt ()
  (org-glance-test:with-graph graph
    (org-glance-graph:add graph (org-glance-test:headline "item" "* TODO Title"))
    (org-glance-cache:reconcile-inventory graph t)
    (let ((db (sqlite-open (org-glance-cache:path graph))))
      (unwind-protect
          (should (equal '((nil) (nil))
                         (sqlite-select db "SELECT json_type(record,'$._orgHeading') FROM org_headline UNION ALL SELECT json_type(record_payload,'$._orgHeading') FROM headline_projection")))
        (sqlite-close db)))))
