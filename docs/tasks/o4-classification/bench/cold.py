import sys
from pathlib import Path
sys.path.insert(0,str(Path.cwd()/'tools'))
import bench
prepare=bench.prepare
def cold(destination,revision):
    emacs=prepare(destination,revision)
    file=destination/'test/bench-graph.el'
    source=file.read_text()
    start=source.index('              (org-glance-bench:measure\n               "graph" "insert (batched)"')
    end=source.index('              (let ((ids ',start)
    stop=source.index('              (org-glance-bench:measure\n               "graph" "property-index cold fill"',end)
    code='''              (org-glance-bench:build graph n)
              (dolist (cold '(t nil))
                (let* ((selects 0) (decodes 0) (parsed 0)
                       (select (symbol-function 'sqlite-select))
                       (deserialize (symbol-function 'org-glance-headline-metadata:deserialize))
                       (json (symbol-function 'json-parse-string))
                       (reset (lambda ()
                        (org-glance-graph--invalidate-cache graph)
                        (when cold (org-glance-cache:close-readers graph)))))
                  (org-glance-bench:measure
                   "graph" (if cold "cold SQLite and WAL" "cold WAL only")
                   (lambda () (org-glance-graph:headlines graph))
                   :before reset
                   :fingerprint #'org-glance-bench:fingerprint
                   :counters
                   (lambda (rows)
                     (funcall reset)
                     (setq selects 0 decodes 0 parsed 0)
                     (cl-letf (((symbol-function 'sqlite-select)
                                (lambda (&rest args) (cl-incf selects) (apply select args)))
                               ((symbol-function 'org-glance-headline-metadata:deserialize)
                                (lambda (record) (cl-incf decodes) (funcall deserialize record)))
                               ((symbol-function 'json-parse-string)
                                (lambda (&rest args) (cl-incf parsed) (apply json args))))
                       (unless (equal rows (org-glance-graph:headlines graph)) (error "Unstable fold")))
                     (list :selects selects :decodes decodes :parsed parsed)))))
'''
    file.write_text(source[:start]+code+source[end:stop]+')))))))\n(provide \'bench-graph)\n')
    return emacs
bench.prepare=cold
bench.main()
