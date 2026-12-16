import sys
from pathlib import Path
sys.path.insert(0,str(Path.cwd()/'tools'))
import bench
prepare=bench.prepare
def check(destination,revision):
    emacs=prepare(destination,revision)
    file=destination/'test/bench-graph.el'
    source=file.read_text()
    start=source.index('              (org-glance-bench:measure\n               "graph" "insert (batched)"')
    code='''              (org-glance-bench:build graph n)
              (org-glance-bench:measure
               "graph" "recover after local cache loss"
               (lambda () (org-glance-cache:recover graph))
               :before (lambda ()
                         (org-glance-cache:close-readers graph)
                         (delete-file (org-glance-cache:path graph))
                         (setq blob-reads 0))
               :fingerprint #'metadata-fingerprint
               :counters (lambda (_) (list :blob-reads blob-reads)))
'''
    file.write_text(source[:start]+code+')))))))\n(provide \'bench-graph)\n')
    return emacs
bench.prepare=check
bench.main()
