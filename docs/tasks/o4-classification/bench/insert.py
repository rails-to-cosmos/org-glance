"""Run only the stock batch insertion in each disposable graph benchmark."""
import sys
from pathlib import Path

sys.path.insert(0, str(Path.cwd() / 'tools'))
import bench

prepare = bench.prepare


def insert_only(destination, revision):
    emacs = prepare(destination, revision)
    file = destination / 'test/bench-graph.el'
    source = file.read_text()
    stop = source.index('              (org-glance-bench:measure\n               "graph" "cold compatibility fold"')
    file.write_text(source[:stop] + ")))))))\n(provide 'bench-graph)\n")
    return emacs


bench.prepare = insert_only
bench.main()
