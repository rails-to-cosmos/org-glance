"""Run the repository's unchanged insertion measurement in isolated revisions."""
import importlib.util
from pathlib import Path

spec = importlib.util.spec_from_file_location('bench', Path.cwd() / 'tools/bench.py')
bench = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bench)
prepare = bench.prepare


def insertion_only(destination, revision=None):
    command = prepare(destination, revision)
    expression = """(advice-add 'org-glance-bench:measure :around
      (lambda (run harness operation thunk &rest options)
        (when (and (equal harness "graph") (equal operation "insert (batched)"))
          (apply run harness operation thunk options))))"""
    return command + ['--eval', expression]


bench.prepare = insertion_only
bench.main()
