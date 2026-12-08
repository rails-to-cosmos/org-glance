"""Compare checkpoint sealing and legacy migration through the common driver."""
import importlib.util
from pathlib import Path

spec = importlib.util.spec_from_file_location('bench', Path.cwd() / 'tools/bench.py')
bench = importlib.util.module_from_spec(spec)
spec.loader.exec_module(bench)
prepare = bench.prepare


def with_authority_fixture(destination, revision=None):
    command = prepare(destination, revision)
    return command + ['-l', str(Path(__file__).with_name('bench.el').resolve())]


bench.prepare = with_authority_fixture
bench.main()
