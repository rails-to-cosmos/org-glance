"""Check the keyboard benchmark on a disposable graph with real Vertico."""

import json
import os
from pathlib import Path
import runpy
import shutil
import subprocess
import sys
import tempfile
import unittest

DRIVER = Path(__file__).resolve().parents[1] / 'tools/bench-picker-terminal.py'
validate_samples = runpy.run_path(str(DRIVER))['validate_samples']

STAGE_TIMEOUT_SECONDS = 25
SMOKE_TIMEOUT_SECONDS = 120
PHASES = ('menu', 'dispatch', 'prompt', 'display', 'input', 'exit')


class TerminalPicker(unittest.TestCase):
    def test_refuse_incomplete_samples_and_candidate_drift(self):
        def sample(scenario):
            edited = scenario == 'edited'
            return dict(command='open', scenario=scenario, outcome='quit',
                        candidates=5 + edited, displayed=5 + edited,
                        matches=int(edited), deserializations=0,
                        fingerprint=('b' if edited else 'a') * 64,
                        phases={name: {'ms': i, 'gc-ms': 0, 'gcs': 0}
                                for i, name in enumerate(PHASES, 1)})

        first, warm, edited = map(sample, ('first', 'warm', 'edited'))
        validate_samples([first, warm, edited], 'open', 5, 1)
        early_exit = dict(warm['phases'], exit={'ms': 1, 'gc-ms': 0, 'gcs': 0})
        for change in (dict(command='materialize'), dict(fingerprint='c' * 64),
                       dict(matches=1), dict(displayed=4), dict(outcome='error'),
                       dict(phases={}), dict(phases=early_exit), dict(deserializations=-1)):
            with self.subTest(change=change), self.assertRaises(ValueError):
                validate_samples([first, dict(warm, **change), edited], 'open', 5, 1)
        with self.assertRaises(ValueError):
            validate_samples([first, warm, dict(edited, fingerprint=first['fingerprint'])],
                             'open', 5, 1)

    @unittest.skipUnless(os.getenv('OG_VERTICO'), 'Set OG_VERTICO to the Vertico directory')
    def test_keys_through_transient_and_vertico(self):
        vertico = Path(os.environ['OG_VERTICO']).expanduser().resolve()
        emacs = shutil.which('emacs')
        if emacs is None:
            self.fail('The terminal benchmark requires Emacs on PATH')
        with tempfile.TemporaryDirectory() as work:
            (Path(work) / 'emacs').symlink_to(emacs)
            version = subprocess.check_output(
                ['./emacs', '-Q', '--batch', '--eval', '(princ emacs-version)'],
                cwd=work, text=True, timeout=STAGE_TIMEOUT_SECONDS)
            packages = Path(work) / 'packages'
            shadow = packages / 'shadow'
            shadow.mkdir(parents=True)
            for dependency in (DRIVER.parents[1] / '.eask' / version / 'elpa').iterdir():
                if dependency.is_dir():
                    (packages / dependency.name).symlink_to(dependency)
            for name in ('vertico', 'bench-picker-terminal'):
                (shadow / f'{name}.el').write_text(f'(error "Package shadowed {name}")\n')
            output = subprocess.check_output(
                [sys.executable, str(DRIVER), '--emacs', './emacs', '--vertico', str(vertico),
                 '--packages', str(packages), '--size', '5', '--samples', '2',
                 '--timeout', str(STAGE_TIMEOUT_SECONDS)],
                cwd=work, text=True, timeout=SMOKE_TIMEOUT_SECONDS)
        rows = json.loads(output)['samples']
        self.assertEqual(len(rows), 12)
        for command, count in [('open', 5), ('overview', 1), ('materialize', 5)]:
            with self.subTest(command=command):
                runs = [r for r in rows if r['command'] == command]
                self.assertEqual([r['scenario'] for r in runs], ['first', 'warm', 'warm', 'edited'])
                self.assertEqual([r['candidates'] for r in runs], [count] * 3 + [count + 1])
                self.assertEqual([r['matches'] for r in runs], [0, 0, 0, 1])
                self.assertEqual([r['deserializations'] for r in runs[1:3]], [0, 0])
                self.assertEqual(len({r['fingerprint'] for r in runs[:-1]}), 1)
                self.assertNotEqual(runs[-1]['fingerprint'], runs[0]['fingerprint'])
                for run in runs:
                    self.assertEqual(run['outcome'], 'quit')
                    self.assertEqual(tuple(run['phases']), PHASES)
                    self.assertCountEqual(run['terminal-ms'], ('menu', 'display', 'input', 'exit'))
                    for field in ('ms', 'gc-ms', 'gcs'):
                        values = [run['phases'][name][field] for name in PHASES]
                        self.assertEqual(values, sorted(values))
                        self.assertGreaterEqual(values[0], 0)
                    self.assertGreater(run['phases']['exit']['ms'], run['phases']['display']['ms'])


if __name__ == '__main__':
    unittest.main()
