"""Check repository line counts against a small tracked tree."""

from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest


class LineCounts(unittest.TestCase):
    def test_counts_tracked_paths_with_spaces_and_newlines(self):
        with tempfile.TemporaryDirectory() as directory:
            root = Path(directory)
            script = root / 'tools' / 'loc'
            script.parent.mkdir()
            shutil.copy2(Path(__file__).resolve().parents[1] / 'tools' / 'loc', script)
            (root / 'first file.el').write_text(';; comment\n(foo)\n')
            (root / 'two\nlines.el').write_text('(bar)\n')
            subprocess.run(['git', 'init', '-q'], cwd=root, check=True)
            subprocess.run(['git', 'add', '--', '*.el'], cwd=root, check=True)
            output = subprocess.check_output([script], cwd=root, text=True)
            rows = {line.split()[0]: line.split()[1:] for line in output.splitlines() if line}
            self.assertEqual(rows.get('source'), ['2', '3', '2', '1', '0', '33.3%'])


if __name__ == '__main__':
    unittest.main()
