from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from xml.etree import ElementTree as ET

RUNNER = Path(__file__).with_name('runner.py')
LIBRARY = Path(sys.argv.pop(1)).resolve() if __name__ == '__main__' and len(sys.argv) > 1 else None


class RunnerTest(unittest.TestCase):
    def test_examples(self):
        for name, body, expected in [('ok', 'print("case output"); return true', 'PASS'), ('false', 'assert(false)', 'FAIL'),
                                     ('exception', 'error("fixture")', 'FAIL'), ('loop', 'while true do end', 'TIMEOUT'),
                                     ('missing', 'return nil', 'FAIL'), ('exit', 'os.exit(0)', 'FAIL')]:
            with self.subTest(case=name), tempfile.TemporaryDirectory() as work:
                source = Path(work) / (name + '.lua')
                source.write_text(body)
                report = source.with_suffix('.xml')
                proc = subprocess.run([sys.executable, '-B', RUNNER, LIBRARY, source, '--report', report,
                                       '--timeout', '2'], capture_output=True, timeout=12)
                self.assertEqual(proc.returncode, int(expected != 'PASS'), proc.stdout + proc.stderr)
                self.assertIn(expected.encode(), proc.stdout)
                self.assertIn(source.name.encode(), proc.stdout)
                self.assertEqual(ET.parse(report).getroot().get('failures'), str(proc.returncode))

    def test_empty(self):
        proc = subprocess.run([sys.executable, '-B', RUNNER, LIBRARY], capture_output=True)
        self.assertNotEqual(proc.returncode, 0)


if __name__ == '__main__':
    if not LIBRARY:
        raise SystemExit('Pass path to game LuaJIT library')
    unittest.main()
