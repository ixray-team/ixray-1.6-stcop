from pathlib import Path
import tempfile
import unittest
from xml.etree import ElementTree as ET
from autotest_report import write_report


class ScenarioTest(unittest.TestCase):
    def test_outcomes(self):
        with tempfile.TemporaryDirectory() as work:
            folder = Path(work)
            ok = 'TEST|done\n~ [autotest] RESULT: PASS\n'
            rows = [('ok', 0, ok, True, 'PASS'), ('bad', 0, ok, False, 'FAIL'),
                    ('startup', 0, 'FATAL ERROR\n' + ok, True, 'ERROR'),
                    ('crashed', 1, 'Loading...', True, 'ERROR'),
                    ('pending', 0, ok.split('\n', 1)[1], True, 'INCOMPLETE'),
                    ('empty', 0, 'TEST|done', True, 'INCOMPLETE'),
                    ('late', 'TIMEOUT', '', False, 'TIMEOUT'), ('skipped', 'SKIP', '', False, 'SKIP')]
            for case, code, text, value, status in rows:
                log = folder / 'engine.log'
                log.write_text(text)
                item = dict(id=case, log=log, exit=code, event='TEST|done', inputs={'slot': 'fixture'},
                            checks={'task_active': value}, expected='quest active', observed=value)
                result = write_report(folder, 'RUN-04', 'engine', 'addon', [item])
                self.assertEqual(result, int(status != 'PASS'), case)
                report = ET.parse(folder / 'junit.xml')
                failure = report.find('testcase/failure')
                self.assertEqual(failure.get('type') if failure is not None else 'PASS', status)
                self.assertIn(status, (folder / 'cases.jsonl').read_text())
                self.assertIn('fixture', report.findtext('testcase/system-out'))


if __name__ == '__main__':
    unittest.main()
