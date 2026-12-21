"""Require engine success and explicit scenario completion for every mandatory case."""
import json
from pathlib import Path
from xml.etree import ElementTree as ET


def verdict(code, log, completed, checks):
    if code == 'TIMEOUT':
        return 'TIMEOUT'
    if code == 'SKIP':
        return 'SKIP'
    if code != 0 or any(tag in log for tag in ('FATAL ERROR', '[error]', '[LUA] Error:', 'SCRIPT RUNTIME ERROR',
                                                '[autotest] RESULT: FAIL')):
        return 'ERROR'
    if '[autotest] RESULT: PASS' not in log or not completed:
        return 'INCOMPLETE'
    if not checks or any(v is not True for v in checks.values()):
        return 'FAIL'
    return 'PASS'


def write_report(folder, suite, engine, addon, cases):
    if not cases:
        raise ValueError('No mandatory scenarios')
    folder = Path(folder)
    folder.mkdir(parents=True, exist_ok=True)
    root = ET.Element('testsuite', name=suite, tests=str(len(cases)))
    failures = 0
    evidence = []
    for case in cases:
        path = Path(case['log'])
        text = path.read_bytes().decode('cp1251', errors='replace') if path.is_file() else ''
        marker = case['event']
        completed = bool(marker) and marker in text.splitlines()
        status = verdict(case['exit'], text, completed, case['checks'])
        observed = {**case, 'status': status, 'completed': completed, 'engine': engine, 'addon': addon}
        summary = json.dumps(observed, default=str, ensure_ascii=False)
        evidence.append(summary)
        item = ET.SubElement(root, 'testcase', classname=suite, name=case['id'])
        if status != 'PASS':
            failures += 1
            ET.SubElement(item, 'failure', type=status, message=case['id']).text = summary
        ET.SubElement(item, 'system-out').text = summary
    root.set('failures', str(failures))
    ET.ElementTree(root).write(folder / 'junit.xml', encoding='utf-8', xml_declaration=True)
    (folder / 'cases.jsonl').write_text('\n'.join(evidence) + '\n', 'utf8')
    return int(bool(failures))
