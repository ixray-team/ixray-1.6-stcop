"""Run trusted test files in separate processes using the game LuaJIT library."""
import argparse
import ctypes
from pathlib import Path
import subprocess
import sys
import time
from xml.etree import ElementTree as ET


def worker(library, case):
    lua = ctypes.CDLL(str(library.resolve()))
    ptr, sz, string, integer = ctypes.c_void_p, ctypes.c_size_t, ctypes.c_char_p, ctypes.c_int

    def bind(name, result, *args):
        fn = getattr(lua, name)
        fn.argtypes = args
        fn.restype = result
        return fn

    state = bind('luaL_newstate', ptr)()
    if not state:
        raise MemoryError('Lua state')
    try:
        bind('luaL_openlibs', None, ptr)(state)
        load = bind('luaL_loadbuffer', integer, ptr, string, sz, string)
        call = bind('lua_pcall', integer, ptr, integer, integer, integer)
        tostring = bind('lua_tolstring', string, ptr, integer, ptr)
        body = case.read_bytes()
        for code, name in [(b'assert(jit); return jit.version', b'library'), (body, b'@' + case.name.encode())]:
            if load(state, code, len(code), name) or call(state, 0, 1, 0):
                error = tostring(state, -1, None) or b'non-string exception'
                raise RuntimeError(error.decode('utf8', errors='replace'))
            if name == b'library':
                print(tostring(state, -1, None).decode('ascii'), flush=True)
        if bind('lua_type', integer, ptr, integer)(state, -1) != 1 or not bind('lua_toboolean', integer, ptr, integer)(state, -1):
            raise AssertionError('Expected boolean true from test case')
        print('IXR_TEST_COMPLETED')
    finally:
        bind('lua_close', None, ptr)(state)


def execute(library, case, timeout):
    started = time.monotonic()
    try:
        result = subprocess.run([sys.executable, '-B', Path(__file__).resolve(), library.resolve(),
                                 case.resolve(), '--worker'], cwd=case.resolve().parent, timeout=timeout,
                                stdout=subprocess.PIPE, stderr=subprocess.STDOUT)
        output = result.stdout.decode('utf8', errors='replace')
        status = 'PASS' if result.returncode == 0 and output.rstrip().endswith('IXR_TEST_COMPLETED') else 'FAIL'
    except subprocess.TimeoutExpired as error:
        status = 'TIMEOUT'
        output = (error.stdout or b'').decode('utf8', errors='replace')
    return status, output, time.monotonic() - started


def run(library, cases, timeout, report):
    if not cases:
        raise ValueError('Empty Lua test suite')
    suite = ET.Element('testsuite', name='LuaJIT', tests=str(len(cases)))
    failed = 0
    for case in cases:
        status, output, elapsed = execute(library, case, timeout)
        print(status, case, flush=True)
        item = ET.SubElement(suite, 'testcase', name=str(case), time=f'{elapsed:.4f}')
        if status != 'PASS':
            failed += 1
            ET.SubElement(item, 'failure', type=status, message=str(case)).text = output
            print(output.rstrip())
        ET.SubElement(item, 'system-out').text = output
    suite.set('failures', str(failed))
    if report:
        report.parent.mkdir(parents=True, exist_ok=True)
        ET.ElementTree(suite).write(report, encoding='utf-8', xml_declaration=True)
    return int(bool(failed))


if __name__ == '__main__':
    cli = argparse.ArgumentParser()
    cli.add_argument('library', type=Path)
    cli.add_argument('cases', type=Path, nargs='+')
    cli.add_argument('--worker', action='store_true', help=argparse.SUPPRESS)
    cli.add_argument('--timeout', type=float, default=10)
    cli.add_argument('--report', type=Path)
    args = cli.parse_args()
    if args.worker:
        worker(args.library, args.cases[0])
    else:
        raise SystemExit(run(args.library, args.cases, args.timeout, args.report))
