"""Run isolated sequential local-game probes using an already-built engine."""

import argparse
import hashlib
import json
import os
import shutil
from pathlib import Path
import subprocess
import time

ROOT = Path(__file__).resolve().parents[2]
GAME = Path(r"D:\SteamLibrary\steamapps\common\Stalker Call of Pripyat")
ENGINE = ROOT / "build/x64/bin/Debug/xrEngine.exe"


def digest(path):
    return hashlib.sha256(path.read_bytes()).hexdigest()


def native_assert(pid):
    """Observe the CRT assertion dialog; never press Ignore or disable assertions."""
    if os.name != "nt":
        return None
    import ctypes
    from ctypes import wintypes
    user = ctypes.WinDLL("user32", use_last_error=True)
    callback_type = ctypes.WINFUNCTYPE(wintypes.BOOL, wintypes.HWND, wintypes.LPARAM)
    user.GetWindowThreadProcessId.argtypes = [wintypes.HWND, ctypes.POINTER(wintypes.DWORD)]
    user.GetWindowTextLengthW.argtypes = [wintypes.HWND]
    user.GetWindowTextW.argtypes = [wintypes.HWND, wintypes.LPWSTR, ctypes.c_int]
    user.EnumWindows.argtypes = [callback_type, wintypes.LPARAM]
    user.EnumChildWindows.argtypes = [wintypes.HWND, callback_type, wintypes.LPARAM]
    found = []

    def text(window):
        buffer = ctypes.create_unicode_buffer(user.GetWindowTextLengthW(window) + 1)
        user.GetWindowTextW(window, buffer, len(buffer))
        return buffer.value

    @callback_type
    def visit(window, _):
        owner = wintypes.DWORD()
        user.GetWindowThreadProcessId(window, ctypes.byref(owner))
        title = text(window)
        if owner.value == pid and "Runtime Library" in title:
            children = []

            @callback_type
            def child(handle, _):
                children.append(text(handle))
                return True

            user.EnumChildWindows(window, child, 0)
            found.append({"title": title, "text": "\n".join(children)})
        return True

    user.EnumWindows(visit, 0)
    return found[0] if found else None


def request_thread_stacks(pid, logs):
    """Post the engine's own stack-dump hotkey to its message queues, not the keyboard."""
    if os.name != "nt":
        return []
    import ctypes
    from ctypes import wintypes

    class ThreadEntry(ctypes.Structure):
        _fields_ = [
            ("dwSize", wintypes.DWORD), ("cntUsage", wintypes.DWORD),
            ("th32ThreadID", wintypes.DWORD), ("th32OwnerProcessID", wintypes.DWORD),
            ("tpBasePri", wintypes.LONG), ("tpDeltaPri", wintypes.LONG),
            ("dwFlags", wintypes.DWORD),
        ]

    kernel = ctypes.WinDLL("kernel32", use_last_error=True)
    user = ctypes.WinDLL("user32", use_last_error=True)
    kernel.CreateToolhelp32Snapshot.argtypes = [wintypes.DWORD, wintypes.DWORD]
    kernel.CreateToolhelp32Snapshot.restype = wintypes.HANDLE
    kernel.Thread32First.argtypes = [wintypes.HANDLE, ctypes.POINTER(ThreadEntry)]
    kernel.Thread32Next.argtypes = [wintypes.HANDLE, ctypes.POINTER(ThreadEntry)]
    kernel.CloseHandle.argtypes = [wintypes.HANDLE]
    user.PostThreadMessageW.argtypes = [wintypes.DWORD, wintypes.UINT, wintypes.WPARAM, wintypes.LPARAM]
    snapshot = kernel.CreateToolhelp32Snapshot(4, 0)
    if snapshot == ctypes.c_void_p(-1).value:
        return []
    entry = ThreadEntry()
    entry.dwSize = ctypes.sizeof(entry)
    try:
        valid = kernel.Thread32First(snapshot, ctypes.byref(entry))
        while valid:
            if entry.th32OwnerProcessID == pid:
                user.PostThreadMessageW(entry.th32ThreadID, 0x0312, 1, 0)
            valid = kernel.Thread32Next(snapshot, ctypes.byref(entry))
    finally:
        kernel.CloseHandle(snapshot)
    deadline = time.monotonic() + 5
    while time.monotonic() < deadline:
        reports = list(logs.glob("thread_stacks_*.txt"))
        if reports and any(b"End of thread snapshot" in p.read_bytes() for p in reports):
            return [str(p) for p in reports]
        time.sleep(0.1)
    return [str(p) for p in logs.glob("thread_stacks_*.txt")]


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--mode", type=int, choices=range(7), required=True)
    parser.add_argument("--run", default="pilot")
    parser.add_argument("--smoke", action="store_true", help="Validate startup without custom Lua measurements.")
    parser.add_argument("--frames", type=int, default=900)
    parser.add_argument("--literal-provider", choices=("cdb", "opcode"), help="Metadata/validation for a separately compiled, hardwired two-call control.")
    parser.add_argument("--route", choices=("smart", "demo"), default="smart")
    parser.add_argument("--allow-known-alife-assert", action="store_true",
                        help="Continue only the user-confirmed try_switch_online 'offline, but is on the level' assert; mark run as tainted.")
    args = parser.parse_args()
    if args.literal_provider and args.mode != 0:
        parser.error("Literal-provider builds are run with mode 0; runtime provider selection is bypassed.")
    source_paths = [
        ROOT / "src/xrPhysics/ODE/tri-colliderknoopc/dSortTriPrimitive.h",
        ROOT / "src/xrPhysics/ODE/PHSimpleCharacter.cpp",
    ]
    if args.literal_provider:
        primitive = source_paths[0].read_text(encoding="utf-8")
        character = source_paths[1].read_text(encoding="utf-8")
        character = character.split("bool CPHSimpleCharacter::ValidateWalkOnMesh()", 1)[1].split("void CPHSimpleCharacter::SetAcceleration", 1)[0]
        if "QueryPhysicsStaticBox(" in primitive or "QueryMode" in character:
            raise SystemExit("Sources still use runtime provider selection; refusing to label this a literal control.")
        expected = "QueryStaticBox(" if args.literal_provider == "opcode" else "XRC.box_query("
        if expected not in primitive or expected not in character:
            raise SystemExit(f"Sources do not match the requested literal {args.literal_provider} control.")
    if not args.smoke or args.mode >= 4:
        if b"ph_box_query_test: mode(0..6)" not in (ENGINE.parent / "xrGame.dll").read_bytes():
            raise SystemExit("Rebuild xrPhysics and xrGame first: this probe requires modes 4..6 and shell state getters.")
    runtime = ROOT / "_appdata_ixray_/box_query_runs/runtime"
    runtime.mkdir(parents=True, exist_ok=True)
    for name in ("gamedata", "levels", "resources", "localization", "patches", "mp"):
        target = GAME / name
        link = runtime / name
        if target.is_dir() and not link.exists():
            if os.name == "nt":
                subprocess.run(["cmd", "/c", "mklink", "/J", str(link), str(target.resolve())], check=True)
            else:
                os.symlink(target, link, target_is_directory=True)
    (runtime / "fsgame.ltx").write_bytes((GAME / "fsgame.ltx").read_bytes())
    profile = ROOT / "_appdata_ixray_/box_query_runs" / f"mode{args.mode}_{args.run}"
    profile.mkdir(parents=True, exist_ok=False)
    if args.literal_provider:
        snapshots = profile / "source_snapshots"
        snapshots.mkdir()
        for path in source_paths:
            shutil.copy2(path, snapshots / path.name)
    cache = ROOT / "_appdata_ixray_/box_query_runs/mode1_pilot02/shaders_cache"
    if cache.is_dir():
        shutil.copytree(cache, profile / "shaders_cache")
    config_source = GAME / "_appdata_ixray_/user.ltx"
    config = config_source.read_text(encoding="utf-8", errors="replace")
    config += "\nrenderer renderer_r4\nvid_mode 1280x720\nrs_fullscreen off\nui_dbg_weather false\n"
    (profile / "user.ltx").write_text(config, encoding="utf-8")
    startup = profile / "box_start.ltx"
    startup.write_text(
        f"ph_box_query_test {args.mode} 300 337.691 33.2424 -353.558 15\n"
        "g_god on\nai_ignore_actor on\nph_collision_fixes 1\nph_friction_fixes 1\nfps_limit 60\n"
        + ('run_string set_start_position_from_smart("zat_b40_smart_terrain")\n' if args.route == "smart" else "")
        +
        "start server(all/single/alife/new) client(localhost)\nmain_menu off\n",
        encoding="utf-8",
    )
    # Resolve via $app_data_root$: absolute paths do not match relative-overlay VFS keys.
    commands = "cfg_load box_start"
    command = [
        str(ENGINE), "-r4", "-nosound", "-overlaypath", os.path.relpath(profile, runtime),
        "-autotest", "-autotest_frames", str(args.frames), "-autotest_warmup", "150",
        "-autotest_timeout", "360",
        "-autotest_shot", "300",
    ]
    if not args.smoke:
        command += ["-autotest_post_cmd", "run_string box_query_probe.start('demo')" if args.route == "demo" else "run_string box_query_probe.start()"]
    command += ["-autotest_cmd", commands]
    windows_command = subprocess.list2cmdline(command)
    # xrCore copies GetCommandLineA(), including the executable, into string512.
    command_bytes = windows_command.encode("mbcs" if os.name == "nt" else "utf-8")
    if len(command_bytes) >= 512:
        raise ValueError(f"Engine command line is {len(command_bytes)} bytes; Core.Params permits at most 511.")
    if "-autotest_post_cmd " in windows_command:
        post_tail = windows_command.split("-autotest_post_cmd ", 1)[1]
        if len(post_tail.encode("mbcs" if os.name == "nt" else "utf-8")) >= 260:
            raise ValueError("Autotest post-command tail exceeds its string_path buffer.")
    metadata = {
        "command": command, "cwd": str(runtime),
        "revision": subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip(),
        "binaries": {name: digest(ENGINE.parent / name)
                     for name in ("xrEngine.exe", "xrPhysics.dll", "xrGame.dll")},
        "probe_sha256": digest(ROOT / "gamedata/scripts/box_query_probe.script"),
        "config_sha256": digest(profile / "user.ltx"),
        "config_source": str(config_source),
        "smoke": args.smoke,
        "command_line_bytes": len(command_bytes),
        "provider_selection": f"literal_{args.literal_provider}" if args.literal_provider else "runtime_mode",
        "route": args.route,
        "allow_known_alife_assert": args.allow_known_alife_assert,
        "known_alife_asserts": [],
        "query_sources": {str(path.relative_to(ROOT)): digest(path) for path in source_paths},
    }
    start = time.monotonic()
    probe_output = runtime / "box_query_probe.log"
    probe_output.unlink(missing_ok=True)
    with (profile / "process_stdout.txt").open("w", encoding="utf-8") as output:
        process = subprocess.Popen(command, cwd=runtime, stdout=output, stderr=subprocess.STDOUT)
        metadata["pid"] = process.pid
        log_offsets = {}
        pending_fatal = {}
        while process.poll() is None:
            assertion = native_assert(process.pid)
            if assertion:
                metadata["native_assert"] = assertion
                metadata["thread_stacks"] = request_thread_stacks(process.pid, profile / "logs")
                process.kill()
                break
            fatal = None
            for path in (profile / "logs").glob("ixray-*.log"):
                with path.open("rb") as log_file:
                    log_file.seek(log_offsets.get(path, 0))
                    recent = log_file.read()
                    log_offsets[path] = log_file.tell()
                if b"FATAL ERROR" in recent:
                    pending_fatal.setdefault(path, time.monotonic())
                if path in pending_fatal:
                    # Inspect complete blocks from the flushed log, not a possibly split read.
                    content = path.read_text(encoding="utf-8", errors="replace")
                    blocks = content.split("FATAL ERROR")[1:]
                    incomplete = any(
                        "[error]Description" not in block
                        or "\n\n" not in block.split("[error]Description", 1)[1]
                        for block in blocks
                    )
                    if incomplete and time.monotonic() - pending_fatal[path] < 2:
                        continue
                    pending_fatal.pop(path)
                    known_only = bool(blocks) and all(
                        "CALifeSwitchManager::try_switch_online" in block
                        and "is offline, but is on the level" in block
                        for block in blocks
                    )
                    if args.allow_known_alife_assert and known_only:
                        count = len(blocks)
                        metadata["known_alife_asserts"] = [
                            {"log": str(path), "count": count,
                             "reason": "User-confirmed debug ALife online-state assertion; continued, not a clean run."}
                        ]
                    else:
                        fatal = str(path)
                        break
                if b"Cannot open script file" in recent and b"box_start" in recent:
                    fatal = str(path)
                    break
            if fatal:
                metadata["fatal_log"] = fatal
                metadata["thread_stacks"] = request_thread_stacks(process.pid, profile / "logs")
                process.kill()
                break
            if time.monotonic() - start > 420:
                metadata["external_timeout"] = True
                process.kill()
                break
            try:
                process.wait(timeout=0.25)
            except subprocess.TimeoutExpired:
                pass
        metadata["exit_code"] = process.wait()
    metadata["elapsed_seconds"] = time.monotonic() - start
    logs = sorted((profile / "logs").glob("ixray-*.log"))
    log_text = "\n".join(path.read_text(encoding="utf-8", errors="replace") for path in logs)
    if probe_output.exists():
        shutil.copy2(probe_output, profile / "probe.log")
        log_text += "\n" + probe_output.read_text(encoding="utf-8", errors="replace")
    (profile / "comparison.log").write_text(log_text, encoding="utf-8")
    metadata["autotest_pass"] = "[autotest] RESULT: PASS" in log_text
    metadata["autotest_fail"] = "[autotest] RESULT: FAIL" in log_text
    metadata["tainted_by_alife_assert"] = bool(metadata["known_alife_asserts"])
    metadata["probe_started"] = "[box_probe] start " in log_text
    metadata["probe_sample_count"] = log_text.count("[box_probe] sample ")
    metadata["probe_discovered"] = log_text.count("[box_probe] discovered ")
    (profile / "run.json").write_text(json.dumps(metadata, ensure_ascii=False, indent=2), encoding="utf-8")
    print(json.dumps(metadata, ensure_ascii=False, indent=2), flush=True)


if __name__ == "__main__":
    main()
