import argparse
import asyncio
import atexit
import ctypes
import json
import os
import struct
import sys
from pathlib import Path
from tempfile import TemporaryDirectory, gettempdir
from typing import Any

from mcp.server.fastmcp import FastMCP

# Isolated Python (-I) omits the script directory. Import the staged siblings only.
sys.path.insert(0, str(Path(__file__).resolve().parent))
try:
    from sdk_validation import register_tools
finally:
    sys.path.pop(0)


# Editor replies to the WM_COPYDATA request.
REPLY_ACCEPTED = 1
REPLY_SDK_MISMATCH = 2
REPLY_BUSY = 3


def send_to_editor(editor: Path | None, fsltx: Path | None, macro: Path, result_path: Path,
                   xrai: Path | None) -> str:
    """Hand the macro to an already running Level Editor. Never starts an editor."""
    import pywintypes
    import win32api
    import win32con
    import win32gui
    import win32process

    request = [str(fsltx) if fsltx else "", str(macro), str(result_path)]
    if xrai is not None:
        request.append(str(xrai))
    payload = json.dumps(request, ensure_ascii=False).encode("utf-8")
    if len(payload) > 65536:
        raise ValueError("Macro request is too large")
    # WM_COPYDATA needs a pointer to the payload, which stays alive until the send returns.
    data = ctypes.create_string_buffer(payload)
    message = struct.pack("@PIP", 0x4958524D, len(payload), ctypes.addressof(data))
    user32 = ctypes.WinDLL("user32", use_last_error=True)
    get_property = user32.GetPropW
    get_property.argtypes = [ctypes.c_void_p, ctypes.c_wchar_p]
    get_property.restype = ctypes.c_void_p
    send = user32.SendMessageTimeoutW
    send.argtypes = [ctypes.c_void_p, ctypes.c_uint, ctypes.c_size_t, ctypes.c_void_p,
                     ctypes.c_uint, ctypes.c_uint, ctypes.POINTER(ctypes.c_size_t)]
    send.restype = ctypes.c_ssize_t
    replies: set[int] = set()

    def visit(window: int, _: None) -> bool:
        if not get_property(window, "IXRay.SdkMacro.v1"):
            return True
        if editor is not None:
            _, pid = win32process.GetWindowThreadProcessId(window)
            try:
                process = win32api.OpenProcess(0x1000, False, pid)
                try:
                    path = Path(win32process.GetModuleFileNameEx(process, 0))
                finally:
                    process.Close()
            except pywintypes.error:
                return True
            if path != editor:
                return True
        reply = ctypes.c_size_t()
        if not send(window, win32con.WM_COPYDATA, 0, ctypes.cast(message, ctypes.c_void_p),
                    win32con.SMTO_ABORTIFHUNG, 1000, ctypes.byref(reply)):
            replies.add(REPLY_BUSY)
            return True
        replies.add(reply.value)
        return reply.value != REPLY_ACCEPTED

    try:
        win32gui.EnumWindows(visit, None)
    except pywintypes.error:
        if REPLY_ACCEPTED not in replies:
            raise

    if REPLY_ACCEPTED in replies:
        return "accepted"
    if REPLY_BUSY in replies:
        return "editor_busy"
    if REPLY_SDK_MISMATCH in replies:
        return "editor_sdk_mismatch"
    return "editor_not_running"


async def wait_result(result_path: Path) -> dict[str, Any]:
    while True:
        try:
            result = json.loads(result_path.read_text(encoding="utf-8"))
        except (OSError, ValueError):
            await asyncio.sleep(0.1)
            continue
        if isinstance(result, dict) and type(result.get("success")) is bool:
            return result
        return {"success": False, "code": "invalid_editor_result"}


def create_server(editor: Path | None, fsltx: Path | None, macros: Path, timeout: int,
                  xrai: Path | None = None, game_data: Path | None = None) -> FastMCP:
    server = FastMCP("IX-Ray SDK Macros")
    root = (fsltx.parent if fsltx else (editor.parent.parent if editor else macros.parent)).resolve()
    register_tools(server, root, game_data)
    run_lock = asyncio.Lock()

    @server.tool()
    def list_sdk_macros(limit: int = 10, offset: int = 0, query: str = "") -> dict[str, Any]:
        """List macros by filename substring (case-insensitive). Pass nextOffset as offset, limit 1–20."""
        if not 1 <= limit <= 20 or offset < 0:
            return {"error": "invalid_page"}
        page_end = offset + limit
        query = query.casefold()
        formats = {".json": "graph", ".txt": "command_list"}
        entries = []
        total = 0
        for path in sorted(macros.iterdir(), key=lambda entry: (entry.name.casefold(), entry.name)):
            if query not in path.name.casefold():
                continue
            if ":" in path.name or "\\" in path.name:
                continue
            kind = formats.get(path.suffix.lower())
            if kind is None:
                continue
            try:
                resolved = path.resolve(strict=True)
                if resolved.parent == macros and resolved.is_file():
                    if offset <= total < page_end:
                        entries.append({"name": path.name, "format": kind})
                    total += 1
            except (OSError, RuntimeError):
                continue
        page = {"macros": entries, "total": total}
        if page_end < total:
            page["nextOffset"] = page_end
        return page

    @server.tool()
    async def run_sdk_macro(name: str) -> dict[str, Any]:
        """Run a trusted Macro Editor JSON graph or text command-list macro by filename
        in the Level Editor that is already open. The server never starts an editor:
        open Level Editor first.

        JSON graphs return results in execution order and stop at the first failed node.
        The result reflects completion of the macro's command handlers. Commands that
        start background work may return before that work finishes.
        """
        if not name or Path(name).name != name or ":" in name or "\\" in name or name in {".", ".."}:
            raise ValueError("name must be a filename in the configured macro directory")
        macro = (macros / name).resolve()
        if macro.parent != macros or not macro.is_file():
            raise ValueError("Macro was not found in the configured directory")

        async with run_lock:
            with TemporaryDirectory(prefix="ixray-sdk-macro-") as directory:
                result_path = Path(directory) / "result.json"
                try:
                    status = send_to_editor(editor, fsltx, macro, result_path, xrai)
                except Exception as error:
                    return {"name": name, "success": False, "code": "editor_connection_failed",
                            "error": str(error)}
                if status != "accepted":
                    return {"name": name, "success": False, "code": status}
                try:
                    result = await asyncio.wait_for(wait_result(result_path), timeout)
                except asyncio.TimeoutError:
                    return {"name": name, "success": False, "code": "timeout"}
                return {**result, "name": name}

    return server


def announce_presence(editor: Path | None, fsltx: Path | None, macros: Path) -> Path | None:
    """Let Level Editor show that an MCP server is running for it. Stale files are ignored by pid."""
    try:
        directory = Path(gettempdir()) / "ixray-sdk-mcp"
        directory.mkdir(exist_ok=True)
        path = directory / f"{os.getpid()}.json"
        path.write_text(json.dumps({"pid": os.getpid(), "editor": str(editor) if editor else "",
                                    "fsltx": str(fsltx) if fsltx else "", "macros": str(macros)},
                                   ensure_ascii=False), encoding="utf-8")
        atexit.register(path.unlink, missing_ok=True)
        return path
    except OSError:
        return None


def main() -> None:
    sdk_root = Path(__file__).resolve().parents[1]
    parser = argparse.ArgumentParser(description="Run Level Editor macros in an open editor over local MCP stdio")
    parser.add_argument("--editor", type=Path, help="Only connect to this LevelEditor.exe")
    parser.add_argument("--fsltx", type=Path, help="Only connect to an editor running with this fs.ltx")
    parser.add_argument("--macros", type=Path, help="Trusted macro directory, defaults to SDK import")
    parser.add_argument("--game-data", type=Path, help="Loose gamedata for asset_validate (default: SDK gamedata)")
    parser.add_argument("--xrai", type=Path, help="xrLevelBuilder with --headless-ai support")
    parser.add_argument("--timeout", type=int, default=120)
    args = parser.parse_args()
    editor = args.editor.resolve() if args.editor else None
    fsltx = args.fsltx.resolve() if args.fsltx else None
    macros = (args.macros or (fsltx.parent if fsltx else sdk_root) / "import").resolve()
    if args.timeout <= 0:
        parser.error("--timeout must be positive")
    if editor is not None and not editor.is_file():
        parser.error(f"--editor does not exist: {editor}")
    if fsltx is not None and not fsltx.is_file():
        parser.error(f"--fsltx does not exist: {fsltx}")
    if args.macros is None:
        try:
            macros.mkdir(exist_ok=True)
        except OSError as error:
            parser.error(f"Cannot create macro directory {macros}: {error}")
    if not macros.is_dir():
        parser.error(f"Macro directory does not exist: {macros}")
    xrai = args.xrai.resolve() if args.xrai else None
    if xrai is not None and not xrai.is_file():
        parser.error("--xrai must point to an existing compiler")

    game_data = args.game_data.resolve() if args.game_data else None
    if game_data is not None and not game_data.is_dir():
        parser.error("--game-data must point to a gamedata directory")
    presence = announce_presence(editor, fsltx, macros)
    try:
        create_server(editor, fsltx, macros, args.timeout, xrai, game_data).run(transport="stdio")
    finally:
        if presence is not None:
            presence.unlink(missing_ok=True)


if __name__ == "__main__":
    main()
