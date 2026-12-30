"""Read-only validation of saved unpacked SDK scenes and their loose game assets."""

import asyncio
import json
import math
import re
import struct
from collections import Counter
from dataclasses import dataclass
from pathlib import Path, PureWindowsPath
from secrets import token_hex
from threading import Lock
from typing import Annotated, Any

import scene_checks
from mcp.types import CallToolResult, TextContent


class InvalidData(ValueError):
    pass


class InvalidReference(InvalidData):
    def __init__(self):
        super().__init__("invalid_reference")


def resource(root, name, suffix=""):
    """Resolve a library name under its configured root, including on non-Windows hosts."""
    parts = name.replace("\\", "/").split("/")
    if len(name) > 512 or any(part in ("", ".", "..") or part.endswith((" ", "."))
                              or ":" in part or "\0" in part or PureWindowsPath(part).is_reserved()
                              for part in parts):
        raise InvalidReference
    path = root.joinpath(*parts[:-1], parts[-1] + suffix)
    if not path.resolve().is_relative_to(root):
        raise InvalidReference
    return path


def chunks(data):
    pos = 0
    while pos < len(data):
        tag, size = struct.unpack_from("<II", data, pos)
        pos += 8
        if tag & 0x80000000 or size > len(data) - pos:
            raise InvalidData("invalid_chunk")
        yield tag, data[pos:pos + size]
        pos += size


def read_chunks(path, limit):
    if path.stat().st_size > limit:
        raise InvalidData("oversize_file")
    return dict(chunks(memoryview(path.read_bytes())))


def surfaces(data):
    count, = struct.unpack_from("<I", data)
    data = bytes(data)
    pos = 4
    for _ in range(count):
        fields = []
        for _ in range(6):
            end = data.index(b"\0", pos)
            fields.append(data[pos:end].decode("cp1251"))
            pos = end + 1
        pos += 12
        yield fields[1], fields[4]
    if pos != len(data):
        raise InvalidData("invalid_surfaces")


@dataclass
class Model:
    flags: int
    materials: list
    bounds: tuple


def model_body(path):
    return dict(chunks(read_chunks(path, 256 << 20)[0x7777]))


def model_meshes(body):
    for _, data in chunks(body[0x910]):
        yield dict(chunks(data))


def model_data(path):
    body = model_body(path)
    flags, = struct.unpack_from("<I", body[0x903])
    bounds = [struct.unpack("<6f", mesh[0x1004]) for mesh in model_meshes(body)]
    if not bounds or any(not all(map(math.isfinite, box)) or any(box[i] > box[i + 3] for i in range(3))
                         for box in bounds):
        raise InvalidData("invalid_bounds")
    box = tuple((min if i < 3 else max)(b[i] for b in bounds) for i in range(6))
    return Model(flags, list(surfaces(body[0x907])), box)


def matches(name, ref, query):
    return query in name.casefold() or query.replace("/", "\\") in ref.casefold()


@dataclass
class Instance:
    name: str
    ref: str
    position: tuple
    rotation: tuple
    scale: tuple

    def matches(self, query):
        return matches(self.name, self.ref, query)


def read_scene(path, query, report, *, geometry):
    if path.stat().st_size > 128 << 20:
        raise InvalidData("invalid_scene")
    data = path.read_bytes()
    try:
        text = data.decode("utf-8-sig")
    except UnicodeDecodeError:
        text = data.decode("cp1251")
    rows = re.split(r"(?m)^[ \t]*\[object_\d+\][ \t]*\r?$", text)
    count = re.search(r"(?m)^[ \t]*objects_count[ \t]*=[ \t]*(\d+)", rows[0])
    if not count or len(rows) - 1 != int(count[1]):
        raise InvalidData("invalid_scene")
    objects = []
    refs = set()
    selected = 0
    for row in rows[1:]:
        fields = dict(re.findall(r"(?m)^[ \t]*(\w+)[ \t]*=[ \t]*([^\r\n]*)", row.split("\n[", 1)[0]))
        name = fields.get("name", "").strip()
        ref = fields.get("reference_name", "").strip().replace("/", "\\")
        match = matches(name, ref, query)
        if not name or not ref or len(name) > 512 or len(ref) > 512:
            if match:
                report("invalid_object", name=name[:128])
            continue
        if match:
            selected += 1
            refs.add(ref)
        # Geometry also needs neighbouring objects and supports outside the filter.
        if not geometry:
            continue
        try:
            vectors = [tuple(map(float, fields[k].split(","))) for k in ("position", "rotation", "scale")]
            if any(len(v) != 3 or not all(math.isfinite(x) and abs(x) <= 1e7 for x in v) for v in vectors):
                raise ValueError
            if any(abs(x) < 1e-8 for x in vectors[2]):
                raise ValueError
        except (KeyError, ValueError):
            if match:
                report("invalid_transform", name=name)
            continue
        objects.append(Instance(name, ref, *vectors))
    return objects, refs, len(rows) - 1, selected


def block_count(width, height):
    return ((width + 3) // 4) * ((height + 3) // 4)


def dx10_mip_size(fmt, width, height):
    if 70 <= fmt <= 84 or 94 <= fmt <= 99:
        # BC1 and BC4 use 8-byte blocks, other BC formats use 16.
        block = 8 if 70 <= fmt <= 72 or 79 <= fmt <= 81 else 16
        return block_count(width, height) * block
    for first, last, size in ((1, 4, 16), (5, 8, 12), (9, 22, 8), (23, 47, 4),
                              (48, 59, 2), (60, 65, 1), (67, 67, 4), (85, 86, 2), (87, 93, 4)):
        if first <= fmt <= last:
            return width * height * size
    return None


def dx10_size(header, width, height):
    """Minimum payload through the first mip of the last array slice."""
    fmt, dimension, flags, layers, _ = struct.unpack_from("<5I", header, 128)
    depth, mip_count = struct.unpack_from("<II", header, 24)
    if not layers or dimension not in (2, 3, 4) or (dimension == 2 and height != 1):
        return 0
    if flags & 4:  # Each cube has six faces.
        if dimension != 3 or width != height:
            return 0
        layers *= 6
    first = dx10_mip_size(fmt, width, height)
    if first is None:
        return None
    if dimension == 4:
        return first * depth if layers == 1 else 0
    if mip_count > max(width, height).bit_length():
        return 0
    # Each slice stores its entire mip chain before the next slice starts.
    size = first * layers
    if layers > 1:
        for i in range(1, mip_count):
            size += (layers - 1) * dx10_mip_size(fmt, max(1, width >> i), max(1, height >> i))
    return size


def check_dds(root, name):
    try:
        path = resource(root, name, ".dds")
        with path.open("rb") as stream:
            head = stream.read(148)
            length = stream.seek(0, 2)
    except FileNotFoundError:
        return "missing"
    except OSError:
        return "unreadable"
    if (len(head) < 128 or head[:4] != b"DDS " or struct.unpack_from("<I", head, 4)[0] != 124
            or struct.unpack_from("<I", head, 76)[0] != 32):
        return "invalid"
    height, width = struct.unpack_from("<II", head, 12)
    if not height or not width:
        return "invalid"
    flags, fourcc, bits = struct.unpack_from("<I4sI", head, 80)
    if not flags:
        return "invalid"
    if not flags & 4:
        if not bits:
            return "invalid"
        minimum = height * ((width * bits + 7) // 8)
    elif fourcc in (b"DXT1", b"ATI1", b"BC4U", b"BC4S"):
        minimum = block_count(width, height) * 8
    elif fourcc in (b"DXT2", b"DXT3", b"DXT4", b"DXT5", b"ATI2", b"BC5U", b"BC5S"):
        minimum = block_count(width, height) * 16
    elif fourcc == b"DX10":
        if len(head) < 148:
            return "invalid"
        size = dx10_size(head, width, height)
        if size is None:
            return "unsupported"
        if not size:
            return "invalid"
        minimum = 20 + size
    else:
        return "unsupported" if any(fourcc) else "invalid"
    if length < 128 + minimum:
        return "invalid"
    return None


def bump_name(path):
    data = read_chunks(path, 8 << 20)
    if not data:
        raise InvalidData("invalid_thm")
    # Only image, normal and terrain THMs request a bump pair in the renderer.
    if 0x814 in data and struct.unpack("<I", data[0x814])[0] not in (0, 3, 4):
        return None
    if 0x817 not in data:
        if 0x812 not in data:
            raise InvalidData("invalid_thm")
        return None
    bump = data[0x817]
    mode, = struct.unpack_from("<I", bump, 4)
    if mode in (2, 3):
        value = bytes(bump[8:])
        return value[:value.index(b"\0")].decode("cp1251").strip()
    return None


def assets(game, models, report, all_thm):
    textures = (game / "textures").resolve()
    if not textures.is_dir():
        raise InvalidData("textures_unavailable")
    try:
        data = read_chunks(resource(game, "shaders.xr"), 64 << 20)[3]
        count, = struct.unpack_from("<I", data)
        shaders = {s.decode("cp1251").casefold() for s in bytes(data[4:]).split(b"\0") if s}
        if len(shaders) != count:
            raise ValueError
    except (OSError, KeyError, ValueError, struct.error):
        shaders = None
        report("shader_library_unavailable")
    used = {}
    lods = 0
    for ref, model in models.items():
        for shader, texture in sorted(set(model.materials)):
            if not shader or (shaders is not None and shader.casefold() not in shaders):
                report("missing_shader", model=ref, shader=shader)
            if texture:
                used.setdefault(texture, ref)
            else:
                report("empty_texture", model=ref)
        if model.flags & 4:
            lods += 1
            base = "lod/lod_" + ref.replace("\\", "_").replace("/", "_")
            for name in (base, base + "_nm"):
                issue = check_dds(textures, name)
                if issue:
                    report(issue + "_lod", model=ref, texture=name)

    # Inspect scene materials first. An unused alias must not hide a scene dependency.
    names = sorted(used)
    if all_thm:
        extra = {str(p.relative_to(textures).with_suffix("")).replace("/", "\\")
                 for p in textures.rglob("*.thm")}
        names.extend(sorted(extra.difference(used)))
    checked = set()
    for name in names:
        context = {"texture": name}
        if name in used:
            context["model"] = used[name]
            try:
                issue = check_dds(textures, name)
            except InvalidReference:
                report("invalid_reference", **context)
                continue
            if issue:
                report(issue + "_dds", **context)
        try:
            bump = bump_name(resource(textures, name, ".thm"))
        except InvalidReference:
            report("invalid_reference", **context)
            continue
        except FileNotFoundError:
            report("missing_thm", **context)
            continue
        except OSError:
            report("unreadable_thm", **context)
            continue
        except (ValueError, struct.error):
            report("invalid_thm", **context)
            continue
        if bump is None or bump in checked:
            continue
        if not bump:
            report("empty_bump", **context)
            continue
        checked.add(bump)
        problems = {}
        try:
            for part in ("", "#"):
                issue = check_dds(textures, bump + part)
                if issue:
                    problems.setdefault(issue, []).append(part or "base")
        except InvalidReference:
            report("invalid_reference", bump=bump, **context)
            continue
        for issue, parts in problems.items():
            report(issue + "_bump", bump=bump, parts=parts, **context)
    return {"textures": len(used), "thmChecked": len(names), "bumpPairs": len(checked), "lods": lods}


@dataclass(frozen=True)
class ScanOptions:
    level: str
    query: str
    support: str
    all_thm: bool


class Validation:
    """One bounded lifetime per tool. Pages never combine results of different scans."""

    def __init__(self, raw, game):
        self.raw = raw.resolve()
        self.game = game.resolve()
        self.snapshots = {}
        self.lock = Lock()

    def scan(self, tool, options: ScanOptions):
        level = options.level
        if not level or len(level) > 128 or not re.fullmatch(r"[\w.-]+", level) or level in (".", ".."):
            raise InvalidData("invalid_level")
        path = resource(self.raw, "levels/" + level + "/scene_object.part")
        if not path.is_file():
            raise InvalidData("scene_not_found")
        items = []

        def report(kind, **details):
            if len(items) >= 100000:
                raise InvalidData("too_many_findings")
            items.append({"kind": kind, **details})

        objects, selected_refs, count, selected = read_scene(path, options.query, report, geometry=tool == "scene")
        refs = selected_refs.union(obj.ref for obj in objects) if selected else set()
        library = (self.raw / "objects").resolve()
        if not library.is_dir():
            raise InvalidData("objects_unavailable")
        models = {}
        skipped = 0
        for ref in sorted(refs):
            try:
                file = resource(library, ref, ".object")
                models[ref] = model_data(file)
                continue
            except FileNotFoundError:
                issue = "missing_model"
            except InvalidReference:
                issue = "invalid_reference"
            except (OSError, KeyError, ValueError, struct.error):
                issue = "invalid_model"
            if ref in selected_refs:
                report(issue, model=ref)
            else:
                skipped += 1
        stats = {"level": level, "objects": count, "selected": selected, "models": len(refs)}
        if skipped:
            stats["skippedContextModels"] = skipped
        if tool == "asset":
            stats.update(assets(self.game, models, report, options.all_thm))
        elif selected:
            def meshes(ref):
                return model_meshes(model_body(resource(library, ref, ".object")))

            stats.update(scene_checks.check(objects, options.query, options.support, models, meshes, report))
        elif options.support:
            stats.update(supports=0, probed=0, hits=0)
        stats.update(snapshot=token_hex(6), counts=dict(Counter(i["kind"] for i in items)))
        return stats, items

    def run(self, tool, level, *, query="", support="", all_thm=False, kind="", limit=0, offset=0, snapshot=None):
        if not 0 <= limit <= 20 or offset < 0 or offset and (not limit or not snapshot):
            return {"error": "invalid_page"}
        if len(query) > 128 or len(support) > 128 or len(kind) > 64:
            return {"error": "invalid_filter"}
        options = ScanOptions(level=level, query=query.casefold(), support=support.casefold(), all_thm=all_thm)
        with self.lock:
            if not snapshot:
                try:
                    stats, items = self.scan(tool, options)
                except InvalidData as error:
                    return {"error": str(error)}
                except scene_checks.PairLimit:
                    return {"error": "too_many_pairs"}
                except (OSError, ValueError, struct.error, RuntimeError):
                    return {"error": "scan_failed"}
                self.snapshots[tool] = options, stats, items
            else:
                previous = self.snapshots.get(tool)
                if not previous or options != previous[0] or snapshot != previous[1]["snapshot"]:
                    return {"error": "stale_snapshot"}
                _, stats, items = previous
            if kind:
                items = [i for i in items if i["kind"] == kind]
            result = {**stats, "total": len(items)}
            if limit:
                result["items"] = items[offset:offset + limit]
                if offset + limit < len(items):
                    result["nextOffset"] = offset + limit
            return result


def register_tools(server, root: Path, game_data: Path | None) -> None:
    validation = Validation(root / "rawdata", game_data or root / "gamedata")

    async def validate(tool, level, **filters) -> CallToolResult:
        result = await asyncio.to_thread(validation.run, tool, level, **filters)
        text = TextContent(type="text", text=json.dumps(result, ensure_ascii=False, separators=(",", ":")))
        return CallToolResult(content=[text], structuredContent=result)

    @server.tool()
    async def scene_validate(level: str, query: str = "", support: str = "", kind: str = "",
                             limit: int = 0, offset: int = 0, snapshot: str | None = None
                             ) -> Annotated[CallToolResult, dict[str, Any]]:
        """Check saved static objects for duplicates and overlap risks. Query and optional ground support
        match name/model substrings. Summary by default. Repeat filters with snapshot and limit 1–20 for pages."""
        return await validate("scene", level, query=query, support=support, kind=kind,
                              limit=limit, offset=offset, snapshot=snapshot)

    @server.tool()
    async def asset_validate(level: str, query: str = "", allThm: bool = False, kind: str = "",
                             limit: int = 0, offset: int = 0, snapshot: str | None = None
                             ) -> Annotated[CallToolResult, dict[str, Any]]:
        """Check saved level models, shaders, DDS, THM, bumps and LODs. Query by object/model substring.
        allThm includes unrelated THMs. Summary by default. Repeat filters with snapshot and limit 1–20 for pages."""
        return await validate("asset", level, query=query, all_thm=allThm, kind=kind,
                              limit=limit, offset=offset, snapshot=snapshot)
