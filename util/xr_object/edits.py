"""Apply explicitly reviewed changes to selected chunks, without renumbering faces."""

import hashlib
import struct

import numpy as np

from audit import edge_bits, manifold_edges
from object_format import ObjectFile, SFACE, SG, SURFACES, VMAPS, require


def digest(data):
    return hashlib.sha256(data).hexdigest()


def fields(entry, *names):
    require(isinstance(entry, dict) and set(entry) == set(names),
            f"Expected exactly these fields: {', '.join(names)}")


def index(value, length):
    require(type(value) is int and 0 <= value < length, f"Index out of range: {value!r}")
    return value


def assign(mesh, operations, surfaces):
    groups = dict(mesh.groups)
    seen = set()
    for op in operations:
        fields(op, "op", "surface", "faces")
        name, faces = op["surface"], op["faces"]
        require(isinstance(name, str) and name in surfaces, f"Unknown surface: {name!r}")
        require(isinstance(faces, list) and faces, "Expected a non-empty face list")
        for face in faces:
            index(face, len(mesh.faces))
            require(mesh.material[face] == -1 and face not in seen,
                    f"Face {face} is already assigned")
            seen.add(face)
        groups[name] = np.sort(np.concatenate((groups.get(name, []), faces))).astype("<u4")
    require(len(groups) <= 65535, "Too many surface groups")
    payload = bytearray(struct.pack("<H", len(groups)))
    for name, ids in groups.items():
        payload.extend(name.encode("cp1251") + b"\0")
        payload.extend(struct.pack("<I", len(ids)))
        payload.extend(ids.tobytes())
    mesh.parts[SFACE] = bytes(payload)
    return len(seen)


def change_uv(mesh, operations):
    # A referenced UV value may be shared across corners or across several VMRefs.
    # Write only when *all* users explicitly request the same new coordinate.
    updates = {}
    seen = set()
    for op in operations:
        fields(op, "op", "face", "values")
        face = index(op["face"], len(mesh.faces))
        require(face not in seen, f"Duplicate UV edit for {face}")
        seen.add(face)
        values = np.asarray(op["values"])
        require(values.shape == (3, 2) and values.dtype.kind in "iuf", "Expected three UV pairs")
        require(np.isfinite(values).all() and np.max(np.abs(values)) <= np.finfo(np.float32).max,
                "UV must fit in float32")
        values = values.astype("<f4")
        u, v = values[1:].astype(float) - values[0]
        require(u[0] * v[1] != u[1] * v[0], f"Degenerate UV on face {face}")
        for key, value, old in zip(mesh.uv_ids[face], values, mesh.uv[face]):
            if np.array_equal(value, old):
                continue
            previous, count = updates.get(key, (value, 0))
            require(np.array_equal(previous, value), f"Conflicting edits for UV {key}")
            updates[key] = (value, count + 1)
    uses = np.bincount(mesh.uv_ids.ravel())
    end = np.cumsum([len(values) for _, values in mesh.maps])
    payload = bytearray(mesh.parts[VMAPS])
    for key, (value, count) in updates.items():
        require(uses[key] == count, f"UV {key} is shared with other corners")
        map_id = end.searchsorted(key, side="right")
        offset, values = mesh.maps[map_id]
        start = int(offset + 8 * (key - end[map_id] + len(values)))
        payload[start:start + 8] = value.tobytes()
    mesh.parts[VMAPS] = bytes(payload)
    return len(updates)


def change_edges(mesh, operations):
    require(mesh.sg is not None, "Missing smoothing groups")
    a, b, consistent, _ = manifold_edges(mesh.faces)
    size = len(mesh.faces)
    keys = (a // 3) * size + b // 3
    order = keys.argsort()
    keys = keys[order]
    seen = set()
    result = mesh.sg.copy()
    for op in operations:
        fields(op, "op", "faces", "soft")
        faces = op["faces"]
        require(isinstance(faces, list) and len(faces) == 2 and type(op["soft"]) is bool,
                "Expected two adjacent face IDs and a boolean soft flag")
        i, j = sorted(index(face, size) for face in faces)
        key = i * size + j
        require(i != j and key not in seen, f"Repeated edge {faces}")
        seen.add(key)
        lo, hi = keys.searchsorted(key), keys.searchsorted(key, side="right")
        require(hi - lo == 1 and consistent[order[lo]], f"Ambiguous or invalid edge {faces}")
        require(((int(mesh.sg[i]) ^ int(mesh.sg[j])) & 8) == 0, f"Backface conflict {faces}")
        corners = np.array([a[order[lo]], b[order[lo]]])
        bits = edge_bits(mesh.sg, corners)
        if op["soft"]:
            result[[i, j]] &= ~bits
        else:
            result[[i, j]] |= bits
    mesh.parts[SG] = result.tobytes()
    return int((result != mesh.sg).sum())


def change_shaders(obj, entries):
    # SURFACES3 is shared by every mesh in an object. Never match by texture alone.
    require(isinstance(entries, list), "Expected surfaces list")
    changes = []
    seen = set()
    for entry in entries:
        fields(entry, "name", "shader", "compiler")
        name = entry["name"]
        require(isinstance(name, str) and name in obj.surfaces and name not in seen,
                f"Unknown or repeated surface: {name!r}")
        seen.add(name)
        surface = obj.surfaces[name]
        before = {key: surface[key] for key in ("shader", "compiler")}
        after = {key: entry[key] for key in before}
        for value in after.values():
            require(isinstance(value, str) and value.isprintable() and value.strip()
                    and len(value.encode("cp1251")) < 128, f"Invalid shader name: {value!r}")
        require(before != after, f"Unchanged shader pair for {name!r}")
        affected = {str(idx): len(mesh.groups[name]) for idx, mesh in obj.meshes.items()
                    if name in mesh.groups}
        require(affected, f"Unused surface: {name!r}")
        changes.append(dict(surface=name, before=before, after=after, faces_by_mesh=affected))
        surface.update(after)
    if changes:
        blocks = [struct.pack("<I", len(obj.surfaces))]
        for name, surface in obj.surfaces.items():
            for value in (name, surface["shader"], surface["compiler"], surface["material"],
                          surface["texture"], surface["uv"]):
                blocks.append(value.encode("cp1251") + b"\0")
            blocks.append(struct.pack("<III", surface["flags"], surface["fvf"], surface["channels"]))
        obj.body[SURFACES] = b"".join(blocks)
    return changes


def split_surface(obj, mesh, op):
    """Give a reviewed subset its own shader pair, keeping the original UV map and game material."""
    fields(op, "op", "surface", "name", "faces", "shader", "compiler")
    source, name = op["surface"], op["name"]
    require(isinstance(source, str) and source in mesh.groups, "Unknown source surface")
    require(isinstance(name, str) and name.isprintable() and name.strip()
            and len(name.encode("cp1251")) < 128 and name.casefold() not in
            {key.casefold() for key in obj.surfaces}, "Invalid or existing surface name")
    require(isinstance(op["faces"], list) and op["faces"], "Expected a non-empty face list")
    selected = {index(i, len(mesh.faces)) for i in op["faces"]}
    require(len(selected) == len(op["faces"]) and selected < set(mesh.groups[source]),
            "Select a unique proper subset of one surface")
    require(len(mesh.groups) < 65535, "Too many surface groups")
    obj.surfaces[name] = obj.surfaces[source].copy()
    ids = mesh.groups[source]
    mask = np.isin(ids, list(selected))
    mesh.groups[source] = ids[~mask]
    mesh.groups[name] = ids[mask]
    blocks = [struct.pack("<H", len(mesh.groups))]
    for key, group in mesh.groups.items():
        blocks.extend([key.encode("cp1251") + b"\0", struct.pack("<I", len(group)), group.tobytes()])
    mesh.parts[SFACE] = b"".join(blocks)
    return change_shaders(obj, [{key: op[key] for key in ("name", "shader", "compiler")}])[0]


def apply_plan(data, plan):
    if isinstance(plan, dict) and "surfaces" in plan:
        fields(plan, "sha256", "meshes", "surfaces")
    else:
        fields(plan, "sha256", "meshes")
    require(plan["sha256"] == digest(data), "Input SHA-256 differs from the reviewed file")
    require(isinstance(plan["meshes"], list), "Expected meshes list")
    obj = ObjectFile(data)
    seen = set()
    changes = []
    for entry in plan["meshes"]:
        fields(entry, "id", "name", "operations")
        number = index(entry["id"], len(obj.meshes))
        mesh = obj.meshes[number]
        require(number not in seen and entry["name"] == mesh.name, f"Invalid mesh {number}")
        seen.add(number)
        groups = {"assign": [], "uv": [], "edge": [], "split_surface": []}
        require(isinstance(entry["operations"], list), "Expected operations list")
        for op in entry["operations"]:
            require(isinstance(op, dict) and isinstance(op.get("op"), str)
                    and op["op"] in groups, f"Unknown operation on mesh {number}")
            groups[op["op"]].append(op)
        if not entry["operations"]:
            continue
        change = dict(id=number, name=mesh.name)
        if groups["split_surface"]:
            require(not groups["assign"], "Split and assign surfaces in separate plans")
            change["splits"] = [split_surface(obj, mesh, op) for op in groups["split_surface"]]
        if groups["assign"]:
            change["assigned_faces"] = assign(mesh, groups["assign"], obj.surfaces)
        if groups["uv"]:
            change["uv_values"] = change_uv(mesh, groups["uv"])
        if groups["edge"]:
            change["changed_sg_faces"] = change_edges(mesh, groups["edge"])
        changes.append(change)
    changes.extend(change_shaders(obj, plan.get("surfaces", [])))
    require(changes, "No operations specified")
    result = obj.encode()
    require(result != data, "No effective changes")
    check = ObjectFile(result)
    require(check.encode() == result, "Modified file did not round-trip")
    require(check.surfaces == obj.surfaces, "Surface table mismatch")
    for number, mesh in obj.meshes.items():
        require(check.meshes[number].parts == mesh.parts, f"Chunk mismatch on mesh {number}")
    return result, changes
