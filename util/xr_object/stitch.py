"""Conservative stitching of boundary edges in editable scene objects."""

from collections import defaultdict
import json
import struct

import numpy as np

from audit import geometry
from edits import digest
from joints import editable
from object_format import BBOX, VERTS, DynamicObject, ObjectFile, require
from refinement import quality, rotated, safe_pair
from scene_objects import scene_objects
from topology import Edges, map_name, position_ids, write_mesh


def split_junctions(mesh, allowed):
    """Match a single long boundary edge against two reversed, connected edges."""
    if allowed is None or not len(mesh.faces) or len(np.unique(mesh.faces)) != len(mesh.vertices):
        return []
    pos = position_ids(mesh.vertices)
    welded = pos[mesh.faces]
    edges = Edges(welded)
    start = welded.ravel()
    end = np.roll(welded, -1, axis=1).ravel()
    outgoing = defaultdict(dict)
    for e in edges.boundary.tolist():
        if allowed[e // 3]:
            outgoing[start[e]][end[e]] = e

    points, normals, _ = geometry(mesh)
    size = len(pos)
    existing = np.sort(np.minimum(start, end) * size + np.maximum(start, end))
    reserved = set()
    parents, children, coords, flags = [], [], [], []
    faces, uv, sg = mesh.faces.copy(), mesh.uv.copy(), mesh.sg.copy()
    duplicates = []
    used = set()
    for a, targets in outgoing.items():
        for b, ab in targets.items():
            i = ab // 3
            matches = []
            for mid, bm in outgoing.get(b, {}).items():
                ma = outgoing.get(mid, {}).get(a)
                if ma is None or len({i, bm // 3, ma // 3}) < 3:
                    continue
                x, y, z = (points[e // 3, e % 3] for e in (ab, bm, ma))
                axis = y - x
                t = float((z - x) @ axis / max(axis @ axis, 1e-30))
                if 0 < t < 1 and np.linalg.norm(x + t * axis - z) <= .00015:
                    matches.append((bm, ma, t))
            if len(matches) != 1:
                continue
            bm, ma, t = matches[0]
            ids = {i, bm // 3, ma // 3}
            if used & ids:
                continue
            (v0, v1, tip), (u, v, w), bits = rotated(mesh, ab)
            # Evaluate the two new contacts separately. An open edge has no
            # smoothing neighbour yet. Preserve a crease at orthogonal joins
            # even if neither of the original boundary flags was hard.
            halves = []
            for edge in (ma, bm):
                j = edge // 3
                cosine = normals[j] @ normals[i]
                if bits[0] or rotated(mesh, edge)[2][0]:
                    halves.append(bits[0])
                elif abs(cosine) < .01:
                    halves.append(1)
                elif mesh.material[j] == mesh.material[i] and cosine >= .99999:
                    halves.append(0)
                else:
                    break
            if len(halves) != 2:
                continue
            mid = mesh.faces[ma // 3, ma % 3]
            # Keep an existing index seam when the sheets are detached.
            detached = (mid != mesh.faces[bm // 3, (bm + 1) % 3] or
                        v0 != mesh.faces[ma // 3, (ma + 1) % 3] or v1 != mesh.faces[bm // 3, bm % 3])
            key = min(pos[mid], pos[tip]) * size + max(pos[mid], pos[tip])
            at = existing.searchsorted(key)
            if key in reserved or (at < len(existing) and existing[at] == key):
                continue
            pair = np.array([[v0, mid, tip], [mid, v1, tip]], dtype="<u4")
            interp = u + t * (v - u)
            values = np.array([[u, interp, w], [interp, v, w]], dtype="<f4")
            xyz = mesh.vertices[pair].astype(float)
            if not safe_pair(xyz, values, normals[i]) or quality(xyz).min() < .001:
                continue
            if detached:
                pair[0, 1] = pair[1, 0] = len(mesh.vertices) + len(duplicates)
                duplicates.append(mid)
            reserved.add(key)
            used.update(ids)
            faces[i], uv[i], sg[i] = pair[0], values[0], halves[0] | (bits[2] << 2)
            parents.append(i)
            children.append(pair[1])
            coords.append(values[1])
            flags.append(halves[1] | (bits[1] << 1))

    if parents:
        write_mesh(mesh, map_name(mesh), np.r_[np.arange(len(faces)), parents],
                   np.vstack((mesh.vertices, mesh.vertices[duplicates])), np.vstack((faces, children)), np.concatenate((uv, coords)),
                   np.concatenate((sg, np.asarray(flags, dtype="<u4"))))
    return parents


def candidates(objects, placements, tolerance, allow_cutout):
    try:
        from scipy.spatial import cKDTree
    except ImportError as error:
        raise ValueError("stitch needs scipy") from error
    rows, tags = [], []
    for name, obj in objects.items():
        matrix, offset = placements[name]
        for number, mesh in obj.meshes.items():
            allowed = editable(mesh, obj.surfaces, allow_cutout=allow_cutout)
            if allowed is None or not len(mesh.faces):
                continue
            ix = Edges(position_ids(mesh.vertices)[mesh.faces]).boundary
            ix = ix[allowed[ix // 3]]
            a = mesh.faces.ravel()[ix]
            b = mesh.faces[ix // 3, (ix + 1) % 3]
            ends = mesh.vertices[np.stack((a, b), 1)] @ matrix + offset
            keep = np.linalg.norm(ends[:, 0] - ends[:, 1], axis=1) > 2 * tolerance
            rows.append(ends[keep])
            tags.extend((name, number, int(e)) for e in ix[keep])
    if not tags:
        return {}
    points = np.concatenate(rows)
    i, j = cKDTree(points.mean(1)).query_pairs(tolerance, output_type="ndarray").T
    gap = np.linalg.norm(points[i] - points[j, ::-1], axis=2).max(1)
    return {(tags[a], tags[b]): float(d) for a, b, d in zip(i, j, gap) if 1e-6 < d <= tolerance}


def endpoints(objects, tag):
    name, number, edge = tag
    mesh = objects[name].meshes[number]
    return mesh.vertices[mesh.faces[edge // 3, [edge % 3, (edge + 1) % 3]]]


def align(objects, placements, pairs, allow_cutout):
    # Collect all targets first. An anchor must not move in a second pair.
    targets = defaultdict(dict)
    for moving, fixed in pairs:
        name = moving[0]
        matrix, offset = placements[name]
        other, origin = placements[fixed[0]]
        source = endpoints(objects, moving)
        anchor = endpoints(objects, fixed)[::-1]
        world = anchor @ other + origin
        local = ((world - offset) @ np.linalg.inv(matrix)).astype("<f4")
        require(np.max(np.linalg.norm(local @ matrix + offset - world, axis=1)) < .0001,
                "Insufficient precision at seam")
        for key, dest in ((name, zip(source, local)), (fixed[0], zip(anchor, anchor))):
            for old, new in dest:
                previous = targets[key].setdefault(tuple(old), new)
                require(np.array_equal(previous, new), "Conflicting seam targets")

    changes = defaultdict(dict)
    for name, mapping in targets.items():
        mapping = {old: new for old, new in mapping.items() if not np.array_equal(old, new)}
        if not mapping:
            continue
        obj = objects[name]
        for number, mesh in obj.meshes.items():
            v = mesh.vertices.copy()
            for old, new in mapping.items():
                v[(mesh.vertices == old).all(1)] = new
            moved = np.flatnonzero(np.any(v != mesh.vertices, axis=1))
            if not len(moved):
                continue
            allowed = editable(mesh, obj.surfaces, allow_cutout=allow_cutout)
            affected = np.isin(mesh.faces, moved).any(1)
            require(allowed is not None and allowed[affected].all(), f"Protected faces in {name}/{number}")
            mesh.parts[VERTS] = struct.pack("<I", len(v)) + v.tobytes()
            if not np.array_equal(v.min(0), mesh.vertices.min(0)) or not np.array_equal(v.max(0), mesh.vertices.max(0)):
                mesh.parts[BBOX] = np.stack((v.min(0), v.max(0))).tobytes()
            changes[name][number] = moved.tolist()
    return changes


def validate(before, after, parents):
    for number, mesh in before.meshes.items():
        new = after.meshes[number]
        extra = parents.get(number, [])
        ids = np.r_[np.arange(len(mesh.faces)), np.asarray(extra, int)]
        same = np.ones(len(mesh.faces), bool)
        same[extra] = False
        require(np.array_equal(mesh.material[ids], new.material), "Surface mismatch")
        if not extra and np.array_equal(mesh.vertices, new.vertices) and mesh.parts == new.parts:
            continue
        for attr in ("faces", "uv", "sg"):
            require(np.array_equal(getattr(mesh, attr)[same], getattr(new, attr)[:len(same)][same]),
                    f"Unexpected {attr} change")
        _, normals, area = geometry(mesh)
        _, updated, sizes = geometry(new)
        changed = np.any(mesh.vertices[mesh.faces[ids]] != new.vertices[new.faces], axis=(1, 2))
        require((sizes[changed] >= 1e-6).all() and
                (sizes[changed] >= .0001 * area[ids[changed]]).all() and
                ((normals[ids[changed]] * updated[changed]).sum(1) > .99).all(),
                f"Unsafe triangle in mesh {number}")
        for welded in (False, True):
            def indices(m):
                return position_ids(m.vertices)[m.faces] if welded else m.faces
            old, current = (Edges(indices(m)).stats for m in (mesh, new))
            # One extra raw boundary edge per subdivided index seam.
            allowance = 0 if welded else len(new.vertices) - len(mesh.vertices)
            require(current["boundary"] <= old["boundary"] + allowance and
                    all(current[k] <= old[k] for k in ("multi", "winding")),
                    f"Topology regression in mesh {number} {mesh.name} {old} {current}")


def scene_stats(objects, placements):
    vertices, faces = [], []
    base = 0
    for name, obj in objects.items():
        matrix, pos = placements[name]
        for mesh in obj.meshes.values():
            vertices.append((mesh.vertices @ matrix + pos).astype("<f4"))
            faces.append(mesh.faces.astype(np.int64) + base)
            base += len(mesh.vertices)
    ids = position_ids(np.concatenate(vertices))
    return Edges(ids[np.concatenate(faces)]).stats


def run(args, folder):
    root = args.objects.resolve()
    scope = args.source.resolve()
    require(scope.is_relative_to(root) and scope.is_dir(), "Expected directory in object library")
    require(0 < args.distance <= .05, "Distance must be in (0, 0.05] metres")
    objects, placements, sources, skipped = {}, {}, {}, {}
    for path, instances in sorted(scene_objects(args.scene, root).items()):
        if path.parent != scope and not (args.recursive and path.is_relative_to(scope)):
            continue
        name = path.relative_to(root).as_posix()
        if len(instances) != 1:
            skipped[name] = "multiple placements"
            continue
        _, matrix, pos = instances[0]
        if np.linalg.det(matrix) <= 1e-9:
            skipped[name] = "mirrored or singular"
            continue
        data = path.read_bytes()
        try:
            obj = ObjectFile(data)
        except DynamicObject:
            skipped[name] = "dynamic"
            continue
        require(obj.encode() == data, f"Round trip failed for {name}")
        sources[name] = data
        objects[name] = obj
        placements[name] = matrix.astype(float), pos.astype(float)
    require(objects, "No editable scene objects in scope")
    hashes = {name: digest(data) for name, data in sources.items()}
    found = candidates(objects, placements, args.distance, args.allow_cutout)
    transforms = {name: digest(matrix.tobytes() + pos.tobytes())
                  for name, (matrix, pos) in placements.items()}
    plan = {"sources": hashes, "transforms": transforms, "pairs": []}
    if args.plan:
        plan = json.loads(args.plan.read_text(encoding="utf-8-sig"))
        require(isinstance(plan, dict) and plan.get("sources") == hashes and plan.get("transforms") == transforms,
                "Source set, placement or hashes changed")
    pairs = []
    require(isinstance(plan.get("pairs"), list), "Expected list of pairs")
    for entry in plan["pairs"]:
        require(isinstance(entry, dict), "Invalid pair")
        for field in ("move", "anchor"):
            tag = entry.get(field)
            require(isinstance(tag, list) and len(tag) == 3 and isinstance(tag[0], str)
                    and all(type(index) is int for index in tag[1:]), "Invalid edge reference")
        a, b = tuple(entry["move"]), tuple(entry["anchor"])
        require((a, b) in found or (b, a) in found, f"Invalid boundary pair {a}, {b}")
        pairs.append((a, b))
    before = scene_stats(objects, placements)
    moves = align(objects, placements, pairs, args.allow_cutout)
    report = {"skipped": skipped, "candidates": len(found), "pairs": len(pairs), "changed": {}}
    for name, obj in objects.items():
        result = ObjectFile(obj.encode()) if name in moves else obj
        if name in moves:
            validate(ObjectFile(sources[name]), result, {})
        splits = defaultdict(list)
        # One face can be involved in several junctions. Recompute adjacency
        # between passes. Child IDs remain stable because faces are appended.
        for _ in range(8):
            current = {}
            for number, mesh in result.meshes.items():
                parents = split_junctions(mesh, editable(mesh, result.surfaces))
                if parents:
                    current[number] = parents
                    splits[number].extend(parents)
            if not current:
                break
            previous = result
            result = ObjectFile(previous.encode())
            validate(previous, result, current)
        if name not in moves and not splits:
            continue
        blob = result.encode()
        objects[name] = result
        report["changed"][name] = dict(vertices=moves.get(name, {}), splits=splits, sha256=digest(blob))
        if not args.preview:
            dest = folder / "changed" / name
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(blob)
            require(dest.read_bytes() == blob, "Output mismatch")
    for a, b in pairs:
        left, right = endpoints(objects, a), endpoints(objects, b)
        mat, pos = placements[a[0]]
        other, offset = placements[b[0]]
        require(np.max(np.linalg.norm((left @ mat + pos) - (right[::-1] @ other + offset), axis=1)) < .0001,
                "Split or alignment invalidated reviewed pair")
    after = scene_stats(objects, placements)
    require(all(after[key] <= before[key] for key in before),
            f"Scene topology regression: {before} -> {after}")
    report.update(before=before, after=after,
                  junctions=sum(len(ids) for record in report["changed"].values()
                                for ids in record["splits"].values()))
    suggestions = [dict(move=a, anchor=b, distance=d) for (a, b), d in sorted(found.items())]
    for file, value in (("plan", plan), ("candidates", suggestions), ("summary", report)):
        (folder / (file + ".json")).write_text(json.dumps(value, indent=2, ensure_ascii=False), encoding="utf8")
    return len(report["changed"])
