"""Conservative repairs for static meshes. All decisions use original corner attributes."""

from collections import defaultdict
import struct

import numpy as np

from audit import geometry
from object_format import (BBOX, FACES, FLAGS, MESH_VERSION, NAME, NORMALS, SFACE, SG, VERTS,
                           VMAPS, VMREFS, ObjectFile, Reader, require)
from profiles import connected, dot


def next_corner(corner):
    return corner - corner % 3 + (corner + 1) % 3


class Edges:
    """Group uses of each undirected edge without assuming two incident faces."""

    def __init__(self, faces):
        v = faces.ravel().astype(np.int64)
        w = np.roll(faces, -1, axis=1).ravel()
        key = np.minimum(v, w) * (int(v.max()) + 1) + np.maximum(v, w)
        order = key.argsort(kind="stable")
        offsets = np.flatnonzero(np.r_[True, np.diff(key[order]) != 0, True])
        counts = np.diff(offsets)
        start = offsets[:-1][counts == 2]
        self.a, self.b = order[start], order[start + 1]
        self.ok = (v[self.a] == w[self.b]) & (v[self.a] != w[self.a])
        self.multi = order[np.repeat(counts > 2, counts)]
        self.boundary = order[offsets[:-1][counts == 1]]
        self.stats = dict(multi=int((counts > 2).sum()), winding=int((~self.ok).sum()),
                          boundary=len(self.boundary))

    def conflicts(self):
        return np.r_[self.multi, self.a[~self.ok], self.b[~self.ok]]


def position_ids(vertices):
    return np.unique(vertices, axis=0, return_inverse=True)[1].ravel()


def removals(mesh, area):
    # Canonical cyclic order preserves orientation. Require matching vertex IDs,
    # surface, corner UVs and edge hardness. Never collapse an opposite side.
    f = mesh.faces
    rows = np.arange(len(f))[:, None]
    order = (f.argmin(axis=1)[:, None] + np.arange(3)) % 3
    eligible = (mesh.material >= 0) & (mesh.sg <= 7)
    zero = eligible & (area == 0)
    repeat = np.zeros(len(f), dtype=bool)
    ids = np.flatnonzero(eligible & ~zero)
    if len(ids):
        oriented = np.ascontiguousarray(f[rows, order]).view("V12").ravel()
        ids = ids[oriented[ids].argsort(kind="stable")]
        hit = np.flatnonzero(oriented[ids[1:]] == oriented[ids[:-1]])
        for i, j in zip(ids[hit], ids[hit + 1]):
            if mesh.material[i] != mesh.material[j]:
                continue
            if not np.array_equal(mesh.uv[i, order[i]], mesh.uv[j, order[j]]):
                continue
            if np.array_equal((mesh.sg[i] >> order[i]) & 1, (mesh.sg[j] >> order[j]) & 1):
                repeat[j] = True
    # Never erase an entire surface, even if its last triangle has zero area.
    for faces in mesh.groups.values():
        if (zero[faces] | repeat[faces]).all():
            zero[faces] = False
    return zero, repeat


def orientation(edges, points, material, normals, uv, sg, area, two_sided):
    """Prefer a consistent closed shell. Never infer the front of an open sheet by area."""
    count = len(points)
    flips = np.zeros(count, dtype=bool)
    if edges.ok.all():
        return flips
    left, right = edges.a // 3, edges.b // 3
    parts = connected(count, left, right)
    open_part = np.zeros(count, dtype=bool)
    open_part[parts[np.r_[edges.boundary, edges.multi] // 3]] = True
    suspect = np.zeros(count, dtype=bool)
    suspect[parts[left[~edges.ok]]] = True
    closed = ~open_part[parts]
    graph = defaultdict(list)
    for edge in np.flatnonzero(closed[left] & suspect[parts[left]]):
        a, b = left[edge], right[edge]
        graph[a].append((b, not edges.ok[edge]))
        graph[b].append((a, not edges.ok[edge]))
    for root in np.flatnonzero(suspect & ~open_part):
        queue = [root]
        reverse = {root: False}
        possible = True
        for current in queue:
            for neighbor, opposite in graph[current]:
                expected = reverse[current] ^ opposite
                if neighbor not in reverse:
                    queue.append(neighbor)
                    reverse[neighbor] = expected
                elif reverse[neighbor] != expected:
                    possible = False
        ids = np.asarray(queue)
        if not possible or len(ids) < 4 or np.any(two_sided[ids] | (material[ids] < 0) |
                                                 (sg[ids] > 7) | (area[ids] <= 1e-6)):
            continue
        change = np.array([reverse[face] for face in ids])
        share = area[ids[change]].sum() / area[ids].sum()
        if share > 0.5:
            change = ~change
            share = 1 - share
        if share >= 0.25:
            continue
        xyz = points[ids] - points[ids].mean(axis=(0, 1))
        volumes = dot(np.cross(xyz[:, 0], xyz[:, 1]), xyz[:, 2])
        volume = np.sum(volumes * np.where(change, -1, 1)) / 6
        if volume > 1e-7 * np.ptp(xyz, axis=(0, 1)).max() ** 3:
            flips[ids[change]] = True

    # A locally inverted interior triangle must agree with all three neighbors
    # on material and UV and have no competing orientation conflict nearby.
    a, b = edges.a[~edges.ok], edges.b[~edges.ok]
    i, j = a // 3, b // 3
    coords = uv.reshape(-1, 2)
    support = (material[i] == material[j]) & (material[i] >= 0)
    support &= (sg[i] <= 7) & (sg[j] <= 7) & (area[i] > 1e-6) & (area[j] > 1e-6)
    support &= dot(normals[i], normals[j]) < -0.999
    support &= (coords[a] == coords[b]).all(axis=1)
    support &= (coords[next_corner(a)] == coords[next_corner(b)]).all(axis=1)
    # The three neighbors must be independently oriented, not part of a folded pair.
    conflicts = np.bincount(np.r_[i, j], minlength=count)
    single = np.r_[conflicts[j[support]], conflicts[i[support]]] == 1
    votes = np.r_[i[support], j[support]][single]
    return flips | ((np.bincount(votes, minlength=count) == 3) & ~closed & ~two_sided)


def split_fans(faces, positions, sg, material, normals, uv):
    indexed = Edges(faces)
    welded = Edges(positions[faces])
    # Keep every unambiguous indexed adjacency, including material and UV seams.
    a, b = indexed.a[indexed.ok], indexed.b[indexed.ok]
    # Stitch a pair of open boundaries only at exactly coincident endpoints.
    # Avoid welds anywhere incident to an ambiguous geometric edge.
    open_edge = np.zeros(faces.size, dtype=bool)
    open_edge[indexed.boundary] = True
    c, d = welded.a, welded.b
    candidate = welded.ok & open_edge[c] & open_edge[d]
    c, d = c[candidate], d[candidate]
    i, j = c // 3, d // 3
    allowed = (material[i] == material[j]) & (material[i] >= 0)
    allowed &= (sg[i] <= 7) & (sg[j] <= 7) & (dot(normals[i], normals[j]) > 0.99996)
    coords = uv.reshape(-1, 2)
    allowed &= (coords[c] == coords[next_corner(d)]).all(axis=1)
    allowed &= (coords[d] == coords[next_corner(c)]).all(axis=1)
    p = positions[faces.ravel()]
    ambiguous = welded.conflicts()
    blocked = np.zeros(len(positions), dtype=bool)
    blocked[p[np.r_[ambiguous, next_corner(ambiguous)]]] = True
    allowed &= ~blocked[p[c]] & ~blocked[p[d]]
    a, b = np.r_[a, c[allowed]], np.r_[b, d[allowed]]
    fans = connected(faces.size, np.r_[a, next_corner(a)], np.r_[next_corner(b), b])

    # Keep the initial order wherever possible. Extra fans get distinct point IDs.
    roots = np.flatnonzero(fans == np.arange(len(fans)))
    vertex = faces.ravel()[roots]
    order = vertex.argsort(kind="stable")
    owners = vertex[order]
    first = np.r_[True, owners[1:] != owners[:-1]]
    sequence = np.r_[order[first], order[~first]]
    indices = np.empty(len(fans), dtype="<u4")
    indices[roots[sequence]] = np.arange(len(sequence))
    result = indices[fans].reshape(-1, 3)
    referenced = len(np.unique(faces))
    stats = dict(split_vertices=int((~first).sum()), joined_edges=int(allowed.sum()),
                 unused_vertices=len(positions) - referenced,
                 welded_vertices=referenced - int(first.sum()))
    return result, vertex[sequence], welded, stats


def harden_ambiguous(sg, material, welded):
    # Optimizing the object in the editor or xrLC can weld the split points again.
    # A soft connection across an ambiguous edge would then mix unrelated normals.
    edges = welded.conflicts()
    ids = edges // 3
    eligible = (sg[ids] <= 7) & (material[ids] >= 0)
    edges = edges[eligible]
    bits = np.left_shift(np.uint32(1), (edges % 3).astype(np.uint32))
    changed = (sg[edges // 3] & bits) == 0
    np.bitwise_or.at(sg, edges // 3, bits)
    return int(changed.sum())


def map_name(mesh):
    reader = Reader(mesh.parts[VMAPS])
    names = set()
    for _ in range(reader.count()):
        names.add(reader.string())
        _, poly, _, count = reader.unpack("<BBBI")
        reader.take((3 + poly) * count * 4)
    reader.finish()
    return names.pop() if len(names) == 1 else None


def remap_uv(faces, uv, name):
    # Mirror CEditableMesh::RebuildVMaps. It writes one reference per corner,
    # including repeated UVs. Sharing a VMRef would overwrite the previous polygon ID.
    vertices = faces.ravel()
    _, first = np.unique(vertices, return_index=True)
    values = uv.reshape(-1, 2)
    per_point = values[first]
    separate = np.flatnonzero(np.arange(len(vertices)) != first[vertices])
    refs = vertices.copy()
    refs[separate] = len(first) + np.arange(len(separate))
    records = np.zeros(len(first) + len(separate),
                       dtype=[("count", "u1"), ("map", "<u4"), ("index", "<u4")])
    records["count"] = 1
    records["index"][:len(first)] = np.arange(len(first))
    records["map"][len(first):] = 1
    records["index"][len(first):] = np.arange(len(separate))

    def header(poly, size):
        return name.encode("cp1251") + b"\0" + struct.pack("<BBBI", 2, poly, 0, size)

    maps = [struct.pack("<I", 2 if len(separate) else 1),
            header(0, len(first)), per_point.tobytes(), np.arange(len(first), dtype="<u4").tobytes()]
    if len(separate):
        maps.extend([header(1, len(separate)), values[separate].tobytes(),
                     vertices[separate].tobytes(), (separate // 3).astype("<u4").tobytes()])
    return refs.reshape(-1, 3), struct.pack("<I", len(records)) + records.tobytes(), b"".join(maps)


def write_mesh(mesh, name, kept, vertices, faces, uv, sg, *, rebuild_groups=False):
    parts = mesh.parts
    parts[SG] = sg.tobytes()
    if not rebuild_groups and np.array_equal(mesh.faces, faces) and np.array_equal(mesh.vertices, vertices):
        return
    parts[VERTS] = struct.pack("<I", len(vertices)) + vertices.tobytes()
    refs, parts[VMREFS], parts[VMAPS] = remap_uv(faces, uv, name)
    parts[FACES] = struct.pack("<I", len(faces)) + np.stack((faces, refs), axis=2).tobytes()
    if rebuild_groups:
        # A clipped patch can both remove faces and create multiple children.
        require(len(kept) == len(faces), "Missing parent IDs")
        blocks = [struct.pack("<H", len(mesh.groups))]
        assignments = mesh.material[kept]
        for material, surface in enumerate(mesh.groups):
            ids = np.flatnonzero(assignments == material).astype("<u4")
            require(len(ids), "Cannot drop a surface")
            blocks.extend([surface.encode("cp1251") + b"\0", struct.pack("<I", len(ids)), ids.tobytes()])
        parts[SFACE] = b"".join(blocks)
    elif len(kept) > len(mesh.faces):
        # Refinement retains original face IDs and appends children with their parent's surface.
        require(np.array_equal(kept[:len(mesh.faces)], np.arange(len(mesh.faces))), "Invalid parent map")
        parents = kept[len(mesh.faces):]
        require((mesh.material[parents] >= 0).all(), "Missing parent surface")
        blocks = [struct.pack("<H", len(mesh.groups))]
        for material, (surface, group) in enumerate(mesh.groups.items()):
            extra = np.flatnonzero(mesh.material[parents] == material) + len(mesh.faces)
            ids = np.concatenate((group, extra)).astype("<u4")
            blocks.extend([surface.encode("cp1251") + b"\0", struct.pack("<I", len(ids)), ids.tobytes()])
        parts[SFACE] = b"".join(blocks)
    elif len(kept) != len(mesh.faces):
        renumber = np.full(len(mesh.faces), -1, dtype=np.int64)
        renumber[kept] = np.arange(len(kept))
        blocks = [struct.pack("<H", len(mesh.groups))]
        for surface, group in mesh.groups.items():
            ids = renumber[group]
            ids = ids[ids >= 0].astype("<u4")
            require(len(ids), "Cannot drop a surface")
            blocks.extend([surface.encode("cp1251") + b"\0", struct.pack("<I", len(ids)), ids.tobytes()])
        parts[SFACE] = b"".join(blocks)
    if not np.array_equal(vertices.min(0), mesh.vertices.min(0)) or not np.array_equal(
            vertices.max(0), mesh.vertices.max(0)):
        parts[BBOX] = np.stack((vertices.min(0), vertices.max(0))).tobytes()


def repair_mesh(mesh, surfaces, refine=False):
    if NORMALS in mesh.parts:
        return {"skipped_explicit_normals": 1}, None
    if mesh.sg is None:
        return {"skipped_missing_sg": 1}, None
    known = {MESH_VERSION, NAME, FLAGS, BBOX, 0x1010, VERTS, FACES, VMREFS, SFACE, VMAPS, SG}
    if mesh.parts.keys() - known:
        return {"skipped_unknown_chunks": 1}, None
    name = map_name(mesh)
    if name is None:
        return {"skipped_multiple_uv_sets": 1}, None

    if refine:
        from refinement import refine_mesh
        return refine_mesh(mesh, name)

    points, normals, area = geometry(mesh)
    zero, repeated = removals(mesh, area)
    kept = np.flatnonzero(~(zero | repeated))
    if (area[kept] == 0).any():
        return {"skipped_degenerate_surface": 1}, None
    sg = mesh.sg[kept].copy()
    faces, uv = mesh.faces[kept], mesh.uv[kept]
    pos = position_ids(mesh.vertices)
    material = mesh.material[kept]
    two_sided = np.array([bool(surfaces[key]["flags"] & 1) for key in mesh.groups] + [True])
    flips = orientation(Edges(pos[faces]), points[kept], material, normals[kept], uv,
                        sg, area[kept], two_sided[material])
    faces[flips] = faces[flips, ::-1]
    uv[flips] = uv[flips, ::-1]
    # [2,1,0] permutes directed edge slots to [1,0,2].
    bits = sg[flips]
    sg[flips] = (bits & 4) | ((bits & 1) << 1) | ((bits & 2) >> 1)
    normals[kept[flips]] *= -1

    new_faces, owners, welded, stats = split_fans(faces, pos, sg, material, normals[kept], uv)
    vertices = mesh.vertices[owners]
    stats["hardened_sides"] = harden_ambiguous(sg, material, welded)
    require(np.array_equal(vertices[new_faces], mesh.vertices[faces]), "Position mismatch")
    old, new = Edges(mesh.faces), Edges(new_faces)
    for key in old.stats:
        stats[key + "_before"] = old.stats[key]
        stats[key + "_after"] = new.stats[key]
        stats[key + "_welded"] = welded.stats[key]
    require(new.stats["multi"] <= old.stats["multi"], "Additional non-manifold edges")
    stats.update(removed_zero=int(zero.sum()), removed_duplicates=int(repeated.sum()),
                 flipped=int(flips.sum()), faces_before=len(mesh.faces), faces_after=len(kept),
                 vertices_before=len(mesh.vertices), vertices_after=len(vertices))
    write_mesh(mesh, name, kept, vertices, new_faces, uv, sg)
    actions = dict(degenerate=np.flatnonzero(zero).tolist(),
                   duplicates=np.flatnonzero(repeated).tolist(), flipped=kept[flips].tolist())
    return stats, actions


def verify_mesh(before, after, actions):
    # Reconstruct the expected corner attributes independently from the saved operation log.
    keep = np.ones(len(before.faces), dtype=bool)
    keep[actions["duplicates"] + actions["degenerate"]] = False
    faces, uv = before.faces.copy(), before.uv.copy()
    flips = actions["flipped"]
    faces[flips] = faces[flips, ::-1]
    uv[flips] = uv[flips, ::-1]
    require(np.array_equal(before.vertices[faces[keep]], after.vertices[after.faces]), "Changed coordinates")
    require(np.array_equal(uv[keep], after.uv), "Changed UVs")
    require(list(before.groups) == list(after.groups) and
            np.array_equal(before.material[keep], after.material), "Changed material assignment")
    require(np.array_equal(before.sg[keep] >> 3, after.sg >> 3), "Changed upper SG bits")
    require(map_name(before) == map_name(after), "Changed UV map name")


def repair_object(data, only_mesh=None, refine=False):
    obj = ObjectFile(data)
    require(obj.encode() == data, "Input does not round-trip")
    require(only_mesh is None or only_mesh in obj.meshes, "Unknown mesh ID")
    rows = []
    for number, mesh in obj.meshes.items():
        if only_mesh is not None and number != only_mesh:
            continue
        if obj.body[0x0903][0] & (8 | 32):
            stats, actions = {"skipped_occluder": 1}, None
        else:
            stats, actions = repair_mesh(mesh, obj.surfaces, refine)
        rows.append(dict(id=number, name=mesh.name, stats=stats, actions=actions))
    result = obj.encode()
    check = ObjectFile(result)
    require(check.encode() == result, "Output does not round-trip")
    for entry in rows:
        number = entry["id"]
        if entry["actions"] is not None:
            if refine:
                from refinement import verify_refinement
                verify_refinement(obj.meshes[number], check.meshes[number], entry["actions"])
            else:
                verify_mesh(obj.meshes[number], check.meshes[number], entry["actions"])
    return result, rows
