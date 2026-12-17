"""Local retriangulation of cleaned Edges meshes, without moving source vertices."""

from collections import defaultdict

import numpy as np

from audit import geometry
from object_format import require
from topology import Edges, map_name, position_ids, write_mesh


DISTANCE = 1e-5
MIN_AREA = 1e-5
UV_EPS = 1e-5


def cross2(a, b):
    return a[..., 0] * b[..., 1] - a[..., 1] * b[..., 0]


def quality(points):
    a, b, c = points.transpose(1, 0, 2)
    area2 = np.linalg.norm(np.cross(b - a, c - a), axis=1)
    longest2 = ((points - np.roll(points, 1, axis=1)) ** 2).sum(2).max(1)
    return area2 / np.maximum(longest2, 1e-30)


def rotated(mesh, corner):
    face, slot = divmod(int(corner), 3)
    order = [(slot + i) % 3 for i in range(3)]
    bits = [(int(mesh.sg[face]) >> i) & 1 for i in order]
    return mesh.faces[face, order], mesh.uv[face, order].astype(float), bits


def safe_pair(points, uv, normal):
    # Preserve winding and reject a new invalid face or a collapsed UV.
    a, b, c = points.transpose(1, 0, 2)
    crosses = np.cross(b - a, c - a)
    area2 = np.linalg.norm(crosses, axis=1)
    if np.any(area2 <= 2 * MIN_AREA) or np.any(crosses @ normal < 0.999999 * area2):
        return False
    a, b, c = uv.astype(float).transpose(1, 0, 2)
    det = cross2(b - a, c - a)
    return (det[0] * det[1] > 0 and
            np.all(np.linalg.norm(uv - np.roll(uv, 1, axis=1), axis=2).sum(1) >= .5 / 4096))


def junctions(mesh, welded, edges, points, normals):
    # A -> B, B -> M, M -> A must be three distinct singly used edges.
    outgoing = defaultdict(dict)
    start, end = welded.ravel(), np.roll(welded, -1, axis=1).ravel()
    for edge in edges.boundary:
        outgoing[start[edge]][end[edge]] = int(edge)
    for a, targets in outgoing.items():
        for b, ab in targets.items():
            for mid, bm in outgoing.get(b, {}).items():
                ma = outgoing.get(mid, {}).get(a)
                if ma is None:
                    continue
                i, j, k = ab // 3, bm // 3, ma // 3
                if len({i, j, k}) < 3:
                    continue
                x, y, z = points[i, ab % 3], points[j, bm % 3], points[k, ma % 3]
                axis = y - x
                span = axis @ axis
                if span == 0:
                    continue
                t = float((z - x) @ axis / span)
                if not 0 < t < 1 or np.linalg.norm(x + t * axis - z) > DISTANCE:
                    continue
                if np.any(mesh.material[[i, j, k]] < 0) or np.any(mesh.sg[[i, j, k]] > 7):
                    continue
                # The two shorter edges must continue the same surface.
                if normals[j] @ normals[k] < .99999 or mesh.material[j] != mesh.material[k]:
                    continue
                long, uv, flags = rotated(mesh, ab)
                first, uv1, bits1 = rotated(mesh, bm)
                second, uv2, bits2 = rotated(mesh, ma)
                if first[1] != second[0] or flags[0] != bits1[0] or flags[0] != bits2[0]:
                    continue
                interp = uv[0] + t * (uv[1] - uv[0])
                if not flags[0]:
                    if (mesh.material[i] != mesh.material[j] or normals[i] @ normals[j] < .99999 or
                            np.max(abs(np.array([uv1[0], uv1[1], uv2[0], uv2[1]]) -
                                       [uv[1], interp, interp, uv[0]])) > UV_EPS):
                        continue
                yield ab, bm, ma, t


def diagonals(mesh, edges, points, normals, area):
    # Only reconsider the longest edge of a thin triangle. The original
    # diagonal must be soft, with identical corner data in both triangles.
    aspect = quality(points)
    thin = (aspect < .001) | (area < MIN_AREA)
    lengths = ((points - np.roll(points, -1, axis=1)) ** 2).sum(2)
    worst = thin[:, None] & (lengths == lengths.max(1)[:, None])
    candidates = edges.ok & (worst.ravel()[edges.a] | worst.ravel()[edges.b])
    for ab, ba in zip(edges.a[candidates], edges.b[candidates]):
        i, j = ab // 3, ba // 3
        if (mesh.material[i] < 0 or mesh.material[i] != mesh.material[j] or
                max(mesh.sg[i], mesh.sg[j]) > 7 or normals[i] @ normals[j] < .999999):
            continue
        left, u, bits = rotated(mesh, ab)
        right, v, other = rotated(mesh, ba)
        if (bits[0] or other[0] or not np.array_equal(left[:2], right[1::-1]) or
                not np.array_equal(u[:2], v[1::-1])):
            continue
        a, b, c = points[i, [(ab + h) % 3 for h in range(3)]]
        d = points[j, (ba + 2) % 3]
        if abs((d - a) @ normals[i]) > DISTANCE or abs((c - b) @ normals[j]) > DISTANCE:
            continue
        # The piecewise linear UV maps agree iff they agree at the crossing
        # of the two diagonals (all four boundary corners are unchanged).
        axis = np.argmax(abs(normals[i]))
        e, f, g = np.delete([b - a, d - c, c - a], axis, axis=1)
        det = cross2(e, f)
        if det == 0:
            continue
        t, s = cross2(g, f) / det, cross2(g, e) / det
        if not (0 < t < 1 and 0 < s < 1):
            continue
        if np.max(abs(u[0] + t * (u[1] - u[0]) - (u[2] + s * (v[2] - u[2])))) > UV_EPS:
            continue
        new = np.array([[c, a, d], [d, b, c]])
        if quality(new).min() <= max(.001, 2 * min(aspect[i], aspect[j])):
            continue
        yield int(ab), int(ba)

def refine_mesh(mesh, name):
    if len(np.unique(mesh.faces)) != len(mesh.vertices):
        return {"skipped_unused_vertices": 1}, None
    points, normals, area = geometry(mesh)
    pos = position_ids(mesh.vertices)
    welded = pos[mesh.faces]
    edges = Edges(welded)
    # Check proposed diagonals against all existing edges, including seams.
    size = len(pos)
    start, end = welded.ravel(), np.roll(welded, -1, axis=1).ravel()
    existing = np.sort(np.minimum(start, end) * size + np.maximum(start, end))
    reserved = set()
    used = set()
    actions = {"junctions": [], "diagonals": []}
    faces, uv, sg = mesh.faces.copy(), mesh.uv.copy(), mesh.sg.copy()
    extra, extra_uv, extra_sg, parents = [], [], [], []
    duplicates = []

    def occupied(a, b):
        key = min(a, b) * size + max(a, b)
        at = existing.searchsorted(key)
        if key in reserved or (at < len(existing) and existing[at] == key):
            return True
        reserved.add(key)
        return False

    for ab, bm, ma, t in junctions(mesh, welded, edges, points, normals):
        i, j, k = ab // 3, bm // 3, ma // 3
        if used.intersection((i, j, k)):
            continue
        (a, b, c), values, bits = rotated(mesh, ab)
        x, y, z = values
        mid = mesh.faces[k, ma % 3]
        w = x + t * (y - x)
        new_uv = np.array([[x, w, z], [w, y, z]], dtype="<f4")
        pair = np.array([[a, mid, c], [mid, b, c]])
        new_points = mesh.vertices[pair].astype(float)
        if not safe_pair(new_points, new_uv, normals[i]) or quality(new_points).min() < .001:
            continue
        if occupied(pos[mid], pos[c]):
            continue
        # Retain an existing index seam instead of attaching a detached sheet
        # to the opposite side at just one point.
        if mesh.faces[j, bm % 3] != b or mesh.faces[k, (ma + 1) % 3] != a:
            duplicates.append(int(mid))
            mid = len(mesh.vertices) + len(duplicates) - 1
        faces[i], uv[i], sg[i] = [a, mid, c], new_uv[0], bits[0] | (bits[2] << 2)
        extra.append([mid, b, c])
        extra_uv.append(new_uv[1])
        extra_sg.append(bits[0] | (bits[1] << 1))
        actions["junctions"].append(dict(face=i, edge=ab % 3, neighbors=[j, k],
                                         vertex=int(mid), child=len(mesh.faces) + len(parents)))
        parents.append(i)
        used.update((i, j, k))

    for ab, ba in diagonals(mesh, edges, points, normals, area):
        i, j = ab // 3, ba // 3
        if i in used or j in used:
            continue
        (a, b, c), (x, y, z), bits = rotated(mesh, ab)
        other, values, flags = rotated(mesh, ba)
        d, w = other[2], values[2]
        new_faces = np.array([[c, a, d], [d, b, c]])
        new_uv = np.array([[z, x, w], [w, y, z]], dtype="<f4")
        if not safe_pair(mesh.vertices[new_faces].astype(float), new_uv, normals[i]):
            continue
        if occupied(pos[c], pos[d]):
            continue
        faces[[i, j]], uv[[i, j]] = new_faces, new_uv
        sg[i], sg[j] = bits[2] | (flags[1] << 1), flags[2] | (bits[1] << 1)
        actions["diagonals"].append(dict(faces=[i, j], edges=[ab % 3, ba % 3]))
        used.update((i, j))

    stats = dict(junctions=len(extra), diagonals=len(actions["diagonals"]),
                 faces_before=len(mesh.faces), faces_after=len(mesh.faces) + len(extra),
                 boundary_before=edges.stats["boundary"], boundary_after=edges.stats["boundary"])
    if not used:
        return stats, None
    vertices = mesh.vertices
    if extra:
        vertices = np.vstack((vertices, vertices[duplicates]))
        faces = np.vstack((faces, np.asarray(extra, dtype="<u4")))
        uv = np.vstack((uv, extra_uv))
        sg = np.concatenate((sg, np.asarray(extra_sg, dtype="<u4")))
    source = np.concatenate((np.arange(len(mesh.faces)), np.asarray(parents, dtype=int)))
    new = Edges(position_ids(vertices)[faces])
    stats["boundary_after"] = new.stats["boundary"]
    require(new.stats["boundary"] == edges.stats["boundary"] - 3 * len(extra),
            "Unexpected geometric boundary change")
    for key in ("multi", "winding"):
        require(new.stats[key] == edges.stats[key], "Changed geometric edge conflicts")
    write_mesh(mesh, name, source, vertices, faces, uv, sg)
    return stats, actions


def verify_refinement(before, after, actions):
    old_count = len(before.faces)
    parents = [item["face"] for item in actions["junctions"]]
    require(len(after.faces) == old_count + len(parents), "Unexpected face count")
    require(np.array_equal(after.vertices[:len(before.vertices)], before.vertices), "Moved vertex")
    require(list(before.groups) == list(after.groups) and
            np.array_equal(after.material, np.concatenate((before.material, before.material[parents]))),
            "Changed surface assignment")
    require(map_name(before) == map_name(after), "Changed UV map name")
    unchanged = np.ones(old_count, dtype=bool)
    pairs = [([x["face"]], [x["face"], x["child"]]) for x in actions["junctions"]]
    pairs.extend((x["faces"], x["faces"]) for x in actions["diagonals"])
    _, _, old_area = geometry(before)
    _, _, new_area = geometry(after)
    for old, new in pairs:
        unchanged[old] = False
        require(abs(old_area[old].sum() - new_area[new].sum()) <=
                DISTANCE * max(1., np.ptp(before.vertices[before.faces[old]], axis=(0, 1)).sum()),
                "Area change outside tolerance")
    for key in ("faces", "uv", "sg"):
        require(np.array_equal(getattr(before, key)[unchanged], getattr(after, key)[:old_count][unchanged]),
                f"Changed unrelated {key}")
    old, new = Edges(before.faces), Edges(after.faces)
    for key in ("multi", "winding"):
        require(new.stats[key] <= old.stats[key], "New indexed edge conflict")
