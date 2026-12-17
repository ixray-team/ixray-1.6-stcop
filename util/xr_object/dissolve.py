"""Remove interior vertices of coplanar, affine UV patches without changing their perimeter."""

import numpy as np
from scipy.spatial import cKDTree

from audit import geometry
from object_format import BBOX, FACES, FLAGS, MESH_VERSION, NAME, SFACE, SG, VERTS, VMAPS, VMREFS, require
from refinement import cross2, quality
from topology import Edges, map_name, write_mesh


def candidate_ring(mesh, corners, normals, edges):
    rows, slots = np.divmod(corners, 3)
    if np.ptp(mesh.material[rows]) or mesh.material[rows[0]] < 0:
        return
    order = (slots[:, None] + np.arange(3)) % 3
    flags = (mesh.sg[rows, None] >> order) & 1
    if flags[:, [0, 2]].any() or np.any(mesh.sg[rows] > 7):
        return
    tri = mesh.faces[rows[:, None], order]
    uv = mesh.uv[rows[:, None], order].astype(float)
    ring = dict(zip(tri[:, 1], range(len(rows))))
    if len(ring) != len(rows):
        return
    walk = [0]
    for _ in range(len(rows) - 1):
        nxt = ring.get(tri[walk[-1], 2])
        if nxt is None or nxt in walk:
            return
        walk.append(nxt)
    if tri[walk[-1], 2] != tri[0, 1]:
        return
    # A hard or UV seam through the interior is a feature, even on a plane.
    if not np.all(uv[:, 0] == uv[0, 0]) or not np.array_equal(uv[walk, 2], np.roll(uv[walk, 1], -1, 0)):
        return
    cycle = tri[walk, 1]
    pos = mesh.vertices[cycle].astype(float)
    center = mesh.vertices[tri[0, 0]].astype(float)
    local = pos - center
    normal = normals[rows[0]]
    if np.max(abs(local @ normal)) > 1e-6 or np.min(normals[rows] @ normal) < .99999999:
        return
    tex = uv[walk, 1]
    basis = np.delete(local, np.argmax(abs(normal)), axis=1)
    delta = tex - uv[0, 0]
    mapping = np.linalg.lstsq(basis, delta, rcond=None)[0]
    if abs(np.linalg.det(mapping)) < 1e-10 or np.max(abs(basis @ mapping - delta)) > 1e-6:
        return
    # Strictly convex, single-turn polygon. Reject bow ties and overlapping fans.
    side = np.roll(pos, -1, 0) - pos
    signed = np.cross(side[:, None], pos[None, :] - pos[:, None]) @ normal
    n = len(rows)
    if np.any(signed[~(np.eye(n, dtype=bool) | np.roll(np.eye(n, dtype=bool), 1, 1))] <= 2e-5):
        return
    best = None
    for start in range(n):
        fan = (np.array([[0, i, i + 1] for i in range(1, n - 1)]) + start) % n
        if any((min(cycle[start], cycle[j]), max(cycle[start], cycle[j])) in edges for j in fan[1:, 1]):
            continue
        t = tex[fan]
        det = cross2(t[:, 1] - t[:, 0], t[:, 2] - t[:, 0])
        if (np.min(abs(det)) < 1e-12 or np.min(det) * np.max(det) <= 0 or
                np.min(np.linalg.norm(t - np.roll(t, 1, axis=1), axis=2).sum(1)) < .5 / 4096):
            continue
        score = quality(pos[fan]).min()
        if score >= .005 and (best is None or score > best[0]):
            best = score, fan
    if best is None:
        return
    fan = best[1]
    outer = (np.roll(fan, -1, axis=1) - fan) % n == 1
    sg = ((outer * flags[walk, 1][fan]) @ np.array([1, 2, 4])).astype('<u4')
    return rows, cycle[fan], tex[fan], sg


def dissolve(mesh):
    known = {MESH_VERSION, NAME, FLAGS, BBOX, 0x1010, VERTS, FACES, VMREFS, SFACE, VMAPS, SG}
    name = map_name(mesh)
    if not name or mesh.parts.keys() - known:
        return dict(protected=1), []
    _, normals, area = geometry(mesh)
    v, f = mesh.vertices, mesh.faces
    count = np.bincount(f.ravel(), minlength=len(v))
    if not count.all():
        return dict(protected_unused_vertices=1), []
    eligible = (count >= 3) & (count <= 8)
    bad = (area < 1e-5) | (mesh.sg > 7) | (mesh.material < 0)
    eligible[f[bad]] = False
    edges = Edges(f)
    # Disallow changes to the face weights of curved smoothing fans at the rim.
    a, b = edges.a, edges.b
    soft = ((mesh.sg[a // 3] >> (a % 3)) & 1 == 0) & ((mesh.sg[b // 3] >> (b % 3)) & 1 == 0)
    bends = (normals[a // 3] * normals[b // 3]).sum(1) < .99999999
    blocked = np.zeros(len(v), bool)
    conflict = np.r_[edges.conflicts(), a[bends & soft], b[bends & soft]]
    blocked[f[conflict // 3]] = True
    eligible[f[blocked[f].any(1)]] = False
    eligible[f.ravel()[edges.boundary]] = False
    # Keep possible welds, attribute splits and duplicate positions.
    close = cKDTree(v).query_pairs(.005, p=np.inf, output_type="ndarray")
    eligible[close] = False
    if not eligible.any():
        return dict(removed=0), []
    order = f.ravel().argsort(kind="stable")
    ends = count.cumsum()
    # Probe existing diagonals without allocating a dictionary per mesh edge.
    size = len(v)
    first = f.ravel().astype(np.int64)
    last = np.roll(f, -1, axis=1).ravel()
    keys = np.sort(np.minimum(first, last) * size + np.maximum(first, last))

    class Existing:
        def __contains__(self, pair):
            key = int(pair[0]) * size + int(pair[1])
            slot = np.searchsorted(keys, key)
            return slot < len(keys) and keys[slot] == key

    result, uv, sg = f.copy(), mesh.uv.copy(), mesh.sg.copy()
    keep = np.ones(len(f), bool)
    actions = []
    used = np.zeros(len(v), bool)
    existing = Existing()
    for vertex in np.flatnonzero(eligible):
        corners = order[ends[vertex] - count[vertex]:ends[vertex]]
        if used[f[corners // 3]].any():
            continue
        patch = candidate_ring(mesh, corners, normals, existing)
        if patch is None:
            continue
        rows, triangles, tex, bits = patch
        used[f[rows]] = True
        keep[rows[-2:]] = False
        result[rows[:-2]], uv[rows[:-2]], sg[rows[:-2]] = triangles, tex, bits
        actions.append(dict(vertex=int(vertex), faces=rows.tolist(), triangles=triangles.tolist()))
    if actions:
        owners, indices = np.unique(result[keep], return_inverse=True)
        write_mesh(mesh, name, np.flatnonzero(keep), v[owners], indices.reshape(-1, 3).astype('<u4'), uv[keep], sg[keep])
    return dict(removed=len(actions) * 2), actions


def verify(old, new, actions):
    f = old.faces.copy()
    valid = np.ones(len(f), bool)
    uv, sg = old.uv.copy(), old.sg.copy()
    for action in actions:
        rows = action["faces"]
        valid[rows[-2:]] = False
        outer = {}
        for face in rows:
            slot = (old.faces[face].tolist().index(action["vertex"]) + 1) % 3
            outer[old.faces[face, slot]] = (old.faces[face, (slot + 1) % 3], old.uv[face, slot],
                                              int(old.sg[face]) >> slot & 1)
        for face, tri in zip(rows, action["triangles"]):
            f[face] = tri
            uv[face] = [outer[k][1] for k in tri]
            sg[face] = sum(outer[k][2] << i for i, k in enumerate(tri) if outer[k][0] == tri[(i + 1) % 3])
    require(np.array_equal(old.vertices[f[valid]], new.vertices[new.faces]), "Changed triangle positions")
    require(np.array_equal(uv[valid], new.uv) and np.array_equal(sg[valid], new.sg), "Changed UV or hardness")
    require(list(old.groups) == list(new.groups) and np.array_equal(old.material[valid], new.material),
            "Changed material")
    require(Edges(old.faces).stats == Edges(new.faces).stats, "Changed boundaries or connectivity")
