"""Coplanar overlap detection and conservative repairs in mesh space."""

from collections import Counter, defaultdict

import numpy as np

from audit import geometry
from object_format import BBOX, FACES, FLAGS, MESH_VERSION, NAME, SFACE, SG, VERTS, VMAPS, VMREFS, require
from topology import Edges, map_name, position_ids, write_mesh


def overlap_pairs(points, normals, area, distance=0.0005):
    """Yield positive-area intersections. Plane distance is in model units."""
    try:
        import shapely as sh
    except ImportError as error:
        raise ValueError("Install Shapely 2.x for overlap checks") from error
    require(hasattr(sh, "polygons"), "Overlap checks require Shapely 2.x")
    # Project onto a well conditioned plane. Near ties participate on both axes.
    dominant = abs(normals).argmax(1)
    low, high = points.min(1), points.max(1)
    for axis in range(3):
        x, y = (axis + 1) % 3, (axis + 2) % 3
        ids = np.flatnonzero((abs(normals[:, axis]) >= .57) & (area > 1e-10))
        if not len(ids):
            continue
        boxes = sh.box(low[ids, x], low[ids, y], high[ids, x], high[ids, y])
        tree = sh.STRtree(boxes)
        for start in range(0, len(ids), 1024):
            a, b = tree.query(boxes[start:start + 1024])
            a, b = ids[a + start], ids[b]
            ok = ((a < b) & (dominant[a] == axis) &
                  (low[a, axis] <= high[b, axis] + distance) &
                  (low[b, axis] <= high[a, axis] + distance))
            a, b = a[ok], b[ok]
            cosine = np.einsum('ij,ij->i', normals[a], normals[b])
            ok = abs(cosine) >= .9999995
            a, b, cosine = a[ok], b[ok], cosine[ok]
            if not len(a):
                continue
            def deviation(i, j):
                return abs(np.einsum('ijk,ik->ij', points[i] - points[j, :1], normals[j])).max(1)
            gap = np.maximum(deviation(a, b), deviation(b, a))
            ok = gap <= distance
            a, b, gap, cosine = a[ok], b[ok], gap[ok], cosine[ok]
            # Reject edge/vertex contacts before running polygon intersections.
            u, v = points[a][:, :, [x, y]], points[b][:, :, [x, y]]
            def separated(p, q, sign):
                for j in range(3):
                    dx, dy = (p[:, (j+1) % 3] - p[:, j]).T
                    d = q - p[:, j:j+1]
                    yield (((d[:, :, 1] * dx[:, None] - d[:, :, 0] * dy[:, None]) *
                            sign[:, None]).max(1) <= 1e-12)
            ok = np.ones(len(a), bool)
            for p, q, i in ((u, v, a), (v, u, b)):
                for out in separated(p, q, np.sign(normals[i, axis])):
                    ok &= ~out
            if not ok.any():
                continue
            intersection = sh.intersection(sh.polygons(u[ok]), sh.polygons(v[ok]))
            size = sh.area(intersection) / abs(normals[a[ok], axis])
            centers = sh.centroid(intersection)
            for i, j, err, cos, overlap, center in zip(a[ok], b[ok], gap[ok], cosine[ok], size, centers):
                if overlap > max(1e-10, 1e-7 * min(area[i], area[j])):
                    # Lift the projected centroid to the first face's plane.
                    point = points[i, 0].copy()
                    point[x], point[y] = center.x, center.y
                    point[axis] -= (point - points[i, 0]) @ normals[i] / normals[i, axis]
                    yield int(i), int(j), float(err), bool(cos > 0), float(overlap), point

def edges(face):
    for a, b in zip(face, (face[1], face[2], face[0])):
        yield (min(a, b), max(a, b)), 1 if a < b else -1


def layer_boundary(faces, ids):
    uses = defaultdict(list)
    for i in ids:
        for edge, direction in edges(faces[i]):
            uses[edge].append(direction)
    if any(len(v) > 2 or (len(v) == 2 and sum(v)) for v in uses.values()):
        return {}
    return {k: v[0] for k, v in uses.items() if len(v) == 1}


def contact_groups(pairs, faces, reverse, normals):
    # Triangles from two overlapping triangulations form a bipartite graph.
    # For internal caps also connect matching neighbours along the same plane.
    graph = defaultdict(list)
    for i, j in pairs:
        graph[i].append((j, 1))
        graph[j].append((i, 1))
    if reverse:
        shared = defaultdict(list)
        for i in graph:
            for edge, _ in edges(faces[i]):
                shared[edge].append(i)
        for uses in shared.values():
            for pos, i in enumerate(uses):
                for j in uses[pos + 1:]:
                    if abs(normals[i] @ normals[j]) > .99999999:
                        graph[i].append((j, 0))
                        graph[j].append((i, 0))
    seen = set()
    for seed in graph:
        if seed in seen:
            continue
        sides = {seed: 0}
        stack = [seed]
        valid = True
        while stack:
            i = stack.pop()
            for j, bit in graph[i]:
                side = sides[i] ^ bit
                if j not in sides:
                    sides[j] = side
                    stack.append(j)
                elif not reverse and sides[j] != side:
                    valid = False
        seen.update(sides)
        if valid:
            yield sorted(sides), sides


def internal_cap(mesh, group, faces, neighbours, points, normals, surfaces):
    # A single two-sided sheet also has exactly opposing triangles. Require
    # continuous exterior walls on *both* sides around the entire perimeter.
    normal = normals[group[0]]
    left, right = [], []
    for i in group:
        (left if normals[i] @ normal > 0 else right).append(i)
    rim = layer_boundary(faces, left)
    if not rim or rim != {k: -v for k, v in layer_boundary(faces, right).items()}:
        return False
    group = set(group)
    for i in left + right:
        for key, _ in edges(faces[i]):
            other = [(j, d) for j, d in neighbours[key] if j not in group]
            if key not in rim:
                if other:
                    return False
                continue
            if len(other) != 2 or other[0][1] == other[1][1]:
                return False
            a, b = (j for j, _ in other)
            if normals[a] @ normals[b] < .95:
                return False
            for j, direction in other:
                if mesh.material[j] < 0 or surfaces[mesh.material[j]]["flags"] & 1:
                    return False
                if surfaces[mesh.material[j]]["compiler"] != surfaces[mesh.material[i]]["compiler"]:
                    return False
                outside = next((k for k, v in enumerate(faces[j]) if v not in key), None)
                if outside is None:
                    return False
                depth = (points[j, outside] - points[i, 0]) @ normal
                if depth * direction * rim[key] <= 1e-5:
                    return False
    return True


def safe_edges(faces, neighbours, removed, drop):
    deleting = set(drop)
    for i in drop:
        for key, _ in edges(faces[i]):
            before = [(j, d) for j, d in neighbours[key] if j not in removed]
            after = [d for j, d in before if j not in deleting]
            if len(after) == 1 and any(d != after[0] for _, d in before):
                return False
            if len(after) == 2 and sum(after):
                return False
    return True


def repair(mesh, table):
    known = {MESH_VERSION, NAME, FLAGS, BBOX, 0x1010, VERTS, FACES, VMREFS, SFACE, VMAPS, SG}
    if mesh.parts.keys() - known:
        return dict(unsupported=1), [], []
    name = map_name(mesh)
    if not name:
        return dict(unsupported=1), [], []
    points, normals, area = geometry(mesh)
    faces = position_ids(mesh.vertices)[mesh.faces]
    names = list(mesh.groups)
    surfaces = [table[key] for key in names]
    before = Edges(faces).stats
    stats = Counter(multi_before=before['multi'])
    contacts = [[], []]
    findings = []
    for i, j, gap, same, size, center in overlap_pairs(points, normals, area):
        a, b = mesh.material[i], mesh.material[j]
        if min(a, b) < 0:
            continue
        dual = (surfaces[a]['flags'] | surfaces[b]['flags']) & 1
        kind = ('near' if gap > 1e-6 else 'coplanar') if same or dual else 'opposed'
        stats[kind] += 1
        if kind != 'opposed':
            findings.append(dict(faces=[i, j], kind=kind, area=size, gap=gap,
                                 surfaces=[names[a], names[b]], center=center.tolist()))
        if gap > 1e-6 or a != b or dual or max(mesh.sg[i], mesh.sg[j]) > 7:
            continue
        material = surfaces[a]
        shaders = (material['shader'] + ' ' + material['compiler']).casefold()
        if not material['texture'] or any(t in shaders for t in
                                          ('collision', 'occlud', 'invisible', 'decal', 'blend', 'alpha', 'glass')):
            continue
        contacts[int(not same)].append((i, j))

    neighbours = defaultdict(list)
    candidates = {i for pairs in contacts for pair in pairs for i in pair}
    if candidates:
        selected = np.unique(faces[sorted(candidates)])
        for i in np.flatnonzero(np.isin(faces, selected).sum(1) >= 2):
            for key, direction in edges(faces[i]):
                neighbours[key].append((int(i), direction))
    removed, protected = set(), set()
    actions = []
    counts = Counter({k: len(v) for k, v in enumerate(mesh.groups.values())})
    for reverse, pairs in enumerate(contacts):
        for group, side in contact_groups(pairs, faces, reverse, normals):
            if protected.intersection(group) or removed.intersection(group):
                continue
            if len({int(mesh.material[i]) for i in group}) != 1:
                continue
            n = normals[group[0]]
            if np.max(abs((points[group] - points[group[0], 0]) @ n)) > 1e-6:
                continue
            if reverse:
                if not internal_cap(mesh, group, faces, neighbours, points, normals, surfaces):
                    continue
                drop, keep, kind = group, [], 'internal'
            else:
                # Colour by positive area intersection. Opposite diagonals can
                # describe the exact same patch with no shared triangle IDs.
                keep, drop = ([i for i in group if side[i] == bit] for bit in (0, 1))
                rim = layer_boundary(faces, keep)
                if not rim or rim != layer_boundary(faces, drop):
                    continue
                if abs(area[keep].sum() - area[drop].sum()) > 1e-7:
                    continue
                # Prefer fewer seams, then the original face order.
                def score(layer):
                    return (len(np.unique(mesh.faces[layer])), len(layer), min(layer))
                if score(drop) < score(keep):
                    keep, drop = drop, keep
                kind = 'stacked'
            material = int(mesh.material[group[0]])
            # A repeated open border (two identical directed edges) becomes
            # one open border. Never open a previously balanced connection.
            if not safe_edges(faces, neighbours, removed, drop):
                stats["rejected_topology"] += len(drop)
                continue
            if counts[material] <= len(drop):
                continue
            counts[material] -= len(drop)
            removed.update(drop)
            protected.update(keep)
            actions.append(dict(kind=kind, removed=drop, retained=keep))
            stats[kind] += len(drop)
    if removed:
        kept = np.flatnonzero(~np.isin(np.arange(len(faces)), sorted(removed)))
        after = Edges(faces[kept]).stats
        if any(after[key] > before[key] for key in ('multi', 'winding')):
            stats['rejected_topology'] += len(removed)
            stats['internal'] = stats['stacked'] = 0
            removed.clear()
            actions.clear()
        else:
            used, new = np.unique(mesh.faces[kept], return_inverse=True)
            write_mesh(mesh, name, kept, mesh.vertices[used], new.reshape(-1, 3).astype('<u4'),
                       mesh.uv[kept], mesh.sg[kept])
    stats['multi_after'] = after['multi'] if removed else before['multi']
    for row in findings:
        row['resolved'] = bool(removed.intersection(row['faces']))
    stats['resolved_pairs'] = sum(row['resolved'] for row in findings)
    return dict(stats), actions, findings


def risks(mesh, welded):
    from profiles import dot
    from smoothing import corner_normals

    _, normals, area = geometry(mesh)
    faces, sg = mesh.faces, mesh.sg
    if welded:
        faces = position_ids(mesh.vertices)[faces]
        sg = sg & ~np.uint32(8)
    return (dot(corner_normals(faces, normals, sg), normals[:, None]) <= .001) & (area[:, None] > 1e-6)


def verify(old, new, actions):
    deleted = [i for action in actions for i in action['removed']]
    kept = np.flatnonzero(~np.isin(np.arange(len(old.faces)), deleted))
    require(len(new.faces) == len(old.faces) - len(deleted), 'Unexpected face count')
    require(list(new.groups) == list(old.groups) and np.array_equal(new.material, old.material[kept]),
            'Changed surface assignment')
    require(np.array_equal(new.vertices[new.faces], old.vertices[old.faces[kept]]) and
            np.array_equal(new.uv, old.uv[kept]) and np.array_equal(new.sg, old.sg[kept]),
            'Changed surviving triangle')

    for welded in (False, True):
        require(not (risks(new, welded) & ~risks(old, welded)[kept]).any(), 'New invalid corner normal')
