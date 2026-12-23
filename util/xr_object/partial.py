"""Clip partial same-facing overlaps and conform incident triangle edges."""

from collections import Counter, defaultdict

import numpy as np

from audit import geometry
from joints import edge_map, editable
from object_format import require
from overlap import edges, overlap_pairs
from refinement import cross2
from topology import Edges, map_name, position_ids, write_mesh


class Skip(Exception):
    """Reject only the current component."""


def check(condition, reason):
    if not condition:
        raise Skip(reason)


def components(pairs):
    graph = defaultdict(set)
    for a, b in pairs:
        graph[a].add(b)
        graph[b].add(a)
    seen = set()
    for start in graph:
        if start in seen:
            continue
        group = {start}
        stack = [start]
        while stack:
            for other in graph[stack.pop()] - group:
                group.add(other)
                stack.append(other)
        seen.update(group)
        yield sorted(group)


def axes(normal):
    k = int(np.argmax(abs(normal)))
    return [(k + 1) % 3, (k + 2) % 3]


def barycentric(triangle, xy):
    a, b, c = triangle
    det = cross2(b - a, c - a)
    u = cross2(xy - a, c - a) / det
    v = cross2(b - a, xy - a) / det
    return np.stack((1 - u - v, u, v), axis=-1)


def triangulate(poly):
    import shapely as sh
    for tri in sh.constrained_delaunay_triangles(poly).geoms:
        yield np.asarray(tri.exterior.coords)[:3]


def children(mesh, i, triangles, normal):
    # Derive every attribute from its own parent. Preserve original boundary
    # flags and make only new diagonals within the parent smooth.
    original = mesh.vertices[mesh.faces[i]].astype(float)
    xy = axes(normal)
    uv = mesh.uv[i].astype(float)
    uv_det = cross2(uv[1] - uv[0], uv[2] - uv[0])
    result = []
    for tri in triangles:
        weights = barycentric(original[:, xy], tri[:, xy])
        check(weights.min() >= -1e-7, "outside")
        xyz = tri.astype("<f4").astype(float)
        n = np.cross(xyz[1] - xyz[0], xyz[2] - xyz[0])
        if n @ normal < 0:
            weights, xyz, n = weights[::-1], xyz[::-1], -n
        size = np.linalg.norm(n)
        check(size > 2.1e-5 and normal @ n >= .99999 * size, "sliver")
        # Interpolate at the exact cut before quantizing positions to float32.
        # Reject cuts whose stored positions would visibly change those UVs.
        values = (weights @ uv).astype("<f4")
        rounded = barycentric(original[:, xy], xyz[:, xy])
        check(np.allclose(rounded @ uv, values, rtol=1e-5, atol=.0002), "uv")
        check(cross2(values[1] - values[0], values[2] - values[0]) * uv_det > 0 and
              np.linalg.norm(values - np.roll(values, 1, axis=0), axis=1).sum() > .5/4096, "uv")
        flags = 0
        for k in range(3):
            for j in range(3):
                if (mesh.sg[i] & (1 << j) and
                        abs(weights[[k, (k+1) % 3], (j+2) % 3]).max() < 1e-7):
                    flags |= 1 << k
        result.append((xyz, values, flags))
    return result


def clip(group, mesh, points, normals, area, faces, eligible, adjacent, tree, order=0):
    import shapely as sh

    check(len(group) <= 64, "large")
    n = normals[group[0]]
    xy = axes(n)
    check(np.all(normals[group] @ n > .9999995) and
          np.max(abs((points[group] - points[group[0], 0]) @ n)) <= 1e-5, "plane")
    projected = points[group][:, :, xy]
    polys = sh.polygons(projected)
    union = sh.union_all(polys)
    # Node all boundaries *before* selecting an owner. This keeps both
    # sides of every intersection in agreement, including collinear cuts.
    segments = sh.union_all(sh.boundary(polys))
    cells = sh.polygonize(sh.get_parts(segments))
    known = {}
    for i in group:
        for p in points[i]:
            key = tuple(p[xy])
            check(key not in known or np.array_equal(known[key], p), "plane")
            known[key] = p
    coords = dict(known)
    output = {i: [] for i in group}
    # Merge cells owned by the same source triangle. Do not retain a
    # hidden diagonal simply because it crosses a visible one.
    regions = defaultdict(list)
    priority = (lambda j: (-area[j], j), lambda j: j, lambda j: -j, lambda j: (area[j], j))[order]
    for cell in cells.geoms:
        hits = np.flatnonzero(sh.contains(polys, cell.representative_point()))
        if not len(hits):
            continue
        i = min((group[h] for h in hits), key=priority)
        regions[i].append(cell)
    regions = {i: sh.coverage_union_all(parts) for i, parts in regions.items()}
    corners = set(known)
    for region in regions.values():
        for poly in sh.get_parts(region):
            for ring in (poly.exterior, *poly.interiors):
                v = np.asarray(ring.coords)[:-1]
                before, after = v - np.roll(v, 1, axis=0), np.roll(v, -1, axis=0) - v
                corners.update(map(tuple, v[abs(cross2(before, after)) > 1e-12]))
    def clean(ring):
        return [q for q in ring.coords if q in corners]
    def visible(region):
        for poly in sh.get_parts(region):
            trimmed = sh.Polygon(clean(poly.exterior), [clean(h) for h in poly.interiors])
            check(trimmed.is_valid and not trimmed.is_empty, "polygon")
            yield from triangulate(trimmed)
    for i, region in regions.items():
        for tri in visible(region):
            for q in tri:
                key = tuple(q)
                if key not in coords:
                    p = barycentric(points[i][:, xy], q) @ points[i]
                    # Never insert a point that would weld to another one
                    # during export, including vertices of unrelated faces.
                    check(tree.query(p.astype("<f4"), p=np.inf)[0] > .0051, "weld")
                    check(all(abs(p - v).max() > .0051 for v in coords.values()), "weld")
                    coords[key] = p
            output[i].append(np.array([coords[tuple(q)] for q in tri]))

    # A point introduced on an edge must also appear in every incident
    # triangle, including the side of a wall in a different plane.
    extra = defaultdict(dict)
    for i in group:
        for j, (key, _) in enumerate(edges(faces[i])):
            uses = adjacent[key]
            check(len(uses) <= 2 or all(k in output for k, _ in uses), "ambiguous")
            others = [k for k, _ in uses if k not in output]
            if not others:
                continue
            a, b = points[i, j], points[i, (j+1) % 3]
            for q in coords.values():
                t = (q - a) @ (b - a) / ((b - a) @ (b - a))
                if 0 < t < 1 and abs(a + t * (b - a) - q).max() < 1e-5:
                    for k in others:
                        check(eligible[k], "protected_neighbour")
                        extra[k][tuple(q)] = q
    for i, splits in extra.items():
        uv_axes = axes(normals[i])
        ring = []
        for a, b in zip(points[i], np.roll(points[i], -1, axis=0)):
            ring.append(a)
            inner = []
            for p in splits.values():
                t = (p - a) @ (b - a) / ((b - a) @ (b - a))
                if 0 < t < 1 and abs(a + t * (b - a) - p).max() < 1e-5:
                    inner.append((t, p))
            ring.extend(p for _, p in sorted(inner, key=lambda v: v[0]))
        lookup = {tuple(p[uv_axes]): p for p in ring}
        output[i] = [np.array([lookup[tuple(q)] for q in tri])
                     for tri in triangulate(sh.Polygon(list(lookup)))]
        check(len(output[i]) == len(ring) - 2, "side")
    result = {i: children(mesh, i, tris, normals[i]) for i, tris in output.items()}
    for i in extra:
        check(abs(sum(np.linalg.norm(np.cross(x[1] - x[0], x[2] - x[0])) * .5
                      for x, _, _ in result[i]) - area[i]) < max(1e-7, area[i]*1e-4), "side")
    new = sh.polygons([x[:, xy] for i in group for x, _, _ in result[i]])
    outline = sh.union_all(new)
    check(abs(outline.area - sh.area(new).sum()) < 1e-9, "residual")
    check(outline.symmetric_difference(union).area <= max(1e-8, union.area * 1e-4), "outline")
    return result, float((sh.area(polys).sum() - union.area) / abs(n[np.argmax(abs(n))]))


def changes_ok(result, faces, adjacent, vertex_ids):
    # Count the exact local change, including any newly coincident edges.
    old = defaultdict(list)
    new = defaultdict(list)
    for i, children_rows in result.items():
        for key, d in edges(faces[i]):
            old[key].append(d)
        for xyz, _, _ in children_rows:
            for key, d in edges([vertex_ids[tuple(p)] for p in xyz]):
                new[key].append(d)
    for key in old.keys() | new.keys():
        before = adjacent.get(key, [])
        after = [d for i, d in before if i not in result] + new[key]
        check(len(after) <= max(2, len(before)) and (len(after) != 2 or sum(after) == 0), "nonmanifold")
        if len(before) == 2 and sum(d for _, d in before) == 0:
            check(len(after) != 1, "opening")
    return old.keys() | new.keys()


def repair(mesh, surfaces, skipped):
    eligible = editable(mesh, surfaces)
    if eligible is None:
        return dict(unsupported=1), []
    try:
        import shapely as sh
        from scipy.spatial import cKDTree
    except ImportError as error:
        raise ValueError("Install SciPy and Shapely >= 2.1 for partial overlaps") from error
    require(hasattr(sh, "constrained_delaunay_triangles"), "Shapely >= 2.1 is required")
    points, normals, area = geometry(mesh)
    pairs = []
    for a, b, gap, same, size, _ in overlap_pairs(points, normals, area, distance=1e-5):
        if (same and eligible[a] and eligible[b] and mesh.material[a] == mesh.material[b]
                and size > 1e-5 and size < max(area[a], area[b]) - 1e-8):
            pairs.append((a, b))
    if not pairs:
        return {}, []
    stats = Counter(pairs=len(pairs))
    pos = position_ids(mesh.vertices)
    faces = pos[mesh.faces]
    adjacent = edge_map(faces, np.unique(pairs))
    vertex_ids = {tuple(v): int(pos[i]) for i, v in enumerate(mesh.vertices)}
    tree = cKDTree(mesh.vertices)
    patches, actions, touched = {}, [], set()
    inserted = []
    original_count = len(vertex_ids)
    for group in components(pairs):
        for order in range(4):
            try:
                rows, saved = clip(group, mesh, points, normals, area, faces, eligible, adjacent, tree, order)
                check(not patches.keys() & rows.keys(), "neighbour")
                for children_rows in rows.values():
                    for xyz, _, _ in children_rows:
                        for v in xyz:
                            vertex_ids.setdefault(tuple(v), len(vertex_ids))
                keys = changes_ok(rows, faces, adjacent, vertex_ids)
                check(not keys & touched, "neighbour")
                created = {tuple(v) for children_rows in rows.values() for xyz, _, _ in children_rows
                           for v in xyz if vertex_ids[tuple(v)] >= original_count}
                if inserted and created:
                    distance = cKDTree(inserted).query(list(created), p=np.inf)[0]
                    check(distance.min() > .0051, "weld")
                break
            except Skip as why:
                reason = str(why)
            except sh.errors.GEOSException:
                reason = "polygon"
        else:
            stats["skip_" + reason] += 1
            skipped.append(dict(source=group, reason=reason, surface=list(mesh.groups)[mesh.material[group[0]]],
                                center=points[group].mean((0, 1)).tolist()))
            continue
        inserted.extend(created)
        patches.update(rows)
        touched.update(keys)
        actions.append(dict(source=group, parents=list(rows), area=saved,
                            center=points[group].mean((0, 1)).tolist()))
    if not patches:
        return dict(stats), []
    kept = np.flatnonzero(~np.isin(np.arange(len(faces)), list(patches)))
    vertices = mesh.vertices.tolist()
    new_ids, emitted, values, groups, parents = {}, [], [], [], []
    for act in actions:
        act["first"] = len(kept) + len(emitted)
        for i in act["parents"]:
            for xyz, uv, flags in patches[i]:
                triangle = []
                for q in xyz:
                    original = np.flatnonzero((points[i] == q).all(1))
                    if len(original):
                        index = mesh.faces[i, original[0]]
                    else:
                        if tuple(q) not in new_ids:
                            new_ids[tuple(q)] = len(vertices)
                            vertices.append(q)
                        index = new_ids[tuple(q)]
                    triangle.append(index)
                emitted.append(triangle)
                values.append(uv)
                groups.append(flags)
                parents.append(i)
        act["children"] = parents[act["first"] - len(kept):]
    parents = np.r_[kept, parents].astype(np.int64)
    output = np.vstack((mesh.faces[kept], emitted))
    used, compact = np.unique(output, return_inverse=True)
    v = np.asarray(vertices, dtype="<f4")[used]
    f = compact.reshape(-1, 3).astype("<u4")
    uv = np.concatenate((mesh.uv[kept], np.asarray(values, dtype="<f4")))
    sg = np.r_[mesh.sg[kept], groups].astype("<u4")
    before, after = Edges(faces).stats, Edges(position_ids(v)[f]).stats
    if after["multi"] > before["multi"] or after["winding"] > before["winding"]:
        return dict(stats, rejected_mesh=1), []
    write_mesh(mesh, map_name(mesh), parents, v, f, uv, sg, rebuild_groups=True)
    stats.update(patches=len(actions), replaced=len(patches), triangles=len(emitted))
    return dict(stats), actions


def verify(old, new, actions):
    from overlap import risks
    changed = [i for act in actions for i in act["parents"]]
    kept = np.flatnonzero(~np.isin(np.arange(len(old.faces)), changed))
    child = [i for act in actions for i in act["children"]]
    parents = np.r_[kept, child].astype(np.int64)
    require(len(parents) == len(new.faces) and list(old.groups) == list(new.groups) and
            np.array_equal(new.material, old.material[parents]), "Changed surface assignment")
    require(np.array_equal(old.vertices[old.faces[kept]], new.vertices[new.faces[:len(kept)]]) and
            np.array_equal(old.uv[kept], new.uv[:len(kept)]) and
            np.array_equal(old.sg[kept], new.sg[:len(kept)]), "Changed unrelated face")
    p, n, _ = geometry(new)
    for i, parent in enumerate(child, len(kept)):
        src = old.vertices[old.faces[parent]].astype(float)
        xy = axes(n[i])
        weights = barycentric(src[:, xy], p[i][:, xy])
        require(np.allclose(weights @ old.uv[parent], new.uv[i], rtol=1e-5, atol=.0002),
                "UV interpolation error")
    for welded in (False, True):
        invalid = risks(new, welded)
        require(not (invalid[:len(kept)] & ~risks(old, welded)[kept]).any(), "New invalid corner normal")
        require(not invalid[len(kept):].any(), "Invalid generated normal")
