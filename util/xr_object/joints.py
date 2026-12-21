"""Remove matching buried end faces, including grids of touching panels."""

from collections import Counter, defaultdict
from itertools import combinations, product

import numpy as np

from audit import geometry
from object_format import BBOX, FACES, FLAGS, MESH_VERSION, NAME, SFACE, SG, VERTS, VMAPS, VMREFS
from overlap import edges, layer_boundary
from topology import Edges, map_name, position_ids, write_mesh


def editable(mesh, surfaces, *, allow_cutout=False):
    known = {MESH_VERSION, NAME, FLAGS, BBOX, 0x1010, VERTS, FACES, VMREFS, SFACE, VMAPS, SG}
    if mesh.parts.keys() - known or not map_name(mesh):
        return None
    allowed = []
    for name in mesh.groups:
        surface = surfaces[name]
        shaders = (surface["compiler"] + " " + surface["shader"]).casefold()
        allowed.append(bool(surface["texture"]) and not (surface["flags"] & 1) and
                       (allow_cutout or "aref" not in shaders) and
                       not any(t in shaders for t in ("collision", "occlud", "invisible", "decal",
                                                       "blend", "alpha", "glass", "nosun")))
    return np.array(allowed + [False])[mesh.material] & (mesh.material >= 0) & (mesh.sg <= 7)


def edge_map(faces, candidates):
    # Include every incident face, even ineligible materials and separate UV islands.
    adjacent = defaultdict(list)
    selected = np.unique(faces[candidates])
    for i in np.flatnonzero(np.isin(faces, selected).sum(1) >= 2).tolist():
        for edge, direction in edges(faces[i]):
            adjacent[edge].append((i, direction))
    return adjacent


def interfaces(faces, points, normals, adjacent, eligible, physical):
    # Opposite triangles with a common perimeter edge either match directly
    # or supply all four corners of a panel with different diagonals.
    lookup = defaultdict(list)
    for i in sorted({i for uses in adjacent.values() for i, _ in uses if eligible[i]}):
        lookup[tuple(sorted(faces[i]))].append(i)
    seen = set()
    for edge, uses in adjacent.items():
        if len(uses) < 4 or len(uses) > 16:
            continue
        for (i, di), (j, dj) in combinations(uses, 2):
            if di == dj or not eligible[i] or not eligible[j] or physical[i] != physical[j]:
                continue
            if normals[i] @ normals[j] > -.9998:
                continue
            a, b = edge
            c = next(v for v in faces[i] if v not in edge)
            d = next(v for v in faces[j] if v not in edge)
            if c == d:
                key = (min(i, j), max(i, j))
                if key not in seen:
                    seen.add(key)
                    yield key
                continue
            for k, l in product(lookup.get(tuple(sorted((a, c, d))), ()),
                                lookup.get(tuple(sorted((b, c, d))), ())):
                key = tuple(sorted((i, j, k, l)))
                if key in seen:
                    continue
                seen.add(key)
                if physical[k] != physical[i] or physical[l] != physical[i]:
                    continue
                normal = normals[i]
                if min(abs(normals[k] @ normal), abs(normals[l] @ normal)) < .9998:
                    continue
                if np.max(abs((points[list(key)] - points[i, 0]) @ normal)) > .001:
                    continue
                yield key


def candidate(group, faces, normals, adjacent):
    axis = normals[group[0]]
    left = [i for i in group if normals[i] @ axis > 0]
    right = [i for i in group if normals[i] @ axis < 0]
    if len(left) != len(right):
        return None
    rim = layer_boundary(faces, left)
    if len(rim) != len(left) + 2 or rim != {k: -d for k, d in layer_boundary(faces, right).items()}:
        return None
    # A diagonal must not support unrelated geometry.
    for i in group:
        for key, _ in edges(faces[i]):
            if key not in rim and any(j not in group for j, _ in adjacent[key]):
                return None
    if any(len(adjacent[key]) < 4 for key in rim):
        return None
    return rim


def valid_wall(edge, direction, group, walls, faces, points, normals, eligible, physical):
    # Walls must extend into opposite half-spaces, each behind its own cap.
    (a, da), (b, db) = walls
    if da == db or normals[a] @ normals[b] < 0:
        return False
    normal = normals[group[0]]
    for i, sign in walls:
        if not eligible[i] or physical[i] != physical[group[0]]:
            return False
        other = next((k for k, v in enumerate(faces[i]) if v not in edge), None)
        if other is None:
            return False
        origin = points[i, (other + 1) % 3]
        if (points[i, other] - origin) @ normal * sign * direction <= .0001:
            return False
    return True


def crossing(uses, normals, eligible, physical):
    # Four contacting solids give four radial directions, each with two
    # opposite faces. The two through-planes can be resolved independently.
    if len(uses) != 8 or len({physical[i] for i, _ in uses}) != 1:
        return False
    if not all(eligible[i] for i, _ in uses):
        return False
    rays = np.array([normals[i] * sign for i, sign in uses])
    cos = rays @ rays.T
    return (np.all((cos > .999).sum(1) == 2) and np.all((cos < -.999).sum(1) == 2)
            and np.all((abs(cos) < .25).sum(1) == 4))


def buried(groups, adjacent, faces, points, normals, eligible, physical):
    # At a shared edge of four solids every interface disappears together.
    # Prune to a fixed point so a failed seam never opens its neighbours.
    owners = {i: group for group in groups for i in group}
    active = set(groups)
    while active:
        invalid, anchored = set(), set()
        links = defaultdict(set)
        for group in active:
            retained = 0
            supports = 0
            for edge, direction in groups[group].items():
                uses = adjacent[edge]
                walls = [(i, d) for i, d in uses if owners.get(i) not in active]
                if crossing(uses, normals, eligible, physical):
                    n = normals[group[0]]
                    continuation = {owners[i] for i, _ in uses if owners.get(i) in active
                                    and direction * groups[owners[i]][edge] * (n @ normals[owners[i][0]]) < -.999}
                    if len(continuation) != 1:
                        invalid.add(group)
                        break
                    links[group].update(continuation)
                elif len(walls) == 2 and valid_wall(edge, direction, group, walls, faces, points,
                                                  normals, eligible, physical):
                    anchored.add(group)
                    supports += 1
                elif len(walls) == 2 and len(groups[group]) == 4:
                    # A blocked neighbouring panel may retain its paired end
                    # faces. Both must continue outwards in the same plane.
                    (a, da), (b, db) = walls
                    n = normals[group[0]]
                    if (da == db or normals[a] @ normals[b] > -.99999 or
                            any(not eligible[i] or physical[i] != physical[group[0]] or
                                direction * sign * (n @ normals[i]) > -.99999
                                for i, sign in walls)):
                        invalid.add(group)
                        break
                    retained += 1
                elif not walls:
                    others = {owners[i] for i, _ in uses} - {group}
                    # Require a continuation across the edge in the same plane.
                    n = normals[group[0]]
                    if not any(direction * groups[g][edge] * (n @ normals[g[0]]) < -.999 for g in others):
                        invalid.add(group)
                        break
                    links[group].update(others)
                else:
                    invalid.add(group)
                    break
            # Require direct exterior support on two other edges and
            # never terminate a strip on more than one retained panel.
            if retained and (retained > 1 or supports < 2):
                invalid.add(group)
        if invalid:
            active -= invalid
            continue
        # Fully doubled sheets have no boundary with supporting exterior walls.
        stack = list(anchored)
        while stack:
            for neighbour in links[stack.pop()] - anchored:
                anchored.add(neighbour)
                stack.append(neighbour)
        return sorted(anchored)
    return []


def repair(mesh, surfaces):
    eligible = editable(mesh, surfaces)
    if eligible is None:
        return dict(unsupported=1), []
    faces = position_ids(mesh.vertices)[mesh.faces]
    before = Edges(faces)
    stats = Counter(multi_before=before.stats["multi"], multi_after=before.stats["multi"])
    if not len(before.multi):
        return dict(stats), []
    points, normals, area = geometry(mesh)
    eligible &= area > 1e-5
    # Only compare physical material and shader behaviour. Two sides of a
    # joint may have different textures and independently authored UVs.
    props = [tuple(surfaces[k][key] for key in ("compiler", "shader", "material")) for k in mesh.groups]
    physical = [props[i] if i >= 0 else None for i in mesh.material]
    adjacent = edge_map(faces, np.unique(before.multi // 3))
    options = {}
    for group in interfaces(faces, points, normals, adjacent, eligible, physical):
        rim = candidate(group, faces, normals, adjacent)
        if rim:
            options[group] = rim
    counts = Counter(i for group in options for i in group)
    groups = {g: rim for g, rim in options.items() if all(counts[i] == 1 for i in g)}
    accepted = buried(groups, adjacent, faces, points, normals, eligible, physical)
    if not accepted:
        return dict(stats), []
    deleted = {i for group in accepted for i in group}
    kept = np.flatnonzero(~np.isin(np.arange(len(faces)), sorted(deleted)))
    if len(np.unique(mesh.material[kept])) != len(np.unique(mesh.material)):
        return dict(stats, protected_surface=1), []
    after = Edges(faces[kept]).stats
    if any(after[k] > before.stats[k] for k in after) or after["multi"] >= before.stats["multi"]:
        return dict(stats, rejected_edges=1), []
    used, new = np.unique(mesh.faces[kept], return_inverse=True)
    write_mesh(mesh, map_name(mesh), kept, mesh.vertices[used], new.reshape(-1, 3).astype("<u4"),
               mesh.uv[kept], mesh.sg[kept])
    stats.update(interfaces=len(accepted), removed=len(deleted))
    stats["multi_after"] = after["multi"]
    return dict(stats), [dict(kind="interface", removed=list(group), center=points[list(group)].mean((0, 1)).tolist())
                         for group in accepted]
