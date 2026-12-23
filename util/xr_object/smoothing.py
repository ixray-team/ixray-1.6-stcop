"""Restore edge smoothing while retaining topology, surface assignments and UVs."""

from collections import Counter

import numpy as np

from audit import edge_bits, geometry, manifold_edges
from object_format import NORMALS, SG, ObjectFile, require
from profiles import KEEP, NAMES, PLANE, SHARP, TUBE, REVOLVED, connected, dot, profile_runs
from topology import Edges, next_corner, position_ids
from tubes import tube_edges
from revolved import revolved_edges


def corner_normals(faces, normals, groups):
    """Sum unit face normals in each connected fan, as in xrLC normalFromAdj."""
    # Include existing multi-face edges and same-direction pairs in this diagnostic.
    corners = np.arange(faces.size)
    soft = corners[(groups[corners // 3] & edge_bits(groups, corners)) == 0]
    ends = next_corner(soft)
    start, end = faces.ravel()[soft], faces.ravel()[ends]
    low = np.minimum(start, end).astype(np.int64)
    high = np.maximum(start, end)
    key = (low * (int(faces.max()) + 1) + high) * 2 + ((groups[soft // 3] >> 3) & 1)
    order = key.argsort(kind="stable")
    pairs = np.flatnonzero(np.diff(key[order]) == 0)
    first = np.where(start < end, soft, ends)
    last = np.where(start < end, ends, soft)
    i, j = order[pairs], order[pairs + 1]
    fans = connected(faces.size, np.r_[first[i], last[i]], np.r_[first[j], last[j]])
    summed = np.stack([np.bincount(fans, weights=np.repeat(axis, 3), minlength=faces.size)
                       for axis in normals.T], axis=1)
    summed /= np.maximum(np.linalg.norm(summed, axis=1, keepdims=True), 1e-15)
    return summed[fans].reshape(-1, 3, 3)


def invalid_corners(faces, normals, area, groups):
    vn = corner_normals(faces, normals, groups)
    return (dot(vn, normals[:, None, :]) <= 0.001) & (area[:, None] > 1e-6)


def update(groups, a, b, labels):
    # A face can occur three times. Fancy indexing with |= would lose updates.
    result = groups.copy()
    for edges in (a, b):
        hard = edges[labels == SHARP]
        soft = edges[(labels != KEEP) & (labels != SHARP)]
        np.bitwise_or.at(result, hard // 3, edge_bits(groups, hard))
        np.bitwise_and.at(result, soft // 3, ~edge_bits(groups, soft))
    return result


def restore_mesh(mesh, sharp_angle=60, details=None, *, round_only=False):
    if NORMALS in mesh.parts:
        return None, {"skipped_explicit_normals": 1}
    if mesh.sg is None:
        return None, {"skipped_unsupported_sg": 1}

    points, normals, area = geometry(mesh)
    positions = position_ids(mesh.vertices)
    faces = positions[mesh.faces] if round_only else mesh.faces
    a, b, ok, _ = manifold_edges(faces)
    i, j = a // 3, b // 3
    sg = mesh.sg
    ok &= (area[i] > 1e-6) & (area[j] > 1e-6)
    ok &= (mesh.material[i] >= 0) & (mesh.material[j] >= 0)
    # Leave foreign SG values and possible backfaces completely untouched.
    ok &= (sg[i] <= 7) & (sg[j] <= 7)
    valid = ok & (mesh.material[i] == mesh.material[j])
    # Two independent indexed sheets can share an edge after the SDK weld.
    # Do not reopen a protected hard seam through planar or profile recognition.
    if not round_only and positions.max() + 1 != len(positions):
        unsafe = np.zeros(mesh.faces.size, dtype=bool)
        unsafe[Edges(positions[mesh.faces]).conflicts()] = True
        valid &= ~unsafe[a] & ~unsafe[b]
    angle = np.rad2deg(np.arccos(np.clip(dot(normals[i], normals[j]), -1, 1)))
    labels = np.full(len(a), KEEP, dtype=np.uint8)
    stats = Counter(protected_sg_faces=int((sg > 7).sum()))
    left = (sg[i] & edge_bits(sg, a)) != 0
    right = (sg[j] & edge_bits(sg, b)) != 0
    if not round_only:
        flat = valid & (angle <= 0.5)
        panels = connected(len(points), i[flat], j[flat])
        labels[flat] = PLANE
        labels[ok & (angle >= sharp_angle)] = SHARP
        bends = np.flatnonzero(valid & ~flat & (angle <= 70) & (panels[i] != panels[j]))
        for run, kind in profile_runs(points, normals, panels, a[bends], b[bends], angle[bends]):
            labels[bends[run]] = kind
            stats[NAMES[kind] + "_runs"] += 1

        # A bend has no common extrusion axis. Require complete, connected rings
        # before relaxing any remaining hard edges on its side wall.
        pending = valid & (labels == KEEP) & (left | right) & (angle < 55)
        if pending.any():
            tubes, stats["tube_runs"] = tube_edges(mesh, a, b, valid, pending, angle)
            labels[tubes & pending] = TUBE
    pending = valid & (labels == KEEP) & (left | right) & (angle < min(sharp_angle, 52))
    if pending.any():
        matched, stats["revolved_runs"] = revolved_edges(points, normals, faces, a, b, valid, pending, angle)
        labels[matched] = REVOLVED
    # Count real shading transitions separately from matching a one-sided hard flag.
    already = np.where(labels == SHARP, left & right, ~left & ~right)
    labels[already] = KEEP
    planned = int(np.count_nonzero(labels))
    # BuilderRemote.cpp clears the backface flag on export. Check both interpretations.
    masks = [np.uint32(0xffffffff)]
    if np.any(sg & 8):
        masks.append(~np.uint32(8))

    variants = [mesh.faces]
    if round_only and positions.max() + 1 != len(positions):
        variants.append(faces)

    def risks(groups):
        return np.stack([invalid_corners(indices, normals, area, groups & mask)
                         for indices in variants for mask in masks])

    before = risks(sg)
    for _ in range(6):
        result = update(sg, a, b, labels)
        after = risks(result)
        new = (after & ~before).any(axis=0)
        if not new.any():
            break
        # Revert edits incident to the whole affected vertex, including indirect fan links.
        blocked = np.zeros(len(mesh.vertices), dtype=bool)
        blocked[faces[new]] = True
        labels[blocked[faces.ravel()[a]] | blocked[faces.ravel()[b]]] = KEEP
    else:
        labels.fill(KEEP)
        result, after = sg, before
    require(np.all(((sg ^ result) & ~np.uint32(7)) == 0), "Changed non-edge bits")
    changed = np.flatnonzero(labels)
    stats.update(changed_edges=len(changed), changed_faces=int(np.count_nonzero(sg != result)),
                 unsafe_before=int(before[0].sum()), unsafe_after=int(after[0].sum()),
                 export_unsafe_before=int(before[-1].sum()), export_unsafe_after=int(after[-1].sum()),
                 guarded_edges=planned - len(changed))
    for kind, name in enumerate(NAMES[1:], 1):
        stats[name + "_edits"] = int((labels == kind).sum())
    stats["hardened"] = int(((labels == SHARP) & ~left & ~right).sum())
    stats["synchronized"] = stats["sharp_edits"] - stats["hardened"]
    stats["softened"] = len(changed) - stats["sharp_edits"]
    if details is not None:
        for edge in changed:
            details(int(i[edge]), int(j[edge]), NAMES[labels[edge]], round(float(angle[edge]), 3),
                    int(left[edge]), int(right[edge]))
    return result, dict(stats)


def restore_object(data, sharp_angle, emit=None, only_mesh=None, *, round_only=False):
    obj = ObjectFile(data)
    require(obj.encode() == data, "Input does not round-trip")
    require(only_mesh is None or only_mesh in obj.meshes, "Unknown mesh ID")
    rows = []
    for number, mesh in obj.meshes.items():
        if only_mesh is not None and number != only_mesh:
            continue
        if obj.body[0x0903][0] & (8 | 32):
            stats = {"skipped_occluder": 1}
        else:
            def output(*values):
                emit(number, mesh.name, *values)
            groups, stats = restore_mesh(mesh, sharp_angle, output if emit else None, round_only=round_only)
            if groups is not None:
                mesh.parts[SG] = groups.tobytes()
        rows.append(dict(id=number, name=mesh.name, stats=stats))
    result = obj.encode()
    check = ObjectFile(result)
    require(check.encode() == result, "Output does not round-trip")
    for number, mesh in check.meshes.items():
        require(mesh.parts == obj.meshes[number].parts, f"Mesh {number} changed on reload")
    return result, rows
