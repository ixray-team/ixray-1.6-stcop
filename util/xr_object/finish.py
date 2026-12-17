"""Opt-in repairs for static Edges meshes. Never alter an explicit normal stream."""

import struct
from collections import defaultdict

import numpy as np

from audit import edge_bits, geometry
from object_format import FACES, NORMALS, SG, VMAPS, VMREFS, ObjectFile, require
from profiles import dot
from smoothing import corner_normals
from topology import map_name, position_ids, remap_uv


def equivalent_surfaces(obj):
    buckets = defaultdict(list)
    for name, values in obj.surfaces.items():
        buckets[tuple(sorted(values.items()))].append(name)
    return [names for names in buckets.values() if len(names) > 1]


def guard_normals(mesh):
    """Split only bad corner fans, checking both SDK and exported edge numbering."""
    _, normals, area = geometry(mesh)
    ids = position_ids(mesh.vertices)[mesh.faces]
    groups = mesh.sg.copy()

    def risks():
        for faces, flags in ((mesh.faces, groups), (ids, groups & ~np.uint32(8))):
            vn = corner_normals(faces, normals, flags)
            yield (dot(vn, normals[:, None]) <= 0.001) & (area[:, None] > 1e-6)

    before = list(risks())
    current = before
    for _ in range(12):
        if not any(mask.any() for mask in current):
            break
        previous = groups.copy()
        for mask, flags in zip(current, (previous, previous & ~np.uint32(8))):
            corners = np.flatnonzero(mask)
            edges = np.r_[corners, corners // 3 * 3 + (corners + 2) % 3]
            # One hard side breaks a fan. Leave other sectors around the same vertex alone.
            np.bitwise_or.at(groups, edges // 3, edge_bits(flags, edges))
        current = list(risks())
        if np.array_equal(previous, groups):
            break
    require(all(not (new & ~old).any() for old, new in zip(before, current)), "New invalid normal")
    require(np.array_equal(groups >> 3, mesh.sg >> 3), "Changed non-edge bits")
    changed = np.flatnonzero(groups != mesh.sg)
    mesh.parts[SG] = groups.tobytes()
    return dict(indexed_before=int(before[0].sum()), indexed_after=int(current[0].sum()),
                welded_before=int(before[1].sum()), welded_after=int(current[1].sum()),
                changed_faces=len(changed)), changed.tolist()


def point_uv(mesh, surfaces):
    """Regularize visible point samples around their original centroid, preserving all other UVs."""
    ids = np.flatnonzero(np.all(mesh.uv == mesh.uv[:, :1], axis=(1, 2)))
    if not len(ids):
        return {}, []
    names = list(mesh.groups)
    uv = mesh.uv.copy()
    changed = []
    skipped = 0
    for face in ids:
        material = mesh.material[face]
        if material < 0:
            continue
        surface = surfaces[names[material]]
        compiler = surface["compiler"].lower()
        if not surface["texture"] or any(token in compiler for token in ("collision", "occlud", "invisible")):
            skipped += 1
            continue
        points = mesh.vertices[mesh.faces[face]].astype(float)
        normal = np.cross(points[1] - points[0], points[2] - points[0])
        if np.linalg.norm(normal) < 2e-7:
            skipped += 1
            continue
        # Use a stable in-plane frame. Bound the displacement to 1/16 texel at 1024.
        normal /= np.linalg.norm(normal)
        axis = np.eye(3)[np.argmin(abs(normal))]
        tangent = np.cross(axis, normal)
        tangent /= np.linalg.norm(tangent)
        local = (points - points.mean(0)) @ np.stack((tangent, np.cross(normal, tangent))).T
        # Keep the narrow axis representable after s24_tc_base quantization.
        u, s, vt = np.linalg.svd(local, full_matrices=False)
        local = (u * np.maximum(s, s[0] * .25)) @ vt
        trial = (uv[face, 0] + local / (16384 * np.linalg.norm(local, axis=1).max())).astype('<f4')
        packed = np.floor(trial * 1024)
        packed = packed * 256 + np.floor((trial * 1024 - packed) * 255.5)
        a, b = packed[1:] - packed[0]
        if (a[0] * b[1] <= a[1] * b[0] or
                np.linalg.norm(trial - np.roll(trial, 1, axis=0), axis=1).sum() < .5 / 4096):
            skipped += 1
            continue
        uv[face] = trial
        changed.append(int(face))
    if changed:
        name = map_name(mesh)
        require(name and len(np.unique(mesh.faces)) == len(mesh.vertices), "Cannot safely rebuild UV references")
        refs, mesh.parts[VMREFS], mesh.parts[VMAPS] = remap_uv(mesh.faces, uv, name)
        mesh.parts[FACES] = struct.pack("<I", len(mesh.faces)) + np.stack((mesh.faces, refs), axis=2).tobytes()
    return dict(regularized=len(changed), skipped=skipped), changed


def finish_object(data, mode, only_mesh=None):
    obj = ObjectFile(data)
    require(obj.encode() == data, "Input does not round-trip")
    require(only_mesh is None or only_mesh in obj.meshes, "Unknown mesh ID")
    rows = []
    for number, mesh in obj.meshes.items():
        if only_mesh is not None and number != only_mesh:
            continue
        findings = []
        if obj.body[0x0903][0] & (8 | 32) or NORMALS in mesh.parts or mesh.sg is None:
            stats, actions = dict(protected=1), []
        elif any(obj.surfaces[key]["material"].casefold() == r"materials\occ" for key in mesh.groups):
            # Level Editor also exports embedded occluders from ordinary scene meshes.
            stats, actions = dict(protected_occlusion=1), []
        elif mode == "joints":
            from joints import repair
            stats, actions = repair(mesh, obj.surfaces)
        elif mode == "partial":
            from partial import repair
            stats, actions = repair(mesh, obj.surfaces, findings)
        elif mode == "overlaps":
            from overlap import repair
            stats, actions, findings = repair(mesh, obj.surfaces)
        elif mode == "normals":
            stats, actions = guard_normals(mesh)
        elif mode == "point-uv":
            stats, actions = point_uv(mesh, obj.surfaces)
        elif mode == "dissolve":
            from dissolve import dissolve
            stats, actions = dissolve(mesh)
        else:
            raise ValueError("Unknown operation")
        rows.append(dict(id=number, name=mesh.name, stats=stats, actions=actions))
        if findings:
            rows[-1]["skipped" if mode == "partial" else "overlaps"] = findings
    result = obj.encode()
    check = ObjectFile(result)
    require(check.encode() == result, "Output does not round-trip")
    for row in rows:
        old, new = obj.meshes[row["id"]], check.meshes[row["id"]]
        if not row["actions"]:
            require(old.parts == new.parts, "Unexpected change")
        elif mode == "partial":
            from partial import verify
            verify(old, new, row["actions"])
        elif mode in ("overlaps", "joints"):
            from overlap import verify
            verify(old, new, row["actions"])
        elif mode == "dissolve":
            from dissolve import verify
            verify(old, new, row["actions"])
        else:
            require(np.array_equal(old.faces, new.faces) and np.array_equal(old.material, new.material)
                    and np.array_equal(old.vertices, new.vertices), "Changed geometry")
            if mode == "point-uv":
                ids = np.flatnonzero((old.uv != new.uv).any(axis=(1, 2)))
                require(ids.tolist() == row["actions"] and np.array_equal(old.sg, new.sg), "Changed shared UV")
                require(np.max(abs(old.uv[ids].mean(1) - new.uv[ids].mean(1))) < 1e-6, "Changed UV centroid")
            else:
                require(np.array_equal(old.uv, new.uv), "Changed UV")
    return result, rows, equivalent_surfaces(obj)
