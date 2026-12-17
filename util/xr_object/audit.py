"""Geometry diagnostics. Face numbers always refer to the original file."""

import numpy as np

from object_format import NORMALS


def manifold_edges(faces):
    start = faces.ravel().astype(np.uint64)
    end = np.roll(faces, -1, axis=1).ravel().astype(np.uint64)
    keys = (np.minimum(start, end) << 32) | np.maximum(start, end)
    order = keys.argsort(kind="stable")
    keys = keys[order]
    offsets = np.flatnonzero(np.r_[True, keys[:-1] != keys[1:], True])
    counts = np.diff(offsets)
    pairs = offsets[:-1][counts == 2]
    a, b = order[pairs], order[pairs + 1]
    return a, b, (start[a] == end[b]) & (start[a] != end[a]), int((counts > 2).sum())


def edge_bits(groups, corners):
    # face_smoth_flags.h uses the reversed edge order on backfaces.
    edge = corners % 3
    return np.left_shift(np.uint32(1), np.where(groups[corners // 3] & 8,
                                               (4 - edge) % 3, edge).astype(np.uint32))


def duplicates(points):
    # Sort the three positions, retaining permutation parity for winding.
    coords = points.copy()
    coords[coords == 0] = 0
    corners = coords.view("V12").reshape(-1, 3)
    order = np.argsort(corners, axis=1)
    ordered = np.take_along_axis(corners, order, axis=1)
    valid = (ordered[:, 0] != ordered[:, 1]) & (ordered[:, 1] != ordered[:, 2])
    keys = ordered.view("V36").ravel()
    ids = np.flatnonzero(valid)
    ids = ids[keys[ids].argsort(kind="stable")]
    matches = np.flatnonzero(keys[ids[1:]] == keys[ids[:-1]])
    i, j = ids[matches], ids[matches + 1]
    winding = (order[:, 1] - order[:, 0]) % 3
    same = winding[i] == winding[j]
    return i[same], j[same], i[~same], j[~same]


def geometry(mesh):
    points = mesh.vertices[mesh.faces].astype(np.float64)
    u, v = points[:, 1] - points[:, 0], points[:, 2] - points[:, 0]
    cross = np.cross(u, v)
    length = np.linalg.norm(cross, axis=1)
    return points, cross / np.maximum(length[:, None], 1e-30), length * 0.5


def components(mesh):
    """Return face counts and bounds for islands connected by exact positions."""
    _, ids = np.unique(mesh.vertices, axis=0, return_inverse=True)
    triangles = ids.ravel()[mesh.faces]
    parent = np.arange(len(mesh.vertices))
    while True:
        labels = parent[triangles]
        roots = labels.min(axis=1)
        if np.all(labels == roots[:, None]):
            break
        np.minimum.at(parent, labels, roots[:, None])
        parent = parent[parent]
    _, first, inverse, counts = np.unique(roots, return_index=True, return_inverse=True,
                                          return_counts=True)
    points = mesh.vertices[mesh.faces]
    low = np.full((len(counts), 3), np.inf)
    high = -low
    np.minimum.at(low, inverse.ravel(), points.min(axis=1))
    np.maximum.at(high, inverse.ravel(), points.max(axis=1))
    for i in counts.argsort()[::-1]:
        yield first[i], counts[i], *low[i], *high[i]


def describe_faces(mesh, ids):
    names = list(mesh.groups) + [None]
    uses = np.bincount(mesh.uv_ids.ravel())
    points, normals, area = geometry(mesh)
    a, b, consistent, _ = manifold_edges(mesh.faces)
    pairs = np.concatenate((np.stack((a, b), axis=1), np.stack((b, a), axis=1)))
    pairs = pairs[np.tile(consistent, 2) & np.isin(pairs[:, 0] // 3, ids)]
    neighbors = {int(i): int(j) for i, j in pairs}
    result = []
    for face in ids:
        edges = []
        for edge in range(3):
            corner = 3 * face + edge
            if corner not in neighbors:
                edges.append(None)
                continue
            other = neighbors[corner] // 3
            angle = np.degrees(np.arccos(np.clip(normals[face] @ normals[other], -1, 1)))
            edges.append(dict(face=other, surface=names[mesh.material[other]],
                              angle=float(angle) if area[face] and area[other] else None))
        result.append(dict(face=face, surface=names[mesh.material[face]],
                           sg=None if mesh.sg is None else int(mesh.sg[face]),
                           vertices=mesh.faces[face].tolist(), positions=points[face].tolist(),
                           uv=mesh.uv[face].tolist(), uv_uses=uses[mesh.uv_ids[face]].tolist(),
                           neighbors=edges))
    return result


def inspect_mesh(mesh, emit, include_edges):
    points, normals, area = geometry(mesh)
    findings = {}
    names = list(mesh.groups) + [""]

    def record(kind, ids, others=None, details=True):
        findings[kind] = len(ids)
        if not details:
            return
        for index, face in enumerate(ids):
            other = None if others is None else others[index]
            emit(kind, face, names[mesh.material[face]], other,
                 "" if other is None else names[mesh.material[other]], *points[face].mean(0))

    record("unassigned", np.flatnonzero(mesh.material < 0))
    record("tiny_area", np.flatnonzero(area < 1e-6))
    longest = np.linalg.norm(points - np.roll(points, -1, axis=1), axis=2).max(axis=1)
    record("sliver", np.flatnonzero((longest > 1) & (2 * area < 0.001 * longest)))
    uv = mesh.uv.astype(np.float64)
    u, v = uv[:, 1] - uv[:, 0], uv[:, 2] - uv[:, 0]
    determinant = np.abs(u[:, 0] * v[:, 1] - u[:, 1] * v[:, 0])
    record("zero_uv", np.flatnonzero(determinant == 0))
    # Squared Frobenius norm / determinant equals r + 1/r for stretch ratio r >= 1.
    ab, ac = points[:, 1] - points[:, 0], points[:, 2] - points[:, 0]
    gram = ((u * u).sum(1) * (ac * ac).sum(1) + (v * v).sum(1) * (ab * ab).sum(1)
            - 2 * (u * v).sum(1) * (ab * ac).sum(1))
    stretched = (determinant > 0) & (area > 0) & (gram > 100.01 * 2 * area * determinant)
    record("stretched_uv", np.flatnonzero(stretched))
    same, same_b, opposite, opposite_b = duplicates(mesh.vertices[mesh.faces])
    record("coincident", same, same_b)
    record("opposite", opposite, opposite_b)
    if NORMALS in mesh.parts:
        stored = np.frombuffer(mesh.parts[NORMALS], "<f4").reshape(-1, 3, 3)
        # LoadMesh flips X and Z of explicit normals.
        dots = np.einsum("ijk,ik->ij", stored * [-1, 1, -1], normals)
        record("check_normal", np.flatnonzero((dots.min(axis=1) <= 0) & (area > 1e-6)))

    a, b, consistent, multi = manifold_edges(mesh.faces)
    i, j = a // 3, b // 3
    dot = np.einsum("ij,ij->i", normals[i], normals[j])
    findings["nonmanifold_edges"] = multi
    findings["unused_vertices"] = len(mesh.vertices) - len(np.unique(mesh.faces))
    findings["winding_conflicts"] = int((~consistent).sum())
    check = (~consistent) & (dot < -0.99999) & (mesh.material[i] == mesh.material[j])
    record("check_winding", i[check], j[check])
    if mesh.sg is not None:
        left = (mesh.sg[i] & edge_bits(mesh.sg, a)) != 0
        right = (mesh.sg[j] & edge_bits(mesh.sg, b)) != 0
        valid = consistent & (((mesh.sg[i] ^ mesh.sg[j]) & 8) == 0)
        valid &= (area[i] > 1e-6) & (area[j] > 1e-6)
        for label, test in (
            ("edge_disagreement", left != right),
            ("smooth_sharp_angle", ~left & ~right & (dot <= 0.05)),
            ("hard_curve", (left | right) & (dot > 0.51) & (dot < 0.999)),
        ):
            mask = valid & test
            record(label, i[mask], j[mask], include_edges)
    return findings
