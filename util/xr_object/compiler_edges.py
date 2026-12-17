"""Correlate xrLC MultipleEdges with exported static faces, without editing the project."""

import csv
import struct
from collections import Counter, defaultdict

import numpy as np

from object_format import chunks, require


def edge_keys(a, b, count):
    # np.arange defaults to int32 on some Windows versions.
    return np.minimum(a, b).astype(np.int64) * count + np.maximum(a, b)


def weld(vertices, tolerance):
    from scipy.spatial import cKDTree

    parent = np.arange(len(vertices), dtype=np.int64)
    pairs = cKDTree(vertices).query_pairs(tolerance, p=np.inf, output_type="ndarray")
    a, b = pairs.T
    # Approximate the compiler's metre cells. Reject unmatched endpoints below.
    same = np.all(np.floor(vertices[a]) == np.floor(vertices[b]), axis=1)
    close = np.all(abs(vertices[a] - vertices[b]) < tolerance, axis=1)
    pairs = pairs[same & close]
    for i, j in pairs[np.lexsort((pairs[:, 0], pairs[:, 1]))]:
        if parent[i] == i and parent[j] == j:
            parent[j] = i
    return parent


def classify(points, edge):
    if len(points) < 3:
        return "unmatched"
    axis = edge[1] - edge[0]
    direction = np.cross(points - edge[0], axis)
    lengths = np.linalg.norm(direction, axis=1)
    if (lengths < 1e-12).any():
        return "degenerate"
    direction /= lengths[:, None]
    angles = (direction @ direction.T)[np.triu_indices(len(points), 1)]
    if angles.max() > .9999995:
        return "same_half_plane"
    if (angles < -.9999995).sum() >= 2:
        return "crossing"
    if angles.min() < -.9999995:
        return "branch"
    return "junction"


def report(project, errors, output):
    from scipy.spatial import cKDTree

    data = chunks(project.read_bytes(), 1, 2, 3, 4, 7, 16)
    raw = chunks(errors.read_bytes(), 1)[1]
    require(len(raw) >= 4 and len(raw) == 4 + 24 * struct.unpack_from("<I", raw)[0], "Invalid edge chunk")
    edges = np.frombuffer(raw, "<f4", offset=4).reshape(-1, 2, 3)
    require(len(data[1]) >= 8 and len(data[3]) % 44 == len(data[4]) % 16 == len(data[7]) % 144 == 0,
            "Unsupported build.prj layout")
    tolerance = struct.unpack_from("<f", data[1], 4)[0]
    require(0 <= tolerance < 1, "Unexpected welding distance")
    vertices = np.frombuffer(data[2], "<f4").reshape(-1, 3)
    n = len(data[3]) // 44
    faces = np.ndarray((n, 3), "<u4", data[3], strides=(44, 4))
    materials = np.ndarray((n,), "<u2", data[3], offset=36, strides=(44,))
    textures = np.frombuffer(data[4], "<u2").reshape(-1, 8)[:, 0]
    names = [bytes(data[7][i:i+128]).partition(b"\0")[0].decode("cp1251")
             for i in range(0, len(data[7]), 144)]
    sg = np.frombuffer(data[16], "<u4")
    require(len(sg) == n and np.all(faces < len(vertices)) and np.all(materials < len(textures)) and
            np.all(textures[materials] < len(names)), "Invalid project indices")
    parent = weld(vertices, tolerance)
    indices = parent[cKDTree(vertices).query(edges)[1]]
    require(np.array_equal(vertices[indices], edges), "Unmatched endpoints. Check project, weld and tessellation settings")
    keys, first, counts = np.unique(edge_keys(*indices.T, len(vertices)), return_index=True, return_counts=True)
    matches = defaultdict(list)
    if len(keys):
        welded = parent[faces]
        front = ((sg & 8) == 0) | (sg == 0xffffffff)
        valid = front & (welded != np.roll(welded, 1, axis=1)).all(1)
        for j in range(3):
            ids = edge_keys(welded[:, j], welded[:, (j+1) % 3], len(vertices))
            where = keys.searchsorted(ids).clip(max=len(keys)-1)
            for face in np.flatnonzero(valid & (keys[where] == ids)):
                matches[where[face]].append((face, welded[face, (j+2) % 3]))
    stats = Counter(records=len(edges), unique=len(keys))
    with output.open("w", encoding="utf-8-sig", newline="") as file:
        writer = csv.writer(file, delimiter=";")
        writer.writerow(["x0", "y0", "z0", "x1", "y1", "z1", "reports", "kind", "front_ids", "textures"])
        for k, source in enumerate(first):
            hit = matches[k]
            points = vertices[[v for _, v in hit]].astype(float)
            kind = classify(points, edges[source].astype(float))
            stats[kind] += 1
            labels = sorted({names[textures[materials[i]]] for i, _ in hit})
            writer.writerow([*edges[source].ravel(), counts[k], kind, ",".join(str(i) for i, _ in hit),
                             ",".join(labels)])
    return dict(stats)
