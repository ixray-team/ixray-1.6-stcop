"""Recognize tubular surfaces by following closed cross sections along their bends."""

from collections import defaultdict, namedtuple

import numpy as np

from profiles import connected, dot
from topology import Edges, next_corner


Section = namedtuple("Section", "center normal radius count")


def take_loop(links):
    # Require one simple oriented loop, without branches or repeated vertices.
    if len(links) < 8:
        return []
    first = vertex = next(iter(links))
    order = []
    while vertex in links:
        order.append(vertex)
        vertex = links.pop(vertex)
    return order if vertex == first and len(order) >= 8 else []


def section(points):
    # Midpoints introduced by triangulation do not change the cross section.
    local = points - points.mean(axis=0)
    _, _, axes = np.linalg.svd(local, full_matrices=False)
    projected = local @ axes[:2].T
    edges = np.roll(projected, -1, axis=0) - projected
    edges /= np.maximum(np.linalg.norm(edges, axis=1, keepdims=True), 1e-12)
    points = points[dot(edges, np.roll(edges, 1, axis=0)) < np.cos(np.deg2rad(5))]
    if len(points) < 8:
        return None
    center = points.mean(axis=0)
    local = points - center
    _, scale, basis = np.linalg.svd(local, full_matrices=False)
    radius = np.linalg.norm(local, axis=1)
    mean = radius.mean()
    if mean < 1e-5 or scale[1] < .60 * scale[0] or np.max(abs(local @ basis[2])) > .055 * mean:
        return None
    # Normalize elliptical sections before testing angular spacing in loop
    # order. Use projected radii as well as spacing to reject chamfered boxes.
    x, y = ((local @ basis[:2].T) / scale[:2]).T
    radii = np.hypot(x, y)
    if np.ptp(radii) > .08 * radii.mean():
        return None
    angles = np.arctan2(y, x)
    delta = np.roll(angles, -1) - angles
    turn = np.arctan2(np.sin(delta), np.cos(delta)) * len(points) / (2 * np.pi)
    if np.max(abs(turn - np.sign(turn[0]))) > .22:
        return None
    return Section(center, basis[2], mean, len(points))


def bridge_slits(vertices, faces, rim):
    # Recognition only. A decompiled ring can have narrow slots with paired
    # boundary samples. Never create new edges in the source or change its UVs.
    if len(rim) > 256:
        return None
    start = faces.ravel()[rim]
    end = faces.ravel()[next_corner(rim)]
    if len(np.unique(start)) != len(start):
        return None
    xyz = vertices[start]
    lengths = np.linalg.norm(xyz - vertices[end], axis=1)
    distances = np.linalg.norm(xyz[:, None] - xyz, axis=2)
    np.fill_diagonal(distances, np.inf)
    other = distances.argmin(axis=1)
    ids = np.arange(len(start))
    pairs = (other[other] == ids) & (ids < other)
    pairs &= distances[ids, other] < .2 * np.minimum(lengths, lengths[other])
    if not pairs.any():
        return None
    # Compact locally to avoid copying a whole scene mesh for each strip.
    keys, indices = np.unique(faces, return_inverse=True)
    points = vertices[keys].astype(float)
    left = np.searchsorted(keys, start[pairs])
    right = np.searchsorted(keys, start[other[pairs]])
    remap = np.arange(len(keys))
    remap[right] = left
    points[left] = (points[left] + points[right]) * .5
    merged = remap[indices].reshape(faces.shape)
    if np.any(merged == np.roll(merged, -1, axis=1)):
        return None
    return tube_bands(points, merged, allow_slits=False)


def tube_bands(vertices, faces, allow_slits=True):
    edges = Edges(faces)
    rim = edges.boundary
    if len(rim) < 16 or len(edges.multi) or not edges.ok.all():
        return None
    starts = faces.ravel()[rim]
    ends = faces.ravel()[next_corner(rim)]
    links = dict(zip(starts, ends))
    if len(links) != len(rim):
        return None
    loop = take_loop(links)
    other = take_loop(links)
    if not loop or not other or links:
        return bridge_slits(vertices, faces, rim) if allow_slits else None

    # Each band must be an annulus between two consecutive rings. Walk from
    # one boundary to the other, including strips with extra collinear splits.
    incident = defaultdict(list)
    for face, triangle in enumerate(faces):
        for v in triangle:
            incident[v].append(face)
    remaining = set(range(len(faces)))
    sections = []
    bands = np.full(len(faces), -1, dtype=int)
    seen = set()
    while loop:
        current = section(vertices[loop].astype(float))
        if current is None or seen.intersection(loop):
            return None
        seen.update(loop)
        sections.append(current)
        if not remaining:
            if set(loop) != set(other):
                return None
            return bands, sections
        strip = {f for v in loop for f in incident[v] if f in remaining}
        if not strip:
            return None
        remaining -= strip
        ids = list(strip)
        bands[ids] = len(sections) - 1
        band = faces[ids]
        outer = ~np.isin(band, loop)
        if not outer.any(axis=1).all() or outer.all(axis=1).any():
            return None
        boundary = outer & np.roll(outer, -1, axis=1)
        if len(strip) != len(loop) + boundary.sum():
            return None
        links = dict(zip(band[boundary], np.roll(band, -1, axis=1)[boundary]))
        if len(links) != boundary.sum():
            return None
        loop = take_loop(links)
        if links:
            return None
    return None


def smooth_joins(sections):
    centers = np.stack([s.center for s in sections])
    normals = np.stack([s.normal for s in sections])
    radii = np.array([s.radius for s in sections])
    axis = np.diff(centers, axis=0)
    lengths = np.linalg.norm(axis, axis=1)
    if np.min(lengths) < 1e-6 or len({s.count for s in sections}) != 1:
        return None
    directions = axis / lengths[:, None]
    alignment = np.minimum(abs(dot(directions, normals[:-1])), abs(dot(directions, normals[1:])))
    # Oblique rings are allowed at a mitred joint only when their plane
    # follows the bisector. Such a joint is never blended across the rim.
    if np.min(alignment) < .85:
        if np.min(alignment) < .67:
            return None
        bisectors = directions[1:] + directions[:-1]
        bisectors /= np.maximum(np.linalg.norm(bisectors, axis=1, keepdims=True), 1e-12)
        if np.any(abs(dot(bisectors, normals[1:-1])) < .94):
            return None
        if min(abs(directions[0] @ normals[0]), abs(directions[-1] @ normals[-1])) < .94:
            return None
    # Adjacent rings can form a deliberate bevel or a sharp elbow even
    # when both cross sections are circular. Preserve such transverse seams.
    slope = np.arctan2(np.diff(radii), lengths)
    return (dot(directions[:-1], directions[1:]) >= .8) & (abs(np.diff(slope)) < np.deg2rad(18))


def find_bands(mesh, i, j, side, candidates, angle):
    parts = connected(len(mesh.faces), i[side], j[side])
    count = np.bincount(parts, minlength=len(parts))
    wanted = np.zeros(len(parts), dtype=bool)
    wanted[parts[i[candidates]]] = True
    ids = np.flatnonzero(wanted[parts] & (count[parts] >= 16))
    ids = ids[parts[ids].argsort(kind="stable")]
    bands = np.full(len(parts), -1, dtype=int)
    joins = np.zeros(len(parts), dtype=bool)
    runs = offset = 0
    if len(ids):
        for group in np.split(ids, np.flatnonzero(np.diff(parts[ids])) + 1):
            result = tube_bands(mesh.vertices, mesh.faces[group])
            if result is None:
                continue
            labels, sections = result
            smooth = smooth_joins(sections)
            if smooth is None:
                continue
            bands[group] = labels + offset
            joins[offset:offset + len(smooth)] = smooth
            offset += len(sections) - 1
            runs += 1
    same = bands[i] == bands[j]
    blend = joins[np.minimum(bands[i], bands[j])] & (angle < 35)
    return side & (bands[i] >= 0) & (same | blend), runs, bands >= 0


def tube_edges(mesh, a, b, valid, candidates, angle):
    """Identify sides separately from end caps, collars and sharp joints."""
    i, j = a // 3, b // 3
    mask, runs, found = find_bands(mesh, i, j, valid, candidates, angle)
    # Separate caps only after checking for elbows with a sharp joint.
    remaining = candidates & ~found[i]
    if remaining.any():
        extra, count, _ = find_bands(mesh, i, j, valid & (angle < 55), remaining, angle)
        mask |= extra
        runs += count
    return mask, runs
