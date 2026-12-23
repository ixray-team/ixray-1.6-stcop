"""Recognize circular sides independently of triangle layout and ring resolution."""

import numpy as np

from profiles import connected, dot
from topology import Edges, next_corner
from tubes import take_loop


def circle(points):
    # Fit in the ring plane. Ignore collinear splits for angular sampling only.
    origin = points.mean(axis=0)
    local = points - origin
    _, scale, basis = np.linalg.svd(local, full_matrices=False)
    if scale[1] < .45 * scale[0]:
        return None
    xy = local @ basis[:2].T
    edges = np.roll(xy, -1, axis=0) - xy
    edges /= np.maximum(np.linalg.norm(edges, axis=1, keepdims=True), 1e-12)
    xy = xy[dot(edges, np.roll(edges, 1, axis=0)) < np.cos(np.deg2rad(2))]
    if len(xy) < 8:
        return None
    system = np.column_stack((2 * xy, np.ones(len(xy))))
    fit = np.linalg.lstsq(system, dot(xy, xy), rcond=None)[0]
    xy = xy - fit[:2]
    radii = np.linalg.norm(xy, axis=1)
    radius = radii.mean()
    if radius < 1e-5 or np.max(abs(radii - radius)) > .015 * radius:
        return None
    if np.max(abs(local @ basis[2])) > .005 * radius:
        return None
    angles = np.arctan2(xy[:, 1], xy[:, 0])
    steps = np.diff(np.unwrap(np.r_[angles, angles[0]]))
    # Reject folded rings, stars, chamfered boxes and long missing arcs.
    if (abs(abs(steps.sum()) - 2 * np.pi) > .001 or
            np.max(abs(steps * len(steps) / steps.sum() - 1)) > .42):
        return None
    return origin + fit[:2] @ basis[:2], basis[2], radius, len(xy)


def round_side(vertices, faces, normals):
    edges = Edges(faces)
    rim = edges.boundary
    if len(rim) < 8 or len(edges.multi) or not edges.ok.all():
        return False
    links = dict(zip(faces.ravel()[rim], faces.ravel()[next_corner(rim)]))
    if len(links) != len(rim):
        return False
    first = take_loop(links)
    second = take_loop(links) if links else []
    if not first or links or len(first) + len(second) != len(rim):
        return False
    # An annulus or a disk with one apex. No handles or internal holes.
    if 2 * len(vertices) - len(rim) - len(faces) != (0 if second else 2):
        return False
    base = circle(vertices[first])
    if base is None:
        return False
    center, axis, radius, count = base
    if second:
        top = circle(vertices[second])
        if top is None or abs(axis @ top[1]) < .9999:
            return False
        end, _, other, samples = top
        count = min(count, samples)
    else:
        inner = np.setdiff1d(np.arange(len(vertices)), first)
        if len(inner) != 1 or not np.any(faces == inner[0], axis=1).all():
            return False
        end, other = vertices[inner[0]], 0.
    height = (end - center) @ axis
    if height < 0:
        axis, height = -axis, -height
    if height < max(1e-5, .04 * max(radius, other)) or abs(other - radius) > 4 * height:
        return False
    if np.linalg.norm(end - center - height * axis) > .015 * radius:
        return False

    # Interior vertices may lie on polygon chords rather than the ideal circle.
    local = vertices - center
    z = local @ axis
    if z.min() < -.005 * radius or z.max() > height + .005 * radius:
        return False
    slope = (other - radius) / height
    expected = radius + slope * z
    radial = local - z[:, None] * axis
    distance = np.linalg.norm(radial, axis=1)
    tolerance = .02 * max(radius, other)
    if (np.any(distance > expected + tolerance) or
            np.any(distance < expected * np.cos(np.pi / count) - tolerance)):
        return False
    # Require the entire strip to face consistently inwards or outwards.
    outward = radial[faces].mean(axis=1)
    outward /= np.maximum(np.linalg.norm(outward, axis=1, keepdims=True), 1e-12)
    expected_normal = (outward - slope * axis) / np.hypot(1., slope)
    alignment = dot(normals, expected_normal)
    return alignment.min() > .94 or alignment.max() < -.94


def revolved_edges(points, normals, faces, a, b, valid, pending, angle):
    i, j = a // 3, b // 3
    result = np.zeros(len(a), dtype=bool)
    runs = 0
    # Retry below common bevel angles so collars cannot hide a complete band.
    seen = set()
    for cutoff in (52, 36, 24, 16):
        side = valid & (angle < cutoff)
        candidates = pending & side & ~result
        if not candidates.any():
            break
        parts = connected(len(faces), i[side], j[side])
        sizes = np.bincount(parts, minlength=len(parts))
        wanted = np.zeros(len(parts), dtype=bool)
        wanted[parts[i[candidates]]] = True
        ids = np.flatnonzero(wanted[parts] & (sizes[parts] >= 8))
        if not len(ids):
            continue
        ids = ids[parts[ids].argsort(kind="stable")]
        accepted = np.zeros(len(parts), dtype=bool)
        for group in np.split(ids, np.flatnonzero(np.diff(parts[ids])) + 1):
            # Components can only split as the cutoff decreases.
            key = (group[0], len(group))
            if key in seen:
                continue
            seen.add(key)
            _, first, inverse = np.unique(faces[group], return_index=True, return_inverse=True)
            vertices = points[group].reshape(-1, 3)[first]
            if round_side(vertices, inverse.reshape(-1, 3), normals[group]):
                accepted[parts[group[0]]] = True
                runs += 1
        result |= side & accepted[parts[i]]
    return result & pending, runs
