"""Recognize extruded profiles in triangle meshes without assuming an up axis."""

import numpy as np


KEEP, PLANE, SHARP, CYLINDER, OVAL, ARC, TUBE, REVOLVED = range(8)
NAMES = ("keep", "plane", "sharp", "cylinder", "oval", "arc", "tube", "revolved")


def connected(size, left, right):
    """Parallel union by decreasing label, including isolated nodes."""
    labels = np.arange(size)
    while len(left):
        a, b = labels[left], labels[right]
        np.minimum.at(labels, np.maximum(a, b), np.minimum(a, b))
        labels = labels[labels]
        while np.any(labels != labels[labels]):
            labels = labels[labels]
        remaining = labels[a] != labels[b]
        left, right = a[remaining], b[remaining]
    return labels


def dot(a, b):
    return np.einsum("...i,...i->...", a, b)


def regular_samples(unit, closed):
    # A chamfered box can be perfectly cyclic. Reject alternating long and short
    # panels in the fitted circle's (or ellipse's) angular parameter.
    t = np.sort(np.arctan2(unit[:, 1], unit[:, 0]))
    gaps = np.diff(np.r_[t, t[0] + 2 * np.pi])
    if not closed:
        gaps = np.delete(gaps, gaps.argmax())
    return gaps.max() <= 3 * gaps.min()


def fit_profile(xy, closed):
    """Fit a circle first, then a positive-definite conic in centered coordinates."""
    xy = xy - xy.mean(axis=0)
    scale = np.ptp(xy, axis=0).max()
    if scale < 1e-7 or np.ptp(xy, axis=0).min() < 1e-5 * scale:
        return KEEP
    xy /= scale
    x, y = xy.T
    ones = np.ones(len(x))
    cx, cy, c = np.linalg.lstsq(np.column_stack((2*x, 2*y, ones)), x*x + y*y, rcond=None)[0]
    radius = np.sqrt(max(0, c + cx*cx + cy*cy))
    residual = np.abs(np.hypot(x - cx, y - cy) - radius)
    if radius > 0 and residual.max() < min(0.012, 0.018 * radius):
        if not regular_samples(xy - [cx, cy], closed):
            return KEEP
        return CYLINDER if closed else ARC
    if len(x) < 6:
        return KEEP
    # x' Q x + 2 b' x = 1. Reject hyperbolas, very thin fits and large radial errors.
    aa, ab, bb, u, v = np.linalg.lstsq(
        np.column_stack((x*x, 2*x*y, y*y, 2*x, 2*y)), ones, rcond=None)[0]
    shape = np.array([[aa, ab], [ab, bb]])
    eigen, axes = np.linalg.eigh(shape)
    if eigen[0] <= 0 or eigen[1] > 100 * eigen[0]:
        return KEEP
    center = np.linalg.solve(shape, [-u, -v])
    shifted = xy - center
    norm = np.sqrt(dot(shifted @ shape, shifted) / (1 + center @ shape @ center))
    if np.abs(norm - 1).max() > 0.022 or not regular_samples((shifted @ axes) * np.sqrt(eigen), closed):
        return KEEP
    return OVAL if eigen[1] > 1.10 * eigen[0] else (CYLINDER if closed else ARC)


def profile_runs(points, normals, panels, a, b, degrees):
    """Yield candidate edge indices along a single consistently turning extrusion."""
    if len(a) < 3:
        return
    i, j = a // 3, b // 3
    # Subdivision along the axis may create several segments at the same crease.
    first = np.minimum(panels[i], panels[j])
    second = np.maximum(panels[i], panels[j])
    keys = first * len(points) + second
    _, unique, inverse = np.unique(keys, return_index=True, return_inverse=True)
    inverse = inverse.ravel()
    start = points[i, a % 3]
    end = points[i, (a + 1) % 3]
    direction = end - start
    direction /= np.linalg.norm(direction, axis=1)[:, None]
    signs = np.sign(dot(direction, np.cross(normals[i], normals[j])))
    panel_ids = np.concatenate((first[unique], second[unique]))
    order = panel_ids.argsort(kind="stable")
    sorted_ids = panel_ids[order]
    offsets = np.flatnonzero(np.r_[True, sorted_ids[1:] != sorted_ids[:-1], True])
    paired = offsets[:-1][np.diff(offsets) == 2]
    left = order[paired] % len(unique)
    right = order[paired + 1] % len(unique)
    # A single bevel, an alternating zigzag and a branching panel are not a curved run.
    p, q = unique[left], unique[right]
    parallel = np.abs(dot(direction[p], direction[q])) >= np.cos(np.deg2rad(2))
    links = parallel & (signs[p] == signs[q])
    labels = connected(len(unique), left[links], right[links])
    sizes = np.bincount(labels, minlength=len(labels))
    joins = np.bincount(labels[left[links]], minlength=len(labels))
    by_run = labels[inverse]
    ids = np.flatnonzero(sizes[by_run] >= 3)
    ids = ids[by_run[ids].argsort(kind="stable")]
    if not len(ids):
        return
    midpoint = 0.5 * (start + end)
    for run in np.split(ids, np.flatnonzero(np.diff(by_run[ids])) + 1):
        label = by_run[run[0]]
        closed = joins[label] == sizes[label]
        representatives = unique[np.unique(inverse[run])]
        bends = degrees[representatives]
        turn = bends.sum()
        if closed:
            if len(bends) < 6 or abs(turn - 360) > 5:
                continue
        elif turn < 12 or turn > 358 or bends.max() > 55:
            continue
        axis = direction[run[0]]
        if np.min(np.abs(direction[run] @ axis)) < np.cos(np.deg2rad(3)):
            continue
        if np.any(signs[run] != signs[run[0]]):
            continue
        tangent = np.cross(axis, normals[i[run[0]]])
        basis = np.stack((tangent, np.cross(axis, tangent)), axis=1)
        # A fragmented boundary must project to a single point on the profile.
        xy = midpoint[representatives] @ basis
        spread = (midpoint[run] - midpoint[unique[inverse[run]]]) @ basis
        if np.abs(spread).max() > 0.01 * np.ptp(xy, axis=0).max() + 1e-5:
            continue
        if not closed:
            # Include both terminal panels. Three interior creases alone always fit a circle.
            ends = np.concatenate((i[representatives], j[representatives]))
            _, first_id, counts = np.unique(panels[ends], return_index=True, return_counts=True)
            terminal = first_id[counts == 1]
            if len(terminal) != 2:
                continue
            which = representatives[terminal % len(representatives)]
            corners = np.where(terminal < len(representatives), a[which], b[which])
            extra = points[corners // 3, (corners + 2) % 3] @ basis
            xy = np.concatenate((xy, extra))
        kind = fit_profile(xy, closed)
        if kind != KEEP:
            yield run, kind
