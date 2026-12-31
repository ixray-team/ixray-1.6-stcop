"""Spatial diagnostics for saved static instances. All distances are in metres."""

import math
import struct
from bisect import bisect_left, bisect_right
from collections import defaultdict
from itertools import product

MAX_COMPARISONS = 10_000_000
FACE_TOLERANCE = 0.002
CELL_SIZE = 12


class PairLimit(Exception):
    pass


class ComparisonBudget:
    def __init__(self):
        self.remaining = MAX_COMPARISONS

    def spend(self, count):
        self.remaining -= count
        if self.remaining < 0:
            raise PairLimit


def dot(a, b):
    return a[0] * b[0] + a[1] * b[1] + a[2] * b[2]


class Box:
    def __init__(self, obj, bounds):
        self.obj = obj
        # The editor applies scale, setHPB(-y, -x, -z) and then translation.
        x, y, z = obj.rotation
        cos_x, sin_x = math.cos(x), math.sin(x)
        cos_y, sin_y = math.cos(y), math.sin(y)
        cos_z, sin_z = math.cos(z), math.sin(z)
        self.axes = (
            (cos_y * cos_z - sin_x * sin_y * sin_z, -cos_x * sin_z, sin_x * cos_y * sin_z + sin_y * cos_z),
            (sin_x * sin_y * cos_z + cos_y * sin_z, cos_x * cos_z, sin_y * sin_z - sin_x * cos_y * cos_z),
            (-cos_x * sin_y, sin_x, cos_x * cos_y),
        )
        self.matrix = tuple(tuple(obj.scale[i] * self.axes[i][j] for i in range(3)) for j in range(3))
        self.center = self.world([(bounds[i] + bounds[i + 3]) / 2 for i in range(3)])
        self.half = tuple(abs(obj.scale[i]) * (bounds[i + 3] - bounds[i]) / 2 for i in range(3))
        radii = [self.radius(axis) for axis in zip(*self.axes)]
        self.low = tuple(p - r for p, r in zip(self.center, radii))
        self.high = tuple(p + r for p, r in zip(self.center, radii))

    def world(self, point):
        return tuple(dot(row, point) + p for row, p in zip(self.matrix, self.obj.position))

    def radius(self, projections):
        return dot(self.half, tuple(map(abs, projections)))

    def cells(self):
        # Faces within tolerance can lie on opposite sides of a cell boundary.
        min_x, min_z = (math.floor((self.low[i] - FACE_TOLERANCE) / CELL_SIZE) for i in (0, 2))
        max_x, max_z = (math.floor((self.high[i] + FACE_TOLERANCE) / CELL_SIZE) for i in (0, 2))
        if (max_x - min_x + 1) * (max_z - min_z + 1) > 256:
            return None
        return product(range(min_x, max_x + 1), range(min_z, max_z + 1))


def risk(left, right):
    for i in range(3):
        if left.high[i] + FACE_TOLERANCE < right.low[i] or right.high[i] + FACE_TOLERANCE < left.low[i]:
            return None
    delta = tuple(a - b for a, b in zip(left.center, right.center))
    coplanar = False
    # Cover at least 75% of both intervals on each face normal. Exclude containment
    # at very different scales, e.g. a prop within a building or a terrain tile.
    for box, other in ((left, right), (right, left)):
        for axis, r in zip(box.axes, box.half):
            projections = [dot(axis, v) for v in other.axes]
            s = other.radius(projections)
            distance = abs(dot(delta, axis))
            # Only a matching thin face may bypass the 75% coverage requirement.
            if (max(r, s) <= 0.15 and max(map(abs, projections)) > 0.999999
                    and abs(distance - abs(r - s)) <= FACE_TOLERANCE):
                coplanar = True
            elif min(2 * min(r, s), r + s - distance) < 1.5 * max(r, s):
                return None
    return "coplanar_candidate" if coplanar else "overlap_candidate"


def check_pairs(boxes, query, report, budget):
    grid = defaultdict(list)
    large = []
    for i, box in enumerate(boxes):
        cells = box.cells()
        if cells is None:
            candidates = range(i)
            large.append(i)
        else:
            candidates = set(large)
            for cell in cells:
                candidates.update(grid[cell])
                grid[cell].append(i)
        selected = box.obj.matches(query)
        budget.spend(len(candidates))
        for j in sorted(candidates):
            other = boxes[j]
            if not selected and not other.obj.matches(query):
                continue
            kind = risk(box, other)
            if kind:
                first, second = (box, other) if selected else (other, box)
                report(kind, name=first.obj.name, other=second.obj.name, position=first.obj.position)


def record_hit(nearest, box, gap, name):
    if box not in nearest or abs(gap) < abs(nearest[box][0]):
        nearest[box] = gap, name


def probe_mesh(base, mesh, points, nearest, budget):
    vertex_data, face_data = mesh[0x1005], mesh[0x1006]
    vertex_count, = struct.unpack_from("<I", vertex_data)
    face_count, = struct.unpack_from("<I", face_data)
    if len(vertex_data) != 4 + vertex_count * 12 or len(face_data) != 4 + face_count * 24:
        raise ValueError
    vertices = [base.world(v) for v in struct.iter_unpack("<fff", vertex_data[4:])]
    if not all(all(map(math.isfinite, v)) for v in vertices):
        raise ValueError
    xs = [p[0] for p in points]
    for i, _, j, _, k, _ in struct.iter_unpack("<6I", face_data[4:]):
        x, y, z = vertices[i]
        bx, by, bz = vertices[j]
        cx, cy, cz = vertices[k]
        dx, dz, ex, ez = bx - x, bz - z, cx - x, cz - z
        determinant = dx*ez - dz*ex
        if determinant >= -1e-8:
            continue
        start = bisect_left(xs, min(x, bx, cx))
        end = bisect_right(xs, max(x, bx, cx))
        budget.spend(end - start)
        for px, pz, box in points[start:end]:
            u = ((px - x)*ez - (pz - z)*ex) / determinant
            v = ((pz - z)*dx - (px - x)*dz) / determinant
            if u >= -1e-6 and v >= -1e-6 and u + v <= 1.000001:
                gap = box.low[1] - (y + u*(by - y) + v*(cy - y))
                record_hit(nearest, box, gap, base.obj.name)


def check_support(boxes, query, support, meshes, report, budget):
    targets = [b for b in boxes if b.obj.matches(query) and not b.obj.matches(support)]
    bases = [b for b in boxes if b.obj.matches(support)]
    nearest = {}
    if not bases:
        report("support_not_found", support=support)
    budget.spend(len(bases) * len(targets))
    for base in bases:
        points = [(b.center[0], b.center[2], b) for b in targets
                  if base.low[0] <= b.center[0] <= base.high[0] and base.low[2] <= b.center[2] <= base.high[2]]
        if not points:
            continue
        points.sort(key=lambda p: p[0])
        hits = {}
        try:
            for mesh in meshes(base.obj.ref):
                probe_mesh(base, mesh, points, hits, budget)
        except (OSError, ValueError, IndexError, KeyError, struct.error):
            report("invalid_support", name=base.obj.name)
            continue
        for box, (gap, name) in hits.items():
            record_hit(nearest, box, gap, name)
    for box, (gap, name) in nearest.items():
        # Compare and report the same value at the 10 cm boundary.
        gap = round(gap, 6)
        if abs(gap) > 0.1:
            report("floating_candidate" if gap > 0 else "buried_candidate", name=box.obj.name,
                   support=name, gap=gap, position=box.obj.position)
    return {"supports": len(bases), "probed": len(targets), "hits": len(nearest)}


def check(objects, query, support, models, meshes, report):
    budget = ComparisonBudget()
    groups = defaultdict(list)
    for obj in objects:
        key = obj.ref.casefold(), obj.position, obj.rotation, obj.scale
        groups[key].append(obj)

    unique = []
    boxes = []
    for group in groups.values():
        # Choose one matching representative before reporting any copies.
        selected = min((obj for obj in group if obj.matches(query)), key=lambda obj: obj.name, default=None)
        representative = selected or group[0]
        for obj in group:
            if selected and obj is not selected:
                report("duplicate", name=obj.name, other=selected.name, model=obj.ref, position=obj.position)
            if obj.ref not in models or (obj is not representative and not support):
                continue
            box = Box(obj, models[obj.ref].bounds)
            if obj is representative:
                unique.append(box)
            if support:
                boxes.append(box)
    check_pairs(unique, query, report, budget)
    return check_support(boxes, query, support, meshes, report, budget) if support else {}
