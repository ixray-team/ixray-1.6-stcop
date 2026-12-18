"""Find dark vertex-lit triangles whose interiors see more sky than their corners."""

import csv
from collections import Counter, defaultdict
from dataclasses import dataclass

import numpy as np

from level_geometry import draws
from object_format import DynamicObject, GeometryObject, require


class Occlusion:
    def __init__(self, scene_draws):
        try:
            from embreex.rtcore_scene import EmbreeScene
            from embreex.mesh_construction import TriangleMesh
        except ImportError as error:
            raise ValueError("vertex-light needs embreex 4.x") from error
        count = sum(len(draw.points) for draw in scene_draws)
        require(0 < count < 2**31, "Empty or oversized ray tracing geometry")
        points = np.concatenate([d.points for d in scene_draws])
        faces = np.empty((sum(len(d.faces) for d in scene_draws), 3), dtype=np.int32)
        vertex = face = 0
        for draw in scene_draws:
            end = face + len(draw.faces)
            np.add(draw.faces, vertex, out=faces[face:end], dtype=np.int32)
            face = end
            vertex += len(draw.points)
        self.scene = EmbreeScene()
        self.mesh = TriangleMesh(self.scene, points, faces)

    def distance(self, origins, directions):
        return self.scene.run(np.ascontiguousarray(origins.reshape(-1, 3), dtype="f"),
                              np.ascontiguousarray(directions.reshape(-1, 3), dtype="f"),
                              query="DISTANCE").reshape(origins.shape[:-1])


def sky_directions(count):
    # Deterministic equal-area sampling of the world-space upper hemisphere.
    y = (np.arange(count) + .5) / count
    phi = np.arange(count) * np.pi * (3 - np.sqrt(5))
    r = np.sqrt(1 - y * y)
    return np.column_stack((r * np.cos(phi), y, r * np.sin(phi))).astype("f")


@dataclass
class Finding:
    visual: int
    face: int
    layout: str
    shader: str
    points: np.ndarray
    hemi: np.ndarray
    normal: np.ndarray
    area: float
    inside: float
    corners: float
    blocked: int
    priority: bool


def probe(scene, sky, points, normals):
    # Same face normal for both sets of probes, including on smooth cylinders.
    offset = normals[:, None, :] * .002
    corners = points + offset
    inside = .4 * corners + .6 * corners.mean(axis=1, keepdims=True)
    origins = np.concatenate((corners, inside), axis=1)
    normal_hit = scene.distance(origins, np.broadcast_to(normals[:, None, :], origins.shape))
    blocked = (normal_hit[:, :3] < .2).sum(axis=1)
    # Weight by cosine, normalized to 1 for a fully exposed horizontal surface.
    weights = np.maximum(normals @ sky.T, 0)
    row, ray = np.nonzero(weights)
    if not len(row):
        return np.zeros(len(points)), np.zeros(len(points)), blocked, np.zeros(len(points), bool)
    starts = origins[row]
    distances = scene.distance(starts, np.broadcast_to(sky[ray, None], starts.shape))
    exposure = np.zeros(origins.shape[:2], dtype="f")
    np.add.at(exposure, row, (distances > 1e10) * weights[row, ray, None])
    exposure *= 2 / len(sky)
    outer = exposure[:, :3].mean(axis=1)
    inner = exposure[:, 3:].mean(axis=1)
    clear = (normal_hit[:, 3:] > .2).sum(axis=1) >= 2
    priority = (inner - outer >= .15) & (blocked >= 2) & clear & ((exposure[:, 3:] >= .18).sum(axis=1) >= 2)
    return inner, outer, blocked, priority


def scan(scene_draws, max_hemi, min_area, rays, stats):
    scene = Occlusion(scene_draws)
    sky = sky_directions(rays)
    selected = []
    for draw in scene_draws:
        counts = stats.setdefault(draw.layout, Counter())
        counts["visuals"] += 1
        counts["triangles"] += len(draw.faces)
        if draw.layout == "lightmap":
            continue
        counts["flagged"] += 0
        counts["priority"] += 0
        ids = np.flatnonzero(draw.hemi[draw.faces].max(axis=1) <= max_hemi)
        counts["dark"] += len(ids)
        if not len(ids):
            continue
        points = draw.points[draw.faces[ids]]
        cross = np.cross(points[:, 1] - points[:, 0], points[:, 2] - points[:, 0])
        area = .5 * np.linalg.norm(cross, axis=1)
        viable = np.flatnonzero((area > 0) & (area >= min_area))
        counts["probed"] += len(viable)
        for start in range(0, len(viable), 4096):
            batch = viable[start:start + 4096]
            normals = cross[batch] / (2 * area[batch, None])
            inner, outer, blocked, high = probe(scene, sky, points[batch], normals)
            for j in np.flatnonzero(inner >= .18):
                k = batch[j]
                face = ids[k]
                selected.append(Finding(draw.visual, int(face), draw.layout, draw.shader,
                                        points[k].copy(), draw.hemi[draw.faces[face]], normals[j],
                                        float(area[k]), float(inner[j]), float(outer[j]),
                                        int(blocked[j]), bool(high[j])))
                counts["flagged"] += 1
                counts["priority"] += int(high[j])
    return selected


def source_matches(hits, root, files, stats, placements=None):
    try:
        from scipy.spatial import cKDTree
    except ImportError as error:
        raise ValueError("--objects needs scipy") from error

    matches = defaultdict(list)
    candidates = [i for i, hit in enumerate(hits) if placements or hit.layout == "vertex"]
    centers = cKDTree([hits[i].points.mean(axis=0, dtype=float) for i in candidates]) if candidates else None
    errors = {}
    dynamic = []
    for path in files:
        relative = path.relative_to(root).as_posix()
        try:
            obj = GeometryObject(path.read_bytes())
        except DynamicObject:
            dynamic.append(relative)
            continue
        except (OSError, ValueError) as error:
            errors[relative] = str(error)
            continue
        if centers is None:
            continue
        instances = placements[path] if placements else [("", np.eye(3, dtype="f"), np.zeros(3, dtype="f"))]
        for mesh_id, mesh in obj.meshes.items():
            names = list(mesh.groups)
            for name, matrix, pos in instances:
                points = mesh.vertices @ matrix + pos
                if not centers.query_ball_point((points.min(0) + points.max(0)) * .5,
                                                np.ptp(points, axis=0).max() * .5 + .006, p=np.inf):
                    continue
                xyz = points[mesh.faces]
                tree = cKDTree(xyz.mean(axis=1, dtype=float))
                # Compiler welding may move points. Never assign a face by centroid alone.
                pairs = tree.sparse_distance_matrix(centers, .0051, p=np.inf, output_type="ndarray")
                for face, slot, _ in pairs:
                    material = mesh.material[face]
                    if material < 0:
                        continue
                    surface = names[material]
                    data = obj.surfaces[surface]
                    index = candidates[slot]
                    hit = hits[index]
                    if hit.shader.split(",")[0].casefold() != f"{data['shader']}/{data['texture']}".casefold():
                        continue
                    # Only CSurface::sf2Sided permits a compiler-generated back face.
                    sides = (hit.points, hit.points[::-1]) if data["flags"] & 1 else (hit.points,)
                    if any(np.max(np.abs(xyz[face] - np.roll(side, shift, axis=0))) <= .0051
                           for side in sides for shift in range(3)):
                        matches[index].append((relative, mesh_id, mesh.name, surface, int(face), name))
    stats["objects"] = dict(root=str(root), files=len(files), dynamic=dynamic, errors=errors, candidates=len(candidates),
                            unique=sum(len(v) == 1 for v in matches.values()),
                            ambiguous=sum(len(v) > 1 for v in matches.values()))
    if placements:
        stats["objects"]["placements"] = sum(map(len, placements.values()))
    return matches


def groups(hits):
    # Match reversed edges across UV and visual splits, but not across instances or sharp folds.
    edges = defaultdict(list)
    parents = list(range(len(hits)))

    def root(i):
        while parents[i] != i:
            parents[i] = parents[parents[i]]
            i = parents[i]
        return i

    for i, hit in enumerate(hits):
        key = (hit.shader, hit.visual if hit.layout == "instance" else None)
        a, b, c = map(tuple, hit.points)
        for start, end in ((a, b), (b, c), (c, a)):
            for neighbor in edges.get((key, end, start), ()):
                if hit.normal @ hits[neighbor].normal > .5:
                    parents[root(i)] = root(neighbor)
            edges[key, start, end].append(i)

    result = defaultdict(list)
    for i in range(len(hits)):
        result[root(i)].append(i)

    def score(ids):
        return sum(hits[i].area * hits[i].inside for i in ids if hits[i].priority), sum(hits[i].area for i in ids)

    return sorted(result.values(), key=score, reverse=True)


def write_reports(folder, hits, matches, stats):
    clusters = groups(hits)
    stats["groups"] = len(clusters)
    stats["priority_groups"] = sum(any(hits[i].priority for i in ids) for ids in clusters)
    stats["large_groups"] = 0
    with (folder / "groups.csv").open("w", encoding="utf-8-sig", newline="") as summary, \
            (folder / "faces.csv").open("w", encoding="utf-8-sig", newline="") as detail:
        group_csv = csv.writer(summary, delimiter=";")
        face_csv = csv.writer(detail, delimiter=";")
        group_csv.writerow(["group", "large", "layout", "shader", "faces", "priority_faces", "area_m2",
                            "priority_m2", "inner_sky", "corner_sky", "x", "y", "z", "visuals", "sources"])
        face_csv.writerow(["group", "visual", "face", "priority", "layout", "shader", "area_m2",
                           "hemi0", "hemi1", "hemi2", "inner_sky", "corner_sky", "blocked", "x", "y", "z",
                           "matches", "object", "mesh", "name", "surface", "source_face", "instance"])
        for group, ids in enumerate(clusters, 1):
            rows = [hits[i] for i in ids]
            sources = set()
            for i in ids:
                hit = hits[i]
                found = matches.get(i, [])
                source = found[0] if len(found) == 1 else ("",) * 6
                if len(found) == 1:
                    sources.add(f"{source[0]} / {source[1]} / {source[3]}")
                face_csv.writerow([group, hit.visual, hit.face, int(hit.priority), hit.layout, hit.shader,
                                   round(hit.area, 8), *hit.hemi, round(hit.inside, 4), round(hit.corners, 4),
                                   hit.blocked, *hit.points.mean(axis=0).round(4), len(found), *source])

            weights = [row.area for row in rows]
            center = np.average([row.points.mean(axis=0) for row in rows], axis=0, weights=weights)
            exposure = np.average([(row.inside, row.corners) for row in rows], axis=0, weights=weights)
            strong = [row for row in rows if row.priority]
            strong_area = sum(row.area for row in strong)
            large = len(strong) >= 3 and strong_area >= 1
            stats["large_groups"] += int(large)
            group_csv.writerow([group, int(large), rows[0].layout, rows[0].shader, len(ids), len(strong),
                                round(sum(weights), 8), round(strong_area, 8),
                                *exposure.round(4), *center.round(4),
                                ",".join(map(str, sorted({r.visual for r in rows}))), " | ".join(sorted(sources))])


def report(root, folder, objects, max_hemi, min_area, rays, placements=None):
    require(root.is_dir(), "Expected a compiled level directory")
    require(0 <= max_hemi <= 255 and 0 <= min_area < np.inf and 8 <= rays <= 256,
            "Expected max-hemi 0..255, finite nonnegative min-area and rays 8..256")
    stats = dict(level=str(root.resolve()), max_hemi=max_hemi, min_area=min_area, rays=rays,
                 skipped=Counter(), layouts={})
    hits = scan(list(draws(root, stats["skipped"])), max_hemi, min_area, rays, stats["layouts"])
    matches = source_matches(hits, *objects, stats, placements) if objects else {}
    write_reports(folder, hits, matches, stats)
    return stats
