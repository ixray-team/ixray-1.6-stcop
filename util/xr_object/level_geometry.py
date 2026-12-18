"""Read the highest-detail draw ranges of compiled IX-Ray levels (OGF v4)."""

from dataclasses import dataclass

import numpy as np

from object_format import Reader, chunks, require


# (offset, D3DDECLTYPE, usage, usage index), as written by xrLC.
BASE = [(0, 2, 0, 0), (12, 4, 3, 0), (16, 4, 6, 0), (20, 4, 7, 0)]
LAYOUTS = {
    tuple(BASE + [(24, 4, 10, 0), (28, 6, 5, 0)]): "vertex",
    tuple(BASE + [(24, 6, 5, 0), (28, 6, 5, 1)]): "lightmap",
    tuple(BASE + [(24, 7, 5, 0)]): "instance",
}


@dataclass
class Draw:
    visual: int
    shader: str
    layout: str
    points: np.ndarray
    faces: np.ndarray
    hemi: np.ndarray


def geometry_parts(root):
    master = chunks((root / "level.geom").read_bytes())
    if master.get(12, b"\0") == b"\0":
        require(9 in master and 10 in master, "Missing geometry buffers")
        return master

    # GeomIO.cpp splits byte streams, even within declarations or indices.
    header = Reader(master[12])
    kind, count, vb, ib, swi = header.unpack("<BI3B")
    require(kind == 1 and count and vb == ib == 1 and swi in (0, 1), "Invalid master geometry")
    sizes = {key: header.count() for key in range(9, 11 + swi)}
    header.finish()
    buffers = {key: bytearray() for key in sizes}
    for index in range(count):
        part = chunks((root / f"level_{index}.geom").read_bytes(), 12)
        require(part[12] == b"\x02", f"Invalid geometry part {index}")
        for key in sizes:
            buffers[key].extend(part.get(key, b""))
    require(all(len(buffers[k]) == size for k, size in sizes.items()), "Geometry size mismatch")
    return buffers


def vertex_buffer(reader):
    declaration = []
    while True:
        stream, offset, kind, method, usage, index = reader.unpack("<HH4B")
        if stream == 255 and kind == 17:
            break
        require(stream == method == 0 and len(declaration) < 6, "Unsupported vertex declaration")
        declaration.append((offset, kind, usage, index))
    layout = LAYOUTS.get(tuple(declaration))
    require(layout, f"Unsupported vertex layout {declaration}")
    raw = reader.array("u1", 32 * reader.count()).reshape(-1, 32)
    return layout, raw[:, :12].view("<f4"), raw[:, 15]


def first_window(reader):
    reader.take(16)
    count = reader.count()
    require(count, "Missing first slide window")
    window = reader.unpack("<IHH")
    reader.take((count - 1) * 8)
    return window


def table(data, read_item):
    reader = Reader(data)
    items = [read_item(reader) for _ in range(reader.count())]
    reader.finish()
    return items


def draws(root, skipped):
    level = chunks((root / "level").read_bytes(), 2, 3)
    shaders = table(level[2], Reader.string)
    parts = geometry_parts(root)
    vertices = table(parts[9], vertex_buffer)
    indices = table(parts[10], lambda r: r.array("<u2", r.count()))
    windows = table(parts[11], first_window) if parts.get(11) else []
    for visual, payload in chunks(level[3]).items():
        data = chunks(payload, 1)
        version, kind, shader = Reader(data[1]).unpack("<BBH")
        require(version == 4 and shader < len(shaders), f"Invalid visual {visual}")
        if kind in (1, 6):
            skipped["hierarchy" if kind == 1 else "billboard"] += 1
            continue
        require(kind in (0, 2, 7, 11) and 21 in data, f"Unsupported visual {visual} type {kind}")
        vb, start, n, ib, offset, size = Reader(data[21]).unpack("<6I")
        require(vb < len(vertices) and ib < len(indices), f"Missing buffers for visual {visual}")
        layout, positions, hemi = vertices[vb]
        require(start + n <= len(positions) and offset + size <= len(indices[ib]),
                f"Invalid draw range in visual {visual}")
        points = positions[start:start + n]
        values = hemi[start:start + n]
        require((kind in (7, 11)) == (layout == "instance"), "Instance layout mismatch")
        if layout == "instance":
            require(12 in data, "Missing instance transform")
            tree = Reader(data[12]).array("<f4", 26)
            matrix = tree[:16].reshape(4, 4)
            points = points @ matrix[:3, :3] + matrix[3, :3]
            # TREEDEF2 scale and bias, before renderer-specific brightness multipliers.
            values = values * tree[19] + 255 * tree[24]
            require(np.isfinite(values).all(), "Invalid instance lighting")
        require(np.isfinite(points).all(), f"Invalid positions in visual {visual}")
        if kind in (2, 11):
            if kind == 2:
                require(6 in data, "Missing slide windows")
                window = first_window(Reader(data[6]))
            else:
                require(20 in data, "Missing slide window reference")
                slot = Reader(data[20]).count()
                require(slot < len(windows), "Invalid slide window reference")
                window = windows[slot]
            skip, triangles, used = window
            require(skip + triangles * 3 <= size and used <= n, "Invalid slide window")
            offset, size, n = offset + skip, triangles * 3, used
        require(size and size % 3 == 0, f"Invalid triangle count in visual {visual}")
        faces = indices[ib][offset:offset + size].reshape(-1, 3)
        require(faces.max() < n, f"Invalid index in visual {visual}")
        yield Draw(visual, shaders[shader], layout, points, faces, values)
