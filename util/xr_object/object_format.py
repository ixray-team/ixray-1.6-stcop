"""Lossless subset of EditObjectIO.cpp and EditMeshIO.cpp for static SDK meshes."""

import struct

import numpy as np


BODY, VERSION, SURFACES, MESHES = 0x7777, 0x0900, 0x0907, 0x0910
MESH_VERSION, NAME, FLAGS, BBOX = 0x1000, 0x1001, 0x1002, 0x1004
VERTS, FACES, VMREFS, SFACE = 0x1005, 0x1006, 0x1008, 0x1009
VMAPS, SG, NORMALS = 0x1012, 0x1013, 0x1014


def require(condition, message):
    if not condition:
        raise ValueError(message)


class Reader:
    def __init__(self, data):
        self.data = memoryview(data)
        self.pos = 0

    def take(self, size):
        end = self.pos + size
        require(0 <= size and end <= len(self.data), f"Truncated data at byte {self.pos}")
        value = self.data[self.pos:end]
        self.pos = end
        return value

    def unpack(self, fmt):
        return struct.unpack(fmt, self.take(struct.calcsize(fmt)))

    def count(self):
        return self.unpack("<I")[0]

    def string(self):
        start = self.pos
        while self.pos < len(self.data) and self.data[self.pos]:
            self.pos += 1
        value = bytes(self.data[start:self.pos]).decode("cp1251")
        self.take(1)
        return value

    def array(self, dtype, count):
        return np.frombuffer(self.take(np.dtype(dtype).itemsize * count), dtype=dtype)

    def finish(self):
        require(self.pos == len(self.data), f"Unexpected bytes after offset {self.pos}")


def chunks(data, *required):
    reader = Reader(data)
    result = {}
    while reader.pos < len(data):
        key, size = reader.unpack("<II")
        require(not key & 0x80000000, f"Compressed chunk {key:#x} is unsupported")
        require(key not in result, f"Duplicate chunk {key:#x}")
        result[key] = reader.take(size)
    for key in required:
        require(key in result, f"Missing chunk {key:#x}")
    return result


def pack(parts):
    # Insertion order and unrecognized payloads must survive even a size-changing edit.
    return b"".join(block for key, data in parts.items()
                    for block in (struct.pack("<II", key, len(data)), data))


def surface_table(data):
    reader = Reader(data)
    result = {}
    for _ in range(reader.count()):
        name, shader, compiler, material, texture, uv = (reader.string() for _ in range(6))
        flags, fvf, channels = reader.unpack("<III")
        require(name and name not in result, f"Invalid or duplicate surface {name!r}")
        require(channels == 1, f"Expected one UV channel for surface {name!r}")
        result[name] = dict(shader=shader, compiler=compiler, material=material,
                            texture=texture, uv=uv, flags=flags, fvf=fvf, channels=channels)
    reader.finish()
    require(result and len({s.casefold() for s in result}) == len(result),
            "Missing or ambiguous surface names")
    return result


def records(data, dtype, width):
    reader = Reader(data)
    result = reader.array(dtype, reader.count() * width).reshape(-1, width)
    reader.finish()
    return result


class GeometryMesh:
    def __init__(self, data, surfaces):
        self.parts = parts = chunks(data, MESH_VERSION, NAME, FLAGS, BBOX, VERTS,
                                   FACES, SFACE, VMREFS, VMAPS)
        require(parts[MESH_VERSION] == b"\x11\x00", "Unsupported mesh version")
        reader = Reader(parts[NAME])
        self.name = reader.string()
        reader.finish()
        require(len(parts[FLAGS]) == 1 and len(parts[BBOX]) == 24, "Invalid flags or bounds")
        self.flags = parts[FLAGS][0]
        self.vertices = records(parts[VERTS], "<f4", 3)
        require(len(self.vertices) >= 3 and np.isfinite(self.vertices).all(), "Invalid vertices")
        corners = records(parts[FACES], "<u4", 6).reshape(-1, 3, 2)
        self.faces, self.refs = corners[:, :, 0], corners[:, :, 1]
        count = len(self.faces)
        require(count and self.faces.max() < len(self.vertices), "Invalid vertex index or empty mesh")
        self.sg = None
        if SG in parts:
            require(len(parts[SG]) == count * 4, "Invalid smoothing group count")
            self.sg = np.frombuffer(parts[SG], "<u4")
        if NORMALS in parts:
            require(len(parts[NORMALS]) == count * 36 and
                    np.isfinite(np.frombuffer(parts[NORMALS], "<f4")).all(), "Invalid normals")
        self.read_surfaces(surfaces)

    def read_surfaces(self, surfaces):
        reader = Reader(self.parts[SFACE])
        self.groups = {}
        self.material = np.full(len(self.faces), -1, dtype=np.int32)
        for index in range(reader.unpack("<H")[0]):
            name = reader.string()
            require(name in surfaces and name not in self.groups, f"Unknown or repeated surface {name}")
            ids = reader.array("<u4", reader.count())
            require(len(ids) and ids.max() < len(self.faces), f"Invalid face list for {name}")
            require(np.all(self.material[ids] == -1) and len(np.unique(ids)) == len(ids),
                    f"Multiple surface assignments for {name}")
            self.material[ids] = index
            self.groups[name] = ids
        reader.finish()


class Mesh(GeometryMesh):
    def __init__(self, data, surfaces):
        super().__init__(data, surfaces)
        self.read_uv()

    def read_uv(self):
        # One UV reference per record, with any number of point/polygon UV maps.
        reader = Reader(self.parts[VMAPS])
        self.maps = []
        for _ in range(reader.count()):
            reader.string()
            dim, poly, kind, count = reader.unpack("<BBBI")
            require((dim, kind) == (2, 0) and poly in (0, 1), "Expected static 2D UV maps")
            offset = reader.pos
            values = reader.array("<f4", count * 2).reshape(-1, 2)
            require(np.isfinite(values).all(), "Non-finite UV")
            require((reader.array("<u4", count) < len(self.vertices)).all(), "Invalid UV vertex")
            if poly:
                require((reader.array("<u4", count) < len(self.faces)).all(), "Invalid UV polygon")
            self.maps.append((offset, values))
        reader.finish()

        reader = Reader(self.parts[VMREFS])
        refs = reader.array([("count", "u1"), ("map", "<u4"), ("id", "<u4")], reader.count())
        reader.finish()
        require(len(refs) and self.refs.max() < len(refs), "Invalid VMRef index")
        require((refs["count"] == 1).all(), "Only single-channel VMRefs are supported")
        sizes = np.array([len(values) for _, values in self.maps], dtype=np.int64)
        require(refs["map"].max() < len(sizes), "Invalid UV map index")
        require((refs["id"] < sizes[refs["map"]]).all(), "Invalid UV coordinate index")
        starts = np.cumsum(sizes) - sizes
        self.uv_ids = (starts[refs["map"]] + refs["id"])[self.refs]
        self.uv = np.concatenate([values for _, values in self.maps])[self.uv_ids]


class DynamicObject(ValueError):
    pass


class GeometryObject:
    """Read-only subset for position and material queries. Never use it for edits."""
    mesh_type = GeometryMesh

    def __init__(self, data):
        self.outer = chunks(data, BODY)
        self.body = chunks(self.outer[BODY], VERSION, 0x0903, MESHES, SURFACES)
        require(self.body[VERSION] == b"\x10\x00", "Unsupported object version")
        require(len(self.body[0x0903]) == 4, "Invalid object flags")
        if self.body[0x0903][0] & 1:
            raise DynamicObject("Dynamic objects are unsupported")
        require(not self.body.keys() & {0x0913, 0x0921, 0x0916, 0x0924, 0x0926},
                "Animated objects are unsupported")
        self.surfaces = surface_table(self.body[SURFACES])
        entries = chunks(self.body[MESHES], 0)
        require(set(entries) == set(range(len(entries))), "Mesh IDs must be contiguous")
        self.meshes = {}
        for index, payload in entries.items():
            try:
                self.meshes[index] = self.mesh_type(payload, self.surfaces)
            except ValueError as error:
                raise ValueError(f"Mesh {index}: {error}") from error


class ObjectFile(GeometryObject):
    mesh_type = Mesh

    def encode(self):
        meshes = pack({index: pack(mesh.parts) for index, mesh in self.meshes.items()})
        return pack({**self.outer, BODY: pack({**self.body, MESHES: meshes})})
