import struct
import tempfile
import unittest
from pathlib import Path

from audit import components, describe_faces, duplicates, edge_bits, inspect_mesh
from edits import apply_plan, digest
from object_format import ObjectFile, NORMALS, SG, SFACE, SURFACES, VMAPS, pack
from tool import new_folder


def fixture(groups=(0, 0), faces=(0,), shared=False):
    def surface(name):
        return name + b"\0sh\0lc\0mtl\0tex\0uv\0" + struct.pack("<III", 0, 0, 1)

    vertices = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0)]
    corners = [0, 1, 2, 2, 3, 0]
    uv_map = struct.pack("<I", 1) + b"uv\0" + struct.pack("<BBBI", 2, 0, 0, 4)
    uv_map += b"".join(struct.pack("<ff", x, y) for x, y, _ in vertices)
    uv_map += struct.pack("<4I", 0, 1, 2, 3)
    mesh = pack({
        0x1000: b"\x11\0", 0x1001: b"quad\0", 0x1002: b"\x05", 0x1004: bytes(24),
        0x1005: struct.pack("<I", 4) + b"".join(struct.pack("<3f", *p) for p in vertices),
        0x1006: struct.pack("<I", 2) + b"".join(struct.pack("<II", v, i) for i, v in enumerate(corners)),
        0x1008: struct.pack("<I", 6) + b"".join(
            struct.pack("<BII", 1, 0, v if shared or i != 4 else 1) for i, v in enumerate(corners)),
        SFACE: b"\x01\0stone\0" + struct.pack("<I", len(faces))
               + b"".join(struct.pack("<I", f) for f in faces),
        VMAPS: uv_map, SG: struct.pack("<II", *groups),
        NORMALS: struct.pack("<3f", 0, 0, -1) * 6, 0x2222: b"opaque mesh",
    })
    body = pack({0x0900: b"\x10\0", 0x0903: bytes(4), 0x0910: pack({0: mesh}),
                 0x0907: struct.pack("<I", 2) + surface(b"stone") + surface(b"tile"),
                 0x1234: b"opaque body"})
    return pack({0x7777: body, 0x9999: b"opaque outer"})


def plan(data, *operations):
    return dict(sha256=digest(data), meshes=[dict(id=0, name="quad", operations=list(operations))])


class ObjectTests(unittest.TestCase):
    def test_change_only_requested_surface_shaders(self):
        data = fixture()
        edit = dict(name="stone", shader="vertex", compiler="vertex_ghost")
        request = dict(sha256=digest(data), meshes=[], surfaces=[edit])
        result, changes = apply_plan(data, request)
        old, new = ObjectFile(data), ObjectFile(result)
        self.assertEqual([k for k in old.body if old.body[k] != new.body[k]], [SURFACES])
        self.assertEqual(changes[0]["faces_by_mesh"], {"0": 1})
        old.surfaces["stone"].update(shader="vertex", compiler="vertex_ghost")
        self.assertEqual(old.surfaces, new.surfaces)
        for invalid in ([edit, edit], [dict(edit, name="missing")], [dict(edit, name="tile")],
                        [dict(edit, compiler="bad\0shader")], [dict(edit, shader="")]):
            with self.assertRaises(ValueError):
                apply_plan(data, dict(request, surfaces=invalid))

    def test_round_trip_and_report(self):
        data = fixture(shared=True)
        obj = ObjectFile(data)
        self.assertEqual(obj.encode(), data)
        mesh = obj.meshes[0]
        findings = inspect_mesh(mesh, lambda *args: None, True)
        self.assertEqual(findings["unassigned"], 1)
        self.assertEqual(findings["check_normal"], 0)
        self.assertEqual(list(components(mesh))[0][1], 2)
        self.assertEqual(describe_faces(mesh, [0])[0]["neighbors"][2]["face"], 1)
        triangles = mesh.vertices[[[0, 1, 2], [1, 2, 0], [2, 1, 0]]]
        self.assertEqual([list(ids) for ids in duplicates(triangles)], [[0], [1], [1], [2]])

    def test_assign_preserves_opaque_chunks_and_normals(self):
        data = fixture()
        for name in ("tile", "stone"):
            result, _ = apply_plan(data, plan(data, dict(op="assign", faces=[1], surface=name)))
            obj = ObjectFile(result)
            self.assertEqual(obj.body[0x1234], b"opaque body")
            self.assertEqual(obj.outer[0x9999], b"opaque outer")
            self.assertEqual(obj.meshes[0].groups[name][-1], 1)
            old, new = ObjectFile(data).meshes[0], obj.meshes[0]
            self.assertEqual([k for k in old.parts if old.parts[k] != new.parts[k]], [SFACE])

    def test_edge_order_backface_and_other_bits(self):
        import numpy as np
        bits = edge_bits(np.array([0, 8], dtype="<u4"), np.arange(6))
        self.assertEqual(bits.tolist(), [1, 2, 4, 2, 1, 4])
        for groups, expected in [((32, 64), [36, 68]), ((40, 72), [44, 76])]:
            data = fixture(groups)
            edit = dict(op="edge", faces=[1, 0], soft=False)
            result, _ = apply_plan(data, plan(data, edit))
            self.assertEqual(ObjectFile(result).meshes[0].sg.tolist(), expected)
            edit["soft"] = True
            self.assertEqual(apply_plan(result, plan(result, edit))[0], data)
        data = fixture((0, 8))
        with self.assertRaises(ValueError):
            apply_plan(data, plan(data, edit))

    def test_uv_changes_only_one_value_and_rejects_shared_values(self):
        data = fixture(shared=True)
        edit = dict(op="uv", face=0, values=[[0, 0], [2, 0], [1, 1]])
        result, _ = apply_plan(data, plan(data, edit))
        before, after = ObjectFile(data).meshes[0], ObjectFile(result).meshes[0]
        self.assertEqual(after.uv[0].tolist(), edit["values"])
        self.assertEqual(before.uv[1].tolist(), after.uv[1].tolist())
        self.assertEqual([k for k in before.parts if before.parts[k] != after.parts[k]], [VMAPS])
        edit["values"][0][0] = -1
        with self.assertRaisesRegex(ValueError, "shared"):
            apply_plan(data, plan(data, edit))

    def test_refuse_invalid_files_and_plans(self):
        data = fixture()
        for invalid in (data[:-1], data + data, fixture(faces=(0, 0)), fixture(faces=(2,))):
            with self.assertRaises(ValueError):
                ObjectFile(invalid)
        with self.assertRaisesRegex(ValueError, "SHA-256"):
            apply_plan(data, plan(data[:-1]))
        for edit in (dict(op="assign", faces=[0], surface="tile"),
                     dict(op="assign", faces=[1], surface="absent"),
                     dict(op="edge", faces=[0, 2], soft=False),
                     dict(op="uv", face=-1, values=[]), dict(op="delete")):
            with self.assertRaises(ValueError):
                apply_plan(data, plan(data, edit))

    def test_new_folder_is_transactional(self):
        with tempfile.TemporaryDirectory() as root:
            path = Path(root) / "output"
            with self.assertRaises(RuntimeError):
                with new_folder(path):
                    raise RuntimeError()
            self.assertFalse(path.exists())
            with new_folder(path) as out:
                (out / "test").write_bytes(b"original")
            with self.assertRaises(ValueError):
                with new_folder(path):
                    self.fail()
            self.assertEqual((path / "test").read_bytes(), b"original")


if __name__ == "__main__":
    unittest.main()
