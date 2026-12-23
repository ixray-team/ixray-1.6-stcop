import struct
import tempfile
import unittest
from collections import Counter
from dataclasses import replace
from importlib.util import find_spec
from pathlib import Path

import numpy as np

from level_geometry import Draw, draws
from object_format import GeometryObject, ObjectFile, pack
from scene_objects import scene_objects
from test_tool import fixture
from vertex_light import Finding, groups, scan, source_matches


def write_level(root, invalid=False):
    # A split directly within a declaration and a nonzero LOD0 index offset.
    def vb(tail):
        decl = [(0, 2, 0, 0), (12, 4, 3, 0), (16, 4, 6, 0), (20, 4, 7, 0)] + tail
        data = b"".join(struct.pack("<HH4B", 0, off, kind, 0, usage, i) for off, kind, usage, i in decl)
        data += struct.pack("<HH4BI", 255, 0, 17, 0, 0, 0, 3)
        return data + b"".join(struct.pack("<3f3xB16x", *point, h) for point, h in zip(np.eye(3), [0, 4, 8]))

    vertices = (struct.pack("<I", 3) + vb([(24, 4, 10, 0), (28, 6, 5, 0)])
                + vb([(24, 6, 5, 0), (28, 6, 5, 1)]) + vb([(24, 7, 5, 0)]))
    indices = struct.pack("<II6H", 1, 6, 2, 1, 0, 0, 1, 3 if invalid else 2)
    (root / "level.geom").write_bytes(pack({12: struct.pack("<BI3BII", 1, 2, 1, 1, 0, len(vertices), len(indices))}))
    (root / "level_0.geom").write_bytes(pack({12: b"\2", 9: vertices[:5]}))
    (root / "level_1.geom").write_bytes(pack({12: b"\2", 9: vertices[5:], 10: indices}))

    def visual(kind, buffer, extra):
        return pack({1: struct.pack("<BBH", 4, kind, 0), 21: struct.pack("<6I", buffer, 0, 3, 0, 0, 6), **extra})

    tree = np.zeros(26, "f")
    tree[:16] = np.eye(4).ravel()
    tree[12], tree[19], tree[24] = 3, .5, .1
    visuals = pack({0: visual(2, 0, {6: struct.pack("<16xIIHH", 1, 3, 1, 3)}),
                    1: visual(0, 1, {}), 2: visual(7, 2, {12: tree.tobytes()})})
    (root / "level").write_bytes(pack({2: struct.pack("<I", 1) + b"sh/tex\0", 3: visuals}))


def sample():
    return Finding(0, 0, "vertex", "sh/tex", np.array([[0, 0, 0], [1, 0, 0], [1, 1, 0]], "f"),
                   np.zeros(3), np.array([0, 0, 1]), .5, .5, 0, 3, True)


class VertexLightTests(unittest.TestCase):
    def test_layout_instance_and_progressive_range(self):
        with tempfile.TemporaryDirectory() as temp:
            write_level(Path(temp))
            a, b, c = draws(Path(temp), Counter())
            self.assertEqual((a.layout, b.layout, c.layout), ("vertex", "lightmap", "instance"))
            np.testing.assert_array_equal(a.faces, [[0, 1, 2]])
            np.testing.assert_array_equal(a.hemi, [0, 4, 8])
            np.testing.assert_allclose(c.hemi, [25.5, 27.5, 29.5])
            np.testing.assert_allclose(c.points[0], [4, 0, 0])

    def test_bad_index_rejected_before_tracing(self):
        with tempfile.TemporaryDirectory() as temp:
            write_level(Path(temp), invalid=True)
            with self.assertRaisesRegex(ValueError, "Invalid index"):
                list(draws(Path(temp), Counter()))

    def test_cluster_across_visual_split_only_on_shared_edge(self):
        first = sample()
        other = replace(first, visual=1, points=np.array([[1, 1, 0], [0, 1, 0], [0, 0, 0]], "f"))
        rows = [first, other, replace(other, points=other.points + 5), replace(other, shader="other")]
        self.assertEqual(groups(rows), [[0, 1], [2], [3]])

    @unittest.skipUnless(find_spec("scipy"), "Optional scipy")
    def test_source_match_winding_ambiguity_and_material(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            paths = [root / "a.object", root / "b.object"]
            for path in paths:
                path.write_bytes(fixture())
            hit = sample()
            rows = [replace(hit, points=np.roll(hit.points, 1, axis=0)),
                    replace(hit, shader="sh/other"), replace(hit, points=hit.points[::-1])]
            stats = {}
            self.assertEqual(source_matches(rows, root, paths[:1], stats), {0: [("a.object", 0, "quad", "stone", 0, "")]})
            source_matches(rows, root, paths, stats)
            self.assertEqual(stats["objects"]["ambiguous"], 1)

    def test_group_placement_and_library_boundary(self):
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp).resolve()
            part = root / "group.part1"
            section = ("[entry]\nclsid = 2\nname = instance\nposition = 1,2,3\n"
                       "rotation = 0,1.5707963,0\nscale = 2,3,4\nreference_name = ")
            part.write_text(section + "sub\\item\n", encoding="cp1251")
            refs = scene_objects(root, root)
            name, rotation, pos = refs[root / "sub/item.object"][0]
            self.assertEqual(name, "instance")
            np.testing.assert_allclose([1, 0, 0] @ rotation + pos, [1, 2, 5], atol=1e-5)
            part.write_text(section + "../outside\n", encoding="cp1251")
            with self.assertRaisesRegex(ValueError, "Invalid object"):
                scene_objects(root, root)

    def test_read_only_geometry_never_relaxes_edit_checks(self):
        obj = ObjectFile(fixture())
        obj.meshes[0].parts[0x1012] = b""
        data = obj.encode()
        self.assertFalse(hasattr(GeometryObject(data), "encode"))
        with self.assertRaises(ValueError):
            ObjectFile(data)

    @unittest.skipUnless(find_spec("embreex"), "Optional embreex")
    def test_dark_corners_exposed_interior_and_indoor_control(self):
        base = np.array([[0, 0, 0], [0, 0, 4], [4, 0, 0]], "f")
        face = Draw(0, "any", "vertex", base, np.array([[0, 1, 2]]), np.zeros(3))
        cap = np.array([[-.3, .03, -.3], [-.3, .03, .6], [.6, .03, -.3]], "f")
        covers = replace(face, layout="lightmap", points=np.vstack([p + cap for p in base]),
                         faces=np.arange(9).reshape(3, 3))
        roof = replace(face, layout="lightmap", points=base * 10 + [-5, .5, -5])
        self.assertEqual(scan([face, roof], 8, 0, 32, {}), [])
        self.assertEqual(scan([replace(face, hemi=np.array([0, 9, 0])), covers], 8, 0, 32, {}), [])
        self.assertFalse(scan([face], 8, 0, 32, {})[0].priority)
        found, = scan([face, covers], 8, 0, 32, {})
        self.assertTrue(found.priority)
        self.assertEqual(found.blocked, 3)
