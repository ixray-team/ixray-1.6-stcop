import struct
import unittest

import numpy as np

from finish import finish_object
from object_format import ObjectFile, SFACE, SURFACES
from test_tool import fixture
from test_topology import sample


class FinishTests(unittest.TestCase):
    points = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0), (.5, .5, 0)]
    fan = [[4, 0, 1], [4, 1, 2], [4, 2, 3], [4, 3, 0]]

    def test_dissolve_keeps_hard_perimeter(self):
        source = sample(self.points, self.fan, [2] * 4)
        result, report, _ = finish_object(source, "dissolve")
        self.assertEqual(report[0]["stats"]["removed"], 2)
        m = ObjectFile(result).meshes[0]
        self.assertEqual(len(m.faces), 2)
        self.assertEqual(len(m.vertices), 4)
        self.assertEqual(m.sg.tolist(), [3, 6])
        np.testing.assert_array_equal(m.uv, m.vertices[m.faces][:, :, :2])
        self.assertEqual(finish_object(result, "dissolve")[0], result)

    def test_dissolve_keeps_features(self):
        uv = np.array(self.points)[self.fan][:, :, :2].copy()
        uv[:, 0, 0] += .05
        seam = uv.copy()
        seam[0, 1, 1] += .25
        obj = ObjectFile(sample(self.points, self.fan))
        obj.meshes[0].parts[SFACE] = (b"\x02\0stone\0" + struct.pack("<III", 2, 0, 1)
                                      + b"tile\0" + struct.pack("<III", 2, 2, 3))
        for source in (obj.encode(), sample(self.points, self.fan, uv=uv),
                       sample(self.points, self.fan, uv=seam),
                       sample(self.points, self.fan, [1, 0, 0, 0]),
                       sample(self.points[:-1] + [(.5, .5, .002)], self.fan),
                       sample(self.points + [(.501, .5, 0)], self.fan)):
            self.assertEqual(finish_object(source, "dissolve")[0], source)

    def test_guard_cancelling_normals(self):
        src = sample(self.points[:3], [[0, 1, 2], [2, 1, 0]])
        result, rows, _ = finish_object(src, "normals")
        self.assertEqual(rows[0]["stats"]["indexed_before"], 6)
        self.assertEqual(rows[0]["stats"]["welded_after"], 0)
        self.assertEqual(finish_object(result, "normals")[0], result)

    def test_point_sample_and_collision(self):
        uv = np.array(self.points)[self.fan][:, :, :2].copy()
        uv[0] = [.75, .25]
        src = sample(self.points, self.fan, uv=uv)
        result, rows, aliases = finish_object(src, "point-uv")
        self.assertEqual(aliases, [["stone", "tile"]])
        self.assertEqual(rows[0]["actions"], [0])
        mesh = ObjectFile(result).meshes[0]
        np.testing.assert_array_equal(mesh.uv[1:], uv[1:])
        np.testing.assert_allclose(mesh.uv[0].mean(0), uv[0, 0], atol=1e-7)
        self.assertEqual(finish_object(result, "point-uv")[0], result)
        from edits import change_shaders
        obj = ObjectFile(src)
        change_shaders(obj, [dict(name="stone", shader="sh", compiler="lod_collision")])
        self.assertEqual(finish_object(obj.encode(), "point-uv")[0], obj.encode())

    def test_embedded_occluder(self):
        obj = ObjectFile(sample(self.points, self.fan))
        obj.body[SURFACES] = bytes(obj.body[SURFACES]).replace(b"mtl\0", b"materials\\occ\0")
        data = obj.encode()
        for mode in ("normals", "point-uv", "dissolve"):
            result, rows, _ = finish_object(data, mode)
            self.assertEqual(result, data)
            self.assertEqual(rows[0]["stats"]["protected_occlusion"], 1)

    def test_explicit_normals(self):
        for mode in ("normals", "point-uv", "dissolve"):
            self.assertEqual(finish_object(fixture(), mode)[0], fixture())
