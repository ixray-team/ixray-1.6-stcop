import unittest

import numpy as np

from audit import geometry
from edits import apply_plan
from finish import finish_object
from object_format import ObjectFile, SFACE
from test_tool import fixture, plan
from test_topology import sample
from topology import Edges, position_ids


def fix(data, mode):
    result, rows, _ = finish_object(data, mode)
    return result, rows[0]


def boxes(positions):
    vertices, faces = [], []
    for x, y, z in positions:
        o = len(vertices)
        vertices.extend((x + i, y + j, z + k) for k in (0, 1)
                        for i, j in ((0, 0), (1, 0), (1, 1), (0, 1)))
        for ring in [(0, 3, 2, 1), (4, 5, 6, 7), (0, 1, 5, 4),
                     (1, 2, 6, 5), (2, 3, 7, 6), (3, 0, 4, 7)]:
            a, b, c, d = [o + i for i in ring]
            faces.extend([[a, b, c], [a, c, d]])
    return vertices, faces


class InterfaceTests(unittest.TestCase):
    def test_grid_with_eight_incident_faces(self):
        v, f = boxes([(i, j, 0) for i in (0, 1) for j in (0, 1)])
        data = sample(v, f, [7]*len(f))
        result, row = fix(data, "joints")
        mesh = ObjectFile(result).meshes[0]
        self.assertEqual(row["stats"]["removed"], 16)
        self.assertAlmostEqual(geometry(mesh)[2].sum(), 16)
        self.assertEqual(Edges(position_ids(mesh.vertices)[mesh.faces]).stats,
                         dict(boundary=0, multi=0, winding=0))
        self.assertEqual(fix(result, "joints")[0], result)

    def test_opposite_diagonals(self):
        v, f = boxes([(0, 0, 0), (0, 0, 1)])
        f[12:14] = [[11, 10, 9], [11, 9, 8]]
        result, row = fix(sample(v, f), "joints")
        self.assertEqual(row["stats"]["removed"], 4)
        self.assertAlmostEqual(geometry(ObjectFile(result).meshes[0])[2].sum(), 10)
        v[8] = (.0005, 0, 1)
        separated = sample(v, f)
        self.assertEqual(fix(separated, "joints")[0], separated)

    def test_keep_sheet_and_corner_contact(self):
        v, f = boxes([(0, 0, 0), (1, 1, 0)])
        data = sample(v, f)
        self.assertEqual(fix(data, "joints")[0], data)
        sheet = sample(v[:4], [[0, 1, 2], [2, 3, 0], [0, 2, 1], [0, 3, 2]])
        self.assertEqual(fix(sheet, "joints")[0], sheet)


class PartialTests(unittest.TestCase):
    v = [(0, 0, 0), (2, 0, 0), (0, 2, 0), (1, 0, 0), (3, 0, 0), (1, 2, 0)]
    f = [[0, 1, 2], [3, 4, 5]]

    def test_clip_preserves_uv_and_area(self):
        uv = np.array(self.v)[self.f][:, :, :2].astype(float)
        uv[1] = uv[1] * 2 + 3
        result, row = fix(sample(self.v, self.f, [7, 7], uv), "partial")
        m = ObjectFile(result).meshes[0]
        self.assertAlmostEqual(row["actions"][0]["area"], .5)
        self.assertAlmostEqual(geometry(m)[2].sum(), 3.5)
        for i, parent in enumerate(row["actions"][0]["children"]):
            xy = m.vertices[m.faces[i], :2]
            np.testing.assert_allclose(m.uv[i], xy if parent == 0 else xy*2+3)
        self.assertEqual(Edges(position_ids(m.vertices)[m.faces]).stats["multi"], 0)
        self.assertEqual(fix(result, "partial")[0], result)

    def test_split_side(self):
        v = self.v + [(0, -1, 1)]
        f = self.f + [[1, 0, 6]]
        result, row = fix(sample(v, f, [7, 7, 7]), "partial")
        self.assertIn(2, row["actions"][0]["parents"])
        m = ObjectFile(result).meshes[0]
        self.assertEqual(Edges(position_ids(m.vertices)[m.faces]).stats["multi"], 0)

    def test_reject_export_weld_and_report_source(self):
        data = sample(self.v + [(1, 1, .004)], self.f)
        result, row = fix(data, "partial")
        self.assertEqual(result, data)
        self.assertEqual(row["skipped"][0]["reason"], "weld")
        self.assertEqual(row["skipped"][0]["source"], [0, 1])

    def test_separate_surfaces_are_protected(self):
        data = sample(self.v, self.f)
        op = dict(op="split_surface", surface="stone", name="other", faces=[1],
                  shader="default", compiler="default")
        split, _ = apply_plan(data, plan(data, op))
        self.assertEqual(fix(split, "partial")[0], split)

    def test_keep_crossing_gap_and_tiny_cut(self):
        for change in ((0, 0, .0003), (0, 0, .1), (.999, 0, 0)):
            v = np.array(self.v, float)
            v[3:] += change
            data = sample(v, self.f)
            self.assertEqual(fix(data, "partial")[0], data)
        flipped = sample(self.v, [self.f[0], self.f[1][::-1]])
        self.assertEqual(fix(flipped, "partial")[0], flipped)


class SurfaceTests(unittest.TestCase):
    def test_split_keeps_uv_and_texture(self):
        data = fixture(faces=(0, 1))
        op = dict(op="split_surface", surface="stone", name="new", faces=[1],
                  shader="default", compiler="default")
        result, _ = apply_plan(data, plan(data, op))
        old, new = ObjectFile(data), ObjectFile(result)
        self.assertEqual(new.surfaces["new"], dict(old.surfaces["stone"], shader="default", compiler="default"))
        self.assertEqual(new.meshes[0].groups["stone"].tolist(), [0])
        self.assertEqual(new.meshes[0].groups["new"].tolist(), [1])
        for key in old.meshes[0].parts:
            if key != SFACE:
                self.assertEqual(old.meshes[0].parts[key], new.meshes[0].parts[key])
        for invalid in (dict(op, name="STONE"), dict(op, faces=[0, 1]), dict(op, faces=[1, 1])):
            with self.assertRaises(ValueError):
                apply_plan(data, plan(data, invalid))
