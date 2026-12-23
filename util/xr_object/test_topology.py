import struct
import unittest

import numpy as np

from object_format import (FACES, NORMALS, SFACE, SG, VERTS, VMAPS, VMREFS, ObjectFile)
from smoothing import restore_mesh
from test_tool import fixture
from topology import Edges, position_ids, remap_uv, repair_object


def sample(vertices, faces, groups=None, uv=None):
    obj = ObjectFile(fixture())
    parts = obj.meshes[0].parts
    del parts[0x2222], parts[NORMALS]
    v, f = np.array(vertices, dtype="<f4"), np.array(faces, dtype="<u4")
    if uv is None:
        uv = v[f][:, :, :2].copy()
    refs, parts[VMREFS], parts[VMAPS] = remap_uv(f, np.array(uv, dtype="<f4"), "uv")
    parts[VERTS] = struct.pack("<I", len(v)) + v.tobytes()
    parts[FACES] = struct.pack("<I", len(f)) + np.stack((f, refs), axis=2).tobytes()
    parts[SFACE] = b"\x01\0stone\0" + struct.pack("<I", len(f)) + np.arange(len(f), dtype="<u4").tobytes()
    parts[SG] = np.array(groups if groups is not None else [0] * len(f), dtype="<u4").tobytes()
    return obj.encode()


class RefinementTests(unittest.TestCase):
    junction = [(0, 0, 0), (2, 0, 0), (0, 1, 0), (1, 0, 0), (1, -1, 0)]
    sides = [[0, 1, 2], [1, 3, 4], [3, 0, 4]]
    diamond = [(0, 0, 0), (2, 0, 0), (1, .0004, 0), (1, -1, 0)]
    pair = [[0, 1, 2], [1, 0, 3]]

    def test_junction_appends_child_and_interpolates(self):
        data = sample(self.junction, self.sides, [6, 0, 0])
        result, rows = repair_object(data, refine=True)
        mesh = ObjectFile(result).meshes[0]
        self.assertEqual(rows[0]["stats"]["junctions"], 1)
        self.assertEqual(mesh.faces.tolist(), [[0, 3, 2], *self.sides[1:], [3, 1, 2]])
        self.assertEqual(mesh.sg.tolist(), [4, 0, 0, 2])
        self.assertEqual(mesh.groups["stone"].tolist(), [0, 1, 2, 3])
        np.testing.assert_array_equal(mesh.uv, mesh.vertices[mesh.faces][:, :, :2])

    def test_junction_rejects_gap_and_soft_uv_seam(self):
        offset = list(self.junction)
        offset[3] = (1, .01, 0)
        uv = np.array(self.junction)[self.sides][:, :, :2].copy()
        uv[0] += 1
        for data in [sample(offset, self.sides), sample(self.junction, self.sides, uv=uv)]:
            self.assertEqual(repair_object(data, refine=True)[0], data)

    def test_flip_preserves_outer_edges(self):
        data = sample(self.diamond, self.pair, [6, 6])
        result, rows = repair_object(data, refine=True)
        mesh = ObjectFile(result).meshes[0]
        self.assertEqual(rows[0]["stats"]["diagonals"], 1)
        self.assertEqual(mesh.sg.tolist(), [3, 3])
        self.assertEqual(set(mesh.faces[0]) & set(mesh.faces[1]), {2, 3})
        np.testing.assert_array_equal(mesh.uv, mesh.vertices[mesh.faces][:, :, :2])

    def test_flip_rejects_hard_edge_and_non_affine_uv(self):
        uv = np.array(self.diamond)[self.pair][:, :, :2].copy()
        uv[0, 2, 1] += .25
        for data in [sample(self.diamond, self.pair, [1, 1]), sample(self.diamond, self.pair, uv=uv)]:
            self.assertEqual(repair_object(data, refine=True)[0], data)


class TopologyTests(unittest.TestCase):
    def process(self, data):
        result, report = repair_object(data)
        self.assertEqual(repair_object(result)[0], result)
        return ObjectFile(result).meshes[0], report[0]

    def test_same_oriented_duplicate_and_zero_area(self):
        data = sample([(0, 0, 0), (1, 0, 0), (0, 1, 0), (2, 0, 0)],
                      [[0, 1, 2], [1, 2, 0], [0, 1, 3]], [1, 4, 0])
        mesh, row = self.process(data)
        self.assertEqual(row["actions"]["duplicates"], [1])
        self.assertEqual(row["actions"]["degenerate"], [2])
        self.assertEqual(len(mesh.vertices), 3)
        self.assertEqual(mesh.groups["stone"].tolist(), [0])

    def test_preserve_opposite_side_and_uv_overlay(self):
        v = [(0, 0, 0), (1, 0, 0), (0, 1, 0)]
        f = [[0, 1, 2], [0, 2, 1], [0, 1, 2]]
        uv = np.array(v)[f][:, :, :2].copy()
        uv[2, 1] = [44, 2]
        mesh, row = self.process(sample(v, f, uv=uv))
        self.assertFalse(row["actions"]["duplicates"])
        self.assertFalse(row["actions"]["flipped"])
        np.testing.assert_array_equal(mesh.uv, uv)
        self.assertEqual(len(mesh.faces), 3)

    def test_three_sheets_and_weld_protection(self):
        data = sample([(0, 0, 0), (1, 0, 0), (0, 1, 0), (0, -1, 0), (0, 0, 1)],
                      [[0, 1, 2], [1, 0, 3], [0, 1, 4]])
        mesh, row = self.process(data)
        self.assertEqual(row["stats"]["multi_before"], 1)
        self.assertEqual(row["stats"]["multi_after"], 0)
        self.assertEqual(row["stats"]["multi_welded"], 1)
        self.assertEqual(mesh.sg.tolist(), [1, 1, 1])
        self.assertEqual(len(mesh.vertices), 9)
        # Even if two of the sheets share indices again, smoothing must keep the seam.
        mesh.faces = mesh.faces.copy()
        mesh.faces[1, :2] = mesh.faces[0, [1, 0]]
        np.testing.assert_array_equal(restore_mesh(mesh)[0], mesh.sg)

    def test_join_only_a_matching_boundary(self):
        v = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0), (0, 0, 0), (1, 1, 0)]
        f = [[0, 1, 2], [5, 3, 4]]
        mesh, row = self.process(sample(v, f))
        self.assertEqual(row["stats"]["joined_edges"], 1)
        self.assertEqual(len(mesh.vertices), 4)
        uv = np.array(v)[f][:, :, :2].copy()
        uv[1] += 1
        mesh, row = self.process(sample(v, f, uv=uv))
        self.assertEqual(row["stats"]["joined_edges"], 0)
        self.assertEqual(len(mesh.vertices), 6)
        np.testing.assert_array_equal(mesh.uv, uv)

    def test_closed_shell_orientation_and_edge_permutation(self):
        v = [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0, 0, 1)]
        f = [[0, 1, 2], [0, 1, 3], [0, 3, 2], [1, 2, 3]]
        mesh, row = self.process(sample(v, f, [1, 0, 0, 0]))
        self.assertEqual(row["actions"]["flipped"], [0])
        self.assertEqual(mesh.sg[0], 2)
        self.assertEqual(mesh.faces[0].tolist(), [2, 1, 0])
        self.assertEqual(Edges(mesh.faces).stats["winding"], 0)

    def test_open_winding_conflict_is_not_flipped(self):
        v = [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0, -1, 0)]
        mesh, row = self.process(sample(v, [[0, 1, 2], [0, 1, 3]]))
        self.assertFalse(row["actions"]["flipped"])
        self.assertEqual(Edges(position_ids(mesh.vertices)[mesh.faces]).stats["winding"], 1)
        self.assertEqual(mesh.sg.tolist(), [1, 1])

    def test_preserve_explicit_normals_and_unknown_chunks(self):
        obj = ObjectFile(fixture())
        for reason in ("skipped_explicit_normals", "skipped_unknown_chunks"):
            data = obj.encode()
            result, rows = repair_object(data)
            self.assertEqual(data, result)
            self.assertIn(reason, rows[0]["stats"])
            obj.meshes[0].parts.pop(NORMALS, None)


if __name__ == "__main__":
    unittest.main()
