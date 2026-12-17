import unittest

import numpy as np

from finish import finish_object
from object_format import ObjectFile, SURFACES
from test_topology import sample


def run(data):
    result, rows, _ = finish_object(data, "overlaps")
    return result, rows[0]


class OverlapTests(unittest.TestCase):
    square = [(0, 0, 0), (1, 0, 0), (1, 1, 0), (0, 1, 0)]
    first = [[0, 1, 2], [0, 2, 3]]
    second = [[0, 1, 3], [1, 2, 3]]

    def test_duplicate_layers_with_distinct_indices_and_diagonals(self):
        data = sample(self.square * 2, self.first + (np.array(self.second) + 4).tolist())
        fixed, row = run(data)
        self.assertEqual(row["stats"]["resolved_pairs"], 4)
        self.assertEqual(row["actions"][0]["removed"], [2, 3])
        mesh = ObjectFile(fixed).meshes[0]
        self.assertEqual(mesh.faces.tolist(), self.first)
        self.assertEqual(run(fixed)[0], fixed)

    def test_contact_is_not_overlap(self):
        data = sample(self.square, self.first)
        fixed, row = run(data)
        self.assertEqual(data, fixed)
        self.assertNotIn("overlaps", row)

    def test_near_and_partial_are_report_only(self):
        for delta, kind in [([0, 0, .00025], "near"), ([.5, 0, 0], "coplanar")]:
            data = sample(self.square + (np.array(self.square) + delta).tolist(),
                          self.first + (np.array(self.first) + 4).tolist())
            fixed, row = run(data)
            self.assertEqual(data, fixed)
            self.assertGreater(row["stats"][kind], 0)

    def test_non_horizontal_plane(self):
        points = [(x, x, y) for x, y, _ in self.square]
        data = sample(points, self.first + self.second)
        self.assertEqual(run(data)[1]["stats"]["stacked"], 2)

    def test_keep_reverse_sheet(self):
        data = sample(self.square, self.first + [t[::-1] for t in self.first])
        self.assertEqual(run(data)[0], data)

    def test_keep_different_surfaces(self):
        from object_format import SFACE
        import struct
        obj = ObjectFile(sample(self.square, self.first + self.second))
        obj.meshes[0].parts[SFACE] = (b"\x02\0stone\0" + struct.pack("<III", 2, 0, 1)
                                      + b"tile\0" + struct.pack("<III", 2, 2, 3))
        source = obj.encode()
        self.assertEqual(run(source)[0], source)

    def test_join_adjacent_solids(self):
        # Both inner caps have the same perimeter and different diagonals.
        pts = [(x, y, z) for z in (-1, 0, 1) for x, y, _ in self.square]
        faces = [t[::-1] for t in self.first] + (np.array(self.first) + 8).tolist()
        for a in range(8):
            b = (a // 4) * 4 + (a + 1) % 4
            faces += [[a, b, b + 4], [a, b + 4, a + 4]]
        caps = (np.array(self.first + [t[::-1] for t in self.second]) + 4).tolist()
        source = sample(pts, faces + caps)
        fixed, row = run(source)
        self.assertEqual(row["stats"]["internal"], 4)
        self.assertEqual(row["stats"]["multi_after"], 0)
        self.assertEqual(ObjectFile(fixed).meshes[0].faces.tolist(), faces)
        self.assertEqual(run(fixed)[0], fixed)
        # A missing side is not evidence of an enclosed interface.
        opened = sample(pts, faces[:-2] + caps)
        self.assertEqual(run(opened)[0], opened)

    def test_protected_material(self):
        obj = ObjectFile(sample(self.square, self.first + self.second))
        obj.body[SURFACES] = bytes(obj.body[SURFACES]).replace(b"mtl\0", b"materials\\occ\0")
        source = obj.encode()
        self.assertEqual(run(source)[0], source)
