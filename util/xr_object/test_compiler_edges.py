import struct
import tempfile
import unittest
from pathlib import Path

import numpy as np

from compiler_edges import edge_keys, report
from object_format import pack


class CompilerEdgesTests(unittest.TestCase):
    def test_large_vertex_ids(self):
        first = np.array([1390000, 1380000], dtype="i4")
        keys = edge_keys(first, first + 1, 1700000)
        self.assertEqual(divmod(int(keys[0]), 1700000), (1390000, 1390001))
        np.testing.assert_array_equal(keys, edge_keys(first + 1, first, 1700000))

    def test_branch_and_mismatched_project(self):
        vertices = np.array([[0, 0, 0], [1, 0, 0], [0, 1, 0], [0, -1, 0], [0, 0, 1]], "<f4")
        rows = b"".join(struct.pack("<III32x", 0, 1, i) for i in (2, 3, 4, 2))
        with tempfile.TemporaryDirectory() as temp:
            root = Path(temp)
            project, errors, output = root/"build.prj", root/"build.err", root/"edges.csv"
            project.write_bytes(pack({1: struct.pack("<ff", 0., .005), 2: vertices.tobytes(),
                                      3: rows, 4: bytes(16), 7: b"stone" + bytes(139),
                                      16: struct.pack("<4I", 0, 0, 0, 8)}))
            edge = vertices[:2].tobytes()
            errors.write_bytes(pack({1: struct.pack("<I", 2) + edge + vertices[1::-1].tobytes()}))
            self.assertEqual(report(project, errors, output), dict(records=2, unique=1, branch=1))
            self.assertIn("0,1,2;stone", output.read_text(encoding="utf-8-sig"))
            errors.write_bytes(pack({1: struct.pack("<I", 1) + (vertices[:2] + 2).tobytes()}))
            with self.assertRaises(ValueError):
                report(project, errors, output)
