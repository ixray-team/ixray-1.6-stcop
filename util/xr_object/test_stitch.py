"""Scene stitching regression cases."""

import unittest

import numpy as np

from object_format import ObjectFile
from stitch import align, candidates, split_junctions, validate
from test_topology import sample


class StitchTests(unittest.TestCase):
    def test_split_hard_seam(self):
        v = [(0, 0, 0), (2, 0, 0), (0, 1, 0), (1, 0, 0), (1, -1, 0)]
        f = [[0, 1, 2], [1, 3, 4], [3, 0, 4]]
        data = sample(v, f, [7, 1, 1])
        obj = ObjectFile(data)
        allowed = np.ones(3, bool)
        parents = split_junctions(obj.meshes[0], allowed)
        self.assertEqual(parents, [0])
        after = ObjectFile(obj.encode())
        validate(ObjectFile(data), after, {0: parents})
        mesh = after.meshes[0]
        self.assertEqual(mesh.sg.tolist(), [5, 1, 1, 3])
        np.testing.assert_array_equal(mesh.uv, mesh.vertices[mesh.faces][:, :, :2])
        self.assertEqual(split_junctions(mesh, np.ones(4, bool)), [])

    def test_mixed_orthogonal_and_flat_contacts(self):
        v = [(0, 0, 0), (2, 0, 0), (0, 1, 0), (1, 0, 0), (1, -1, 0), (0, 0, 1)]
        f = [[0, 1, 2], [1, 3, 4], [3, 0, 5]]
        uv = np.array(v, dtype=float)[f][:, :, :2].copy()
        uv[2, 2] = [0, 1]
        data = sample(v, f, uv=uv)
        obj = ObjectFile(data)
        parents = split_junctions(obj.meshes[0], np.ones(3, bool))
        self.assertEqual(parents, [0])
        after = ObjectFile(obj.encode())
        validate(ObjectFile(data), after, {0: parents})
        self.assertEqual(after.meshes[0].sg.tolist(), [1, 0, 0, 0])

    def test_transformed_pair(self):
        objects = {
            "a": ObjectFile(sample([(0, 0, 0), (1, 0, 0), (0, 1, 0)], [[0, 1, 2]])),
            "b": ObjectFile(sample([(2, 0, 0), (0, 0, 0), (0, -1, 0)], [[0, 1, 2]])),
        }
        placements = {"a": (np.eye(3), np.zeros(3)),
                      "b": (np.diag([.5, 1., 1.]), np.array([0., -.006, 0.]))}
        pair = (("a", 0, 0), ("b", 0, 0))
        self.assertFalse(candidates(objects, placements, .005, False))
        self.assertIn(pair, candidates(objects, placements, .01, False))
        anchor = objects["b"].encode()
        align(objects, placements, [pair], False)
        self.assertEqual(objects["b"].encode(), anchor)
        result = ObjectFile(objects["a"].encode())
        np.testing.assert_allclose(result.meshes[0].vertices[:2, 1], -.006)
