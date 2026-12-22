import unittest
from types import SimpleNamespace

import numpy as np

from audit import edge_bits, geometry, manifold_edges
from object_format import NORMALS
from smoothing import corner_normals, restore_mesh


def mesh(vertices, faces, flags=7):
    return SimpleNamespace(vertices=np.array(vertices, dtype="<f4"),
                           faces=np.array(faces, dtype="<u4"),
                           sg=np.full(len(faces), flags, dtype="<u4"),
                           material=np.zeros(len(faces), dtype=int), parts={})


def extrude(profile, closed=True, caps=False):
    vertices = [[x, y, z] for x, y in profile for z in (-1, 1)]
    faces = []
    for k in range(len(profile) - int(not closed)):
        i, j = 2*k, 2*((k+1) % len(profile))
        faces.extend([[i, j, j+1], [i, j+1, i+1]])
    if caps:
        n = len(vertices)
        vertices += [[0, 0, -1], [0, 0, 1]]
        for i in range(0, n, 2):
            j = (i+2) % n
            faces.extend([[n, j, i], [n+1, i+1, j+1]])
    obj = mesh(vertices, faces)
    # Arbitrary orientation and translation, far from the local origin.
    basis, _ = np.linalg.qr([[1, 2, 3], [-2, 4, -1], [3, 1, 4]])
    obj.vertices = (obj.vertices @ basis + [241, -30, 198]).astype("<f4")
    return obj


def ring(samples, ry=1, closed=True, caps=False):
    theta = np.linspace(0, 2*np.pi if closed else np.pi, samples, endpoint=not closed)
    return extrude(np.stack((np.cos(theta), ry*np.sin(theta)), axis=1), closed, caps)


class SmoothingTests(unittest.TestCase):
    def check_idempotent(self, obj, result):
        obj.sg = result
        repeated, stats = restore_mesh(obj)
        np.testing.assert_array_equal(repeated, result)
        self.assertEqual(stats["changed_edges"], 0)

    def test_rotated_cylinder_with_caps(self):
        obj = ring(8, caps=True)
        # Both sides of one cap edge start incorrectly soft.
        obj.sg[0] &= np.uint32(6)
        obj.sg[16] &= np.uint32(5)
        result, stats = restore_mesh(obj)
        self.assertEqual(stats["cylinder_edits"], 8)
        self.assertEqual(stats["hardened"], 1)
        a, b, ok, _ = manifold_edges(obj.faces)
        self.assertTrue(ok.all())
        cap_edge = (a // 3 < 16) != (b // 3 < 16)
        for corners in a, b:
            np.testing.assert_array_equal((result[corners//3] & edge_bits(result, corners)) != 0,
                                          cap_edge)
        _, normals, _ = geometry(obj)
        vn = corner_normals(obj.faces, normals, result)
        np.testing.assert_allclose(vn[0, 0], vn[14, 1], atol=1e-6)
        self.check_idempotent(obj, result)

    def test_oval_and_open_arcs(self):
        for closed, ry, kind in [(True, 0.48, "oval"), (False, 0.6, "oval"), (False, 1, "arc")]:
            with self.subTest(closed=closed, ry=ry):
                obj = ring(16, ry, closed)
                result, stats = restore_mesh(obj)
                self.assertEqual(stats[kind + "_edits"], 16 if closed else 14)
                self.check_idempotent(obj, result)

    def test_plane_sharp_and_multiple_updates_per_face(self):
        obj = mesh([[0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0], [1, 1, 1]],
                   [[0, 1, 2], [2, 3, 0], [2, 1, 4]])
        obj.sg[:] = [4, 4, 0]
        result, stats = restore_mesh(obj)
        self.assertEqual(stats["plane_edits"], 1)
        self.assertEqual(stats["hardened"], 1)
        self.assertEqual(result.tolist(), [2, 0, 1])
        self.check_idempotent(obj, result)

    def test_skip_material_boundary_and_author_normals(self):
        obj = mesh([[0, 0, 0], [1, 0, 0], [1, 1, 0], [0, 1, 0]], [[0, 1, 2], [2, 3, 0]])
        obj.material[1] = 1
        self.check_idempotent(obj, obj.sg)
        obj.material[1] = 0
        obj.sg[1] = 16
        self.check_idempotent(obj, obj.sg)
        obj.parts[NORMALS] = bytes(72)
        self.assertIsNone(restore_mesh(obj)[0])

    def test_do_not_round_a_chamfer_or_zigzag(self):
        for profile in [[(0, 0), (1, 0), (1.1, 0.1), (1.1, 1)],
                        [(0, 0), (1, 0), (2, 0.2), (3, 0), (4, 0.2), (5, 0)]]:
            obj = extrude(profile, closed=False)
            result, stats = restore_mesh(obj)
            self.assertEqual(stats["softened"], len(profile) - 1)
            self.check_idempotent(obj, result)

    def test_chamfered_box_is_not_a_cylinder(self):
        obj = extrude([(1, .9), (.9, 1), (-.9, 1), (-1, .9),
                       (-1, -.9), (-.9, -1), (.9, -1), (1, -.9)])
        result, stats = restore_mesh(obj)
        self.assertEqual(stats["softened"], 8)
        self.assertEqual(stats["cylinder_edits"], 0)

    def test_bent_tube_with_split_middle_ring(self):
        from tubes import tube_bands

        vertices, faces = [], []
        for t in np.deg2rad([0, 18, 36]):
            for angle in np.arange(8) * np.pi / 4:
                r = 3 + np.cos(angle)
                vertices.append([r * np.cos(t), r * np.sin(t), np.sin(angle)])
        for k in range(8):
            i, j = k, (k + 1) % 8
            mid = len(vertices)
            vertices.append(np.mean([vertices[i+8], vertices[j+8]], axis=0))
            faces.extend([[i, j, j+8], [i, j+8, mid], [i, mid, i+8],
                          [i+8, mid, i+16], [mid, j+8, i+16], [i+16, j+8, j+16]])
        obj = mesh(vertices, faces)
        self.assertIsNotNone(tube_bands(obj.vertices, obj.faces))
        result, stats = restore_mesh(obj)
        self.assertGreater(stats["tube_edits"], 0)
        a, b, _, _ = manifold_edges(obj.faces)
        for corners in a, b:
            self.assertFalse(np.any(result[corners//3] & edge_bits(result, corners)))
        self.check_idempotent(obj, result)
        self.assertIsNone(tube_bands(obj.vertices, obj.faces[:-1]))
        obj.vertices[8, 2] += .5
        self.assertIsNone(tube_bands(obj.vertices, obj.faces))

    def test_tube_rim_bevel_stays_hard(self):
        vertices, faces = [], []
        for z, radius in [(0, .9), (.1, 1), (2, 1)]:
            for t in np.arange(12) * np.pi / 6:
                vertices.append([radius*np.cos(t), radius*np.sin(t), z])
        for offset in (0, 12):
            for k in range(12):
                i, j = offset + k, offset + (k+1) % 12
                faces.extend([[i, j, j+12], [i, j+12, i+12]])
        obj = mesh(vertices, faces)
        result, _ = restore_mesh(obj)
        a, b, _, _ = manifold_edges(obj.faces)
        rim = (a//3 < 24) != (b//3 < 24)
        for corners in a[rim], b[rim]:
            self.assertTrue(np.all(result[corners//3] & edge_bits(result, corners)))
        self.check_idempotent(obj, result)

    def test_cone_with_split_indices_and_flat_cap(self):
        vertices = [(np.cos(t), np.sin(t), 0) for t in np.arange(12) * np.pi / 6]
        vertices.extend([(0, 0, 2), (0, 0, 0)])
        faces = [[i, (i + 1) % 12, 12] for i in range(12)]
        faces += [[(i + 1) % 12, i, 13] for i in range(12)]
        points = np.array(vertices)[faces].reshape(-1, 3)
        obj = mesh(points, np.arange(len(points)).reshape(-1, 3))
        result, stats = restore_mesh(obj, round_only=True)
        self.assertEqual(stats["revolved_edits"], 12)
        self.assertEqual(result.tolist(), [1] * 12 + [7] * 12)
        obj.sg = result
        self.assertEqual(restore_mesh(obj, round_only=True)[1]["changed_edges"], 0)

    def test_frustum_with_different_ring_counts(self):
        vertices = [(r * np.cos(t), r * np.sin(t), z)
                    for count, r, z in [(12, 1, 0), (16, .7, 2)]
                    for t in np.arange(count) * 2 * np.pi / count]
        lo = hi = 0
        faces = []
        while lo < 12 or hi < 16:
            if (lo + 1) * 16 <= (hi + 1) * 12:
                faces.append([lo % 12, (lo + 1) % 12, 12 + hi % 16])
                lo += 1
            else:
                faces.append([lo % 12, 12 + (hi + 1) % 16, 12 + hi % 16])
                hi += 1
        obj = mesh(vertices, faces)
        result, stats = restore_mesh(obj, round_only=True)
        self.assertEqual(stats["revolved_edits"], 28)
        self.assertEqual(result.tolist(), [1 if i < 12 else 2 for _, i, _ in faces])
        obj.material[0] = 1
        np.testing.assert_array_equal(restore_mesh(obj, round_only=True)[0], obj.sg)

    def test_nonmanifold_and_winding_conflicts(self):
        vertices = [[0, 0, 0], [1, 0, 0], [0, 1, 0], [0, -1, 0], [0, 0, 1]]
        for faces in ([[0, 1, 2], [1, 0, 3], [0, 1, 4]], [[0, 1, 2], [0, 1, 3]]):
            obj = mesh(vertices, faces, flags=0)
            self.check_idempotent(obj, obj.sg)


if __name__ == "__main__":
    unittest.main()
