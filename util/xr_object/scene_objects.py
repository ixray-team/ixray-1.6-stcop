"""Resolve static object placements in text Level Editor scene and group parts."""

import re
from collections import defaultdict

import numpy as np

from object_format import require


def placement(fields):
    def vector(key):
        values = np.array(fields.get(key, "").split(","), dtype="f")
        require(values.shape == (3,) and np.isfinite(values).all(), f"Invalid object {key}")
        return values

    # X-Ray setHPB(-rotation.y, -rotation.x, -rotation.z), row vectors.
    sp, sh, sb = np.sin(vector("rotation"))
    cp, ch, cb = np.cos(vector("rotation"))
    cc, cs, xc, ss = ch * cb, ch * sb, sh * cb, sh * sb
    rotation = np.array([[cc - sp * ss, -cp * sb, sp * cs + xc],
                         [sp * xc + cs, cp * cb, ss - sp * cc],
                         [-cp * sh, sp, cp * ch]], dtype="f")
    return fields.get("name", ""), rotation * vector("scale")[:, None], vector("position")


def scene_objects(scene, root):
    require(scene.is_dir() and root.is_dir(), "Expected scene directory and .object library root")
    files = sorted(p for p in scene.iterdir() if re.fullmatch(r"(scene_object|group)\.part\d*", p.name, re.I))
    refs = defaultdict(list)
    for path in files:
        content = path.read_text(encoding="cp1251")
        require("\0" not in content, f"Binary scene part unsupported: {path}")
        for section in re.split(r"(?m)^\s*\[", content):
            if "reference_name" not in section:
                continue
            fields = dict(re.findall(r"(?m)^[ \t]*(\w+)[ \t]*=[ \t]*([^\r\n]*)", section))
            if fields.get("clsid", "").strip() != "2":
                continue
            ref = fields.get("reference_name", "").strip().replace("\\", "/")
            path = (root / (ref + ".object")).resolve()
            require(ref and path.is_relative_to(root), f"Invalid object reference: {ref}")
            refs[path].append(placement(fields))
    require(refs, "No static object references in text scene parts")
    return refs
