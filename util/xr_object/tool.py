"""Audit static IX-Ray .object files and prepare reviewed edits in a new folder."""

import argparse
import csv
import json
import os
import sys
import tempfile
from collections import Counter
from contextlib import contextmanager
from pathlib import Path

from audit import components, describe_faces, inspect_mesh
from edits import apply_plan, digest, index
from object_format import ObjectFile, require
from smoothing import restore_object
from topology import repair_object


def save_json(path, value):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(value, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")


@contextmanager
def new_folder(path):
    target = path.resolve()
    require(not os.path.lexists(path) and not target.exists(), f"Output already exists: {path}")
    target.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=target.parent, prefix=".xr-object-") as temp:
        prepared = Path(temp) / "output"
        prepared.mkdir()
        yield prepared
        require(not os.path.lexists(target), f"Output already exists: {target}")
        prepared.rename(target)


def write_copy(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("xb") as stream:
        stream.write(data)
    require(path.read_bytes() == data, f"Copy verification failed: {path}")


def inputs(args):
    source = args.source.resolve(strict=True)
    if source.is_file():
        require(source.suffix.lower() == ".object", "Expected an .object file")
        return source.parent, [source]
    require(source.is_dir(), "Expected an input directory")
    require(not args.out.resolve().is_relative_to(source), "Place output outside the source tree")
    skip = {name.casefold() for name in args.exclude}
    files = []
    for root, dirs, names in os.walk(source, onerror=raise_error):
        base = Path(root)
        dirs[:] = [d for d in dirs if d.casefold() not in skip and
                   (base / d).resolve() == base / d] if args.recursive else []
        for name in names:
            path = base / name
            if path.suffix.lower() == ".object" and not path.is_symlink():
                files.append(path)
    require(files, "No .object files found")
    return source, sorted(files)


def raise_error(error):
    raise error


def audit_file(path, relative, folder, writer, islands, args):
    data = path.read_bytes()
    obj = ObjectFile(data)
    require(obj.encode() == data, "Binary round-trip mismatch")
    if args.copies:
        write_copy(folder / "copies" / relative, data)
    rows = []
    plan = {"sha256": digest(data), "meshes": []}
    for number, mesh in obj.meshes.items():
        def emit(*fields):
            writer.writerow((relative.as_posix(), number, mesh.name, *fields))

        findings = inspect_mesh(mesh, emit, args.edges)
        for row in components(mesh):
            islands.writerow((relative.as_posix(), number, mesh.name, *row))
        rows.append(dict(id=number, name=mesh.name, vertices=len(mesh.vertices),
                         faces=len(mesh.faces), flags=mesh.flags, has_sg=mesh.sg is not None,
                         groups={k: len(v) for k, v in mesh.groups.items()}, findings=findings))
        plan["meshes"].append(dict(id=number, name=mesh.name, operations=[]))
    save_json(folder / "plans" / relative.with_suffix(".json"), plan)
    return dict(file=relative.as_posix(), sha256=plan["sha256"], surfaces=obj.surfaces, meshes=rows)


def audit(args):
    root, files = inputs(args)
    reports, errors = [], []
    totals = Counter()
    with new_folder(args.out) as folder:
        with (folder / "issues.csv").open("w", encoding="utf-8-sig", newline="") as stream, \
                (folder / "components.csv").open("w", encoding="utf-8-sig", newline="") as parts:
            writer = csv.writer(stream, delimiter=";")
            islands = csv.writer(parts, delimiter=";")
            islands.writerow(("file", "mesh_id", "mesh", "first_face", "faces",
                              "min_x", "min_y", "min_z", "max_x", "max_y", "max_z"))
            writer.writerow(("file", "mesh_id", "mesh", "issue", "face", "surface",
                             "other_face", "other_surface", "x", "y", "z"))
            for path in files:
                relative = path.relative_to(root)
                try:
                    report = audit_file(path, relative, folder, writer, islands, args)
                except ValueError as error:
                    errors.append(dict(file=relative.as_posix(), error=str(error)))
                    print(f"{relative}: {error}", file=sys.stderr)
                    continue
                reports.append(report)
                for mesh in report["meshes"]:
                    totals.update(mesh["findings"])
                    totals.update(meshes=1, faces=mesh["faces"], vertices=mesh["vertices"])
        summary = dict(files=len(reports), errors=len(errors), **totals)
        save_json(folder / "report.json", dict(summary=summary, errors=errors, objects=reports))
    print(json.dumps(summary))
    return 1 if errors else 0


def unique_fields(pairs):
    result = dict(pairs)
    require(len(result) == len(pairs), "Duplicate JSON key")
    return result


def inspect(args):
    data = args.source.read_bytes()
    obj = ObjectFile(data)
    mesh = obj.meshes[index(args.mesh, len(obj.meshes))]
    faces = [index(i, len(mesh.faces)) for i in args.faces]
    print(json.dumps(dict(sha256=digest(data), id=args.mesh, name=mesh.name,
                          faces=describe_faces(mesh, faces)), indent=2, ensure_ascii=False))
    return 0


def patch(args):
    require(args.source.suffix.lower() == ".object", "Expected one .object file")
    plan = json.loads(args.plan.read_text(encoding="utf-8-sig"), object_pairs_hook=unique_fields)
    result, changes = apply_plan(args.source.read_bytes(), plan)
    report = dict(file=args.source.name, before=plan["sha256"], after=digest(result), changes=changes)
    if args.out:
        with new_folder(args.out) as folder:
            write_copy(folder / args.source.name, result)
            save_json(folder / "changes.json", report)
            save_json(folder / "plan.json", plan)
    print("Saved copy" if args.out else "Dry run only")
    print(json.dumps(report, indent=2, ensure_ascii=False))
    return 0


def smooth(args):
    require(30 <= args.sharp_angle <= 90, "Sharp angle must be in [30, 90]")
    require(args.mesh is None or args.source.is_file(), "--mesh needs a single file")
    root, files = inputs(args)
    totals, reports = Counter(), []
    with new_folder(args.out) as folder:
        with (folder / "edges.csv").open("w", encoding="utf-8-sig", newline="") as stream:
            writer = csv.writer(stream, delimiter=";")
            writer.writerow(("file", "mesh_id", "mesh", "face", "other_face", "kind",
                             "angle", "was_hard_a", "was_hard_b"))
            for path in files:
                relative = path.relative_to(root)
                data = path.read_bytes()

                def emit(*values):
                    writer.writerow((relative.as_posix(), *values))

                try:
                    result, meshes = restore_object(data, args.sharp_angle, emit, args.mesh, round_only=args.round_only)
                except ValueError as error:
                    raise ValueError(f"{relative}: {error}") from error
                if not args.preview:
                    write_copy(folder / "objects" / relative, result)
                reports.append(dict(file=relative.as_posix(), before=digest(data),
                                    after=digest(result), meshes=meshes))
                totals.update(files=1, changed_files=int(result != data), meshes=len(meshes))
                for row in meshes:
                    totals.update(row["stats"])
        save_json(folder / "smoothing.json", dict(preview=args.preview, round_only=args.round_only, sharp_angle=args.sharp_angle,
                                                  summary=totals, objects=reports))
    print(json.dumps(totals))
    return 0


def topology(args):
    require(args.mesh is None or args.source.is_file(), "--mesh needs a single file")
    root, files = inputs(args)
    totals, reports = Counter(), []
    with new_folder(args.out) as folder:
        for path in files:
            relative = path.relative_to(root)
            data = path.read_bytes()
            try:
                if args.mode == "topology":
                    result, meshes = repair_object(data, args.mesh, args.refine)
                    aliases = []
                else:
                    from finish import finish_object
                    result, meshes, aliases = finish_object(data, args.mode, args.mesh)
            except ValueError as error:
                raise ValueError(f"{relative}: {error}") from error
            if not args.preview:
                write_copy(folder / "objects" / relative, result)
            reports.append(dict(file=relative.as_posix(), before=digest(data),
                                after=digest(result), meshes=meshes, equivalent_surfaces=aliases))
            totals.update(files=1, changed_files=int(result != data), meshes=len(meshes))
            for row in meshes:
                totals.update(row["stats"])
        save_json(folder / "topology.json", dict(mode=args.mode, preview=args.preview, refine=args.refine,
                                                 summary=totals, objects=reports))
    print(json.dumps(totals))
    return 0


def compiler_edges(args):
    from compiler_edges import report
    with new_folder(args.out) as folder:
        stats = report(args.source, args.errors, folder / "edges.csv")
        save_json(folder / "summary.json", stats)
    print(json.dumps(stats))
    return 0


def vertex_light(args):
    from vertex_light import report
    require(not args.out.resolve().is_relative_to(args.source.resolve()), "Place output outside the level")
    objects = placements = None
    if args.scene:
        from scene_objects import scene_objects
        require(args.objects, "--scene needs --objects pointing to the object library")
        root = args.objects.resolve()
        require(not args.out.resolve().is_relative_to(root) and not args.out.resolve().is_relative_to(args.scene.resolve()),
                "Place output outside the source tree")
        placements = scene_objects(args.scene, root)
        objects = root, sorted(placements)
    elif args.objects:
        objects = inputs(argparse.Namespace(source=args.objects, out=args.out, recursive=True, exclude=[]))
    with new_folder(args.out) as folder:
        stats = report(args.source, folder, objects, args.max_hemi, args.min_area, args.rays, placements)
        save_json(folder / "summary.json", stats)
    print(json.dumps(stats))
    return int(bool(stats.get("objects", {}).get("errors")))


def stitch(args):
    import stitch as stitching
    for path in (args.objects, args.scene):
        require(not args.out.resolve().is_relative_to(path.resolve()), "Place output outside sources")
    with new_folder(args.out) as folder:
        count = stitching.run(args, folder)
    print(json.dumps({"changed": count}))
    return 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    commands = parser.add_subparsers(required=True)
    seams = commands.add_parser("stitch", help="Split boundary T-junctions and align reviewed scene edges")
    seams.add_argument("source", type=Path)
    seams.add_argument("--scene", type=Path, required=True)
    seams.add_argument("--objects", type=Path, required=True)
    seams.add_argument("--out", type=Path, required=True)
    seams.add_argument("--distance", type=float, default=.03)
    seams.add_argument("--plan", type=Path)
    seams.add_argument("--allow-cutout", action="store_true", help="Include alpha-tested surfaces in reviewed alignment")
    seams.add_argument("--preview", action="store_true")
    seams.add_argument("--recursive", action="store_true")
    seams.set_defaults(run=stitch)
    lighting = commands.add_parser("vertex-light", help="Find exposed faces with dark vertex lighting")
    lighting.add_argument("source", type=Path, help="Directory with level and level.geom")
    lighting.add_argument("--objects", type=Path, help="Match static faces to source .object files recursively")
    lighting.add_argument("--scene", type=Path, help="Resolve text Level Editor parts relative to --objects")
    lighting.add_argument("--max-hemi", type=int, default=8, help="Maximum HEMI at all three corners (0..255)")
    lighting.add_argument("--min-area", type=float, default=0, help="Minimum triangle area in square metres")
    lighting.add_argument("--rays", type=int, default=32, help="Sky directions per sample (8..256)")
    lighting.add_argument("--out", type=Path, required=True)
    lighting.set_defaults(run=vertex_light)
    edges = commands.add_parser("compiler-edges", help="Map build errors to exported static faces")
    edges.add_argument("source", type=Path, help="Current build.prj")
    edges.add_argument("--errors", type=Path, required=True, help="Matching build_*.err")
    edges.add_argument("--out", type=Path, required=True)
    edges.set_defaults(run=compiler_edges)
    scan = commands.add_parser("audit", help="Check files, export a report and empty edit plans")
    scan.add_argument("source", type=Path)
    scan.add_argument("--out", type=Path, required=True, help="New report directory")
    scan.add_argument("--recursive", action="store_true")
    scan.add_argument("--exclude", action="append", default=[], metavar="DIR",
                      help="Skip a subdirectory by name, repeatable")
    scan.add_argument("--edges", action="store_true", help="Include detailed edge warnings in CSV")
    scan.add_argument("--copies", action="store_true", help="Also save verified identical files")
    scan.set_defaults(run=audit)
    show = commands.add_parser("inspect", help="Print coordinates, UVs and adjacent faces")
    show.add_argument("source", type=Path)
    show.add_argument("--mesh", type=int, required=True)
    show.add_argument("--faces", type=int, nargs="+", required=True)
    show.set_defaults(run=inspect)
    edit = commands.add_parser("patch", help="Preview a plan or save a modified copy")
    edit.add_argument("source", type=Path)
    edit.add_argument("--plan", type=Path, required=True)
    edit.add_argument("--out", type=Path, help="New directory, dry run if omitted")
    edit.set_defaults(run=patch)
    repair = commands.add_parser("smooth", help="Restore Edges smoothing on copies of static meshes")
    topo = commands.add_parser("topology", help="Repair connectivity on verified static mesh copies")
    stages = topo.add_mutually_exclusive_group()
    stages.add_argument("--mode", choices=("topology", "normals", "point-uv", "dissolve", "overlaps", "joints", "partial"), default="topology")
    stages.add_argument("--refine", action="store_true",
                      help="Repair T-junctions and slivers on previously cleaned meshes")
    topo.set_defaults(run=topology)
    for command in (repair, topo):
        command.add_argument("source", type=Path)
        command.add_argument("--out", type=Path, required=True, help="New output directory")
        command.add_argument("--recursive", action="store_true")
        command.add_argument("--exclude", action="append", default=[], metavar="DIR")
        command.add_argument("--mesh", type=int, help="Only process one mesh ID in an input file")
        command.add_argument("--preview", action="store_true", help="Only save reports and hashes")
    repair.add_argument("--sharp-angle", type=float, default=60, help="Sharp cutoff outside fitted profiles")
    repair.add_argument("--round-only", action="store_true", help="Only soften fitted circular sides and cones")
    repair.set_defaults(run=smooth)
    args = parser.parse_args()
    try:
        return args.run(args)
    except (OSError, ValueError, OverflowError) as error:
        parser.error(str(error))


if __name__ == "__main__":
    sys.exit(main())
