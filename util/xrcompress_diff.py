#!/usr/bin/env python3
"""Lightweight replacement for `xrCompress -diff`, intended for GitHub Actions.

Copies every file of <new> that is missing from <old> or has different content
into <out>. Produces the same tree as xrCompress.exe: paths are lowercased and
.xrignore from the working directory is honoured. Packing and unpacking of .db
archives is not implemented, use xrCompress for that.

Usage: xrcompress_diff.py -diff <new> <old> -out <out>
"""

import argparse
import os
import shutil
import string
import sys

IGNORE_FILE = ".xrignore"
CHUNK_SIZE = 1024 * 1024
# The engine lowercases ASCII only
TO_LOWER = str.maketrans(string.ascii_uppercase, string.ascii_lowercase)


def load_ignore_list():
    """Same rules as CLocatorAPI::ParseIgnoreList."""
    if not os.path.isfile(IGNORE_FILE):
        return []

    with open(IGNORE_FILE, encoding="utf-8") as file:
        lines = file.read().split("\n")

    # The engine measures the length in bytes
    return [line for line in lines if not line.startswith("#") and len(line.encode("utf-8")) >= 3]


def scan(root, ignore_list):
    """Returns {lowercased relative path: real path} for every file in root."""
    files = {}

    def is_ignored(path):
        return any(pattern in path for pattern in ignore_list)

    def walk(directory, prefix):
        with os.scandir(directory) as entries:
            for entry in entries:
                path = f"{directory}/{entry.name}"
                name = prefix + entry.name.translate(TO_LOWER)

                if entry.is_dir():
                    if not is_ignored(path + "/"):
                        walk(path, name + "/")
                    continue

                if is_ignored(path):
                    continue

                # xrCompress mounts archives and compares their content
                if os.path.splitext(name)[1].startswith((".db", ".xdb")):
                    raise RuntimeError(f"archives are not supported: {path}")

                if name in files:
                    raise RuntimeError(f"names differ only by case: {files[name]}, {path}")

                files[name] = path

    root = root.replace("\\", "/").rstrip("/")
    if not os.path.isdir(root):
        raise RuntimeError(f"folder not found: {root}")

    walk(root, "")
    return files


def is_equal(left, right):
    if os.path.getsize(left) != os.path.getsize(right):
        return False

    with open(left, "rb") as left_file, open(right, "rb") as right_file:
        while True:
            chunk = left_file.read(CHUNK_SIZE)
            if chunk != right_file.read(CHUNK_SIZE):
                return False
            if not chunk:
                return True


def make_diff(new_folder, old_folder, out_folder):
    ignore_list = load_ignore_list()
    new_files = scan(new_folder, ignore_list)
    old_files = scan(old_folder, ignore_list)

    os.makedirs(out_folder, exist_ok=True)

    added = changed = 0
    for name, path in sorted(new_files.items()):
        old_path = old_files.get(name)
        if old_path is None:
            added += 1
        elif not is_equal(path, old_path):
            changed += 1
        else:
            continue

        target = os.path.join(out_folder, name)
        os.makedirs(os.path.dirname(target), exist_ok=True)
        shutil.copyfile(path, target)

    skipped = len(new_files) - added - changed
    print(f"{new_folder} -> {out_folder}: {added} added, {changed} changed, {skipped} skipped")


def main():
    parser = argparse.ArgumentParser(description="Lightweight replacement for `xrCompress -diff`")
    parser.add_argument("-diff", nargs=2, required=True, metavar=("NEW", "OLD"), help="folders to compare")
    parser.add_argument("-out", required=True, help="folder for new and changed files")
    args = parser.parse_args()

    try:
        make_diff(args.diff[0], args.diff[1], args.out)
    except (OSError, RuntimeError) as error:
        print(f"ERROR: {error}", file=sys.stderr)
        return 1

    return 0


if __name__ == "__main__":
    sys.exit(main())
