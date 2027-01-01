#!/usr/bin/env python3
"""Makes a relocatable Linux or macOS engine bundle, intended for GitHub Actions.

Copies the engine binaries from <bin> to <out>/bin, adds the third-party
libraries that players do not have, checks that nothing refers to the build
machine and writes a launcher to <out>. Has to run where the engine was built.

Usage: bundle_unix.py <bin> <out> [--symbols <folder>]
"""

import argparse
import os
import re
import shutil
import subprocess
import sys

REQUIRED = ("xrEngine", "xrGame", "xrRender_R4")
# Build-time tools that share the output folder with the engine
EXCLUDED = ("xrReflectTool",)

MACHO_MAGIC = (b"\xcf\xfa\xed\xfe", b"\xca\xfe\xba\xbe")
ELF_MAGIC = b"\x7fELF"

# Libraries every desktop distribution has. Graphics, audio and session
# libraries must match the drivers and services of the player's system.
LINUX_SYSTEM = re.compile(
    r"^(ld-linux.*|linux-vdso|lib(c|m|dl|rt|pthread|resolv|util|gcc_s|stdc\+\+"
    r"|X.*|xcb.*|xkbcommon.*|wayland-.*|GL.*|EGL|vulkan|drm.*|gbm"
    r"|asound|pulse.*|pipewire-.*|udev|dbus-1|systemd))\.so"
)

LINUX_LAUNCHER = """\
#!/bin/sh
# Starts IX-Ray. Extract the archive into the folder of the original game.
cd "$(dirname "$0")" || exit 1

# Microsoft does not allow shipping this file with the engine, so the player gets it from Microsoft.
# Version 10.0.26100.10248; a new URL needs a new hash and a check described in src/xrD3DCompiler/README.md
DLL=bin/d3dcompiler_47.dll
DLL_URL=https://msdl.microsoft.com/download/symbols/d3dcompiler_47.dll/D89C315747f000/d3dcompiler_47.dll
DLL_SHA256=0cf25282b3e88be18e08dde1033ad8ecbd6e238251a0e480cffce0c8e7b5b093

download_dll() {
	if command -v curl >/dev/null 2>&1; then
		curl -fL --connect-timeout 20 -o "$DLL.part" "$DLL_URL" || return 1
	elif command -v wget >/dev/null 2>&1; then
		wget -T 20 -t 2 -O "$DLL.part" "$DLL_URL" || return 1
	else
		echo "Neither curl nor wget is installed." >&2
		return 1
	fi

	if ! echo "$DLL_SHA256  $DLL.part" | sha256sum -c - >/dev/null 2>&1; then
		echo "The downloaded file is damaged or has been replaced (wrong SHA-256)." >&2
		return 1
	fi
	mv -f "$DLL.part" "$DLL"
}

if [ -z "$IXR_D3DCOMPILER_DLL" ] && [ ! -f "$DLL" ]; then
	echo "$DLL is missing, shaders cannot be compiled without it." >&2

	# Started from a file manager there is nobody to ask: download without a question
	ANSWER=y
	if [ -t 0 ]; then
		printf "Download it from Microsoft (msdl.microsoft.com, 4.7 MB)? [y/N] " >&2
		read -r ANSWER
	fi
	case "$ANSWER" in
		[yY]*) download_dll || rm -f "$DLL.part" ;;
	esac

	if [ ! -f "$DLL" ]; then
		echo "Copy the 64-bit d3dcompiler_47.dll from Windows/System32 of a Windows 10 or 11 installation to $PWD/bin." >&2
		exit 1
	fi
fi

# A bundled library with its own RUNPATH ignores RPATH of xrEngine
export LD_LIBRARY_PATH="$PWD/bin:$PWD/bin/runtime-libs${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
# Resolve C++ RTTI against the bundled runtime before libsteam_api.so.
if [ -r bin/runtime-libs/libc++abi.so.1 ] && [ -r bin/runtime-libs/libc++.so.1 ]; then
	export LD_PRELOAD="libc++abi.so.1:libc++.so.1${LD_PRELOAD:+:$LD_PRELOAD}"
fi
exec ./bin/xrEngine "$@"
"""

MACOS_LAUNCHER = """\
#!/bin/sh
# Starts IX-Ray. Extract the archive into the folder of the original game.
cd "$(dirname "$0")" || exit 1
exec ./bin/xrEngine "$@"
"""


def run(*command):
    result = subprocess.run(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    if result.returncode != 0:
        raise RuntimeError(f"{' '.join(command)}\n{result.stdout}")
    return result.stdout


def is_binary(path):
    with open(path, "rb") as file:
        magic = file.read(4)
    return magic == ELF_MAGIC or magic in MACHO_MAGIC


def copy_library(source, target):
    shutil.copyfile(source, target)
    os.chmod(target, 0o755)


def copy_engine(source, target, flat):
    """Copies binaries and the symlinks between them. Returns {copied file: original file}."""
    copied = {}
    links = []

    for folder, _, names in os.walk(source):
        relative = "." if flat else os.path.relpath(folder, source)
        out_folder = os.path.normpath(os.path.join(target, relative))

        for name in sorted(names):
            path = os.path.join(folder, name)
            if name in EXCLUDED or not os.path.exists(path) or not is_binary(path):
                continue

            os.makedirs(out_folder, exist_ok=True)
            out_path = os.path.join(out_folder, name)

            if os.path.islink(path) and os.path.dirname(os.readlink(path)) == "":
                links.append((os.readlink(path), out_path))
            else:
                copy_library(path, out_path)
                copied[out_path] = path

    for link, out_path in links:
        if not os.path.lexists(out_path):
            os.symlink(link, out_path)

    return copied


def check_required(folder, extension):
    for name in REQUIRED:
        candidates = (name, f"{name}.{extension}", f"lib{name}.{extension}")
        if not any(os.path.isfile(os.path.join(folder, candidate)) for candidate in candidates):
            raise RuntimeError(f"{name} not found in {folder}")


# Linux


def bundled_names(folder):
    return {name for _, _, names in os.walk(folder) for name in names}


def bundle_linux(folder, copied):
    libraries = os.path.join(folder, "runtime-libs")
    queue = list(copied)
    known = bundled_names(folder)
    missing = set()

    while queue:
        path = queue.pop()
        for line in run("ldd", path).splitlines():
            match = re.match(r"\s*(\S+) => (not found|/\S+)", line)
            if not match:
                continue

            # Libraries of the bundle find each other through RPATH of xrEngine
            name, location = match.groups()
            if name in known or LINUX_SYSTEM.match(name):
                continue

            if location == "not found":
                missing.add(f"{name} (needed by {os.path.basename(path)})")
                continue

            print(f"Bundling {location}")
            target = os.path.join(libraries, name)
            os.makedirs(libraries, exist_ok=True)
            copy_library(location, target)
            known.add(name)
            queue.append(target)

    if missing:
        raise RuntimeError("libraries not found: " + ", ".join(sorted(missing)))


def split_symbols(files, folder):
    """Moves debug info out of the binaries, function names for crash stacks stay."""
    os.makedirs(folder, exist_ok=True)
    for path in files:
        symbols = os.path.join(folder, os.path.basename(path) + ".debug")
        run("objcopy", "--only-keep-debug", path, symbols)
        run("objcopy", "--strip-debug", f"--add-gnu-debuglink={symbols}", path)


# macOS


def is_macos_system(path):
    return path.startswith(("/usr/lib/", "/System/"))


def macho_id(path):
    lines = run("otool", "-D", path).splitlines()
    return lines[1].strip() if len(lines) > 1 else None


def macho_dependencies(path):
    own_id = macho_id(path)
    # Universal binaries have a header line per architecture, only dependencies are indented
    lines = [line for line in run("otool", "-L", path).splitlines() if line[:1].isspace()]
    names = [line.strip().split(" (compatibility", 1)[0] for line in lines]
    return [name for name in dict.fromkeys(names) if name != own_id]


def macho_rpaths(path):
    return re.findall(r"cmd LC_RPATH\n.*\n\s*path (.*) \(offset", run("otool", "-l", path))


def resolve_macos(name, original, rpaths):
    """Finds the file that a load command of the original binary refers to."""
    here = os.path.dirname(os.path.realpath(original))

    def expand(path):
        return path.replace("@loader_path", here).replace("@executable_path", here)

    if name.startswith("@rpath/"):
        candidates = [os.path.join(expand(rpath), name[len("@rpath/"):]) for rpath in rpaths]
    else:
        candidates = [expand(name)]

    # Dependencies of Homebrew libraries are often next to them
    candidates.append(os.path.join(here, os.path.basename(name)))
    return next((path for path in candidates if os.path.isfile(path)), None)


def bundle_macos(folder, copied):
    originals = dict(copied)
    queue = list(copied)
    missing = set()

    while queue:
        path = queue.pop()
        rpaths = macho_rpaths(path)
        changes = []

        for name in macho_dependencies(path):
            if is_macos_system(name):
                continue

            base = os.path.basename(name)
            target = os.path.join(folder, base)
            if not os.path.exists(target):
                source = resolve_macos(name, originals[path], rpaths)
                if source is None:
                    missing.add(f"{name} (needed by {os.path.basename(path)})")
                    continue

                print(f"Bundling {source}")
                copy_library(source, target)
                originals[target] = source
                queue.append(target)

            if name != f"@rpath/{base}":
                changes += ["-change", name, f"@rpath/{base}"]

        for rpath in dict.fromkeys(rpaths):
            if rpath != "@loader_path":
                changes += ["-delete_rpath", rpath]
        if "@loader_path" not in rpaths:
            changes += ["-add_rpath", "@loader_path"]
        if macho_id(path):
            changes += ["-id", f"@rpath/{os.path.basename(path)}"]

        if changes:
            run("install_name_tool", *changes, path)

    if missing:
        raise RuntimeError("libraries not found: " + ", ".join(sorted(missing)))

    for path in originals:
        # Editing load commands invalidates the signature, arm64 refuses to load such files
        run("codesign", "--force", "--sign", "-", path)

        for name in macho_dependencies(path):
            if not is_macos_system(name) and not name.startswith("@rpath/"):
                raise RuntimeError(f"{path} still depends on {name}")


def main():
    parser = argparse.ArgumentParser(description="Makes a relocatable Linux or macOS engine bundle")
    parser.add_argument("bin", help="folder with built binaries")
    parser.add_argument("out", help="folder for the bundle, must not exist")
    parser.add_argument("--symbols", help="move debug info of the engine to this folder (Linux)")
    args = parser.parse_args()

    is_macos = sys.platform == "darwin"
    folder = os.path.join(args.out, "bin")

    try:
        os.makedirs(folder)
        copied = copy_engine(args.bin, folder, flat=is_macos)
        check_required(folder, "dylib" if is_macos else "so")

        if is_macos:
            bundle_macos(folder, copied)
            launcher, text = "ixray.command", MACOS_LAUNCHER
        else:
            bundle_linux(folder, copied)
            if args.symbols:
                split_symbols([path for path in copied if os.path.dirname(path) == folder], args.symbols)
            launcher, text = "ixray.sh", LINUX_LAUNCHER

        launcher = os.path.join(args.out, launcher)
        with open(launcher, "w", encoding="utf-8", newline="\n") as file:
            file.write(text)
        os.chmod(launcher, 0o755)
    except (OSError, RuntimeError) as error:
        print(f"ERROR: {error}", file=sys.stderr)
        return 1

    return 0


if __name__ == "__main__":
    sys.exit(main())
