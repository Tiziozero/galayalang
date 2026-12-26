#!/usr/bin/env python3
"""Build Gala without Make. Run python build.py --help for commands."""
# // ASTRA-6.2 Share the distribution layout and test entry point with Make.
import argparse
import os
from pathlib import Path
import shutil
import subprocess
import sys

ROOT = Path(__file__).resolve().parent
DIST = ROOT / "dist"
WINDOWS = os.name == "nt"
EXE = ".exe" if WINDOWS else ""
GALAC = "dist/galac" + EXE
PROGRAM = "dist/prog" + EXE


def stage():
    """Refresh the compiler's fallback imports, including removed modules."""
    DIST.mkdir(exist_ok=True)
    target = DIST / "core"
    if target.exists():
        shutil.rmtree(target)
    shutil.copytree(ROOT / "core", target)
    if WINDOWS:
        shutil.copy2(ROOT / "src/lib/raylib.dll", DIST)
    # The LSP runs from its own copy, so galac itself can always be rebuilt.
    try:
        shutil.copy2(DIST / ("galac" + EXE), DIST / ("galac_ls" + EXE))
    except OSError:
        pass  # galac_ls is probably running


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("command", nargs="?", default="run", choices=[
        "compiler", "stage", "clean", "run", "build", "debug", "memcheck", "test", "neg"])
    parser.add_argument("filter", nargs="?", default="", help="test name filter")
    parser.add_argument("--no-build", action="store_true", help="reuse dist/galac")
    args = parser.parse_args()
    os.chdir(ROOT)
    if args.command == "clean":
        for path in (DIST, ROOT / ".gala_build"):
            if path.exists():
                shutil.rmtree(path)
        return 0
    if args.command == "stage":
        stage()
        return 0

    DIST.mkdir(exist_ok=True)
    if not args.no_build:
        subprocess.run([os.getenv("ODIN", "odin"), "build", "src", "-out:" + GALAC, "-debug"], check=True)
    stage()
    if args.command == "compiler":
        return 0
    if args.command in ("test", "neg"):
        word = ("reject/" if args.command == "neg" else "") + args.filter
        cmd = [sys.executable, "tests/run.py", "--galac", GALAC]
        return subprocess.call(cmd + ([word] if word else []))

    cmd = [GALAC, "build", "src/examples/main.gala", "-o:" + PROGRAM]
    if args.command == "debug":
        cmd.append("-debug")
    subprocess.run(cmd, check=True)
    if args.command == "build":
        return 0
    prefix = ["valgrind", "--leak-check=full"] if args.command == "memcheck" else []
    return subprocess.call(prefix + [PROGRAM])


if __name__ == "__main__":
    try:
        sys.exit(main())
    except subprocess.CalledProcessError as exc:
        sys.exit(exc.returncode)
    except OSError as exc:
        sys.exit(str(exc))
