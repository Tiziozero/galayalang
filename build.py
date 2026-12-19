#!/usr/bin/python3
"""Build galac, then compile and run gala programs.

  ./build.py                 build galac, compile main.gala, run it
  ./build.py build           build galac, compile main.gala
  ./build.py debug           build galac, compile main.gala with -d, run it
  ./build.py memcheck        like run, but under valgrind
  ./build.py test [filter]   run the test suite (tests/run.py), optionally only
                             tests whose path contains `filter`  (OPUS-5.5)
  ./build.py neg [filter]    only the must-not-compile cases (tests/reject/)  (OPUS-5.5)
  --no-build                 skip the `odin build` step

OPUS-5.5: tests are described in tests/README.md; the old tests/test_*.gala
and tests/neg_*.txt files no longer exist.
"""

import argparse
import os
import shutil
import subprocess
import sys

# ".exe" only on Windows, empty everywhere else.
EXE = ".exe" if os.name == "nt" else ""

GALAC = "./galac" + EXE
MAIN_SRC = "main.gala"
PROGRAM = "program" + EXE
TEST_DIR = "tests"  # OPUS-5.5: TEST_BIN, NEG_SRC, TEST_TIMEOUT, NEG_TIMEOUT and `import glob` removed with the old runners


ABI = "win64" if os.name == "nt" else "sysv"

ENV = os.environ.copy()
if os.name != "nt":
    ENV["LD_LIBRARY_PATH"] = ".:/" + (
        ":" + ENV["LD_LIBRARY_PATH"] if "LD_LIBRARY_PATH" in ENV else ""
    )


class ToolError(Exception):
    """Something outside our control failed (missing tool, bad file, ...)."""


def paint(text, code):
    return f"\033[{code}m{text}\033[0m" if sys.stdout.isatty() else text


def green(t):
    return paint(t, 32)


def red(t):
    return paint(t, 31)


def dim(t):
    return paint(t, 2)


def indent(text, prefix="    "):
    return "\n".join(prefix + line for line in text.rstrip().splitlines())


def as_text(x):
    if x is None:
        return ""
    return x.decode(errors="replace") if isinstance(x, bytes) else x


def describe_os_error(what, e):
    """Turn an OSError into a short, readable message."""
    if isinstance(e, FileNotFoundError):
        return f"{what}: not found"
    if isinstance(e, PermissionError):
        return f"{what}: permission denied"
    return f"{what}: {e}"


def run_captured(cmd, timeout=None):
    """Run cmd; return (returncode, stdout+stderr). returncode is None on timeout.

    Raises ToolError if the command can't be started at all.
    """
    try:
        p = subprocess.run(
            cmd,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            env=ENV,
            timeout=timeout,
        )
    except subprocess.TimeoutExpired as e:
        return None, as_text(e.stdout)
    except OSError as e:
        raise ToolError(describe_os_error(f"can't run {cmd[0]}", e)) from e

    return p.returncode, p.stdout


def remove_file(path):
    """Delete path if it exists. Raises ToolError if it can't be deleted."""
    try:
        os.remove(path)
    except FileNotFoundError:
        pass
    except OSError as e:
        raise ToolError(describe_os_error(f"can't delete {path}", e)) from e


def build_galac():
    try:
        code, out = run_captured(
            ["odin", "build", ".", "-out=galac" + EXE, "-debug"]
        )
    except ToolError as e:
        print(red(f"error: {e}"))
        print("is odin installed and on your PATH?")
        return False

    if code is None:
        print(red("error: odin build timed out"))
        return False

    if out.strip():
        print(out.rstrip())

    print("odin returned", code)
    return code == 0


def compile_gala(src, out, timeout=None, debug=False):
    """Compile src to out. Removes stale binaries before compiling."""
    remove_file(out)

    cmd = [
        GALAC,
        src,
        f"-o:{out}",
        # out,
        # "--abi",
        # ABI,
    ]

    if debug:
        cmd.append("-debug")

    return run_captured(cmd, timeout=timeout)


# ---------- run / memcheck ----------

def run_program():
    if not os.path.exists(PROGRAM):
        print(red(f"error: {PROGRAM} doesn't exist (did the compile produce it?)"))
        return 1

    print("running.", flush=True)

    cmd = ["stdbuf", "-oL"] if shutil.which("stdbuf") else []

    try:
        p = subprocess.Popen(
            cmd + ["./" + PROGRAM],
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            encoding="utf-8",
            errors="replace",
            bufsize=1,
            env=ENV,
        )
    except OSError as e:
        print(red("error: " + describe_os_error("can't start " + PROGRAM, e)))
        return 1

    try:
        for line in p.stdout:
            print(line, end="", flush=True)

        p.stdout.close()
        result = p.wait()
    except KeyboardInterrupt:
        # Don't leave the child running behind us.
        p.terminate()
        try:
            p.wait(timeout=2)
        except subprocess.TimeoutExpired:
            p.kill()
            p.wait()
        raise

    print(f"\nprogram returned {result}")
    return result


def memcheck():
    if not os.path.exists(PROGRAM):
        print(red(f"error: {PROGRAM} doesn't exist (did the compile produce it?)"))
        return 1

    try:
        result = subprocess.run(
            ["valgrind", "--leak-check=full", "./" + PROGRAM],
            env=ENV,
        ).returncode
    except FileNotFoundError:
        print(red("error: valgrind not found (is it installed?)"))
        return 1
    except OSError as e:
        print(red("error: " + describe_os_error("can't run valgrind", e)))
        return 1

    print("memcheck returned", result)
    return result


# ---------- tests ----------  (OPUS-5.5: was positive tests)

# OPUS-5.5: the old runners (tests/test_*.gala and tests/neg_*.txt, with
# judge / run_positive / load_neg_cases / judge_neg / run_negative) are gone:
# those files no longer exist, so `test` and `neg` only ever printed "no tests
# found". The suite lives in tests/run.py (see tests/README.md); these two
# commands now hand over to it.
def run_tests(name_filter, positive=True, negative=True):
    if positive:
        words = [name_filter] if name_filter else []
    else:
        # only the must-not-compile cases, which live under tests/reject/
        words = ["reject/" + name_filter]
    cmd = [sys.executable, os.path.join(TEST_DIR, "run.py"), *words]
    try:
        return subprocess.run(cmd).returncode == 0
    except OSError as e:
        describe_os_error("can't run tests/run.py", e)
        return False


# ---------- main ----------

def main():
    ap = argparse.ArgumentParser(
        description="Build and run gala programs."
    )

    ap.add_argument(
        "command",
        nargs="?",
        default="run",
        choices=["run", "build", "debug", "memcheck", "test", "neg"],
    )

    ap.add_argument(
        "filter",
        nargs="?",
        default="",
        help="for `test`/`neg`: only run cases whose name contains this",
    )

    ap.add_argument(
        "--no-build",
        action="store_true",
        help="skip the `odin build` step",
    )

    args = ap.parse_args()

    if not args.no_build and not build_galac():
        sys.exit(1)

    if args.command == "test":
        sys.exit(0 if run_tests(args.filter) else 1)

    if args.command == "neg":
        sys.exit(
            0 if run_tests(args.filter, positive=False) else 1
        )

    debug = args.command == "debug"

    code, output = compile_gala(
        MAIN_SRC,
        PROGRAM,
        debug=debug,
    )

    if output.strip():
        print(output.rstrip())

    print("compiler returned", code)

    if code is None or code != 0:
        sys.exit(code or 1)

    if args.command == "build":
        return

    try:
        result = (
            memcheck()
            if args.command == "memcheck"
            else run_program()
        )

    except KeyboardInterrupt:
        print("^C - canceling run.")
        return

    if result != 0:
        sys.exit(result)


if __name__ == "__main__":
    try:
        main()
    except ToolError as e:
        print(red(f"error: {e}"))
        if GALAC in str(e):
            print("hint: run without --no-build so galac gets built first")
        sys.exit(1)
    except KeyboardInterrupt:
        print("\n^C")
        sys.exit(130)
