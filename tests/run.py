#!/usr/bin/env python3
# CLAUDE OPUS 5.5: new file.
"""Gala test runner.

    python tests/run.py                 run every test
    python tests/run.py strings map     only tests whose path contains a word
    python tests/run.py --list          show the tests without running them
    python tests/run.py --galac PATH    use another compiler (default: dist/galac)

Run it from anywhere; the compiler always runs from the repository root, so
imports such as "core/fmt.gala" and "tests/support/check.gala" resolve the
same way they do for your own programs.

All .gala files under tests/ are cases except support/ and _ helpers.
The runner also executes check_*.py scripts with the compiler path. Comment lines starting with one
of these words tell the runner what to expect:

    // error: text       the program must NOT compile, and the compiler's
                         message must contain this text (any case). Repeat
                         the line to require several pieces of text.
    // exit: 3           the program must exit with this code (default 0).
    // output: text      stdout must contain this line. Several output lines
                         must appear in the same order.
    // cross: off        skip the check for the other target (see below).
    // flags: -l:x.a     extra compiler arguments for the native build.
    // flags-linux: ...  the same, only when running on Linux
    // flags-windows: .. the same, only when running on Windows
    // todo: reason      a known gap: a failure is reported as TODO and does
                         not fail the run. When it starts passing, the runner
                         tells you to delete the line.

Several programs in one file: a line "//--- name" starts a new case. Code
above the first such line is shared by every case. This keeps a family of
small negative tests in one file:

    fn twice(n: i64): i64 { return n * 2 }

    //--- parameter_named_like_a_function
    // error: shadowing isn't allowed
    fn bad(twice: i64): i64 { return twice }

    //--- local_named_like_a_function
    // error: shadowing isn't allowed
    fn main(): i32 { twice := 1; return 0 }

Every case is also compiled for the other target with -emit-c (Windows when
you run on Linux, Linux when you run on Windows), so code that only breaks on
one platform, such as a name that collides with a Windows-only C function,
is caught on either machine. Negative cases must be rejected on both targets.
"""

import argparse
import concurrent.futures
import os
import re
import shutil
import subprocess
import sys
import tempfile
from dataclasses import dataclass, field
from pathlib import Path

TESTS_DIR = Path(__file__).resolve().parent
ROOT = TESTS_DIR.parent
ON_WINDOWS = os.name == "nt"
EXE = ".exe" if ON_WINDOWS else ""
HOST_TARGET = "windows" if ON_WINDOWS else "linux"
CROSS_TARGET = "linux" if ON_WINDOWS else "windows"

COMPILE_TIMEOUT = 60
RUN_TIMEOUT = 20

DIRECTIVE = re.compile(r"^\s*//\s*(error|exit|output|cross|todo|flags|flags-linux|flags-windows)\s*:\s*(.*?)\s*$")
CASE_MARK = re.compile(r"^//---\s*(\S.*?)\s*$")


@dataclass
class Case:
    name: str              # shown in reports, e.g. reject/shadowing.gala:loop_index
    source: str            # the program text
    stem: str = "case"     # file name used when compiling, unique per run
    errors: list = field(default_factory=list)
    outputs: list = field(default_factory=list)
    exit_code: int = 0
    cross: bool = True
    todo: str = ""
    flags: list = field(default_factory=list)

    @property
    def negative(self):
        return bool(self.errors)


@dataclass
class Result:
    case: Case
    passed: bool
    detail: str = ""


# ---------------------------------------------------------------- discovery

def is_helper(path):
    # // ASTRA-6.2 Apply the same discovery rules at every depth.
    return path.relative_to(TESTS_DIR).parts[0] == "support" or path.name.startswith("_")


def parse_case(name, text):
    case = Case(name=name, source=text)
    for line in text.splitlines():
        m = DIRECTIVE.match(line)
        if not m:
            continue
        key, value = m.groups()
        if key == "error":
            case.errors.append(value)
        elif key == "output":
            case.outputs.append(value)
        elif key == "exit":
            case.exit_code = int(value)
        elif key == "cross":
            case.cross = value.lower() not in ("off", "no", "false")
        elif key == "todo":
            case.todo = value or "known gap"
        elif key == "flags" or key == "flags-" + HOST_TARGET:
            case.flags.extend(value.split())
    return case


def split_cases(path):
    """One Case per file, or one per //--- section."""
    text = path.read_text(encoding="utf-8")
    rel = path.relative_to(TESTS_DIR).as_posix()
    lines = text.splitlines(keepends=True)

    marks = [i for i, line in enumerate(lines) if CASE_MARK.match(line)]
    if not marks:
        return [parse_case(rel, text)]

    shared = "".join(lines[:marks[0]])
    cases = []
    for n, start in enumerate(marks):
        end = marks[n + 1] if n + 1 < len(marks) else len(lines)
        label = CASE_MARK.match(lines[start]).group(1)
        # Keep line numbers close to the file's by padding with blank lines,
        # so compiler messages point near the right place.
        gap = "\n" * (start - marks[0] + 1)
        body = "".join(lines[start + 1:end])
        cases.append(parse_case(f"{rel}:{label}", shared + gap + body))
    return cases


def discover(words):
    cases = []
    for path in sorted(TESTS_DIR.rglob("*.gala")):
        if is_helper(path):
            continue
        for case in split_cases(path):
            if words and not any(w in case.name for w in words):
                continue
            cases.append(case)
    return cases


# ---------------------------------------------------------------- running

def run(cmd, cwd, timeout):
    """(exit code or None on timeout, combined output, stdout)."""
    try:
        p = subprocess.run(cmd, cwd=cwd, capture_output=True, timeout=timeout)
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or b"") + (e.stderr or b"")
        return None, out.decode(errors="replace"), ""
    except OSError as e:
        return -1, f"could not start {cmd[0]}: {e}", ""
    out = p.stdout.decode(errors="replace")
    err = p.stderr.decode(errors="replace")
    return p.returncode, out + err, out


def write_source(case, work):
    # galac writes its intermediate C file to .gala_build in the directory it
    # runs from, named after the source file, so every case gets its own name.
    src = work / (case.stem + ".gala")
    src.write_text(case.source, encoding="utf-8")
    return src


def remove_intermediate_files(case):
    build = ROOT / ".gala_build"
    for leftover in list(build.glob(case.stem + ".c")) + list(build.glob(case.stem + ".gala.*.c")):
        try:
            leftover.unlink()
        except OSError:
            pass


def compile_case(galac, src, out, target, emit_c, flags=()):
    # OPUS-5.6: galac needs the `build` command now
    cmd = [str(galac), "build", str(src), f"-o:{out}", f"-target:{target}", *flags]
    if emit_c:
        cmd.append("-emit-c")
    return run(cmd, ROOT, COMPILE_TIMEOUT)


def missing_text(log, wanted):
    low = log.lower()
    return [w for w in wanted if w.lower() not in low]


def check_negative(case, galac, work, target):
    code, log, _ = compile_case(galac, write_source(case, work), work / (case.stem + ".c"), target, True)
    if code is None:
        return f"[{target}] compiler timed out"
    if code == 0:
        return f"[{target}] compiled, but it should have been rejected"
    if code != 1:
        return f"[{target}] compiler crashed (exit {code})\n{log}"
    missing = missing_text(log, case.errors)
    if missing:
        return f"[{target}] rejected, but the message lacks {missing!r}\n{log}"
    return ""


def check_positive(case, galac, work):
    src = write_source(case, work)
    exe = work / (case.stem + EXE)
    code, log, _ = compile_case(galac, src, exe, HOST_TARGET, False, case.flags)
    remove_intermediate_files(case)
    if code != 0:
        return f"[{HOST_TARGET}] compile failed (exit {code})\n{log}"
    if not exe.exists():
        return f"[{HOST_TARGET}] compiler reported success but made no program"

    # // ASTRA-6.2 Resolve the bundled Raylib when running from a temporary folder.
    env = os.environ.copy()
    search = "PATH" if ON_WINDOWS else "LD_LIBRARY_PATH"
    env[search] = os.pathsep.join(filter(None, [str(ROOT / "src/lib"), env.get(search)]))
    try:
        p = subprocess.run([str(exe)], cwd=work, capture_output=True, timeout=RUN_TIMEOUT, env=env)
    except subprocess.TimeoutExpired:
        return f"program timed out after {RUN_TIMEOUT}s"
    stdout = p.stdout.decode(errors="replace")
    both = stdout + p.stderr.decode(errors="replace")
    if p.returncode != case.exit_code:
        return f"program exited with {p.returncode}, expected {case.exit_code}\n{both}"

    lines = [line.rstrip() for line in stdout.splitlines()]
    at = 0
    for want in case.outputs:
        while at < len(lines) and lines[at] != want:
            at += 1
        if at == len(lines):
            return f"stdout lacks the line {want!r} (in order)\n{both}"
        at += 1

    if case.cross:
        code, log, _ = compile_case(galac, src, work / (case.stem + "_cross.c"), CROSS_TARGET, True)
        if code != 0:
            return f"[{CROSS_TARGET}] -emit-c failed (exit {code})\n{log}"
    return ""


def run_case(case, galac, scratch):
    work = Path(tempfile.mkdtemp(prefix="case_", dir=scratch))
    try:
        if case.negative:
            problem = check_negative(case, galac, work, HOST_TARGET)
            if not problem and case.cross:
                problem = check_negative(case, galac, work, CROSS_TARGET)
        else:
            problem = check_positive(case, galac, work)
    finally:
        shutil.rmtree(work, ignore_errors=True)
    return Result(case, not problem, problem)


# ---------------------------------------------------------------- reporting

def paint(text, code):
    return f"\033[{code}m{text}\033[0m" if sys.stdout.isatty() else text


def indent(text):
    return "\n".join("      " + line for line in text.rstrip().splitlines())


def main():
    ap = argparse.ArgumentParser(description="Run the Gala tests.")
    ap.add_argument("words", nargs="*", help="only run tests whose name contains one of these")
    ap.add_argument("--galac", default=str(ROOT / "dist" / ("galac" + EXE)), help="compiler to test")
    ap.add_argument("--list", action="store_true", help="list the tests and exit")
    ap.add_argument("-j", "--jobs", type=int, default=os.cpu_count() or 2)
    args = ap.parse_args()

    # // ASTRA-6.2 Include recovery and future Python checks in the same run.
    checks = [p for p in sorted(TESTS_DIR.rglob("check_*.py"))
              if not is_helper(p) and (not args.words or
                  any(w in p.relative_to(TESTS_DIR).as_posix() for w in args.words))]
    cases = discover(args.words)
    for number, case in enumerate(cases):
        case.stem = f"gala_test_{number}"
    if args.list:
        for c in cases:
            kind = "reject" if c.negative else "run"
            print(f"{kind:6} {c.name}" + (f"   (todo: {c.todo})" if c.todo else ""))
        for path in checks:
            print("check ", path.relative_to(TESTS_DIR).as_posix())
        return 0
    if not cases and not checks:
        print("no tests matched")
        return 1

    galac = Path(args.galac).resolve()
    if not galac.is_file():
        print(f"compiler not found: {galac}")
        return 1

    failed, todo, fixed = [], [], []
    scratch = Path(tempfile.mkdtemp(prefix="gala_tests_"))
    try:
        with concurrent.futures.ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
            jobs = [pool.submit(run_case, c, galac, scratch) for c in cases]
            for job in jobs:
                r = job.result()
                c = r.case
                if c.todo and not r.passed:
                    todo.append(r)
                    print(f"{paint('todo', 33)} {c.name}  ({c.todo})")
                elif c.todo:
                    fixed.append(r)
                    print(f"{paint('ok', 32)}   {c.name}  (now passes: remove its todo line)")
                elif r.passed:
                    print(f"{paint('ok', 32)}   {c.name}")
                else:
                    failed.append(r)
                    print(f"{paint('FAIL', 31)} {c.name}\n{indent(r.detail)}")
    finally:
        shutil.rmtree(scratch, ignore_errors=True)

    # // ASTRA-6.2 Run all checks even after a Gala failure and propagate either failure.
    failures = [r.case.name for r in failed]
    for path in checks:
        name = path.relative_to(TESTS_DIR).as_posix()
        code, log, _ = run([sys.executable, "-E", str(path), str(galac)], ROOT, 300)
        if code != 0:
            failures.append(name)
            print(f"FAIL {name} (exit {code})\n{indent(log)}")
        else:
            print(f"ok   {name}")

    total = len(cases) + len(checks)
    passed = total - len(failures) - len(todo)
    summary = f"\n{passed}/{total} passed"
    if todo:
        summary += f", {len(todo)} todo"
    if failures:
        summary += f", {len(failures)} FAILED: " + ", ".join(failures)
    print(summary)
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(main())
