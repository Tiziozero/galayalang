"""Run with python src/tests/check_branches.py ./galac on 64-bit Linux."""
from pathlib import Path
from subprocess import run
import sys
import tempfile

compiler = Path(sys.argv[1]).resolve()
tests = Path(__file__).resolve().parent
with tempfile.TemporaryDirectory() as tmp:
    c = Path(tmp) / "program.c"
    exe = Path(tmp) / "program"
    for name, expected in [("inferred", 1), ("branches", 0), ("scopes", 0), ("platform", 0)]:
        source = tests / (name + ".gala")
        run([compiler, "build", source, "-emit-c", f"-o:{c}"], check=True)
        run(["cc", c, "-o", exe], check=True)
        actual = run([exe]).returncode
        if actual != expected:
            raise SystemExit(f"{name} returned {actual}, expected {expected}")

    for target, active, inactive in [("linux", "posix_only", "windows_only"),
                                     ("windows", "windows_only", "posix_only")]:
        run([compiler, "build", tests / "platform.gala", "-emit-c",
             f"-target:{target}", f"-o:{c}"], check=True)
        output = c.read_text()
        if active not in output or inactive in output:
            raise SystemExit(f"Wrong platform branch for {target}")

    negative = Path(tmp) / "negative.gala"
    for stmt in ["@if (true) { missing() }", "@if (false) { missing := 1 }; return missing"]:
        negative.write_text("fn main(): i32 { " + stmt + "; return 0 }")
        result = run([compiler, "build", negative, "-emit-c", f"-o:{c}"],
                     capture_output=True, text=True)
        if not result.returncode or 'Symbol "missing" doesn\'t exist' not in result.stdout + result.stderr:
            raise SystemExit(f"Expected a missing symbol diagnostic for {stmt}")
print("Branch tests passed")
