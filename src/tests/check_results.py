"""Run with python3 src/tests/check_results.py ./galac on 64-bit Linux."""
from pathlib import Path
from subprocess import run
import sys
import tempfile

compiler = Path(sys.argv[1]).resolve()
definitions = """
struct Pair { a: i32, b: i32 }
fn pair(): i32, i32 { return 17, 25 }
fn mixed(): i32, bool { return 7, true }
fn relay(): (i32, i32) { return pair() }
fn duplicate(x: $T): T, T { return x, x }
fn one(): Pair { return Pair { a = 17, b = 25 } }
fn triple(): i32, i32, i32 { return 1, 2, 3 }
fn consume(x: any) {}
"""
valid = """
a, b := relay()
n, ok := mixed()
if !ok { return 8 }
if n != 7 { return 9 }
if a != 17 { return 1 }
if b != 25 { return 2 }
a, b = b, a
if a != 25 { return 3 }
a, b = pair()
if b != 25 { return 4 }
c, _ := duplicate(b)
_, a = pair()
if c != a { return 5 }
_, _ = pair()
pair()
p := one()
if p.a != 17 { return 6 }
f := pair
x, y := f()
if x + y != 42 { return 7 }
"""
single = "Call returns 2 values, expected 1"
invalid = [
    ("data := pair()", single),
    ("data: any = pair()", single),
    ("data: i32 = 0; data = pair()", single),
    ("_ = pair()", single),
    ("a, b := pair(), 1", single),
    ("consume(pair())", single),
    ("data := @type_info(pair())", single),
    ("f := pair; data := f()", single),
    ("x: i32 = 1; data := duplicate(x)", single),
    ("a, b := triple()", "2 targets but the expression provides 3"),
    ("a, b, c := pair()", "3 targets but the expression provides 2"),
    ("_, _ = one()", "2 targets but the expression provides 1"),
    ("a, b := consume(1)", "2 targets but the expression provides 0"),
]

with tempfile.TemporaryDirectory() as tmp:
    source = Path(tmp) / "results.gala"
    c = Path(tmp) / "program.c"
    exe = Path(tmp) / "program"
    build = [compiler, "build", source, "-emit-c", f"-o:{c}"]

    def program(body):
        source.write_text(definitions + "fn main(): i32 {\n" + body + "\nreturn 0\n}\n")

    program(valid)
    run(build, check=True)
    run(["cc", c, "-o", exe], check=True)
    run([exe], check=True)
    for stmt, message in invalid:
        program(stmt)
        result = run(build, capture_output=True, text=True)
        output = result.stdout + result.stderr
        if result.returncode == 0 or message not in output:
            raise SystemExit(f"{stmt!r} should fail with {message!r}\n{output}")
print("Multiple return tests passed")
