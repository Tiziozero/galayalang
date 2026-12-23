# // ASTRA-6.2 Exercise mixed diagnostics through the same overlay command the LSP uses.
import json
import subprocess
import sys
import tempfile
from pathlib import Path

compiler = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory() as directory:
    root = Path(directory)
    entry = root / "main.gala"
    overlay = root / "open.json"
    entry.write_text("fn main(): i32 { return 0 }", encoding="utf-8")

    def check(text):
        overlay.write_text(json.dumps({"files": [{"path": str(entry), "text": text}]}), encoding="utf-8")
        result = subprocess.run(
            [str(compiler), "check", str(entry), f"-overlay:{overlay}"],
            cwd=root, capture_output=True, text=True, timeout=60,
        )
        _, marker, payload = result.stdout.partition("@@GALA-CHECK-REPORT@@")
        assert marker, result.stderr
        return result.returncode, json.loads(payload)

    code, report = check("""fn main(): i32 {
    a := 0xZZ
    b := ;
    c := missing_one
    d := missing_two
    e: bool = 42
    return 0
}""")
    assert code != 0 and not report["finished"]
    lines = {d["range"]["start"]["line"] for d in report["diagnostics"]}
    assert {1, 2, 3, 4, 5} <= lines, report["diagnostics"]
    code, report = check(entry.read_text(encoding="utf-8"))
    assert code == 0 and report["finished"] and not report["diagnostics"]

    # // ASTRA-6.2 Repeats, transitive dependencies, fresh declarations and sibling scopes.
    code, report = check("""fn main(): i32 {
    if true {
        first := count
        later := another_missing + count
        chained := first + later
        bad := independent
        count := 1
        still_bad := count + after_declaration
    }
    if true {
        sibling := count
    }
    return 0
}""")
    lines = sorted(d["range"]["start"]["line"] for d in report["diagnostics"])
    assert code != 0 and lines == [2, 5, 7, 10], report["diagnostics"]

    # // ASTRA-6.2 A rejected object's consumers share its diagnostic.
    code, report = check("""fn main(): i32 {
    count: bool = 42
    twice := count + count
    again := twice
    separate: bool = 42
    return 0
}""")
    lines = sorted(d["range"]["start"]["line"] for d in report["diagnostics"])
    assert code != 0 and lines == [1, 4], report["diagnostics"]
