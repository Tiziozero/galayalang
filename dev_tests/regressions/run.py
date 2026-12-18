# // ASTRA-6.2 FIX: Run each Gala regression independently and check its expected result,
import argparse
import json
from pathlib import Path
import shutil
import subprocess
import tempfile

def main():
    parser = argparse.ArgumentParser()
    parser.add_argument('compiler', help='galac path or command')
    parser.add_argument('--run', action='store_true', help='also build and execute positive cases')
    args = parser.parse_args()
    compiler = Path(shutil.which(args.compiler) or args.compiler).resolve()
    if not compiler.is_file():
        parser.error('Cannot find compiler: ' + str(compiler))
    base = Path(__file__).resolve().parent
    expected = json.loads((base / 'expected.json').read_text())
    good = sorted((base / 'pass').glob('*.gala'))
    bad = sorted((base / 'reject').glob('*.gala'))
    if not good or set(expected) != {p.name for p in bad}:
        parser.error('Missing tests or mismatched expected.json')
    failures = 0
    with tempfile.TemporaryDirectory() as work:
        for src in good + bad:
            reason = expected.get(src.name)
            execute = args.run and reason is None
            out = src.stem + ('.exe' if execute else '.c')
            shutil.copyfile(src, Path(work) / src.name)
            cmd = [str(compiler), src.name, '-o:' + out]
            if not execute:
                cmd.append('-emit-c')
            try:
                proc = subprocess.run(cmd, cwd=work, capture_output=True, text=True, errors='replace', timeout=30)
                log = proc.stdout + proc.stderr
                if reason:
                    ok = proc.returncode == 1 and reason.lower() in log.lower()
                else:
                    ok = proc.returncode == 0 and (Path(work) / out).is_file()
                    if ok and execute:
                        proc = subprocess.run([str(Path(work) / out)], cwd=work, capture_output=True, text=True, errors='replace', timeout=10)
                        log = proc.stdout + proc.stderr
                        ok = proc.returncode == 0
                if not ok:
                    print('Expected', reason or 'success', 'got exit', proc.returncode, log)
            except (OSError, subprocess.TimeoutExpired) as exc:
                ok = False
                print(exc)
            print('PASS' if ok else 'FAIL', src.name)
            failures += int(not ok)
    print(f'{len(good)+len(bad)-failures}/{len(good)+len(bad)} passed')
    return int(failures != 0)

if __name__ == '__main__':
    raise SystemExit(main())
