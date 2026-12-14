# Gala syntax and type-checking tests

Run from the extracted folder with Python 3. Each .gala file is an independent program. No standard library imports are required.

    python run.py /path/to/galac
    python run.py C:\path\to\galac.exe

By default the runner requests C output in a temporary folder. Add --run to compile and execute the four positive programs with a C compiler. Nonzero program exit codes identify failed checks.

The 11 reject programs each target one diagnostic. The runner expects compiler exit code 1 and a case-insensitive diagnostic fragment from expected.json. Crashes, unrelated errors and timeouts fail the test.

Compare pass/literal.gala with reject/shadow_literal.gala. Neither literal captures an outer variable. Reusing the outer name as a parameter must still fail. The other shadowing tests cover an inner block, a function parameter, a loop index and a parallel declaration. Assignment to existing variables remains legal.
