<!-- CLAUDE OPUS 5.5: new file. -->
# Gala tests

From the repository root, run `make test` for the full suite or `make list-tests` for discovery only.
The runner uses `dist/galac` or `dist/galac.exe` by default. After building with `make`, you can also run

    python tests/run.py                  # all tests
    python tests/run.py strings map      # only tests whose path contains a word
    python tests/run.py --list           # list them

It works the same on Linux and Windows. Each positive Gala test is compiled and run for the
machine you are on, and also compiled with `-emit-c` for the other platform,
so Windows-only and Linux-only mistakes in `core/` show up on either machine.

## Layout

    tests/
      run.py             the runner
      check_recovery.py  diagnostic recovery through the compiler overlay API
      support/           helpers that tests import (not tests themselves)
      language/          programs that must compile and run (the language)
      core/              programs that must compile and run (the core library)
      reject/            programs that must NOT compile

Any other folder under `tests/` works too; the folder only organises things.
The runner discovers every `.gala` file recursively, including files directly in `tests/`.
Keep helpers in `tests/support/` or prefix their filenames with `_`.
Python checks named `check_*.py` receive the compiler path as their first argument.
A failed check or unexpected Gala result makes `make test` fail after the suite finishes.
Run both modern tests with `python tests/run.py modern_test`.

## Adding a test

Create a `.gala` file in a folder under `tests/` and it is picked up. A program
that should compile and exit with 0:

    import "tests/support/check.gala"

    fn main(): i32 {
        check(1 + 1 == 2, "addition")
        check_int(len("abc"), 3, "string length")
        return finish()
    }

`check`, `check_int`, `check_float` and `check_str` print `FAIL: label` (with
the values) to stderr and make `finish()` return 1. A program can also just
return a non-zero code itself.

## Adding a negative test

Add an `// error:` line with part of the message the compiler must print.
Several small cases can share one file: `//--- name` starts a case, and code
above the first case is shared by all of them:

    fn twice(n: i64): i64 { return n * 2 }

    //--- parameter_named_like_a_function
    // error: shadowing isn't allowed
    fn bad(twice: i64): i64 { return twice }

    //--- local_named_like_a_function
    // error: shadowing isn't allowed
    fn main(): i32 { twice := 1; return 0 }

## Comment directives

| Line                  | Meaning                                                      |
|-----------------------|--------------------------------------------------------------|
| `// error: text`      | must not compile; the message must contain `text` (any case) |
| `// exit: 3`          | expected exit code (default 0)                               |
| `// output: text`     | stdout must contain this line; several must appear in order  |
| `// cross: off`       | skip the other-platform `-emit-c` check                      |
| `// flags: ...`       | extra compiler arguments for the native build                |
| `// flags-linux: ...` | the same, only on Linux (`flags-windows` for Windows)        |
| `// todo: reason`     | known gap: a failure shows as `todo` and doesn't fail the run |

A `todo` test that starts passing is reported so you can delete the line.

<!-- OPUS-5.5: was "There are no todo tests at the moment." -->
One todo test at the moment: `language/variant_read_panics.gala`, which waits
for single-value tagged union reads (`a := u.name`) to be switched on with
`ALLOW_UNCHECKED_VARIANT_READS` in `src/typecheck.odin`. <!-- OPUS-5.5: moved from lower.odin -->

Use `python build.py neg` to run just the rejection suite.
