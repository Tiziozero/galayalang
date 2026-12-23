# Galayalang

Build from the repository root with Odin, GNU Make and Python 3. Running Gala programs also needs Clang or GCC and the native linker for your platform. On Windows, use a developer shell with the Windows SDK available.

| Command | Result |
| --- | --- |
| `make` | Build `dist/galac` (`dist/galac.exe` on Windows) and refresh `dist/core/`. |
| `make test` | Build the compiler and run the complete [test suite](tests/README.md), including diagnostic recovery. |
| `make list-tests` | Print every discovered case without building anything. |
| `make build` | Compile `src/examples/main.gala` to `dist/prog` or `dist/prog.exe`. |
| `make run FILE=tour.gala` | Build and run the [language tour](tour.gala). |
| `make debug` | Run the selected program with compiler debug output. |
| `make clean` | Remove generated `dist/` and `.gala_build/` directories. |

Use `FILE=path/to/file.gala` to select a program and `ARGS="one two"` to pass arguments. The Make targets retain the bundled Raylib flags. Set `RAYLIB=` to omit them. If Make is unavailable, use `python build.py compiler` or `python build.py test`.

## Repository layout

- `src/*.odin` contains the compiler and language server. Examples, editor integrations and native dependencies live under `src/examples/`, `src/editors/` and `src/lib/`.
- `core/` is the standard library. Edit it here. Each build refreshes the copy beside the compiler so imports work from other directories.
- `tests/` contains the runner, fixtures and test cases.
- `docs/` contains the [editor guide](docs/LSP.md), [migration notes](docs/CORE-MIGRATION.md), audits and history. The former `core_core/` is archived in `docs/legacy-core/` and excluded from builds.

The repository build targets put final binaries in `dist/`. Direct `galac build` and `galac run` commands keep their existing output rules. Use `-o:` to choose a destination.
