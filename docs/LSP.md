<!-- OPUS-5.5: new file. -->
# Gala language server

`galac lsp` gives editors errors as you type, types on hover, go to
definition, find references, an outline of the file and completion.

## What a language server is

Each editor used to need its own plugin per language. The Language Server
Protocol (LSP) splits that in two:

- the **language server** knows the language. It is a normal program.
- the **client** is the editor. It starts the server and talks to it.

They talk over the server's standard input and output. Each message is JSON
(JavaScript Object Notation, the `{"key": value}` text format) after a
`Content-Length: <bytes>` header line and a blank line. There are two kinds:

- **notifications**, which need no answer. The editor sends
  `textDocument/didOpen`, `didChange` (the new text, on every edit), `didSave`
  and `didClose`. The server sends `textDocument/publishDiagnostics`: the
  errors for a file (a "diagnostic" is one error or warning with its place).
- **requests**, which get an answer: `textDocument/hover` ("what is at line
  12, column 8?"), `textDocument/definition`, `textDocument/references`,
  `textDocument/completion`, `textDocument/documentSymbol` (the outline).

A session starts with `initialize`, where the editor says which folder is
open and the server says what it can do, and ends with `shutdown` then
`exit`. Files are named by URI (`file:///home/you/x.gala`). Positions are a
line and a column counted from 0, the column in UTF-16 units (how JavaScript
counts characters, since VS Code is written in it).

## How this one works

```
editor  <-- JSON over stdin/stdout -->  galac lsp  --runs-->  galac check file.gala
                                        (lsp_server.odin)     (lsp_check.odin)
```

The server does not understand Gala. To check a file it runs
`galac check <file>`: the compiler's own lexer, parser, resolver and type
checker, followed by a JSON report instead of C code. The report holds the
errors, every declaration and where each name is used, the type of every
expression, the file's top-level declarations, and the names in scope. The
server keeps the latest report for each open file and answers requests from
it.

So there is no second copy of the language. Change the grammar or the type
rules, rebuild galac, and the server follows. Keywords for completion come
from the `KEYWORDS` table in lexer.odin, which the lexer itself reads, and
the builtin types from `register_builtin_types` in main.odin.

Why a separate process per check: the front end stops the whole process at
the first error (`compile_error` exits), and its state is global. A new
process starts clean every time. A check of the tour takes about 35 ms.

Details:

- **Unsaved text.** The server writes the text of every open file to a
  temporary JSON file and passes `-overlay:<path>`; `handle_file` reads from
  it before the disk, so imports see unsaved edits too.
- **When checks run.** On open and save at once; while typing, 250 ms after
  the last change (`CHECK_DELAY`). Saving or closing a file rechecks every
  open file, since one may import another.
- **Working folder.** Checks run in the folder open in the editor, so
  `import "core/fmt.gala"` resolves as it does when you run galac there.
- **Errors in imported files** show in that file (unless it is open, where its
  own check reports it) and at the import line of the file being checked.
  An error with no position, such as `Failed to read file: x.gala`, is put on
  the import line that names the file.
- **While a file doesn't parse** the server keeps the last good report for
  hover and the rest, and still shows the new errors.
- **Hover** shows the declaration (`fn len2(v: V2): f32`), its kind, and the
  `//` comment lines directly above it. On other expressions it shows the
  type.
- **Completion** offers the top-level names, the locals of the function you
  are in, types, and keywords. After a dot it reads the names before it
  (`body.pos.`, `p^.next.`) and lists the fields, tagged union variants, or
  enum members (`Color.`).

The compiler changes this needed, all marked `OPUS-5.5`:

| file | change |
| --- | --- |
| lsp_check.odin | new: `galac check` and the report |
| lsp_server.odin | new: `galac lsp` |
| context.odin | errors also go to the report; every error exit goes through `gala_exit`, which writes the report first |
| main.odin | the `lsp` and `check` subcommands; builtin types moved into `register_builtin_types`; `handle_file` reads unsaved editor text and hands the parsed file to the report |
| lexer.odin | keywords in the `KEYWORDS` table instead of a `switch` |
| resolver.odin | `lookup_type` notes each use of a type name; a constant's use is noted before its value replaces it |

Outside `galac check` the new calls do nothing, and the test suite gives the
same result as before (258/259, 1 to-do).

## Limits

- References and highlights cover the current file only: each file is checked
  as its own program.
- The type checker stops at the first type error, so names after it have no
  hover or definition until it is fixed. Parse errors don't have this problem
  (the parser recovers and reports up to 20).
- No go to definition for struct fields or enum members (the compiler keeps
  no position for them once resolved). Hover on them shows the type.
- `@` directives (`@if`, `@size_of`, ...) are not offered by completion: the
  parser has no table of them to read.
- A compiler crash (an Odin `assert` or `panic`, which is a compiler bug)
  shows as one error at the top of the file: `galac check failed: ...`.

## Setting up an editor

Run `make` at the repository root. The compiler is built in `dist/` from the Odin files in `src/`.

### VS Code

Install the extension from `src/editors/gala-vscode/gala-language-0.0.2.vsix`:
Extensions view, `...` menu, *Install from VSIX...*. It replaces the 0.0.1
highlighting-only version.

For the bundled 0.0.2 VSIX, set `gala.compilerPath` to `dist/galac` or `dist/galac.exe` in the repository workspace.
The updated extension source checks that setting, then `dist/`, the workspace root and PATH in order.

It runs a copy of galac as the server, so `make` can still replace galac
while VS Code is open (Windows won't overwrite a running program). The copy
runs the real galac for each check, so checks use your newest build at once.
When galac changes the server restarts from a new copy, so changes to
lsp_server.odin are picked up too. *Gala: Restart Language Server* in the
command palette does it by hand. Messages go to the *Gala* output panel.

To rebuild the .vsix after changing the extension (needs Node.js):

```
cd src/editors/gala-vscode
npm install
npx @vscode/vsce package --allow-missing-repository --skip-license
```

### Neovim (0.9 or newer)

```lua
vim.filetype.add({ extension = { gala = 'gala' } })
vim.api.nvim_create_autocmd('FileType', {
  pattern = 'gala',
  callback = function(args)
    vim.lsp.start({
      name = 'galac',
      cmd = { 'galac', 'lsp' },   -- or the full path to galac
      root_dir = vim.fs.dirname(vim.fs.find({ 'galac', 'galac.exe', '.git' },
        { upward = true, path = vim.fs.dirname(args.file) })[1]),
    })
  end,
})
```

Here Neovim runs galac itself, so on Windows close Neovim (or `:LspStop`)
before rebuilding galac.

### Vim

Vim has no built-in client. With a plugin such as yegappan/lsp, register a
server with `path` set to galac, `args: ['lsp']` and `filetype: ['gala']`.

### Your own editor (ge)

Start `galac lsp` with pipes for stdin and stdout, send `initialize` with a
`rootUri`, then `initialized`, then `textDocument/didOpen` with the file's
text, and read `textDocument/publishDiagnostics` back. The other requests are
optional; add the ones you want.

## Trying it by hand

`galac check tour.gala` prints a marker line and the JSON report.
