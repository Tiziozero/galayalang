package main

// OPUS-5.5: new file. `galac check <file.gala> [-overlay:<json file>]`.
//
// Runs the compiler's front end (lexer, parser, resolver, type checker) on
// one file and prints what the language server needs (errors, where each
// name is declared and used, the type of each expression) as JSON on stdout.
// lsp_server.odin runs this as a separate process for every check: the front
// end stops the process at the first error, and a fresh process starts with
// fresh compiler state. Since it is the compiler's own code, the language
// server always knows the language exactly as galac does.
//
// The overlay file holds the text of files open in the editor, which may not
// be saved yet: {"files": [{"path": "/abs/x.gala", "text": "..."}]}.
//
// Positions are written the way the Language Server Protocol counts them:
// lines from 0, and the column in UTF-16 units from the start of the line.

import "core:encoding/json"
import "core:fmt"
import "core:os"
import "core:path/filepath"
import "core:slice"
import "core:strings"

LSP_REPORT_MARKER :: "@@GALA-CHECK-REPORT@@"

lsp_checking := false

// ASTRA-6.2 Keep parser boundaries in original byte coordinates, including imports.
lsp_entries: [dynamic]Span
lsp_omitted: []Span
lsp_worker := false
lsp_semantic_span: Span
lsp_active_parser: ^Parser
lsp_active_start: int
lsp_active_nested: bool

lsp_retry_entry :: proc() -> Span {
    for i := len(raw_diags)-1; i >= 0; i -= 1 {
        d := raw_diags[i]
        if d.severity != .Error do continue
        best: Span
        for e in lsp_entries {
            if e.file_name == d.file && e.start <= d.span.start && d.span.end <= e.end &&
               (best.end == 0 || e.end-e.start < best.end-best.start) {
                best = e
            }
        }
        if best.end > best.start do return best
        break
    }
    if lsp_semantic_span.end > lsp_semantic_span.start {
        for e in lsp_entries {
            if e == lsp_semantic_span do return e
        }
    }
    // An import or compile-time directive can fail before its entry is complete.
    if lsp_active_parser != nil {
        p := lsp_active_parser^
        sync_after_error(&p, lsp_active_start, lsp_active_nested)
        if p.i > lsp_active_start do return Span{p.file, p.tokens[lsp_active_start].span.start, p.tokens[p.i-1].span.end}
    }
    return {}
}

// ASTRA-6.2 An omitted return statement makes return-path analysis inconclusive.
lsp_incomplete_body :: proc(body: Span) -> bool {
    if !lsp_checking do return false
    for e in lsp_omitted {
        if e.file_name == body.file_name && body.start <= e.start && e.end <= body.end do return true
    }
    for d in raw_diags {
        if d.severity == .Error && d.file == body.file_name &&
           body.start <= d.span.start && d.span.end <= body.end {
            return true
        }
    }
    return false
}

// ASTRA-6.2 Record value references separately from bindings, field names and literals.
LspStatement :: struct {
    span: Span,
    scope: int, // token index where this statement list began, local to its file
    uses, binds: [dynamic]string,
}
lsp_statements: [dynamic]LspStatement
lsp_recording: ^LspStatement
lsp_missing_name: string

// ASTRA-6.2 Omit later statements that depend on an unavailable name in this scope.
// If an omitted statement declares a local, its users also depend on the original error.
lsp_dependent_statements :: proc(failed: Span) -> []Span {
    for first, index in lsp_statements {
        if first.span != failed do continue
        unavailable: map[string]bool
        if lsp_missing_name != "" do unavailable[lsp_missing_name] = true
        for name in first.binds do unavailable[name] = true
        omitted: [dynamic]Span
        for stmt in lsp_statements[index+1:] {
            if len(unavailable) == 0 do break
            if stmt.scope != first.scope || stmt.span.file_name != failed.file_name do continue
            dependent := false
            for name in stmt.uses {
                if unavailable[name] {
                    dependent = true
                    break
                }
            }
            if dependent do append(&omitted, stmt.span)
            for name in stmt.binds {
                if dependent {
                    unavailable[name] = true
                } else {
                    delete_key(&unavailable, name)
                }
            }
        }
        return omitted[:]
    }
    return nil
}

// ASTRA-6.2 Preserve the original semantic index. Only merge diagnostics from retries.
lsp_collect_remaining :: proc(report: ^CheckReport) {
    exe, err := os.get_executable_path(context.allocator)
    if err != nil do return
    skipped: [dynamic]Span
    diagnostics := slice.to_dynamic(report.diagnostics)
    // ASTRA-6.2 Send all dependent statements to the next isolated pass together.
    dependencies := report.dependencies
    next := report.retry
    for next.end > next.start {
        for previous in skipped {
            if previous == next do return
        }
        append(&skipped, next)
        for span in dependencies do append(&skipped, span)
        data, enc_err := json.marshal(skipped[:], {}, context.temp_allocator)
        if enc_err != nil do return
        command := make([dynamic]string, context.temp_allocator)
        append(&command, exe, "check")
        for arg in os.args[2:] do append(&command, arg)
        append(&command, fmt.tprintf("-recover:%s", string(data)))
        _, stdout, _, run_err := os.process_exec({command = command[:]}, context.temp_allocator)
        if run_err != nil do return
        out := string(stdout)
        marker := strings.last_index(out, LSP_REPORT_MARKER)
        pass: CheckReport
        if marker < 0 || json.unmarshal_string(out[marker+len(LSP_REPORT_MARKER):], &pass) != nil do return
        for d in pass.diagnostics {
            seen := false
            for old in diagnostics {
                if old.file == d.file && old.range == d.range && old.message == d.message {
                    seen = true
                    break
                }
            }
            if !seen do append(&diagnostics, d)
        }
        report.diagnostics = diagnostics[:]
        next = pass.retry
        dependencies = pass.dependencies
    }
}

// ---------------------------------------------------------------------------
// What the report holds (lsp_server.odin reads the same structs back)
// ---------------------------------------------------------------------------

LspPos :: struct {
    line:      int `json:"line"`,
    character: int `json:"character"`,
}
LspRange :: struct {
    start: LspPos `json:"start"`,
    end:   LspPos `json:"end"`,
}

CheckNote :: struct {
    file:    string   `json:"file"`,
    range:   LspRange `json:"range"`,
    message: string   `json:"message"`,
}
CheckDiagnostic :: struct {
    file:    string      `json:"file"`, // "" when the error has no location
    range:   LspRange    `json:"range"`,
    message: string      `json:"message"`,
    notes:   []CheckNote `json:"notes"`,
}
// a declared name: function, variable, parameter, loop variable, constant
CheckDecl :: struct {
    name:      string   `json:"name"`,
    kind:      string   `json:"kind"`,
    detail:    string   `json:"detail"`,   // how it is declared, e.g. `count: i64`
    doc:       string   `json:"doc"`,      // the // comment lines right above it
    file:      string   `json:"file"`,
    range:     LspRange `json:"range"`,
    type:      int      `json:"type"`,     // index into types, -1 when unknown
    local:     bool     `json:"local"`,    // declared inside a function
    container: LspRange `json:"container"`, // for locals: the top-level declaration around it
}
CheckMember :: struct {
    name:   string `json:"name"`,
    kind:   string `json:"kind"`,   // "field", "variant" (tagged union) or "member" (enum)
    detail: string `json:"detail"`,
    type:   int    `json:"type"`,
}
CheckType :: struct {
    name:    string        `json:"name"`,
    detail:  string        `json:"detail"`, // the definition, e.g. `struct V2 { x: f32, y: f32 }`
    doc:     string        `json:"doc"`,
    kind:    string        `json:"kind"`,   // "struct", "union", "enum", "builtin", "type"
    file:    string        `json:"file"`,   // "" for builtin and unnamed types
    range:   LspRange      `json:"range"`,
    members: []CheckMember `json:"members"`,
    elem:    int           `json:"elem"`,   // pointers: the type pointed to, otherwise -1
}
CheckRef :: struct {
    range:  LspRange `json:"range"`,
    target: int      `json:"target"`, // index into decls (refs) or types (type_refs)
}
CheckExpr :: struct {
    range: LspRange `json:"range"`,
    type:  string   `json:"type"`,
}
CheckLink :: struct {
    range:  LspRange `json:"range"`,
    target: string   `json:"target"`,
}
CheckSymbol :: struct {
    name:      string        `json:"name"`,
    kind:      string        `json:"kind"`,
    range:     LspRange      `json:"range"`,
    selection: LspRange      `json:"selection"`,
    children:  []CheckSymbol `json:"children"`,
}
CheckScopeType :: struct {
    name: string `json:"name"`,
    type: int    `json:"type"`,
}
CheckReport :: struct {
    // ASTRA-6.2 Identify the complete parser entry that a recovery worker can omit.
    // ASTRA-6.2 Additional statements invalidated by the same scoped name failure.
    dependencies: []Span           `json:"dependencies"`,
    retry:       Span              `json:"retry"`,
    entry:       string            `json:"entry"`,
    parsed:      bool              `json:"parsed"`,   // the entry file was lexed and parsed without errors
    finished:    bool              `json:"finished"`, // the whole front end ran without errors
    diagnostics: []CheckDiagnostic `json:"diagnostics"`,
    decls:       []CheckDecl       `json:"decls"`,
    types:       []CheckType       `json:"types"`,
    refs:        []CheckRef        `json:"refs"`,      // entry file only
    type_refs:   []CheckRef        `json:"type_refs"`, // entry file only
    exprs:       []CheckExpr       `json:"exprs"`,     // entry file only
    links:       []CheckLink       `json:"links"`,     // imports in the entry file
    outline:     []CheckSymbol     `json:"outline"`,
    scope_decls: []int             `json:"scope_decls"`, // names visible at the top level of the entry file
    scope_types: []CheckScopeType  `json:"scope_types"`, // by the name they are known as here (an alias's own name)
    keywords:    []string          `json:"keywords"`,
}

// ---------------------------------------------------------------------------
// Collected while the front end runs (the hooks in context.odin, main.odin
// and resolver.odin call these; they do nothing outside `galac check`)
// ---------------------------------------------------------------------------

LspSeverity :: enum { Error, Note }

@(private="file") RawDiag :: struct { file: string, span: Span, severity: LspSeverity, message: string }
@(private="file") RawUse  :: struct { span: Span, obj: ObjId }
@(private="file") RawTypeUse :: struct { span: Span, ty: TypeId }

@(private="file") raw_diags:     [dynamic]RawDiag
@(private="file") raw_obj_uses:  [dynamic]RawUse
@(private="file") raw_type_uses: [dynamic]RawTypeUse
@(private="file") entry_ast:     ^AST
@(private="file") overlays:      map[string]string // path key -> editor text
@(private="file") report_written := false

lsp_note_diagnostic :: proc(file: string, span: Span, severity: LspSeverity, message: string) {
    if !lsp_checking do return
    append(&raw_diags, RawDiag{file, span, severity, strings.clone(message)})
}

lsp_note_obj_use :: proc(span: Span, obj: ObjId) {
    if !lsp_checking do return
    append(&raw_obj_uses, RawUse{span, obj})
}

// `span` may cover more than the name (`Box::<i64>`), so it is cut to the name
lsp_note_type_use :: proc(span: Span, name: string, ty: TypeId) {
    if !lsp_checking do return
    s := span
    s.end = min(s.end, s.start + len(name))
    append(&raw_type_uses, RawTypeUse{s, ty})
}

lsp_note_ast :: proc(file: string, ast: ^AST) {
    if !lsp_checking do return
    if file == get_ctx().entry_file do entry_ast = ast
}

// The editor's text for `path` when the file is open there.
lsp_overlay_text :: proc(path: string) -> (data: []byte, ok: bool) {
    if !lsp_checking || len(overlays) == 0 do return nil, false
    text, found := overlays[lsp_path_key(path)]
    if !found do return nil, false
    return transmute([]byte)strings.clone(text), true
}

// Absolute, '/' separated, and lower case on Windows (paths there ignore case),
// so the same file always gives the same key.
lsp_path_key :: proc(path: string, allocator := context.allocator) -> string {
    abs, err := filepath.abs(path, context.temp_allocator)
    if err != nil do abs = path
    cleaned, _ := filepath.clean(abs, context.temp_allocator)
    key, _ := strings.replace_all(cleaned, "\\", "/", context.temp_allocator)
    when ODIN_OS == .Windows {
        return strings.to_lower(key, allocator)
    } else {
        return strings.clone(key, allocator)
    }
}

// ---------------------------------------------------------------------------
// Entry point
// ---------------------------------------------------------------------------

lsp_check_main :: proc(ctx: ^Context) {
    file, overlay_path: string
    for arg in os.args[2:] {
        if strings.has_prefix(arg, "-overlay:") {
            overlay_path = arg[len("-overlay:"):]
        } else if strings.has_prefix(arg, "-recover:") {
            // ASTRA-6.2 A recovery worker performs exactly one isolated pass.
            lsp_worker = true
            if json.unmarshal_string(arg[len("-recover:"):], &lsp_omitted) != nil do gala_panic("Invalid recovery spans")
        } else if file == "" {
            file = arg
        } else {
            gala_panic("usage: galac check <file.gala> [-overlay:<json file>]")
        }
    }
    if file == "" do gala_panic("usage: galac check <file.gala> [-overlay:<json file>]")

    lsp_checking = true
    if overlay_path != "" do load_overlays(overlay_path)

    // the same target setup as a native build (main.odin)
    compilation_target_os = host_target_os()
    compilation_word_bytes = size_of(uintptr)

    ctx.entry_file = resolve_import_path("", file)
    register_builtin_types(ctx)
    handle_file("", ctx.entry_file)
    resolve_and_typecheck_generics()
    check_exports()

    // ASTRA-6.2 A completed traversal may still contain lexer or parser errors.
    if len(raw_diags) > 0 {
        lsp_write_report(finished = false)
        os.exit(1)
    }
    lsp_write_report(finished = true)
}

@(private="file")
load_overlays :: proc(path: string) {
    data, err := os.read_entire_file(path, context.allocator)
    if err != nil do return // checks the files on disk instead
    Overlay :: struct {
        files: []struct { path: string, text: string },
    }
    parsed: Overlay
    if json.unmarshal(data, &parsed) != nil do return
    for f in parsed.files {
        overlays[lsp_path_key(f.path)] = f.text
    }
}

// ---------------------------------------------------------------------------
// Building the report
// ---------------------------------------------------------------------------

@(private="file")
Builder :: struct {
    report:     CheckReport,
    entry:      string, // as the compiler names it (relative to the working directory)
    decls:      [dynamic]CheckDecl,
    types:      [dynamic]CheckType,
    decl_index: map[ObjId]int,
    type_index: map[TypeId]int,
    line_starts: map[string][]int,
    item_ranges: [dynamic]ItemRange, // top-level items of the entry file
}
@(private="file") ItemRange :: struct { span: Span, range: LspRange }

lsp_write_report :: proc(finished: bool) {
    if report_written do return // an error while writing it must not loop back here
    report_written = true

    b: Builder
    b.entry = get_ctx().entry_file
    b.report.entry = abs_path(b.entry)
    b.report.finished = finished
    b.report.parsed = entry_ast != nil && get_ctx().source_errors == 0

    if entry_ast != nil {
        for id in entry_ast.items {
            if span, ok := get_ctx().spans.items[id]; ok {
                append(&b.item_ranges, ItemRange{span, span_range(&b, span)})
            }
        }
    }

    add_diagnostics(&b)
    // OPUS-5.6: lsp_collect_remaining reads only a worker's diagnostics and retry spans
    if !lsp_worker {
        add_declarations(&b)
        add_references(&b)
        add_expressions(&b)
        add_links_and_outline(&b)
        add_scope(&b)
        for k in KEYWORDS do append_elem(&b.report.keywords, k.text)
    }

    b.report.decls = b.decls[:]
    b.report.types = b.types[:]

    // ASTRA-6.2 Retry only fatal diagnostics. Parsed source errors already continued.
    if !finished && lsp_fatal_diagnostic {
        // ASTRA-6.2 Determine dependencies before the worker discards its AST.
        b.report.retry = lsp_retry_entry()
        b.report.dependencies = lsp_dependent_statements(b.report.retry)
        if !lsp_worker do lsp_collect_remaining(&b.report)
    }
    data, err := json.marshal(b.report, {}, context.allocator)
    if err != nil {
        fmt.eprintln("error: could not write the check report:", err)
        return
    }
    // a marker line first, so anything else printed on stdout is skipped
    os.write_string(os.stdout, "\n" + LSP_REPORT_MARKER + "\n")
    os.write(os.stdout, data)
    os.write_string(os.stdout, "\n")
}

@(private="file")
append_elem :: proc(s: ^[]string, v: string) {
    d := slice.to_dynamic(s^)
    append(&d, v)
    s^ = d[:]
}

@(private="file")
abs_path :: proc(file: string) -> string {
    if file == "" || file == BUILTIN_FILE do return ""
    abs, err := filepath.abs(file, context.allocator)
    if err != nil do return file
    return abs
}

@(private="file")
file_of :: proc(span: Span) -> string {
    return span.file_name if span.file_name != "" else current_file
}

@(private="file")
lines_of :: proc(b: ^Builder, file: string) -> []int {
    if starts, ok := b.line_starts[file]; ok do return starts
    starts := make([dynamic]int)
    append(&starts, 0)
    src := get_ctx().files[file]
    for i in 0..<len(src) {
        if src[i] == '\n' do append(&starts, i + 1)
    }
    b.line_starts[file] = starts[:]
    return starts[:]
}

@(private="file")
offset_pos :: proc(b: ^Builder, file: string, offset: int) -> LspPos {
    src, ok := get_ctx().files[file]
    if !ok do return {}
    off := clamp(offset, 0, len(src))
    starts := lines_of(b, file)
    // the last line that starts at or before `off`
    line, _ := slice.binary_search(starts, off)
    if line >= len(starts) || starts[line] != off do line -= 1
    line = max(line, 0)
    character := 0
    for r in src[starts[line]:off] {
        character += 2 if r > 0xFFFF else 1 // UTF-16 units
    }
    return {line, character}
}

@(private="file")
span_range :: proc(b: ^Builder, span: Span) -> LspRange {
    file := file_of(span)
    return {offset_pos(b, file, span.start), offset_pos(b, file, max(span.start, span.end))}
}

@(private="file")
in_entry :: proc(b: ^Builder, span: Span) -> bool {
    return file_of(span) == b.entry
}

// The `//` comment lines directly above the line `offset` is on.
@(private="file")
doc_comment :: proc(file: string, offset: int) -> string {
    src, ok := get_ctx().files[file]
    if !ok || offset > len(src) do return ""
    line_start := offset
    for line_start > 0 && src[line_start - 1] != '\n' do line_start -= 1

    lines: [dynamic]string
    end := line_start
    for end > 0 {
        prev_end := end - 1 // the '\n' ending the line above
        start := prev_end
        for start > 0 && src[start - 1] != '\n' do start -= 1
        text := strings.trim_space(src[start:prev_end])
        if !strings.has_prefix(text, "//") do break
        text = strings.trim_space(strings.trim_left(text, "/"))
        inject_at(&lines, 0, text)
        end = start
    }
    return strings.join(lines[:], "\n")
}

// OPUS-5.5: where `name` is written inside `span` (a declaration span covers
// the whole declaration), as a whole word; the whole span if it isn't there.
@(private="file")
name_span :: proc(span: Span, name: string) -> Span {
    text := source_text(span)
    at := -1
    // the name as a whole word
    for i := strings.index(text, name); i >= 0; {
        before_ok := i == 0 || !is_alnum(text[i - 1])
        after := i + len(name)
        after_ok := after >= len(text) || !is_alnum(text[after])
        if before_ok && after_ok { at = i; break }
        next := strings.index(text[i + 1:], name)
        if next < 0 do break
        i += 1 + next
    }
    if at < 0 do return span
    return Span{span.file_name, span.start + at, span.start + at + len(name)}
}

@(private="file")
add_diagnostics :: proc(b: ^Builder) {
    diags: [dynamic]CheckDiagnostic
    for d in raw_diags {
        file := d.file if d.file != "" else ""
        r: LspRange
        if file != "" && file != BUILTIN_FILE do r = span_range(b, Span{file_name = file, start = d.span.start, end = d.span.end})
        if d.severity == .Note && len(diags) > 0 {
            last := &diags[len(diags) - 1]
            notes := slice.to_dynamic(last.notes)
            append(&notes, CheckNote{abs_path(file), r, d.message})
            last.notes = notes[:]
            continue
        }
        append(&diags, CheckDiagnostic{file = abs_path(file), range = r, message = d.message})
    }
    b.report.diagnostics = diags[:]
}

@(private="file")
obj_kind_name :: proc(k: ObjectKind) -> string {
    switch k {
    case .FunctionSymbol: return "function"
    case .Variable:       return "variable"
    case .Argument:       return "parameter"
    case .LoopVariable:   return "loop variable"
    case .Constant:       return "constant"
    case .Invalid:
    }
    return "name"
}

// `fn(a: i64): bool` with the name put in: `fn name(a: i64): bool`
@(private="file")
fn_detail :: proc(name, type_text: string) -> string {
    i := strings.index(type_text, "fn")
    if i < 0 do return fmt.aprintf("%s: %s", name, type_text)
    return fmt.aprintf("%sfn %s%s", type_text[:i], name, type_text[i + 2:])
}

@(private="file")
source_text :: proc(span: Span) -> string {
    src, ok := get_ctx().files[file_of(span)]
    if !ok || span.start < 0 || span.end > len(src) || span.start >= span.end do return ""
    return src[span.start:span.end]
}

@(private="file")
decl_entry :: proc(b: ^Builder, id: ObjId) -> int {
    if i, ok := b.decl_index[id]; ok do return i
    ctx := get_ctx()
    o := get_obj(id)
    span, has_span := ctx.spans.objs_decs[id]

    d := CheckDecl{name = o.name, kind = obj_kind_name(o.kind), type = -1}
    type_text := ""
    if t, ok := o.type.(TypeId); ok {
        type_text = tts(t)
        // index of the type first: decl_entry may be re-entered through type_entry
    }
    switch o.kind {
    case .FunctionSymbol:
        d.detail = fn_detail(o.name, type_text) if type_text != "" else fmt.aprintf("fn %s", o.name)
    case .Constant:
        value := ""
        if v, ok := ctx.const_values[id]; ok {
            if vs, has := ctx.spans.exprs[v]; has do value = source_text(vs)
        }
        if type_text != "" && value != "" do d.detail = fmt.aprintf("%s : %s : %s", o.name, type_text, value)
        else if value != "" do d.detail = fmt.aprintf("%s :: %s", o.name, value)
        else do d.detail = o.name
    case .Variable, .Argument, .LoopVariable, .Invalid:
        d.detail = fmt.aprintf("%s: %s", o.name, type_text) if type_text != "" else o.name
    }
    if has_span {
        file := file_of(span)
        d.file = abs_path(file)
        d.range = span_range(b, name_span(span, o.name))
        d.doc = doc_comment(file, span.start)
    }

    index := len(b.decls)
    append(&b.decls, d)
    b.decl_index[id] = index
    if t, ok := o.type.(TypeId); ok {
        ti := type_entry(b, t)
        b.decls[index].type = ti
    }
    return index
}

@(private="file")
type_kind_name :: proc(t: ^Type, id: TypeId) -> string {
    if span, ok := get_ctx().spans.ty_decs[id]; ok && span.file_name == BUILTIN_FILE do return "builtin"
    #partial switch t.kind {
    case .Struct: return "union" if is_tagged_union(t) else "struct"
    case .Union:  return "union"
    case .Enum:   return "enum"
    }
    return "type"
}

// The definition as written, e.g. `struct V2 { x: f32, y: f32 }`.
@(private="file")
type_definition :: proc(t: ^Type, id: TypeId) -> string {
    if t.name == "" do return tts(id)
    sb := strings.builder_make()
    #partial switch t.kind {
    case .Struct:
        if is_tagged_union(t) {
            fmt.sbprintf(&sb, "union %s tagged {{ ", t.name)
            for v, i in get_type(t.structure.fields[1].type).union_fields {
                if i > 0 do strings.write_string(&sb, ", ")
                fmt.sbprintf(&sb, "%s: %s", v.name, tts(v.type))
            }
        } else {
            fmt.sbprintf(&sb, "struct %s {{ ", t.name)
            for f, i in t.structure.fields {
                if i > 0 do strings.write_string(&sb, ", ")
                fmt.sbprintf(&sb, "%s: %s", f.name, tts(f.type))
            }
        }
        strings.write_string(&sb, " }")
    case .Union:
        fmt.sbprintf(&sb, "union %s {{ ", t.name)
        for f, i in t.union_fields {
            if i > 0 do strings.write_string(&sb, ", ")
            fmt.sbprintf(&sb, "%s: %s", f.name, tts(f.type))
        }
        strings.write_string(&sb, " }")
    case .Enum:
        fmt.sbprintf(&sb, "enum %s: %s {{ ", t.name, tts(t.enumeration.base))
        for v, i in t.enumeration.variants {
            if i > 0 do strings.write_string(&sb, ", ")
            fmt.sbprintf(&sb, "%s = %d", v.name, v.value)
        }
        strings.write_string(&sb, " }")
    case:
        return t.name
    }
    return strings.to_string(sb)
}

@(private="file")
type_entry :: proc(b: ^Builder, id: TypeId) -> int {
    if i, ok := b.type_index[id]; ok do return i
    ctx := get_ctx()
    t := get_type(id)

    ct := CheckType{name = tts(id), kind = type_kind_name(t, id), elem = -1}
    ct.detail = type_definition(t, id)
    if span, ok := ctx.spans.ty_decs[id]; ok && span.file_name != BUILTIN_FILE && t.name != "" {
        ct.file = abs_path(file_of(span))
        ct.range = span_range(b, name_span(span, t.name))
        ct.doc = doc_comment(file_of(span), span.start)
    }
    index := len(b.types)
    append(&b.types, ct)
    b.type_index[id] = index

    // members, after the index is taken, since types can refer to themselves
    members: [dynamic]CheckMember
    #partial switch t.kind {
    case .Pointer:
        elem := type_entry(b, t.ptr)
        b.types[index].elem = elem
    case .Struct:
        if is_tagged_union(t) {
            for v in get_type(t.structure.fields[1].type).union_fields {
                append(&members, CheckMember{v.name, "variant", fmt.aprintf("%s: %s", v.name, tts(v.type)), type_entry(b, v.type)})
            }
        } else if !is_result_record(t) {
            for f in t.structure.fields {
                if strings.has_prefix(f.name, "$") do continue // compiler-made fields
                append(&members, CheckMember{f.name, "field", fmt.aprintf("%s: %s", f.name, tts(f.type)), type_entry(b, f.type)})
            }
        }
    case .Union:
        for f in t.union_fields {
            append(&members, CheckMember{f.name, "field", fmt.aprintf("%s: %s", f.name, tts(f.type)), type_entry(b, f.type)})
        }
    case .Enum:
        for v in t.enumeration.variants {
            append(&members, CheckMember{v.name, "member", fmt.aprintf("%s = %d", v.name, v.value), index})
        }
    }
    b.types[index].members = members[:]
    return index
}

@(private="file")
container_of :: proc(b: ^Builder, span: Span) -> (LspRange, bool) {
    for item in b.item_ranges {
        if item.span.start <= span.start && span.end <= item.span.end do return item.range, true
    }
    return {}, false
}

@(private="file")
add_declarations :: proc(b: ^Builder) {
    ctx := get_ctx()
    // every name declared in the entry file
    for _, i in ctx.objs {
        id := ObjId(i)
        span, ok := ctx.spans.objs_decs[id]
        if !ok || !in_entry(b, span) do continue
        _ = decl_entry(b, id)
    }
    // locals: inside a top-level item, and not one of the module's own names
    module_level: map[ObjId]bool
    if s := entry_scope(); s != nil {
        for _, id in s.objects do module_level[id] = true
        for _, id in s.obj_forward do module_level[id] = true
    }
    for id, index in b.decl_index {
        if module_level[id] do continue
        span, ok := ctx.spans.objs_decs[id]
        if !ok || !in_entry(b, span) do continue
        o := get_obj(id)
        if o.kind == .FunctionSymbol || o.kind == .Constant do continue
        if r, inside := container_of(b, span); inside {
            b.decls[index].local = true
            b.decls[index].container = r
        }
    }
    // every type declared in the entry file
    for _, i in ctx.types {
        id := TypeId(i)
        span, ok := ctx.spans.ty_decs[id]
        if !ok || !in_entry(b, span) || get_type(id).name == "" do continue
        _ = type_entry(b, id)
    }
}

@(private="file")
entry_scope :: proc() -> ^Scope {
    ctx := get_ctx()
    for m, i in ctx.mods {
        if m.path != ctx.entry_file do continue
        if s, ok := resolving_scopes[ModId(i)]; ok do return s
        return &ctx.mods[i].declarations.scope
    }
    return nil
}

@(private="file")
add_references :: proc(b: ^Builder) {
    ctx := get_ctx()
    seen: map[[2]int]bool
    refs: [dynamic]CheckRef

    add_ref :: proc(b: ^Builder, refs: ^[dynamic]CheckRef, seen: ^map[[2]int]bool, span: Span, target: int) {
        key := [2]int{span.start, span.end}
        if seen[key] do return
        seen[key] = true
        append(refs, CheckRef{span_range(b, span), target})
    }

    // declarations count as references too, so "find references" lists them
    // and hovering a declared name shows it
    for id, index in b.decl_index {
        span := ctx.spans.objs_decs[id]
        if in_entry(b, span) do add_ref(b, &refs, &seen, name_span(span, get_obj(id).name), index)
    }
    for e, id in ctx.expr_objects {
        sym, is_symbol := ctx.exprs[e].(Symbol)
        if !is_symbol || sym.name != get_obj(id).name do continue
        span, ok := ctx.spans.exprs[e]
        if !ok || !in_entry(b, span) do continue
        add_ref(b, &refs, &seen, span, decl_entry(b, id))
    }
    for u in raw_obj_uses {
        if in_entry(b, u.span) do add_ref(b, &refs, &seen, u.span, decl_entry(b, u.obj))
    }
    b.report.refs = refs[:]

    clear(&seen)
    type_refs: [dynamic]CheckRef
    for id, index in b.type_index {
        span, ok := ctx.spans.ty_decs[id]
        if ok && in_entry(b, span) && get_type(id).name != "" do add_ref(b, &type_refs, &seen, name_span(span, get_type(id).name), index)
    }
    for u in raw_type_uses {
        if in_entry(b, u.span) do add_ref(b, &type_refs, &seen, u.span, type_entry(b, u.ty))
    }
    // a type name used as a value: `Color` in `Color.RED`
    for e, tid in ctx.expr_types {
        if int(e) >= len(ctx.exprs) do continue
        sym, is_symbol := ctx.exprs[e].(Symbol)
        if !is_symbol || sym.name != get_type(tid).name do continue
        span, ok := ctx.spans.exprs[e]
        if ok && in_entry(b, span) do add_ref(b, &type_refs, &seen, span, type_entry(b, tid))
    }
    b.report.type_refs = type_refs[:]
}

@(private="file")
add_expressions :: proc(b: ^Builder) {
    ctx := get_ctx()
    seen: map[[2]int]bool
    exprs: [dynamic]CheckExpr
    for e, tid in ctx.tc_types {
        span, ok := ctx.spans.exprs[e]
        if !ok || !in_entry(b, span) do continue
        key := [2]int{span.start, span.end}
        if seen[key] do continue // generic functions are checked once per use
        seen[key] = true
        append(&exprs, CheckExpr{span_range(b, span), tts(tid)})
    }
    b.report.exprs = exprs[:]
}

@(private="file")
add_links_and_outline :: proc(b: ^Builder) {
    if entry_ast == nil do return
    ctx := get_ctx()
    links: [dynamic]CheckLink
    outline: [dynamic]CheckSymbol

    fields_of :: proc(b: ^Builder, fields: []StructField) -> []CheckSymbol {
        out := make([]CheckSymbol, len(fields))
        for f, i in fields {
            r := span_range(b, f.span)
            out[i] = CheckSymbol{name = f.name, kind = "field", range = r, selection = r}
        }
        return out
    }

    for id in entry_ast.items {
        span, ok := ctx.spans.items[id]
        if !ok do continue
        if span.file_name == "" do span.file_name = b.entry
        r := span_range(b, span)
        sym := CheckSymbol{range = r}
        switch i in get_item(id) {
        case Import:
            target := resolve_import_path(b.entry, i.fname)
            append(&links, CheckLink{r, abs_path(target)})
            continue
        case FnDec:
            sym.name, sym.kind = i.name, "function"
        case ExternFnDec:
            sym.name, sym.kind = i.name, "function"
        case StructDec:
            sym.name, sym.kind = i.name, "union" if i.is_union else "struct"
            sym.children = fields_of(b, i.fields)
        case EnumDec:
            sym.name, sym.kind = i.name, "enum"
            children := make([]CheckSymbol, len(i.members))
            for m, k in i.members {
                mr := span_range(b, m.span)
                children[k] = CheckSymbol{name = m.name, kind = "member", range = mr, selection = mr}
            }
            sym.children = children
        case TypeAlias:
            sym.name, sym.kind = i.new_name, "type"
        case GlobalVarDec:
            sym.name, sym.kind = i.name, "variable"
        case ConstDec:
            sym.name, sym.kind = i.name, "constant"
        case Forward, ComptimeAssert:
            continue
        }
        if sym.name == "" do continue
        sym.selection = span_range(b, name_span(span, sym.name))
        append(&outline, sym)
    }
    b.report.links = links[:]
    b.report.outline = outline[:]
}

@(private="file")
add_scope :: proc(b: ^Builder) {
    ctx := get_ctx()
    decls: [dynamic]int
    types: [dynamic]CheckScopeType
    if s := entry_scope(); s != nil {
        for _, id in s.objects do append(&decls, decl_entry(b, id))
        for _, id in s.obj_forward do append(&decls, decl_entry(b, id))
        for name, id in s.types do append(&types, CheckScopeType{name, type_entry(b, id)})
        for name, id in s.ty_forward do append(&types, CheckScopeType{name, type_entry(b, id)})
    }
    for name, id in ctx.base_mod.types do append(&types, CheckScopeType{name, type_entry(b, id)})
    b.report.scope_decls = decls[:]
    b.report.scope_types = types[:]
}
