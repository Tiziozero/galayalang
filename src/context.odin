package main

import "core:fmt"
import "core:os"
import "core:strings"
import "base:runtime"


ExprId  :: distinct u64
StmtId  :: distinct u64
ItemId  :: distinct u64
TypeId  :: distinct u64
ObjId   :: distinct u64
ModId   :: distinct u64


// a module that has been parsed, resolved and type-checked
ModuleUnit :: struct {
    ast:  ^AST,
    mod:  ModId,
    file: string,
}

CgBackend :: enum { C }

Context :: struct {
    // ASTRA-6.2 Count front-end diagnostics and cap output on badly damaged files.
    source_errors: int,
    program_name:       string,
    debug:              bool,
    backend:            CgBackend,

    exprs:              [dynamic]Expr,
    stmts:              [dynamic]Stmt,
    items:              [dynamic]Item,
    mods:               [dynamic]Module,

    types:              [dynamic]Type,
    objs :              [dynamic]Object,
    // OPUS-5.6: structural types by hash, so intern_type doesn't walk every type
    interned:           map[u64][dynamic]TypeId,

    // expression types
    tc_types:           map[ExprId]TypeId,

    // refs
    item_objects:       map[ItemId]ObjId,
    stmt_objects:       map[StmtId]ObjId,
    expr_objects:       map[ExprId]ObjId,
    
    item_types:         map[ItemId]TypeId,
    stmt_types:         map[StmtId]TypeId,
    expr_types:         map[ExprId]TypeId,

    object_modules:     map[ObjId]ModId,
    type_modules:       map[TypeId]ModId,

    const_values: map[ObjId]ExprId,
    const_folded: map[ObjId]bool, // OPUS-5.6: const_values holds the worked out literal
    // ASTRA-6.2 Key labels by the statement they name, including switch lowering to IfElse.
    control_labels: map[StmtId]string,
    jump_targets: map[StmtId]StmtId,
    
    fn_scopes:          map[ItemId]Scope,
    literal_scopes:     map[ExprId]Scope,

    //                      template
    // ASTRA-6.2 FIX: Track specialization dependencies independently of module traversal,
    pending_functions: [dynamic]struct {template: TypeId, index, depth: int},
    generic_depth: int,
    fn_templates:       map[TypeId]FnTemplate,
    // generics instances
    call_instances:     map[ExprId]struct{ template, instance_ty: TypeId, instance_key: int},

    struct_templates:   map[TypeId]StructTemplate,

    base_mod:           ModuleScope,
    parsing:                                map[string]string,
    modules:                                map[string]ModId,
    // OPUS-5.6: one path per file, see module_path in main.odin
    module_paths:                           map[string]string, // path as resolved -> the path its module goes by
    module_files:                           map[string]string, // name on disk -> the path its module goes by
    entry_file:                             string,

    // codegen
    links:                                  [dynamic]string,

    spans: struct {
        exprs: map[ExprId]Span,
        stmts: map[StmtId]Span,
        items: map[ItemId]Span,
        // includes item decs + regular vardecs since both use ObjId
        objs_decs: map[ObjId]Span,
        ty_decs: map[TypeId]Span,
    },

    // for spans, and references, and what not
    files:                                  map[string]string,
}
FnTemplate :: struct {
    // ASTRA-6.2 FIX: Track implicit parameters as well as explicit turbofish slots,
    all_params: []TypeId,
    item: ItemId,
    mid: ModId,
    instances: [dynamic]FnInstance,
}
FnInstance :: struct{
        ty_args, args: []TypeId, // "key" - caller args to match
        ty_id: TypeId, // instance type id
        bindings: map[TypeId]TypeId,
        resolved_item: ItemId,
        resolved: bool 
    }
ty_from_name :: proc(name: string) -> TypeId {
    tid, ok := get_ctx().base_mod.types[name]
    if !ok do gala_panicf("compiler bug: builtin type \"%s\" missing from base module.", name)
    return tid
}
StructTemplate :: struct {
    item: ItemId,
    mid: ModId,

    // Generic parameter TypeIds, in declaration order.
    params: []TypeId,

    // Previously instantiated versions.
    instances: [dynamic]StructInstance,
}

StructInstance :: struct {
    args: []TypeId,
    ty_id: TypeId,
}
// ASTRA-6.2 Print one source line with a one-based byte column and a caret,
// including at EOF. Keep literal tabs in the prefix so tab stops line up.
source_excerpt :: proc(file: string, span: Span, message: string) {
    src, ok := get_ctx().files[file]
    if !ok {
        // OPUS-5.5: no file known: print the message alone, not ": message"
        if file == "" do fmt.eprintln(message)
        else do fmt.eprintfln("%s: %s", file, message)
        return
    }
    at := clamp(span.start, 0, len(src))
    line, start := 1, 0
    for i in 0..<at {
        if src[i] == '\n' { line += 1; start = i + 1 }
    }
    end := at
    for end < len(src) && src[end] != '\n' do end += 1
    if end > start && src[end-1] == '\r' do end -= 1
    fmt.eprintfln("%s:%d:%d: %s", file, line, at-start+1, message)
    fmt.eprintfln(" %5d | %s", line, src[start:end])
    fmt.eprint("       | ")
    for i in start..<min(at, end) {
        if src[i] == '\t' { fmt.eprint("\t") } else { fmt.eprint(" ") }
    }
    fmt.eprint("^")
    for _ in 1..<max(1, min(span.end, end)-at) do fmt.eprint("~")
    fmt.eprintln()
}

// OPUS-5.5: one format for every compile error, always on stderr:
//
//   file:line:col: error: message
//    line | source text
//         |     ^~~~
//
// A related place ("first declared here") follows as a note in the same
// layout with `note:`. An error with no source location prints
// `error: message` (gala_panic / gala_panicf). With no args, `format` is
// printed as is, so a message may contain `%` or braces.
@(private="file")
error_message :: proc(format: string, args: []any) -> string {
    return format if len(args) == 0 else fmt.tprintf(format, ..args)
}

@(private="file")
span_file :: proc(span: Span) -> string {
    return span.file_name if span.file_name != "" else current_file
}

// OPUS-5.5: print an error at a span and keep going (follow with notes, then
// exit with compile_error_exit). Most callers want compile_error.
report_error :: proc(span: Span, format: string, args: ..any) {
    message := error_message(format, args) // OPUS-5.5: built once, for the report and stderr
    lsp_note_diagnostic(span_file(span), span, .Error, message) // OPUS-5.5: kept for `galac check`
    source_excerpt(span_file(span), span, fmt.tprintf("error: %s", message)) // OPUS-5.5: uses message
}

// OPUS-5.5: a note that points at a second place for the error just reported.
compile_note :: proc(span: Span, format: string, args: ..any) {
    message := error_message(format, args) // OPUS-5.5: built once, for the report and stderr
    lsp_note_diagnostic(span_file(span), span, .Note, message) // OPUS-5.5: kept for `galac check`
    source_excerpt(span_file(span), span, fmt.tprintf("note: %s", message)) // OPUS-5.5: uses message
}

// OPUS-5.5: every exit caused by a compile error goes through here, so
// `galac check` (what the language server runs) can print what it found
// before the process ends.
// ASTRA-6.2 Distinguish a fatal phase exit from a completed diagnostic traversal.
lsp_fatal_diagnostic := false
gala_exit :: proc(code: int) -> ! {
    lsp_fatal_diagnostic = lsp_checking
    if lsp_checking do lsp_write_report(finished = false) // OPUS-5.5
    os.exit(code) // OPUS-5.5
}

// OPUS-5.5: end compilation after report_error (and any notes).
compile_error_exit :: proc() -> ! {
    gala_exit(1) // OPUS-5.5: was os.exit
}

// OPUS-5.5: the usual case: report an error at a span and stop.
compile_error :: proc(span: Span, format: string, args: ..any) -> ! {
    report_error(span, format, ..args)
    compile_error_exit()
}

source_error :: proc(span: Span, message: string) {
    lsp_note_diagnostic(span.file_name, span, .Error, message) // OPUS-5.5: kept for `galac check`
    source_excerpt(span.file_name, span, fmt.tprintf("error: %s", message))
    get_ctx().source_errors += 1
    // ASTRA-6.2 The editor collects all lexer and parser errors in one traversal.
    if !lsp_checking && get_ctx().source_errors >= 20 {
        fmt.eprintln("Stopping after 20 errors.")
        gala_exit(1) // OPUS-5.5: was os.exit
    }
}

// ASTRA-6.2 Preserve existing highlight call sites while using Gala locations.
highlight_lines_file_name :: proc(file_name: string, span: Span, loc := #caller_location) {
    file := span.file_name if span.file_name != "" else file_name
    source_excerpt(file, span, "")
}
highlight_lines_struct :: proc(span: Span, loc := #caller_location) {
    highlight_lines_file_name(current_file, span, loc)
}
highlight_lines :: proc {
    highlight_lines_file_name,
    highlight_lines_struct,
}
new_stmt :: proc(stmt:=Stmt{}) -> StmtId {
    get_ctx := cast(^Context)context.user_ptr
    append(&get_ctx.stmts, stmt);
    return StmtId(len(get_ctx.stmts)-1)
}
new_expr :: proc(expr:=Expr{}) -> ExprId {
    get_ctx := cast(^Context)context.user_ptr
    append(&get_ctx.exprs, expr);
    return ExprId(len(get_ctx.exprs)-1)
}
new_item :: proc(item:=Item{}) -> ItemId {
    get_ctx := cast(^Context)context.user_ptr
    append(&get_ctx.items, item);
    return ItemId(len(get_ctx.items)-1)
}
get :: proc {
    get_expr,
    get_stmt,
    get_item,
    get_obj,
    get_type,
}
get_ctx :: proc() -> ^Context {
    return cast(^Context)context.user_ptr;
}
get_expr :: proc(id: ExprId) -> ^Expr {
    get_ctx := cast(^Context)context.user_ptr
    assert(int(id) < len(get_ctx.exprs));
    return &get_ctx.exprs[id]
}
get_stmt :: proc(id: StmtId) -> ^Stmt {
    get_ctx := cast(^Context)context.user_ptr
    assert(int(id) < len(get_ctx.stmts));
    return &get_ctx.stmts[id]
}
get_item :: proc(id: ItemId) -> ^Item {
    get_ctx := cast(^Context)context.user_ptr
    assert(int(id) < len(get_ctx.items));
    return &get_ctx.items[id]
}
get_type :: proc(id: TypeId) -> ^Type {
    ctx := cast(^Context)context.user_ptr
    assert(int(id) < len(ctx.types));
    return &ctx.types[id]
}
get_obj :: proc(id: ObjId) -> ^Object {
    get_ctx := cast(^Context)context.user_ptr
    assert(int(id) < len(get_ctx.objs));
    return &get_ctx.objs[id]
}
debug :: proc(args: ..any) {
    if !get_ctx().debug do return
    fmt.print(..args)
}

debugln :: proc(args: ..any) {
    if !get_ctx().debug do return
    fmt.println(..args)
}

debugf :: proc(format: string, args: ..any) {
    if !get_ctx().debug do return
    fmt.printf(format, ..args)
}

debugfln :: proc(format: string, args: ..any) {
    if !get_ctx().debug do return
    fmt.printfln(format, ..args)
}
get_span :: proc {
    get_span_expr,
    get_span_stmt,
    get_span_item,
    get_span_obj,
    get_span_ty,
}
get_span_expr :: proc(id: ExprId) -> Span {
    get_ctx := get_ctx()
    s, ok := get_ctx.spans.exprs[id]
    if !ok {
        panic(fmt.tprintf("get_span_expr: no span recorded for %v", id))
    }
    if s.file_name == "" {
        debugln(get(id))
        panic("has no file")
    }
    return s
}

get_span_stmt :: proc(id: StmtId) -> Span {
    get_ctx := get_ctx()
    s, ok := get_ctx.spans.stmts[id]
    if !ok {
        panic(fmt.tprintf("get_span_stmt: no span recorded for %v", id))
    }
    if s.file_name == "" {
        debugln(get(id))
        panic("has no file")
    }
    return s
}

get_span_item :: proc(id: ItemId) -> Span {
    get_ctx := get_ctx()
    s, ok := get_ctx.spans.items[id]
    if !ok {
        panic(fmt.tprintf("get_span_item: no span recorded for %v", id))
    }
    if s.file_name == "" {
        debugln(get(id))
        panic("has no file")
    }
    return s
}

get_span_obj :: proc(id: ObjId) -> Span {
    get_ctx := get_ctx()
    s, ok := get_ctx.spans.objs_decs[id]
    if !ok {
        fmt.println(get_obj(id)^);
        panic(fmt.tprintf("get_span_obj: no span recorded for %v", id))
    }
    if s.file_name == "" {
        debugln(get(id))
        panic("has no file")
    }
    return s
}
get_span_ty :: proc(id: TypeId) -> Span {
    get_ctx := get_ctx()
    s, ok := get_ctx.spans.ty_decs[id]
    if !ok {
        fmt.println(get_type(id)^);
        panic(fmt.tprintf("get_span_ty: no span recorded for %v", id))
    }
    if s.file_name == "" {
        debugln(get(id))
        panic("has no file")
    }
    return s
}
// OPUS-5.5: errors without a source location. Same `error:` prefix and
// stream (stderr) as compile_error; was plain text on stdout.
gala_panic :: proc(args: ..any) -> ! {
    message := fmt.tprint(..args) // OPUS-5.5: built once, for the report and stderr
    lsp_note_diagnostic("", {}, .Error, message) // OPUS-5.5: kept for `galac check` (no location)
    fmt.eprintln("error:", message) // OPUS-5.5: stderr with `error:` prefix
    gala_exit(1) // OPUS-5.5: was os.exit
}
gala_panicf :: proc(f: string, args: ..any) -> ! {
    message := error_message(f, args) // OPUS-5.5: built once, for the report and stderr
    lsp_note_diagnostic("", {}, .Error, message) // OPUS-5.5: kept for `galac check` (no location)
    fmt.eprintln("error:", message) // OPUS-5.5: stderr with `error:` prefix
    gala_exit(1) // OPUS-5.5: was os.exit
}

gala_info :: proc(args: ..any) {
    fmt.println(..args)
}
gala_infof :: proc(f: string, args: ..any) {
    fmt.printfln(f, ..args)
}

// total lines, and "code" lines (non-blank, not a `//` comment line)
count_lines :: proc(src: string) -> (total, code: int) {
    rest := src
    for line in strings.split_lines_iterator(&rest) {
        total += 1
        t := strings.trim_space(line)
        if len(t) > 0 && !strings.has_prefix(t, "//") do code += 1
    }
    return
}

print_loc :: proc() {
    total, code, nfiles := 0, 0, 0
    for path, src in get_ctx().files {
        t, c := count_lines(src)
        total += t
        code  += c
        nfiles += 1
        if get_ctx().debug do fmt.printfln("  %6d  %s", c, path)
    }
    fmt.printfln("%d lines of gala (%d code) in %d files", total, code, nfiles)
}


@(private="file")
must_get :: proc(m: map[$K]$V, id: K, what: string, loc: runtime.Source_Code_Location) -> V {
    v, ok := m[id]
    if !ok {
        highlight_lines(get_span(id))
        gala_panicf("{} {} has no {} in {} ({})", typeid_of(K), id, what, loc, get(id))
    }
    return v
}

// ---- tc types (what the typechecker decided) ----
expr_ty :: proc(id: ExprId, loc := #caller_location) -> TypeId {
    return must_get(get_ctx().tc_types, id, "checked type", loc)
}
try_expr_ty :: proc(id: ExprId) -> (TypeId, bool) {
    return get_ctx().tc_types[id]
}
set_expr_ty :: proc(id: ExprId, ty: TypeId) {
    get_ctx().tc_types[id] = ty
}

// ---- resolver types ----
expr_res_ty :: proc(id: ExprId, loc := #caller_location) -> TypeId {
    return must_get(get_ctx().expr_types, id, "resolved type", loc)
}
stmt_res_ty :: proc(id: StmtId, loc := #caller_location) -> TypeId {
    return must_get(get_ctx().stmt_types, id, "resolved type", loc)
}
item_ty :: proc(id: ItemId, loc := #caller_location) -> TypeId {
    return must_get(get_ctx().item_types, id, "resolved type", loc)
}
try_item_ty :: proc(id: ItemId) -> (TypeId, bool) {
    return get_ctx().item_types[id]
}

// ---- objects ----
expr_obj :: proc(id: ExprId, loc := #caller_location) -> ObjId {
    return must_get(get_ctx().expr_objects, id, "object", loc)
}
try_expr_obj :: proc(id: ExprId) -> (ObjId, bool) {
    return get_ctx().expr_objects[id]
}
stmt_obj :: proc(id: StmtId, loc := #caller_location) -> ObjId {
    return must_get(get_ctx().stmt_objects, id, "object", loc)
}
try_stmt_obj :: proc(id: StmtId) -> (ObjId, bool) {
    return get_ctx().stmt_objects[id]
}
item_obj :: proc(id: ItemId, loc := #caller_location) -> ObjId {
    return must_get(get_ctx().item_objects, id, "object", loc)
}
try_item_obj :: proc(id: ItemId) -> (ObjId, bool) {
    return get_ctx().item_objects[id]
}

// ---- modules ----
obj_mod :: proc(id: ObjId, loc := #caller_location) -> ModId {
    return must_get(get_ctx().object_modules, id, "module", loc)
}
type_mod :: proc(id: TypeId, loc := #caller_location) -> ModId {
    return must_get(get_ctx().type_modules, id, "module", loc)
}

// ---- spans ----
expr_span :: proc(id: ExprId, loc := #caller_location) -> Span {
    return must_get(get_ctx().spans.exprs, id, "span", loc)
}
stmt_span :: proc(id: StmtId, loc := #caller_location) -> Span {
    return must_get(get_ctx().spans.stmts, id, "span", loc)
}
item_span :: proc(id: ItemId, loc := #caller_location) -> Span {
    return must_get(get_ctx().spans.items, id, "span", loc)
}
obj_span :: proc(id: ObjId, loc := #caller_location) -> Span {
    return must_get(get_ctx().spans.objs_decs, id, "span", loc)
}
type_span :: proc(id: TypeId, loc := #caller_location) -> Span {
    return must_get(get_ctx().spans.ty_decs, id, "span", loc)
}
