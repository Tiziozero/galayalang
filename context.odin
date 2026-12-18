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
    program_name:       string,
    debug:              bool,
    backend:            CgBackend,

    exprs:              [dynamic]Expr,
    stmts:              [dynamic]Stmt,
    items:              [dynamic]Item,
    mods:               [dynamic]Module,

    types:              [dynamic]Type,
    objs :              [dynamic]Object,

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
    jump_targets: map[StmtId]StmtId,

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
FileLine :: struct {
    line_number: int,
    line:        string,
    start:       int, // byte offset of this line's first char in the source
    end:         int, // byte offset one past this line's last char (exclusive, no \n)
}

get_file_lines :: proc(file_name: string, span: Span, loc:=#caller_location) -> []FileLine {
    allocator := context.allocator
    src, ok := get_ctx().files[file_name]
    if !ok {
        debugln(loc)
        debugln("get_file_lines: unknown file:", file_name, span)
        panic(fmt.tprintf("get_file_lines: unknown file %q", file_name))
    }
    if span.start < 0 || span.end > len(src) || span.start > span.end {
        debugln(loc)
        panic(fmt.tprintf("get_file_lines: invalid span %v for file %q (len %d)", span, file_name, len(src)))
    }

    lines := make([dynamic]FileLine, allocator)
    line_no := 1
    line_start := 0

    for i := 0; i <= len(src); i += 1 {
        at_end := i == len(src)
        is_newline := !at_end && src[i] == '\n'

        if is_newline || at_end {
            line_end := i
            byte_range_hits_span := line_start <= span.end && line_end >= span.start
            if byte_range_hits_span {
                append(&lines, FileLine{line_no, src[line_start:line_end], line_start, line_end})
            }
            if at_end do break
            line_no += 1
            line_start = i + 1
        }
    }

    return lines[:]
}

highlight_lines_file_name :: proc(file_name:string, span:Span, loc := #caller_location) {
    f := file_name
    fmt.println(loc)
    fmt.printfln("in \"%s\":", f);
    lines := get_file_lines(f, span);
    print_lines(lines, span);
}
highlight_lines_span :: proc(span:Span, loc := #caller_location) {
    f := current_file
    fmt.println(loc)
    fmt.printfln("in \"%s\":", f);
    lines := get_file_lines(f, span);
    print_lines(lines, span);
}
highlight_lines_struct :: proc(span:Span, loc := #caller_location) {
    f := span.file_name
    fmt.println(loc)
    fmt.printfln("in \"%s\":", span.file_name);
    lines := get_file_lines(f, span, loc);
    print_lines(lines, span);
}
highlight_lines :: proc {
    highlight_lines_file_name,
    highlight_lines_struct,
}
print_lines :: proc(lines: []FileLine, highlight: Span ) {
    has_highlight := highlight.start != highlight.end

    for l in lines {
        fmt.printfln(" %5d | %s", l.line_number, l.line)
        if !has_highlight do continue

        // does the highlight span touch this line at all?
        overlaps := highlight.start < l.end && highlight.end > l.start
        if !overlaps do continue

        // clip the span to this line's bounds, then convert to column offsets
        col_start := max(highlight.start, l.start) - l.start
        col_end   := min(highlight.end, l.end) - l.start
        if col_end <= col_start {
            col_end = col_start + 1 // guarantee at least one caret
        }

        gutter := "       | " // 5 digits + " | " prefix width, matches "%5d | "
        builder := strings.builder_make(context.allocator)
        strings.write_string(&builder, gutter)
        for _ in 0..<col_start {
            strings.write_rune(&builder, ' ')
        }
        for _ in 0..<(col_end - col_start) {
            strings.write_rune(&builder, '^')
        }
        fmt.println(strings.to_string(builder))
    }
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
gala_panic :: proc(args: ..any) -> ! {
    fmt.println(..args)
    // panic("");
    os.exit(1);
}
gala_panicf :: proc(f: string, args: ..any) -> ! {
    fmt.printfln(f, ..args)
    // panic("");
    os.exit(1);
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
