package main

import "core:fmt"
import "core:strings" // fold_const_int trims messages

// Permit inferred type parameters in function inputs.
INFERRED_GENERICS_ENABLED :: true

ObjectKind :: enum {
    Invalid,
    FunctionSymbol, // functions
    Variable,
    Argument,
    LoopVariable,
    Constant, // `NAME :: expr`, inlined at every use (see inline_constant)
}

ReadOnly :: enum {
    No,
    Argument,
    LoopVar,
    Function,
    Constant,
}

Object :: struct {
    kind: ObjectKind,
    name: string,
    type: Maybe(TypeId),
    read_only: ReadOnly,
}

// defined here because scopes need it
Scope :: struct {
    // Function literals can see module values but cannot capture locals.
    is_module: bool,
    objects:        map[string]ObjId,
    types:          map[string]TypeId,
    obj_forward:   map[string]ObjId,
    ty_forward:    map[string]TypeId,
    ty_pending:     map[string]ItemId, // for type aliases resolution
    parent:         ^Scope,
}

ModuleScope :: struct {
    using scope: Scope,
    obj_exports:   map[string]ObjId,
    ty_exports:    map[string]TypeId,
}

// Shadowing is forbidden across both namespaces and every parent scope.
find_declaration :: proc(scope: ^Scope, n: string) -> (first: Span, found: bool) {
    for s := scope; s != nil; s = s.parent {
        if id, ok := s.types[n]; ok       do return get_span(id), true // first declaration's span
        if id, ok := s.objects[n]; ok     do return get_span(id), true
        if id, ok := s.ty_forward[n]; ok  do return get_span(id), true
        if id, ok := s.obj_forward[n]; ok do return get_span(id), true
        if id, ok := s.ty_pending[n]; ok  do return get_span(id), true
    }
    return {}, false // not declared
}

@(private="file")
add_object :: proc(o: Object, span: Span) -> ObjId {
    ctx := get_ctx()
    assert(o.kind != .Invalid)
    assert(len(o.name) > 0)
    append(&ctx.objs, o)
    id := ObjId(len(ctx.objs) - 1)
    ctx.object_modules[id] = current_module_id
    ctx.spans.objs_decs[id] = span
    return id
}

@(private="file")
add_type :: proc(t: Type, span: Span) -> TypeId {
    ctx := get_ctx()
    assert(t.kind != .Invalid)
    assert(len(t.name) > 0)
    append(&ctx.types, t)
    id := TypeId(len(ctx.types) - 1)
    ctx.type_modules[id] = current_module_id
    ctx.spans.ty_decs[id] = span
    return id
}
// Names share one namespace and can't shadow, so parents are checked too.
check_undeclared :: proc(s: ^Scope, name: string, span: Span, loc := #caller_location) {
    first, found := find_declaration(s, name) // error first, then a note
    if !found do return
    debugln(loc)
    // error first, then a note at the earlier declaration
    report_error(span, "\"%s\" is already declared (shadowing isn't allowed).", name)
    compile_note(first, "\"%s\" is declared here.", name)
    compile_error_exit()
}

new_object :: proc(s: ^Scope, o: Object, span: Span) -> ObjId {
    check_undeclared(s, o.name, span)
    id := add_object(o, span)
    s.objects[o.name] = id
    return id
}

new_type :: proc(s: ^Scope, t: Type, span: Span) -> TypeId {
    check_undeclared(s, t.name, span)
    id := add_type(t, span)
    s.types[t.name] = id
    return id
}

new_object_fd :: proc(s: ^ModuleScope, o: Object, span: Span) -> ObjId {
    check_undeclared(s, o.name, span)
    id := add_object(o, span)
    s.obj_forward[o.name] = id
    return id
}

new_type_fd :: proc(s: ^ModuleScope, t: Type, span: Span) -> TypeId {
    check_undeclared(s, t.name, span)
    id := add_type(t, span)
    s.ty_forward[t.name] = id
    return id
}

scope_get_object :: proc(s: ^Scope, n: string) -> (ObjId, bool) {
    scope := s
    for scope != nil {
        id, ok := scope.objects[n]
        if ok { return id, true }
        // Include forward declarations.
        id, ok = scope.obj_forward[n]
        if ok { return id, true }
        scope = scope.parent
    }
    return 0, false
}

// silent lookup: a miss is a normal answer here (see TypeIdOf)
scope_find_type :: proc(s: ^Scope, n: string) -> (TypeId, bool) {
    scope := s
    for scope != nil {
        id, ok := scope.types[n]
        if ok { return id, true }
        // Include forward declarations.
        id, ok = scope.ty_forward[n]
        if ok { return id, true }
        if aid, ok := scope.ty_pending[n]; ok {
            return resolve_alias(scope, aid), true
        }
        scope = scope.parent
    }
    return 0, false
}

// Like scope_find_type, but a miss is a compile error.
lookup_type :: proc(s: ^Scope, name: string, span: Span) -> TypeId {
    if tid, ok := scope_find_type(s, name); ok {
        lsp_note_type_use(span, name, tid) // for the language server's go to definition
        return tid
    }
    compile_error(span, "Type \"%s\" doesn't exist.", name)
}

// shared by every "this name is used twice" error: the error points
// at the second use, a note at the first.
duplicate_name_error :: proc(dup, first: Span, message: string) -> ! {
    report_error(dup, message)
    compile_note(first, "First declared here.")
    compile_error_exit()
}

// ---------------------------------------------------------------------------
// Constants
// ---------------------------------------------------------------------------
//
// `NAME :: expr` stores the PRISTINE value expr in ctx.const_values (it is never
// resolved itself). Every use of NAME gets a fresh clone of it, resolved in the
// scope of the module that declared the constant, written over the use site's
// ExprId. Nested constants (TWO_HUNDRED :: HUNDRED * 2) inline recursively, and
// cycles are caught by const_active.
// a value that comes down to one number, bool or string replaces the
// stored expression on first use (resolved_constant), so it's worked out once.
//
// Spans: the node at the use site keeps the use site's span (errors point at
// where the constant was used). Cloned children keep the declaration's spans.

const_active:     map[ObjId]bool
// module id -> its scope while that module is being resolved. After that,
// ctx.mods[mid].declarations is the up-to-date copy.
resolving_scopes: map[ModId]^Scope

const_decl_scope :: proc(oid: ObjId) -> ^Scope {
    mid := obj_mod(oid)
    if sc, ok := resolving_scopes[mid]; ok do return sc
    return &get_ctx().mods[mid].declarations.scope
}

// Use the same recursion guard for declaration checks and use-site expansion.
checked_constant :: proc(oid: ObjId, span: Span) -> ExprId {
    if const_active[oid] {
        compile_error(span, "Constant \"%s\" is defined in terms of itself.", get_obj(oid).name)
    }
    const_active[oid] = true
    defer delete_key(&const_active, oid)
    return resolved_constant(oid)
}

// a resolved copy of a constant's value. The first time, a value that
// comes down to one literal replaces the expression, so `B :: A + A` is worked
// out once instead of copying all of A at every use.
resolved_constant :: proc(oid: ObjId) -> ExprId {
    ctx := get_ctx()
    source := ctx.const_values[oid]
    cloned := clone_expr(ctx, source)
    resolve_expr(const_decl_scope(oid), cloned)
    if ctx.const_folded[oid] do return cloned

    const_overflow = ""
    lit, ok := const_literal(cloned)
    // `Y :: X + 100` with X : u8 : 200
    if !ok && const_overflow != "" do compile_error(get_span(source), "Constant \"%s\" overflows: %s", get_obj(oid).name, const_overflow)
    if !ok do return cloned
    folded, made := const_literal_expr(lit, get_span(source))
    if !made do return cloned
    ctx.const_values[oid] = folded
    ctx.const_folded[oid] = true
    cloned = clone_expr(ctx, folded)
    resolve_expr(const_decl_scope(oid), cloned)
    return cloned
}

// Overwrites the expression at use_id with a resolved copy of the constant's value.
inline_constant :: proc(use_id: ExprId, oid: ObjId) {
    ctx := get_ctx()
    cloned := checked_constant(oid, get_span(use_id))

    // node + resolver outputs move to the use site's id; its span is untouched
    ctx.exprs[use_id] = ctx.exprs[cloned]
    if t, ok := ctx.expr_types[cloned]; ok   do ctx.expr_types[use_id] = t
    if o, ok := ctx.expr_objects[cloned]; ok do ctx.expr_objects[use_id] = o
}

// ---------------------------------------------------------------------------
// Scopes and modules
// ---------------------------------------------------------------------------

new_scope :: proc(parent:^Scope=nil) -> Scope {
    s := Scope{}
    s.objects       = make(map[string]ObjId)
    s.types         = make(map[string]TypeId)
    s.ty_pending    = make(map[string]ItemId)
    s.parent = parent
    return s
}

new_module_scope :: proc(parent:^Scope=nil) -> ModuleScope {
    s := ModuleScope{}
    // Module values remain visible across function boundaries,
    s.scope = new_scope(parent)
    s.is_module = true
    s.obj_forward  = make(map[string]ObjId)
    s.ty_forward   = make(map[string]TypeId)
    return s
}

Module :: struct {
    declarations: ModuleScope,
    ast: ^AST,
    path: string,
}

// resolution is gonna be simple for now
// 1. forward declare names
// 2. resolve names within each item

import_obj :: proc(s: ^ModuleScope, name: string, oid: ObjId, span: Span) {
    // importing the exact same thing twice is harmless
    if existing, ok := s.objects[name]; ok && existing == oid do return
    check_undeclared(s, name, span)
    s.objects[name] = oid
}

import_type :: proc(s: ^ModuleScope, name: string, tid: TypeId, span: Span) {
    if existing, ok := s.types[name]; ok && existing == tid do return
    check_undeclared(s, name, span)
    s.types[name] = tid
}

forward_object :: proc(s: ^ModuleScope, id: ItemId, o: Object, span: Span, exported := true) -> ObjId {
    oid := new_object_fd(s, o, span)
    get_ctx().item_objects[id] = oid
    if exported do s.obj_exports[o.name] = oid
    return oid
}

forward_type :: proc(s: ^ModuleScope, id: ItemId, name: string, kind: TypeKind) {
    tid := new_type_fd(s, {kind=kind, name=name}, get_span(id))
    get_ctx().item_types[id] = tid
    s.ty_exports[name] = tid
}

// A forward import also exposes the same selected declarations to importers.
resolve_import :: proc(s: ^ModuleScope, id: ItemId, reexport: bool) {
    ctx := get_ctx()
    imp := get_item(id).(Import)
    span := get_span(id)
    resolved := handle_file(ctx.mods[current_module_id].path, imp.fname)
    mid, ok := ctx.modules[resolved]
    if !ok do compile_error(span, "Module \"%s\" isn't available (missing file or cyclic import).", imp.fname)
    decs := ctx.mods[mid].declarations
    if imp.imports_all {
        for name, oid in decs.obj_exports {
            import_obj(s, name, oid, span)
            if reexport do s.obj_exports[name] = oid
        }
        for name, tid in decs.ty_exports {
            import_type(s, name, tid, span)
            if reexport do s.ty_exports[name] = tid
        }
        return
    }
    for name in imp.symbols {
        oid, is_obj := decs.obj_exports[name]
        tid, is_ty := decs.ty_exports[name]
        if is_obj {
            import_obj(s, name, oid, span)
            if reexport do s.obj_exports[name] = oid
        }
        if is_ty {
            import_type(s, name, tid, span)
            if reexport do s.ty_exports[name] = tid
        }
        if !is_obj && !is_ty {
            compile_error(span, "Module \"%s\" has no exported symbol \"%s\".", imp.fname, name)
        }
    }
}

forward_items :: proc(s: ^ModuleScope, items: []ItemId) {
    ctx := get_ctx()
    for id in items {
        #partial switch i in get_item(id) {
        case FnDec:
            // main is visible only in the module that declares it.
            _ = forward_object(s, id, {kind=.FunctionSymbol, name=i.name, read_only=.Function}, i.span, i.name != "main")
        case ExternFnDec:
            _ = forward_object(s, id, {kind=.FunctionSymbol, name=i.name, read_only=.Function}, i.span)
        case ConstDec: {
            oid := forward_object(s, id, {kind=.Constant, name=i.name, read_only=.Constant}, get_span(id))
            ctx.const_values[oid] = i.value
        }
        case GlobalVarDec:
            _ = forward_object(s, id, {kind=.Variable, name=i.name, read_only=.No}, get_span(id))
        case StructDec:
            forward_type(s, id, i.name, TypeKind.Union if i.is_union else TypeKind.Struct)
            get_type(ctx.item_types[id]).structure.is_generic = len(i.generics) != 0
        case EnumDec:
            forward_type(s, id, i.name, .Enum)
        case Import:  resolve_import(s, id, false)
        case Forward: resolve_import(s, i.i, true)
        case TypeAlias: {
            check_undeclared(s, i.new_name, get_span(id))
            s.ty_pending[i.new_name] = id
        }
        case ComptimeAssert: {} // declares nothing; checked in resolve_module_ast
        case: debugln(i); panic("impl")
        }
    }
}
alias_active: map[ItemId]bool
// Resolved on first use, like ensure_const for constants.
resolve_alias :: proc(s: ^Scope, id: ItemId) -> TypeId {
    a := get(id).(TypeAlias)
    if t, done := s.types[a.new_name]; done do return t
    if alias_active[id] {
        compile_error(get_span(id), "Type alias \"%s\" is cyclic.", a.new_name)
    }
    if ts_is_generic(a.ty) {
        compile_error(get_span(id), "Can't have generics in type aliases.")
    }
    alias_active[id] = true
    // no_declare_generic: an alias has nowhere to bind a `$T`
    t := resolve_type_specifier(s, a.ty, allow_generic_dec = false)
    delete_key(&alias_active, id)
    delete_key(&s.ty_pending, a.new_name)
    s.types[a.new_name] = t
    return t
}

// Named and anonymous aggregates use the same duplicate and member checks.
resolve_fields :: proc(s: ^Scope, fields: []StructField, kind: string, span: Span, name := "") -> []Field {
    if len(fields) == 0 do compile_error(span, "A %s needs at least one field.", kind)
    declared: map[string]Span
    defer delete(declared)
    out := make([]Field, len(fields))
    for f, i in fields {
        if first, dup := declared[f.name]; dup {
            if name == "" {
                duplicate_name_error(f.span, first, fmt.tprintf("Duplicate name \"%s\" in %s.", f.name, kind))
            } else if kind == "struct" {
                duplicate_name_error(f.span, first, fmt.tprintf("Duplicate field \"%s\" in struct %s.", f.name, name))
            } else {
                duplicate_name_error(f.span, first, fmt.tprintf("Duplicate name \"%s\" in union %s.", f.name, name))
            }
        }
        declared[f.name] = f.span
        ty := resolve_type_specifier(s, f.t, false)
        what := fmt.tprintf("\"%s\" in a %s", f.name, kind) if name == "" else fmt.tprintf("Field \"%s\" of %s %s", f.name, kind, name)
        check_member_type(ty, f.span, what)
        out[i] = {f.name, ty}
    }
    return out
}

// the type of `union tagged { ... }`. Laid out exactly like a named
// `union Name tagged` (struct { $discriminant: enum, $payload: union }), but
// anonymous, so it is interned: every `union tagged` with the same variants
// (names, types, order) is one TypeId, as for anonymous structs and unions.
// It is never equal to a named union, tagged or not, or to `union { ... }`.
anonymous_tagged_union :: proc(variants: []Field) -> TypeId {
    members := make([]EnumVariant, len(variants))
    for v, i in variants do members[i] = EnumVariant{name = v.name, value = i64(i)}
    tag := intern_type({kind = .Enum, enumeration = {
        is_anonymous = true,
        base         = ty_from_name("i64"), // what a named tagged union's tag gets
        variants     = members,
    }})
    payload := intern_type({kind = .Union, union_fields = variants})
    fields := make([]Field, 2)
    fields[0] = Field{TAGGED_DISCRIMINANT, tag}
    fields[1] = Field{TAGGED_STORAGE, payload}
    return intern_type({kind = .Struct, structure = {fields = fields, is_anonymous = true}})
}

resolve_type_specifier :: proc(s: ^Scope, t: TypeSpecifier, allow_generic_dec: bool, loc := #caller_location) -> TypeId {
    #partial switch k in t {
    case GenericSpecifier: {
        if !INFERRED_GENERICS_ENABLED {
            debugln(loc)
            compile_error(k.span, "Inferred generics (`${}`) are disabled. Declare `{}` in `::<...>` and refer to it by name.", k.name, k.name)
        }
        if ! allow_generic_dec {
            debugln(loc)
            compile_error(k.span, "Declare $%s in a function input or use an existing type parameter by name.", k.name)
        }
        // return new generic type - do not intern
        return new_generic_param(s, {name=k.name, span=k.span});
    }
    case AnySpecifier: {
        return intern_type({kind=.Any})
    }
    case SliceSpecifier: {
        debugln(t)
        debugln(loc)
        base := resolve_type_specifier(s, k.base^, allow_generic_dec)
        return intern_type({kind=.Slice, slice={type=base}})
    }
    case BaseType: { // will get declared type id
        ty := lookup_type(s, string(k.ident), k.span)
        reject_bare_generic(ty, k.span)
        return ty
    }
    case PointerType: {
        id := resolve_type_specifier(s, k.ptr^, allow_generic_dec)
        return intern_type({kind=.Pointer, ptr=id})
    }
    case FixedArreySpecifier: {
        id := resolve_type_specifier(s, k.base^, allow_generic_dec)
        check_member_type(id, type_specifier_span(k.base^), "An array element")
        // plain size from the parser, or a constant expression folded here
        size := resolve_array_size(s, k.size, k.size_expr, type_specifier_span(t))
        return intern_type({kind=.FixedSizeArray,
            fixed_size_array={type=id, size=size}})
    }
    case FnSpecifier: {
        if !allow_generic_dec {
            if ts_is_generic(t) {
                compile_error(k.span, "can't declare generics here.")
            }
        }
        ty := Type{};
        ty.kind = .Function
        declared: map[string]struct{t: TypeId, span: Span}
        fields := make([]FnParam, len(k.params))
        for a, i in k.params {
            if a.default != nil {
                compile_error(a.span, "Function types can't have default parameters.")
            }
            if f, d := declared[a.name]; d {
                duplicate_name_error(a.span, f.span, fmt.tprintf("Duplicate name \"%s\".", a.name))
            }
            assert(a.default == nil)
            t := resolve_type_specifier(s, a.t, allow_generic_dec)
            arg := FnParam{a.name, t}
            fields[i] = arg
            declared[a.name] = {t, a.span}
        }
        ty.fn.args = fields
        if k.is_variadic {
            ty.fn.is_variadic = true
            ty.fn.variadic_ty = resolve_type_specifier(s, k.variadic_ty, allow_generic_dec)
            // Preserve the variadic slice ABI in function types,
            ty.fn.effective_variadic_ty = slice_from(ty.fn.variadic_ty)
        }
        if rt, ok := k.ret_ty.(TypeSpecifier); ok {
            ty.fn.ret_ty = resolve_type_specifier(s, rt, false) // no generic type in return at all
        } else {
            ty.fn.ret_ty = intern_type({kind=.Void})
        }
        return new_fn_type(ty)

    }
    case GenericInstSpecifier: {
        tid := lookup_type(s, k.name, k.span)
        if get_type(tid).kind != .Struct && get_type(tid).kind != .Union {
            compile_error(k.span, "\"{}\" is not a generic struct or union.", k.name)
        }
        if _, has := get_ctx().struct_templates[tid]; !has {
            compile_error(k.span, "Type \"{}\" is used before it's resolved.", k.name)
        }
        args := make([]TypeId, len(k.args))
        for a, i in k.args {
            // `Box::<$T>` in a fn signature declares T, same as a bare `$T` would
            args[i] = resolve_type_specifier(s, a, allow_generic_dec)
        }
        return instantiate_aggregate(tid, args, k.span)
    }
    case ResultsSpecifier:
        parts := make([]TypeId, len(k.types))
        for part, i in k.types {
            parts[i] = resolve_type_specifier(s, part, false)
            if is_void(parts[i]) do compile_error(type_specifier_span(part), "A result slot cannot have type void.")
        }
        return intern_type({kind=.Results, results=parts})
    case StructSpecifier: {
        // anonymous struct: structural, so it is interned (see intern_type)
        if ts_is_generic(t) {
            compile_error(k.span, "Anonymous structs can't be generic.")
        }
        fields := resolve_fields(s, k.fields, "struct", k.span)
        return intern_type({kind = .Struct, structure = {
            fields       = fields,
            is_generic   = false,
            is_anonymous = true,
        }})
    }
    case UnionSpecifier: {
        if ts_is_generic(t) {
            compile_error(k.span, "Unions can't be generic.")
        }
        fields := resolve_fields(s, k.fields, "union", k.span)
        if k.tagged do return anonymous_tagged_union(fields)
        return intern_type({kind = .Union, union_fields = fields})
    }
    case EnumSpecifier: {
        // anonymous enum: structural, so it is interned like anonymous structs/unions
        base, variants := resolve_enum_body(s, k.backing, k.members, k.span, "enum")
        return intern_type({kind = .Enum, enumeration = {
            is_anonymous = true,
            base         = base,
            variants     = variants,
        }})
    }
    case: debugln(t); panic("impl")
    }
    panic("impl");
}

new_generic_param :: proc(s: ^Scope, a: GenericParam) -> TypeId{
    t := Type{kind=.Generic, name=a.name};
    return new_type(s, t, a.span)
}
// checks normal parameters and then makes sure all parameters after that have a default value.
// all parameters afetr a default one must have a value.
split_params :: proc(params: []FnDecParam) -> (fixed, defaults: []FnDecParam) {
    split := len(params)
    for p, i in params {
        if p.default != nil {
            split = i
            break
        }
    }
    for p in params[split:] {
        if p.default == nil {
            compile_error(p.span, "Parameter \"{}\" has no default value but follows one that does.", p.name)
        }
    }
    return params[:split], params[split:]
}
// Defaults cannot see parameter values. A default whose declared type depends
// on a type parameter must be resolved and checked on a fresh instance copy.
resolve_default_params :: proc(decl_scope, fn_scope: ^Scope, params: []FnDecParam) -> []FnDefaultParam {
    out := make([]FnDefaultParam, len(params))
    for a, i in params {
        expr := a.default.(ExprId)
        ty: TypeId
        if !a.inferred {
            if ts_is_generic(a.t) {
                compile_error(a.span, "Default parameter \"%s\" cannot declare a type parameter. Use an existing type, or use := to infer the default's type.", a.name)
            }
            ty = resolve_type_specifier(fn_scope, a.t, false)
        }
        if a.inferred || !is_generic(ty) do resolve_expr(decl_scope, expr)
        oid := declare_argument(fn_scope, a.name, ty, a.span)
        if a.inferred do get_obj(oid).type = nil
        out[i] = {a.name, ty, a.inferred, expr, oid}
    }
    return out
}

ts_is_generic :: proc(t: TypeSpecifier) -> bool {
    switch k in t {
    case EnumSpecifier: return false // no, not really. no.
    case BaseType, AnySpecifier:
        return false

    case GenericSpecifier:
        return true

    case PointerType:
        return ts_is_generic(k.ptr^)

    case SliceSpecifier:
        return ts_is_generic(k.base^)

    case FixedArreySpecifier:
        return ts_is_generic(k.base^)

    case GenericInstSpecifier:
        // Node::<$T> is generic, Node::<i32> is not
        for arg in k.args {
            if ts_is_generic(arg) do return true
        }
        return false

    case FnSpecifier:
        for params in k.params {
            if ts_is_generic(params.t) do return true
        }
        if ret, ok := k.ret_ty.?; ok {
            if  ts_is_generic(ret) do return true
        }
        if k.is_variadic {
            if ts_is_generic(k.variadic_ty) do return true
        }
        return false

    case ResultsSpecifier:
        for part in k.types do if ts_is_generic(part) do return true
        return false
    case StructSpecifier:
        for f in k.fields {
            if ts_is_generic(f.t) do return true
        }
        return false

    case UnionSpecifier:
        for f in k.fields {
            if ts_is_generic(f.t) do return true
        }
        return false
    }
    return false // nil union
}

signature_is_generic :: proc(sig: FnDecSignature) -> bool {
    if len(sig.generics) > 0 do return true
    for a in sig.params {
        if ts_is_generic(a.t) do return true
    }
    if ts, ok := sig.ret_ty.(TypeSpecifier); ok {
        if ts_is_generic(ts) {
            compile_error(type_specifier_span(ts), "Can't specify Generic Type in return type.")
        }
    }
    if sig.is_variadic {
        if ts_is_generic(sig.variadic_ty) do return true
    }
    return false
}
// Retain lexical type bindings without importing enclosing stack variables,
literal_decl_scope :: proc(s: ^Scope) -> Scope {
    visible := new_scope()
    for outer := s; outer != nil; outer = outer.parent {
        if outer.is_module {
            visible.parent = outer
            break
        }
        for name, tid in outer.types {
            if name not_in visible.types do visible.types[name] = tid
        }
    }
    return visible
}

declare_argument :: proc(s: ^Scope, name: string, ty: TypeId, span: Span) -> ObjId {
    return new_object(s, {kind=.Argument, read_only=.Argument, name=name, type=ty}, span)
}

resolve_function_signature :: proc(s: ^Scope, sig: FnDecSignature, generic, is_extern: bool) -> (TypeId, Scope) {
    ty := Type{kind=.Function}
    ty.fn.is_extern = is_extern
    ty.fn.is_generic = generic
    fn_scope := new_scope(s)
    if generic {
        debugln(sig)
        ty.fn.type_args = make([]FnParam, len(sig.generics))
        for a, i in sig.generics {
            ty.fn.type_args[i] = {a.name, new_generic_param(&fn_scope, a)}
        }
    }
    fixed, defaults := split_params(sig.params)
    if is_extern && sig.is_variadic && len(fixed) == 0 {
        compile_error(sig.variadic_param_span, "A C variadic function needs a fixed parameter.")
    }
    if is_extern && len(defaults) > 0 {
        compile_error(defaults[0].span, "Extern functions can't have default parameters.")
    }

    args := make([]FnParam, len(fixed))
    for a, i in fixed {
        assert(!a.inferred);
        assert(a.default == nil)
        t := resolve_type_specifier(&fn_scope, a.t, allow_generic_dec=generic)
        declare_argument(&fn_scope, a.name, t, a.span)
        args[i] = {a.name, t}
    }
    ty.fn.args = args;

    ty.fn.default_args = resolve_default_params(s, &fn_scope, defaults)

    if sig.is_variadic {
        t := resolve_type_specifier(&fn_scope, sig.variadic_ty, allow_generic_dec=generic)
        effective_var_ty := t
        if !is_extern {
            effective_var_ty = slice_from(t)
        }
        declare_argument(&fn_scope, sig.variadic_param_name, effective_var_ty, sig.variadic_param_span)
        ty.fn.is_variadic = true
        ty.fn.variadic_ty = t
        ty.fn.effective_variadic_ty = effective_var_ty
        ty.fn.variadic_name = sig.variadic_param_name
    }

    rt := ty_from_name("void");
    if sig.ret_ty != nil {
        rt = resolve_type_specifier(&fn_scope, sig.ret_ty.(TypeSpecifier), allow_generic_dec=false)
    }
    ty.fn.ret_ty = rt
    return new_fn_type(ty), fn_scope
}

resolve_function_item_signature :: proc(s: ^Scope, sig: FnDecSignature, id: ItemId, is_extern := false) -> (TypeId, Scope, bool) {
    generic := signature_is_generic(sig)
    if generic && is_extern {
        compile_error(get_span(id), "Extern functions can't be generic.")
    }
    tid, fn_scope := resolve_function_signature(s, sig, generic, is_extern)
    if !generic do return tid, fn_scope, false

    // Include inferred parameters as well as explicit signature parameters.
    params := make([dynamic]TypeId)
    for _, gid in fn_scope.types {
        if get_type(gid).kind == .Generic do append(&params, gid)
    }
    get_ctx().fn_templates[tid] = {all_params=params[:], item=id, mid=current_module_id}

    return tid, fn_scope, true
}

resolve_and_typecheck_generics :: proc() {
    c := get_ctx()

    // Checking a body may enqueue more specializations.
    previous_module := current_module_id
    defer current_module_id = previous_module
    defer c.generic_depth = 0
    for cursor := 0; cursor < len(c.pending_functions); cursor += 1 {
        job := c.pending_functions[cursor]
        tid, inst_index := job.template, job.index
        temp := c.fn_templates[tid]
        inst := temp.instances[inst_index]
        itemid := temp.item
        mod := c.mods[temp.mid]
        s := &mod.declarations
        current_module_id = temp.mid
        c.generic_depth = job.depth
        clone := clone_fn_item(c, itemid)
        item := get_item(clone).(FnDec)
        assert(!is_generic(inst.ty_id))
        fn := get_type(inst.ty_id).fn
        template := get_type(tid).fn
        type_scope := new_scope(s)
        for gid, concrete in inst.bindings {
            type_scope.types[get_type(gid).name] = concrete
        }
        fn_scope := new_scope(&type_scope)
        for a, i in fn.args {
            declare_argument(&fn_scope, a.name, a.ty, item.params[i].span)
        }
        for &d, j in fn.default_args {
            param := item.params[len(fn.args) + j]
            d.obj = declare_argument(&fn_scope, d.name, d.ty, param.span)
            // Ordinary defaults retain the checked expression from the template.
            if default_depends_on_type(template.default_args[j]) {
                d.expr = param.default.(ExprId)
                resolve_expr(&type_scope, d.expr)
                tc_default(&d, .Instance)
            }
        }
        if fn.is_variadic {
            declare_argument(&fn_scope, fn.variadic_name, fn.effective_variadic_ty, item.variadic_param_span)
        }
        tc_function_body(&fn_scope, inst.ty_id, item.block.stmts, get_span(clone), item.name, .Instance)

        c.fn_templates[tid].instances[inst_index].resolved = true
        c.fn_templates[tid].instances[inst_index].resolved_item = clone
        append(&mod.ast.items, clone)
    }
    clear(&c.pending_functions)
}

// always allocates a new TypeId, never dedupes: each function type carries
// its own default-argument expressions, so two declarations can't share one.
// They are not nominal: equal signatures are
// equal types (types_equal compares them structurally), and type_identity
// gives them one shared type id.
new_fn_type :: proc(t: Type) -> TypeId {
    assert(t.kind == .Function)
    append(&get_ctx().types, t)
    return TypeId(len(get_ctx().types)-1)
}
// updated: function calls don't own type args anymore
resolve_fn_call :: proc(s: ^Scope, id: ExprId) {
    f := get_expr(id).(FnCall);

    resolve_expr(s, f.target);
    for a in f.args {
        resolve_expr(s, a.expr);
    }
}
// Both reflection operators accept a type, a bare type name or a value.
// A generic struct application can arrive from the parser as a call.
resolve_query_operand :: proc(s: ^Scope, id: ExprId, spec: Maybe(TypeSpecifier), value: Maybe(ExprId)) -> (Maybe(TypeSpecifier), bool) {
    ctx := get_ctx()
    if ts, ok := spec.(TypeSpecifier); ok {
        ctx.expr_types[id] = resolve_type_specifier(s, ts, false)
        return spec, false
    }
    inner := value.(ExprId)
    if call, ok := get_expr(inner).(FnCall); ok {
        if sym, named := get_expr(call.target).(Symbol); named {
            if tid, found := scope_find_type(s, sym.name); found &&
               get_type(tid).structure.is_generic {
                if ts, parsed := expr_as_type_spec(inner); parsed {
                    ctx.expr_types[id] = resolve_type_specifier(s, ts, false)
                    return ts, false
                }
            }
        }
    }
    if tid, found := bare_name_as_type(s, inner, get_span(id)); found {
        ctx.expr_types[id] = tid
        return spec, true
    }
    resolve_expr(s, inner)
    return spec, false
}

resolve_collection_elements :: proc(s: ^Scope, id: ExprId, spec: TypeSpecifier, elements: []ExprId, what: string) {
    elem := resolve_type_specifier(s, spec, false)
    check_member_type(elem, type_specifier_span(spec), what)
    get_ctx().expr_types[id] = elem
    for el in elements do resolve_expr(s, el)
}

resolve_expr :: proc(s: ^Scope, id: ExprId) {
    ctx := get_ctx();
    #partial switch i in get_expr(id) {
    case GenericInst: {
        resolve_expr(s, i.target)
        node := get_expr(id).(GenericInst)
        node.type_arg_ids = make([]TypeId, len(node.args))
        for a, k in node.args {
            node.type_arg_ids[k] = resolve_type_specifier(s, a, allow_generic_dec = false)
        }
        get_ctx().exprs[id] = node
    }
    case UnNegative: {
        resolve_expr(s, i.expr)
    }
    case UnNot: {
        resolve_expr(s, i.expr)
    }
    case Symbol: {
        n, ok := scope_get_object(s, i.name)
        if !ok {
            // not a value, maybe a type name (`Color` in `Color.RED`)
            tid, is_type := scope_find_type(s, i.name)
            if !is_type {
                if ct_resolving && ct_platform_literal(id, i.name) do return
                // Carry the unresolved identifier directly to scoped recovery.
                if lsp_checking do lsp_missing_name = i.name
                compile_error(get_span(id), "Symbol \"{}\" doesn't exist.", i.name)
            }
            reject_bare_generic(tid, get_span(id))
            ctx.expr_types[id] = tid // marks this node as "names a type"
            return
        }
        if get_obj(n).kind == .Constant {
            lsp_note_obj_use(get_span(id), n) // the value is written over this use, so note the use first
            inline_constant(id, n)
        } else {
            ctx.expr_objects[id] = n
        }
    }
    case AggregateLit: {
        if i.ty == nil {
            // struct lit - infer
        } else {
            t := resolve_type_specifier(s, i.ty.(TypeSpecifier), false);
            ctx.expr_types[id] = t
        }
        if len(i.fields) != 0 && len(i.positional) != 0 {
            compile_error(get_span(id), "Can't have both positional and named fields in aggregate literal.");
        }
        if len(i.fields) != 0 {
            declared := make(map[string]struct{span: Span});
            for n, f  in i.fields {
                if s, ok := declared[n]; ok {
                    duplicate_name_error(f.span, s.span, fmt.tprintf("Duplicate field \"%s\" in struct literal.", n))
                }
                declared[n] = { f.span }
                resolve_expr(s, f.expr)
            }
        } else {
            for e in i.positional {
                resolve_expr(s, e.expr)
            }
        }
    }
    case Binop: {
        resolve_expr(s, i.left)
        resolve_expr(s, i.right)
    }
    case Ternary: {
        resolve_expr(s, i.cond)
        resolve_expr(s, i.then_expr)
        resolve_expr(s, i.else_expr)
    }
    case Cast: {
        resolve_expr(s, i.target);
        t := resolve_type_specifier(s, i.to, allow_generic_dec = false);
        ctx.expr_types[id] = t;
    }
    case Transmute: {
        resolve_expr(s, i.target);
        t := resolve_type_specifier(s, i.to, allow_generic_dec = false);
        ctx.expr_types[id] = t;
    }
    case FnCall: resolve_fn_call(s, id)
    case Number, String: {}
    case Reference: {
        resolve_expr(s, i.expr)
    }
    case Deref: {
        resolve_expr(s, i.expr)
    }
    case Index: {
        resolve_expr(s, i.target)
        resolve_expr(s, i.index)
    }
    case Len: {
        resolve_expr(s, i.target)
    }
    case SizeOf: {
        node := get_expr(id).(SizeOf)
        node.t, node.names_type = resolve_query_operand(s, id, node.t, node.expr)
        get_expr(id)^ = node
    }
    case FieldAccess: resolve_expr(s, i.target)
    case TypeIdOf: {
        node := get_expr(id).(TypeIdOf)
        node.t, node.names_type = resolve_query_operand(s, id, node.t, node.expr)
        get_expr(id)^ = node
    }
    case TypeInfoOf: {
        resolve_expr(s, i.expr)

        tid, found := scope_find_type(s, "TypeInfo")
        if !found || get_type(tid).kind != .Struct {
            compile_error(get_span(id), "`type_info` needs the struct `TypeInfo` in scope (import core).")
        }
        get_ctx().expr_types[id] = intern_type(Type{kind = .Pointer, ptr = tid})
    }
    case BoolLitFalse, BoolLitTrue: {}
    case FixedSizeArray: {
        // `[MAX_COUNT * 4]byte{}`: fold the constant size expression into `size`.
        // Always runs, so a plain `[0]T{}` from the parser is rejected too.
        node := get_expr(id).(FixedSizeArray)
        node.size = resolve_array_size(s, node.size, node.size_expr, get_span(id))
        node.size_expr = nil
        if len(node.initialiser) > node.size {
            compile_error(get_span(id), "Too many elements in array initialiser: the array holds %d, got %d.",
                node.size, len(node.initialiser))
        }
        get_expr(id)^ = node
        resolve_collection_elements(s, id, i.ty, i.initialiser, "An array element")
    }
    case SliceLit:
        resolve_collection_elements(s, id, i.ty, i.initialiser, "A slice literal's element")
    case SliceFrom:
        resolve_expr(s, i.pointer)
        resolve_expr(s, i.count)
    case TakeSlice: {
        resolve_expr(s, i.target)
        if !i.empty_start do resolve_expr(s, i.start)
        if !i.empty_end do   resolve_expr(s, i.end)
    }
    case FnLit: {
        // Resolve literal defaults, parameters and body across the same boundary,
        if signature_is_generic(i.signature) {
            compile_error(get_span(id), "Function literals cannot declare type parameters.")
        }
        visible := new(Scope)
        visible^ = literal_decl_scope(s)
        t, fs := resolve_function_signature(visible, i.signature, false, false)
        ctx.literal_scopes[id] = fs
        ctx.expr_types[id] = t
    }
    case ImplicitSelector: {
    }
    case: debugln(i); panic("Impl")
    }
}

expr_as_type_spec :: proc(id: ExprId) -> (TypeSpecifier, bool) {
    #partial switch e in get_expr(id) {
    case Symbol:
        return TypeSpecifier(BaseType{e.name, get_span(id)}), true
    case FnCall:
        // if len(e.type_args) > 0 do return {}, false // `f::<T>(..)` is never a type
        sym, is_sym := get_expr(e.target).(Symbol)
        if !is_sym do return {}, false
        args := make([dynamic]TypeSpecifier)
        for a in e.args {
            if len(a.name) > 0 do return {}, false
            spec, ok := expr_as_type_spec(a.expr)
            if !ok do return {}, false
            append(&args, spec)
        }
        return TypeSpecifier(GenericInstSpecifier{name=sym.name, args=args, span=get_span(id)}), true
    }
    return {}, false
}
// If `inner` is a bare name that resolves to a type, returns that type.
bare_name_as_type :: proc(s: ^Scope, inner: ExprId, span: Span) -> (TypeId, bool) {
    sym, is_sym := get_expr(inner).(Symbol)
    if !is_sym do return 0, false
    tid, is_ty := scope_find_type(s, sym.name)
    if !is_ty do return 0, false
    reject_bare_generic(tid, span)

    return tid, true
}

reject_bare_generic :: proc(tid: TypeId, span: Span) {
    ty := get_type(tid)
    if ty.structure.is_generic {
        compile_error(span, "Generic type \"%s\" needs type arguments, e.g. %s::<i64>.", ty.name, ty.name)
    }
}

resolve_stmt :: proc(s: ^Scope, id: StmtId) {
    // Locate statement failures even when the diagnostic itself has no span.
    previous_entry := lsp_semantic_span
    if lsp_checking do lsp_semantic_span = get_span(id)
    defer lsp_semantic_span = previous_entry
    ctx := get_ctx();
    switch i in get_stmt(id) {
    case VarDec: {
        o := Object { kind=.Variable, name=i.name, read_only=.No };
        if dest, ok := i.destination.(ExprId); ok do resolve_expr(s, dest)
        if ts, ok := i.type.(TypeSpecifier); ok {
            o.type = resolve_type_specifier(s, ts, allow_generic_dec=false);
        }
        resolve_expr(s, i.value);
        oid := new_object(s, o, get_span(id));
        ctx.stmt_objects[id] = oid
    }
    case Assignment: {
        // the target would otherwise be silently inlined into a literal
        if sym, is_sym := get_expr(i.target).(Symbol); is_sym {
            if oid, found := scope_get_object(s, sym.name); found && get_obj(oid).kind == .Constant {
                compile_error(get_span(i.target), "Can't assign to constant \"%s\".", sym.name)
            }
        }
        resolve_expr(s, i.target);
        resolve_expr(s, i.value);
    }
    // Only resolve the current statement. The checker enters child scopes
    // after checking conditions and inferring loop variable types.
    case IfElse:
        resolve_expr(s, i.base_cond)
        for a in i.alt do resolve_expr(s, a.cond)
    case ForLoop: resolve_expr(s, i.expr)
    case WhileLoop: resolve_expr(s, i.cond)
    case Return: {
        if e, ok := i.expr.(ExprId); ok do resolve_expr(s, e)
    }
    case ExprId: resolve_expr(s, i)
    case BreakStmt, ContinueStmt: {}
    case ComptimeIf, ComptimeAssert, ComptimeForLoop: {} // prepared by tc_stmt
    case: debugln(i); panic("Impl")
    }
}

// integer constants (array sizes, enum values) now go through the
// compile-time evaluator in comptime.odin, so they can use @size_of,
// comparisons, casts and the rest. It replaces the integer-only fold_int_node.
// `why` explains a failure.
fold_const_int :: proc(s: ^Scope, id: ExprId) -> (v: i64, ok: bool, why: string) {
    value, err := ct_eval(CtEnv{scope = s}, id)
    if err.msg != "" do return 0, false, strings.trim_suffix(err.msg, ".") // callers add their own full stop
    if lit, is_lit := value.(ConstLit); is_lit {
        if n, is_int := lit.value.(i128); is_int {
            if n < i128(min(i64)) || n > i128(max(i64)) do return 0, false, fmt.aprintf("%v doesn't fit in i64", n)
            return i64(n), true, ""
        }
    }
    return 0, false, fmt.aprintf("expected an integer, got %s", ct_kind_name(value))
}

// The size of `[N]T` / `[N]T{...}`. `size` is what the parser already set (a
// plain number literal), `size_expr` is set instead when the size was an
// arbitrary expression (`128*16`, `MAX_SAMPLES * 4`), which is resolved and
// folded here. The result must be > 0.
resolve_array_size :: proc(s: ^Scope, size: int, size_expr: Maybe(ExprId), span: Span) -> int {
    n := size
    if se, has_size_expr := size_expr.(ExprId); has_size_expr {
        v, ok, why := fold_const_int(s, se)
        if !ok {
            compile_error(get_span(se), "Array size must be a constant integer expression: %s.", why)
        }
        n = int(v)
    }
    if n <= 0 {
        compile_error(span, "Array size must be greater than 0 (got %d).", n)
    }
    return n
}

// no type takes 0 bytes in memory. Structs, unions and fixed size
// arrays can't be empty (checked where each is written), which leaves `void`
// as the one type a field, variant or array element could have that takes no
// memory, so it's rejected wherever one of those is declared.
check_member_type :: proc(t: TypeId, span: Span, what: string) {
    if !is_void(t) do return
    compile_error(span, "%s can't have type void: it takes no memory, and every field, variant and array element must.", what)
}

// Shared by `enum Name {..}` items and anonymous `enum {..}` specifiers.
// Returns the base type and the folded variants.
resolve_enum_body :: proc(
    s: ^Scope,
    backing: ^TypeSpecifier,
    members: []EnumMember,
    span: Span,
    name: string,
) -> (base: TypeId, variants: []EnumVariant) {
    if backing != nil {
        if ts_is_generic(backing^) {
            compile_error(span, "The base type of enum \"{}\" can't be generic.", name)
        }
        base = resolve_type_specifier(s, backing^, allow_generic_dec=false)
        if !is_valid_enum_base(base) {
            compile_error(span, "The base type of enum \"{}\" must be an integer type.", name)
        }
    } else {
        base = ty_from_name("i64") // default base
    }

    if len(members) == 0 {
        compile_error(span, "Enum \"{}\" has no variants.", name)
    }

    variants = make([]EnumVariant, len(members))
    declared := make(map[string]Span)
    defer delete(declared)

    for m, idx in members {
        if first, dup := declared[m.name]; dup {
            duplicate_name_error(m.span, first, fmt.tprintf("Duplicate variant \"%s\" in enum \"%s\".", m.name, name))
        }
        declared[m.name] = m.span

        value: i64
        if expr, has := m.value.(ExprId); has {
            v, ok, why := fold_const_int(s, expr) // same folding as `::` constants
            if !ok {
                compile_error(m.span, "Value of variant \"{}\" must be a constant integer {}.", m.name, why)
            }
            value = v
        } else if idx > 0 {
            prev := variants[idx - 1].value
            if prev == max(i64) {
                compile_error(m.span, "Variant \"{}\" overflows: the previous value is already the largest i64.", m.name)
            }
            value = prev + 1
        } // else: first member, value stays 0

        if !enum_value_fits(base, value) {
            compile_error(m.span, "Value {} of variant \"{}\" doesn't fit in the base type of enum \"{}\".", value, m.name, name)
        }
        variants[idx] = {m.name, value}
    }
    return
}

resolve_function_item :: proc(s: ^ModuleScope, id: ItemId, sig: FnDecSignature, is_extern: bool) {
    ctx := get_ctx()
    oid := item_obj(id)
    tyid, fn_scope, generic := resolve_function_item_signature(s, sig, id, is_extern)
    if !is_extern && is_entry_point(sig.name, current_module_id) && get_type(get_type(tyid).fn.ret_ty).kind == .Results {
        compile_error(get_span(id), "The entry point cannot return multiple values.")
    }
    get_obj(oid).type = tyid
    if generic do return
    if !is_extern do ctx.fn_scopes[id] = fn_scope
    delete_key(&s.obj_forward, sig.name)
    s.objects[sig.name] = oid
}

resolve_items :: proc(s: ^ModuleScope, items: []ItemId) {
    ctx := get_ctx()
    for id in items {
        #partial switch i in get_item(id) {
        case FnDec:       resolve_function_item(s, id, i.signature, false)
        case ExternFnDec: resolve_function_item(s, id, i.signature, true)
        case ConstDec: {
            oid, ok := ctx.item_objects[id]; assert(ok);
            // report errors even if the constant is never used
            _ = checked_constant(oid, get_span(id))
            delete_key(&s.obj_forward, i.name)
            s.objects[i.name] = oid
        }
        case StructDec: {
            tid, ok := ctx.item_types[id]; assert(ok);
            assert(len(i.fields) > 0);
            ns := new_scope(s)
            params := make([]TypeId, len(i.generics))

            for a, index in i.generics {
                params[index] = new_generic_param(&ns, a)
            }
            // Register the template before resolving recursive fields.
            get_ctx().struct_templates[tid] = StructTemplate {
                item = id,
                mid = current_module_id,
                params = params,
                instances = make([dynamic]StructInstance),
            }
            kind := "union" if i.is_union else "struct"
            fields := resolve_fields(&ns, i.fields, kind, get_span(id), i.name)
            set_aggregate_fields(get_type(tid), fields)
            delete_key(&s.ty_forward, i.name)
            s.types[i.name] = tid
        }
        case GlobalVarDec: {
            oid, ok := ctx.item_objects[id]; assert(ok);
            o := get_obj(oid)
            if ts, ok := i.type.(TypeSpecifier); ok {
                o.type = resolve_type_specifier(s, ts, allow_generic_dec=false);
            }
            resolve_expr(s, i.value);
            ctx.item_objects[id] = oid
        }
        case Forward, Import: {}
        case TypeAlias: {
            s.ty_exports[i.new_name] = resolve_alias(s, id)
        }
        case ComptimeAssert: {} // checked in resolve_module_ast, once every type is complete
        case EnumDec: {
            tid, ok := ctx.item_types[id]; assert(ok)
            base, variants := resolve_enum_body(s, i.backing, i.members, get_span(id), i.name)

            et := Type{}
            et.kind = .Enum
            et.name = i.name
            et.enumeration = {
                is_anonymous = false,
                base         = base,
                variants     = variants,
            }
            get_type(tid)^ = et

            delete_key(&s.ty_forward, i.name)
            s.types[i.name] = tid
        }
        case: panic("impl")
        }
    }
}

// Only concrete payloads have a layout. Generic variants are checked once
// specialization has substituted the type parameters.
check_tagged_layout :: proc(tid: TypeId, span: Span) {
    st := get_type(tid)
    if !is_tagged_union(st) || is_generic(tid) do return
    for variant in get_type(st.structure.fields[1].type).union_fields {
        if _, _, sized := type_size_align(variant.type); !sized {
            compile_error(span, "Variant {} needs a sized payload. Use a pointer for recursion.", variant.name)
        }
    }
}

resolve_module_ast :: proc(ast: ^AST, path: string) -> ModId {
    prev_aliases := alias_active
    alias_active = make(map[ItemId]bool)
    module := Module{}
    append(&get_ctx().mods, Module{new_module_scope(&get_ctx().base_mod), ast, path});
    mid := ModId(len(get_ctx().mods) - 1)
    decs := &get_ctx().mods[mid].declarations;
    p := current_module_id
    current_module_id = mid;

    // constants resolve their values in this scope while the module is in flight
    resolving_scopes[mid] = &decs.scope

    // 1. forward items
    forward_items(decs, ast.items[:]);

    // 2. resolve items
    resolve_items(decs, ast.items[:])

    // A later declaration may complete a by-value cycle. Validate only once
    // all forward types in this module have their final fields.
    for id in ast.items {
        if _, named := get_item(id).(StructDec); !named do continue
        // Check all completed named layouts, including generic templates,
        check_aggregate_cycle(get_ctx().item_types[id], get_span(id))
        check_tagged_layout(get_ctx().item_types[id], get_span(id))
    }

    // top-level @assert, now that every declaration is complete
    for id in ast.items {
        if a, is_assert := get_item(id).(ComptimeAssert); is_assert {
            ct_check_assert(CtEnv{scope = &decs.scope}, a, get_span(id))
        }
    }

    // get_ctx().mods[mid] = Module{decs, ast, path}
    delete_key(&resolving_scopes, mid)

    current_module_id = p
    delete(alias_active)
    alias_active = prev_aliases
    return mid
}