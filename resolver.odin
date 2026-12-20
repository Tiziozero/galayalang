package main

import "core:fmt"
import "core:slice"
import "core:strings" // OPUS-5.5: fold_const_int trims messages

v := 0

// Inferred generics (`$T` outside a `::<...>` list) are switched off for now.
// All the inference code is still in place; flip this to bring it back.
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
    // ASTRA-6.2 FIX: Identify the module boundary for noncapturing literals,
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

// OPUS-5.5: where `n` is already declared, in this scope or a parent. Replaces
// report_first_decl, which printed "First declared here:" before the error.
find_declaration :: proc(scope: ^Scope, n: string) -> (first: Span, found: bool) {
    for s := scope; s != nil; s = s.parent {
        if id, ok := s.types[n]; ok       do return get_span(id), true // OPUS-5.5: first declaration's span
        if id, ok := s.objects[n]; ok     do return get_span(id), true
        if id, ok := s.ty_forward[n]; ok  do return get_span(id), true
        if id, ok := s.obj_forward[n]; ok do return get_span(id), true
        if id, ok := s.ty_pending[n]; ok  do return get_span(id), true
    }
    return {}, false // OPUS-5.5: not declared
}

name_exists :: proc(scope: ^Scope, n: string) -> bool {
    _, found := find_declaration(scope, n)
    return found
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
    first, found := find_declaration(s, name) // OPUS-5.5: error first, then a note
    if !found do return
    debugln(loc)
    // OPUS-5.5: error first, then a note at the earlier declaration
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
        // check fds too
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
        // check fds too
        id, ok = scope.ty_forward[n]
        if ok { return id, true }
        if aid, ok := scope.ty_pending[n]; ok {
            return resolve_alias(scope, aid), true
        }
        scope = scope.parent
    }
    return 0, false
}

scope_get_type :: proc(s: ^Scope, n: string) -> (TypeId, bool) {
    id, ok := scope_find_type(s, n)
    if !ok do debugln(n, "Not found")
    return id, ok
}

// Like scope_find_type, but a miss is a compile error.
lookup_type :: proc(s: ^Scope, name: string, span: Span) -> TypeId {
    if tid, ok := scope_find_type(s, name); ok do return tid
    compile_error(span, "Type \"%s\" doesn't exist.", name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
}


panic_duplicate_arg :: proc(name: string, first, dup: Span) {
    // OPUS-5.5: error, then a note (same layout as every other duplicate)
    duplicate_name_error(dup, first, fmt.tprintf("Duplicate argument \"%s\".", name))
}

// OPUS-5.5: shared by every "this name is used twice" error: the error points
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

// Resolves a throwaway clone of the value. Used so that errors in a constant
// that is never used still get reported at the declaration.
check_const_value :: proc(oid: ObjId, span: Span) {
    ctx := get_ctx()
    if const_active[oid] {
        compile_error(span, "Constant \"%s\" is defined in terms of itself.", get_obj(oid).name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    const_active[oid] = true
    defer delete_key(&const_active, oid)
    cloned := clone_expr(ctx, ctx.const_values[oid])
    resolve_expr(const_decl_scope(oid), cloned)
}

// Overwrites the expression at use_id with a resolved copy of the constant's value.
inline_constant :: proc(use_id: ExprId, oid: ObjId) {
    ctx := get_ctx()
    if const_active[oid] {
        compile_error(get_span(use_id), "Constant \"%s\" is defined in terms of itself.", get_obj(oid).name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    const_active[oid] = true
    defer delete_key(&const_active, oid)

    cloned := clone_expr(ctx, ctx.const_values[oid])
    resolve_expr(const_decl_scope(oid), cloned)

    // node + resolver outputs move to the use site's id; its span is untouched
    ctx.exprs[use_id] = ctx.exprs[cloned]
    if t, ok := ctx.expr_types[cloned]; ok   do ctx.expr_types[use_id] = t
    if o, ok := ctx.expr_objects[cloned]; ok do ctx.expr_objects[use_id] = o
}


// ---------------------------------------------------------------------------
// Scopes and modules
// ---------------------------------------------------------------------------

// get_ctx().allocator may not be available on context init, so it's a param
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
    // ASTRA-6.2 FIX: Module values remain visible across function boundaries,
    s.scope = new_scope(parent)
    s.is_module = true
    s.parent = parent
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
forward_items :: proc(s: ^ModuleScope, items: []ItemId) {
    ctx := get_ctx();
    for id in items {
        item := get_item(id)
        #partial switch i in item {
        case FnDec: {
            oid := new_object_fd(s, {kind=.FunctionSymbol, name=i.name, type=nil, read_only=.Function}, i.span);
            // set references
            ctx.object_modules[oid] = current_module_id;
            ctx.item_objects[id] = oid;
             // export symbol
            s.obj_exports[i.name] = oid;
        }
        case ExternFnDec: {
            oid := new_object_fd(s, {kind=.FunctionSymbol, name=i.name, type=nil, read_only=.Function}, i.span);
            // set references
            ctx.object_modules[oid] = current_module_id;
            ctx.item_objects[id] = oid;
             // export symbol
            s.obj_exports[i.name] = oid;
        }
        case ConstDec: {
            // untyped: the object never gets a type, uses are replaced by the value
            oid := new_object_fd(s, {kind=.Constant, name=i.name, type=nil, read_only=.Constant}, get_span(id));
            ctx.object_modules[oid] = current_module_id;
            ctx.item_objects[id] = oid;
            ctx.const_values[oid] = i.value;
            // export symbol
            s.obj_exports[i.name] = oid;
        }
        case GlobalVarDec: {
            oid := new_object_fd(s, {kind=.Variable, name=i.name, type=nil, read_only=.No}, get_span(id));
            // set references
            ctx.object_modules[oid] = current_module_id;
            ctx.item_objects[id] = oid;
             // export symbol
            s.obj_exports[i.name] = oid;
        }
        case StructDec: {
            kind := TypeKind.Union if i.is_union else TypeKind.Struct // OPUS-5.5: named C union
            tid := new_type_fd(s, {kind=kind, name=i.name}, get_span(id)) // OPUS-5.5: was kind=.Struct
            ctx.type_modules[tid] = current_module_id;
            ctx.item_types[id] = tid;
            s.ty_exports[i.name] = tid;
        }
        case EnumDec: {
            tid := new_type_fd(s, {kind=.Enum, name=i.name}, get_span(id))
            ctx.type_modules[tid] = current_module_id;
            ctx.item_types[id] = tid;
            s.ty_exports[i.name] = tid;
        }
        case Import: {
            span := get_span(id)
            cm := ctx.mods[current_module_id]
            resolved := handle_file(cm.path, i.fname)
            imid, ok := ctx.modules[resolved]
            if !ok {
                compile_error(span, "Module \"%s\" isn't available (missing file or cyclic import).", i.fname) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            decs := ctx.mods[imid].declarations

            if i.imports_all {
                for n, oid in decs.obj_exports do import_obj(s, n, oid, span)
                for n, tid in decs.ty_exports  do import_type(s, n, tid, span)
            } else {
                for n in i.symbols {
                    oid, is_obj := decs.obj_exports[n]
                    tid, is_ty  := decs.ty_exports[n]
                    if !is_obj && !is_ty {
                        compile_error(span, "Module \"%s\" has no exported symbol \"%s\".", i.fname, n) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
                    }
                    if is_obj do import_obj(s, n, oid, span)
                    if is_ty  do import_type(s, n, tid, span)
                }
            }
        }
        case Forward: {
            // Forward stores the ItemId of the Import item.
            // Import it into this scope, then re-export the imported symbols.
            forward_items(s, []ItemId{i.i})

            imp := get_item(i.i).(Import)
            span := get_span(id)
            cm := ctx.mods[current_module_id]
            resolved := handle_file(cm.path, imp.fname)
            imid, ok := ctx.modules[resolved]
            if !ok {
                compile_error(span, "Module \"%s\" isn't available (missing file or cyclic import).", imp.fname) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }

            decs := ctx.mods[imid].declarations
            if imp.imports_all {
                for n, oid in decs.obj_exports {
                    s.obj_exports[n] = oid
                }
                for n, tid in decs.ty_exports {
                    s.ty_exports[n] = tid
                }
            } else {
                for n in imp.symbols {
                    if oid, is_obj := decs.obj_exports[n]; is_obj {
                        s.obj_exports[n] = oid
                    }
                    if tid, is_ty := decs.ty_exports[n]; is_ty {
                        s.ty_exports[n] = tid
                    }
                }
            }
        }
        case TypeAlias: {
            check_undeclared(s, i.new_name, get_span(id))
            s.ty_pending[i.new_name] = id
        }
        case ComptimeAssert: {} // OPUS-5.5: declares nothing; checked in resolve_module_ast
        case: debugln(i); panic("impl")
        }
    }
}
// OPUS-5.5: `union Name { ... }`. Nominal like a named struct (two named unions
// with the same fields are different types). A field may point back at the
// union itself (`next: ^Name`); a by-value cycle is caught later by
// check_aggregate_cycle, like for structs.
resolve_named_union :: proc(s: ^Scope, tid: TypeId, i: StructDec) {
    declared := make(map[string]Span)
    fields := make([]Field, len(i.fields))
    for f, index in i.fields {
        if first, dup := declared[f.name]; dup {
            duplicate_name_error(f.span, first, fmt.tprintf("Duplicate name \"%s\" in union %s.", f.name, i.name)) // OPUS-5.5
        }
        declared[f.name] = f.span
        fields[index] = {f.name, resolve_type_specifier(s, f.t, allow_generic_dec=false)}
        check_member_type(fields[index].type, f.span, fmt.tprintf("Field \"%s\" of union %s", f.name, i.name)) // OPUS-5.5
    }
    ut := Type{kind = .Union, name = i.name, union_fields = fields}
    get_type(tid)^ = ut
    delete_key(&s.ty_forward, i.name)
    s.types[i.name] = tid
}

alias_active: map[ItemId]bool
// Resolved on first use, like ensure_const for constants.
resolve_alias :: proc(s: ^Scope, id: ItemId) -> TypeId {
    a := get(id).(TypeAlias)
    if t, done := s.types[a.new_name]; done do return t
    if alias_active[id] {
        compile_error(get_span(id), "Type alias \"%s\" is cyclic.", a.new_name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    if ts_is_generic(a.ty) {
        compile_error(get_span(id), "Can't have generics in type aliases.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    alias_active[id] = true
    // no_declare_generic: an alias has nowhere to bind a `$T`
    t := resolve_type_specifier(s, a.ty, allow_generic_dec = false)
    delete_key(&alias_active, id)
    delete_key(&s.ty_pending, a.new_name)
    s.types[a.new_name] = t
    return t
}

resolve_type_specifier_old :: proc(s: ^Scope, t: TypeSpecifier, allow_generic_dec := true) -> TypeId {
    #partial switch k in t {
    case GenericSpecifier: {
        if ! allow_generic_dec {
            compile_error(k.span, "can't specify generic item here") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        check_undeclared(s, k.name, k.span)
        // return new generic type - do not intern
        return new_generic_param(s, {name=k.name, span=k.span});
    }
    case AnySpecifier: {
        return intern_type({kind=.Any})
    }
    case SliceSpecifier: {
        base := resolve_type_specifier(s, k.base^)
        return intern_type({kind=.Slice, slice={type=base}})
    }
    case BaseType: { // will get declared type id
        ty := lookup_type(s, string(k.ident), k.span)
        return ty
    }
     case PointerType: {
        id := resolve_type_specifier(s, k.ptr^)
        return intern_type({kind=.Pointer, ptr=id})
    }
    case FixedArreySpecifier: {
        id := resolve_type_specifier(s, k.base^)
        size := resolve_array_size(s, k.size, k.size_expr, type_specifier_span(t))
        return intern_type({kind=.FixedSizeArray,
            fixed_size_array={type=id, size=size}})
    }
    case FnSpecifier: {
        // assert(!allow_generic_dec) // no generics in fn specifiers for now
        if !allow_generic_dec {
            if ts_is_generic(t) {
                compile_error(k.span, "can't declare generics here.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
        }
        ty := Type{};
        ty.kind = .Function
        declared: map[string]struct{t: TypeId, span: Span}
        fields := make([]FnParam, len(k.params))
        for a, i in k.params {
            if a.default != nil {
                compile_error(a.span, "Function types can't have default parameters.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            if f, d := declared[a.name]; d {
                duplicate_name_error(a.span, f.span, fmt.tprintf("Duplicate name \"%s\".", a.name)) // OPUS-5.5
            }
            assert(a.default == nil)
            t := resolve_type_specifier(s, a.t, allow_generic_dec) // forward this, sure
            arg := FnParam{a.name, t}
            fields[i] = arg
            declared[a.name] = {t, a.span}
        }
        ty.fn.args = fields
        if k.is_variadic {
            ty.fn.is_variadic = true
            ty.fn.variadic_ty = resolve_type_specifier(s, k.variadic_ty, allow_generic_dec)
            // ASTRA-6.2 FIX: Indirect Gala calls pack their variadic arguments into a slice,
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
        if get_type(tid).kind != .Struct {
            compile_error(k.span, "\"{}\" is not a generic struct.", k.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        if _, has := get_ctx().struct_templates[tid]; !has {
            compile_error(k.span, "Struct \"{}\" is used before it's resolved.", k.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        args := make([]TypeId, len(k.args))
        for a, i in k.args {
            // `Box::<$T>` in a fn signature declares T, same as a bare `$T` would
            args[i] = resolve_type_specifier(s, a, allow_generic_dec)
        }
        return instantiate_struct(tid, args, k.span)
    }
    case UnionSpecifier: {
        if ts_is_generic(t) {
            compile_error(k.span, "Unions can't be generic.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        if len(k.fields) == 0 {
            compile_error(k.span, "A union needs at least one field.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        declared: map[string]Span
        fields := make([]Field, len(k.fields))
        for f, i in k.fields {
            if first, dup := declared[f.name]; dup {
                duplicate_name_error(f.span, first, fmt.tprintf("Duplicate name \"%s\" in union.", f.name)) // OPUS-5.5
            }
            declared[f.name] = f.span
            fields[i] = {f.name, resolve_type_specifier(s, f.t, false)}
        }
        return intern_type({kind = .Union, union_fields = fields})
    }
    case: debugln(t); panic("impl")
    }
    panic("impl");
}
// 100% claude
// Shared by anonymous structs and unions: non-empty, no duplicate names,
// field types resolved with no generic declarations allowed.
resolve_anon_fields :: proc(s: ^Scope, fields: []StructField, what: string, span: Span) -> []Field {
    if len(fields) == 0 {
        compile_error(span, "A %s needs at least one field.", what) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    declared: map[string]Span
    defer delete(declared)
    out := make([]Field, len(fields))
    for f, i in fields {
        if first, dup := declared[f.name]; dup {
            duplicate_name_error(f.span, first, fmt.tprintf("Duplicate name \"%s\" in %s.", f.name, what)) // OPUS-5.5
        }
        declared[f.name] = f.span
        out[i] = {f.name, resolve_type_specifier(s, f.t, false)}
        check_member_type(out[i].type, f.span, fmt.tprintf("\"%s\" in a %s", f.name, what)) // OPUS-5.5
    }
    return out
}

// OPUS-5.5: the type of `union tagged { ... }`. Laid out exactly like a named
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

resolve_type_specifier :: proc(s: ^Scope, t: TypeSpecifier, allow_generic_dec := true, loc := #caller_location) -> TypeId {
    #partial switch k in t {
    case GenericSpecifier: {
        if !INFERRED_GENERICS_ENABLED {
            debugln(loc)
            compile_error(k.span, "Inferred generics (`${}`) are disabled. Declare `{}` in `::<...>` and refer to it by name.", k.name, k.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        if ! allow_generic_dec {
            debugln(loc)
            compile_error(k.span, "can't specify generic item here") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        check_undeclared(s, k.name, k.span, loc)
        // return new generic type - do not intern
        return new_generic_param(s, {name=k.name, span=k.span});
    }
    case AnySpecifier: {
        return intern_type({kind=.Any})
    }
    case SliceSpecifier: {
        debugln(t)
        debugln(loc)
        base := resolve_type_specifier(s, k.base^)
        return intern_type({kind=.Slice, slice={type=base}})
    }
    case BaseType: { // will get declared type id
        ty := lookup_type(s, string(k.ident), k.span)
        if tmpl, is_tmpl := get_ctx().struct_templates[ty]; is_tmpl && len(tmpl.params) > 0 {
            compile_error(k.span, "Generic struct \"{}\" needs type arguments, e.g. {}::<i64>.", k.ident, k.ident) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        return ty
    }
     case PointerType: {
        id := resolve_type_specifier(s, k.ptr^)
        return intern_type({kind=.Pointer, ptr=id})
    }
    case FixedArreySpecifier: {
        id := resolve_type_specifier(s, k.base^)
        check_member_type(id, type_specifier_span(k.base^), "An array element") // OPUS-5.5
        // plain size from the parser, or a constant expression folded here
        size := resolve_array_size(s, k.size, k.size_expr, type_specifier_span(t))
        return intern_type({kind=.FixedSizeArray,
            fixed_size_array={type=id, size=size}})
    }
    case FnSpecifier: {
        // assert(!allow_generic_dec) // no generics in fn specifiers for now
        if !allow_generic_dec {
            if ts_is_generic(t) {
                compile_error(k.span, "can't declare generics here.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
        }
        ty := Type{};
        ty.kind = .Function
        declared: map[string]struct{t: TypeId, span: Span}
        fields := make([]FnParam, len(k.params))
        for a, i in k.params {
            if a.default != nil {
                compile_error(a.span, "Function types can't have default parameters.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            if f, d := declared[a.name]; d {
                duplicate_name_error(a.span, f.span, fmt.tprintf("Duplicate name \"%s\".", a.name)) // OPUS-5.5
            }
            assert(a.default == nil)
            t := resolve_type_specifier(s, a.t, allow_generic_dec) // forward this, sure
            arg := FnParam{a.name, t}
            fields[i] = arg
            declared[a.name] = {t, a.span}
        }
        ty.fn.args = fields
        if k.is_variadic {
            ty.fn.is_variadic = true
            ty.fn.variadic_ty = resolve_type_specifier(s, k.variadic_ty, allow_generic_dec)
            // ASTRA-6.2 FIX: Preserve the variadic slice ABI in function types,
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
        if get_type(tid).kind != .Struct {
            compile_error(k.span, "\"{}\" is not a generic struct.", k.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        if _, has := get_ctx().struct_templates[tid]; !has {
            compile_error(k.span, "Struct \"{}\" is used before it's resolved.", k.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        args := make([]TypeId, len(k.args))
        for a, i in k.args {
            // `Box::<$T>` in a fn signature declares T, same as a bare `$T` would
            args[i] = resolve_type_specifier(s, a, allow_generic_dec)
        }
        return instantiate_struct(tid, args, k.span)
    }
    // 100% claude
    case StructSpecifier: {
        // anonymous struct: structural, so it is interned (see intern_type)
        if ts_is_generic(t) {
            compile_error(k.span, "Anonymous structs can't be generic.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        fields := resolve_anon_fields(s, k.fields, "struct", k.span)
        if len(fields) >= 2 && fields[0].name == result_slot(len(fields), 0) {
            for field, index in fields {
                if is_void(field.type) {
                    compile_error(k.fields[index].span, "A result slot cannot have type void.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
                }
            }
        }
        return intern_type({kind = .Struct, structure = {
            fields       = fields,
            is_generic   = false,
            is_anonymous = true,
        }})
    }
    // 100% claude
    case UnionSpecifier: {
        if ts_is_generic(t) {
            compile_error(k.span, "Unions can't be generic.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        fields := resolve_anon_fields(s, k.fields, "union", k.span)
        if k.tagged do return anonymous_tagged_union(fields) // OPUS-5.5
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
    check_undeclared(s, a.name, a.span)
    t := Type{kind=.Generic, name=a.name};
    return new_type(s, t, a.span)
}
// 100% claude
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
            compile_error(p.span, "Parameter \"{}\" has no default value but follows one that does.", p.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
    }
    return params[:split], params[split:]
}
// 100% claude
// defaults resolve in decl_scope (not fn_scope): lowering evaluates them as
// thunks at the call site, so they can't see other params
resolve_default_params :: proc(decl_scope, fn_scope: ^Scope, params: []FnDecParam) -> []FnDefaultParam {
    out := make([]FnDefaultParam, len(params))
    for a, i in params {
        dexpr := a.default.(ExprId)
        resolve_expr(decl_scope, dexpr)

        t: TypeId
        inferred := false
        if a.inferred {
            t = 0
            inferred = true
        } else {
            t = resolve_type_specifier(fn_scope, a.t, allow_generic_dec = false)
            if is_generic(t) {
                compile_error(a.span, "Parameter \"{}\" has a default value, so its type can't be generic.", a.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
        }

        o := Object{kind=.Argument, read_only=.Argument, name=a.name, type=t}
        oid := new_object(fn_scope, o, a.span)
        // ty filled in codegen if it's inferred
        out[i] = {a.name, t, inferred, dexpr, oid} // tyid = 0. tc in tc stage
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
        // field names guessed, I haven't seen FnDecSignature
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
    // can't do that
    if ts, ok := sig.ret_ty.(TypeSpecifier); ok {
        if ts_is_generic(ts) {
            compile_error(type_specifier_span(ts), "Can't specify Generic Type in return type.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
    }
    if sig.is_variadic {
        if ts_is_generic(sig.variadic_ty) do return true
    }
    return false
}
// 10% claude
// ASTRA-6.2 FIX: Retain lexical type bindings without importing enclosing stack variables,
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

resolve_function_signature :: proc(s: ^Scope, sig: FnDecSignature, is_extern := false) -> (TypeId, Scope, bool) {
    ty := Type{kind=.Function};
    fn_scope := new_scope(s);

    // ASTRA-6.2 FIX: Remember the ABI when an extern function becomes a value,
    ty.fn.is_extern = is_extern
    fixed, defaults := split_params(sig.params)
    if is_extern && sig.is_variadic && len(fixed) == 0 {
        compile_error(sig.variadic_param_span, "A C variadic function needs a fixed parameter.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    if is_extern && len(defaults) > 0 {
        compile_error(defaults[0].span, "Extern functions can't have default parameters.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }

    args := make([]FnParam, len(fixed))
    for a, i in fixed {
        assert(!a.inferred);
        assert(a.default == nil)
        t := resolve_type_specifier(&fn_scope, a.t);
        o := Object{kind=.Argument, read_only=.Argument, name=a.name, type=t};
        oid := new_object(&fn_scope, o, a.span); // auto panics on duplicate name
        args[i].name = a.name
        args[i].ty = t
    }
    ty.fn.args = args;

    ty.fn.default_args = resolve_default_params(s, &fn_scope, defaults)

    if sig.is_variadic {
        t := resolve_type_specifier(&fn_scope, sig.variadic_ty);
        var_ty := t
        effective_var_ty := t
        if !is_extern {
            effective_var_ty = slice_from(t)
        }
        o := Object{kind=.Argument, read_only=.Argument, name=sig.variadic_param_name, type=effective_var_ty};
        oid := new_object(&fn_scope, o, sig.variadic_param_span); // auto panics on duplicate name
        ty.fn.is_variadic = true
        ty.fn.variadic_ty = var_ty
        ty.fn.effective_variadic_ty = effective_var_ty
        ty.fn.variadic_name = sig.variadic_param_name
    }

    rt := ty_from_name("void");
    if sig.ret_ty != nil {
        rt = resolve_type_specifier(&fn_scope, sig.ret_ty.(TypeSpecifier), allow_generic_dec=false)
    }
    ty.fn.ret_ty = rt
    return new_fn_type(ty), fn_scope, false
}
resolve_function_item_signature :: proc(s: ^Scope, sig: FnDecSignature, id: ItemId, is_extern := false) -> (TypeId, Scope, bool) {
    if signature_is_generic(sig) {
        if is_extern {
            compile_error(get_span(id), "Extern functions can't be generic.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        return resolve_generic_function_signature(s, sig, id)
    }
    // ASTRA-6.2 FIX: Apply extern rules to defaults and variadics,
    return resolve_function_signature(s, sig, is_extern)
}


// 10% claude
resolve_generic_function_signature :: proc(s: ^Scope, sig: FnDecSignature, id: ItemId) -> (TypeId, Scope, bool) {
    debugln(sig)
    ty := Type{kind=.Function};

    fn_scope := new_scope(s);
    ty_args := make([]FnParam, len(sig.generics))
    for a, i in sig.generics {
        t := new_generic_param(&fn_scope, a); // defines new args. auto panics
        ty_args[i] = {a.name, t}
    }
    ty.fn.type_args = ty_args

    fixed, defaults := split_params(sig.params)

    args := make([]FnParam, len(fixed))
    for a, i in fixed {
        assert(!a.inferred);
        assert(a.default == nil)
        t := resolve_type_specifier(&fn_scope, a.t, allow_generic_dec=true);
        o := Object{kind=.Argument, read_only=.Argument, name=a.name, type=t};
        oid := new_object(&fn_scope, o, a.span); // auto panics on duplicate name
        args[i].name = a.name
        args[i].ty = t
    }
    ty.fn.args = args;

    ty.fn.default_args = resolve_default_params(s, &fn_scope, defaults)

    if sig.is_variadic {
        t := resolve_type_specifier(&fn_scope, sig.variadic_ty);
        var_ty := t
        effective_var_ty := slice_from(t) // only internals
        o := Object{kind=.Argument, read_only=.Argument, name=sig.variadic_param_name, type=effective_var_ty};
        oid := new_object(&fn_scope, o, sig.variadic_param_span); // auto panics on duplicate name
        ty.fn.is_variadic = true
        ty.fn.variadic_ty = var_ty
        ty.fn.effective_variadic_ty = effective_var_ty
        ty.fn.variadic_name = sig.variadic_param_name
    }

    rt := ty_from_name("void");
    if sig.ret_ty != nil {
        rt = resolve_type_specifier(&fn_scope, sig.ret_ty.(TypeSpecifier), allow_generic_dec=false)
    }
    ty.fn.ret_ty = rt
    ty.fn.is_generic = true // hehe. yea
    tid := new_fn_type(ty)

    // ASTRA-6.2 FIX: Preserve every type variable that must be solved before cloning,
    params := make([dynamic]TypeId)
    for _, gid in fn_scope.types {
        if get_type(gid).kind == .Generic do append(&params, gid)
    }
    get_ctx().fn_templates[tid] = {all_params=params[:], item=id, mid=current_module_id}

    return tid, fn_scope, true
}

// ~10% claude

resolve_and_typecheck_generics :: proc() {
    c := get_ctx()

    // ASTRA-6.2 FIX: Drain newly discovered specializations using stable template and instance IDs,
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
        // ASTRA 6.2 FIX: Keep a value snapshot across operations that can grow the type array.
        ty := get_type(inst.ty_id)^

        // resolve
        {
            // ASTRA-6.2 FIX: Make instance types visible to defaults without exposing parameters,
            type_scope := new_scope(s)

            // define generic type names with their resolved id
            for gid, concrete in inst.bindings {
                type_scope.types[get_type(gid).name] = concrete
            }

            fn_scope := new_scope(&type_scope)
            fn := ty.fn

            for a, i in fn.args {
                new_object(&fn_scope,
                    {kind=.Argument, type=a.ty, name=a.name, read_only=.Argument},
                    item.params[i].span)
            }

            // chatgpt
            // defaults are declared right after the required params
            for d, j in fn.default_args {
                oid := new_object(&fn_scope,
                    {kind=.Argument, type=d.ty, name=d.name, read_only=.Argument},
                    item.params[len(fn.args) + j].span)

                // ASTRA 6.2 FIX: Bind the cloned default expression and instance-local object.
                ty.fn.default_args[j].obj = oid
                ty.fn.default_args[j].expr = item.params[len(fn.args) + j].default.(ExprId)
            }

            if fn.is_variadic {
                o := Object{
                    kind=.Argument,
                    read_only=.Argument,
                    name=fn.variadic_name,
                    type=fn.effective_variadic_ty,
                }
                new_object(&fn_scope, o, item.variadic_param_span)
            }

            // Resolve default argument expressions in the instantiated scope.
            for d in ty.fn.default_args {
                resolve_expr(&type_scope, d.expr)
            }

            for stmt in item.block.stmts {
                resolve_stmt(&fn_scope, stmt)
            }
        }

        // typecheck
        {
            ptcxt := tctx
            tctx.in_function = true

            if is_void(ty.fn.ret_ty) {
                tctx.fn_ret_ty = nil
            } else {
                tctx.fn_ret_ty = ty.fn.ret_ty
            }

            // chatgpt
            // Typecheck default arguments before the body.
            for d, j in ty.fn.default_args {
                tc_expr(d.expr)

                t: TypeId
                ok: bool
                msg: string

                if d.inferred {
                    t, ok, msg = get_assignable_default_type(expr_ty(d.expr))
                } else {
                    t, ok, msg = assignable(d.ty, expr_ty(d.expr))
                }

                if !ok {
                    compile_error(get_span(d.obj), "Default argument error: \"{}\": {}.", d.name, msg) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
                }

                propagate_type(t, d.expr)

                // Update the instantiated function's default argument.
                get_type(inst.ty_id).fn.default_args[j].ty = t // ASTRA 6.2 FIX: update live instance type.
                get_obj(d.obj).type = t
            }

            tc_stmts(item.block.stmts)
            tc_check_fn_returns(clone, item.name, ty.fn.ret_ty, item.block.stmts)

            tctx = ptcxt
        }

        c.fn_templates[tid].instances[inst_index].resolved = true
        c.fn_templates[tid].instances[inst_index].resolved_item = clone
        append(&mod.ast.items, clone)
    }
    clear(&c.pending_functions)
}

// always allocates a new TypeId, never dedupes: each function type carries
// its own default-argument expressions, so two declarations can't share one.
// OPUS-5.5: comment corrected. They are not nominal: equal signatures are
// equal types (types_equal compares them structurally), and type_identity
// gives them one shared type id.
new_fn_type :: proc(t: Type) -> TypeId {
    assert(t.kind == .Function)
    append(&get_ctx().types, t)
    return TypeId(len(get_ctx().types)-1)
}
resolve_fn_call :: proc(s: ^Scope, id: ExprId) {
    f := get_expr(id).(FnCall);

    /* f.type_arg_ids = make([]TypeId, len(f.type_args))
    for a, i in f.type_args {
        t := resolve_type_specifier(s, a, allow_generic_dec=false);
        f.type_arg_ids[i] = t
    } */

    resolve_expr(s, f.target);

    for a in f.args {
        resolve_expr(s, a.expr);
    }
    get_ctx().exprs[id] = f; // update cus type arg ids
}
// ASTRA-6.2 Resolve both the pointer and the element count.
resolve_expr :: proc(s: ^Scope, id: ExprId) {
    ctx := get_ctx();
    #partial switch i in get_expr(id) {
    // 100% claude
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
                compile_error(get_span(id), "Symbol \"{}\" doesn't exist.", i.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            reject_bare_generic(tid, get_span(id))
            ctx.expr_types[id] = tid // marks this node as "names a type"
            return
        }
        if get_obj(n).kind == .Constant {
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
            compile_error(get_span(id), "Can't have both positional and named fields in aggregate literal."); // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        if len(i.fields) != 0 {
            declared := make(map[string]struct{span: Span});
            for n, f  in i.fields {
                if s, ok := declared[n]; ok {
                    duplicate_name_error(f.span, s.span, fmt.tprintf("Duplicate field \"%s\" in struct literal.", n)) // OPUS-5.5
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
    case Ternary: { // OPUS-5.5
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
    // copied from old galayalang
    case SizeOf: {
        // written with type-only syntax (`^T`, `[]T`, `fn(..)`)
        if spec, is_ty := i.t.(TypeSpecifier); is_ty {
            get_ctx().expr_types[id] = resolve_type_specifier(s, spec)
            return
        }

        inner := i.expr.(ExprId)
        node := get_expr(id).(SizeOf)
        node.names_type = false

        // `sizeof(Box(i32))` parses as a call; a generic callee means it's a type
        if call, is_call := get_expr(inner).(FnCall); is_call {
            if sym, is_sym := get_expr(call.target).(Symbol); is_sym {
                if tid, is_ty := scope_find_type(s, sym.name); is_ty &&
                   get_type(tid).kind == .Struct && get_type(tid).structure.is_generic {

                    if spec, ok := expr_as_type_spec(inner); ok {
                        node.t = spec
                        get_expr(id)^ = node
                        ctx.expr_types[id] = resolve_type_specifier(s, spec)
                        return
                    }
                }
            }
        }

        if tid, is_ty := bare_name_as_type(s, inner, get_span(id)); is_ty {
            node.names_type = true
            ctx.expr_types[id] = tid
        }
        get_expr(id)^ = node

        if !node.names_type do resolve_expr(s, inner)
    }
    case FieldAccess: {
        resolve_expr(s, i.target)
    }
    case TypeIdOf: {
        // written with type-only syntax (`^T`, `[]T`, `fn(..)`)
        if spec, is_ty := i.t.(TypeSpecifier); is_ty {
            get_ctx().expr_types[id] = resolve_type_specifier(s, spec)
            return
        }

        inner := i.expr.(ExprId)
        node := get_expr(id).(TypeIdOf)
        node.names_type = false

        // `sizeof(Box(i32))` parses as a call; a generic callee means it's a type
        if call, is_call := get_expr(inner).(FnCall); is_call {
            if sym, is_sym := get_expr(call.target).(Symbol); is_sym {
                if tid, is_ty := scope_find_type(s, sym.name); is_ty &&
                   get_type(tid).kind == .Struct && get_type(tid).structure.is_generic {

                    if spec, ok := expr_as_type_spec(inner); ok {
                        node.t = spec
                        get_expr(id)^ = node
                        ctx.expr_types[id] = resolve_type_specifier(s, spec)
                        return
                    }
                }
            }
        }

        if tid, is_ty := bare_name_as_type(s, inner, get_span(id)); is_ty {
            node.names_type = true
            ctx.expr_types[id] = tid
        }
        get_expr(id)^ = node

        if !node.names_type do resolve_expr(s, inner)
    }
    case TypeInfoOf: {
        resolve_expr(s, i.expr)

        tid, found := scope_find_type(s, "TypeInfo")
        if !found || get_type(tid).kind != .Struct {
            compile_error(get_span(id), "`type_info` needs the struct `TypeInfo` in scope (import core).") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        get_ctx().expr_types[id] = intern_type(Type{kind = .Pointer, ptr = tid})
    }
    case BoolLitFalse, BoolLitTrue: {}
    // copied from old galayalang
    case FixedSizeArray: {
        // `[MAX_COUNT * 4]byte{}`: fold the constant size expression into `size`.
        // Always runs, so a plain `[0]T{}` from the parser is rejected too.
        node := get_expr(id).(FixedSizeArray)
        node.size = resolve_array_size(s, node.size, node.size_expr, get_span(id))
        node.size_expr = nil
        if len(node.initialiser) > node.size {
            compile_error(get_span(id), "Too many elements in array initialiser: the array holds %d, got %d.", // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
                node.size, len(node.initialiser))
        }
        get_expr(id)^ = node
        get_ctx().expr_types[id] = resolve_type_specifier(s, i.ty, false)
        check_member_type(get_ctx().expr_types[id], type_specifier_span(i.ty), "An array element") // OPUS-5.5
        for el in i.initialiser do resolve_expr(s, el)
    }
    // OPUS-5.5: like FixedSizeArray, expr_types holds the element type; the
    // type checker makes the slice type. Its elements live in a fixed size
    // backing array, so they can't be void either.
    case SliceLit: {
        elem := resolve_type_specifier(s, i.ty, false)
        check_member_type(elem, type_specifier_span(i.ty), "A slice literal's element")
        get_ctx().expr_types[id] = elem
        for el in i.initialiser do resolve_expr(s, el)
    }
    // copied from old galayalang
    case SliceFrom:
        resolve_expr(s, i.pointer)
        resolve_expr(s, i.count)
    case TakeSlice: {
        resolve_expr(s, i.target)
        if !i.empty_start do resolve_expr(s, i.start)
        if !i.empty_end do   resolve_expr(s, i.end)
    }
    case FnLit: {
        // ASTRA-6.2 FIX: Resolve literal defaults, parameters and body across the same boundary,
        if signature_is_generic(i.signature) {
            compile_error(get_span(id), "Function literals cannot declare type parameters.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        visible := literal_decl_scope(s)
        t, fs, is_generic := resolve_function_signature(&visible, i.signature, false)
        assert(!is_generic)
        for stmt in i.block.stmts {
            resolve_stmt(&fs, stmt)
        }
        ctx.expr_types[id] = t
    }
    case ImplicitSelector: {
    }
    case: debugln(i); panic("Impl")
    }
}
// copied from old galayalang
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
// copied from old galayalang
// If `inner` is a bare name that resolves to a type, returns that type.
bare_name_as_type :: proc(s: ^Scope, inner: ExprId, span: Span) -> (TypeId, bool) {
    sym, is_sym := get_expr(inner).(Symbol)
    if !is_sym do return 0, false
    tid, is_ty := scope_find_type(s, sym.name)
    if !is_ty do return 0, false
    reject_bare_generic(tid, span)

    return tid, true
}
// copied from old galayalang
reject_bare_generic :: proc(tid: TypeId, span: Span) {
    ty := get_type(tid)
    if ty.kind == .Struct && ty.structure.is_generic {
        compile_error(span, "Generic struct \"%s\" needs type arguments, e.g. %s(i64).", // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            ty.name, ty.name)
    }
}

resolve_stmt :: proc(s: ^Scope, id: StmtId) {
    ctx := get_ctx();
    #partial switch i in get_stmt(id) {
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
                compile_error(get_span(i.target), "Can't assign to constant \"%s\".", sym.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
        }
        resolve_expr(s, i.target);
        resolve_expr(s, i.value);
    }
    case IfElse: {
        // smth smth smth
        base_branch_scope := new_scope(s)
        resolve_expr(&base_branch_scope, i.base_cond)
        for s in i.base_block.stmts do resolve_stmt(&base_branch_scope, s)

        for a in i.alt {
            branch_scope := new_scope(s)
            resolve_expr(&branch_scope, a.cond);
            for s  in a.block.stmts do resolve_stmt(&branch_scope, s);
        }

        if i.has_else_block {
            branch_scope := new_scope(s)
            for s in i.else_block.stmts do resolve_stmt(&branch_scope, s);
        }
    }
    case ForLoop: {
        resolve_expr(s, i.expr)
        loop_scope := new_scope(s)
        for n, index in i.names {
            i.names[index].oid = new_object(&loop_scope, {kind=.LoopVariable, read_only=.LoopVar, name=n.name}, n.span)
        }
        for s in i.block.stmts do resolve_stmt(&loop_scope, s);
    }
    case WhileLoop: {
        resolve_expr(s, i.cond)
        loop_scope := new_scope(s)
        for s in i.block.stmts do resolve_stmt(&loop_scope, s);

    }
    case Return: {
        if e, ok := i.expr.(ExprId); ok do resolve_expr(s, e)
    }
    case ExprId: resolve_expr(s, i)
    case BreakStmt, ContinueStmt: {}
    // OPUS-5.5: decide a body @if / @switch now and resolve only the taken
    // branch. It shares the enclosing scope, so its names stay visible after it.
    // In a generic function this runs once per instance, with T known.
    case ComptimeIf: {
        node := i
        chosen, err := ct_choose(CtEnv{scope = s}, node)
        if err.msg != "" do ct_report(err)
        node.chosen = chosen
        node.decided = true
        get_stmt(id)^ = node
        if chosen >= 0 {
            for st in node.branches[chosen].block.stmts do resolve_stmt(s, st)
        }
    }
    case ComptimeAssert: ct_check_assert(CtEnv{scope = s}, i, get_span(id)) // OPUS-5.5
    case: debugln(i); panic("Impl")
    }
}

// OPUS-5.5: integer constants (array sizes, enum values) now go through the
// compile-time evaluator in comptime.odin, so they can use @size_of,
// comparisons, casts and the rest. It replaces the integer-only fold_int_node.
// `why` explains a failure.
fold_const_int :: proc(s: ^Scope, id: ExprId) -> (v: i64, ok: bool, why: string) {
    value, err := ct_eval(CtEnv{scope = s}, id)
    if err.msg != "" do return 0, false, strings.trim_suffix(err.msg, ".") // callers add their own full stop
    if n, is_int := value.(i64); is_int do return n, true, ""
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
            compile_error(get_span(se), "Array size must be a constant integer expression: %s.", why) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        n = int(v)
    }
    if n <= 0 {
        compile_error(span, "Array size must be greater than 0 (got %d).", n) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }
    return n
}

// OPUS-5.5: no type takes 0 bytes in memory. Structs, unions and fixed size
// arrays can't be empty (checked where each is written), which leaves `void`
// as the one type a field, variant or array element could have that takes no
// memory, so it's rejected wherever one of those is declared.
check_member_type :: proc(t: TypeId, span: Span, what: string) {
    if !is_void(t) do return
    compile_error(span, "%s can't have type void: it takes no memory, and every field, variant and array element must.", what) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
}

// Shared by `enum Name {..}` items and anonymous `enum {..}` specifiers.
// Returns the base type and the folded variants.
resolve_enum_body :: proc(
    s: ^Scope,            // was ^ModuleScope
    backing: ^TypeSpecifier,
    members: []EnumMember,
    span: Span,
    name: string,
) -> (base: TypeId, variants: []EnumVariant) {
    if backing != nil {
        if ts_is_generic(backing^) {
            compile_error(span, "The base type of enum \"{}\" can't be generic.", name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        base = resolve_type_specifier(s, backing^, allow_generic_dec=false)
        if !is_valid_enum_base(base) {
            compile_error(span, "The base type of enum \"{}\" must be an integer type.", name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
    } else {
        base = ty_from_name("i64") // default base
    }

    if len(members) == 0 {
        compile_error(span, "Enum \"{}\" has no variants.", name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    }

    variants = make([]EnumVariant, len(members))
    declared := make(map[string]Span)
    defer delete(declared)

    for m, idx in members {
        if first, dup := declared[m.name]; dup {
            duplicate_name_error(m.span, first, fmt.tprintf("Duplicate variant \"%s\" in enum \"%s\".", m.name, name)) // OPUS-5.5
        }
        declared[m.name] = m.span

        value: i64
        if expr, has := m.value.(ExprId); has {
            v, ok, why := fold_const_int(s, expr) // same folding as `::` constants
            if !ok {
                compile_error(m.span, "Value of variant \"{}\" must be a constant integer {}.", m.name, why) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            value = v
        } else if idx > 0 {
            prev := variants[idx - 1].value
            if prev == max(i64) {
                compile_error(m.span, "Variant \"{}\" overflows: the previous value is already the largest i64.", m.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            value = prev + 1
        } // else: first member, value stays 0

        if !enum_value_fits(base, value) {
            compile_error(m.span, "Value {} of variant \"{}\" doesn't fit in the base type of enum \"{}\".", value, m.name, name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
        }
        variants[idx] = {m.name, value}
    }
    return
}
resolve_items :: proc(s: ^ModuleScope, items: []ItemId) {
    ctx := get_ctx();
    // OPUS-5.5: function bodies are resolved after every other item in the
    // module, so @size_of, @if and @assert in a body see every type, even
    // one declared below the function.
    PendingBody :: struct { id: ItemId, oid: ObjId, scope: Scope }
    bodies := make([dynamic]PendingBody)
    for id in items {
        item := get_item(id)
        #partial switch i in item {
        case FnDec: {
            // resolve args, first, resolve return type, resolve body
            oid, ok := ctx.item_objects[id]; assert(ok);
            tyid, fn_scope, is_generic := resolve_function_item_signature(s, i.signature, id)
            if i.name == "main" && is_result_record(get_type(get_type(tyid).fn.ret_ty)) {
                compile_error(get_span(id), "The entry point cannot return multiple values.") // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
            get_obj(oid).type = tyid
            if is_generic { 
                // next one
                // resolve and typecheck again after everything
                continue;
            }
            append(&bodies, PendingBody{id, oid, fn_scope}) // OPUS-5.5: body resolved below
        }
        case ExternFnDec: {
            // resolve args, first, resolve return type, resolve body
            oid, ok := ctx.item_objects[id]; assert(ok);
            tyid, fn_scope, is_generic := resolve_function_item_signature(s, i.signature, id, is_extern=true)
            get_obj(oid).type = tyid
            if is_generic { 
                // next one
                // resolve and typecheck again after everything
                panic("what")
                // continue;
            }
            // no body
            delete_key(&s.obj_forward, i.name)
            s.objects[i.name] = oid
        }
        case ConstDec: {
            oid, ok := ctx.item_objects[id]; assert(ok);
            // report errors even if the constant is never used
            check_const_value(oid, get_span(id))
            delete_key(&s.obj_forward, i.name)
            s.objects[i.name] = oid
        }
        case StructDec: {
            tid, ok := ctx.item_types[id]; assert(ok);
            assert(len(i.fields) > 0);
            // OPUS-5.5: a named C union: its own TypeId, fields resolved like a struct's
            if i.is_union {
                resolve_named_union(s, tid, i)
                continue
            }
            declared := make(map[string]struct{span:Span});
            fields := make([]Field, len(i.fields));
            // ASTRA-6.2 FIX: Explicit type parameters count even when absent from the fields,
            is_generic := len(i.generics) != 0
            ns := new_scope(s); // generics and what not
            // yeah
            params := make([]TypeId, len(i.generics))

            for a, index in i.generics {
                params[index] = new_generic_param(&ns, a)
            }
            // ASTRA-6.2 FIX: Resolve self-references against the template before walking its fields,
            get_ctx().struct_templates[tid] = StructTemplate {
                item = id,
                mid = current_module_id,
                params = params,
                instances = make([dynamic]StructInstance),
            }
            struct_name := i.name // OPUS-5.5: the loop below shadows `i`
            for a, i in i.fields {
                if loc, ok := declared[a.name]; ok {
                    duplicate_name_error(a.span, loc.span, fmt.tprintf("Duplicate field \"%s\" in struct %s.", a.name, struct_name)) // OPUS-5.5
                }
                declared[a.name] = {a.span}
                if ts_is_generic(a.t) do is_generic = true
                ty := resolve_type_specifier(&ns, a.t, allow_generic_dec=false);
                check_member_type(ty, a.span, fmt.tprintf("Field \"%s\" of struct %s", a.name, struct_name)) // OPUS-5.5
                fields[i] = { a.name, ty }
            }
            st := Type{}
            st.kind = .Struct
            st.name = i.name
            st.structure.is_generic = is_generic
            st.structure.fields = fields
            st.structure.is_anonymous = false
            get_type(tid)^ = st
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
        case ComptimeAssert: {} // OPUS-5.5: checked in resolve_module_ast, once every type is complete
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
    // OPUS-5.5: second pass, see the top of this procedure
    for &b in bodies {
        f := get_item(b.id).(FnDec)
        for stmt in f.block.stmts do resolve_stmt(&b.scope, stmt)
        delete_key(&s.obj_forward, f.name)
        s.objects[f.name] = b.oid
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
        // ASTRA-6.2 FIX: Check all completed named layouts, including generic templates,
        check_aggregate_cycle(get_ctx().item_types[id], get_span(id))
        st := get_type(get_ctx().item_types[id])
        if !is_tagged_union(st) do continue
        for variant in get_type(st.structure.fields[1].type).union_fields {
            if _, _, sized := type_size_align(variant.type); !sized {
                compile_error(get_span(id), "Variant {} needs a sized payload. Use a pointer for recursion.", variant.name) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
            }
        }
    }

    // OPUS-5.5: top-level @assert, now that every declaration is complete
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

