package main

// Body directives use ct_eval during typechecking. Only top-level parser
// directives use ct_early_eval. ct_interpret never resolves names or types.

import "core:fmt"
import "core:strconv"
import "core:strings"

CtType     :: distinct TypeId               // the value of @type_id(T)
CtEnum     :: struct { ty: TypeId, value: i64 }
CtSelector :: struct { name: string }      // `.name` before its enum is known

// OPUS-5.6: numbers, bools and strings are a ConstLit (end of this file), which
// knows its type. Was i64, f64, bool and string, so a u8 could hold 300.
CtValue :: union { ConstLit, CtType, CtEnum, CtSelector, CtAggregate }

// msg == "" means no error. `at` is the expression to highlight.
CtError :: struct { msg: string, at: ExprId }

// Where names come from.
//   In a function body, @assert and array sizes: scope only.
//   In a top-level @if / @switch / @link (decided while the file is read):
//   scope holds what was imported above, consts the `::` constants declared
//   above in this file.
CtEnv :: struct {
    scope:      ^Scope,
    consts:     ^map[string]ExprId,
    parse_time: bool,
}

PARSE_TIME_HINT :: "Top-level @if and @switch are decided while the file is read, so they only see WINDOWS, LINUX, POSIX, imported names, built-in types and `::` constants declared above them. Use @assert (checked once the file is read), or put this inside a function."

// OPUS-5.6: values of constants already worked out, by the value's expression id
ct_const_cache: map[ExprId]CtValue

ct_parse_active: map[string]bool // this-file constants being evaluated, to catch cycles

ct_fail :: proc(at: ExprId, format: string, args: ..any) -> (CtValue, CtError) {
    return nil, CtError{fmt.aprintf(format, ..args), at}
}

ct_kind_name :: proc(v: CtValue) -> string {
    switch x in v {
    case ConstLit:   return const_kind_name(x) // OPUS-5.6
    case CtType:     return "a type"
    case CtEnum:     return fmt.aprintf("a member of %s", tts(x.ty))
    case CtAggregate: return tts(x.ty)
    case CtSelector: return fmt.aprintf("`.%s`", x.name)
    }
    return "nothing"
}

ct_op_text :: proc(op: BinopKind) -> string {
    switch op {
    case .Addition:     return "+"
    case .Subtraction:  return "-"
    case .Multiply:     return "*"
    case .Divide:       return "/"
    case .Modulo:       return "%"
    case .Equal:        return "=="
    case .NotEqual:     return "!="
    case .LessEqual:    return "<="
    case .GreaterEqual: return ">="
    case .Less:         return "<"
    case .Greater:      return ">"
    case .LogicalAnd:   return "&&"
    case .LogicalOr:    return "||"
    case .BitAnd:       return "&"
    case .BitOr:        return "|"
    case .BitXor:       return "^"
    case .ShiftLeft:    return "<<"
    case .ShiftRight:   return ">>"
    }
    return "?"
}

// Parser directives still run before module resolution.
// Empty environments are for callers with an already checked expression.
ct_eval :: proc(env: CtEnv, id: ExprId) -> (CtValue, CtError) {
    if env.parse_time do return ct_early_eval(env, id)
    if env.scope != nil do ct_prepare(env.scope, id)
    return ct_interpret(id)
}

ct_resolving: bool

ct_prepare :: proc(s: ^Scope, id: ExprId) {
    saved := ct_resolving
    ct_resolving = true
    defer ct_resolving = saved
    resolve_expr(s, id)
    tc_expr(id)
}

// Called only after normal lookup misses in a comptime expression.
ct_platform_literal :: proc(id: ExprId, name: string) -> bool {
    yes: bool
    switch name {
    case "WINDOWS": yes = compilation_target_os == .Windows
    case "LINUX":   yes = compilation_target_os == .Linux
    case "POSIX":   yes = compilation_target_os != .Windows
    case: return false
    }
    get_expr(id)^ = BoolLitTrue{} if yes else Expr(BoolLitFalse{})
    return true
}

// Struct slots follow declaration order. Arrays store only their explicit
// prefix so a large zero-filled array doesn't require a large allocation.
CtAggregate :: struct {
    ty: TypeId,
    items: []CtValue,
    count: int,
}

ct_number :: proc(id: ExprId, lit: ConstLit) -> (CtValue, CtError) {
    t := expr_ty(id)
    if is_untyped(t) do return lit, {}
    v, why := const_coerce(lit, t)
    if why != "" do return ct_fail(id, "%s", why)
    return v, {}
}

ct_zero :: proc(id: ExprId, t: TypeId) -> (CtValue, CtError) {
    ty := get_type(t)
    #partial switch ty.kind {
    case .Bool: return ct_bool(false), {}
    case .String: return ConstLit{value = ""}, {}
    case .Enum: return CtEnum{t, 0}, {}
    case .FixedSizeArray: return CtAggregate{t, nil, ty.fixed_size_array.size}, {}
    case .Slice: return CtAggregate{t, nil, 0}, {}
    case .Struct:
        if !is_tagged_union(ty) do return CtAggregate{t, nil, len(ty.structure.fields)}, {}
    }
    if is_numeric_typed(t) {
        v, why := const_coerce(const_untyped_int(0), t)
        if why == "" do return v, {}
    }
    return ct_fail(id, "Can't interpret a zero value of %s.", tts(t))
}

ct_bound :: proc(id: ExprId, limit: int) -> (int, CtError) {
    v, err := ct_interpret(id)
    if err.msg != "" do return 0, err
    if lit, ok := v.(ConstLit); ok {
        if n, integer := lit.value.(i128); integer {
            if n >= 0 && n <= i128(limit) do return int(n), {}
            return 0, CtError{fmt.aprintf("Index or bound %v is out of range (maximum %d).", n, limit), id}
        }
    }
    return 0, CtError{"Expected an integer index.", id}
}

ct_length :: proc(v: CtValue) -> int {
    if a, ok := v.(CtAggregate); ok && can_be_indexed(a.ty) do return a.count
    if l, ok := v.(ConstLit); ok {
        if s, str := l.value.(string); str do return len(s)
    }
    return -1
}

ct_item :: proc(id: ExprId, v: CtValue, index: int) -> (CtValue, CtError) {
    if index < 0 || index >= ct_length(v) do return ct_fail(id, "Index out of range.")
    if a, ok := v.(CtAggregate); ok {
        if index < len(a.items) do return a.items[index], {}
        return ct_zero(id, get_indexable_type(a.ty))
    }
    s := v.(ConstLit).value.(string)
    return ConstLit{value = i128(s[index]), type = ty_from_name("byte"), typed = true}, {}
}

ct_sequence :: proc(id: ExprId, ids: []ExprId) -> (CtValue, CtError) {
    t := expr_ty(id)
    count := len(ids)
    if get_type(t).kind == .FixedSizeArray do count = get_type(t).fixed_size_array.size
    if len(ids) > count do return ct_fail(id, "Too many elements in array literal.")
    items := make([]CtValue, len(ids))
    for child, i in ids {
        v, err := ct_interpret(child)
        if err.msg != "" do return nil, err
        items[i] = v
    }
    return CtAggregate{t, items, count}, {}
}

ct_record :: proc(id: ExprId, e: AggregateLit) -> (CtValue, CtError) {
    t := expr_ty(id)
    ty := get_type(t)
    if ty.kind == .Slice || ty.kind == .FixedSizeArray {
        ids := make([]ExprId, len(e.positional))
        defer delete(ids)
        for f, i in e.positional do ids[i] = f.expr
        return ct_sequence(id, ids)
    }
    if ty.kind != .Struct || is_tagged_union(ty) do return ct_fail(id, "Expected a concrete struct literal.")
    items := make([]CtValue, len(ty.structure.fields))
    for f, i in ty.structure.fields {
        child: ExprId
        if len(e.fields) > 0 {
            init, found := e.fields[f.name]
            if !found do return ct_fail(id, "Missing field %s.", f.name)
            child = init.expr
        } else {
            if i >= len(e.positional) do return ct_fail(id, "Missing field %s.", f.name)
            child = e.positional[i].expr
        }
        v, err := ct_interpret(child)
        if err.msg != "" do return nil, err
        items[i] = v
    }
    return CtAggregate{t, items, len(items)}, {}
}

ct_read_field :: proc(id: ExprId, e: FieldAccess) -> (CtValue, CtError) {
    if _, sym := get_expr(e.target).(Symbol); sym {
        if t, named := get_ctx().expr_types[e.target]; named && is_enum(t) do return ct_select(id, t, e.field)
    }
    // The compiler owns this metadata. Never read a target memory address.
    target := e.target
    if d, ok := get_expr(target).(Deref); ok do target = d.expr
    if info, ok := get_expr(target).(TypeInfoOf); ok {
        v, err := ct_interpret(info.expr)
        if err.msg != "" do return nil, err
        key, known := v.(CtType)
        if !known do return ct_fail(id, "Expected a symbolic type id.")
        t := TypeId(key)
        if e.field == "fields" do return ct_reflect_fields(id, t)
        return ct_type_info_field(id, t, e.field)
    }
    v, err := ct_interpret(e.target)
    if err.msg != "" do return nil, err
    a, ok := v.(CtAggregate)
    if !ok || get_type(a.ty).kind != .Struct do return ct_fail(id, "Expected a struct value.")
    fields := get_type(a.ty).structure.fields
    i, found := find_field(fields, e.field)
    if !found do return ct_fail(id, "Unknown field %s.", e.field)
    if i >= len(a.items) do return ct_zero(id, fields[i].type)
    return a.items[i], {}
}

// The public TypeField layout is name, typeid, offset.
// For enums offset is the signed variant value and typeid names the base.
ReflectionField :: struct { name: string, ty: TypeId, offset: i64 }

reflection_fields :: proc(tid: TypeId) -> []ReflectionField {
    t := get_type(tid)
    fields: []Field
    tagged := is_tagged_union(t)
    #partial switch t.kind {
    case .Enum:
        rows := make([]ReflectionField, len(t.enumeration.variants))
        for v, i in t.enumeration.variants {
            rows[i] = ReflectionField{v.name, t.enumeration.base, v.value}
        }
        return rows
    case .Struct:
        fields = t.structure.fields
        if tagged do fields = get_type(fields[1].type).union_fields
    case .Union:
        fields = t.union_fields
    case:
        return nil
    }
    rows := make([]ReflectionField, len(fields))
    offset := 0
    if tagged do offset = struct_field_offset(tid, 1)
    for f, i in fields {
        if t.kind == .Struct && !tagged do offset = align_up(offset, type_align(f.type))
        rows[i] = ReflectionField{f.name, f.type, i64(offset)}
        if t.kind == .Struct && !tagged do offset += type_size(f.type)
    }
    return rows
}

ct_reflect_fields :: proc(id: ExprId, t: TypeId) -> (CtValue, CtError) {
    if !is_complete_type(t) || !is_concrete_type(t) || is_generic(t) {
        return ct_fail(id, "Expected a complete concrete type.")
    }
    fields := reflection_fields(t)
    if fields == nil do return ct_fail(id, "Expected a struct, union or enum.")
    defer delete(fields)
    seq := expr_ty(id)
    elem := get_indexable_type(seq)
    rows := make([]CtValue, len(fields))
    for f, i in fields {
        slots := make([]CtValue, 3)
        slots[0] = ConstLit{value = f.name}
        slots[1] = CtType(type_identity(f.ty))
        slots[2] = ConstLit{value = i128(f.offset), type = ty_from_name("i64"), typed = true}
        rows[i] = CtAggregate{elem, slots, len(slots)}
    }
    return CtAggregate{seq, rows, len(rows)}, {}
}

ct_truth :: proc(id: ExprId) -> (bool, CtError) {
    v, err := ct_interpret(id)
    if err.msg != "" do return false, err
    if lit, ok := v.(ConstLit); ok {
        if b, valid := lit.value.(bool); valid do return b, {}
    }
    return false, CtError{"Expected a boolean.", id}
}

// This path consumes checked AST only. Symbols for constants have already
// been replaced at their use sites by inline_constant.
ct_interpret :: proc(id: ExprId) -> (CtValue, CtError) {
    ctx := get_ctx()
    if id not_in ctx.tc_types do return ct_fail(id, "Expression has not been typechecked.")
    t := expr_ty(id)
    #partial switch e in get_expr(id) {
    case Number:
        l, ok := const_literal(id)
        if !ok do return ct_fail(id, "Invalid number %s.", e.text)
        return ct_number(id, l)
    case String: return ConstLit{value = e.s}, {}
    case BoolLitTrue: return ct_bool(true), {}
    case BoolLitFalse: return ct_bool(false), {}
    case Symbol: return ct_fail(id, "%s has no compile-time value.", e.name)
    case ImplicitSelector:
        if !is_enum(t) do return ct_fail(id, "Expected an enum type for .%s.", e.field)
        return ct_select(id, t, e.field)
    case Binop:
        l, err := ct_interpret(e.left)
        if err.msg != "" do return nil, err
        if e.kind == .LogicalAnd || e.kind == .LogicalOr {
            if lit, ok := l.(ConstLit); ok {
                if b, valid := lit.value.(bool); valid && b == (e.kind == .LogicalOr) do return l, {}
            }
        }
        r, other := ct_interpret(e.right)
        if other.msg != "" do return nil, other
        return ct_apply(id, e.kind, l, r)
    case Ternary:
        b, err := ct_truth(e.cond)
        if err.msg != "" do return nil, err
        return ct_interpret(e.then_expr if b else e.else_expr)
    case UnNot:
        b, err := ct_truth(e.expr)
        if err.msg != "" do return nil, err
        return ct_bool(!b), {}
    case UnNegative:
        // The magnitude of a signed minimum is one above its positive limit.
        if _, number := get_expr(e.expr).(Number); number {
            if l, valid := const_literal(id); valid do return ct_number(id, l)
        }
        v, err := ct_interpret(e.expr)
        if err.msg != "" do return nil, err
        lit, ok := v.(ConstLit)
        if !ok do return ct_fail(id, "Can't negate %s.", ct_kind_name(v))
        n, why := const_negate(lit)
        if why != "" do return ct_fail(id, "%s", why)
        return n, {}
    case Cast:
        v, err := ct_interpret(e.target)
        if err.msg != "" do return nil, err
        if e.coerce {
            if a, ok := v.(CtAggregate); ok && a.ty == t do return a, {}
            if _, ok := v.(CtType); ok && t == ty_from_name("i64") do return v, {}
            return ct_coerce(id, v, t)
        }
        lit, ok := v.(ConstLit)
        if !ok do return ct_fail(id, "Unsupported compile-time cast to %s.", tts(t))
        n, why := const_cast(lit, t)
        if why != "" do return ct_fail(id, "%s", why)
        return n, {}
    case SizeOf:
        ty, ok := ctx.expr_types[id]
        if !ok || !is_concrete_type(ty) || !is_complete_type(ty) do return ct_fail(id, "Size requires a complete concrete type.")
        return ct_number(id, const_untyped_int(i128(type_size(ty))))
    case TypeIdOf:
        ty, ok := ctx.expr_types[id]
        if !ok || !is_concrete_type(ty) do return ct_fail(id, "Expected a concrete type.")
        return CtType(type_identity(ty)), {}
    case FixedSizeArray: return ct_sequence(id, e.initialiser)
    case SliceLit: return ct_sequence(id, e.initialiser)
    case AggregateLit: return ct_record(id, e)
    case FieldAccess: return ct_read_field(id, e)
    case Len:
        ty := get_type(expr_ty(e.target))
        if ty.kind == .FixedSizeArray do return ct_number(id, const_untyped_int(i128(ty.fixed_size_array.size)))
        v, err := ct_interpret(e.target)
        if err.msg != "" do return nil, err
        n := ct_length(v)
        if n < 0 do return ct_fail(id, "Expected a collection.")
        return ct_number(id, const_untyped_int(i128(n)))
    case Index:
        v, err := ct_interpret(e.target)
        if err.msg != "" do return nil, err
        n := ct_length(v)
        if n <= 0 do return ct_fail(e.index, "Cannot index an empty or unavailable collection.")
        i, bad := ct_bound(e.index, n-1)
        if bad.msg != "" do return nil, bad
        return ct_item(id, v, i)
    case TakeSlice:
        v, err := ct_interpret(e.target)
        if err.msg != "" do return nil, err
        n := ct_length(v)
        if n < 0 do return ct_fail(id, "Expected a collection.")
        lo, hi := 0, n
        if !e.empty_start {
            lo, err = ct_bound(e.start, n)
            if err.msg != "" do return nil, err
        }
        if !e.empty_end {
            hi, err = ct_bound(e.end, n)
            if err.msg != "" do return nil, err
        }
        if lo > hi do return ct_fail(id, "Slice start exceeds its end.")
        if a, ok := v.(CtAggregate); ok {
            m := len(a.items)
            return CtAggregate{t, a.items[min(lo,m):min(hi,m)], hi-lo}, {}
        }
        s := v.(ConstLit).value.(string)
        return ConstLit{value = s[lo:hi]}, {}
    case FnCall, FnLit, GenericInst: return ct_fail(id, "Functions cannot be executed at compile time.")
    case Reference: return ct_fail(id, "Cannot take an address at compile time.")
    case Deref: return ct_fail(id, "Cannot dereference a pointer at compile time.")
    case SliceFrom: return ct_fail(id, "Cannot read a slice from a pointer at compile time.")
    case Transmute: return ct_fail(id, "Cannot reinterpret memory at compile time.")
    }
    return ct_fail(id, "Cannot interpret this expression at compile time.")
}

// Legacy parser directives only.
ct_early_eval :: proc(env: CtEnv, id: ExprId) -> (CtValue, CtError) {
    #partial switch e in get_expr(id) {
    case Number:
        if strings.contains_rune(e.text, '.') {
            f, ok := strconv.parse_f64(e.text)
            if !ok do return ct_fail(id, "Invalid number %s.", e.text)
            return ConstLit{value = f}, {} // OPUS-5.6: a ConstLit
        }
        n, ok := parse_integer_literal_exact(e.text) // OPUS-5.6: + _exact, up to u64
        if !ok do return ct_fail(id, "Integer %s is too large or not valid.", e.text)
        return const_untyped_int(n), {}
    case String:           return ConstLit{value = e.s}, {}
    case BoolLitTrue:      return ct_bool(true), {}
    case BoolLitFalse:     return ct_bool(false), {}
    case ImplicitSelector: return CtSelector{e.field}, {}
    case Symbol:           return ct_symbol(env, id, e.name)
    case Binop:            return ct_binop(env, id, e)
    case FieldAccess:      return ct_field(env, id, e)
    case Cast:             return ct_cast(env, id, e)

    case UnNegative: // OPUS-5.6: shares const_negate with ordinary constants
        v, err := ct_eval(env, e.expr)
        if err.msg != "" do return nil, err
        lit, is_lit := v.(ConstLit)
        if !is_lit do return ct_fail(id, "Can't negate %s.", ct_kind_name(v))
        r, why := const_negate(lit)
        if why != "" do return ct_fail(id, "%s", why)
        return r, {}

    case UnNot:
        b, err := ct_eval_bool(env, e.expr)
        if err.msg != "" do return nil, err
        return ct_bool(!b), {}

    case Ternary: // OPUS-5.5: only the chosen branch is evaluated
        c, err := ct_eval_bool(env, e.cond)
        if err.msg != "" do return nil, err
        return ct_eval(env, e.then_expr if c else e.else_expr)

    case Len:
        v, err := ct_eval(env, e.target)
        if err.msg != "" do return nil, err
        if lit, is_lit := v.(ConstLit); is_lit { // OPUS-5.6: a ConstLit
            if s, ok := lit.value.(string); ok do return const_untyped_int(i128(len(s))), {}
        }
        return ct_fail(id, "len() at compile time needs a string, got %s.", ct_kind_name(v))

    case SizeOf:
        t, err := ct_query_type(env, id, e.t, e.expr, "@size_of")
        if err.msg != "" do return nil, err
        // OPUS-5.6: was silently 0 for a type declared further down
        if !is_complete_type(t) do return ct_fail(id, "@size_of: type %s isn't complete at this point.", tts(t))
        return const_untyped_int(i128(type_size(t))), {}

    case TypeIdOf:
        t, err := ct_query_type(env, id, e.t, e.expr, "@type_id")
        if err.msg != "" do return nil, err
        return CtType(type_identity(t)), {} // OPUS-5.5: same id as the run-time type_id
    }
    return ct_fail(id, "This isn't a compile-time value. Literals, `::` constants, operators, Enum.member and @type_id / @size_of / @type_info work here.")
}

ct_eval_bool :: proc(env: CtEnv, id: ExprId) -> (bool, CtError) {
    v, err := ct_eval(env, id)
    if err.msg != "" do return false, err
    lit, _ := v.(ConstLit) // OPUS-5.6: a ConstLit
    b, ok := lit.value.(bool)
    if !ok do return false, CtError{fmt.aprintf("Expected a true/false condition, got %s.", ct_kind_name(v)), id}
    return b, {}
}

ct_object_kind_name :: proc(k: ObjectKind) -> string {
    #partial switch k {
    case .Variable:       return "variable"
    case .Argument:       return "parameter"
    case .LoopVariable:   return "loop variable"
    case .FunctionSymbol: return "function"
    }
    return "name"
}

ct_symbol :: proc(env: CtEnv, id: ExprId, name: string) -> (CtValue, CtError) {
    ctx := get_ctx()
    if env.consts != nil {
        if value, found := env.consts[name]; found {
            if ct_parse_active[name] do return ct_fail(id, "Constant \"%s\" is defined in terms of itself.", name)
            ct_parse_active[name] = true
            defer delete_key(&ct_parse_active, name)
            return ct_constant(env, value) // OPUS-5.6: was ct_eval on a fresh copy
        }
    }
    if env.scope != nil {
        if oid, found := scope_get_object(env.scope, name); found {
            o := get_obj(oid)
            if o.kind != .Constant {
                return ct_fail(id, "\"%s\" is a %s, not a compile-time constant (only `::` constants work here).",
                    name, ct_object_kind_name(o.kind))
            }
            if const_active[oid] do return ct_fail(id, "Constant \"%s\" is defined in terms of itself.", name)
            const_active[oid] = true
            defer delete_key(&const_active, oid)
            return ct_constant(CtEnv{scope = const_decl_scope(oid)}, ctx.const_values[oid]) // OPUS-5.6: was ct_eval on a fresh copy
        }
    }
    // target names, unless the program declares its own
    switch name {
    case "WINDOWS": return ct_bool(compilation_target_os == .Windows), {}
    case "LINUX":   return ct_bool(compilation_target_os == .Linux), {}
    case "POSIX":   return ct_bool(compilation_target_os != .Windows), {}
    }
    if env.parse_time do return ct_fail(id, "\"%s\" isn't known here. %s", name, PARSE_TIME_HINT)
    return ct_fail(id, "\"%s\" isn't a compile-time constant.", name)
}

// OPUS-5.6: each constant is evaluated once, not once per use
ct_constant :: proc(env: CtEnv, value: ExprId) -> (CtValue, CtError) {
    if v, done := ct_const_cache[value]; done do return v, {}
    early := env
    early.parse_time = true
    v, err := ct_early_eval(early, clone_expr(get_ctx(), value))
    if err.msg == "" do ct_const_cache[value] = v
    return v, err
}

ct_find_type :: proc(env: CtEnv, name: string) -> (TypeId, bool) {
    if env.scope == nil do return 0, false
    return scope_find_type(env.scope, name)
}

// Is every name in the type known in this scope? Used at parse time, where
// resolving an unknown name would stop the compiler with a misleading message.
ct_spec_known :: proc(s: ^Scope, spec: TypeSpecifier) -> (missing: string, ok: bool) {
    #partial switch t in spec {
    case BaseType:
        if _, found := scope_find_type(s, t.ident); found do return "", true
        return t.ident, false
    case PointerType:    return ct_spec_known(s, t.ptr^)
    case SliceSpecifier: return ct_spec_known(s, t.base^)
    case AnySpecifier:   return "", true
    case FixedArreySpecifier:
        if t.size_expr != nil do return "an array with a computed size", false
        return ct_spec_known(s, t.base^)
    }
    return "a type written this way", false
}

ct_resolve_spec :: proc(env: CtEnv, at: ExprId, spec: TypeSpecifier) -> (TypeId, CtError) {
    if env.parse_time {
        if missing, ok := ct_spec_known(env.scope, spec); !ok {
            return 0, CtError{fmt.aprintf("Type \"%s\" isn't known here. %s", missing, PARSE_TIME_HINT), at}
        }
    }
    return resolve_type_specifier(env.scope, spec, allow_generic_dec = false), {}
}

// The type that @size_of / @type_id (and size_of / type_id) ask about.
ct_query_type :: proc(env: CtEnv, id: ExprId, spec: Maybe(TypeSpecifier), inner: Maybe(ExprId), what: string) -> (TypeId, CtError) {
    tid: TypeId
    if env.parse_time {
        s, has := spec.?
        if !has {
            sym, is_sym := get_expr(inner.?).(Symbol)
            if !is_sym do return 0, CtError{fmt.aprintf("%s needs a type here.", what), id}
            s = BaseType{ident = sym.name, span = get_span(inner.?)}
        }
        t, err := ct_resolve_spec(env, id, s)
        if err.msg != "" do return 0, err
        tid = t
    } else {
        resolve_expr(env.scope, id) // the resolver works out type vs value
        names_type := false
        #partial switch n in get_expr(id) {
        case SizeOf:   names_type = n.t != nil || n.names_type
        case TypeIdOf: names_type = n.t != nil || n.names_type
        }
        if !names_type {
            return 0, CtError{fmt.aprintf("%s at compile time needs a type, not a value: write the type itself.", what), id}
        }
        t, found := get_ctx().expr_types[id]
        if !found do return 0, CtError{fmt.aprintf("%s: no type was resolved.", what), id}
        tid = t
    }
    if !is_concrete_type(tid) {
        return 0, CtError{fmt.aprintf("%s of %s depends on a type parameter that isn't known here.", what, tts(tid)), id}
    }
    if get_type(tid).kind == .Invalid {
        return 0, CtError{fmt.aprintf("%s: type %s isn't complete at this point.", what, tts(tid)), id}
    }
    return tid, {}
}

// Matches the size the runtime type table stores.
// ASTRA-6.2 Use target layout for compile-time size queries.
ct_info_size :: proc(t: TypeId) -> int {
    if get_type(t).kind == .Void do return 0
    return type_size(t)
}

ct_type_info_field :: proc(at: ExprId, t: TypeId, field: string) -> (CtValue, CtError) {
    ty := get_type(t)
    switch field {
    case "name":  return ConstLit{value = tts(t)}, {} // OPUS-5.6: a ConstLit
    case "kind":  return CtEnum{ty_from_name("TypeKind"), i64(info_kind(t))}, {} // OPUS-5.5: TypeKind member; info_kind so tagged unions say TaggedUnion
    case "size":
        if !is_complete_type(t) do return ct_fail(at, "Type %s isn't complete at this point.", tts(t)) // OPUS-5.6
        return ct_i64(ct_info_size(t)), {}
    case "count":
        if ty.kind == .FixedSizeArray do return ct_i64(ty.fixed_size_array.size), {}
        return ct_i64(0), {}
    case "elem", "fields":
        return ct_fail(at, "@type_info(T).%s holds type ids, which are only numbered when the program is built. Read it at run time.", field)
    }
    return ct_fail(at, "TypeInfo has no field \"%s\" (it has name, kind, size, elem, count and fields).", field)
}

ct_field :: proc(env: CtEnv, id: ExprId, e: FieldAccess) -> (CtValue, CtError) {
    target := e.target
    if d, is_deref := get_expr(target).(Deref); is_deref do target = d.expr

    // @type_info(T).field (and type_info(type_id(T)).field)
    if info, is_info := get_expr(target).(TypeInfoOf); is_info {
        v, err := ct_eval(env, info.expr)
        if err.msg != "" do return nil, err
        t, is_type := v.(CtType)
        if !is_type do return ct_fail(info.expr, "@type_info needs a type here, got %s.", ct_kind_name(v))
        return ct_type_info_field(id, TypeId(t), e.field)
    }

    // Enum.member
    if sym, is_sym := get_expr(e.target).(Symbol); is_sym {
        if tid, found := ct_find_type(env, sym.name); found && get_type(tid).kind == .Enum {
            return ct_select(id, tid, e.field)
        }
    }
    return ct_fail(id, "Only Enum.member and @type_info(T).field can be read at compile time.")
}

ct_select :: proc(at: ExprId, enum_ty: TypeId, name: string) -> (CtValue, CtError) {
    v, found := enum_variant_value(enum_ty, name)
    if !found do return ct_fail(at, "Enum %s has no member \"%s\".", tts(enum_ty), name)
    return CtEnum{enum_ty, v}, {}
}

// OPUS-5.6: ct_wrap_int moved into const_cast, next to the rest of the typed
// arithmetic. These two make values with the types the same thing has at run time.
ct_bool :: proc(b: bool) -> ConstLit { return ConstLit{value = b} }
ct_i64 :: proc(n: int) -> ConstLit { return ConstLit{value = i128(n), type = ty_from_name("i64"), typed = true} }

ct_cast :: proc(env: CtEnv, id: ExprId, e: Cast) -> (CtValue, CtError) {
    v, err := ct_eval(env, e.target)
    if err.msg != "" do return nil, err
    to, terr := ct_resolve_spec(env, id, e.to)
    if terr.msg != "" do return nil, terr
    // OPUS-5.6: both kinds follow the rules the checker has for them
    if e.coerce do return ct_coerce(e.target, v, to)
    lit, is_lit := v.(ConstLit)
    if !is_lit do return ct_fail(id, "cast at compile time only converts between numbers (got %s to %s).", ct_kind_name(v), tts(to))
    r, why := const_cast(lit, to)
    if why != "" do return ct_fail(id, "%s", why)
    return r, {}
}

// OPUS-5.6: the value of `NAME : T : value`, checked against T
ct_coerce :: proc(at: ExprId, v: CtValue, to: TypeId) -> (CtValue, CtError) {
    switch x in v {
    case ConstLit:
        r, why := const_coerce(x, to)
        if why != "" do return ct_fail(at, "%s", why)
        return r, {}
    case CtEnum:     if x.ty == to do return x, {}
    case CtSelector: if is_enum(to) do return ct_select(at, to, x.name)
    case CtAggregate: if x.ty == to do return x, {}
    case CtType:
    }
    return ct_fail(at, "Can't use %s as a constant of type %s.", ct_kind_name(v), tts(to))
}

ct_binop :: proc(env: CtEnv, id: ExprId, e: Binop) -> (CtValue, CtError) {
    if e.kind == .LogicalAnd || e.kind == .LogicalOr {
        l, lerr := ct_eval_bool(env, e.left)
        if lerr.msg != "" do return nil, lerr
        // the right side is never evaluated when the left decides
        if (e.kind == .LogicalAnd && !l) || (e.kind == .LogicalOr && l) do return ct_bool(l), {} // OPUS-5.6: a ConstLit
        r, rerr := ct_eval_bool(env, e.right)
        if rerr.msg != "" do return nil, rerr
        return ct_bool(r), {} // OPUS-5.6: a ConstLit
    }
    l, lerr := ct_eval(env, e.left)
    if lerr.msg != "" do return nil, lerr
    r, rerr := ct_eval(env, e.right)
    if rerr.msg != "" do return nil, rerr
    return ct_apply(id, e.kind, l, r)
}

ct_compare :: proc(op: BinopKind, a, b: $T) -> (result: bool, ok: bool) {
    #partial switch op {
    case .Equal:        return a == b, true
    case .NotEqual:     return a != b, true
    case .Less:         return a < b, true
    case .LessEqual:    return a <= b, true
    case .Greater:      return a > b, true
    case .GreaterEqual: return a >= b, true
    }
    return false, false
}

ct_apply :: proc(at: ExprId, op: BinopKind, left, right: CtValue) -> (CtValue, CtError) {
    l, r := left, right

    // `.member` takes its enum from the other side
    if s, ok := r.(CtSelector); ok {
        if en, is_enum := l.(CtEnum); is_enum {
            v, err := ct_select(at, en.ty, s.name)
            if err.msg != "" do return nil, err
            r = v
        }
    }
    if s, ok := l.(CtSelector); ok {
        if en, is_enum := r.(CtEnum); is_enum {
            v, err := ct_select(at, en.ty, s.name)
            if err.msg != "" do return nil, err
            l = v
        }
    }

    // enum members compare by value, within one enum
    if a, ok := l.(CtEnum); ok {
        b, same := r.(CtEnum)
        if !same || a.ty != b.ty {
            return ct_fail(at, "Can't compare %s with %s.", ct_kind_name(l), ct_kind_name(r))
        }
        if res, is_cmp := ct_compare(op, a.value, b.value); is_cmp do return ct_bool(res), {} // OPUS-5.6: a ConstLit
        return ct_fail(at, "Only comparisons work on enum members, not %s.", ct_op_text(op))
    }

    // OPUS-5.6: numbers, bools and strings go through const_binop, the same code
    // that works out constants in ordinary expressions (was ct_int_op / ct_float_op)
    if a, ok := l.(ConstLit); ok {
        if b, also := r.(ConstLit); also {
            res, why := const_binop(op, a, b)
            if why != "" do return ct_fail(at, "%s", why)
            return res, {}
        }
    }
    if a, ok := l.(CtType); ok {
        if b, also := r.(CtType); also {
            if op == .Equal do return ct_bool(a == b), {}
            if op == .NotEqual do return ct_bool(a != b), {}
        }
    }
    return ct_fail(at, "Can't use %s on %s and %s at compile time.", ct_op_text(op), ct_kind_name(l), ct_kind_name(r))
}

// OPUS-5.6: ct_int_op and ct_float_op were here, const_binop replaces them.

// Does `subject` equal any of a @switch case's values?
ct_case_matches :: proc(env: CtEnv, subject: CtValue, values: []ExprId) -> (bool, CtError) {
    for v in values {
        cv, err := ct_eval(env, v)
        if err.msg != "" do return false, err
        eq, eerr := ct_apply(v, .Equal, subject, cv)
        if eerr.msg != "" do return false, eerr
        if eq.(ConstLit).value.(bool) do return true, {} // OPUS-5.6: a ConstLit
    }
    return false, {}
}

// Which branch of a statement-level @if / @switch is taken; -1 for none.
ct_choose :: proc(env: CtEnv, node: ComptimeIf) -> (int, CtError) {
    if subject, is_switch := node.subject.?; is_switch {
        if !env.parse_time && env.scope != nil {
            ct_prepare(env.scope, subject)
            _, problem := ct_interpret(subject)
            if problem.msg != "" do return -1, problem
            fallback := -1
            for b, index in node.branches {
                if len(b.values) == 0 {
                    fallback = index
                    continue
                }
                for v in b.values {
                    ct_prepare(env.scope, v)
                    _, valid, why := binop(.Equal, subject, v)
                    if !valid do return -1, CtError{why, v}
                    // Equality can settle an untyped subject or selector.
                    left, le := ct_interpret(subject)
                    if le.msg != "" do return -1, le
                    right, re := ct_interpret(v)
                    if re.msg != "" do return -1, re
                    eq, err := ct_apply(v, .Equal, left, right)
                    if err.msg != "" do return -1, err
                    if eq.(ConstLit).value.(bool) do return index, {}
                }
            }
            return fallback, {}
        }
        sv, err := ct_eval(env, subject)
        if err.msg != "" do return -1, err
        fallback := -1
        for b, index in node.branches {
            if len(b.values) == 0 {
                fallback = index
                continue
            }
            hit, merr := ct_case_matches(env, sv, b.values)
            if merr.msg != "" do return -1, merr
            if hit do return index, {}
        }
        return fallback, {}
    }
    for b, index in node.branches {
        cond, has := b.cond.?
        if !has do return index, {} // else
        taken, err := ct_eval_bool(env, cond)
        if err.msg != "" do return -1, err
        if taken do return index, {}
    }
    return -1, {}
}

// Stops compilation with the error, pointing at the expression.
ct_report :: proc(err: CtError) -> ! {
    compile_error(get_span(err.at), "%s", err.msg) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
}

ct_check_assert :: proc(env: CtEnv, a: ComptimeAssert, span: Span) {
    holds, err := ct_eval_bool(env, a.cond)
    if err.msg != "" do ct_report(err)
    if holds do return
    if a.message != "" do compile_error(span, "Compile-time assertion failed: %s", a.message) // OPUS-5.5: compile_error (was highlight_lines + gala_panic)
    compile_error(span, "Compile-time assertion failed.")
}

// ---------------------------------------------------------------------------
// OPUS-5.6: constant values
// ---------------------------------------------------------------------------
//
// One set of rules for arithmetic on known values. ct_eval uses it for @if,
// @assert and array sizes, const_literal for constants in ordinary code, so a
// sum has the same type and the same value in both:
//   - an untyped number takes the type of the typed one next to it
//   - two different types don't mix
//   - a result outside its type is an error (300 for a u8), it doesn't wrap

ConstLit :: struct {
    value: union { i128, f64, bool, string },
    type:  TypeId, // for typed numbers, otherwise 0
    typed: bool,
    // Untyped integers: the value if the whole expression ends up as a float.
    // `x: f64 = 1 / 2` is 0.5, `x: i64 = 1 / 2` is 0.
    real: f64,
}

const_untyped_int :: proc(n: i128) -> ConstLit { return ConstLit{value = n, real = f64(n)} }

const_kind_name :: proc(l: ConstLit) -> string {
    switch _ in l.value {
    case i128:   return "an integer"
    case f64:    return "a float"
    case bool:   return "a bool"
    case string: return "a string"
    }
    return "nothing"
}

// An untyped integer whose integer and float values differ (see ConstLit.real).
const_is_inexact :: proc(l: ConstLit) -> bool {
    n, is_int := l.value.(i128)
    return is_int && !l.typed && f64(n) != l.real
}

// Is the value inside its type? `why` is empty when it is.
@(private="file")
const_checked :: proc(l: ConstLit) -> (lit: ConstLit, why: string) {
    l := l
    #partial switch v in l.value {
    case i128:
        if !l.typed {
            if abs(v) > i128(1) << 100 do return l, "Integer constant is too large."
            return l, ""
        }
        lo, hi, _ := integer_type_range(l.type)
        if v < lo || v > hi {
            why = fmt.aprintf("%v doesn't fit in %s (%v to %v).", v, tts(l.type), lo, hi)
            const_overflow = why
        }
    case f64:
        if l.typed && get_type(l.type).kind == .Flt32 do l.value = f64(f32(v))
        r := l.value.(f64)
        if r - r != 0 do return l, "The result is not a finite number."
    }
    return l, why
}

const_negate :: proc(l: ConstLit) -> (ConstLit, string) {
    l := l
    #partial switch v in l.value {
    case i128: l.value, l.real = -v, -l.real
    case f64:  l.value = -v
    case:      return l, fmt.aprintf("Can't negate %s.", const_kind_name(l))
    }
    return const_checked(l)
}

// `x: T = l`
const_coerce :: proc(l: ConstLit, to: TypeId) -> (ConstLit, string) {
    l := l
    if l.typed {
        if l.type == to do return l, ""
        return l, fmt.aprintf("Types %s and %s don't match.", tts(l.type), tts(to))
    }
    _, _, to_int := integer_type_range(to)
    switch _ in l.value {
    case i128:
        if is_float(to) do l.value = l.real
        if to_int || is_float(to) {
            l.type, l.typed = to, true
            return const_checked(l)
        }
    case f64:
        if is_float(to) {
            l.type, l.typed = to, true
            return const_checked(l)
        }
    case bool:   if is_bool(to) do return l, ""
    case string: if get_type(to).kind == .String do return l, ""
    }
    return l, fmt.aprintf("Can't use %s as a constant of type %s.", const_kind_name(l), tts(to))
}

// `cast(to) l`. A typed integer is cut down to the new size, as at run time. A
// plain literal has to fit: `cast(u8)300` is an error there too.
const_cast :: proc(l: ConstLit, to: TypeId) -> (ConstLit, string) {
    _, _, to_int := integer_type_range(to)
    #partial switch v in l.value {
    case i128:
        if !l.typed do return const_coerce(l, to)
        if is_float(to) do return const_checked(ConstLit{value = f64(v), type = to, typed = true})
        if to_int {
            bits := uint(type_size(to) * 8)
            cut := v & (i128(1) << bits - 1)
            if is_integer_signed(to) && (cut >> (bits - 1)) & 1 == 1 do cut -= i128(1) << bits
            return ConstLit{value = cut, type = to, typed = true}, ""
        }
    case f64:
        if is_float(to) do return const_checked(ConstLit{value = v, type = to, typed = true})
        if to_int {
            if abs(v) > 1e30 do return l, fmt.aprintf("%v doesn't fit in %s.", v, tts(to))
            return const_checked(ConstLit{value = i128(v), type = to, typed = true})
        }
    case: // the same type is fine
        return const_coerce(l, to)
    }
    return l, fmt.aprintf("cast at compile time only converts between numbers (got %s to %s).", const_kind_name(l), tts(to))
}

const_binop :: proc(op: BinopKind, left, right: ConstLit) -> (lit: ConstLit, why: string) {
    a, b := left, right
    mismatch :: proc(op: BinopKind, a, b: ConstLit) -> string {
        if a.typed && b.typed do return fmt.aprintf("Can't use `%s` on %s and %s; convert one with cast.", ct_op_text(op), tts(a.type), tts(b.type))
        return fmt.aprintf("Can't use %s on %s and %s at compile time.", ct_op_text(op), const_kind_name(a), const_kind_name(b))
    }
    if a.typed && b.typed && a.type != b.type do return a, mismatch(op, a, b)

    // an untyped number takes the other side's type
    if a.typed != b.typed {
        untyped, typed := &b if a.typed else &a, a if a.typed else b
        fits: string
        untyped^, fits = const_coerce(untyped^, typed.type)
        if fits != "" do return a, fits
    }
    _, af := a.value.(f64)
    _, bf := b.value.(f64)
    if af != bf { // both untyped: an integer next to a float becomes one
        other := &b if af else &a
        if _, is_int := other.value.(i128); !is_int do return a, mismatch(op, a, b)
        other.value = other.real
    }

    #partial switch x in a.value {
    case string:
        y, same := b.value.(string)
        if !same do break
        if res, is_cmp := ct_compare(op, x, y); is_cmp do return ConstLit{value = res}, ""
    case bool:
        y, same := b.value.(bool)
        if !same do break
        #partial switch op {
        case .Equal:      return ConstLit{value = x == y}, ""
        case .NotEqual:   return ConstLit{value = x != y}, ""
        case .LogicalAnd: return ConstLit{value = x && y}, ""
        case .LogicalOr:  return ConstLit{value = x || y}, ""
        }
    case f64:
        y, same := b.value.(f64)
        if !same do break
        if res, is_cmp := ct_compare(op, x, y); is_cmp do return ConstLit{value = res}, ""
        #partial switch op {
        case .Addition:    a.value = x + y
        case .Subtraction: a.value = x - y
        case .Multiply:    a.value = x * y
        case .Divide:
            if y == 0 do return a, "Division by zero."
            a.value = x / y
        case: return a, fmt.aprintf("Can't use %s on floats.", ct_op_text(op))
        }
        return const_checked(a)
    case i128:
        y, same := b.value.(i128)
        if !same do break
        if res, is_cmp := ct_compare(op, x, y); is_cmp do return ConstLit{value = res}, ""
        whole := true // the float value is just the integer one
        #partial switch op {
        case .Addition:    a.value, a.real, whole = x + y, a.real + b.real, false
        case .Subtraction: a.value, a.real, whole = x - y, a.real - b.real, false
        case .Multiply:
            if x != 0 && abs(y) > (i128(1) << 100) / abs(x) do return a, "Integer constant is too large."
            a.value, a.real, whole = x * y, a.real * b.real, false
        case .Divide, .Modulo:
            if y == 0 do return a, "Division by zero."
            if op == .Divide do a.value, a.real, whole = x / y, a.real / b.real, false
            else do a.value = x % y
        case .BitAnd: a.value = x & y
        case .BitOr:  a.value = x | y
        case .BitXor: a.value = x ~ y
        case .ShiftLeft, .ShiftRight:
            if y < 0 || y >= 64 do return a, fmt.aprintf("Shift count %v is out of range (0 to 63).", y)
            if op == .ShiftLeft && abs(x) > (i128(1) << 100) >> u64(y) do return a, "Integer constant is too large."
            a.value = x << u64(y) if op == .ShiftLeft else x >> u64(y)
        case: return a, mismatch(op, a, b)
        }
        if whole do a.real = f64(a.value.(i128))
        return const_checked(a)
    }
    return a, mismatch(op, a, b)
}

// ---- constants in resolved code ----
//
// const_literal works out a resolved expression that comes down to one number,
// bool or string. ok is false when there is no such literal, or when the
// expression is wrong. The caller then keeps the expression, and the checker
// reports what is wrong with it.

// Set when const_literal gave up because a typed number left its type's range.
const_overflow: string

// The value of an integer expression, when it is known while compiling.
const_int :: proc(id: ExprId) -> (i128, bool) {
    lit, ok := const_literal(id)
    if !ok do return 0, false
    return lit.value.(i128)
}

const_literal :: proc(id: ExprId) -> (lit: ConstLit, ok: bool) {
    why: string
    #partial switch e in get_expr(id) {
    case Number:
        if is_float_literal(e.text) {
            f := strconv.parse_f64(e.text) or_return
            return ConstLit{value = f}, true
        }
        n := parse_integer_literal_exact(e.text) or_return
        return const_untyped_int(n), true
    case String:       return ConstLit{value = e.s}, true
    case BoolLitTrue:  return ConstLit{value = true}, true
    case BoolLitFalse: return ConstLit{value = false}, true
    case Len:
        target := const_literal(e.target) or_return
        s := target.value.(string) or_return
        return const_untyped_int(i128(len(s))), true
    case SizeOf:
        t := get_ctx().expr_types[id] or_return
        if is_generic(t) || !is_complete_type(t) do return {}, false
        return const_untyped_int(i128(type_size(t))), true
    case UnNot:
        inner := const_literal(e.expr) or_return
        b := inner.value.(bool) or_return
        return ConstLit{value = !b}, true
    case UnNegative:
        inner := const_literal(e.expr) or_return
        lit, why = const_negate(inner)
        return lit, why == ""
    case Ternary:
        cond := const_literal(e.cond) or_return
        a := const_literal(e.then_expr) or_return
        b := const_literal(e.else_expr) or_return
        if !const_same_type(a, b) do return {}, false
        return a if cond.value.(bool) or_return else b, true
    case Cast:
        inner := const_literal(e.target) or_return
        to := get_ctx().expr_types[id] or_return
        if e.coerce do lit, why = const_coerce(inner, to)
        else        do lit, why = const_cast(inner, to)
        return lit, why == ""
    case Binop:
        a := const_literal(e.left) or_return
        // && and || need both sides here: a wrong right side is still an error
        b := const_literal(e.right) or_return
        lit, why = const_binop(e.kind, a, b)
        return lit, why == ""
    }
    return {}, false
}

@(private="file")
const_same_type :: proc(a, b: ConstLit) -> bool {
    if a.typed != b.typed || a.type != b.type do return false
    switch _ in a.value {
    case i128:   _, same := b.value.(i128);   return same
    case f64:    _, same := b.value.(f64);    return same
    case bool:   _, same := b.value.(bool);   return same
    case string: _, same := b.value.(string); return same
    }
    return false
}

// The literal as an expression. `made` is false when none can be written: an
// integer larger than u64, or one that differs as a float (see ConstLit.real).
const_literal_expr :: proc(l: ConstLit, span: Span) -> (id: ExprId, made: bool) {
    if const_is_inexact(l) do return 0, false
    #partial switch v in l.value {
    case bool:
        return add_expr(BoolLitTrue{} if v else Expr(BoolLitFalse{}), span), true
    case string:
        return add_expr(String{v}, span), true
    case i128:
        n := abs(v)
        if n > i128(max(u64)) do return 0, false
        id = add_expr(Number{fmt.aprintf("%d", u64(n))}, span)
        if v < 0 do id = add_expr(UnNegative{id}, span)
    case f64:
        text := fmt.aprintf("%v", abs(v))
        if !is_float_literal(text) { // 100 -> 100.0, 1e+30 -> 1.0e+30
            at := strings.index_byte(text, 'e')
            if at < 0 do at = len(text)
            text = strings.concatenate({text[:at], ".0", text[at:]})
        }
        if back, ok := strconv.parse_f64(text); !ok || back != abs(v) do return 0, false
        id = add_expr(Number{text}, span)
        if v < 0 do id = add_expr(UnNegative{id}, span)
    }
    if l.typed {
        // the built-in name, which every module knows
        spec := BaseType{ident = get_type(l.type).name, span = span}
        id = add_expr(Cast{to = spec, target = id, coerce = true}, span)
    }
    return id, true
}

// Store one value per iteration. The optional i64 index is its position.
tc_comptime_for :: proc(scope: ^Scope, id: StmtId, loop: ComptimeForLoop) {
    node := loop
    span := get_span(id)
    ct_prepare(scope, node.expr)
    loop_scope := new_scope(scope)
    for &n in node.names {
        n.oid = new_object(&loop_scope, {kind=.LoopVariable, read_only=.LoopVar, name=n.name}, n.span)
    }
    t := expr_ty(node.expr)
    if get_type(t).kind == .UntypedInteger {
        t = ty_from_name("i64")
        propagate_type(t, node.expr)
    }

    counted := is_integer(t)
    if counted {
        if len(node.names) != 1 do compile_error(span, "An integer loop takes one counter.")
        get_obj(node.names[0].oid).type = t
    } else if can_be_indexed(t) {
        if len(node.names) < 1 || len(node.names) > 2 {
            compile_error(span, "A collection loop takes an element and an optional index.")
        }
        get_obj(node.names[0].oid).type = get_indexable_type(t)
        if len(node.names) == 2 do get_obj(node.names[1].oid).type = ty_from_name("i64")
    } else {
        compile_error(get_span(node.expr), "Can't iterate over type %s.", tts(t))
    }

    iterable, err := ct_interpret(node.expr)
    if err.msg != "" do ct_report(err)

    count := ct_length(iterable)
    if counted {
        lit, ok := iterable.(ConstLit)
        if !ok do compile_error(get_span(node.expr), "Expected an integer loop bound.")
        n, integer := lit.value.(i128)
        if !integer do compile_error(get_span(node.expr), "Expected an integer loop bound.")
        if n > i128(max(int) / size_of(CtValue)) {
            compile_error(get_span(node.expr), "Too many compile-time iterations to store.")
        }
        count = int(max(i128(0), n))
    }
    if count < 0 do compile_error(get_span(node.expr), "Expected a compile-time collection.")
    if count > max(int) / size_of(CtValue) {
        compile_error(get_span(node.expr), "Too many compile-time iterations to store.")
    }

    node.values = make([]CtValue, count)
    for k in 0..<count {
        if counted {
            node.values[k] = ConstLit{value = i128(k), real = f64(k), type = t, typed = true}
        } else {
            item, problem := ct_item(node.expr, iterable, k)
            if problem.msg != "" do ct_report(problem)
            node.values[k] = item
        }
    }
    get_stmt(id)^ = node

    tc_loop_body(&loop_scope, id, node.block.stmts)
    if loop_has_break_or_continue(id) {
        compile_error(span, "A compile-time loop cannot be a break or continue target.")
    }
}
