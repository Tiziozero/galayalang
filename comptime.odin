package main

// OPUS-5.5: new file. The compile-time evaluator behind @if, @switch, @assert,
// `@link(cond, ...)`, array sizes and enum member values.
//
// Values: integers, floats, booleans, strings, types (@type_id) and enum members.
// Expressions: literals, `::` constants, WINDOWS / LINUX / POSIX, unary - and !,
// every binary operator (&& and || short-circuit, so the right side may name
// things that only exist on another platform), len("..."), cast(T) between
// numbers, Enum.member, `.member` against an enum value, @type_id(T),
// @size_of(T) and @type_info(T).name / .kind / .size / .count. (OPUS-5.5: plain size_of removed)

import "core:fmt"
import "core:strconv"
import "core:strings"

CtType     :: distinct TypeId               // the value of @type_id(T)
CtEnum     :: struct { ty: TypeId, value: i64 }
CtSelector :: struct { name: string }      // `.name` before its enum is known

CtValue :: union { i64, f64, bool, string, CtType, CtEnum, CtSelector }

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

ct_parse_active: map[string]bool // this-file constants being evaluated, to catch cycles

ct_fail :: proc(at: ExprId, format: string, args: ..any) -> (CtValue, CtError) {
    return nil, CtError{fmt.aprintf(format, ..args), at}
}

ct_kind_name :: proc(v: CtValue) -> string {
    switch x in v {
    case i64:        return "an integer"
    case f64:        return "a float"
    case bool:       return "a bool"
    case string:     return "a string"
    case CtType:     return "a type"
    case CtEnum:     return fmt.aprintf("a member of %s", tts(x.ty))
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

ct_eval :: proc(env: CtEnv, id: ExprId) -> (CtValue, CtError) {
    #partial switch e in get_expr(id) {
    case Number:
        if strings.contains_rune(e.text, '.') {
            f, ok := strconv.parse_f64(e.text)
            if !ok do return ct_fail(id, "Invalid number %s.", e.text)
            return f, {}
        }
        n, ok := parse_integer_literal(e.text)
        if !ok do return ct_fail(id, "Integer %s is too large or not valid.", e.text)
        return n, {}
    case String:           return e.s, {}
    case BoolLitTrue:      return true, {}
    case BoolLitFalse:     return false, {}
    case ImplicitSelector: return CtSelector{e.field}, {}
    case Symbol:           return ct_symbol(env, id, e.name)
    case Binop:            return ct_binop(env, id, e)
    case FieldAccess:      return ct_field(env, id, e)
    case Cast:             return ct_cast(env, id, e)

    case UnNegative:
        v, err := ct_eval(env, e.expr)
        if err.msg != "" do return nil, err
        #partial switch x in v {
        case i64:
            if x == min(i64) do return ct_fail(id, "Integer overflow.")
            return -x, {}
        case f64:
            return -x, {}
        }
        return ct_fail(id, "Can't negate %s.", ct_kind_name(v))

    case UnNot:
        b, err := ct_eval_bool(env, e.expr)
        if err.msg != "" do return nil, err
        return !b, {}

    case Ternary: // OPUS-5.5: only the chosen branch is evaluated
        c, err := ct_eval_bool(env, e.cond)
        if err.msg != "" do return nil, err
        return ct_eval(env, e.then_expr if c else e.else_expr)

    case Len:
        v, err := ct_eval(env, e.target)
        if err.msg != "" do return nil, err
        if s, ok := v.(string); ok do return i64(len(s)), {}
        return ct_fail(id, "len() at compile time needs a string, got %s.", ct_kind_name(v))

    case SizeOf:
        t, err := ct_query_type(env, id, e.t, e.expr, "@size_of")
        if err.msg != "" do return nil, err
        return i64(type_size(t)), {}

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
    b, ok := v.(bool)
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
            return ct_eval(env, clone_expr(ctx, value))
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
            return ct_eval(CtEnv{scope = const_decl_scope(oid)}, clone_expr(ctx, ctx.const_values[oid]))
        }
    }
    // target names, unless the program declares its own
    switch name {
    case "WINDOWS": return compilation_target_os == .Windows, {}
    case "LINUX":   return compilation_target_os == .Linux, {}
    case "POSIX":   return compilation_target_os != .Windows, {}
    }
    if env.parse_time do return ct_fail(id, "\"%s\" isn't known here. %s", name, PARSE_TIME_HINT)
    return ct_fail(id, "\"%s\" isn't a compile-time constant.", name)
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
    case "name":  return tts(t), {}
    case "kind":  return CtEnum{ty_from_name("TypeKind"), i64(info_kind(t))}, {} // OPUS-5.5: TypeKind member; info_kind so tagged unions say TaggedUnion
    case "size":  return i64(ct_info_size(t)), {}
    case "count":
        if ty.kind == .FixedSizeArray do return i64(ty.fixed_size_array.size), {}
        return i64(0), {}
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

// Wraps an integer into the range of an integer type, the same way the
// generated C does at run time.
ct_wrap_int :: proc(x: i64, to: TypeId) -> i64 {
    bits := uint(type_size(to) * 8)
    if bits >= 64 do return x
    mask := (u64(1) << bits) - 1
    u := u64(x) & mask
    if is_integer_signed(to) && (u >> (bits - 1)) & 1 == 1 {
        return i64(u | ~mask) // sign-extend
    }
    return i64(u)
}

ct_cast :: proc(env: CtEnv, id: ExprId, e: Cast) -> (CtValue, CtError) {
    v, err := ct_eval(env, e.target)
    if err.msg != "" do return nil, err
    to, terr := ct_resolve_spec(env, id, e.to)
    if terr.msg != "" do return nil, terr
    #partial switch x in v {
    case i64:
        if is_float(to) do return f64(x), {}
        if is_integer(to) || is_byte_like(to) do return ct_wrap_int(x, to), {}
    case f64:
        if is_float(to) do return x, {}
        if is_integer(to) || is_byte_like(to) do return ct_wrap_int(i64(x), to), {}
    }
    return ct_fail(id, "cast at compile time only converts between numbers (got %s to %s).", ct_kind_name(v), tts(to))
}

ct_binop :: proc(env: CtEnv, id: ExprId, e: Binop) -> (CtValue, CtError) {
    if e.kind == .LogicalAnd || e.kind == .LogicalOr {
        l, lerr := ct_eval_bool(env, e.left)
        if lerr.msg != "" do return nil, lerr
        // the right side is never evaluated when the left decides
        if (e.kind == .LogicalAnd && !l) || (e.kind == .LogicalOr && l) do return l, {}
        r, rerr := ct_eval_bool(env, e.right)
        if rerr.msg != "" do return nil, rerr
        return r, {}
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
        if res, is_cmp := ct_compare(op, a.value, b.value); is_cmp do return res, {}
        return ct_fail(at, "Only comparisons work on enum members, not %s.", ct_op_text(op))
    }

    // an integer next to a float: work in floats
    if a, ok := l.(i64); ok {
        if _, rf := r.(f64); rf do l = f64(a)
    }
    if b, ok := r.(i64); ok {
        if _, lf := l.(f64); lf do r = f64(b)
    }

    #partial switch a in l {
    case i64:
        if b, ok := r.(i64); ok do return ct_int_op(at, op, a, b)
    case f64:
        if b, ok := r.(f64); ok do return ct_float_op(at, op, a, b)
    case string:
        if b, ok := r.(string); ok {
            if res, is_cmp := ct_compare(op, a, b); is_cmp do return res, {}
        }
    case bool:
        if b, ok := r.(bool); ok {
            if op == .Equal do return a == b, {}
            if op == .NotEqual do return a != b, {}
        }
    case CtType:
        if b, ok := r.(CtType); ok {
            if op == .Equal do return a == b, {}
            if op == .NotEqual do return a != b, {}
        }
    }
    return ct_fail(at, "Can't use %s on %s and %s at compile time.", ct_op_text(op), ct_kind_name(l), ct_kind_name(r))
}

ct_int_op :: proc(at: ExprId, op: BinopKind, l, r: i64) -> (CtValue, CtError) {
    if res, is_cmp := ct_compare(op, l, r); is_cmp do return res, {}
    #partial switch op {
    case .Addition:
        if (r > 0 && l > max(i64) - r) || (r < 0 && l < min(i64) - r) do return ct_fail(at, "Integer overflow.")
        return l + r, {}
    case .Subtraction:
        if (r < 0 && l > max(i64) + r) || (r > 0 && l < min(i64) + r) do return ct_fail(at, "Integer overflow.")
        return l - r, {}
    case .Multiply:
        if (l == -1 && r == min(i64)) || (r == -1 && l == min(i64)) do return ct_fail(at, "Integer overflow.")
        p := l * r
        if l != 0 && p / l != r do return ct_fail(at, "Integer overflow.")
        return p, {}
    case .Divide, .Modulo:
        if r == 0 do return ct_fail(at, "Division by zero.")
        if l == min(i64) && r == -1 do return ct_fail(at, "Integer overflow.")
        return (l / r if op == .Divide else l % r), {}
    case .BitAnd: return l & r, {}
    case .BitOr:  return l | r, {}
    case .BitXor: return l ~ r, {}
    case .ShiftLeft, .ShiftRight:
        if r < 0 || r >= 64 do return ct_fail(at, "Shift count %d is out of range (0 to 63).", r)
        return (l << u64(r) if op == .ShiftLeft else l >> u64(r)), {}
    }
    return ct_fail(at, "Can't use %s on integers at compile time.", ct_op_text(op))
}

ct_float_op :: proc(at: ExprId, op: BinopKind, l, r: f64) -> (CtValue, CtError) {
    if res, is_cmp := ct_compare(op, l, r); is_cmp do return res, {}
    #partial switch op {
    case .Addition:    return l + r, {}
    case .Subtraction: return l - r, {}
    case .Multiply:    return l * r, {}
    case .Divide:
        if r == 0 do return ct_fail(at, "Division by zero.")
        return l / r, {}
    }
    return ct_fail(at, "Can't use %s on floats.", ct_op_text(op))
}

// Does `subject` equal any of a @switch case's values?
ct_case_matches :: proc(env: CtEnv, subject: CtValue, values: []ExprId) -> (bool, CtError) {
    for v in values {
        cv, err := ct_eval(env, v)
        if err.msg != "" do return false, err
        eq, eerr := ct_apply(v, .Equal, subject, cv)
        if eerr.msg != "" do return false, eerr
        if eq.(bool) do return true, {}
    }
    return false, {}
}

// Which branch of a statement-level @if / @switch is taken; -1 for none.
ct_choose :: proc(env: CtEnv, node: ComptimeIf) -> (int, CtError) {
    if subject, is_switch := node.subject.?; is_switch {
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
