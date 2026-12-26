package main

import "core:slice"
// Check pointer slice construction with a u64 count and contextually type len().
import "core:strconv"
import "core:fmt"
import "core:reflect"
import "core:strings" // check_exports
// try global context
TcContext :: struct {
    in_function: bool,
    fn_ret_ty: Maybe(TypeId),
    // The innermost target may be a named conditional or a loop.
    in_target: Maybe(StmtId),
}
tctx := TcContext{}

// why `.name` doesn't fit `to`, for error messages
selector_mismatch :: proc(to, selector: TypeId) -> string {
    name := get_type(selector).name
    if !is_enum(to) do return fmt.aprintf("Can't use \".{}\" as {}: it's not an enum.", name, tts(to))
    return fmt.aprintf("Enum {} has no variant \"{}\".", tts(to), name)
}

can_coerce_to :: proc(to, target: TypeId) -> bool {
    src := get_type(target)
    dst := get_type(to)

    #partial switch src.kind {
    case .UntypedInteger:
        // value range is a separate check on the literal itself
        return is_integer(to) || is_float(to) || is_byte_like(to) || is_pointer(to)

    case .UntypedFloat:
        return is_float(to)

    case .UntypedStruct:
        if is_generic(to) do return false
        // `{1, 2, 3}` for an array or a slice
        if elem, holds, is_list := list_target(dst); is_list {
            return untyped_list_mismatch(elem, holds, src) == ""
        }
        return untyped_struct_fits(dst, src)
    case .UntypedSelector:
        if dst.kind != .Enum do return false
        _, found := enum_variant_value(to, src.name)
        return found
    }

    // an element or field of type `any` takes any value, as in `[]any{1, "a"}`
    if dst.kind == .Any && src.kind != .Any {
        _, ok, _ := assignable(to, target)
        return ok
    }

    // already typed, so it's just identity
    return types_equal(to, target)
}

// an array or slice type that `{a, b, c}` can fill, from context:
// `x: [3]i64 = {1, 2, 3}`, `data: []f64 = {1.2, 3.4}`, arguments, results and
// elements of other literals. Same rules as `[3]i64{..}` and `[]f64{..}`:
// elements left out of an array are zero. holds is -1 for a slice.
list_target :: proc(t: ^Type) -> (elem: TypeId, holds: int, ok: bool) {
    #partial switch t.kind {
    case .FixedSizeArray: return t.fixed_size_array.type, t.fixed_size_array.size, true
    case .Slice:          return t.slice.type, -1, true
    }
    return 0, 0, false
}

// Why the literal doesn't fit, or "" when it does.
untyped_list_mismatch :: proc(elem: TypeId, holds: int, lit: ^Type) -> string {
    given := lit.structure.fields
    if len(given) > 0 && given[0].name != "" do return "Array elements don't have names."
    if holds >= 0 && len(given) > holds do return fmt.aprintf("Too many elements: the array holds %d, got %d.", holds, len(given))
    for g, i in given {
        if _, ok, msg := assignable(elem, g.type); !ok do return fmt.aprintf("Element %d: %s", i, msg)
    }
    return ""
}

// does the `{...}` literal (src) fit the struct/union type dst?
// like typed literals: every member must be given
untyped_struct_fits :: proc(dst, src: ^Type) -> bool {
    given := src.structure.fields
    positional := len(given) > 0 && given[0].name == ""

    #partial switch dst.kind {
    case .Struct:
        if is_tagged_union(dst) {
            return untyped_struct_fits(get_type(dst.structure.fields[1].type), src)
        }
        want := dst.structure.fields
        if len(given) != len(want) do return false
        if positional {
            for g, i in given {
                if !can_coerce_to(want[i].type, g.type) do return false
            }
            return true
        }
        for g in given {
            idx, found := find_field(want, g.name)
            if !found || !can_coerce_to(want[idx].type, g.type) do return false
        }
        return true

    case .Union:
        // exactly one named member
        if positional || len(given) != 1 do return false
        idx, found := find_field(dst.union_fields, given[0].name)
        return found && can_coerce_to(dst.union_fields[idx].type, given[0].type)
    }
    return false
}
// fucking mess of a function
assignable :: proc(to, target: TypeId, loc:=#caller_location) -> (TypeId, bool, string) {
    if is_untyped(to) {
        gala_panicf("assignable \"to\" can't be untyped, but is. ({})\n\tcalled here: {}", tts(to), loc)
    }
    if get(to).kind == .Any {
        t, ok, msg := get_assignable_default_type(target)
        if ok {
            if !is_concrete_type(t) {
                return 0, false, fmt.aprintf("rhs doesn't have a concrete/is generic type ({}).", tts(t))
            }
        }
        return t, ok, msg
    }
    if types_equal(to, target) {
        if !is_concrete_type(target) {
            return 0, false, fmt.aprintf("rhs doesn't have a concrete/is generic type ({}).", tts(target))
        }
        return to, true, "ok1"
    }
    if is_untyped(target) {
        if can_coerce_to(to, target) {
            if !is_concrete_type(to) { // would be propagated to target. assert it's a concrete type
                return 0, false, fmt.aprintf("rhs doesn't have a concrete/is generic type ({}).", tts(target))
            }
            return to, true, "ok2"
        } else if elem, holds, is_list := list_target(get_type(to)); is_list && get_type(target).kind == .UntypedStruct && !is_generic(to) {
            return 0, false, untyped_list_mismatch(elem, holds, get_type(target))
        } else if get_type(target).kind == .UntypedSelector {
            return 0, false, selector_mismatch(to, target) // `.zz` for an enum without zz (said "Can't coerce type zz to E")
        } else do return 0, false, fmt.aprintf("Can't use {} as {}.", tts(target), tts(to))
    }
    return 0, false, fmt.aprintf("Types {} and {} don't match.", tts(target), tts(to))
}

// one fresh type per `{...}` literal. named fields keep their name,
// positional ones get "" (the resolver already rejects mixing the two)
untyped_aggregate_type :: proc(lit: AggregateLit) -> TypeId {
    fields := make([dynamic]Field)
    for n, f in lit.fields {
        append(&fields, Field{n, expr_ty(f.expr)})
    }
    for e in lit.positional {
        append(&fields, Field{"", expr_ty(e.expr)})
    }
    t := Type{kind = .UntypedStruct, name = "untyped struct"}
    t.structure.fields = fields[:]
    append(&get_ctx().types, t)
    return TypeId(len(get_ctx().types) - 1)
}

propagate_aggregate :: proc(lit: AggregateLit, t: TypeId) {
    ty := get_type(t)
    #partial switch ty.kind {
    case .Struct:
        if is_tagged_union(ty) {
            propagate_aggregate(lit, ty.structure.fields[1].type)
            return
        }
        fields := ty.structure.fields
        for n, f in lit.fields {
            idx, _ := find_field(fields, n)
            coerce_lit_value(f.expr, fields[idx].type)
        }
        for e, i in lit.positional {
            coerce_lit_value(e.expr, fields[i].type)
        }
    case .Union:
        for n, f in lit.fields {
            idx, _ := find_field(ty.union_fields, n)
            coerce_lit_value(f.expr, ty.union_fields[idx].type)
        }
    case .FixedSizeArray, .Slice:
        elem, _, _ := list_target(ty)
        for e in lit.positional do coerce_lit_value(e.expr, elem)
    case: panic("propagate_aggregate: not a struct, union, array or slice")
    }
}

// already typechecked value, just settle its final type
coerce_lit_value :: proc(e: ExprId, want: TypeId) {
    r, ok, msg := assignable(want, expr_ty(e))
    if !ok do gala_panicf("compiler bug: literal value no longer fits: {}", msg)
    propagate_type(r, e)
}
// integer literals no longer overflow silently.
//
// An untyped integer expression (`300`, `-128`, `1 << 40`, `MAX - 1`) is
// worked out exactly once it gets its final type, and must fit that type:
// `x: i8 = 300` and `x := 18446744073709551616` are errors, `x: i8 = -128`
// and `y: u64 = 18446744073709551615` are fine. Like Odin and Go, the whole
// constant expression is checked, not each literal in it, so `-128` passes
// for i8 although `128` alone wouldn't. Intermediate values use i128, which
// holds every i64 and u64 value with room to spare.
//
// Expressions that aren't known while compiling (`len(s) + 1`) aren't
// checked; their arithmetic happens at run time in the chosen type.

// What an untyped integer expression adds up to.
@(private="file")
UntypedIntValue :: struct {
    value:    i128,
    known:    bool,   // false: not a compile-time value, nothing to check
    err:      string, // set: the expression itself is invalid (overflow, / 0)
    err_at:   ExprId,
}

// Exact value of an integer literal. Hex and binary literals are read as
// unsigned numbers, so 0xFFFFFFFFFFFFFFFF is 18446744073709551615 and only
// fits u64 (it used to wrap to -1).
parse_integer_literal_exact :: proc(text: string) -> (v: i128, ok: bool) {
    base: i128 = 10
    digits := text
    if len(text) > 2 && text[0] == '0' {
        switch text[1] {
        case 'x', 'X': base = 16; digits = text[2:]
        case 'b', 'B': base = 2;  digits = text[2:]
        }
    }
    if len(digits) == 0 do return 0, false
    for ch in digits {
        d := i128(hex_digit_val(byte(ch)))
        if d < 0 || d >= base do return 0, false
        v = v * base + d
        if v > i128(max(u64)) do return 0, false // larger than any integer type
    }
    return v, true
}

@(private="file")
untyped_int_value :: proc(id: ExprId) -> UntypedIntValue {
    fail :: proc(at: ExprId, msg: string) -> UntypedIntValue {
        return {err = msg, err_at = at}
    }
    // everything stays well inside i128; this only trips on absurd chains
    LIMIT :: i128(1) << 100

    #partial switch e in get_expr(id) {
    case Number:
        if is_float_literal(e.text) do return {}
        v, ok := parse_integer_literal_exact(e.text)
        if !ok do return fail(id, fmt.tprintf("Integer literal %s is too large for any integer type (the largest is u64).", e.text))
        return {value = v, known = true}

    case UnNegative:
        r := untyped_int_value(e.expr)
        if r.err != "" || !r.known do return r
        return {value = -r.value, known = true}

    case Len: // known for a fixed array and a string literal
        if n, known := constant_len(id); known do return {value = n, known = true}
        return {}

    case SizeOf:
        if t, has := get_ctx().expr_types[id]; has && !is_generic(t) {
            return {value = i128(type_size(t)), known = true}
        }
        return {}

    case Binop:
        l := untyped_int_value(e.left)
        if l.err != "" do return l
        r := untyped_int_value(e.right)
        if r.err != "" do return r
        if !l.known || !r.known do return {}
        a, b := l.value, r.value
        res: i128
        #partial switch e.kind {
        case .Addition:    res = a + b
        case .Subtraction: res = a - b
        case .Multiply:
            if a != 0 && (abs(a) > LIMIT / max(abs(b), 1)) do return fail(id, "Integer constant is too large.")
            res = a * b
        case .Divide, .Modulo:
            if b == 0 do return fail(id, "Division by zero.")
            res = a / b if e.kind == .Divide else a % b
        case .BitAnd: res = a & b
        case .BitOr:  res = a | b
        case .BitXor: res = a ~ b
        case .ShiftLeft, .ShiftRight:
            if b < 0 || b >= 64 do return fail(id, fmt.tprintf("Shift count %v is out of range (0 to 63).", b))
            res = a << u64(b) if e.kind == .ShiftLeft else a >> u64(b)
        case: return {} // comparisons and && || give a bool, not an integer
        }
        if abs(res) > LIMIT do return fail(id, "Integer constant is too large.")
        return {value = res, known = true}
    }
    return {} // Ternary (each branch is checked on its own), ...
}

// a length that is known while compiling
constant_len :: proc(id: ExprId) -> (n: i128, known: bool) {
    t := get_type(expr_ty(get_expr(id).(Len).target))
    if t.kind == .FixedSizeArray do return i128(t.fixed_size_array.size), true
    return const_int(id)
}

// does this untyped integer include a length only known at run time?
has_runtime_len :: proc(id: ExprId) -> bool {
    #partial switch e in get_expr(id) {
    case Len:
        _, known := constant_len(id)
        return !known
    case UnNegative: return has_runtime_len(e.expr)
    case Binop:      return has_runtime_len(e.left) || has_runtime_len(e.right)
    case Ternary:    return has_runtime_len(e.then_expr) || has_runtime_len(e.else_expr)
    }
    return false
}

// i64 and u64 hold every length, smaller integers don't.
holds_any_len :: proc(t: TypeId) -> bool {
    _, hi, is_int := integer_type_range(t)
    return !is_int || hi >= i128(max(i64))
}

// The values an integer type can hold. ok is false for non-integer types.
integer_type_range :: proc(t: TypeId) -> (lo, hi: i128, ok: bool) {
    #partial switch get_type(t).kind {
    case .Int_8:  return i128(min(i8)),  i128(max(i8)),  true
    case .Int16:  return i128(min(i16)), i128(max(i16)), true
    case .Int32:  return i128(min(i32)), i128(max(i32)), true
    case .Int64:  return i128(min(i64)), i128(max(i64)), true
    case .UInt_8, .Byte: return 0, i128(max(u8)),  true
    case .UInt16: return 0, i128(max(u16)), true
    case .UInt32: return 0, i128(max(u32)), true
    case .UInt64: return 0, i128(max(u64)), true
    }
    return 0, 0, false
}

// Called where an untyped integer expression gets its final type `t`.
check_untyped_int_fits :: proc(t: TypeId, id: ExprId) {
    own, has := try_expr_ty(id)
    if !has || get_type(own).kind != .UntypedInteger do return
    lo, hi, is_int := integer_type_range(t)
    // `p == 0` is fine, `p == len(s) + 1` was arithmetic on pointers
    if is_pointer(t) {
        if _, known := const_int(id); !known {
            compile_error(get_span(id), "Only a constant can be used as %s here. Use cast(%s) for an address worked out at run time.", tts(t), tts(t))
        }
    }
    if !is_int do return // pointers (`p != 0`), floats, `any`: not a range question
    r := untyped_int_value(id)
    if r.err != "" do compile_error(get_span(r.err_at), r.err)
    if !r.known do return
    if r.value < lo || r.value > hi {
        compile_error(get_span(id), "%v doesn't fit in %s (%v to %v).", r.value, tts(t), lo, hi)
    }
}

// `a := u.name` on a tagged union is fully lowered (tag check plus a
// runtime panic on the wrong variant), but rejected for now: with this false,
// the type checker reports such a read. Set it to true to allow them.
// (Moved here from lower.odin, so every language rule is checked before lowering.)
ALLOW_UNCHECKED_VARIANT_READS :: false

// Keep constructed slices concrete and let len() and size_of() adopt the expected type.
// the entry point checks that an untyped integer fits `t`
// (check_untyped_int_fits), then settles the types. The parts of one
// expression (Binop, UnNegative) are settled with settle_type, so the range
// check sees the whole expression once.
propagate_type :: proc(t: TypeId, id: ExprId) {
    check_untyped_int_fits(t, id) // range check before settling
    settle_type(t, id)
}

@(private="file")
settle_type :: proc(t: TypeId, id: ExprId) {
    #partial switch i in get_expr(id) {
    case UnNot, BoolLitFalse, BoolLitTrue, String, Reference, Deref, TakeSlice, SliceFrom,
         Index, FixedSizeArray, SliceLit, Cast, Transmute, // + SliceLit
         Symbol, FnCall, FnLit, FieldAccess, TypeInfoOf, TypeIdOf,
         GenericInst: // "type_id" returns i64 or "int_type"; GenericInst is always concrete
        return
    case AggregateLit: {
        if is_untyped(t) {
            panic(fmt.aprintf("Can't propagate type {} to untyped aggregate lit.", tts(t)))
        }
        if is_untyped(expr_ty(id)) {
            // assignable() already said it fits, now the values need their types
            propagate_aggregate(i, t)
        }
    }
    case UnNegative: {
        settle_type(t, i.expr) // part of the same constant
    }
    case Ternary: { // an untyped `c ? 1 : 2` hands its final type to both branches
        if !is_untyped(expr_ty(id)) do return
        for side in ([2]ExprId{i.then_expr, i.else_expr}) {
            st := expr_ty(side)
            if get_type(st).kind == .UntypedSelector && !can_coerce_to(t, st) {
                compile_error(get_span(side), "%s", selector_mismatch(t, st))
            }
            propagate_type(t, side)
        }
    }
    case Binop: {
        own := expr_ty(id)
        if is_bool(own) do return
            if !is_untyped(own) do return // skip if it's been assigned a type
        settle_type(t, i.left)  // part of the same constant
        settle_type(t, i.right)
    }
    // `n: u8 = len(s)` and `small == len(s)` dropped the top bits
    case Len:
        if !holds_any_len(t) && has_runtime_len(id) {
            compile_error(get_span(id), "This length is only known at run time and may not fit in %s. Cast the other side to i64, or write cast(%s)len(..) to cut it to size.", tts(t), tts(t))
        }
        get_ctx().tc_types[id] = t
    case SizeOf, Number: // Len moved out, see above
        get_ctx().tc_types[id] = t
   case ImplicitSelector:
        if !is_enum(t) do panic("propagate_type: selector settled on a non-enum")
    case: debugln(i); panic("impl")
    }
    get_ctx().tc_types[id] = t
}

bool_ty :: proc() -> TypeId { return ty_from_name("bool") }
// return ty and conversion ty
binop_res_ty :: proc(kind: BinopKind, r: TypeId) -> (TypeId, TypeId, bool, string) {
    switch kind {
    case .Addition, .Subtraction, .Multiply, .Divide,
         .Modulo, .BitAnd, .BitOr, .BitXor, .ShiftLeft, .ShiftRight:
        return r, r, true, ""
    case .Equal, .NotEqual, .Less, .LessEqual, .Greater, .GreaterEqual:
        if is_numeric_untyped(r) {
            v, ok , msg := get_assignable_default_type(r)
            assert(ok)
            return bool_ty(), v, true, ""
        }
        return bool_ty(), r, true, ""
    case .LogicalAnd, .LogicalOr:
        return bool_ty(), r, true, ""
    }
    panic("what")
}

binop :: proc(kind: BinopKind, e1, e2: ExprId, loc:=#caller_location) -> (TypeId, bool, string) {
    t1 := expr_ty(e1)
    t2 := expr_ty(e2)
    if types_equal(t1, t2) {
        if can_binop(t1, kind) {
            t, to, ok, msg := binop_res_ty(kind, t1)
            propagate_type(to, e1)
            propagate_type(to, e2)
            return t, ok, msg

        }
        else do return 0, false, fmt.aprintf("Can't use `%s` on %s.", ct_op_text(kind), tts(t1)) // operator symbol, not its enum name
    }
        // pointer vs untyped integer (`p != 0`, `0 == p`): comparisons only.
    // can_binop already rejects arithmetic on pointers (is_numeric is false for them)
    t1_ptr_t2_int := is_pointer(t1) && get_type(t2).kind == .UntypedInteger
    t1_int_t2_ptr := get_type(t1).kind == .UntypedInteger && is_pointer(t2)
    if t1_ptr_t2_int || t1_int_t2_ptr {
        ptr := t1 if t1_ptr_t2_int else t2
        if !can_binop(ptr, kind) {
            return 0, false, fmt.aprintf("Can't use `%s` on %s.", ct_op_text(kind), tts(ptr)) // operator symbol, not its enum name
        }
        t, to, ok, msg := binop_res_ty(kind, ptr)
        // `to` is the pointer type, so the literal becomes a pointer-typed constant
        propagate_type(to, e1)
        propagate_type(to, e2)
        return t, ok, msg
    }

    // enum vs `.VARIANT` (`c == .RED`): the selector takes the enum's type
    if (is_enum(t1) && get_type(t2).kind == .UntypedSelector) ||
       (get_type(t1).kind == .UntypedSelector && is_enum(t2)) {
        en    := t1 if is_enum(t1) else t2
        other := t2 if is_enum(t1) else t1
        if !can_binop(en, kind) {
            return 0, false, fmt.aprintf("Can't use `%s` on %s.", ct_op_text(kind), tts(en)) // operator symbol, not its enum name
        }
        if !can_coerce_to(en, other) do return 0, false, selector_mismatch(en, other)
        t, to, ok, msg := binop_res_ty(kind, en)
        propagate_type(to, e1)
        propagate_type(to, e2)
        return t, ok, msg
    }

    // two typed operands of different types where at least one isn't
    // a number (structs, pointers, functions, ...): say that, rather than
    // "not numeric", which was misleading for e.g. two different function types.
    if !is_untyped(t1) && !is_untyped(t2) && !(is_numeric(t1) && is_numeric(t2)) {
        return 0, false, fmt.aprintf("{} and {} are different types.", tts(t1), tts(t2))
    }
    if !is_numeric(t1) {
        compile_error(get_span(e1), "Expression is not numeric (got {})", tts(t1));
    }
    if !is_numeric(t2) {
        compile_error(get_span(e2), "Expression is not numeric (got {})", tts(t2));
    }

    r: TypeId = 0
    if is_untyped(t1) && !is_untyped(t2) {
        if is_integer(t2) && get_type(t1).kind == .UntypedFloat {
            return 0, false, fmt.aprintf("Can't use `%s` on a float literal and %s.", ct_op_text(kind), tts(t2))
        }
        r = t2
    } else if is_untyped(t2) && !is_untyped(t1) {
        if is_integer(t1) && get_type(t2).kind == .UntypedFloat {
            return 0, false, fmt.aprintf("Can't use `%s` on %s and a float literal.", ct_op_text(kind), tts(t1))
        }
        r = t1
    } else if is_untyped(t1) && is_untyped(t2) {
        if get_type(t1).kind == .UntypedFloat || get_type(t2).kind == .UntypedFloat {
            r = intern_type({kind=.UntypedFloat})
        } else {
            r = intern_type({kind=.UntypedInteger})
        }
    } else {
        return 0, false, fmt.aprintf("Can't use `%s` on %s and %s; convert one with cast.", ct_op_text(kind), tts(t1), tts(t2)) // said "compare" for every operator
    }
    if !can_binop(r, kind) {
        return 0, false, fmt.aprintf("Can't use `%s` on %s.", ct_op_text(kind), tts(r)) // operator symbol, not its enum name
    }
    // t, to, ok, msg := binop_res_ty(kind, t1)
    t, to, ok, msg := binop_res_ty(kind, r)
    if !ok do return 0, false, msg
    propagate_type(to, e1)
    propagate_type(to, e2)
    return t, ok, msg
    // panic("impl")
}

// ---------------------------------------------------------------------------
// Generic function instantiation
// ---------------------------------------------------------------------------
//
// Both `f::<A, B>(x)` (FnCall whose target is a GenericInst) and a bare
// `f(x)` on a generic fn go through instantiate_generic_fn. A standalone
// `f::<A, B>` (no call) uses it with explicit_only = true.
//
// Instances are deduplicated by their FINAL bindings, not by the caller's
// argument types, so `f::<i64>(x)`, `f(1)` and `f::<i64>` share one instance.
// FnInstance.ty_args / .args are only kept for debugging.

bindings_equal :: proc(a, b: map[TypeId]TypeId) -> bool {
    if len(a) != len(b) do return false
    for k, v in a {
        // types_equal, not `!=`: equal function types have different ids
        if bv, ok := b[k]; !ok || !types_equal(bv, v) do return false
    }
    return true
}

// Returns the instance key into fn_templates[template].instances.
// explicit_only: no value args exist, so every type param has to come from ty_args.
instantiate_generic_fn :: proc(template: TypeId, ty_args, args: []TypeId, explicit_only: bool, span: Span) -> int {
    c := get_ctx()
    if _, ok := c.fn_templates[template]; !ok {
        debugln("template doesn't exist.", template)
        panic("template doesn't exist")
    }

    bindings: map[TypeId]TypeId
    ok, msg := solve_generic_bindings(template, ty_args, args, explicit_only, &bindings)
    if !ok {
        compile_error(span, "Generic bindings error: {}.", msg)
    }

    // A call in an earlier default can reach a later signature before tc_items.
    tc_defaults(template, .Named, inferred_only=true)
    // reuse an instance with identical bindings
    {
        temp := &c.fn_templates[template]
        for ins, key in temp.instances {
            if bindings_equal(ins.bindings, bindings) {
                delete(bindings)
                return key
            }
        }
    }

    inst_ty := build_generic_instance_type(template, bindings)

    // pass in bindings for sub functions to use, so:
    /* fn t::<T>(s: string) {
            test_any::<T>(cast(T)1, s)
        } */
    // can know what "T" is
    temp := &c.fn_templates[template] // after the build: it may have appended to ctx tables
    append(&temp.instances, FnInstance{ty_args, args, inst_ty, bindings, 0, false})
    // Queue each new instance once and diagnose unbounded specialization,
    key := len(temp.instances) - 1
    if c.generic_depth >= 128 {
        compile_error(span, "Generic function instantiation depth exceeds 128.")
    }
    append(&c.pending_functions, {template, key, c.generic_depth + 1})
    return key
}

// copies type, but with new "n" type instead of generic type
ty_fill_from_generics :: proc(g: TypeId, bindings: map[TypeId]TypeId) -> TypeId {
    t := get_type(g)
    switch t.kind {
    case .Enum: return g
    case .Generic: // meat and sauce of the thing
        nt, ok := bindings[g]
        assert(ok)
        return nt
    // pointer to new type
    case .Pointer:
        t := get_type(g)^ // clone
        if is_generic(t.ptr) {
            nt := ty_fill_from_generics(t.ptr, bindings)
            t.ptr= nt
            return intern_type(t)
        } else {
            return g
        }
    case .Function:
        return build_generic_instance_type(g, bindings)
    case .UInt64, .UInt32, .UInt16, .UInt_8,
         .Int64,.Int32,.Int16,.Int_8,
         .Flt64,.Flt32, // f16 / f8 removed
         .Rune,.Byte,.Bool, .Any, .Void:
        return g
    case .Slice:
        t := get_type(g)^ // clone
        if is_generic(t.slice.type) {
            nt := ty_fill_from_generics(t.slice.type, bindings)
            t.slice.type= nt
            return intern_type(t)
        } else {
            return g
        }
    case .FixedSizeArray:
        t := get_type(g)^ // clone
        if is_generic(t.fixed_size_array.type) {
            nt := ty_fill_from_generics(t.fixed_size_array.type, bindings)
            t.fixed_size_array.type= nt
            return intern_type(t)
        } else {
            return g
        }
    case .String: return g
    case .Results:
        old := t.results
        parts := make([]TypeId, len(old))
        for part, i in old {
            parts[i] = part
            if is_generic(part) do parts[i] = ty_fill_from_generics(part, bindings)
        }
        return intern_type({kind=.Results, results=parts})
    case .Struct, .Union:
        if !is_generic(g) do return g
        // Named types specialize by declaration and arguments. Intern only
        // anonymous shapes, including the storage union of a tagged union.
        if t.name == "" {
            copy_ty := t^
            fields := substitute_fields(aggregate_fields(&copy_ty), bindings)
            set_aggregate_fields(&copy_ty, fields)
            return intern_type(copy_ty)
        }
        tmpl, targs, ok := aggregate_origin(g)
        if !ok do return g
        new_args := make([]TypeId, len(targs))
        for a, i in targs {
            new_args[i] = ty_fill_from_generics(a, bindings)
        }
        return instantiate_aggregate(tmpl, new_args, get_ctx().spans.ty_decs[tmpl])
    case .Invalid, .UntypedInteger, .UntypedFloat, .UntypedStruct, .UntypedSelector: panic("what")
    }
    panic("impl")
}

substitute_fields :: proc(fields: []Field, bindings: map[TypeId]TypeId) -> []Field {
    out := slice.clone(fields)
    for &f in out {
        if is_generic(f.type) do f.type = ty_fill_from_generics(f.type, bindings)
    }
    return out
}

unify_named_aggregate :: proc(template_type_id, arg_type_id: TypeId, bindings: ^map[TypeId]TypeId) -> (TypeId, bool, string) {
    tp, targs, tok := aggregate_origin(template_type_id)
    ap, aargs, aok := aggregate_origin(arg_type_id)

    if !tok || !aok || tp != ap || len(targs) != len(aargs) {
        return 0, false, fmt.aprintf(
            "Aggregate type mismatch: expected {}, got {}",
            tts(template_type_id), tts(arg_type_id),
        )
    }

    for ta, i in targs {
        _, ok, msg := unify(ta, aargs[i], bindings)
        if !ok {
            return 0, false, fmt.aprintf(
                "Aggregate generic argument {} mismatch: expected {}, got {}: {}",
                i, tts(ta), tts(aargs[i]), msg,
            )
        }
    }

    return arg_type_id, true, ""
}

unify :: proc(template_type_id, arg_type_id: TypeId, bindings: ^map[TypeId]TypeId) -> (TypeId, bool, string) {
    // Recursive unification may relocate the type array.
    p := get_type(template_type_id)^
    aty := get_type(arg_type_id)^

    #partial switch p.kind {
    case .Generic: {
        b, has := bindings[template_type_id]
        if !has {
            bindings^[template_type_id] = arg_type_id
            return arg_type_id, true, ""
        } else {
            // If previous binding is untyped and arg isn't, set to arg.
            // Generics bind first typed arg, and then use defaults if it's untyped.
            if is_untyped(b) && !is_untyped(arg_type_id) {
                bindings^[template_type_id] = arg_type_id
            } else if is_untyped(b) && is_untyped(arg_type_id) {
                if get_type(b).kind == .UntypedFloat || get_type(arg_type_id).kind == .UntypedFloat {
                    bindings^[template_type_id] = intern_type({kind=.UntypedFloat})
                }
            } else {
                _, ok, msg := assignable(b, arg_type_id)
                if !ok {
                    return 0, false, fmt.aprintf(
                        "Generic type {} was previously bound to {}, but received {}: {}",
                        tts(template_type_id), tts(b), tts(arg_type_id), msg,
                    )
                }
            }
            return bindings^[template_type_id], true, ""
        }
    }

    // Infer fixed-array elements only when both extents agree,
    case .FixedSizeArray:
        if aty.kind != .FixedSizeArray || p.fixed_size_array.size != aty.fixed_size_array.size {
            return 0, false, "Fixed-array size or kind mismatch"
        }
        _, ok, msg := unify(p.fixed_size_array.type, aty.fixed_size_array.type, bindings)
        return arg_type_id, ok, msg

    case .Slice: {
        if aty.kind != .Slice {
            return 0, false, fmt.aprintf(
                "Types mismatch: expected slice, got {}",
                tts(arg_type_id),
            )
        }
        debugln("unify type slice.")

        if is_generic(p.slice.type) {
            np := p
            ok: bool
            msg: string
            np.slice.type, ok, msg = unify(p.slice.type, aty.slice.type, bindings)
            if !ok {
                return 0, false, fmt.aprintf(
                    "Slice element type mismatch: {} vs {}: {}",
                    tts(p.slice.type), tts(aty.slice.type), msg,
                )
            }
            t := intern_type(np)
            debugln("returning", tts(t))
            return t, true, ""
        }
        debugln("returning", tts(template_type_id), tts(arg_type_id))

        return assignable(template_type_id, arg_type_id)
    }

    case .Pointer: {
        if aty.kind != .Pointer {
            return 0, false, fmt.aprintf(
                "Types mismatch: expected pointer to {}, got {}",
                tts(p.ptr), tts(arg_type_id),
            )
        }

        return unify(p.ptr, aty.ptr, bindings)
    }
    case .Results:
        want, got := p.results, aty.results
        if aty.kind != .Results || len(want) != len(got) {
            return 0, false, "Function result count mismatch"
        }
        for part, i in want {
            _, ok, msg := unify(part, got[i], bindings)
            if !ok do return 0, false, msg
        }
        return arg_type_id, true, ""
    case .Union: {
        if !is_generic(template_type_id) {
            _, ok, msg := assignable(template_type_id, arg_type_id)
            if !ok {
                return 0, false, fmt.aprintf(
                    "Union type mismatch: expected {}, got {}: {}",
                    tts(template_type_id), tts(arg_type_id), msg,
                )
            }
            return template_type_id, true, ""
        }
        if aty.kind != .Union {
            return 0, false, fmt.aprintf(
                "Types mismatch: expected union, got {}", tts(arg_type_id),
            )
        }
        if p.name != "" {
            return unify_named_aggregate(template_type_id, arg_type_id, bindings)
        }
        // copy slice headers: unify/intern_type can append to ctx.types
        pf := p.union_fields
        af := aty.union_fields
        if len(pf) != len(af) {
            return 0, false, fmt.aprintf(
                "Union type mismatch: expected {} fields, got {}", len(pf), len(af),
            )
        }
        for f, i in pf {
            if f.name != af[i].name {
                return 0, false, fmt.aprintf(
                    "Union field {} mismatch: expected \"{}\", got \"{}\"",
                    i, f.name, af[i].name,
                )
            }
            _, ok, msg := unify(f.type, af[i].type, bindings)
            if !ok {
                return 0, false, fmt.aprintf(
                    "Union field \"{}\": {}", f.name, msg,
                )
            }
        }
        return arg_type_id, true, ""
    }

    case .Struct: {
        if !is_generic(template_type_id) {
            _, ok, msg := assignable(template_type_id, arg_type_id)
            if !ok {
                return 0, false, fmt.aprintf(
                    "Struct type mismatch: expected {}, got {}: {}",
                    tts(template_type_id), tts(arg_type_id), msg,
                )
            }
            return template_type_id, true, ""
        }

        // An untyped struct literal `{...}`: infer the generics by unifying each
        // given value's type against the matching template field. Nothing is
        // instantiated here; bind_generics defaults untyped bindings afterwards
        // and ty_fill_from_generics builds the real instance from the final bindings.
        if aty.kind == .UntypedStruct {
            // copy the slice headers now: unify/intern_type can append to ctx.types
            want  := p.structure.fields
            given := aty.structure.fields

            if len(given) != len(want) {
                return 0, false, fmt.aprintf(
                    "Struct literal has {} fields, but {} has {}",
                    len(given), tts(template_type_id), len(want),
                )
            }

            positional := len(given) > 0 && given[0].name == ""
            for g, i in given {
                fi := i
                if !positional {
                    idx, found := find_field(want, g.name)
                    if !found {
                        return 0, false, fmt.aprintf(
                            "Struct {} has no field \"{}\"",
                            tts(template_type_id), g.name,
                        )
                    }
                    fi = idx
                }
                _, ok, msg := unify(want[fi].type, g.type, bindings)
                if !ok {
                    return 0, false, fmt.aprintf(
                        "Struct literal field {} mismatch: expected {}, got {}: {}",
                        i, tts(want[fi].type), tts(g.type), msg,
                    )
                }
            }
            return template_type_id, true, ""
        }

        return unify_named_aggregate(template_type_id, arg_type_id, bindings)
    }

    case .Function: {
        // copy by value: unify/intern_type can append to ctx.types and invalidate p/aty
        pfn := p.fn

        if !is_generic(template_type_id) {
            _, ok, msg := assignable(template_type_id, arg_type_id)
            if !ok {
                return 0, false, fmt.aprintf(
                    "Function type mismatch: expected {}, got {}: {}",
                    tts(template_type_id), tts(arg_type_id), msg,
                )
            }
            return template_type_id, true, ""
        }

        if aty.kind != .Function {
            return 0, false, fmt.aprintf(
                "Types mismatch: expected function, got {}", tts(arg_type_id),
            )
        }
        afn := aty.fn
        if afn.is_generic {
            return 0, false, "Can't pass a generic function as an argument"
        }
        if len(pfn.args) != len(afn.args) {
            return 0, false, fmt.aprintf(
                "Function type mismatch: expected {} params, got {}",
                len(pfn.args), len(afn.args),
            )
        }
        // Include defaulted runtime slots in generic callback matching,
        if len(pfn.default_args) != len(afn.default_args) {
            return 0, false, "Function type mismatch: defaulted parameter count differs"
        }
        for d, i in pfn.default_args {
            _, ok, msg := unify(d.ty, afn.default_args[i].ty, bindings)
            if !ok do return 0, false, msg
        }
        // C varargs and Gala slice packs are distinct callback ABIs,
        if pfn.is_variadic && pfn.is_extern != afn.is_extern {
            return 0, false, "Function type mismatch: variadic calling convention differs"
        }
        if pfn.is_variadic != afn.is_variadic {
            return 0, false, "Function type mismatch: variadic-ness differs"
        }

        for pa, i in pfn.args {
            _, ok, msg := unify(pa.ty, afn.args[i].ty, bindings)
            if !ok {
                return 0, false, fmt.aprintf(
                    "Function param {} mismatch: expected {}, got {}: {}",
                    i, tts(pa.ty), tts(afn.args[i].ty), msg,
                )
            }
        }
        // Infer and validate the variadic element of a callback,
        if pfn.is_variadic {
            _, ok, msg := unify(pfn.variadic_ty, afn.variadic_ty, bindings)
            if !ok do return 0, false, msg
        }
        _, ok, msg := unify(pfn.ret_ty, afn.ret_ty, bindings)
        if !ok {
            return 0, false, fmt.aprintf(
                "Function return type mismatch: expected {}, got {}: {}",
                tts(pfn.ret_ty), tts(afn.ret_ty), msg,
            )
        }
        // the argument is already concrete, so it is the result
        return arg_type_id, true, ""
    }

    case: {
        _, ok, msg := assignable(template_type_id, arg_type_id)
        if !ok {
            return 0, false, fmt.aprintf(
                "Types mismatch: expected {} ({}), got {} ({}): {}",
                tts(template_type_id), p.kind,
                tts(arg_type_id), aty.kind,
                msg,
            )
        }
        return template_type_id, true, ""
    }
    }

    panic("unreachable")
}

// Step 1 of instantiation: work out what every generic param is bound to.
// ty_args are the explicit `::<...>` args: a PREFIX of fn.type_args, the rest
// is inferred from the value args. With explicit_only there are no value args
// to infer from (standalone `f::<A, B>`), so every param must be explicit.
solve_generic_bindings :: proc(template: TypeId, ty_args, args: []TypeId, explicit_only: bool, bindings: ^map[TypeId]TypeId) -> (bool, string) {
    fn := get_type(template).fn;
    // populate with type args first
    for a, i in ty_args {
        bindings[fn.type_args[i].ty] = a;
    }
    if !explicit_only {
        // "unify" all args
        for a, i in fn.args {
            t, ok, msg := unify(a.ty, args[i], bindings)
            if !ok {
                debugln("In normal ass arg")
                return false, fmt.aprintf("{} in arg {}", msg, i)
            }
        }
        if fn.is_variadic {
            // basically, do same as above, but keep "template_type_id" the same (fn.variadic_ty) and change "arg_type_id"
            for a, index in args[len(fn.args):] {
                i := index + len(fn.args)
                t, ok, msg := unify(fn.variadic_ty, a, bindings)
                if !ok {
                    return false, fmt.aprintf("{} in arg {}", msg, i)
                }
            }
        }
    }
    // every declared type parameter must be bound by now
    // Diagnose missing implicit bindings before type substitution,
    for gid in get_ctx().fn_templates[template].all_params {
        if gid not_in bindings^ {
            return false, fmt.aprintf(
                "Can't infer type argument \"{}\"; supply a matching argument or declare it as an explicit type parameter",
                get_type(gid).name)
        }
    }
    // Default any remaining untyped bindings.
    for i, k in bindings {
        t, ok, msg := get_assignable_default_type(k);
        if ! ok { return false, msg }
        bindings[i] = t
    }
    return true, ""
}
// Substitute both generic declarations and nested callback signatures.
// Work on a snapshot because recursive substitution can grow the type table.
build_generic_instance_type :: proc(template: TypeId, bindings: map[TypeId]TypeId) -> TypeId {
    ty := get_type(template)^
    ty.fn.args = slice.clone(ty.fn.args)
    for &arg in ty.fn.args {
        if is_generic(arg.ty) do arg.ty = ty_fill_from_generics(arg.ty, bindings)
    }
    if is_generic(ty.fn.ret_ty) {
        ty.fn.ret_ty = ty_fill_from_generics(ty.fn.ret_ty, bindings)
    }
    if ty.fn.is_variadic {
        if is_generic(ty.fn.variadic_ty) {
            ty.fn.variadic_ty = ty_fill_from_generics(ty.fn.variadic_ty, bindings)
        }
        ty.fn.effective_variadic_ty = slice_from(ty.fn.variadic_ty)
    }
    // Instances have distinct parameter objects.
    ty.fn.default_args = slice.clone(ty.fn.default_args)
    for &d in ty.fn.default_args {
        if default_depends_on_type(d) do d.ty = ty_fill_from_generics(d.ty, bindings)
    }
    ty.fn.is_generic = false
    ty.fn.type_args = nil
    ty.fn.generic = {}
    return new_fn_type(ty)
}

tc_arg_against :: proc(f: FnCall, call_idx: int, want: TypeId) {
    a := f.args[call_idx]
    t, ok, msg := assignable(want, expr_ty(a.expr))
    if !ok {
        compile_error(expr_span(a.expr), "Argument {}: {}", call_idx + 1, msg)
    }
    propagate_type(t, a.expr)
}

// Check supplied expressions in source order before matching their types
// against a concrete signature (possibly obtained by generic inference).
tc_call_inputs :: proc(id: ExprId, f: FnCall, fn: FunctionType) -> CallMatch {
    m := match_call_args(id, f, fn)
    for a in f.args do tc_expr(a.expr)
    return m
}

tc_call_args :: proc(f: FnCall, fn: FunctionType, m: CallMatch) {
    for ci, i in m.fixed {
        tc_arg_against(f, ci, fn.args[i].ty)
    }
    for ci, i in m.defaults {
        if ci == -1 do continue
        tc_arg_against(f, ci, fn.default_args[i].ty)
    }
    for ci in m.variadic {
        tc_arg_against(f, ci, fn.variadic_ty)
    }
}

// Typechecks the head of `f::<A, B>`: the target must be a generic function
// and the explicit type args must fit its declared type params (a prefix is
// fine, the call infers the rest). Returns the template type and explicit args.
tc_generic_inst_head :: proc(id: ExprId) -> (template: TypeId, explicit: []TypeId) {
    gi := get_expr(id).(GenericInst)
    tc_expr(gi.target)
    tt := expr_ty(gi.target)
    tty := get_type(tt)
    if tty.kind != .Function || !tty.fn.is_generic {
        compile_error(get_span(gi.target), "Type arguments can only be given to a generic function (got {}).", tts(tt))
    }
    n := len(tty.fn.type_args)
    if len(gi.type_arg_ids) > n {
        compile_error(get_span(id), "This function takes {} explicit type argument(s), got {}.", n, len(gi.type_arg_ids))
    }
    for a, i in gi.type_arg_ids {
        if !is_concrete_type(a) {
            compile_error(get_span(id), "Type argument {} ({}) must be a concrete type.", i, tts(a))
        }
        if is_untyped(a) || is_void(a) {
            compile_error(get_span(id), "Can't use {} as a type argument.", tts(a))
        }
    }
    return tt, gi.type_arg_ids
}

// `explicit` is empty for a bare `f(x)`, the type args of `f::<..>(x)` otherwise.
tc_generic_fn_call :: proc(id: ExprId, f: FnCall, template_ty: TypeId, explicit: []TypeId) {
    ctx := get_ctx()
    fn := get_type(template_ty).fn
    assert(fn.is_generic)

    m := tc_call_inputs(id, f, fn)

    // solve_generic_bindings wants fixed args then variadic args, and no defaults
    args_ty := make([dynamic]TypeId, 0, len(m.fixed) + len(m.variadic))
    for ci in m.fixed    do append(&args_ty, expr_ty(f.args[ci].expr))
    for ci in m.variadic do append(&args_ty, expr_ty(f.args[ci].expr))

    key := instantiate_generic_fn(template_ty, explicit, args_ty[:], false, get_span(id))
    new_ty := ctx.fn_templates[template_ty].instances[key].ty_id
    inst := struct{ template, instance_ty: TypeId, instance_key: int }{ template_ty, new_ty, key }
    ctx.call_instances[id] = inst

    // `f::<A>` as a call target gets the instance too, so it's usable on its own
    if _, is_inst := get_expr(f.target).(GenericInst); is_inst {
        ctx.call_instances[f.target] = inst
        ctx.tc_types[f.target] = new_ty
    }

    inst_fn := get_type(new_ty).fn
    tc_call_args(f, inst_fn, m)
    ctx.tc_types[id] = inst_fn.ret_ty
}

tc_fn_call :: proc(id: ExprId) {
    f := get(id).(FnCall)

    // `f::<A, B>(x)`: the head is checked by itself, not through tc_expr, since
    // a bare GenericInst has to be fully instantiated and a call target doesn't
    if _, is_inst := get_expr(f.target).(GenericInst); is_inst {
        template_ty, explicit := tc_generic_inst_head(f.target)
        tc_generic_fn_call(id, f, template_ty, explicit)
        return
    }

    tc_expr(f.target)
    tid := expr_ty(f.target)
    if _, has := get_ctx().tc_types[f.target]; !has {
        debugln("callee expr:", get_expr(f.target))
        compile_error(get_span(f.target), "compiler bug: call target was never typechecked (expr {}).", f.target)
    }
    ct := get_type(tid)
    if ct.kind != .Function {
        compile_error(get_span(f.target), "Can't call a value of type {}.", tts(tid))
    }
    fn := ct.fn
    if fn.is_generic {
        // `f(x)` on a generic fn: everything is inferred
        tc_generic_fn_call(id, f, expr_ty(f.target), nil)
        return
    }

    tc_defaults(tid, .Named, inferred_only=true)
    m := tc_call_inputs(id, f, fn)
    tc_call_args(f, fn, m)
    get_ctx().tc_types[id] = fn.ret_ty
}
// any behaves like struct { data: rawptr, type: i64 }.
// Field order matches the IR layout { ptr, i64 }.
any_fields :: proc() -> []Field {
    f := make([]Field, 2)
    f[0] = {"data", ty_from_name("rawptr")}
    f[1] = {"id", ty_from_name("i64")}
    return f
}

// the fields you can access with `.name`, for struct-like types
struct_fields :: proc(gt: TypeId) -> ([]Field, bool) {
    t := get_type(gt)
    #partial switch t.kind {
    case .Struct, .Union: return aggregate_fields(t), true
    case .Any:    return any_fields(), true
    }
    return nil, false
}

find_field :: proc(fields: []Field, name: string) -> (int, bool) {
    for f, i in fields {
        if f.name == name do return i, true
    }
    return 0, false
}

// types one literal value and checks it against what the field wants
tc_lit_value :: proc(e: ExprId, want: TypeId, span: Span, what: string) {
    tc_expr(e)
    t, ok, msg := assignable(want, expr_ty(e))
    if !ok {
        compile_error(span, "{} error: {}.", what, msg)
    }
    propagate_type(t, e)
}

tc_struct_lit :: proc(lit: AggregateLit, t: TypeId, span: Span) {
    fields := get_type(t).structure.fields

    if len(lit.fields) != 0 {
        // named: every name must exist, and (no duplicates, the resolver checks) all must be given
        for n, f in lit.fields {
            idx, found := find_field(fields, n)
            if !found {
                compile_error(f.span, "Struct \"{}\" has no field \"{}\".", tts(t), n)
            }
            tc_lit_value(f.expr, fields[idx].type, f.span, "Struct")
        }
        if len(lit.fields) != len(fields) {
            for sf in fields {
                if sf.name not_in lit.fields {
                    compile_error(span, "Missing field \"{}\" in literal of struct \"{}\".", sf.name, tts(t))
                }
            }
        }
        return
    }

    // positional (also covers `Foo{}`)
    if len(lit.positional) != len(fields) {
        compile_error(span, "Struct \"{}\" has {} fields, got {}.", tts(t), len(fields), len(lit.positional))
    }
    for e, index in lit.positional {
        tc_lit_value(e.expr, fields[index].type, e.span, "Struct")
    }
}

// a union literal sets exactly one field, by name
tc_union_lit :: proc(lit: AggregateLit, t: TypeId, span: Span) {
    fields := get_type(t).union_fields
    if len(lit.fields) != 1 || len(lit.positional) != 0 {
        compile_error(span, "A union literal must set exactly one field by name.")
    }
    for n, f in lit.fields {
        idx, found := find_field(fields, n)
        if !found {
            compile_error(f.span, "Union \"{}\" has no field \"{}\".", tts(t), n)
        }
        tc_lit_value(f.expr, fields[idx].type, f.span, "Union")
    }
}

tc_aggregate_lit :: proc(id: ExprId) {
    lit := get_expr(id).(AggregateLit)
    span := expr_span(id)
    ctx := get_ctx()

    t, has_ty := ctx.expr_types[id]
    if !has_ty {
        for _, f in lit.fields  do tc_expr(f.expr)
        for f in lit.positional do tc_expr(f.expr)
        ctx.tc_types[id] = untyped_aggregate_type(lit)
        return
    }

    if is_generic(t) {
        compile_error(span, "Generic type \"{}\" needs type arguments in a literal.", tts(t))
    }

    #partial switch get_type(t).kind {
    case .Struct:
        if is_tagged_union(get_type(t)) {
            tc_union_lit(lit, get_type(t).structure.fields[1].type, span)
        } else {
            tc_struct_lit(lit, t, span)
        }
    case .Union:  tc_union_lit(lit, t, span)
    case:
        compile_error(span, "Aggregate literal type can't be {}.", tts(t))
    }
    ctx.tc_types[id] = t
}

// Find the declaring struct or union and its type arguments.
// the template itself counts as "template with its own params".
aggregate_origin :: proc(id: TypeId) -> (template: TypeId, args: []TypeId, ok: bool) {
    c := get_ctx()
    if tmpl, has := c.struct_templates[id]; has {
        return id, tmpl.params, true
    }
    t := get_type(id)
    if (t.kind == .Struct || t.kind == .Union) && t.structure.template != 0 {
        return t.structure.template, t.structure.args, true
    }
    return 0, nil, false
}

// Box(i64) -> the TypeId of that instance, creating it the first time.
// Only StructTemplate.instances remembers anything.
aggregate_instantiation_depth: int

instantiate_aggregate :: proc(template: TypeId, args: []TypeId, span: Span) -> TypeId {
    // Bound expanding recursive generic instantiation.
    aggregate_instantiation_depth += 1
    defer aggregate_instantiation_depth -= 1
    if aggregate_instantiation_depth > 128 {
        compile_error(span, "Generic aggregate instantiation depth exceeded.")
    }
    c := get_ctx()
    tmpl, has := &c.struct_templates[template]
    if !has {
        compile_error(span, "\"{}\" is not a generic struct or union.", tts(template))
    }
    if len(args) != len(tmpl.params) {
        compile_error(span, "Type \"{}\" takes {} type argument(s), got {}.",
            get_type(template).name, len(tmpl.params), len(args))
    }
    for a in args {
        if is_untyped(a) || is_void(a) {
            compile_error(span, "Can't use {} as a type argument.", tts(a))
        }
    }

    // Box(T) written inside Box's own definition is just the template
    if slice.equal(args, tmpl.params) do return template
    // Never specialize incomplete fields under different recursive arguments,
    if len(aggregate_fields(get_type(template))) == 0 {
        compile_error(span, "Recursive generic field must use the declaring type parameters.")
    }

    // args are interned/nominal TypeIds, so id equality is enough
    // except function types (equal signatures, different ids), so
    // compare with types_equal: Box::<F1> and Box::<F2> are one instance
    // when F1 and F2 are equal function types. Was slice.equal.
    for ins in tmpl.instances {
        if type_lists_equal(ins.args, args) do return ins.ty_id
    }

    bindings: map[TypeId]TypeId
    for p, i in tmpl.params {
        _, ok, msg := unify(p, args[i], &bindings)
        if !ok {
            compile_error(span, "Aggregate type argument {}: {}", i, msg)
        }
    }

    // create the type and register it BEFORE filling the fields, so a
    // self reference (`next: ^Node($T)`) finds this instance instead of
    // recursing forever
    base := get_type(template)^ // clone
    tmpl_fields := aggregate_fields(&base)

    inst := base
    // inst.name = struct_instance_name(base.name, args)
    inst.name = base.name
    inst.structure.is_generic = false
    inst.structure.generic_parameters = nil
    inst.structure.template = template
    inst.structure.args = slice.clone(args)
    set_aggregate_fields(&inst, nil)

    append(&c.types, inst) // invalidates old get_type pointers
    id := TypeId(len(c.types) - 1)
    append(&tmpl.instances, StructInstance{inst.structure.args, id})
    c.type_modules[id] = tmpl.mid
    if sp, ok := c.spans.ty_decs[template]; ok do c.spans.ty_decs[id] = sp

    fields := substitute_fields(tmpl_fields, bindings)
    set_aggregate_fields(get_type(id), fields)
    if aggregate_instantiation_depth == 1 {
        check_aggregate_cycle(id, span)
        check_tagged_layout(id, span)
    }
    return id
}

tc_collection_elements :: proc(id: ExprId, elements: []ExprId, what: string) -> TypeId {
    elem := expr_res_ty(id)
    for el in elements {
        tc_expr(el)
        t, ok, msg := assignable(elem, expr_ty(el))
        if !ok {
            compile_error(get_span(el), "%s element type mismatch: %s (expected %s, got %s).",
                what, msg, tts(elem), tts(expr_ty(el)))
        }
        propagate_type(t, el)
    }
    return elem
}

tc_query_operand :: proc(id: ExprId, spec: Maybe(TypeSpecifier), value: Maybe(ExprId), names_type: bool, action: string) {
    if spec != nil || names_type do return
    ex := value.(ExprId)
    tc_expr(ex)
    require_typed_value(ex, action)
    t, ok, msg := get_assignable_default_type(expr_ty(ex))
    if !ok do compile_error(get_span(id), "{}", msg)
    get_ctx().expr_types[id] = t
}

query_known_at_comptime :: proc(id: ExprId, spec: Maybe(TypeSpecifier), value: Maybe(ExprId), names_type: bool) -> bool {
    if t, has := get_ctx().expr_types[id]; has && is_generic(t) do return false
    if spec != nil || names_type do return true
    if e, has := value.(ExprId); has do return is_known_at_comptime(e)
    return true
}

// Only the outer call can produce multiple results. Nested expressions
// (including arguments, casts and reflection) always request a single value.
tc_expr :: proc(id: ExprId, allow_multiple := false, loc := #caller_location) {
    ctx := get_ctx()
    span := get_span(id)
    #partial switch i in get_expr(id) {
    case Binop: {
        tc_expr(i.left);
        tc_expr(i.right);
        // Settle only the selector. The union operand keeps its real type.
        for side in 0..<2 {
            value := i.left if side == 0 else i.right
            sel := i.right if side == 0 else i.left
            union_ty := get_type(expr_ty(value))
            // a C union has no tag to compare
            if union_ty.kind == .Union && get_type(expr_ty(sel)).kind == .UntypedSelector {
                compile_error(span, "`== .{}` needs a tagged union (`union Name tagged {{ ... }}`); a C union doesn't know which field it holds.", get_type(expr_ty(sel)).name)
            }
            if !is_tagged_union(union_ty) || get_type(expr_ty(sel)).kind != .UntypedSelector do continue
            if i.kind != .Equal && i.kind != .NotEqual {
                compile_error(span, "A variant test requires == or !=.")
            }
            tag_ty := union_ty.structure.fields[0].type
            if !can_coerce_to(tag_ty, expr_ty(sel)) {
                compile_error(get_span(sel), "Unknown variant {} for {}.", get_type(expr_ty(sel)).name, union_ty.name)
            }
            propagate_type(tag_ty, sel)
            ctx.tc_types[id] = bool_ty()
            return
        }
        ty, ok, msg := binop(i.kind, i.left, i.right)
        if !ok {
            compile_error(span, msg)
        }
        // if it's a bool, it can be something like "1 == len(s)", where both are untyped
        // propagating down a "bool" wouldn't work, so we check if they're untyped numbers,
        // and if they are, we assign them an appropriate default type
        if is_bool(ty) {
            l := expr_ty(i.left)
            r := expr_ty(i.right)
            if is_untyped(l) || is_untyped(r) {
                t, ok, msg := get_assignable_default_type(expr_ty(i.left))
                assert(ok)
                propagate_type(t, i.left)
                propagate_type(t, i.right)
            }
        }
        // if it's not bool, then it's likely a normal binop ("6 + 7"), so propagate down
        // if one of the sides is typed
        opty := is_untyped(expr_ty(i.left)) ? expr_ty(i.right) : expr_ty(i.left)
        if !is_untyped(opty) {
            propagate_type(opty, i.left)
            propagate_type(opty, i.right)
        }
        ctx.tc_types[id] = ty
        check_constant_overflow(id)
    }
    case Number: {
        // untyped float if it has a '.', otherwise untyped int (decimal, 0x.., 0b..)
        if is_float_literal(i.text) {
            ctx.tc_types[id] = intern_type(Type{kind=.UntypedFloat})
        } else {
            ctx.tc_types[id] = intern_type(Type{kind=.UntypedInteger})
        }
    }
    case Len: {
        tc_expr(i.target)
        t := expr_ty(i.target)
        k := get_type(t).kind
        if k != .Slice && k != .String && k != .FixedSizeArray {
            compile_error(get_span_expr(id), "Can't take len of an expression of type %s.", tts(t))
        }
        // len() is an untyped integer for every supported collection.
        ctx.tc_types[id] = intern_type({kind=.UntypedInteger})
    }
    case TypeIdOf: {
        tc_query_operand(id, i.t, i.expr, i.names_type, "take the @type_id")
        t, has := ctx.expr_types[id]
        if !has {
            compile_error(span, "type_id: no type was resolved")
        }
        if !is_concrete_type(t) {
            compile_error(span, "Can't take the @type_id of non-concrete type {}.", tts(t))
        }
        ctx.tc_types[id] = intern_type(Type{kind=.UntypedInteger})
    }
    case SizeOf:
        tc_query_operand(id, i.t, i.expr, i.names_type, "take the @size_of")
        ctx.tc_types[id] = intern_type(Type{kind=.UntypedInteger})
    case TypeInfoOf: {
        tc_expr(i.expr)

        t := expr_ty(i.expr)
        r, ok, err := assignable(ty_from_name("i64"), t)
        if !ok {
            compile_error(get_span_expr(id), "`type_info` takes an i64 type id, got %s (%s).", tts(t), err)
        }
        propagate_type(r, i.expr)
        // Reuse the type resolved in the expression scope.
        get_ctx().tc_types[id] = expr_res_ty(id)
    }
    // A GenericInst that is NOT a call target (`g := f::<i32>`): there are no
    // value args to infer from, so every type param has to be given. As a call
    // target it is handled by tc_fn_call and never reaches this case.
    case GenericInst: {
        template_ty, explicit := tc_generic_inst_head(id)
        n := len(get_type(template_ty).fn.type_args)
        if len(explicit) != n {
            compile_error(span, "Instantiating a generic function without calling it needs all {} type argument(s), got {}. Call it to infer the rest.",
                n, len(explicit))
        }
        key := instantiate_generic_fn(template_ty, explicit, nil, true, span)
        new_ty := ctx.fn_templates[template_ty].instances[key].ty_id
        ctx.call_instances[id] = { template_ty, new_ty, key }
        ctx.tc_types[id] = new_ty
    }
    case FieldAccess: {
        // `Color.RED`: the target names an enum type, there's no value to check
        if _, is_sym := get_expr(i.target).(Symbol); is_sym {
            if tid, names_type := ctx.expr_types[i.target]; names_type {
                if !is_enum(tid) {
                    compile_error(span, "Can't access \"{}\" on type {}, only enums have members.", i.field, tts(tid))
                }
                if _, found := enum_variant_value(tid, i.field); !found {
                    compile_error(span, "Enum {} has no variant \"{}\".", tts(tid), i.field)
                }
                ctx.tc_types[id] = tid
                return
            }
        }
        tc_expr(i.target)
        tid := expr_ty(i.target)
        if i.unpack_count != 0 {
            // The saved RHS was checked before any destination was bound.
            parts := get_type(tid).results
            assert(len(parts) == i.unpack_count)
            ctx.tc_types[id] = parts[i.result_index]
            return
        }
        if is_tagged_union(get_type(tid)) {
            representation := get_type(tid).structure.fields
            variants := get_type(representation[1].type).union_fields
            index, exists := find_field(variants, i.field)
            if !exists {
                compile_error(span, "Tagged union {} has no variant {}.", tts(tid), i.field)
            }

            //   a := u.name       -> the variant's type (runtime check in lowering)
            //   a, ok := u.name   -> two results (value, ok), unpacked like a call
            if i.variant_read != .With_Ok {
                // the gate, here so no language rule is left for
                // lowering (it used to collect these and report them there)
                if i.variant_read == .Assert && !ALLOW_UNCHECKED_VARIANT_READS {
                    compile_error(span, "Reading a tagged union variant without `ok` isn't enabled yet. Use `value, ok := u.name`, or `switch v := u`.")
                }
                ctx.tc_types[id] = variants[index].type
                return
            }
            parts := make([]TypeId, 2)
            parts[0], parts[1] = variants[index].type, bool_ty()
            ctx.tc_types[id] = intern_type({kind=.Results, results=parts})
            return
        }
        // `a, ok := s.field` on anything but a tagged union
        if i.variant_read == .With_Ok {
            compile_error(span, "`a, ok := x.{}` needs x to be a tagged union (`union Name tagged {{ ... }}`), got {}.", i.field, tts(tid))
        }
        fields, ok := struct_fields(tid)
        if !ok {
            compile_error(span, "Can't access field \"{}\" of type {}.", i.field, tts(tid))
        }
        found := false
        for f in fields {
            if f.name == i.field {
                ctx.tc_types[id] = f.type
                found = true
                break
            }
        }
        if !found {
            compile_error(span, "Can't find field \"{}\" in type {}.", i.field, tts(tid))
        }
    }
    case AggregateLit: tc_aggregate_lit(id)
    case BoolLitFalse, BoolLitTrue: { ctx.tc_types[id] = ty_from_name("bool") }
    case String: {
            ctx.tc_types[id] = ty_from_name("string")
    }
    case Transmute: {
        to, ok := ctx.expr_types[id]; assert(ok)
        tc_expr(i.target)
        t, aok, msg := get_assignable_default_type(expr_ty(i.target))
        if !aok {
            compile_error(get_span(i.target), "Default type error (since target is untyped): {}.", msg)
        }
        propagate_type(t, i.target)
        if! can_transmute_to(expr_ty(i.target), to) {
            compile_error(span, "Can't transmute expression of type {} to {}.", tts(expr_ty(i.target)), tts(to))
        }
        ctx.tc_types[id] = to
    }
    case Cast: {
        to, ok := ctx.expr_types[id]; assert(ok)
        tc_expr(i.target)
        // a typed constant, same rules as `x: T = value`
        if i.coerce {
            t, fits, msg := assignable(to, expr_ty(i.target))
            if !fits do compile_error(get_span(i.target), "Constant of type %s: %s", tts(to), msg)
            propagate_type(t, i.target)
            ctx.tc_types[id] = to
            return
        }
        // `cast(u64)14695981039346656037` converts the untyped
        // integer straight to the integer type it's cast to, so it is range
        // checked against that type (like Odin): `cast(u8)300` is an error.
        // It used to become i64 first, which wrapped large u64 values.
        _, _, to_is_int := integer_type_range(to)
        // except a run time length, which is an i64 that is then cut to size
        cut_len := !holds_any_len(to) && has_runtime_len(i.target)
        if get_type(expr_ty(i.target)).kind == .UntypedInteger && to_is_int && !cut_len {
            propagate_type(to, i.target)
        } else {
            t, aok, msg := get_assignable_default_type(expr_ty(i.target))
            if !aok {
                compile_error(get_span(i.target), "Default type error (since target is untyped): {}.", msg)
            }
            propagate_type(t, i.target)
        }
        if !can_cast_to(expr_ty(i.target), to) {
            compile_error(span, "Can't cast from type {} to {}.", tts(expr_ty(i.target)), tts(to))
        }
        ctx.tc_types[id] = to
    }
    case Symbol: {
        if _, names_type := ctx.expr_types[id]; names_type {
            compile_error(span, "\"{}\" is a type, not a value.", i.name)
        }
        oid := expr_obj(id)
        o := get_obj(oid);
        if o.type == nil {
            debugln(i, loc)
            compile_error(span, "compiler bug: \"%s\" has no type.", i.name)
        }
        ctx.tc_types[id] = o.type.(TypeId)
    }
    case FnCall:
        tc_fn_call(id)
        result := get_type(expr_ty(id))
        if !allow_multiple && result.kind == .Results {
            compile_error(span, "Call returns %d values, expected 1. Use one target per result, including _ for unused results.", len(result.results))
        }
    case Reference: {
        reject_variant_projection(i.expr, "take the address of a variant")
        tc_expr(i.expr);
        t := expr_ty(i.expr)
        if !can_reference(t) {
            compile_error(span, "can't take reference of expr off type type {}.", tts(t))
        }
        if ok, r := expr_has_address(i.expr); !ok {
            compile_error(span, "can't take reference of expr: {}.", r)
        }
        ctx.tc_types[id] = intern_type({kind=.Pointer, ptr=t})
    }
    case Deref: {
        tc_expr(i.expr);
        t := expr_ty(i.expr)
        if !can_dereference(t) {
            compile_error(span, "can't dereference of expr off type type {}.", tts(t))
        }
        assert(get_type(t).kind == .Pointer)
        ctx.tc_types[id] = get_type(t).ptr
    }
    case Index: {
        tc_expr(i.target)
        tc_expr(i.index)
        target_ty := expr_ty(i.target)
        index_ty := expr_ty(i.index)
        ok: bool
        msg: string
        index_ty, ok, msg = get_assignable_default_type(index_ty)
        if !ok {
            compile_error(get_span(i.index), "Index error: %s.", msg) // msg had no %s
        }
        propagate_type(index_ty, i.index)
        if !can_be_indexed(target_ty) {
            compile_error(get_span(i.target), "expression of type {} can't be indexed.", tts(target_ty))
        }
        if !is_valid_index_type(index_ty) {
            compile_error(get_span(i.index), "expression of type {} can't be used as an index.", tts(index_ty))
        }
        t := get_indexable_type(target_ty)
        check_constant_index(target_ty, i.index)
        ctx.tc_types[id] = t
    }
    case FixedSizeArray: {
        elem := tc_collection_elements(id, i.initialiser, "Array")
        ctx.tc_types[id] = intern_type({kind=.FixedSizeArray, fixed_size_array={type=elem, size=i.size}})
    }
    case SliceLit: {
        elem := tc_collection_elements(id, i.initialiser, "Slice")
        ctx.tc_types[id] = intern_type({kind=.Slice, slice={type=elem}})
    }
    case SliceFrom: {
        tc_expr(i.pointer)
        elem, typed_pointer := deref_type(expr_ty(i.pointer))
        if !typed_pointer {
            compile_error(get_span(i.pointer), "@slice needs a typed pointer (^T) as its first argument.")
        }
        tc_expr(i.count)
        count_ty := ty_from_name("u64")
        _, ok, _ := assignable(count_ty, expr_ty(i.count))
        if !ok {
            compile_error(get_span(i.count), "@slice needs a u64 element count.")
        }
        // Check literal spelling without interpreting a high-bit u64 as an i64.
        #partial switch count in get_expr(i.count) {
        case UnNegative:
            if is_untyped(expr_ty(i.count)) {
                compile_error(get_span(i.count), "@slice element count cannot be negative.")
            }
        }
        // a literal larger than u64 is caught by the general range
        // check in propagate_type (was a separate strconv test here)
        propagate_type(count_ty, i.count)
        ctx.tc_types[id] = intern_type(Type{kind=.Slice, slice={type=elem}})
    }
    case TakeSlice: {
        tc_expr(i.target)
        target_ty := expr_ty(i.target)

        if !is_array_type(target_ty) {
            compile_error(get_span(i.target), "Can't slice a value of type %s.", tts(target_ty))
        }

        if !i.empty_start do tc_index_expr(i.start)
        if !i.empty_end   do tc_index_expr(i.end)
        check_constant_slice(target_ty, i)

        if get_type(target_ty).kind == .String {
            get_ctx().tc_types[id] = target_ty;

            return
        }
        ty := get_indexable_type(target_ty)

        get_ctx().tc_types[id] = intern_type(Type{kind=.Slice, slice={type=ty}})
    }
    case UnNegative: {
        tc_expr(i.expr)
        t := expr_ty(i.expr)
        if !is_numeric(t) {
            compile_error(get_span_expr(id), "Can't negate an expression of type %s.", tts(t))
        }
        get_ctx().tc_types[id] = t
        check_constant_overflow(id)
    }
    case UnNot: {
        tc_expr(i.expr)
        t := expr_ty(i.expr)
        if get_type(t).kind != .Bool {
            compile_error(get_span_expr(id), "`!` needs a bool, got %s.", tts(t))
        }
        get_ctx().tc_types[id] = ty_from_name("bool")
    }
    case Ternary: {
        tc_expr(i.cond)
        if !is_bool(expr_ty(i.cond)) {
            compile_error(get_span(i.cond), "The condition of `? :` must be a bool, got %s.", tts(expr_ty(i.cond)))
        }
        tc_expr(i.then_expr)
        tc_expr(i.else_expr)
        get_ctx().tc_types[id] = ternary_type(id, i)
    }
    case FnLit: {
        tyid, has := ctx.expr_types[id]; assert(has)
        tc_defaults(tyid, .Literal)
        fs, has_scope := ctx.literal_scopes[id]
        assert(has_scope)
        tc_function_body(&fs, tyid, i.block.stmts, span, "", .Literal)
        debugln("TY", get_type(tyid))
        ctx.tc_types[id] = tyid
    }
    case ImplicitSelector: {
        t := Type{kind = .UntypedSelector, name = i.field}
        append(&ctx.types, t)
        ctx.tc_types[id] = TypeId(len(ctx.types) - 1)
    }
    case: debugln(i); panic("impl")
    }
}
// `X + 100` with X : u8 : 200 is an error here too, as it is in a
// constant or an @assert. Sums with a variable in them wrap at run time.
check_constant_overflow :: proc(id: ExprId) {
    if !is_numeric_typed(expr_ty(id)) do return
    const_overflow = ""
    if _, ok := const_literal(id); !ok && const_overflow != "" do compile_error(get_span(id), "%s", const_overflow)
}

// an index or slice bound known while compiling must be inside a fixed
// size array. Anything only known at run time (and every slice) isn't checked.
check_constant_index :: proc(target: TypeId, index: ExprId) {
    t := get_type(target)
    if t.kind != .FixedSizeArray do return
    n, known := const_int(index)
    if known && (n < 0 || n >= i128(t.fixed_size_array.size)) {
        compile_error(get_span(index), "Index %v is out of range: %s has indices 0 to %d.", n, tts(target), t.fixed_size_array.size - 1)
    }
}

check_constant_slice :: proc(target: TypeId, e: TakeSlice) {
    t := get_type(target)
    if t.kind != .FixedSizeArray do return
    size := i128(t.fixed_size_array.size)
    lo, hi: i128 = 0, size
    lo_known, hi_known := true, true
    if !e.empty_start do lo, lo_known = const_int(e.start)
    if !e.empty_end   do hi, hi_known = const_int(e.end)
    if lo_known && (lo < 0 || lo > size) {
        compile_error(get_span(e.start), "Slice bound %v is out of range: %s has %d elements.", lo, tts(target), size)
    }
    if hi_known && (hi < 0 || hi > size) {
        compile_error(get_span(e.end), "Slice bound %v is out of range: %s has %d elements.", hi, tts(target), size)
    }
    if lo_known && hi_known && lo > hi {
        compile_error(get_span(e.start), "The slice starts at %v, after its end at %v.", lo, hi)
    }
}

// Types an index or slice bound: untyped integers become i64, everything
// else must be a valid index type.
tc_index_expr :: proc(idx: ExprId) {
    tc_expr(idx)
    t := expr_ty(idx)

    if is_untyped(t) {
        if get_type(t).kind != .UntypedInteger {
            compile_error(get_span(idx), "Array index must be an integer.")
        }
        t = ty_from_name("i64")
        propagate_type(t, idx)
    }
    if !is_valid_index_type(t) {

        compile_error(get_span(idx), "Can't use type %s to index an array.", tts(t))
    }
}
// Errors on values there is no type to take from (zero initialiser, void).
// `action` completes "Can't <action> a zero initialiser".
// the type of `c ? a : b`, from its two (already checked) branches.
//   same type                    -> that type (untyped stays untyped for now)
//   one typed, one untyped       -> the typed one; the literal takes it
//   untyped int and untyped float -> untyped float
//   `.x` and `.y`                -> stays a selector; the enum comes from
//                                   context (`m: Mode = c ? .idle : .done`)
// Anything else is an error: there is no implicit conversion between branches.
ternary_type :: proc(id: ExprId, t: Ternary) -> TypeId {
    a := t.then_expr
    b := t.else_expr
    ta := expr_ty(a)
    tb := expr_ty(b)
    for side in ([2]ExprId{a, b}) {
        if is_void(expr_ty(side)) {
            compile_error(get_span(side), "A branch of `? :` must produce a value.")
        }
    }
    if types_equal(ta, tb) do return ta

    ua := is_untyped(ta)
    ub := is_untyped(tb)
    if ua != ub {
        typed   := tb if ua else ta
        literal := a if ua else b
        r, ok, msg := assignable(typed, expr_ty(literal))
        if !ok {
            compile_error(get_span(id), "The branches of `? :` don't match: %s", msg)
        }
        propagate_type(r, literal)
        return r
    }
    if ua && ub {
        if is_numeric_untyped(ta) && is_numeric_untyped(tb) {
            return intern_type({kind=.UntypedFloat}) // one int, one float literal
        }
        if get_type(ta).kind == .UntypedSelector && get_type(tb).kind == .UntypedSelector {
            return ta // both checked against the real enum in propagate_type
        }
    }
    compile_error(get_span(id), "The branches of `? :` have different types: %s and %s.", tts(ta), tts(tb))
}

require_typed_value :: proc(id: ExprId, action: string) {
    #partial switch get_type(expr_ty(id)).kind {

    case .UntypedStruct: {
        compile_error(get_span(id), "Can't %s an untyped struct: it has no type.", action)
    }
    case .Void: {
        compile_error(get_span(id), "Can't %s an expression with no value.", action)

    }
    }
}
// `&u.name` and `u.name = v` on a tagged union are errors of their
// own (a projection is read-only). They are checked before the operand is
// type checked as a read, so this message comes first rather than the gate on
// single-value reads (ALLOW_UNCHECKED_VARIANT_READS): these aren't reads.
reject_variant_projection :: proc(target: ExprId, action: string) {
    fa, is_access := get_expr(target).(FieldAccess)
    if !is_access || fa.variant_read != .Assert do return
    tc_expr(fa.target)
    if is_tagged_union(get_type(expr_ty(fa.target))) {
        compile_error(get_span(target), "Can't %s: tagged union projections are read-only; assign the whole union.", action)
    }
}

// a slice only points at its elements. Those of a slice literal, and
// of a slice of a local array, are on the function's stack, so returning one gave
// the caller memory that is already gone. Looks through whatever holds the slice in
// the returned expression. A slice stored in a variable first isn't followed.
check_returned_slice :: proc(id: ExprId) {
    gone :: proc(id: ExprId, what: string) -> ! {
        compile_error(get_span(id), "Can't return %s: its elements are gone when the function returns. Return a fixed size array, or allocate the slice (make_slice in core/mem.gala).", what)
    }
    #partial switch e in get_expr(id) {
    case SliceLit:
        if len(e.initialiser) > 0 do gone(id, "a slice literal") // `[]T{}` points at nothing
    case AggregateLit:
        if get_type(expr_ty(id)).kind == .Slice {
            if len(e.positional) > 0 do gone(id, "a slice literal")
            return
        }
        for _, f in e.fields     do check_returned_slice(f.expr)
        for f in e.positional    do check_returned_slice(f.expr)
    case FixedSizeArray:
        for el in e.initialiser  do check_returned_slice(el)
    case Ternary:
        check_returned_slice(e.then_expr)
        check_returned_slice(e.else_expr)
    case Cast:      check_returned_slice(e.target)
    case Transmute: check_returned_slice(e.target)
    case TakeSlice:
        if get_type(expr_ty(e.target)).kind != .FixedSizeArray {
            check_returned_slice(e.target) // `s[1:]` points where s does
        } else if is_on_stack(e.target) {
            gone(id, "a slice of a local array")
        }
    }
}

// is this value stored in the running function (a local, a parameter, a
// temporary), rather than in a global or behind a pointer or slice?
is_on_stack :: proc(id: ExprId) -> bool {
    #partial switch e in get_expr(id) {
    case Symbol:
        oid := expr_obj(id)
        global, found := get_ctx().mods[obj_mod(oid)].declarations.obj_exports[e.name]
        return !found || global != oid
    case FieldAccess: return is_on_stack(e.target)
    case Index:       return get_type(expr_ty(e.target)).kind == .FixedSizeArray && is_on_stack(e.target)
    case Deref:       return false
    }
    return true
}

// can this be written to? On top of having an address: a string's bytes
// can be pointed at (C functions want that), but not changed. A literal's bytes are
// in read-only memory, so writing to them crashed the program.
check_can_assign :: proc(target: ExprId) {
    if ok, why := expr_has_address(target); !ok {
        compile_error(get_span(target), "Can't assign to target: {}", why)
    }
    if e, is_index := get_expr(target).(Index); is_index && get_type(expr_ty(e.target)).kind == .String {
        compile_error(get_span(target), "Can't assign to target: a string's bytes can't be changed. Use a []byte.")
    }
}

expr_has_address :: proc(id: ExprId) -> (bool, string) {
    #partial switch e in get_expr(id) {
    case Symbol: {
        o := get_obj(expr_obj(id))
        if o.read_only == .No do return true, ""
        return false, "object is read only"
    }
    // an array holds its elements, so they are as read-only as it is. A
    // slice or string points at them, so there it's still always yes.
    case Index:
        if get_type(expr_ty(e.target)).kind == .FixedSizeArray do return expr_has_address(e.target)
        return true, ""
    case FieldAccess:
        if is_tagged_union(get_type(expr_ty(e.target))) {
            return false, "tagged union projections are read-only; assign the whole union"
        }
        return expr_has_address(e.target)
    case Deref: return true, "" // yeah, it comes from an address
    case: return false, "it's a temporary value, not a variable" // printed the compiler's own struct
    }
}

get_assignable_default_type :: proc(t: TypeId) -> (TypeId, bool, string) {
    if get_type(t).kind == .Void do return 0, false, "can't assign value of type void"
    if !is_untyped(t) do return t,  true, ""
    if is_untyped(t) {
        #partial switch get_type(t).kind {
        case .UntypedInteger: return ty_from_name("i64"), true, ""
        case .UntypedFloat: return ty_from_name("f64"), true, ""
        case .UntypedSelector:
            return 0, false, fmt.aprintf("can't infer an enum from \".{}\" alone, write Enum.{} or give the variable a type", get_type(t).name, get_type(t).name)
        case: return 0, false, "can't determine valid type from expression (only untyped numbers are inferable)"
        }
    }
    return 0, false, "impl"
}

get_indexable_type :: proc(id: TypeId) -> TypeId {
    t := get_type(id)
    #partial switch t.kind {
    case .Slice: return t.slice.type
    case .FixedSizeArray: return t.fixed_size_array.type
    case .String: return ty_from_name("byte")
    case: panic("impl")
    }
}
// Active targets include loops and named branches. Ordinary jumps select loops.
control_parent: map[StmtId]StmtId

tc_enter_target :: proc(id: StmtId) {
    cur, ok := tctx.in_target.(StmtId)
    if ok do control_parent[id] = cur
    label := get_ctx().control_labels[id]
    for ok && label != "" {
        if get_ctx().control_labels[cur] == label {
            compile_error(get_span(id), "An enclosing statement already uses label '{}.", label)
        }
        cur, ok = control_parent[cur]
    }
    tctx.in_target = id
}

tc_loop_body :: proc(scope: ^Scope, id: StmtId, stmts: []StmtId) {
    prev := tctx.in_target
    tc_enter_target(id)
    tc_stmts(scope, stmts)
    tctx.in_target = prev
}

tc_jump_target :: proc(span: Span, label: string, what: string) -> StmtId {
    cur, ok := tctx.in_target.(StmtId)
    for ok {
        _, conditional := get_stmt(cur).(IfElse)
        if label == "" {
            if !conditional do return cur
        } else if get_ctx().control_labels[cur] == label {
            if conditional && what == "continue" {
                compile_error(span, "Cannot continue '{}: the target must be a loop.", label)
            }
            return cur
        }
        cur, ok = control_parent[cur]
    }
    if label == "" do compile_error(span, "`{}` outside of a loop.", what)
    compile_error(span, "No enclosing statement has label '{}.", label)
}

// Only jumps targeting this statement count. Check after the body.
loop_has_break_or_continue :: proc(loop: StmtId) -> bool {
    return loop_has_jump(loop, include_continue=true)
}

loop_has_jump :: proc(loop: StmtId, include_continue := false) -> bool {
    for sid, target in get_ctx().jump_targets {
        if target != loop do continue
        if _, is_break := get_stmt(sid).(BreakStmt); is_break do return true
        if include_continue {
            if _, is_continue := get_stmt(sid).(ContinueStmt); is_continue do return true
        }
    }
    return false
}
// ----------------------------------------------------------------------------

tc_condition :: proc(id: ExprId) {
    tc_expr(id)
    if !is_bool(expr_ty(id)) do compile_error(expr_span(id), "Condition must have boolean types.")
}

tc_stmt :: proc(scope: ^Scope, id: StmtId) {
    // Locate statement failures even when the diagnostic itself has no span.
    previous_entry := lsp_semantic_span
    if lsp_checking do lsp_semantic_span = get_span(id)
    defer lsp_semantic_span = previous_entry
    span := get_span(id)
    #partial switch i in get_stmt(id) {
    case VarDec: {
        if dest, has_dest := i.destination.(ExprId); has_dest {
            tc_expr(dest)
            ptr_ty := expr_ty(dest)
            target, valid := deref_type(ptr_ty)
            assert(valid)
            get_obj(stmt_obj(id)).type = target
        }
        if i.unpack_count != 0 {
            tc_expr(i.value, allow_multiple=true)
            tid := expr_ty(i.value)
            result := get_type(tid)
            count := 0 if is_void(tid) else 1
            if result.kind == .Results do count = len(result.results)
            if count != i.unpack_count {
                compile_error(get_span(i.value), "Assignment has %d targets but the expression provides %d values.", i.unpack_count, count)
            }
            // Only compiler-generated result accesses can name this temporary.
            get_obj(stmt_obj(id)).type = tid
            return
        }
        tc_expr(i.value)
        t := expr_ty(i.value)
        // `a[0], b = 1, 2` writes through a pointer it takes here
        if i.assign_target do check_can_assign(get_expr(i.value).(Reference).expr)
        // say plainly when `switch v := x` is used on something that isn't a tagged union (named or anonymous).
        if i.variant_switch && !is_tagged_union(get_type(t)) {
            compile_error(get_span(i.value), "`switch v := ...` binds a variant's payload, so it needs a tagged union (`union Name tagged {{ ... }}`), got {}.", tts(t))
        }
        tc_initializer(stmt_obj(id), i.value, span, local=true)
    }
    case Assignment: {
        reject_variant_projection(i.target, "assign to a variant")
        tc_expr(i.target)
        tc_expr(i.value)
        check_can_assign(i.target)
        if is_untyped(expr_ty(i.target)) {
            compile_error(get_span(i.target), "Can't assign to target: target is untyped")
        }
        t, ok, msg := assignable(expr_ty(i.target), expr_ty(i.value))
        if !ok {
            compile_error(span, "Assign error: {}.", msg)
        }
        propagate_type(t, i.value)
    }
    case IfElse: {
        // A branch label is visible only while checking its own chain.
        prev := tctx.in_target
        if id in get_ctx().control_labels do tc_enter_target(id)
        defer tctx.in_target = prev
        tc_condition(i.base_cond)
        base_scope := new_scope(scope)
        tc_stmts(&base_scope, i.base_block.stmts)

        for a in i.alt {
            tc_condition(a.cond)
            alt_scope := new_scope(scope)
            tc_stmts(&alt_scope, a.block.stmts)
        }

        if i.has_else_block {
            other_scope := new_scope(scope)
            tc_stmts(&other_scope, i.else_block.stmts)
        }
    }
    case ForLoop: {
        loop_scope := new_scope(scope)
        for &n in i.names {
            n.oid = new_object(&loop_scope, {kind=.LoopVariable, read_only=.LoopVar, name=n.name}, n.span)
        }
        tc_expr(i.expr);
        t := expr_ty(i.expr)
        // Count from zero in the bound's type, or bind element and optional index,
        if get_type(t).kind == .UntypedInteger {
            t = ty_from_name("i64")
            propagate_type(t, i.expr)
        }
        if is_integer(t) {
            if len(i.names) != 1 {
                compile_error(span, "An integer loop takes one counter.")
            }
            get_obj(i.names[0].oid).type = t
        } else if can_be_indexed(t) {
            if len(i.names) > 2 {
                compile_error(span, "A collection loop takes an element and an optional index.")
            }
            get_obj(i.names[0].oid).type = get_indexable_type(t)
            if len(i.names) == 2 do get_obj(i.names[1].oid).type = ty_from_name("i64")
        } else {
            compile_error(get_span(i.expr), "Can't iterate over type {}.", tts(t))
        }
        tc_loop_body(&loop_scope, id, i.block.stmts)
    }
    case WhileLoop: {
        tc_condition(i.cond)
        loop_scope := new_scope(scope)
        tc_loop_body(&loop_scope, id, i.block.stmts)
    }
    case BreakStmt: {
        get_ctx().jump_targets[id] = tc_jump_target(span, i.label, "break")
    }
    case ContinueStmt: {
        get_ctx().jump_targets[id] = tc_jump_target(span, i.label, "continue")
    }
    case Return: {
        if !tctx.in_function {
            compile_error(span, "Can only return in a function.");
        }
        if e, ok := i.expr.(ExprId); ok {
            rt: TypeId;
            if rt, ok = tctx.fn_ret_ty.(TypeId); !ok {
                compile_error(span, "Function does not expect a return value.");
            }
            if i.multiple {
                parts := get_expr(e).(AggregateLit).positional
                signature := get_type(rt)
                if signature.kind != .Results || len(signature.results) != len(parts) {
                    compile_error(span, "Got %d return values, expected %s.", len(parts), tts(rt))
                }
                results := signature.results
                for part, index in parts {
                    tc_lit_value(part.expr, results[index], part.span, "Return")
                    check_returned_slice(part.expr)
                }
                set_expr_ty(e, rt)
                return
            }
            if get_type(rt).kind == .Results {
                // Direct forwarding preserves all results without creating a value.
                tc_expr(e, allow_multiple=true)
                if !types_equal(rt, expr_ty(e)) {
                    compile_error(get_span(e), "Expected return values %s, got %s.", tts(rt), tts(expr_ty(e)))
                }
                return
            }
            tc_expr(e)
            t, ok, msg := assignable(rt, expr_ty(e))
            if !ok {
                compile_error(get_span(e), "Can't assign type {} to function return type {}.", tts(expr_ty(e)), tts(rt))
            }
            propagate_type(t, e)
            check_returned_slice(e)
        } else if rt, required := tctx.fn_ret_ty.(TypeId); required && !is_void(rt) {
            compile_error(span, "Expected a return value.")
        }
    }
    case ExprId:
        tc_expr(i, allow_multiple=true) // standalone calls discard all results
        // `{ }` (or `.name`) alone reached lowering, which stopped with an
        // internal error because it has no type
        #partial switch get_type(expr_ty(i)).kind {
        case .UntypedStruct:   compile_error(span, "A `{ ... }` on its own does nothing: a block needs an if, for, while or switch before it, and a literal must be used.")
        case .UntypedSelector: compile_error(span, "`.%s` on its own does nothing.", get_type(expr_ty(i)).name)
        }
    case ComptimeIf: {
        node := i
        chosen, err := ct_choose(CtEnv{scope = scope}, node)
        if err.msg != "" do ct_report(err)
        node.chosen = chosen
        node.decided = true
        get_stmt(id)^ = node

        // Inline the selected statements so their declarations remain visible.
        if chosen >= 0 do tc_stmts(scope, node.branches[chosen].block.stmts)
    }
    case ComptimeForLoop: tc_comptime_for(scope, id, i)
    case ComptimeAssert: ct_check_assert(CtEnv{scope = scope}, i, span)
    case: debugln(i); panic("impl")
    }
}
// An inferred declaration must have its type before the next directive runs.
// A directive can itself introduce names needed by the next statement.
tc_stmts :: proc(scope: ^Scope, stmts: []StmtId) {
    for id in stmts {
        resolve_stmt(scope, id)
        tc_stmt(scope, id)
    }
}
// does this statement list return on every path?
tc_stmts_return :: proc(stmts: []StmtId) -> bool {
    for id in stmts {
        #partial switch s in get_stmt(id) {
        case Return:
            return true
        case IfElse:
            // An explicit break can bypass even a nested infinite loop or return.
            if id in get_ctx().control_labels {
                if loop_has_jump(id) do continue
                if _, always := get_expr(s.base_cond).(BoolLitTrue); always {
                    if tc_stmts_return(s.base_block.stmts) do return true
                    continue
                }
            }
            // every branch must return, and there must be an else
            all := s.has_else_block &&
                   tc_stmts_return(s.base_block.stmts) &&
                   tc_stmts_return(s.else_block.stmts)
            for a in s.alt do all &&= tc_stmts_return(a.block.stmts)
            if all do return true
        case ComptimeIf: // the taken branch is inlined, so its return counts
            if s.chosen >= 0 && tc_stmts_return(s.branches[s.chosen].block.stmts) do return true
        case WhileLoop:
            // `while true` only exits through a return, unless a `break` targets it
            if _, is_true := get_expr(s.cond).(BoolLitTrue); is_true && !loop_has_jump(id) do return true
        }
    }
    return false
}

FunctionSite :: enum { Named, Literal, Instance }

default_depends_on_type :: proc(d: FnDefaultParam) -> bool {
    return !d.inferred && is_generic(d.ty)
}

// Inferred parameter objects have no type until their defaults finish.
// A default may call a later function, so resolve dependencies on demand.
inferring_defaults: map[ObjId]bool

tc_defaults :: proc(tyid: TypeId, site: FunctionSite, inferred_only := false) {
    // The slice remains stable if a nested check grows the type table.
    defaults := get_type(tyid).fn.default_args
    for &d in defaults {
        if d.inferred {
            if get_obj(d.obj).type != nil do continue
        } else if inferred_only || default_depends_on_type(d) {
            continue
        }
        tc_default(&d, site)
    }
}

tc_default :: proc(d: ^FnDefaultParam, site: FunctionSite) {
    if d.inferred && inferring_defaults[d.obj] {
        compile_error(get_span(d.obj), "Cyclic default type inference for \"%s\".", d.name)
    }
    if d.inferred do inferring_defaults[d.obj] = true
    defer {
        if d.inferred do delete_key(&inferring_defaults, d.obj)
    }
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
        if site != .Named do compile_error(get_span(d.obj), "Default argument error: \"{}\": {}.", d.name, msg)
        if d.inferred do compile_error(get_span(d.obj), "Can't infer the type of parameter \"{}\": {}.", d.name, msg)
        compile_error(get_span(d.obj), "Fn default param error: \"{}\": {}.", d.name, msg)
    }
    propagate_type(t, d.expr)
    if d.inferred {
        get_obj(d.obj).type = t
        d.ty = t
    }
}

tc_function_body :: proc(scope: ^Scope, tyid: TypeId, stmts: []StmtId, span: Span, name: string, site: FunctionSite) {
    previous := tctx
    ret := get_type(tyid).fn.ret_ty

    if site == .Literal do tctx = TcContext{}
    tctx.in_function = true
    tctx.fn_ret_ty = nil
    if !is_void(ret) do tctx.fn_ret_ty = ret

    tc_stmts(scope, stmts)
    tctx = previous

    if is_void(ret) || tc_stmts_return(stmts) || lsp_incomplete_body(span) do return

    if site == .Literal {
        compile_error(span, "function literal returns {} but not every path returns a value.", tts(ret))
    }
    compile_error(span, "fn \"{}\" returns {} but not every path returns a value.", name, tts(ret))
}

// every number indexes FnCall.args; -1 = not passed
CallMatch :: struct {
    fixed:    []int,
    defaults: []int,
    variadic: []int,
}

match_call_args :: proc(id: ExprId, f: FnCall, fn: FunctionType) -> CallMatch {
    n_fixed := len(fn.args)
    n_def := len(fn.default_args)

    m := CallMatch{
        fixed    = make([]int, n_fixed),
        defaults = make([]int, n_def),
    }
    for i in 0..<n_def do m.defaults[i] = -1
    variadic := make([dynamic]int)

    seen_named := false
    n_positional := 0
    for a, i in f.args {
        if a.name != "" {
            seen_named = true

            slot := -1
            for d, k in fn.default_args {
                if d.name == a.name {
                    slot = k
                    break
                }
            }
            if slot < 0 {
                is_required := false
                for p in fn.args {
                    if p.name == a.name do is_required = true
                }
                if is_required {
                    compile_error(expr_span(a.expr), "Parameter \"{}\" has no default value, so it can't be passed by name.", a.name)
                }
                compile_error(expr_span(a.expr), "The function has no parameter named \"{}\".", a.name)
            }
            if m.defaults[slot] != -1 {
                compile_error(expr_span(a.expr), "Parameter \"{}\" is passed more than once.", a.name)
            }
            m.defaults[slot] = i
            continue
        }

        if seen_named {
            compile_error(expr_span(a.expr), "Positional arguments can't come after named ones.")
        }

        pos := n_positional
        n_positional += 1
        if pos < n_fixed {
            m.fixed[pos] = i
        } else if fn.is_variadic {
            append(&variadic, i)
        } else if pos - n_fixed < n_def {
            m.defaults[pos - n_fixed] = i
        } else {
            compile_error(expr_span(a.expr), "Too many arguments: expected at most {}, got {}.", n_fixed + n_def, len(f.args))
        }
    }

    if n_positional < n_fixed {
        compile_error(get_span(id), "Wrong number of arguments: expected {}{} required, got {}.",
            (n_def > 0 || fn.is_variadic) ? "at least " : "", n_fixed, n_positional)
    }

    m.variadic = variadic[:]
    return m
}

// Types a global variable. An inferred global (`x := 5`) only gets its type
// here, so this runs before default values and function bodies read it.
tc_global_var :: proc(id: ItemId, i: GlobalVarDec) {
    span := get_span(id)
    tc_expr(i.value)
    if !is_known_at_comptime(i.value) {
        compile_error(get_span(i.value), "Expression can not be known at compile time")
    }
    tc_initializer(item_obj(id), i.value, span, local=false)
}

// The caller checks the expression and any restrictions on the declaration.
tc_initializer :: proc(oid: ObjId, value: ExprId, span: Span, local: bool) {
    t := expr_ty(value)
    ok: bool
    msg: string
    if declared, typed := get_obj(oid).type.(TypeId); typed {
        t, ok, msg = assignable(declared, t)
    } else {
        t, ok, msg = get_assignable_default_type(t)
        // Globals already passed is_known_at_comptime.
        if ok && local do t, ok, msg = assignable(t, t)
        get_obj(oid).type = t
    }
    if !ok do compile_error(span, msg)
    propagate_type(t, value)
}

tc_items :: proc(items: []ItemId) {
    ctx := get_ctx()
    // globals first: their initialisers are compile-time values, so
    // they never depend on a function body, while bodies and defaults use
    // them. Checking them in file order crashed galac ("panic: yeah.") when a
    // `:=` global was used above its declaration or in a default value.
    for id in items {
        if i, ok := get_item(id).(GlobalVarDec); ok {
            tc_global_var(id, i)
        }
    }
    // Template defaults must also be typed before callers are checked.
    for id in items {
        if _, ok := get_item(id).(FnDec); ok {
            tc_defaults(get_obj(item_obj(id)).type.(TypeId), .Named)
        }
    }
    for id in items {
        span := get_span(id)
        #partial switch i in get_item(id) {
        case StructDec: {}
        case FnDec: {
            tyid := get_obj(item_obj(id)).type.(TypeId)
            if get_type(tyid).fn.is_generic do continue
            fs, has_scope := ctx.fn_scopes[id]
            assert(has_scope)
            tc_function_body(&fs, tyid, i.block.stmts, span, i.name, .Named)
        }
        case ExternFnDec: {}
        case GlobalVarDec: {} // checked first, see tc_global_var
        case TypeAlias, Import, Forward: {}
        // a typed constant's value is checked even if it's never used
        case ConstDec: if i.type != nil {
            value := resolved_constant(item_obj(id))
            tc_expr(value)
            get_obj(item_obj(id)).type = expr_ty(value) // shown on hover
        }
        case EnumDec: {}
        case ComptimeAssert: {} // checked by the resolver
        case: debugln(i); panic("impl")
        }
    }
}

is_known_at_comptime :: proc(id: ExprId) -> bool {
    r := is_known_at_comptime_inner(id)
    if !r {
        debugln("comptime FALSE:", id,
                    "kind", reflect.union_variant_typeid(get_expr(id)^),
                    "type", expr_ty(id),
                    "span", get_span(id))
    }
    return r
}
// Require both pointer-slice operands to be constant in a constant initializer.
is_known_at_comptime_inner :: proc(id: ExprId) -> bool {
    // Every expression must have a concrete, non-generic type.
    if is_generic(expr_ty(id)) {
        debugln("comptime: generic expression type -> false")
        return false
    }

    #partial switch k in get_expr(id) {
    case Symbol:
        o, ok := get_ctx().expr_objects[id]
        if !ok {
            panic("huh")
        }
        obj := get_obj(o)
        if obj.kind != .FunctionSymbol && obj.kind != .Constant {
            compile_error(get_span(id), "Constant symbols must be global functions or constants (got {}).", obj)
        }
        return true

    case Number, String, BoolLitTrue, BoolLitFalse:
        return true

    case ImplicitSelector:
        // `.fire`: the enclosing typed literal has already settled it on its
        // enum (tc_lit_value -> propagate_type), so it's a plain constant.
        // One that never settles is reported later by assignable()/the vardec.
        return true

    case Binop:
        return is_known_at_comptime(k.left) &&
               is_known_at_comptime(k.right)

    case UnNegative:
        return is_known_at_comptime(k.expr)
    case UnNot:
        return is_known_at_comptime(k.expr)
    case Ternary:
        return is_known_at_comptime(k.cond) &&
               is_known_at_comptime(k.then_expr) &&
               is_known_at_comptime(k.else_expr)

    case Cast:
        return is_known_at_comptime(k.target)
    case Transmute:
        return is_known_at_comptime(k.target)

    case AggregateLit:
        for _, f in k.fields {
            if !is_known_at_comptime(f.expr) do return false
        }

        for f in k.positional {
            if !is_known_at_comptime(f.expr) do return false
        }

        return true

    case FixedSizeArray:
        // The resolver normally folds size_expr into size.
        if size_expr, has := k.size_expr.(ExprId); has {
            v := is_known_at_comptime(size_expr)
            if !v do return false
        }

        for e in k.initialiser {
            v := is_known_at_comptime(e)
            if !v do return false
        }

        return true

    case SliceLit:
        for e in k.initialiser {
            if !is_known_at_comptime(e) do return false
        }
        return true

    case FieldAccess:
        // `Element.fire`: the target names the enum type, so there is no value
        // (and no object) to walk. Same test as tc_expr.
        if _, is_sym := get_expr(k.target).(Symbol); is_sym {
            if _, names_type := get_ctx().expr_types[k.target]; names_type {
                return true
            }
        }
        return is_known_at_comptime(k.target)

    case Index:
        return is_known_at_comptime(k.target) &&
               is_known_at_comptime(k.index)

    case SliceFrom:
        return is_known_at_comptime(k.pointer) && is_known_at_comptime(k.count)
    case TakeSlice:
        if !is_known_at_comptime(k.target) do return false

        if !k.empty_start {
            if !is_known_at_comptime(k.start) do return false
        }

        if !k.empty_end {
            if !is_known_at_comptime(k.end) do return false
        }

        return true

    case Reference:
        return is_known_at_comptime(k.expr)
    case Deref:
        return is_known_at_comptime(k.expr)

    case Len:
        return is_known_at_comptime(k.target)

    case SizeOf:   return query_known_at_comptime(id, k.t, k.expr, k.names_type)
    case TypeIdOf: return query_known_at_comptime(id, k.t, k.expr, k.names_type)
    case TypeInfoOf:
        return is_known_at_comptime(k.expr)

    case FnLit: return true
    case FnCall, GenericInst: return false
    case:
        debugln("comptime: unhandled expression -> false")
        return false
    }
}

typecheck_module :: proc(ast: ^AST, mid: ModId, resolved_path: string) {
    tctx = TcContext{false, nil, nil}

    previous_module := current_module_id
    current_module_id = mid
    defer current_module_id = previous_module
    tc_items(ast.items[:]);

    tctx = TcContext{false, nil, nil}
}

// rules for `export fn name`, checked once every module is type
// checked (before lowering, like every other language rule).
//
// An exported function keeps its name as its C symbol, so other C code (or a
// library user) can call it as `name`; other functions get a mangled symbol
// such as _G4main4name. So an exported name must be usable as a C symbol and
// unique among the C symbols the program defines or declares:
//   - not generic: a generic function has one symbol per instance, none of
//     them called `name`
//   - not a C keyword
//   - not one of the names the generated C uses itself: T<number> (types),
//     l<number> (locals), anything starting with gala_ (runtime support and
//     the renamed main) or _G (mangled symbols)
//   - not exported twice, and not also an `extern fn` (both would be `name`)
check_exports :: proc() {
    ctx := get_ctx()
    exported := make(map[string]Span)
    externs  := make(map[string]Span)
    defer delete(exported)
    defer delete(externs)

    // externs first, so the order of modules doesn't matter
    for m in ctx.mods {
        if m.ast == nil do continue
        for id in m.ast.items {
            if e, is_extern := get_item(id).(ExternFnDec); is_extern {
                if _, seen := externs[e.name]; !seen do externs[e.name] = e.span
            }
        }
    }

    for m, mid in ctx.mods {
        if m.ast == nil do continue
        for id in m.ast.items {
            f, is_fn := get_item(id).(FnDec)
            if !is_fn || !f.export_name do continue
            // an imported file can't take the C symbol of the program's own main
            if f.name == "main" {
                if is_entry_point(f.name, ModId(mid)) do continue // the entry point is always `main`
                compile_error(f.span, "Can't export \"main\" from an imported file: only the file being built has the program's `main`.")
            }

            if len(f.generics) > 0 do compile_error(f.span, "Can't export generic function \"%s\": each instance gets its own symbol, so none is called \"%s\".", f.name, f.name)
            if oid, ok := try_item_obj(id); ok {
                if t, has := get_obj(oid).type.(TypeId); has && (get_type(t).fn.is_generic || is_generic(t)) {
                    compile_error(f.span, "Can't export generic function \"%s\": each instance gets its own symbol, so none is called \"%s\".", f.name, f.name)
                }
            }
            if is_generated_c_name(f.name) {
                compile_error(f.span, "Can't export \"%s\": names like T1, l1 and names starting with gala_ or _G are used by the generated C.", f.name)
            }
            if is_c_keyword(f.name) {
                compile_error(f.span, "Can't export \"%s\": it is a C keyword, so it can't be a symbol name.", f.name)
            }
            if is_c_reserved(f.name) {
                compile_error(f.span, "Can't export \"%s\": C reserves names that start with __ or _ and a capital letter.", f.name)
            }
            if first, dup := exported[f.name]; dup {
                duplicate_name_error(f.span, first, fmt.tprintf("\"%s\" is exported twice; both would be the C symbol \"%s\".", f.name, f.name))
            }
            if ext, clash := externs[f.name]; clash {
                report_error(f.span, "Exported \"%s\" has the same C symbol as `extern fn %s`.", f.name, f.name)
                compile_note(ext, "The extern declaration is here.")
                compile_error_exit()
            }
            exported[f.name] = f.span
        }
    }
}

// the program starts at the `main` of the file given to galac. An
// imported file may have a main of its own (to run it by itself); in there it is
// an ordinary function, and nothing else can see it. It used to win over the
// program's own main, because imported modules are lowered first.
is_entry_point :: proc(name: string, mid: ModId) -> bool {
    return name == "main" && get_ctx().mods[mid].path == get_ctx().entry_file
}

// an executable without a main was left to the linker to complain about
check_has_main :: proc() {
    for m, mid in get_ctx().mods {
        if m.ast == nil do continue
        for id in m.ast.items {
            if f, is_fn := get_item(id).(FnDec); is_fn && is_entry_point(f.name, ModId(mid)) do return
        }
    }
    gala_panicf("%s has no `fn main()`, so there is no program to start. A `main` in an imported file doesn't count.", get_ctx().entry_file)
}

@(private="file")
is_c_keyword :: proc(name: string) -> bool {
    switch name {
    case "auto", "break", "case", "char", "const", "continue", "default", "do",
         "double", "else", "enum", "extern", "float", "for", "goto", "if",
         "inline", "int", "long", "register", "restrict", "return", "short",
         "signed", "sizeof", "static", "struct", "switch", "typedef", "union",
         "unsigned", "void", "volatile", "while", "alignas", "alignof", "bool",
         "constexpr", "false", "nullptr", "static_assert", "thread_local",
         "true", "typeof", "typeof_unqual":
        return true
    }
    return false
}

// C reserves __x and _X for the compiler and C library
@(private="file")
is_c_reserved :: proc(name: string) -> bool {
    return len(name) > 1 && name[0] == '_' && (name[1] == '_' || (name[1] >= 'A' && name[1] <= 'Z'))
}

// names emit_c.odin writes itself
@(private="file")
is_generated_c_name :: proc(name: string) -> bool {
    if strings.has_prefix(name, "gala_") || strings.has_prefix(name, "_G") do return true
    if len(name) >= 2 && (name[0] == 'T' || name[0] == 'l') {
        for c in name[1:] do if c < '0' || c > '9' do return false
        return true
    }
    return false
}
